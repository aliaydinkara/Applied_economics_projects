# =============================================================================
# 04_model_absolute.R -- Barcelona rents: forecasting ACTUAL neighbourhood rent growth
# Input : panel.csv (01_build_panel.R) + INCASOL workbook (adds 2025 rents)
# Output: output/tables/v3_*.csv, output/figures/v3_*.png
# (03_model.R remains the RELATIVE-growth analysis; this script is the absolute one.)
#
# STATUS: EXPLORATORY. 2022-25 have all been seen in earlier passes, so folds 2021-25 are
# ALL development; there is no clean holdout until 2026 rents are published. Models are
# therefore frozen after this run and should be scored on 2026 when available.
# Specifications tried are counted and reported (forking paths); the PRIMARY comparison is
# fixed in advance: ENet [S] vs the benchmark "City last growth". Everything else is secondary.
#
# Design
#  * Target (primary): next-year nominal growth of a neighbourhood's average rent, %.
#    Error decomposes exactly: MSE = (year-mean error = "city miss")^2 + within-year variance.
#    The city miss is the macro component (only ~9 annual observations: hard to learn);
#    within-year skill is the cross-sectional part. Both are reported.
#  * Benchmarks: historical mean; own last-year growth; CITY last-year growth (strong macro
#    persistence rule); city last-year + neighbourhood AR(1) mean reversion.
#    ML must beat the city-based benchmarks, not only the historical mean.
#  * Feature sets: H = macro + rent history + neighbourhood trends; S = H + socioeconomic
#    levels and 2-year changes; E = S + lagged income, Gini, education shares (shorter
#    window -> separate matched-sample run).
#  * Models: OLS, elastic net (alpha in {0, .5, 1}), Random Forest (small grid); tuned only
#    by chronological validation inside the training window. Rolling origin, annual refit.
#  * Levels vs growth: with lagged rent on the right-hand side, a log-LEVEL target is
#    algebraically the same linear model as growth, and a tree model cannot extrapolate
#    trending levels, so no separate level run is done.
#  * Horizon 2 (exploratory, 3 folds): annualised 2-year growth, training rows purged to
#    labels realised by the forecast origin, compared with the annual model used as a proxy.
# =============================================================================
library(tidyverse)
library(readxl)
# install.packages(c("randomForest", "glmnet"))  # run once if needed
library(randomForest)
library(glmnet)

# ---- 0. Config ---------------------------------------------------------------
PANEL_PATH <- "panel.csv"
RENT_XLSX  <- "anual_bcn_lloguer.xlsx"      # INCASOL workbook (adds 2025): adjust path
FIG_DIR <- "output/figures"; TAB_DIR <- "output/tables"
walk(c(FIG_DIR, TAB_DIR), dir.create, recursive = TRUE, showWarnings = FALSE)

LAST_YEAR <- 2025L
FOLDS <- 2021:2025                  # target years scored (all development)
H2_FOLDS <- 2023:2025               # label-end years for the 2-year horizon
MIN_TRAIN_YEARS <- 4L; MIN_TEST_N <- 30L; INNER_VAL <- 2L
ALPHAS <- c(0, 0.5, 1); LAMBDA_GRID <- 10^seq(1.5, -3, length.out = 50)
RF_GRID <- expand.grid(mtry_frac = c(0.25, 0.5), nodesize = c(5, 20))
NTREE <- 500L; NTREE_TUNE <- 200L; SEED <- 123

theme_set(theme_minimal(base_size = 12) +
            theme(plot.title.position = "plot", plot.title = element_text(face = "bold"),
                  plot.caption = element_text(colour = "grey40", hjust = 0, size = 9),
                  panel.grid.minor = element_blank(), legend.position = "bottom"))
wrap <- function(x, w = 95) str_wrap(x, w)
save_fig <- function(p, name, w = 9, h = 5.5)
  ggsave(file.path(FIG_DIR, paste0(name, ".png")), p, width = w, height = h, dpi = 300, bg = "white")

# ---- 1. Load panel, append 2025 rents --------------------------------------------
panel <- read_csv(PANEL_PATH, show_col_types = FALSE)
required <- c("barri", "year", "rent_observed", "population", "contracts", "unemp_avg",
              "pop_nat_EU", "pop_nat_RestWorld", "cpi_index")
if (length(setdiff(required, names(panel))))
  stop("Missing panel columns: ", paste(setdiff(required, names(panel)), collapse = ", "))
if (!file.exists(RENT_XLSX)) stop("Rent workbook not found: ", RENT_XLSX, " (working dir: ", getwd(), ")")
for (nm in c("avg_inc", "gini_index", paste0("edu_lvl_", 1:6)))     # optional extended predictors
  if (!nm %in% names(panel)) { panel[[nm]] <- NA_real_; message("Column absent, set to NA: ", nm) }

norm_name <- function(x) x %>% str_squish() %>% str_replace_all("\\s*-\\s*AEI.*$", "") %>%
  stringi::stri_trans_general("Latin-ASCII") %>% str_to_lower() %>% str_replace_all("[^a-z0-9]", "")
panel <- panel %>% mutate(barri_key = norm_name(barri))
raw <- read_excel(RENT_XLSX, skip = 4, col_types = "text", .name_repair = "minimal")
names(raw)[1:2] <- c("code", "name")
start <- which(str_detect(raw$name, "^Barris"))[1]
if (is.na(start)) stop("Could not find the 'Barris' section in the workbook")
rent_file <- raw %>% slice((start + 1):n()) %>%
  filter(!is.na(name), !is.na(suppressWarnings(as.integer(code)))) %>%
  mutate(barri_key = norm_name(name)) %>%
  select(barri_key, name, matches("^\\d{4}$")) %>%
  pivot_longer(matches("^\\d{4}$"), names_to = "year", values_to = "rent_file") %>%
  mutate(year = as.integer(year), rent_file = suppressWarnings(as.numeric(rent_file)))
unmatched <- setdiff(unique(panel$barri_key), rent_file$barri_key)
if (length(unmatched)) stop("Panel neighbourhoods not found in workbook: ",
                            paste(unique(panel$barri[panel$barri_key %in% unmatched]), collapse = "; "))
chk <- panel %>% filter(!is.na(rent_observed)) %>% select(barri_key, year, rent_observed) %>%
  inner_join(rent_file, by = c("barri_key", "year")) %>% filter(!is.na(rent_file)) %>%
  mutate(rel_diff = abs(rent_observed / rent_file - 1))
message(sprintf("Overlap check: n=%d, median |diff|=%.2f%%, max=%.2f%%",
                nrow(chk), 100 * median(chk$rel_diff), 100 * max(chk$rel_diff)))
if (median(chk$rel_diff) > 0.05) stop("Panel and workbook rents disagree: different series?")
new25 <- rent_file %>% filter(year == LAST_YEAR, barri_key %in% panel$barri_key) %>%
  left_join(distinct(panel, barri_key, barri), by = "barri_key") %>%
  transmute(barri, barri_key, year, rent_observed = rent_file)
panel <- bind_rows(panel, new25) %>% arrange(barri, year)
stopifnot(!anyDuplicated(panel[c("barri", "year")]), setequal(panel$year, 2013:LAST_YEAR),
          nrow(panel) == n_distinct(panel$barri) * length(2013:LAST_YEAR),
          all(panel$rent_observed > 0, na.rm = TRUE), all(panel$population > 0, na.rm = TRUE))

# ---- 2. Features (known at forecast origin t) -------------------------------------
# Neighbourhood variables are expressed relative to the same-year cross-neighbourhood mean
# (same-year information only). Macro variables (city growth, CPI inflation) are kept in
# levels and carry the common component. Rent history uses OBSERVED rents only.
# Indicators enter lagged (1 year; income 2 years): conservative availability assumptions.
demean <- function(x) x - mean(x, na.rm = TRUE)
panel_f <- panel %>%
  mutate(foreign_share = (pop_nat_EU + pop_nat_RestWorld) / population * 100,
         unemp_per100 = unemp_avg / population * 100, contracts_per1000 = contracts / population * 1000,
         log_pop = log(population), log_inc = log(avg_inc),
         edu_total = edu_lvl_1 + edu_lvl_2 + edu_lvl_3 + edu_lvl_4 + edu_lvl_5 + edu_lvl_6,
         edu2 = edu_lvl_2 / edu_total, edu3 = edu_lvl_3 / edu_total, edu4 = edu_lvl_4 / edu_total,
         edu5 = edu_lvl_5 / edu_total, edu6 = edu_lvl_6 / edu_total) %>%   # level 1 = reference; definitions unverified
  group_by(barri) %>%
  mutate(growth_t = 100 * (rent_observed / lag(rent_observed) - 1),
         infl_t = 100 * (cpi_index / lag(cpi_index) - 1),
         g2_trail = 100 * ((rent_observed / lag(rent_observed, 2))^(1 / 2) - 1)) %>% ungroup() %>%
  group_by(year) %>%
  mutate(city_growth_t = mean(growth_t, na.rm = TRUE), city_g2_trail = mean(g2_trail, na.rm = TRUE),
         growth_rel = growth_t - city_growth_t, log_rent_rel = demean(log(rent_observed)),
         across(c(foreign_share, unemp_per100, contracts_per1000, log_pop, log_inc, gini_index,
                  edu2, edu3, edu4, edu5, edu6), demean, .names = "{.col}_rel")) %>% ungroup() %>%
  group_by(barri) %>%
  mutate(origin_year = year, target_year = year + 1L, city_g1 = city_growth_t,
         rel_g1 = growth_rel, rel_g2 = lag(growth_rel), rel_g3 = lag(growth_rel, 2),
         rel_trend3 = (rel_g1 + rel_g2 + rel_g3) / 3,
         rel_trend_exp = if_else(cumsum(!is.na(growth_rel)) >= 3,
                                 cumsum(replace_na(growth_rel, 0)) / cumsum(!is.na(growth_rel)), NA_real_),
         foreign_lvl = lag(foreign_share_rel), foreign_chg = lag(foreign_share_rel) - lag(foreign_share_rel, 3),
         unemp_lvl = lag(unemp_per100_rel), unemp_chg = lag(unemp_per100_rel) - lag(unemp_per100_rel, 3),
         contracts_lvl = lag(contracts_per1000_rel), contracts_chg = lag(contracts_per1000_rel) - lag(contracts_per1000_rel, 3),
         pop_lvl = lag(log_pop_rel), pop_chg = lag(log_pop_rel) - lag(log_pop_rel, 3),
         inc_lvl = lag(log_inc_rel, 2), gini_lvl = lag(gini_index_rel),
         edu2_lvl = lag(edu2_rel), edu3_lvl = lag(edu3_rel), edu4_lvl = lag(edu4_rel),
         edu5_lvl = lag(edu5_rel), edu6_lvl = lag(edu6_rel),
         y_abs = lead(growth_t), y2 = 100 * ((lead(rent_observed, 2) / rent_observed)^(1 / 2) - 1),
         contracts_origin = contracts, contracts_target = lead(contracts), contracts_target2 = lead(contracts, 2)) %>%
  ungroup()

FEATS <- list(H = c("city_g1", "infl_t", "rel_g1", "rel_g2", "rel_trend3", "rel_trend_exp", "log_rent_rel"))
FEATS$S <- c(FEATS$H, "foreign_lvl", "foreign_chg", "unemp_lvl", "unemp_chg",
             "contracts_lvl", "contracts_chg", "pop_lvl", "pop_chg")
data_A <- panel_f %>% filter(target_year <= LAST_YEAR) %>%
  mutate(contracts_end = contracts_target) %>%
  filter(if_all(all_of(c("y_abs", "growth_t", FEATS$S)), is.finite)) %>% arrange(target_year, barri)

ext_cand <- c("inc_lvl", "gini_lvl", paste0("edu", 2:6, "_lvl"))
ext_ok <- ext_cand[map_lgl(ext_cand, ~ mean(is.finite(data_A[[.x]][data_A$target_year >= 2019])) >= 0.8)]
message("Extended predictors with adequate coverage: ", if (length(ext_ok)) paste(ext_ok, collapse = ", ") else "none")
FEATS$E <- c(FEATS$S, ext_ok)
data_E <- if (length(ext_ok)) data_A %>% filter(if_all(all_of(ext_ok), is.finite)) else data_A[0, ]
data_H2 <- panel_f %>% mutate(target_year = origin_year + 2L, contracts_end = contracts_target2) %>%
  filter(target_year <= LAST_YEAR) %>%
  filter(if_all(all_of(c("y2", "g2_trail", "city_g2_trail", FEATS$S)), is.finite)) %>% arrange(target_year, barri)
write_csv(count(data_A, target_year, name = "n_A") %>% left_join(count(data_E, target_year, name = "n_E"), by = "target_year"),
          file.path(TAB_DIR, "v3_sample_by_target_year.csv"))

# ---- 3. Fitting helpers --------------------------------------------------------------
Xm <- function(d, f) as.matrix(d[, f]); DF <- function(d, f) as.data.frame(d[, f])
make_w <- function(d) {   # training-label precision weights (OLS/ENet only); test rows never weighted
  w <- pmax(pmin(d$contracts_origin, d$contracts_end), 1)
  w[is.na(w)] <- median(w, na.rm = TRUE); w <- pmin(w, quantile(w, 0.9)); w / mean(w) }
inner_years <- function(tr) tail(sort(unique(tr$target_year)), INNER_VAL)

tune_en <- function(tr, f, ycol, h) {
  grid <- map_dfr(ALPHAS, function(al) map_dfr(inner_years(tr), function(u) {
    a <- tr %>% filter(target_year <= u - h); b <- tr %>% filter(target_year == u)
    fit <- glmnet(Xm(a, f), a[[ycol]], alpha = al, lambda = LAMBDA_GRID, weights = a$w)
    p <- predict(fit, newx = Xm(b, f), s = LAMBDA_GRID)
    tibble(alpha = al, lambda = LAMBDA_GRID, sse = colSums((p - b[[ycol]])^2), n = nrow(b)) }))
  grid %>% group_by(alpha, lambda) %>% summarise(rmse = sqrt(sum(sse) / sum(n)), .groups = "drop") %>%
    arrange(rmse, desc(lambda)) %>% slice(1)
}
tune_rf <- function(tr, f, ycol, h) {
  sc <- pmap_dbl(RF_GRID, function(mtry_frac, nodesize) {
    se <- map(inner_years(tr), function(u) {
      a <- tr %>% filter(target_year <= u - h); b <- tr %>% filter(target_year == u)
      set.seed(SEED)
      m <- randomForest(x = DF(a, f), y = a[[ycol]], ntree = NTREE_TUNE,
                        mtry = max(1L, round(length(f) * mtry_frac)), nodesize = nodesize)
      (predict(m, newdata = DF(b, f)) - b[[ycol]])^2 })
    sqrt(mean(unlist(se))) })
  RF_GRID[which.min(sc), ]
}

# One rolling-origin fold. v = year in which the test labels are realised; training rows
# are those whose labels were realised by the forecast origin (target_year <= v - h).
run_fold <- function(data, v, sets, ycol, own_col, city_col, h = 1) {
  tr <- data %>% filter(target_year <= v - h); te <- data %>% filter(target_year == v)
  if (n_distinct(tr$target_year) < MIN_TRAIN_YEARS || nrow(te) < MIN_TEST_N) return(NULL)
  tr$w <- make_w(tr)
  dv <- function(d) tibble(dy = d[[ycol]] - d[[city_col]], dx = d[[own_col]] - d[[city_col]])
  ar <- lm(dy ~ dx, data = bind_cols(dv(tr), w = tr$w), weights = w)
  out <- te %>% transmute(barri, target_year, y = .data[[ycol]])
  out[["Historical mean"]] <- mean(tr[[ycol]])
  out[["Own last growth"]] <- te[[own_col]]
  out[["City last growth"]] <- te[[city_col]]
  out[["City last + AR(1)"]] <- te[[city_col]] + as.numeric(predict(ar, newdata = dv(te)))
  tuned <- list()
  for (s in sets) {
    f <- FEATS[[s]]; set.seed(SEED + v)
    out[[paste0("OLS [", s, "]")]] <- suppressWarnings(as.numeric(predict(lm(reformulate(f, ycol), data = tr, weights = w), newdata = te)))
    en <- tune_en(tr, f, ycol, h)
    fit <- glmnet(Xm(tr, f), tr[[ycol]], alpha = en$alpha, lambda = LAMBDA_GRID, weights = tr$w)
    out[[paste0("ENet [", s, "]")]] <- as.numeric(predict(fit, newx = Xm(te, f), s = en$lambda))
    rp <- tune_rf(tr, f, ycol, h); set.seed(SEED + v)
    rf <- randomForest(x = DF(tr, f), y = tr[[ycol]], ntree = NTREE,
                       mtry = max(1L, round(length(f) * rp$mtry_frac)), nodesize = rp$nodesize)
    out[[paste0("RF [", s, "]")]] <- as.numeric(predict(rf, newdata = DF(te, f)))
    tuned[[s]] <- tibble(target_year = v, set = s, alpha = en$alpha, lambda = en$lambda,
                         rf_mtry_frac = rp$mtry_frac, rf_nodesize = rp$nodesize)
  }
  list(pred = out, tune = bind_rows(tuned))
}

# ---- 4. Run: full window (H, S), matched extended sample (H, S, E), horizon 2 -------
res_A <- compact(map(FOLDS, ~ run_fold(data_A, .x, c("H", "S"), "y_abs", "growth_t", "city_g1")))
res_E <- if (length(ext_ok)) compact(map(FOLDS, ~ run_fold(data_E, .x, c("H", "S", "E"), "y_abs", "growth_t", "city_g1"))) else list()
res_2 <- compact(map(H2_FOLDS, ~ run_fold(data_H2, .x, "S", "y2", "g2_trail", "city_g2_trail", h = 2)))
write_csv(bind_rows(map_dfr(res_A, "tune") %>% mutate(sample = "A"), map_dfr(res_E, "tune") %>% mutate(sample = "E"),
                    map_dfr(res_2, "tune") %>% mutate(sample = "H2")), file.path(TAB_DIR, "v3_tuning_log.csv"))
pred_A <- map_dfr(res_A, "pred"); pred_E <- map_dfr(res_E, "pred"); pred_2 <- map_dfr(res_2, "pred")
stopifnot(nrow(pred_A) > 0)

# ---- 5. Metrics ------------------------------------------------------------------------
BENCH <- c("Historical mean", "Own last growth", "City last growth", "City last + AR(1)")
MLM <- paste0(rep(c("OLS", "ENet", "RF"), 3), " [", rep(c("H", "S", "E"), each = 3), "]")
rank_cor <- function(p, a) suppressWarnings(cor(p, a, method = "spearman"))
to_long <- function(pw, extra = character()) pw %>%
  pivot_longer(-c(barri, target_year, y), names_to = "model", values_to = "pred") %>%
  mutate(model = factor(model, levels = c(BENCH, MLM, extra)), error = pred - y) %>% filter(!is.na(model))
by_year <- function(long, ref_levels = TRUE) long %>% group_by(target_year, model) %>%
  summarise(n = n(), RMSE = sqrt(mean(error^2)), MAE = mean(abs(error)), city_miss = mean(error),
            rmse_within = sqrt(mean((error - mean(error))^2)), rank_cor = rank_cor(pred, y), .groups = "drop") %>%
  group_by(target_year) %>%
  mutate(ratio_vs_mean = RMSE / RMSE[model == "Historical mean"],
         ratio_vs_city_last = RMSE / RMSE[model == "City last growth"],
         within_ratio_vs_city_last = rmse_within / rmse_within[model == "City last growth"]) %>% ungroup()
pooled <- function(long, yr) {
  long %>% group_by(target_year, model) %>% mutate(e_w = error - mean(error)) %>% group_by(model) %>%
    summarise(n = n(), RMSE = sqrt(mean(error^2)), rmse_within = sqrt(mean(e_w^2)), .groups = "drop") %>%
    mutate(ratio_vs_mean = RMSE / RMSE[model == "Historical mean"],
           ratio_vs_city_last = RMSE / RMSE[model == "City last growth"],
           within_ratio_vs_city_last = rmse_within / rmse_within[model == "City last growth"]) %>%
    left_join(yr %>% group_by(model) %>% summarise(mean_rank_cor = mean(rank_cor),
                                                   years_beating_mean = sum(ratio_vs_mean < 1), years_beating_city_last = sum(ratio_vs_city_last < 1),
                                                   n_years = n(), .groups = "drop"), by = "model") }
long_A <- to_long(pred_A); yr_A <- by_year(long_A); sum_A <- pooled(long_A, yr_A)
write_csv(yr_A, file.path(TAB_DIR, "v3_metrics_by_year.csv")); write_csv(sum_A, file.path(TAB_DIR, "v3_metrics_summary.csv"))
print(sum_A %>% mutate(across(where(is.numeric), ~ round(.x, 3))), n = Inf, width = Inf)
if (nrow(pred_E)) {
  long_E <- to_long(pred_E); yr_E <- by_year(long_E); sum_E <- pooled(long_E, yr_E)
  write_csv(yr_E, file.path(TAB_DIR, "v3_metrics_by_year_matched_extended.csv"))
  write_csv(sum_E, file.path(TAB_DIR, "v3_metrics_summary_matched_extended.csv"))
  print(sum_E %>% mutate(across(where(is.numeric), ~ round(.x, 3))), n = Inf, width = Inf)
}
# Horizon 2: annual-model forecasts (feature set S) used as a proxy for annualised 2-year growth
if (nrow(pred_2)) {
  proxy <- pred_A %>% select(barri, target_year, matches("\\[S\\]")) %>%
    mutate(target_year = target_year + 1L) %>% rename_with(~ paste0(.x, " via 1-yr model"), matches("\\[S\\]"))
  pw2 <- inner_join(pred_2, proxy, by = c("barri", "target_year"))
  prox_names <- names(proxy)[str_detect(names(proxy), "via 1-yr")]
  long2 <- pw2 %>% pivot_longer(-c(barri, target_year, y), names_to = "model", values_to = "pred") %>%
    mutate(error = pred - y)
  sum2 <- long2 %>% group_by(model) %>% summarise(n = n(), RMSE = sqrt(mean(error^2)), bias = mean(error),
                                                  rank_cor = rank_cor(pred, y), .groups = "drop") %>%
    mutate(ratio_vs_mean = RMSE / RMSE[model == "Historical mean"],
           ratio_vs_city_trailing = RMSE / RMSE[model == "City last growth"])
  write_csv(sum2, file.path(TAB_DIR, "v3_horizon2_summary.csv")); print(sum2 %>% mutate(across(where(is.numeric), ~ round(.x, 3))), n = Inf)
}

# ---- 6. Figures ---------------------------------------------------------------------------
key <- c("Historical mean", "Own last growth", "City last + AR(1)", "OLS [S]", "ENet [S]", "RF [S]")
fig_a <- yr_A %>% filter(model %in% key) %>%
  ggplot(aes(target_year, ratio_vs_city_last, colour = model, group = model)) +
  geom_hline(yintercept = 1, linetype = "dashed", colour = "grey40") + geom_line(linewidth = .9) + geom_point(size = 2.4) +
  scale_colour_brewer(palette = "Dark2") + scale_x_continuous(breaks = FOLDS) +
  labs(title = "Absolute rent-growth forecast error relative to 'city last-year growth'", x = "Target year",
       y = "RMSE ratio (below 1 beats the benchmark)", colour = NULL,
       caption = wrap("Nominal growth of neighbourhood average rents, one year ahead. All folds are development folds; none is a clean holdout."))
save_fig(fig_a, "v3_rmse_ratio_vs_city_last")
fig_b <- yr_A %>% filter(model %in% setdiff(key, c("Historical mean")), !is.na(rank_cor)) %>%
  ggplot(aes(target_year, rank_cor, colour = model, group = model)) +
  annotate("rect", xmin = -Inf, xmax = Inf, ymin = -1.96 / sqrt(median(yr_A$n)), ymax = 1.96 / sqrt(median(yr_A$n)), fill = "grey85", alpha = .6) +
  geom_hline(yintercept = 0, colour = "grey40") + geom_line(linewidth = .9) + geom_point(size = 2.4) +
  scale_colour_brewer(palette = "Dark2") + scale_x_continuous(breaks = FOLDS) +
  labs(title = "Cross-sectional ranking skill (within year)", x = "Target year",
       y = "Spearman rank correlation, predicted vs actual", colour = NULL,
       caption = wrap("Grey band: approximate range expected by chance."))
save_fig(fig_b, "v3_rank_correlation")
fig_c <- long_A %>% filter(model %in% c("City last growth", "Historical mean", "ENet [S]", "RF [S]")) %>%
  group_by(target_year, model) %>% summarise(growth = mean(pred), .groups = "drop") %>%
  bind_rows(long_A %>% filter(model == "Historical mean") %>% group_by(target_year) %>%
              summarise(growth = mean(y), .groups = "drop") %>% mutate(model = "Actual (mean of neighbourhoods)")) %>%
  ggplot(aes(target_year, growth, colour = model)) + geom_hline(yintercept = 0, colour = "grey75") +
  geom_line(linewidth = 1) + geom_point(size = 2.4) + scale_x_continuous(breaks = FOLDS) +
  scale_colour_manual(values = c("Actual (mean of neighbourhoods)" = "#222222", "City last growth" = "#999999",
                                 "Historical mean" = "#9970AB", "ENet [S]" = "#1B7837", "RF [S]" = "#B2182B")) +
  labs(title = "The macro component: actual vs forecast city-wide rent growth", x = "Target year",
       y = "Mean nominal growth, %", colour = NULL,
       caption = wrap("The year-level component rests on about nine annual observations, so models can only extrapolate it."))
save_fig(fig_c, "v3_city_component", w = 8, h = 4.8)
message("Done. Specifications evaluated: ", length(BENCH) + 6, " (sample A), ", if (nrow(pred_E)) length(BENCH) + 9 else 0,
        " (matched extended), ", if (nrow(pred_2)) 1 + 3 + 3 + 3 else 0, " (horizon 2).")
writeLines(capture.output(sessionInfo()), file.path(TAB_DIR, "v3_session_info.txt"))