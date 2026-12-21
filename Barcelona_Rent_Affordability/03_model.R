# =============================================================================
# 03_model.R (v2) -- Barcelona rents: forecasting neighbourhood rental growth
# Input : panel.csv (01_build_panel.R) + INCASOL annual rent workbook (adds 2025)
# Output: output/tables/v2_*.csv, output/figures/v2_*.png
#
# DESIGN FIXED BEFORE RUNNING (no specification search):
#  * One-year-ahead forecasts. Target = neighbourhood rent growth RELATIVE to the same-year
#    cross-neighbourhood mean (what a model can learn), plus a separate, simple city-wide
#    component (what it cannot: ~7 training years of macro variation, incl. COVID).
#  * Absolute growth = city component + relative forecast; errors are decomposed.
#  * Rolling-origin (expanding window, refit every year). Development folds: targets
#    2021-2024 (2022-24 were already seen in the first pass, so these are NOT clean).
#    CLEAN HOLDOUT: target 2025, evaluated once, no changes made after seeing it.
#  * Benchmark ladder: historical mean -> last-year growth -> AR(1) -> rent history
#    -> + socioeconomic levels and 2-year changes. Models: OLS, LASSO, Random Forest.
#  * Success criteria (stated in advance): RMSE ratio vs historical mean < 1 on pooled
#    development folds AND on the 2025 holdout, with rank correlation > 0.
#  * Descriptive/predictive only. Nothing here is causal.
# =============================================================================
library(tidyverse)
library(readxl)
# install.packages(c("randomForest", "glmnet"))  # run once if needed
library(randomForest)
library(glmnet)

# ---- 0. Config ---------------------------------------------------------------
PANEL_PATH <- "panel.csv"
RENT_XLSX  <- "anual_bcn_lloguer.xlsx"    # INCASOL workbook (neighbourhood rents incl. 2025): adjust path
FIG_DIR <- "output/figures"; TAB_DIR <- "output/tables"
walk(c(FIG_DIR, TAB_DIR), dir.create, recursive = TRUE, showWarnings = FALSE)

DEV_YEARS <- 2021:2024; HOLDOUT <- 2025L; DIAG_END <- 2021L
INNER_VAL <- 2                       # LASSO: last 2 training target years used for chronological validation
LAMBDA_GRID <- 10^seq(1.5, -3, length.out = 60)
NTREE <- 500L; RF_NODESIZE <- 10L; SEED <- 123
THIN_PCTL <- 0.10                    # lowest-volume decile of neighbourhoods (mean contracts) = "thin"

theme_set(theme_minimal(base_size = 12) +
            theme(plot.title.position = "plot", plot.title = element_text(face = "bold"),
                  plot.caption = element_text(colour = "grey40", hjust = 0, size = 9),
                  panel.grid.minor = element_blank(), legend.position = "bottom"))
wrap <- function(x, w = 95) str_wrap(x, w)
save_fig <- function(p, name, w = 8, h = 5)
  ggsave(file.path(FIG_DIR, paste0(name, ".png")), p, width = w, height = h, dpi = 300, bg = "white")

# ---- 1. Load panel and append 2025 rents --------------------------------------
panel <- read_csv(PANEL_PATH, show_col_types = FALSE)
required <- c("barri", "year", "rent_observed", "population", "contracts",
              "unemp_avg", "pop_nat_EU", "pop_nat_RestWorld")
if (length(setdiff(required, names(panel))))
  stop("Missing panel columns: ", paste(setdiff(required, names(panel)), collapse = ", "))
if (!file.exists(RENT_XLSX)) stop("Rent workbook not found: ", RENT_XLSX, " (working dir: ", getwd(), ")")

# Name key robust to accents, articles' punctuation and the "- AEI ..." suffixes.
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
  mutate(year = as.integer(year), rent_file = suppressWarnings(as.numeric(rent_file)))  # "nd" -> NA (<6 contracts)
stopifnot(n_distinct(rent_file$barri_key) == n_distinct(rent_file$name))

unmatched <- setdiff(unique(panel$barri_key), rent_file$barri_key)
if (length(unmatched)) stop("Panel neighbourhoods not found in workbook: ",
                            paste(unique(panel$barri[panel$barri_key %in% unmatched]), collapse = "; "))

# The workbook and the panel should be the same INCASOL series: check on overlapping years.
chk <- panel %>% filter(!is.na(rent_observed)) %>% select(barri_key, year, rent_observed) %>%
  inner_join(rent_file, by = c("barri_key", "year")) %>% filter(!is.na(rent_file)) %>%
  mutate(rel_diff = abs(rent_observed / rent_file - 1))
message(sprintf("Overlap check: n=%d, median |diff|=%.2f%%, max=%.2f%%",
                nrow(chk), 100 * median(chk$rel_diff), 100 * max(chk$rel_diff)))
if (median(chk$rel_diff) > 0.05) stop("Panel and workbook rents disagree: different series?")
if (median(chk$rel_diff) > 0.005) warning("Panel and workbook rents differ by >0.5% (median)", call. = FALSE)

new25 <- rent_file %>% filter(year == HOLDOUT, barri_key %in% panel$barri_key) %>%
  left_join(distinct(panel, barri_key, barri), by = "barri_key") %>%
  transmute(barri, barri_key, year, rent_observed = rent_file)
panel <- bind_rows(panel, new25) %>% arrange(barri, year)
message(sum(!is.na(new25$rent_observed)), " of ", nrow(new25), " neighbourhoods have a published 2025 rent")

stopifnot(!anyNA(panel[c("barri", "year")]), !anyDuplicated(panel[c("barri", "year")]),
          setequal(panel$year, 2013:HOLDOUT),
          nrow(panel) == n_distinct(panel$barri) * length(2013:HOLDOUT),
          all(panel$rent_observed > 0, na.rm = TRUE), all(panel$population > 0, na.rm = TRUE))

# ---- 2. Features (all known at forecast origin t; indicators lagged) -----------
# Everything is expressed relative to the same-year cross-neighbourhood mean, which
# removes common trends (inflation, COVID) using only same-year information.
# Rent history uses OBSERVED rents only. Covariates enter lagged one year (t-1) as
# levels and as 2-year changes (t-1 vs t-3): conservative availability assumptions.
demean <- function(x) x - mean(x, na.rm = TRUE)
panel_f <- panel %>%
  mutate(foreign_share = (pop_nat_EU + pop_nat_RestWorld) / population * 100,
         unemp_per100 = unemp_avg / population * 100,        # per RESIDENT, not labour force
         contracts_per1000 = contracts / population * 1000,
         log_pop = log(population)) %>%
  group_by(barri) %>% mutate(growth_t = 100 * (rent_observed / lag(rent_observed) - 1)) %>% ungroup() %>%
  group_by(year) %>%
  mutate(city_growth_t = mean(growth_t, na.rm = TRUE), growth_rel = growth_t - city_growth_t,
         log_rent_rel = demean(log(rent_observed)),
         across(c(foreign_share, unemp_per100, contracts_per1000, log_pop), demean, .names = "{.col}_rel")) %>%
  ungroup() %>% group_by(barri) %>%
  mutate(origin_year = year, target_year = year + 1L,
         rel_g1 = growth_rel, rel_g2 = lag(growth_rel),
         foreign_lvl = lag(foreign_share_rel), foreign_chg = lag(foreign_share_rel) - lag(foreign_share_rel, 3),
         unemp_lvl = lag(unemp_per100_rel), unemp_chg = lag(unemp_per100_rel) - lag(unemp_per100_rel, 3),
         contracts_lvl = lag(contracts_per1000_rel), contracts_chg = lag(contracts_per1000_rel) - lag(contracts_per1000_rel, 3),
         pop_lvl = lag(log_pop_rel), pop_chg = lag(log_pop_rel) - lag(log_pop_rel, 3),
         y_rel = lead(growth_rel), y_abs = lead(growth_t), city_next = lead(city_growth_t),
         y_rel_2y = lead(growth_rel, 1) + lead(growth_rel, 2),
         contracts_origin = contracts, contracts_target = lead(contracts)) %>%   # contracts_target: weights/diagnostics only
  ungroup()

f_hist <- c("rel_g1", "rel_g2", "log_rent_rel")
f_full <- c(f_hist, "foreign_lvl", "foreign_chg", "unemp_lvl", "unemp_chg",
            "contracts_lvl", "contracts_chg", "pop_lvl", "pop_chg")
model_data <- panel_f %>% filter(target_year <= HOLDOUT) %>%
  filter(if_all(all_of(c("y_rel", "y_abs", "city_next", "growth_t", f_full)), is.finite)) %>%
  arrange(target_year, barri)
write_csv(count(model_data, target_year, name = "n"), file.path(TAB_DIR, "v2_sample_by_target_year.csv"))
print(count(model_data, target_year, name = "n"), n = Inf)
stopifnot(HOLDOUT %in% model_data$target_year, all(DEV_YEARS %in% model_data$target_year))

thin_tbl <- panel_f %>% filter(year < HOLDOUT) %>% group_by(barri) %>%
  summarise(mean_contracts = mean(contracts, na.rm = TRUE), .groups = "drop") %>%
  mutate(thin = mean_contracts <= quantile(mean_contracts, THIN_PCTL, na.rm = TRUE))
thin_barris <- thin_tbl$barri[thin_tbl$thin]

# ---- 3. Step 0 diagnostic: persistence of relative growth (years <= DIAG_END only) --
# Mean reversion would show as a negative rho. Is the 2-year horizon more persistent
# (i.e. less noisy) than the 1-year horizon? Uses no data after DIAG_END.
diag <- bind_rows(
  panel_f %>% filter(origin_year + 1 <= DIAG_END, is.finite(y_rel), is.finite(rel_g1)) %>%
    group_by(origin_year) %>% summarise(horizon = "1-year", n = n(),
                                        rho = cor(rel_g1, y_rel, method = "spearman"), .groups = "drop"),
  panel_f %>% filter(origin_year + 2 <= DIAG_END, is.finite(y_rel_2y), is.finite(rel_g1 + rel_g2)) %>%
    group_by(origin_year) %>% summarise(horizon = "2-year", n = n(),
                                        rho = cor(rel_g1 + rel_g2, y_rel_2y, method = "spearman"), .groups = "drop"))
write_csv(diag, file.path(TAB_DIR, "v2_diagnostic_persistence.csv")); print(diag, n = Inf)

# ---- 4. Rolling-origin forecasting ---------------------------------------------
MODELS <- c("Historical mean", "Last-year relative growth", "AR(1)",
            "OLS (history)", "LASSO (history)", "RF (history)",
            "OLS (history + socio)", "LASSO (history + socio)", "RF (history + socio)")

# Training-label precision weights (OLS/LASSO): a neighbourhood-year average based on
# few contracts is a noisy label. Weight = min contracts at the two rent endpoints,
# winsorised at the training 90th percentile. Test rows are never weighted.
make_w <- function(d) { w <- pmax(pmin(d$contracts_origin, d$contracts_target), 1)
w <- pmin(w, quantile(w, 0.9)); w / mean(w) }
Xm <- function(d, f) as.matrix(d[, f])

choose_lambda <- function(tr, feats) {   # chronological validation on the last INNER_VAL training years
  val_yrs <- tail(sort(unique(tr$target_year)), INNER_VAL)
  err <- map_dfr(val_yrs, function(u) {
    a <- tr %>% filter(target_year < u); b <- tr %>% filter(target_year == u)
    fit <- glmnet(Xm(a, feats), a$y_rel, alpha = 1, lambda = LAMBDA_GRID, weights = a$w)
    p <- predict(fit, newx = Xm(b, feats), s = LAMBDA_GRID)
    tibble(lambda = LAMBDA_GRID, sse = colSums((p - b$y_rel)^2), n = nrow(b))
  })
  err %>% group_by(lambda) %>% summarise(rmse = sqrt(sum(sse) / sum(n)), .groups = "drop") %>%
    arrange(rmse, desc(lambda)) %>% pull(lambda) %>% first()
}

fit_fold <- function(v) {
  tr <- model_data %>% filter(target_year < v); te <- model_data %>% filter(target_year == v)
  stopifnot(nrow(tr) > 0, nrow(te) > 0, n_distinct(tr$target_year) >= 4)
  tr$w <- make_w(tr)
  ols <- function(f) lm(reformulate(f, "y_rel"), data = tr, weights = w)
  las <- function(f) { lam <- choose_lambda(tr, f)
  list(fit = glmnet(Xm(tr, f), tr$y_rel, alpha = 1, lambda = LAMBDA_GRID, weights = tr$w), lambda = lam) }
  set.seed(SEED + v)
  rf <- function(f) randomForest(reformulate(f, "y_rel"), data = as.data.frame(tr), ntree = NTREE,
                                 mtry = max(1L, floor(length(f) / 3)), nodesize = RF_NODESIZE)
  l_h <- las(f_hist); l_f <- las(f_full); rf_f <- rf(f_full)
  pr <- function(l, f) as.numeric(predict(l$fit, newx = Xm(te, f), s = l$lambda))
  pred <- te %>% transmute(barri, target_year, y_rel, y_abs, city_next, growth_t,
                           city_hat = tr %>% distinct(origin_year, city_next) %>% summarise(m = mean(city_next)) %>% pull(m),
                           `Historical mean` = mean(tr$y_rel),
                           `Last-year relative growth` = rel_g1,
                           `AR(1)` = as.numeric(predict(ols("rel_g1"), newdata = te)),
                           `OLS (history)` = as.numeric(predict(ols(f_hist), newdata = te)),
                           `LASSO (history)` = pr(l_h, f_hist),
                           `RF (history)` = as.numeric(predict(rf(f_hist), newdata = te)),
                           `OLS (history + socio)` = as.numeric(predict(ols(f_full), newdata = te)),
                           `LASSO (history + socio)` = pr(l_f, f_full),
                           `RF (history + socio)` = as.numeric(predict(rf_f, newdata = te)))
  cf <- as.matrix(coef(l_f$fit, s = l_f$lambda))
  list(pred = pred,
       lambdas = tibble(target_year = v, set = c("history", "history + socio"), lambda = c(l_h$lambda, l_f$lambda)),
       lasso_coef = tibble(target_year = v, variable = rownames(cf), coefficient = as.numeric(cf)),
       rf_imp = tibble(target_year = v, variable = rownames(importance(rf_f)), IncMSE = importance(rf_f)[, 1]))
}
res <- map(c(DEV_YEARS, HOLDOUT), fit_fold)
write_csv(map_dfr(res, "lambdas"), file.path(TAB_DIR, "v2_lasso_lambdas.csv"))
write_csv(map_dfr(res, "lasso_coef"), file.path(TAB_DIR, "v2_lasso_coefficients_by_fold.csv"))
write_csv(map_dfr(res, "rf_imp"), file.path(TAB_DIR, "v2_rf_importance_by_fold.csv"))

pred <- map_dfr(res, "pred") %>%
  pivot_longer(all_of(MODELS), names_to = "model", values_to = "pred_rel") %>%
  mutate(model = factor(model, levels = MODELS), error = pred_rel - y_rel,
         period = factor(if_else(target_year == HOLDOUT, "Holdout", "Development"), levels = c("Development", "Holdout")))
write_csv(pred, file.path(TAB_DIR, "v2_predictions.csv"))

# ---- 5. Metrics (relative growth, pp) -------------------------------------------
rank_cor <- function(p, a) suppressWarnings(cor(p, a, method = "spearman"))
summ_year <- function(d) d %>% group_by(target_year, period, model) %>%
  summarise(n = n(), RMSE = sqrt(mean(error^2)), MAE = mean(abs(error)), bias = mean(error),
            rank_cor = rank_cor(pred_rel, y_rel), .groups = "drop") %>%
  group_by(target_year) %>% mutate(rmse_ratio = RMSE / RMSE[model == "Historical mean"]) %>% ungroup()
summ_period <- function(d) {
  yr <- summ_year(d)
  d %>% group_by(period, model) %>% summarise(n = n(), RMSE = sqrt(mean(error^2)), .groups = "drop") %>%
    group_by(period) %>% mutate(rmse_ratio = RMSE / RMSE[model == "Historical mean"]) %>% ungroup() %>%
    left_join(yr %>% group_by(period, model) %>%
                summarise(mean_rank_cor = mean(rank_cor), years_beating_mean = sum(rmse_ratio < 1), n_years = n(), .groups = "drop"),
              by = c("period", "model"))
}
by_year <- summ_year(pred); by_period <- summ_period(pred)
by_period_thin <- summ_period(pred %>% filter(!barri %in% thin_barris))
write_csv(by_year, file.path(TAB_DIR, "v2_metrics_by_year.csv"))
write_csv(by_period, file.path(TAB_DIR, "v2_metrics_summary.csv"))
write_csv(by_period_thin, file.path(TAB_DIR, "v2_metrics_summary_excl_thin.csv"))
print(by_period, n = Inf); print(by_period_thin, n = Inf)

# ---- 6. Absolute growth = city component + relative forecast ----------------------
# City component = expanding mean of past city-wide growth (only ~7-11 points: a
# benchmark, not a learned model). Errors split into city shock and neighbourhood part.
abs_long <- pred %>% mutate(
  pred_abs = if_else(model == "Last-year relative growth", growth_t, city_hat + pred_rel),
  error = pred_abs - y_abs,
  model = fct_recode(model, "Last-year growth (absolute)" = "Last-year relative growth"))
abs_summary <- abs_long %>% group_by(period, model) %>%
  summarise(n = n(), RMSE_abs = sqrt(mean(error^2)), MAE_abs = mean(abs(error)), bias_abs = mean(error), .groups = "drop")
write_csv(abs_summary, file.path(TAB_DIR, "v2_absolute_metrics.csv")); print(abs_summary, n = Inf)
city_tbl <- pred %>% filter(model == "Historical mean") %>% group_by(target_year) %>%
  summarise(city_actual = first(city_next), city_forecast = first(city_hat), .groups = "drop") %>%
  mutate(city_error = city_forecast - city_actual)
write_csv(city_tbl, file.path(TAB_DIR, "v2_city_component.csv")); print(city_tbl)

# ---- 7. Figures ----------------------------------------------------------------------
fig_a <- by_year %>% filter(model != "Historical mean") %>%
  ggplot(aes(target_year, rmse_ratio, colour = model, group = model)) +
  geom_hline(yintercept = 1, colour = "grey40", linetype = "dashed") +
  geom_line(linewidth = .8) + geom_point(aes(shape = period), size = 2.4) +
  scale_colour_brewer(palette = "Dark2") + scale_x_continuous(breaks = c(DEV_YEARS, HOLDOUT)) +
  labs(title = "Forecast error relative to the historical-mean benchmark", x = "Target year",
       y = "RMSE ratio (below 1 beats the benchmark)", colour = NULL, shape = NULL,
       caption = wrap("Relative neighbourhood rent growth, one year ahead. Models refit each year on earlier data. 2021-24 are development folds; 2025 is the clean holdout."))
save_fig(fig_a, "v2_rmse_ratio_by_year", w = 9, h = 5.5)

band <- 1.96 / sqrt(median(by_year$n))
fig_b <- by_year %>% filter(!is.na(rank_cor)) %>%
  ggplot(aes(target_year, rank_cor, colour = model, group = model)) +
  annotate("rect", xmin = -Inf, xmax = Inf, ymin = -band, ymax = band, fill = "grey85", alpha = .6) +
  geom_hline(yintercept = 0, colour = "grey40") + geom_line(linewidth = .8) + geom_point(aes(shape = period), size = 2.4) +
  scale_colour_brewer(palette = "Dark2") + scale_x_continuous(breaks = c(DEV_YEARS, HOLDOUT)) +
  labs(title = "Can the models rank neighbourhoods by next-year relative rent growth?",
       x = "Target year", y = "Spearman rank correlation, predicted vs actual", colour = NULL, shape = NULL,
       caption = wrap("Grey band: approximate range of correlations expected by chance with this many neighbourhoods."))
save_fig(fig_b, "v2_rank_correlation_by_year", w = 9, h = 5.5)

fig_c <- city_tbl %>% pivot_longer(c(city_actual, city_forecast), names_to = "series", values_to = "growth") %>%
  mutate(series = recode(series, city_actual = "Actual (mean of neighbourhoods)", city_forecast = "Forecast (expanding mean)")) %>%
  ggplot(aes(target_year, growth, colour = series)) + geom_hline(yintercept = 0, colour = "grey75") +
  geom_line(linewidth = 1) + geom_point(size = 2.4) + scale_x_continuous(breaks = c(DEV_YEARS, HOLDOUT)) +
  scale_colour_manual(values = c("#222222", "#B2182B")) +
  labs(title = "The city-wide component: nominal rent growth", x = "Target year", y = "Growth, %", colour = NULL,
       caption = wrap("City-wide swings dominate absolute forecast errors and are not learnable from a handful of annual observations."))
save_fig(fig_c, "v2_city_component", w = 8, h = 4.5)

message("Done. Tables in ", TAB_DIR, ", figures in ", FIG_DIR)
writeLines(capture.output(sessionInfo()), file.path(TAB_DIR, "v2_session_info.txt"))