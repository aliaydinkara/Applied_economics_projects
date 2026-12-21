# =============================================================================
# 05_econometrics.R -- What is associated with rental growth and deteriorating affordability?
# Input : panel.csv (01_build_panel.R); optional INCASOL workbook (district fixed effects only)
# Output: output/tables/v5_*.csv, output/figures/v5_*.png
#
# SCOPE: descriptive associations, NOT causal identification. Rents and neighbourhood
# composition are jointly determined (e.g. rising rents change who lives where).
#
# 1. Cross-section: annualised rent growth over a window on initial conditions and changes
#    (nested specifications on matched samples). Windows: 2013-2024 (no income) and 2015-2023 (income).
# 2. Panel: neighbourhood + year fixed effects (levels), first differences, first differences with
#    neighbourhood FE, lagged first differences. SEs clustered by neighbourhood.
# 3. Affordability: did rents outgrow per-capita income more in initially poorer neighbourhoods?
#    Rent / per-capita income is an INDICATIVE proxy, not a household rent burden.
#
# CONVENTIONS
#  * Outcomes use OBSERVED rents only (no imputed values); growth = 100 x change in log rent.
#  * Every regressor is standardised (z-score on the estimation sample): coefficients are changes
#    in the outcome per 1 SD of the regressor (SDs in v5_variable_sds.csv).
#  * Cross-section SEs: HC3. Panel SEs: clustered by neighbourhood. Nested specifications are
#    estimated on the SAME rows (the largest specification's complete cases).
#  * Education: category 5 = university/higher vocational; category 6 (unrecorded) is excluded from numerator and denominator.
#  * City-wide series (housing sales, CPI) are absorbed by year effects and are not used.
#    Age groups are excluded (definitions unverified). Specifications are fixed in advance.
# =============================================================================
library(tidyverse)
library(readxl)
# install.packages(c("sandwich", "lmtest"))  # run once if needed
library(sandwich)
library(lmtest)

# ---- 0. Config ---------------------------------------------------------------
PANEL_PATH <- c("data/panel.csv", "panel.csv")[file.exists(c("data/panel.csv", "panel.csv"))][1]
if (is.na(PANEL_PATH)) stop("panel.csv not found in ", getwd())
RENT_XLSX <- "anual_bcn_lloguer.xlsx"    # OPTIONAL: only used to build district fixed effects
FIG_DIR <- "output/figures"; TAB_DIR <- "output/tables"
walk(c(FIG_DIR, TAB_DIR), dir.create, recursive = TRUE, showWarnings = FALSE)
WIN_LONG <- c(2013L, 2024L); WIN_INC <- c(2015L, 2023L)
MIN_COV <- 0.80          # a year "covers" a variable if >= 80% of neighbourhoods have it
AVAIL <- 0.90            # a regressor enters a window only if >= 90% available at the needed years
THIN_PCTL <- 0.10        # lowest-volume decile of neighbourhoods (mean rental contracts) = "thin"
EDU_HIGH_LEVELS <- 5L; EDU_TOTAL_LEVELS <- 1:5   # category 5 = university/higher vocational; category 6 = unrecorded, excluded from numerator AND denominator
DISTRICT_SIZES <- c(4, 6, 8, 3, 6, 5, 11, 13, 7, 10)   # barris per district in code order (checked in v5_district_map.csv)

theme_set(theme_minimal(base_size = 12) +
            theme(plot.title.position = "plot", plot.title = element_text(face = "bold"),
                  plot.caption = element_text(colour = "grey40", hjust = 0, size = 9),
                  panel.grid.minor = element_blank(), legend.position = "bottom"))
wrap <- function(x, w = 95) str_wrap(x, w)
save_fig <- function(p, name, w = 9, h = 6)
  ggsave(file.path(FIG_DIR, paste0(name, ".png")), p, width = w, height = h, dpi = 300, bg = "white")
mean_na <- function(x) if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)

# ---- 1. Load, construct variables, audit ---------------------------------------------
panel <- read_csv(PANEL_PATH, show_col_types = FALSE) %>% arrange(barri, year)
required <- c("barri", "year", "rent_observed", "population", "contracts", "unemp_avg", "pop_nat_EU", "pop_nat_RestWorld")
if (length(setdiff(required, names(panel)))) stop("Missing panel columns: ", paste(setdiff(required, names(panel)), collapse = ", "))
for (nm in c("immigrants", "emigrants", "avg_inc", "gini_index", paste0("edu_lvl_", 1:6), "tourist_units"))
  if (!nm %in% names(panel)) { panel[[nm]] <- NA_real_; message("Column absent, set to NA: ", nm) }
stopifnot(!anyDuplicated(panel[c("barri", "year")]), all(panel$rent_observed > 0, na.rm = TRUE), all(panel$population > 0, na.rm = TRUE))

pf <- panel %>% mutate(
  log_rent = log(rent_observed),                                   # observed (non-imputed) rents only
  foreign_share = (pop_nat_EU + pop_nat_RestWorld) / population * 100,   # nationality, not birthplace
  unemp_per100 = unemp_avg / population * 100,                     # per RESIDENT, not a labour-force rate
  contracts_pk = contracts / population * 1000,                    # rental contracts per 1,000 residents
  log_pop = log(population),
  net_mig_pk = (immigrants - emigrants) / population * 1000,
  edu_total = rowSums(across(all_of(paste0("edu_lvl_", EDU_TOTAL_LEVELS)))),
  edu_high = rowSums(across(all_of(paste0("edu_lvl_", EDU_HIGH_LEVELS)))) / edu_total * 100,
  log_inc = log(avg_inc), tourist_pk = tourist_units / population * 1000)

AUDIT <- c("log_rent", "foreign_share", "unemp_per100", "contracts_pk", "log_pop", "net_mig_pk",
           "edu_high", "log_inc", "gini_index", "tourist_pk")
audit <- map_dfr(AUDIT, function(v) {
  cv <- pf %>% group_by(year) %>% summarise(c = mean(is.finite(.data[[v]])), .groups = "drop"); ok <- cv$year[cv$c >= MIN_COV]
  tibble(variable = v, years_covered = length(ok), first_year = if (length(ok)) min(ok) else NA_integer_,
         last_year = if (length(ok)) max(ok) else NA_integer_, mean_coverage = round(mean(cv$c), 2)) })
write_csv(audit, file.path(TAB_DIR, "v5_variable_audit.csv")); print(as.data.frame(audit), row.names = FALSE)
avail_vars <- function(vars, years)    # regressors with >= AVAIL availability across the given years
  vars[map_lgl(vars, ~ mean(is.finite(pf[[.x]][pf$year %in% years])) >= AVAIL)]

# Optional district membership (workbook codes) for district fixed effects
HAS_DIST <- FALSE; pf$district <- NA_integer_
if (file.exists(RENT_XLSX)) {
  norm_name <- function(x) x %>% str_squish() %>% str_replace_all("\\s*-\\s*AEI.*$", "") %>%
    stringi::stri_trans_general("Latin-ASCII") %>% str_to_lower() %>% str_replace_all("[^a-z0-9]", "")
  raw <- read_excel(RENT_XLSX, skip = 4, col_types = "text", .name_repair = "minimal"); names(raw)[1:2] <- c("code", "name")
  st <- which(str_detect(raw$name, "^Barris"))[1]
  dm <- raw %>% slice((st + 1):n()) %>% filter(!is.na(name), !is.na(suppressWarnings(as.integer(code)))) %>%
    transmute(barri_key = norm_name(name), code = as.integer(code))
  if (setequal(dm$code, 1:sum(DISTRICT_SIZES))) {
    dm <- dm %>% mutate(district = findInterval(code, c(0, cumsum(DISTRICT_SIZES)), left.open = TRUE))
    # Anchor check: well-known neighbourhoods must land in the right district (1 = Ciutat Vella ... 10 = Sant Marti)
    anchors <- tibble(barri_key = norm_name(c("el Raval", "la Sagrada Família", "el Poble Sec", "les Corts", "Sarrià",
                                              "la Vila de Gràcia", "el Carmel", "Ciutat Meridiana", "Sant Andreu", "el Poblenou")),
                      expected = 1:10)
    ck <- inner_join(dm, anchors, by = "barri_key")
    anchors_ok <- nrow(ck) >= 8 && all(ck$district == ck$expected)
    message(sprintf("District anchor check: %d/%d anchors found, mapping %s", nrow(ck), nrow(anchors), if (anchors_ok) "OK" else "FAILED"))
    if (anchors_ok) {
      pf <- pf %>% mutate(barri_key = norm_name(barri)) %>% select(-district) %>% left_join(select(dm, barri_key, district), by = "barri_key")
      if (!anyNA(pf$district)) { HAS_DIST <- TRUE
      write_csv(pf %>% distinct(barri, district) %>% group_by(district) %>%
                  summarise(n = n(), barris = paste(sort(barri), collapse = "; ")), file.path(TAB_DIR, "v5_district_map.csv")) }
    }
  }
}
message(if (HAS_DIST) "District fixed effects available (check v5_district_map.csv)" else "No district mapping: district-FE specifications skipped")
pf <- pf %>% group_by(barri) %>% mutate(contracts_mean = mean_na(contracts)) %>% ungroup() %>%
  mutate(thin = contracts_mean <= quantile(distinct(., barri, contracts_mean)$contracts_mean, THIN_PCTL, na.rm = TRUE),
         thin = coalesce(thin, FALSE))

# ---- 2. Helpers --------------------------------------------------------------------------
robust_vcov <- function(m) if (max(hatvalues(m)) > 0.99) vcovHC(m, type = "HC1") else vcovHC(m, type = "HC3")
tidy_fit <- function(m, vc, family, spec, df) {
  ct <- lmtest::coeftest(m, vcov. = vc); s <- summary(m)
  tibble(term = rownames(ct), estimate = ct[, 1], std.error = ct[, 2]) %>% filter(str_starts(term, "z_")) %>%
    mutate(t = estimate / std.error, p.value = 2 * pt(-abs(t), df), conf.low = estimate - qt(.975, df) * std.error,
           conf.high = estimate + qt(.975, df) * std.error, family = family, spec = spec, n = nobs(m),
           r2 = s$r.squared, adj_r2 = s$adj.r.squared, df_ci = df)
}
BASE_LAB <- c(log_rent = "log rent", foreign_share = "foreign-national share", unemp_per100 = "unemployed per 100 residents",
              contracts_pk = "rental contracts per 1,000", log_pop = "log population", net_mig_pk = "net migration per 1,000",
              edu_high = "university/higher-vocational share", log_inc = "log income per capita", gini_index = "Gini index",
              tourist_pk = "tourist units per 1,000",
              gap_same = "rent gap vs fundamentals (same-year baseline)", gap_pre = "rent gap vs fundamentals (earlier baseline)",
              inc_class = "initial income per capita")
label_term <- function(t) {
  t <- str_remove(t, "^z_"); pre <- ""
  if (str_starts(t, "dl_d_")) { t <- str_remove(t, "^dl_d_"); pre <- "Lagged change in " }
  else if (str_starts(t, "f_d_")) { t <- str_remove(t, "^f_d_"); pre <- "Next-year change in " }
  else if (str_starts(t, "d_")) { t <- str_remove(t, "^d_"); pre <- "Change in " }
  else if (str_starts(t, "avg_")) { t <- str_remove(t, "^avg_"); pre <- "Mean " }
  else if (str_ends(t, "_0")) { t <- str_remove(t, "_0$"); pre <- "Initial " }
  paste0(pre, if (t %in% names(BASE_LAB)) BASE_LAB[[t]] else t)
}
wide_table <- function(tt) {   # "estimate (se)" display table with stars, plus N and R-squared
  stars <- function(p) case_when(p < .01 ~ "***", p < .05 ~ "**", p < .1 ~ "*", TRUE ~ "")
  lv <- unique(tt$term); specs <- unique(tt$spec)
  long <- bind_rows(
    tt %>% transmute(ord = match(term, lv) * 2 - 1, row = map_chr(term, label_term), spec, cell = sprintf("%.3f%s", estimate, stars(p.value))),
    tt %>% transmute(ord = match(term, lv) * 2, row = "", spec, cell = sprintf("(%.3f)", std.error)))
  wide <- long %>% pivot_wider(names_from = spec, values_from = cell, values_fill = "") %>% arrange(ord) %>% select(-ord)
  foot <- tt %>% group_by(spec) %>% summarise(N = as.character(first(n)), `R-squared` = sprintf("%.3f", first(r2)), .groups = "drop") %>%
    pivot_longer(-spec, names_to = "row", values_to = "cell") %>% pivot_wider(names_from = spec, values_from = cell)
  bind_rows(wide, foot)[, c("row", specs)]
}
export <- function(tt, name) {
  write_csv(tt, file.path(TAB_DIR, paste0("v5_", name, "_long.csv")))
  w <- wide_table(tt); write_csv(w, file.path(TAB_DIR, paste0("v5_", name, "_table.csv")))
  message("\n== ", name); print(as.data.frame(w), row.names = FALSE); invisible(w)
}

# ---- 3. Cross-section: long-run rent growth ------------------------------------------------
# Unit = neighbourhood. y = annualised growth (%/yr) of observed rents between window endpoints
# (k_end = 2 averages the two years at each end). Initial conditions at the first year; changes
# over the window; migration as the window mean.
build_xs <- function(start, end, lvl = character(), chg = character(), avg = character(), k_end = 1L) {
  ys <- start:(start + k_end - 1); ye <- (end - k_end + 1):end
  r <- pf %>% group_by(barri) %>% summarise(lr0 = mean_na(log_rent[year %in% ys]), lr1 = mean_na(log_rent[year %in% ye]),
                                            contracts_win = mean_na(contracts[year >= start & year <= end]), .groups = "drop") %>%
    mutate(y_pa = 100 * (lr1 - lr0) / ((end - (k_end - 1) / 2) - (start + (k_end - 1) / 2)))
  v0 <- unique(c(lvl, chg))
  x0 <- pf %>% filter(year == start) %>% select(barri, district, thin, all_of(v0)) %>% rename_with(~ paste0(.x, "_0"), all_of(v0))
  x1 <- pf %>% filter(year == end) %>% select(barri, all_of(chg)) %>% rename_with(~ paste0(.x, "_1"), all_of(chg))
  d <- r %>% left_join(x0, by = "barri") %>% left_join(x1, by = "barri")
  for (v in chg) d[[paste0("d_", v)]] <- d[[paste0(v, "_1")]] - d[[paste0(v, "_0")]]
  if (length(avg)) d <- d %>% left_join(pf %>% filter(year >= start, year <= end) %>% group_by(barri) %>%
                                          summarise(across(all_of(avg), mean_na, .names = "avg_{.col}"), .groups = "drop"), by = "barri")
  d
}
cum_specs <- function(prefix, groups, with_fe = HAS_DIST) {   # cumulative nested specs; last = last + district FE
  groups <- compact(groups[map_lgl(groups, ~ length(.x) > 0)])
  s <- map(seq_along(groups), ~ unlist(groups[seq_len(.x)])); names(s) <- paste0(prefix, seq_along(s))
  if (with_fe) s[[paste0(prefix, length(s) + 1)]] <- s[[length(s)]]
  attr(s, "fe") <- if (with_fe) names(s)[length(s)] else NULL
  s
}
run_xs <- function(d, specs, family, y = "y_pa", drop_thin = FALSE, fe = attr(specs, "fe")) {
  terms_all <- unique(unlist(specs))
  d <- d %>% filter(if_all(all_of(c(y, terms_all)), is.finite)); if (HAS_DIST) d <- d %>% filter(!is.na(district))
  if (drop_thin) d <- d %>% filter(!thin)
  zs <- d %>% mutate(across(all_of(terms_all), ~ as.numeric(scale(.x)), .names = "z_{.col}"))
  sds <- tibble(variable = terms_all, sd = map_dbl(terms_all, ~ sd(d[[.x]])), family = family)
  fits <- map_dfr(names(specs), function(s) {
    rhs <- paste0("z_", specs[[s]]); if (s %in% fe) rhs <- c(rhs, "factor(district)")
    m <- lm(reformulate(rhs, y), data = zs); tidy_fit(m, robust_vcov(m), family, s, m$df.residual) })
  attr(fits, "sds") <- sds; attr(fits, "n") <- nrow(d); fits
}
xs_all <- list(); sd_all <- list(); sample_log <- list()
add_xs <- function(res, label, window) { xs_all[[label]] <<- res; sd_all[[label]] <<- attr(res, "sds")
sample_log[[label]] <<- tibble(label = label, window = window, n_neighbourhoods = attr(res, "n")) }

# 3a. Long window (no income)
lvl_L <- avail_vars(c("foreign_share", "unemp_per100", "contracts_pk", "log_pop", "edu_high"), WIN_LONG[1])
chg_L <- avail_vars(c("foreign_share", "unemp_per100", "contracts_pk", "log_pop"), WIN_LONG)
avg_L <- avail_vars("net_mig_pk", WIN_LONG[1]:WIN_LONG[2])
message("Long window regressors -- initial: ", paste(lvl_L, collapse = ", "), " | changes: ", paste(chg_L, collapse = ", "), " | mean: ", paste(avg_L, collapse = ", "))
specs_L <- cum_specs("L", list("log_rent_0", character(), paste0(lvl_L, "_0"), c(paste0("d_", chg_L), paste0("avg_", avg_L))))
dL <- build_xs(WIN_LONG[1], WIN_LONG[2], lvl = c("log_rent", lvl_L), chg = chg_L, avg = avg_L)
xs_L <- run_xs(dL, specs_L, "main"); add_xs(xs_L, "long_main", paste(WIN_LONG, collapse = "-"))
final_L <- names(specs_L)[length(specs_L) - HAS_DIST]; fe_L <- attr(specs_L, "fe"); fe_I <- NULL
add_xs(run_xs(dL, specs_L[c(final_L, fe_L)], "excl_thin", drop_thin = TRUE, fe = fe_L), "long_thin", paste(WIN_LONG, collapse = "-"))
dL2 <- build_xs(WIN_LONG[1], WIN_LONG[2], lvl = c("log_rent", lvl_L), chg = chg_L, avg = avg_L, k_end = 2L)
add_xs(run_xs(dL2, specs_L[c(final_L, fe_L)], "avg_endpoints", fe = fe_L), "long_avg", paste(WIN_LONG, collapse = "-"))
export(xs_L, "xs_long_window")

# 3b. Income window
has_income <- length(avail_vars("log_inc", WIN_INC)) == 1
if (has_income) {
  inc_lvl <- avail_vars(c("log_inc", "gini_index"), WIN_INC[1]); inc_chg <- avail_vars(c("log_inc", "gini_index"), WIN_INC)
  lvl_I <- avail_vars(c("foreign_share", "unemp_per100", "contracts_pk", "log_pop", "edu_high"), WIN_INC[1])
  chg_I <- avail_vars(c("foreign_share", "unemp_per100", "contracts_pk", "log_pop"), WIN_INC)
  avg_I <- avail_vars("net_mig_pk", WIN_INC[1]:WIN_INC[2])
  specs_I <- cum_specs("I", list("log_rent_0", paste0(inc_lvl, "_0"), paste0(lvl_I, "_0"),
                                 c(paste0("d_", c(inc_chg, chg_I)), paste0("avg_", avg_I))))
  dI <- build_xs(WIN_INC[1], WIN_INC[2], lvl = c("log_rent", inc_lvl, lvl_I), chg = unique(c(inc_chg, chg_I)), avg = avg_I)
  xs_I <- run_xs(dI, specs_I, "main"); add_xs(xs_I, "income_main", paste(WIN_INC, collapse = "-"))
  final_I <- names(specs_I)[length(specs_I) - HAS_DIST]; fe_I <- attr(specs_I, "fe")
  add_xs(run_xs(dI, specs_I[c(final_I, fe_I)], "excl_thin", drop_thin = TRUE, fe = fe_I), "income_thin", paste(WIN_INC, collapse = "-"))
  dI2 <- build_xs(WIN_INC[1], WIN_INC[2], lvl = c("log_rent", inc_lvl, lvl_I), chg = unique(c(inc_chg, chg_I)), avg = avg_I, k_end = 2L)
  add_xs(run_xs(dI2, specs_I[c(final_I, fe_I)], "avg_endpoints", fe = fe_I), "income_avg", paste(WIN_INC, collapse = "-"))
  export(xs_I, "xs_income_window")
} else message("Income not available at the window endpoints: income-window specifications skipped")

# 3c. Tourism supplement (own, shorter window): same controls with and without tourism, matched rows
tw <- audit %>% filter(variable == "tourist_pk")
if (!is.na(tw$first_year) && tw$years_covered >= 5 && (tw$last_year - tw$first_year) >= 4) {
  lvl_T <- avail_vars(c("foreign_share", "unemp_per100", "contracts_pk", "log_pop"), tw$first_year)
  chg_T <- avail_vars(c("foreign_share", "unemp_per100", "contracts_pk", "log_pop"), c(tw$first_year, tw$last_year))
  avg_T <- avail_vars("net_mig_pk", tw$first_year:tw$last_year)
  ctrl <- c("log_rent_0", paste0(lvl_T, "_0"), paste0("d_", chg_T), paste0("avg_", avg_T))
  specs_T <- list(T1 = ctrl, T2 = c(ctrl, "tourist_pk_0", "d_tourist_pk"))
  dT <- build_xs(tw$first_year, tw$last_year, lvl = c("log_rent", lvl_T, "tourist_pk"), chg = c(chg_T, "tourist_pk"), avg = avg_T)
  xs_T <- run_xs(dT, specs_T, "main"); add_xs(xs_T, "tourism", paste(tw$first_year, tw$last_year, sep = "-"))
  export(xs_T, "xs_tourism_window")
} else message("Tourism coverage too short: tourism supplement skipped")
write_csv(bind_rows(sd_all, .id = "analysis"), file.path(TAB_DIR, "v5_variable_sds.csv"))
write_csv(bind_rows(sample_log), file.path(TAB_DIR, "v5_xs_samples.csv"))

# ---- 4. Panel regressions ---------------------------------------------------------------------
# Outcome types: levels (100 x log rent; neighbourhood + year FE); fd (growth on contemporaneous
# changes; year FE); fd_fe (adds neighbourhood FE = neighbourhood-specific growth trends);
# fd_lag (growth on LAGGED changes: predetermined regressors). Clustered by neighbourhood.
core <- c("foreign_share", "unemp_per100", "log_pop")
mkt <- c("contracts_pk", "net_mig_pk")
usable <- function(v) v[map_lgl(v, ~ mean(is.finite(pf[[.x]])) >= 0.5)]
core <- usable(core); mkt <- usable(mkt); base_all <- c(core, mkt)
pgroups <- list(
  G1_full = list(base = core, adds = list(mkt)),
  G2_education = list(base = base_all, adds = list("edu_high")),
  G3_income = list(base = base_all, adds = list("log_inc", "gini_index")),
  G4_tourism = list(base = base_all, adds = list("tourist_pk")))
pgroups <- map(pgroups, function(g) { g$adds <- compact(map(g$adds, usable)); g$adds <- g$adds[map_lgl(g$adds, ~ length(.x) > 0)]; g }) %>%
  keep(~ length(.x$adds) > 0 && length(.x$base) > 0)
panel_data <- function(vars) pf %>% group_by(barri) %>% arrange(year) %>%
  mutate(y_lev = 100 * log_rent, y_gr = 100 * (log_rent - lag(log_rent)),
         across(all_of(vars), ~ .x - lag(.x), .names = "d_{.col}")) %>%
  mutate(across(all_of(paste0("d_", vars)), ~ lag(.x), .names = "dl_{.col}")) %>% ungroup()
TYPES <- list(levels = list(y = "y_lev", pre = "", fe = c("barri", "year")), fd = list(y = "y_gr", pre = "d_", fe = "year"),
              fd_fe = list(y = "y_gr", pre = "d_", fe = c("barri", "year")), fd_lag = list(y = "y_gr", pre = "dl_d_", fe = "year"))
run_panel <- function(d, y, specs, fe, family) {
  terms_all <- unique(unlist(specs)); zs <- d %>% mutate(across(all_of(terms_all), ~ as.numeric(scale(.x)), .names = "z_{.col}"))
  fe_rhs <- paste0("factor(", fe, ")"); m0 <- lm(reformulate(fe_rhs, y), data = zs); G <- n_distinct(zs$barri)
  map_dfr(names(specs), function(s) {
    m <- lm(reformulate(c(paste0("z_", specs[[s]]), fe_rhs), y), data = zs)
    pj <- tryCatch(lmtest::waldtest(m0, m, vcov = function(x) vcovCL(x, cluster = zs$barri, type = "HC1"), test = "F")$`Pr(>F)`[2], error = function(e) NA_real_)
    tidy_fit(m, vcovCL(m, cluster = zs$barri, type = "HC1"), family, s, G - 1) %>%
      mutate(r2_fe_only = summary(m0)$r.squared, r2_increment = r2 - r2_fe_only,      # R2 gained over fixed effects alone
             r2_within_x = 1 - deviance(m) / deviance(m0),                            # share of FE-residual variance explained by X
             p_joint_x = pj, clusters = G, years = paste(range(zs$year), collapse = "-")) })
}
panel_all <- list(); psample <- list()
for (g in names(pgroups)) for (tp in names(TYPES)) {
  cfg <- TYPES[[tp]]; vars_g <- unique(c(pgroups[[g]]$base, unlist(pgroups[[g]]$adds)))
  d <- panel_data(vars_g); steps <- c(list(pgroups[[g]]$base), pgroups[[g]]$adds)
  specs <- map(seq_along(steps), ~ paste0(cfg$pre, unlist(steps[seq_len(.x)]))); names(specs) <- paste0(substr(g, 1, 2), seq_along(specs) - 1)
  d <- d %>% filter(if_all(all_of(c(cfg$y, unique(unlist(specs)))), is.finite))
  if (n_distinct(d$year) < 4 || n_distinct(d$barri) < 30) { message("Skipping ", g, "/", tp, ": too little data"); next }
  res <- run_panel(d, cfg$y, specs, cfg$fe, "main") %>% mutate(group = g, type = tp)
  res_t <- run_panel(filter(d, !thin), cfg$y, specs[length(specs)], cfg$fe, "excl_thin") %>% mutate(group = g, type = tp)
  panel_all[[paste(g, tp)]] <- bind_rows(res, res_t)
  psample[[paste(g, tp)]] <- tibble(group = g, type = tp, obs = nrow(d), neighbourhoods = n_distinct(d$barri),
                                    years = paste(range(d$year), collapse = "-"), spec_last = names(specs)[length(specs)])
}
panel_all <- bind_rows(panel_all); write_csv(bind_rows(psample), file.path(TAB_DIR, "v5_panel_samples.csv"))
write_csv(panel_all %>% distinct(group, type, family, spec, n, clusters, years, r2, r2_fe_only, r2_increment, r2_within_x, p_joint_x),
          file.path(TAB_DIR, "v5_panel_incremental_r2.csv"))
for (tp in names(TYPES)) {
  tt <- panel_all %>% filter(type == tp, family == "main")
  if (nrow(tt)) { write_csv(panel_all %>% filter(type == tp), file.path(TAB_DIR, paste0("v5_panel_", tp, "_long.csv")))
    for (g in unique(tt$group)) export(tt %>% filter(group == g), paste0("panel_", tp, "_", g)) }
}

# ---- 5. Affordability: did rents outgrow incomes more in poorer neighbourhoods? ---------------------
if (has_income) {
  v_all <- avail_vars(c("unemp_per100", "foreign_share", "edu_high"), WIN_INC[1])
  af <- build_xs(WIN_INC[1], WIN_INC[2], lvl = c("log_rent", "log_inc", v_all), chg = c("log_rent", "log_inc")) %>%
    mutate(d_rent = 100 * d_log_rent, d_inc = 100 * d_log_inc, gap = d_rent - d_inc,
           ratio0 = 1200 * exp(log_rent_0 - log_inc_0), ratio1 = 1200 * exp(log_rent_1 - log_inc_1), d_ratio_pp = ratio1 - ratio0)
  specs_A <- cum_specs("A", list("log_inc_0", paste0(v_all, "_0"), "log_rent_0"))
  outs <- c(rent = "d_rent", income = "d_inc", gap = "gap", ratio_pp = "d_ratio_pp")
  aff <- imap_dfr(outs, function(y, nm) run_xs(af, specs_A, paste0("afford_", nm), y = y) %>% mutate(outcome = nm))
  fin_A <- names(specs_A)[length(specs_A) - HAS_DIST]
  aff_thin <- run_xs(af, specs_A[c(fin_A, attr(specs_A, "fe"))], "afford_gap_excl_thin", y = "gap", drop_thin = TRUE, fe = attr(specs_A, "fe")) %>% mutate(outcome = "gap")
  write_csv(bind_rows(aff, aff_thin), file.path(TAB_DIR, "v5_afford_long.csv"))
  for (nm in names(outs)) export(aff %>% filter(outcome == nm), paste0("afford_", nm))
  decomp <- aff %>% filter(term == "z_log_inc_0") %>% select(outcome, spec, estimate, std.error, conf.low, conf.high, p.value, n)
  write_csv(decomp, file.path(TAB_DIR, "v5_afford_decomposition.csv")); message("\n== Initial income coefficient by outcome"); print(as.data.frame(decomp %>% mutate(across(where(is.numeric), ~ round(.x, 3)))), row.names = FALSE)
  afc <- af %>% filter(is.finite(gap), is.finite(log_inc_0))
  write_csv(tibble(n = nrow(afc), share_gap_positive = mean(afc$gap > 0), median_gap_log_points = median(afc$gap),
                   median_rent_growth = median(afc$d_rent), median_income_growth = median(afc$d_inc),
                   median_ratio0_pct = median(afc$ratio0, na.rm = TRUE), median_ratio1_pct = median(afc$ratio1, na.rm = TRUE)),
            file.path(TAB_DIR, "v5_afford_summary.csv"))
  vul_terms <- intersect(c("log_inc_0", "unemp_per100_0", "edu_high_0"), names(afc))
  afc <- afc %>% mutate(vuln = rowMeans(cbind(-scale(log_inc_0), if ("unemp_per100_0" %in% vul_terms) scale(unemp_per100_0),
                                              if ("edu_high_0" %in% vul_terms) -scale(edu_high_0)), na.rm = TRUE),
                        inc_q = ntile(log_inc_0, 5))
  qt_tbl <- afc %>% pivot_longer(c(d_rent, d_inc, gap), names_to = "measure", values_to = "val") %>% group_by(inc_q, measure) %>%
    summarise(n = n(), mean = mean(val), se = sd(val) / sqrt(n), .groups = "drop") %>%
    mutate(lo = mean - qt(.975, n - 1) * se, hi = mean + qt(.975, n - 1) * se,
           measure = recode(measure, d_rent = "Rent growth", d_inc = "Income growth", gap = "Gap (rent minus income)"))
  write_csv(qt_tbl, file.path(TAB_DIR, "v5_afford_by_income_quintile.csv"))
}

# ---- 6. Figures ------------------------------------------------------------------------------------------
lab_df <- function(d) d %>% mutate(label = map_chr(term, label_term))
fin_spec <- list(long = c(names(specs_L)[length(specs_L) - HAS_DIST], fe_L), income = if (has_income) c(names(specs_I)[length(specs_I) - HAS_DIST], fe_I))
xs_fig <- bind_rows(imap(xs_all, ~ mutate(.x, analysis = .y))) %>%
  filter(analysis %in% c("long_main", "long_thin", "long_avg", "income_main", "income_thin", "income_avg")) %>%
  mutate(win = if_else(str_starts(analysis, "long"), "long", "income")) %>% filter(map2_lgl(spec, win, ~ .x %in% fin_spec[[.y]])) %>%
  mutate(window = if_else(win == "long", "2013-2024 (no income)", "2015-2023 (with income)"),
         fe_label = if_else(spec %in% c(fe_L, fe_I), "With district fixed effects", "No district fixed effects"),
         version = recode(family, main = "Main", excl_thin = "Excluding thin markets", avg_endpoints = "2-year averaged endpoints")) %>% lab_df()
fig1 <- ggplot(xs_fig, aes(estimate, fct_rev(fct_inorder(label)), colour = version, shape = version)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey40") +
  geom_pointrange(aes(xmin = conf.low, xmax = conf.high), position = position_dodge(width = .6), size = .3) +
  facet_grid(window ~ fe_label, scales = "free", space = "free_y") + scale_colour_brewer(palette = "Dark2") +
  labs(title = "Cross-section: associations with annualised rent growth", x = "Coefficient (pp of annual rent growth per 1 SD), 95% CI (HC3)",
       y = NULL, colour = NULL, shape = NULL,
       caption = wrap("Most complete specification in each window, without (left) and with (right) district fixed effects. Descriptive associations, not causal effects."))
save_fig(fig1, "v5_cross_section_coefficients", w = 12, h = 6.5)

pf_fig <- panel_all %>% filter(family == "main", group %in% c("G1_full", "G3_income")) %>%
  group_by(group, type) %>% filter(spec == max(spec)) %>% ungroup() %>% lab_df() %>%
  mutate(type = recode(type, levels = "Levels (neighbourhood + year FE)", fd = "First difference (year FE)",
                       fd_fe = "First difference + neighbourhood FE", fd_lag = "Lagged first difference"),
         group = recode(group, G1_full = "Full window", G3_income = "Income window"))
fig2 <- ggplot(pf_fig, aes(estimate, fct_rev(fct_inorder(label)), colour = group)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey40") +
  geom_pointrange(aes(xmin = conf.low, xmax = conf.high), position = position_dodge(width = .6), size = .35) +
  facet_wrap(~ type, scales = "free_x", nrow = 1) + scale_colour_brewer(palette = "Set1") +
  labs(title = "Panel regressions: within-neighbourhood associations", x = "Coefficient per 1 SD (levels: log points of rent; growth: pp), 95% CI clustered by neighbourhood",
       y = NULL, colour = NULL, caption = wrap("Largest specification in each group; year effects absorb city-wide shocks. Associations, not causal effects."))
save_fig(fig2, "v5_panel_coefficients", w = 14, h = 5.5)

if (has_income) {
  fig3 <- ggplot(afc, aes(exp(log_inc_0), gap)) + geom_hline(yintercept = 0, colour = "grey60") +
    geom_point(aes(shape = thin), size = 2, alpha = .8) + scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 1), labels = c("Adequate contract base", "Thin market"), name = NULL) +
    geom_smooth(method = "loess", formula = y ~ x, se = TRUE, colour = "#B2182B", fill = "#B2182B", alpha = .12) +
    geom_text(data = ~ slice_max(.x, gap, n = 4), aes(label = barri), size = 2.8, vjust = -.7, check_overlap = TRUE) +
    scale_x_continuous(labels = scales::comma) +
    labs(title = sprintf("Rent growth minus income growth by neighbourhood, %d-%d", WIN_INC[1], WIN_INC[2]),
         x = "Initial gross income per capita (EUR)", y = "Log points (100 x change in log rent minus change in log income)",
         caption = wrap("Per-capita income is not household income; rents are neighbourhood averages. Indicative affordability proxy. Income measured with error can create a mechanical negative slope."))
  save_fig(fig3, "v5_affordability_scatter", w = 9, h = 6)
  fig4 <- ggplot(qt_tbl, aes(factor(inc_q), mean, fill = measure)) + geom_hline(yintercept = 0) +
    geom_col(position = position_dodge(.8), width = .75) + geom_errorbar(aes(ymin = lo, ymax = hi), position = position_dodge(.8), width = .25) +
    scale_fill_manual(values = c("Rent growth" = "#B2182B", "Income growth" = "#2166AC", "Gap (rent minus income)" = "#444444")) +
    labs(title = "Rent and income growth by initial income quintile", x = "Initial income quintile (1 = poorest)",
         y = "Mean change in log points (x100), 95% CI", fill = NULL,
         caption = wrap("Quintiles of initial per-capita income across neighbourhoods; indicative proxy, not household rent burden."))
  save_fig(fig4, "v5_affordability_by_income_quintile", w = 9, h = 5.5)
}
message("Done. Tables in ", TAB_DIR, ", figures in ", FIG_DIR)
writeLines(capture.output(sessionInfo()), file.path(TAB_DIR, "v5_session_info.txt"))