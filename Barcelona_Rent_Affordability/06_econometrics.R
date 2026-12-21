# =============================================================================
# 06_econometrics_final.R -- Final econometric round (builds on 05_econometrics.R)
# Run from the project directory. Sources 05_econometrics.R if its objects are not loaded.
# Output: output/tables/v6_*.csv, output/figures/v6_*.png
#
# SCOPE: descriptive and non-causal. Each block answers one pre-stated question:
#  1. Multicollinearity vs time period: identical nested specifications over 2013-24 (no income),
#     2015-23 (no income) and 2015-23 (with income), the last two on the SAME rows, plus VIFs.
#  2. Conditional convergence using an EARLIER, non-overlapping rent baseline (2013-14) to reduce
#     mechanical regression to the mean.
#  3. Were neighbourhoods that were cheap relative to their socioeconomic characteristics repriced faster?
#  4. Affordability: rent-minus-income growth gaps by initial-income quintile, contrasts, thin-market
#     and endpoint sensitivity, rent-to-income levels, and classification on earlier income.
#  5. Panel: the positive lagged income-growth coefficient on matched temporal samples, with
#     neighbourhood + year fixed effects, thin-market sensitivity and a lead/lag timing check.
# Specifications are fixed in advance; with this many comparisons a few spurious hits are expected,
# so rely on consistency across versions rather than individual p-values.
# =============================================================================
# Re-source 05 unless the CURRENT version of its functions is already loaded (guards against stale objects from an older session)
if (!exists("pf") || !exists("run_xs") || !("fe" %in% names(formals(run_xs)))) source("05_econometrics.R")
stopifnot(has_income)
stars <- function(p) case_when(p < .01 ~ "***", p < .05 ~ "**", p < .1 ~ "*", TRUE ~ "")

# ---- 1. Windows: multicollinearity vs time period -------------------------------------------
terms_I <- unique(unlist(specs_I))
dI_m <- dI %>% filter(if_all(all_of(c("y_pa", terms_I)), is.finite)); if (HAS_DIST) dI_m <- dI_m %>% filter(!is.na(district))
specs_N <- cum_specs("N", list("log_rent_0", character(), paste0(lvl_I, "_0"), c(paste0("d_", chg_I), paste0("avg_", avg_I))))
res_N <- run_xs(dI_m, specs_N, "2015-23 without income")
res_Iw <- run_xs(dI_m, specs_I, "2015-23 with income")
pick <- function(res, specs, design) {
  fin <- names(specs)[length(specs) - HAS_DIST]; fe <- attr(specs, "fe")
  res %>% filter(spec %in% c(fin, fe)) %>% mutate(design = design, version = if_else(spec %in% fe, "With district FE", "No district FE")) }
win_cmp <- bind_rows(pick(xs_L, specs_L, "2013-24 without income"), pick(res_N, specs_N, "2015-23 without income"),
                     pick(res_Iw, specs_I, "2015-23 with income"))
write_csv(win_cmp, file.path(TAB_DIR, "v6_window_comparison_long.csv"))
wc <- win_cmp %>% mutate(label = map_chr(term, label_term), cell = sprintf("%.3f%s (%.3f)", estimate, stars(p.value), std.error),
                         col = paste(design, version, sep = " | ")) %>%
  select(label, col, cell) %>% pivot_wider(names_from = col, values_from = cell, values_fill = "")
write_csv(wc, file.path(TAB_DIR, "v6_window_comparison_table.csv")); message("\n== Window comparison (est (se))"); print(as.data.frame(wc), row.names = FALSE)
write_csv(win_cmp %>% group_by(design, version) %>% summarise(N = first(n), R2 = first(r2), .groups = "drop"), file.path(TAB_DIR, "v6_window_comparison_fit.csv"))

init_terms <- intersect(terms_I, c("log_rent_0", paste0(c("log_inc", "gini_index", lvl_I), "_0")))
vif_for <- function(vars) map_dbl(vars, ~ { r2 <- summary(lm(reformulate(setdiff(vars, .x), .x), data = dI_m))$r.squared; 1 / (1 - r2) })
vif_tbl <- bind_rows(tibble(set = "with income", variable = init_terms, VIF = vif_for(init_terms)),
                     tibble(set = "without income", variable = setdiff(init_terms, c("log_inc_0", "gini_index_0")),
                            VIF = vif_for(setdiff(init_terms, c("log_inc_0", "gini_index_0"))))) %>% mutate(label = map_chr(variable, label_term))
write_csv(vif_tbl, file.path(TAB_DIR, "v6_collinearity_vif.csv"))
write_csv(as_tibble(round(cor(dI_m[init_terms]), 3), rownames = NULL) %>% mutate(variable = init_terms, .before = 1), file.path(TAB_DIR, "v6_collinearity_corr.csv"))
print(as.data.frame(vif_tbl %>% mutate(VIF = round(VIF, 1))), row.names = FALSE)

# ---- 2. Convergence with an earlier, non-overlapping baseline ---------------------------------------------
# Growth is measured from the start-year rent; if that year's rent has measurement error it enters both the outcome
# (negatively) and a same-year baseline regressor, mechanically biasing the convergence coefficient downward.
# The earlier baseline (mean log rent 2013-14) does not share that error.
pre <- pf %>% filter(year %in% 2013:2014) %>% group_by(barri) %>% summarise(log_rent_pre = mean_na(log_rent), .groups = "drop")
dC <- dI_m %>% left_join(pre, by = "barri")
ctl <- paste0(lvl_I, "_0"); inc0 <- paste0(inc_lvl, "_0")
specs_C <- list(C1 = "log_rent_0", C2 = "log_rent_pre", C3 = c("log_rent_0", ctl), C4 = c("log_rent_pre", ctl),
                C5 = c("log_rent_0", ctl, inc0), C6 = c("log_rent_pre", ctl, inc0))
if (HAS_DIST) { specs_C$C7 <- specs_C$C6; attr(specs_C, "fe") <- "C7" }
conv <- run_xs(dC, specs_C, "convergence")
conv_thin <- run_xs(dC, specs_C["C6"], "excl_thin", drop_thin = TRUE, fe = NULL)
write_csv(bind_rows(conv, conv_thin), file.path(TAB_DIR, "v6_convergence_long.csv"))
export(conv, "convergence")
conv_key <- bind_rows(conv, conv_thin) %>% filter(term %in% c("z_log_rent_0", "z_log_rent_pre")) %>%
  transmute(family, spec, baseline = if_else(term == "z_log_rent_pre", "Earlier baseline (2013-14)", "Same-year baseline (2015)"), estimate, std.error, p.value, n)
write_csv(conv_key, file.path(TAB_DIR, "v6_convergence_key.csv"))

# ---- 3. Initially cheap relative to fundamentals? -----------------------------------------------------------
fund <- intersect(c("log_inc_0", "edu_high_0", "unemp_per100_0", "foreign_share_0", "log_pop_0"), names(dC))
dR <- dC %>% filter(if_all(all_of(c("y_pa", "log_rent_0", "log_rent_pre", fund)), is.finite))
m_same <- lm(reformulate(fund, "log_rent_0"), dR); m_pre <- lm(reformulate(fund, "log_rent_pre"), dR)
dR <- dR %>% mutate(gap_same = resid(m_same), gap_pre = resid(m_pre),   # negative = cheap relative to fundamentals
                    z_gap_same = as.numeric(scale(gap_same)), z_gap_pre = as.numeric(scale(gap_pre)))
write_csv(tibble(baseline = c("same-year (2015)", "earlier (2013-14)"), r2_fundamentals = c(summary(m_same)$r.squared, summary(m_pre)$r.squared),
                 residual_sd_log_points = c(sd(dR$gap_same), sd(dR$gap_pre)), n = nrow(dR)), file.path(TAB_DIR, "v6_repricing_fundamentals_fit.csv"))
dR2 <- build_xs(WIN_INC[1], WIN_INC[2], lvl = "log_rent", chg = "log_rent", k_end = 2L) %>% select(barri, y_pa_avg = y_pa)
dR <- left_join(dR, dR2, by = "barri")
fit_simple <- function(d, y, rhs, family, spec, fe = FALSE) {
  d <- d %>% filter(if_all(all_of(c(y, rhs)), is.finite)); if (fe) d <- d %>% filter(!is.na(district))
  m <- lm(reformulate(c(rhs, if (fe) "factor(district)"), y), data = d); tidy_fit(m, robust_vcov(m), family, spec, m$df.residual) }
repr <- bind_rows(
  fit_simple(dR, "y_pa", "z_gap_same", "repricing", "R1: same-year baseline"),
  fit_simple(dR, "y_pa", "z_gap_pre", "repricing", "R2: earlier baseline"),
  if (HAS_DIST) fit_simple(dR, "y_pa", "z_gap_pre", "repricing", "R3: earlier baseline + district FE", fe = TRUE),
  fit_simple(filter(dR, !thin), "y_pa", "z_gap_pre", "repricing", "R4: earlier baseline, excl. thin"),
  fit_simple(dR, "y_pa_avg", "z_gap_pre", "repricing", "R5: earlier baseline, 2-yr averaged endpoints"))
write_csv(repr, file.path(TAB_DIR, "v6_repricing_long.csv")); export(repr, "repricing")
gap_q <- bind_rows(dR %>% mutate(q = ntile(gap_same, 5), baseline = "Same-year baseline"), dR %>% mutate(q = ntile(gap_pre, 5), baseline = "Earlier baseline (2013-14)")) %>%
  group_by(baseline, q) %>% summarise(n = n(), mean = mean(y_pa), se = sd(y_pa) / sqrt(n), .groups = "drop") %>%
  mutate(lo = mean - qt(.975, n - 1) * se, hi = mean + qt(.975, n - 1) * se)
write_csv(gap_q, file.path(TAB_DIR, "v6_repricing_quintiles.csv"))

# ---- 4. Affordability and inequality --------------------------------------------------------------------------
afford_build <- function(g0, g1, class_year, k = 1L) {
  ys <- g0:(g0 + k - 1); ye <- (g1 - k + 1):g1
  pf %>% group_by(barri) %>% summarise(lr0 = mean_na(log_rent[year %in% ys]), lr1 = mean_na(log_rent[year %in% ye]),
                                       li0 = mean_na(log_inc[year %in% ys]), li1 = mean_na(log_inc[year %in% ye]), inc_class = mean_na(log_inc[year == class_year]),
                                       thin = first(thin), district = first(district), .groups = "drop") %>%
    mutate(span = (g1 - (k - 1) / 2) - (g0 + (k - 1) / 2), rent = 100 * (lr1 - lr0), inc = 100 * (li1 - li0), gap = rent - inc,
           rent_pa = rent / span, inc_pa = inc / span, gap_pa = gap / span,
           ratio0 = 1200 * exp(lr0 - li0), ratio1 = 1200 * exp(lr1 - li1), d_ratio_pp = ratio1 - ratio0)
}
q_contrasts <- function(d, y) {
  d <- d %>% mutate(qf = factor(paste0("Q", q), levels = paste0("Q", 1:5)))
  m <- lm(reformulate("0 + qf", y), data = d); V <- vcovHC(m, type = "HC3"); b <- coef(m); df <- m$df.residual
  names(b) <- sub("^qf", "", names(b)); dimnames(V) <- list(names(b), names(b))
  ctr <- list("Q1 - Q5" = c(Q1 = 1, Q5 = -1), "Q2 - Q5" = c(Q2 = 1, Q5 = -1), "Q3 - Q5" = c(Q3 = 1, Q5 = -1), "Q4 - Q5" = c(Q4 = 1, Q5 = -1),
              "(Q2+Q3)/2 - Q5" = c(Q2 = .5, Q3 = .5, Q5 = -1), "(Q1+Q2)/2 - (Q4+Q5)/2" = c(Q1 = .5, Q2 = .5, Q4 = -.5, Q5 = -.5))
  pj <- tryCatch(lmtest::waldtest(lm(reformulate("1", y), data = d), lm(reformulate("qf", y), data = d),
                                  vcov = function(x) vcovHC(x, type = "HC3"))$`Pr(>F)`[2], error = function(e) NA_real_)
  imap_dfr(ctr, function(w, nm) { est <- sum(w * b[names(w)]); se <- sqrt(as.numeric(t(w) %*% V[names(w), names(w), drop = FALSE] %*% w))
  tibble(contrast = nm, estimate = est, std.error = se, p.value = 2 * pt(-abs(est / se), df), n = nrow(d), p_joint_equal_means = pj) })
}
designs <- list(
  D1_baseline = list(g0 = WIN_INC[1], g1 = WIN_INC[2], k = 1L, thin = FALSE, label = "Baseline"),
  D2_earlier_class = list(g0 = WIN_INC[1] + 1L, g1 = WIN_INC[2], k = 1L, thin = FALSE, label = "Classified on earlier (2015) income; growth from 2016"),
  D3_avg_endpoints = list(g0 = WIN_INC[1], g1 = WIN_INC[2], k = 2L, thin = FALSE, label = "2-year averaged endpoints"),
  D4_excl_thin = list(g0 = WIN_INC[1], g1 = WIN_INC[2], k = 1L, thin = TRUE, label = "Excluding thin markets"))
aff_d <- imap(designs, function(dg, nm) {
  d <- afford_build(dg$g0, dg$g1, WIN_INC[1], dg$k) %>% filter(is.finite(gap), is.finite(inc_class)) %>% mutate(q = ntile(inc_class, 5))
  if (dg$thin) d <- d %>% filter(!thin)
  d$design <- dg$label; d })
meas <- c("gap_pa", "rent_pa", "inc_pa", "gap", "ratio0", "ratio1", "d_ratio_pp")
qt_all <- imap_dfr(aff_d, function(d, nm) d %>% pivot_longer(all_of(meas), names_to = "measure", values_to = "val") %>% group_by(design, q, measure) %>%
                     summarise(n = n(), mean = mean(val), se = sd(val) / sqrt(n), .groups = "drop") %>% mutate(lo = mean - qt(.975, n - 1) * se, hi = mean + qt(.975, n - 1) * se))
write_csv(qt_all, file.path(TAB_DIR, "v6_afford_quintiles.csv"))
ctr_all <- imap_dfr(aff_d, function(d, nm) bind_rows(q_contrasts(d, "gap_pa") %>% mutate(outcome = "gap (pp/yr)"),
                                                     q_contrasts(d, "rent_pa") %>% mutate(outcome = "rent growth (pp/yr)"),
                                                     q_contrasts(d, "inc_pa") %>% mutate(outcome = "income growth (pp/yr)")) %>% mutate(design = d$design[1]))
write_csv(ctr_all, file.path(TAB_DIR, "v6_afford_contrasts.csv")); print(as.data.frame(ctr_all %>% filter(outcome == "gap (pp/yr)", design == "Baseline") %>% mutate(across(where(is.numeric), ~ round(.x, 3)))), row.names = FALSE)
slopes <- imap_dfr(aff_d, function(d, nm) {
  d <- d %>% mutate(z_inc_class = as.numeric(scale(inc_class)))
  map_dfr(c("gap_pa", "rent_pa", "inc_pa"), function(y) bind_rows(fit_simple(d, y, "z_inc_class", "slope", "no district FE"),
                                                                  if (HAS_DIST) fit_simple(d, y, "z_inc_class", "slope", "with district FE", fe = TRUE)) %>% mutate(outcome = y)) %>% mutate(design = d$design[1]) })
write_csv(slopes, file.path(TAB_DIR, "v6_afford_slopes.csv")); print(as.data.frame(slopes %>% filter(spec == "no district FE") %>% select(design, outcome, estimate, std.error, p.value, n) %>% mutate(across(where(is.numeric), ~ round(.x, 3)))), row.names = FALSE)

# ---- 5. Panel: lagged income growth ------------------------------------------------------------------------------
gini_ok <- usable("gini_index"); lp_vars <- unique(c(base_all, "log_inc", gini_ok))
lp <- panel_data(lp_vars) %>% group_by(barri) %>% arrange(year) %>% mutate(f_d_log_inc = lead(d_log_inc)) %>% ungroup()
full_terms <- paste0("dl_d_", lp_vars); inc_term <- "dl_d_log_inc"
dall <- lp %>% filter(if_all(all_of(c("y_gr", full_terms)), is.finite))
samples <- list(`All years` = dall, `Excluding 2020-21` = filter(dall, !year %in% 2020:2021), `Pre-COVID (to 2019)` = filter(dall, year <= 2019),
                `Post (2022 on)` = filter(dall, year >= 2022), `Excluding thin markets` = filter(dall, !thin))
lag_res <- imap_dfr(samples, function(d, nm) {
  if (n_distinct(d$year) < 2 || n_distinct(d$barri) < 30) return(NULL)
  imap_dfr(list(`Year FE` = "year", `Neighbourhood + year FE` = c("barri", "year")), function(fe, fe_nm)
    run_panel(d, "y_gr", list(`Income only` = inc_term, `With other lagged changes` = full_terms), fe, "lag") %>% mutate(sample = nm, fe_label = fe_nm, years_used = paste(range(d$year), collapse = "-"))) })
dt <- lp %>% filter(if_all(all_of(c("y_gr", "f_d_log_inc", "d_log_inc", inc_term)), is.finite))
timing <- imap_dfr(list(`Year FE` = "year", `Neighbourhood + year FE` = c("barri", "year")), function(fe, fe_nm)
  run_panel(dt, "y_gr", list(`Lag only (timing sample)` = inc_term, `Lead + current + lag` = c("f_d_log_inc", "d_log_inc", inc_term)), fe, "timing") %>%
    mutate(sample = "Timing sample (years with a following year)", fe_label = fe_nm, years_used = paste(range(dt$year), collapse = "-")))
lag_all <- bind_rows(lag_res, timing); write_csv(lag_all, file.path(TAB_DIR, "v6_panel_income_lag_long.csv"))
write_csv(lag_all %>% distinct(sample, fe_label, spec, n, clusters, years_used, r2, r2_fe_only, r2_increment, r2_within_x, p_joint_x), file.path(TAB_DIR, "v6_panel_income_lag_fit.csv"))
print(as.data.frame(lag_all %>% filter(term == paste0("z_", inc_term)) %>% select(sample, fe_label, spec, estimate, std.error, p.value, n, r2_increment, p_joint_x) %>%
                      mutate(across(where(is.numeric), ~ round(.x, 3)))), row.names = FALSE)
sd_inc <- sd(dall[[inc_term]]); message("1 SD of lagged income growth = ", round(100 * sd_inc, 2), " log points (x100)")

# ---- 6. Figures ---------------------------------------------------------------------------------------------------
wc_fig <- win_cmp %>% mutate(label = map_chr(term, label_term))
f1 <- ggplot(wc_fig, aes(estimate, fct_rev(fct_inorder(label)), colour = design, shape = design)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey40") +
  geom_pointrange(aes(xmin = conf.low, xmax = conf.high), position = position_dodge(width = .6), size = .3) +
  facet_wrap(~ version, scales = "free_x") + scale_colour_brewer(palette = "Dark2") +
  labs(title = "Do coefficients move because of the time window or because income is added?", x = "Coefficient (pp annual rent growth per 1 SD), 95% CI (HC3)", y = NULL, colour = NULL, shape = NULL,
       caption = wrap("2015-23 specifications with and without income use identical rows. Initial rent, education and income are highly correlated (see v6_collinearity_vif.csv). Descriptive only."))
save_fig(f1, "v6_window_comparison", w = 12, h = 7)
f2 <- ggplot(gap_q, aes(factor(q), mean)) + geom_col(fill = "#2166AC", width = .7) + geom_errorbar(aes(ymin = lo, ymax = hi), width = .25) +
  facet_wrap(~ baseline) + labs(title = "Neighbourhoods cheap relative to their characteristics: subsequent rent growth",
                                x = "Quintile of rent gap vs fundamentals (1 = cheapest relative to fundamentals)", y = "Mean annualised rent growth, % (2015-23), 95% CI",
                                caption = wrap("Gap = residual of log rent on initial income, education, unemployment, foreign share and population. The earlier-baseline version uses 2013-14 rents to avoid sharing 2015 measurement error with the outcome."))
save_fig(f2, "v6_repricing_quintiles", w = 10, h = 5)
f3 <- qt_all %>% filter(measure == "gap_pa") %>% ggplot(aes(factor(q), mean, fill = design)) + geom_hline(yintercept = 0) +
  geom_col(position = position_dodge(.85), width = .8) + geom_errorbar(aes(ymin = lo, ymax = hi), position = position_dodge(.85), width = .25) +
  scale_fill_brewer(palette = "Set2") + labs(title = "Rent growth minus income growth, by initial income quintile", x = "Initial income quintile (1 = poorest)",
                                             y = "Mean gap, percentage points per year, 95% CI", fill = NULL, caption = wrap("Quintiles of 2015 income per capita. Indicative proxy: per-capita income, neighbourhood-average rents."))
save_fig(f3, "v6_afford_gap_by_quintile", w = 10, h = 5.5)
f4 <- qt_all %>% filter(design == "Baseline", measure %in% c("ratio0", "ratio1")) %>% select(q, measure, mean) %>% pivot_wider(names_from = measure, values_from = mean) %>%
  ggplot(aes(factor(q))) + geom_segment(aes(xend = factor(q), y = ratio0, yend = ratio1), arrow = arrow(length = unit(.15, "cm")), colour = "grey40") +
  geom_point(aes(y = ratio0, colour = "Start"), size = 3) + geom_point(aes(y = ratio1, colour = "End"), size = 3) +
  scale_colour_manual(values = c(Start = "#2166AC", End = "#B2182B"), name = NULL) +
  labs(title = "Rent-to-income ratio by initial income quintile: starting level and change", x = "Initial income quintile (1 = poorest)",
       y = "Annual rent as % of per-capita income (indicative)", caption = wrap("Mean across neighbourhoods in each quintile; not a household rent burden."))
save_fig(f4, "v6_afford_ratio_levels", w = 8, h = 5)
f5 <- lag_all %>% filter(term %in% paste0("z_", c(inc_term, "f_d_log_inc", "d_log_inc"))) %>% mutate(label = map_chr(term, label_term),
                                                                                                     panel = if_else(family == "timing", "Timing check: lead, current and lagged income growth", "Lagged income growth: sample and specification"),
                                                                                                     row = paste(sample, spec, sep = " | ")) %>%
  ggplot(aes(estimate, fct_rev(fct_inorder(row)), colour = fe_label)) + geom_vline(xintercept = 0, linetype = "dashed", colour = "grey40") +
  geom_pointrange(aes(xmin = conf.low, xmax = conf.high, shape = label), position = position_dodge(width = .6), size = .3) +
  facet_wrap(~ panel, scales = "free", ncol = 1) + scale_colour_brewer(palette = "Set1") +
  labs(title = "Does lagged income growth predict next-year rent growth within neighbourhoods?", x = "Coefficient (pp annual rent growth per 1 SD), 95% CI clustered by neighbourhood", y = NULL, colour = NULL, shape = NULL,
       caption = wrap("Matched rows within each sample; year effects absorb city-wide shocks. Incremental R-squared beyond fixed effects is in v6_panel_income_lag_fit.csv. Not causal."))
f5 <- f5 + guides(colour = guide_legend(order = 1), shape = guide_legend(order = 2, nrow = 3)) + theme(legend.box = "vertical") +
  xlab("Coefficient (pp rent growth per 1 SD), 95% CI clustered by neighbourhood")
save_fig(f5, "v6_panel_income_lag", w = 11, h = 8.5)

writeLines(c("REMAINING DATA / IDENTIFICATION ISSUES",
             "1. Measurement error in initial rent/income: mechanical regression to the mean; earlier-baseline and earlier-classification checks reduce but do not remove it.",
             "2. Initial rent, income and education are nearly collinear (VIFs in v6_collinearity_vif.csv); individual coefficients are fragile, joint explanatory power is not.",
             "3. Reverse causality and gentrification: rents and composition are jointly determined; nothing here is causal.",
             "4. Income is per capita, rent is a neighbourhood average per dwelling: affordability ratios are indicative, not household burdens.",
             "5. Education category 6 (unrecorded) is excluded; its share may vary by neighbourhood and year.",
             "6. Unemployment is normalised by total residents, not the labour force.",
             "7. 70 neighbourhoods in 10 districts: spatial correlation is only partly handled (district fixed effects, HC3); district-clustered SEs are infeasible with 10 clusters.",
             "8. Thin markets: rent averages built on few contracts are noisy; sensitivity is reported throughout.",
             "9. Income and Gini coverage limit the income window to 2015-2023; 2024-25 income would test whether the post-2021 divergence persists.",
             "10. Multiple comparisons: results are exploratory; judge consistency across versions, not single p-values."), file.path(TAB_DIR, "v6_notes.txt"))
message("Done. Tables in ", TAB_DIR, ", figures in ", FIG_DIR)