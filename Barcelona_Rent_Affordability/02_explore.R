# =============================================================================
# 02_explore.R -- Barcelona rents: affordability and spatial inequality
# Input : data/panel.csv (from 01_build_panel.R), barri x year, 2013-2024
# Output: output/figures/*.png, output/tables/*.csv
# Scope : DESCRIPTIVE ONLY. Nothing here identifies a causal effect.
# Q1  How have rents evolved relative to prices and incomes?
# Q2  How unevenly has rental growth been spread across neighbourhoods?
# Q3  How does rental growth co-move with neighbourhood characteristics?
# =============================================================================
library(tidyverse)
library(scales)

# ---- 0. Config ---------------------------------------------------------------
PANEL_PATH <- "panel.csv"
EXTERNAL_RENT <- "data/external/incasol_city_rent.csv"  # optional: columns year, rent_official
FIG_DIR <- "output/figures"; TAB_DIR <- "output/tables"
walk(c(FIG_DIR, TAB_DIR), dir.create, recursive = TRUE, showWarnings = FALSE)

MIN_COVER      <- 0.80   # share of neighbourhoods required for a year to count as "covered"
UNEMP_IS_COUNT <- TRUE   # unemp_avg = yearly mean of monthly unemployed COUNTS -> converted to per 100 residents

theme_set(
  theme_minimal(base_size = 12) +
    theme(plot.title.position = "plot", plot.title = element_text(face = "bold"),
          plot.caption = element_text(colour = "grey40", hjust = 0, size = 9),
          panel.grid.minor = element_blank(), legend.position = "bottom")
)
wrap <- function(x, w = 95) str_wrap(x, w)
save_fig <- function(p, name, w = 8, h = 5)
  ggsave(file.path(FIG_DIR, paste0(name, ".png")), p, width = w, height = h, dpi = 300, bg = "white")

# ---- 1. Load, check, derive indicators --------------------------------------
panel <- read_csv(PANEL_PATH, show_col_types = FALSE)

required <- c("barri", "year", "rent", "population", "avg_inc", "cpi_index", "contracts",
              "tourist_units", "unemp_avg", "pop_nat_EU", "pop_nat_RestWorld")
missing_cols <- setdiff(required, names(panel))
if (length(missing_cols)) stop("panel.csv is missing: ", paste(missing_cols, collapse = ", "))

# Imputed rents (interpolated or carried forward in 01) must not enter any statistic.
# 01_build_panel.R keeps the raw value in `rent_observed` (NA where filled) and flags `rent_was_filled`.
panel <- panel %>% arrange(barri, year)
if ("rent_observed" %in% names(panel)) {
  panel <- panel %>% mutate(rent_obs = rent_observed)
} else if ("rent_was_filled" %in% names(panel)) {
  panel <- panel %>% mutate(rent_obs = if_else(replace_na(as.logical(rent_was_filled), FALSE), NA_real_, rent))
} else {
  warning("Neither `rent_observed` nor `rent_was_filled` is in panel.csv: imputed rents CANNOT be excluded. ",
          "Keep one of them in master_panel in 01_build_panel.R.", call. = FALSE)
  panel <- panel %>% mutate(rent_obs = rent)
}

BASE_YEAR <- min(panel$year)
cpi_base  <- panel$cpi_index[panel$year == BASE_YEAR][1]   # national CPI, same for all barris

panel <- panel %>% mutate(
  real_rent          = rent_obs / (cpi_index / cpi_base),             # BASE_YEAR euros
  foreign_share      = (pop_nat_EU + pop_nat_RestWorld) / population * 100,  # nationality, not birthplace
  tourist_per_1000   = tourist_units  / population * 1000,
  contracts_per_1000 = contracts      / population * 1000,            # assumed = rental contracts (VERIFY)
  unemp              = if (UNEMP_IS_COUNT) unemp_avg / population * 100 else unemp_avg
)
# NOTE: age-group columns (pop_age_*) are deliberately unused until definitions are verified.

# Temporal coverage: first/last year in which >= MIN_COVER of neighbourhoods have data.
vars <- c("rent_obs", "avg_inc", "population", "foreign_share", "tourist_per_1000",
          "contracts_per_1000", "unemp")
coverage <- panel %>% group_by(year) %>%
  summarise(across(all_of(vars), ~ mean(!is.na(.x))), .groups = "drop")
write_csv(coverage, file.path(TAB_DIR, "coverage_by_year.csv"))
windows <- map(purrr::set_names(vars, vars), function(v) {
  yrs <- coverage$year[coverage[[v]] >= MIN_COVER]
  if (length(yrs)) range(yrs) else c(NA, NA)
})
message("Usable window per variable:"); iwalk(windows, ~ message("  ", .y, ": ", .x[1], "-", .x[2]))

# Helper: neighbourhood rent growth between two years (observed rents at BOTH ends only)
rent_growth <- function(y0, y1) {
  cpi_ratio <- panel$cpi_index[panel$year == y1][1] / panel$cpi_index[panel$year == y0][1]
  panel %>% filter(year %in% c(y0, y1)) %>%
    select(barri, year, rent_obs) %>%
    pivot_wider(names_from = year, values_from = rent_obs, names_prefix = "y") %>%
    transmute(barri, rent0 = .data[[paste0("y", y0)]],
              g_nom  = .data[[paste0("y", y1)]] / rent0 - 1,
              g_real = (1 + g_nom) / cpi_ratio - 1,
              g_real_pa = ((1 + g_real)^(1 / (y1 - y0)) - 1) * 100) %>%
    drop_na(g_nom)
}

# ---- 2. Q1: rents vs prices vs incomes (city level) --------------------------
wmean <- function(x, w) { ok <- !is.na(x) & !is.na(w); if (any(ok)) weighted.mean(x[ok], w[ok]) else NA_real_ }

city <- panel %>% group_by(year) %>% summarise(
  rent_popw    = wmean(rent_obs, population),   # mean of neighbourhood averages, pop-weighted
  rent_simple  = mean(rent_obs, na.rm = TRUE),
  rent_contw   = wmean(rent_obs, contracts),    # closest to how an official average is built
  income_popw  = wmean(avg_inc, population),
  cpi          = first(cpi_index),
  n_rent_obs   = sum(!is.na(rent_obs)), .groups = "drop")
write_csv(city, file.path(TAB_DIR, "city_series.csv"))
if (diff(range(city$n_rent_obs)) > 0.1 * max(city$n_rent_obs))
  warning("Number of observed neighbourhood rents varies >10% across years: ",
          "city series mix changing samples (see n_rent_obs).", call. = FALSE)

# Optional official citywide series (Incasol) for benchmarking -- NOT the same object as above
if (file.exists(EXTERNAL_RENT)) city <- left_join(city, read_csv(EXTERNAL_RENT, show_col_types = FALSE), by = "year")

series_labels <- c(rent_popw = "Rent (neighbourhood averages, pop.-weighted)",
                   income_popw = "Gross income per capita (pop.-weighted)",
                   cpi = "CPI (Spain-wide)",
                   rent_official = "Rent (official citywide, external)")
idx_base <- city %>% filter(!is.na(rent_popw), !is.na(income_popw), !is.na(cpi)) %>% pull(year) %>% min()

fig1_data <- city %>% select(year, any_of(names(series_labels))) %>%
  pivot_longer(-year, names_to = "series", values_to = "value") %>% filter(!is.na(value)) %>%
  group_by(series) %>% mutate(idx = value / first(value[year == idx_base]) * 100) %>% ungroup() %>%
  mutate(series = factor(series_labels[series], levels = series_labels))

fig1 <- ggplot(fig1_data, aes(year, idx, colour = series, linetype = series)) +
  geom_hline(yintercept = 100, colour = "grey70") + geom_line(linewidth = 1) +
  scale_x_continuous(breaks = pretty_breaks()) + guides(colour = guide_legend(nrow = 2)) +
  labs(title = "Rents, consumer prices and incomes, indexed", x = NULL, y = paste0(idx_base, " = 100"),
       colour = NULL, linetype = NULL,
       caption = wrap(paste0("Source: panel.csv (see 01_build_panel.R for original sources). Neighbourhood-average ",
                             "rents are not the official citywide rent figure. Income series ends where data end. ",
                             "CPI is national; a Barcelona/Catalonia CPI would be preferable.")))
save_fig(fig1, "fig1_rent_cpi_income_index")

common_end <- min(summarise(group_by(fig1_data, series), m = max(year))$m)   # latest year all series share
growth_table <- fig1_data %>% group_by(series) %>%
  summarise(full_window = paste(min(year), max(year), sep = "-"),
            growth_full_pct = round(last(idx) - 100, 1),
            !!paste0("growth_to_", common_end, "_pct") := round(idx[year == common_end] - 100, 1))
write_csv(growth_table, file.path(TAB_DIR, "q1_cumulative_growth.csv")); print(growth_table)

gap_city <- city %>% arrange(year) %>%
  transmute(year, rent_growth = (rent_popw / lag(rent_popw) - 1) * 100,
            income_growth = (income_popw / lag(income_popw) - 1) * 100,
            gap_pp = rent_growth - income_growth) %>% filter(!is.na(gap_pp))
write_csv(gap_city, file.path(TAB_DIR, "q1_annual_rent_income_gap.csv"))
fig1b <- ggplot(gap_city, aes(year, gap_pp, fill = gap_pp > 0)) + geom_col(show.legend = FALSE) +
  geom_hline(yintercept = 0) + scale_fill_manual(values = c("TRUE" = "#B2182B", "FALSE" = "#2166AC")) +
  scale_x_continuous(breaks = pretty_breaks()) +
  labs(title = "Annual growth gap: rents minus incomes (city level)", x = NULL, y = "Percentage points",
       caption = wrap("Red = rents grew faster than incomes that year. Income data end before rent data, so later years cannot be assessed. City series mix changing neighbourhood samples."))
save_fig(fig1b, "fig1b_annual_gap", w = 8, h = 4)

# Indicative burden: annual rent / gross income per capita. NOT a household affordability
# measure (rent is per dwelling, income per person; VERIFY avg_inc unit).
burden <- panel %>% filter(!is.na(rent_obs), !is.na(avg_inc)) %>% filter(year == max(year)) %>%
  transmute(barri, year, rent_obs, avg_inc, annual_rent_to_income_pct = round(12 * rent_obs / avg_inc * 100, 1)) %>%
  arrange(desc(annual_rent_to_income_pct))
write_csv(burden, file.path(TAB_DIR, "q1_indicative_rent_to_income.csv"))

# ---- 3. Q2: how uneven is rental growth across neighbourhoods? ---------------
y0 <- windows$rent_obs[1]; y1 <- windows$rent_obs[2]
g <- rent_growth(y0, y1)
message("Q2 window ", y0, "-", y1, ": ", nrow(g), " neighbourhoods with observed rents at both ends")
write_csv(g, file.path(TAB_DIR, "q2_rent_growth_by_barri.csv"))

thin_flag <- function(y0, y1, pctl = 0.10) panel %>% filter(year %in% c(y0, y1)) %>% group_by(barri) %>%
  summarise(min_contracts = suppressWarnings(min(contracts, na.rm = TRUE)), .groups = "drop") %>%
  mutate(min_contracts = if_else(is.finite(min_contracts), min_contracts, NA_real_),
         thin = is.na(min_contracts) | min_contracts <= quantile(min_contracts, pctl, na.rm = TRUE))
g <- left_join(g, thin_flag(y0, y1), by = "barri")
print(summary(g$min_contracts))
g %>% group_by(thin) %>% summarise(n = n(), median_real_growth_pct = round(median(g_real) * 100, 1)) %>%
  print() %>% write_csv(file.path(TAB_DIR, "q2_thin_sensitivity.csv"))

g_plot <- g %>% mutate(barri = fct_reorder(barri, g_real),
                       group = case_when(rank(-g_real) <= 10 ~ "Fastest 10",
                                         rank(g_real) <= 10 ~ "Slowest 10", TRUE ~ "Other"))
fig2 <- ggplot(g_plot, aes(g_real * 100, barri, colour = group)) +
  geom_vline(xintercept = median(g$g_real) * 100, linetype = "dashed", colour = "grey40") +
  geom_segment(aes(x = 0, xend = g_real * 100, yend = barri), linewidth = 0.4) + geom_point(aes(shape = thin), size = 1.8) +
  scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 1), labels = c("Adequate contract base", "Thin contract base"), name = NULL) +
  scale_colour_manual(values = c("Fastest 10" = "#B2182B", "Slowest 10" = "#2166AC", "Other" = "grey60")) +
  labs(title = paste0("Cumulative real rent growth by neighbourhood, ", y0, "-", y1),
       x = "% change in rent, deflated by national CPI (dashed = median neighbourhood)", y = NULL, colour = NULL,
       caption = wrap("Observed (non-imputed) rents at both endpoints only. Neighbourhood averages, not the official citywide figure.")) +
  theme(axis.text.y = element_text(size = 7))
save_fig(fig2, "fig2_real_rent_growth_ranking", w = 8, h = 11)

dispersion <- panel %>% filter(!is.na(rent_obs)) %>% group_by(year) %>%
  summarise(`P90 / P10 rent ratio` = quantile(rent_obs, .9) / quantile(rent_obs, .1),
            `Coefficient of variation` = sd(rent_obs) / mean(rent_obs), n = n(), .groups = "drop")
write_csv(dispersion, file.path(TAB_DIR, "q2_dispersion_by_year.csv"))
fig3 <- dispersion %>% pivot_longer(-c(year, n)) %>%
  ggplot(aes(year, value)) + geom_line(linewidth = 1, colour = "#2166AC") + geom_point() +
  facet_wrap(~ name, scales = "free_y") + scale_x_continuous(breaks = pretty_breaks()) +
  labs(title = "Dispersion of neighbourhood rents over time", x = NULL, y = NULL,
       caption = "Observed rents only; sample of neighbourhoods may vary by year (see n in table).")
save_fig(fig3, "fig3_rent_dispersion", w = 9, h = 4)

beta <- lm(g_real_pa ~ log(rent0), data = g)
fig4 <- ggplot(g, aes(rent0, g_real_pa)) + geom_point(alpha = .7) +
  geom_smooth(method = "lm", formula = y ~ x, colour = "#B2182B", fill = "#B2182B", alpha = .15) +
  geom_text(data = ~ filter(.x, rank(-g_real_pa) <= 5 | rank(g_real_pa) <= 5), aes(label = barri),
            size = 2.8, vjust = -.7, check_overlap = TRUE) +
  scale_x_log10(labels = label_comma(suffix = " EUR")) +
  labs(title = "Did cheaper neighbourhoods catch up or pull away?",
       subtitle = sprintf("Slope of annual real growth on log starting rent: %.2f pp per log point (n = %d)",
                          coef(beta)[2], nobs(beta)),
       x = paste0("Rent in ", y0, " (log scale)"), y = "Real rent growth, % per year",
       caption = wrap("Descriptive convergence check. Regression to the mean and composition changes can produce a slope on their own."))
save_fig(fig4, "fig4_initial_rent_vs_growth")

yi0 <- windows$avg_inc[1]; yi1 <- windows$avg_inc[2]
inc <- panel %>% filter(year %in% c(yi0, yi1)) %>% select(barri, year, avg_inc) %>%
  pivot_wider(names_from = year, values_from = avg_inc, names_prefix = "y") %>%
  transmute(barri, g_inc = .data[[paste0("y", yi1)]] / .data[[paste0("y", yi0)]] - 1)
gap <- inner_join(rent_growth(yi0, yi1), inc, by = "barri") %>%
  left_join(thin_flag(yi0, yi1), by = "barri") %>%
  mutate(gap_pp = (g_nom - g_inc) * 100) %>% drop_na(gap_pp) %>% arrange(desc(gap_pp))
write_csv(gap, file.path(TAB_DIR, "q2_rent_vs_income_by_barri.csv"))
message(sum(gap$gap_pp > 0), " of ", nrow(gap), " neighbourhoods: rents outpaced incomes, ", yi0, "-", yi1)
fig6 <- ggplot(gap, aes(g_inc * 100, g_nom * 100)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey40") +
  geom_point(aes(shape = thin), alpha = .8, size = 2) +
  geom_text(data = ~ slice_head(.x, n = 5), aes(label = barri), size = 2.8, vjust = -.7, check_overlap = TRUE) +
  scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 1), labels = c("Adequate contract base", "Thin contract base"), name = NULL) +
  labs(title = sprintf("Rent vs income growth by neighbourhood, %d-%d", yi0, yi1),
       x = "Income growth, % (gross per capita)", y = "Rent growth, % (nominal)",
       caption = wrap("Above the dashed line = rents grew faster than incomes. Per-capita income is not household income."))
save_fig(fig6, "fig6_rent_vs_income_by_barri")

# ---- 4. Q3: growth vs neighbourhood characteristics (descriptive) ------------
# Each characteristic is compared with rent growth OVER ITS OWN COVERED WINDOW.
specs <- tribble(
  ~var,                 ~label,                                          ~type,
  "avg_inc",            "Initial gross income per capita (log)",         "initial_log",
  "foreign_share",      "Change in foreign-national share (pp)",         "diff",
  "population",         "Population growth (%)",                         "pct",
  "tourist_per_1000",   "Change in tourist units per 1,000 residents",   "diff",
  "unemp",              "Change in unemployment",                        "diff",
  "contracts_per_1000", "Change in rental contracts per 1,000 residents","diff"
)

specs$label[specs$var == "unemp"] <- if (UNEMP_IS_COUNT) "Change in unemployed per 100 residents" else "Change in unemployment rate (pp)"

assoc <- pmap(specs, function(var, label, type) {
  w <- windows[[var]]
  if (anyNA(w) || w[2] - w[1] < 2) { message("Skipping ", var, ": window too short"); return(NULL) }
  x <- panel %>% filter(year %in% w) %>% select(barri, year, v = all_of(var)) %>%
    pivot_wider(names_from = year, values_from = v, names_prefix = "y") %>%
    transmute(barri, x = case_when(type == "diff"        ~ .data[[paste0("y", w[2])]] - .data[[paste0("y", w[1])]],
                                   type == "pct"         ~ (.data[[paste0("y", w[2])]] / .data[[paste0("y", w[1])]] - 1) * 100,
                                   type == "initial_log" ~ log(.data[[paste0("y", w[1])]])))
  d <- inner_join(x, rent_growth(w[1], w[2]), by = "barri") %>% filter(is.finite(x)) %>% drop_na(x, g_real_pa)
  rho <- cor(d$x, d$g_real_pa, method = "spearman")
  d %>% mutate(var = var, panel = sprintf("%s\n%d-%d | Spearman %.2f (n=%d)", label, w[1], w[2], rho, nrow(d)),
               rho = rho, n = nrow(d), y0 = w[1], y1 = w[2])
}) %>% compact() %>% bind_rows() %>% mutate(panel = fct_inorder(panel))

write_csv(distinct(assoc, var, y0, y1, rho, n), file.path(TAB_DIR, "q3_associations.csv"))

robust <- assoc %>% left_join(select(thin_flag(y0, y1), barri, thin), by = "barri") %>% group_by(var) %>%
  summarise(rho_all = first(rho), rho_excl_thin = cor(x[!thin], g_real_pa[!thin], method = "spearman"),
            n_excl_thin = sum(!thin), .groups = "drop")
write_csv(robust, file.path(TAB_DIR, "q3_robustness_excl_thin.csv")); print(robust)

fig5 <- ggplot(assoc, aes(x, g_real_pa)) + geom_point(alpha = .6, size = 1.5) +
  geom_smooth(method = "lm", formula = y ~ x, se = TRUE, colour = "#B2182B", fill = "#B2182B", alpha = .12) +
  facet_wrap(~ panel, scales = "free_x", ncol = 3) +
  labs(title = "Rental growth and neighbourhood characteristics: descriptive associations",
       x = NULL, y = "Real rent growth, % per year (same window as x-axis)",
       caption = paste("Neighbourhood cross-section; each panel uses the years that variable covers.",
                       "Associations only: rents and these variables are jointly determined",
                       "(e.g. tourist flats cluster in central areas; rising rents also change who lives where).",
                       sep = "\n")) +
  theme(strip.text = element_text(size = 8, face = "bold"))
save_fig(fig5, "fig5_growth_vs_characteristics", w = 11, h = 8)

message("Done. Figures in ", FIG_DIR, ", tables in ", TAB_DIR)
writeLines(capture.output(sessionInfo()), file.path(TAB_DIR, "session_info.txt"))