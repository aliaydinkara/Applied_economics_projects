> [!IMPORTANT]
> An updated presentation of this research, including the revised report, figures, data and code, is available in its dedicated repository.
>
> [Visit the updated Barcelona Housing Affordability repository](https://github.com/aliaydinkara/barcelona-rent-affordability)

# Housing Affordability in Barcelona's Neighborhoods

**Ali Aydin Karamustafa | December 2026**

An applied urban economics project examining how rental affordability has changed across Barcelona: where rents have grown faster than incomes, which neighborhood characteristics are associated with rental growth, and how reliably that growth can be forecast.

Originally developed as a data science project at the Barcelona School of Economics, it has been independently revised to focus on housing affordability, spatial inequality, and the strengths and limits of neighborhood-level economic analysis.

The accompanying research report, *Housing Affordability in Barcelona's Neighborhoods: What a short neighborhood panel can explain, and limits to what it can predict*, presents the findings, figures, robustness checks, and policy implications.

## Data

The project assembles more than 150 source files into a balanced panel of 70 neighborhoods covering 2013–2024 (840 neighborhood-year observations and 39 variables). Rental data for 2025 are added separately for forecast evaluation. The affordability analysis covers 2015–2023, when income data are available.

The main sources are [Open Data BCN](https://opendata-ajuntament.barcelona.cat), [Barcelona Dades](https://portaldades.ajuntament.barcelona.cat), the [Observatori de Districtes i Barris](https://dades.ajuntament.barcelona.cat/observatori-districtes-i-barris/), [INCASÒL and the Generalitat de Catalunya](https://habitatge.gencat.cat), and [Spain's National Statistics Institute (INE)](https://www.ine.es/consul/serie.do?d=true&nult=100&s=IPC251852).

The panel combines rents, rental contracts, income, unemployment, migration, education, demographics, inequality indicators, and other neighborhood characteristics. Rents refer to newly registered rental contracts; the affordability proxy compares these rents with gross income per capita, not household income or the rent paid by all tenants.

## Main findings

**Affordability deteriorated unevenly.** Between 2015 and 2023, rents grew faster than per-capita income in 64 of 70 neighborhoods (91%). Neighborhoods in the second and third initial-income quintiles experienced the largest average deterioration in the rent-to-income proxy: 8.7 and 7.9 percentage points, respectively, compared with 1.7 points in the wealthiest quintile. This distributional finding is robust to alternative measurement designs and the exclusion of thin rental markets.

**Long-run associations are more informative than short-run explanations.** Cross-sectional regressions identify conditional associations between rental growth, initial rents, and socioeconomic characteristics. Several apparent relationships weaken substantially after excluding the smallest rental markets, while within-neighborhood changes in observed characteristics explain little of annual rental growth. These results are descriptive rather than causal.

**More complex forecasting models do not consistently outperform simple benchmarks.** Rolling-origin tests of OLS, regularized regression (LASSO and elastic net), and random forests find little stable improvement over a historical-mean forecast. A simple mean-reversion rule offers a modest advantage for relative neighborhood growth. Citywide shocks account for much of the error in forecasts of absolute neighborhood growth. The 2025 data were subsequently reused during model development, so an independent evaluation requires later observations.

## Methods and reproducibility

All data processing, statistical analysis, forecasting, and visualization are carried out in R. The numbered scripts cover panel construction and validation, exploratory analysis, chronological forecast evaluation, cross-sectional regressions, neighborhood and year fixed-effects models, and robustness checks.

To reproduce the analysis from the assembled data, set R's working directory to the project folder containing `panel.csv` and run the numbered analysis scripts in order. The data assembly script is needed only to rebuild the panel from the original source files. The forecasting extension uses the additional 2025 rent workbook. Required R packages and file paths are specified in the scripts.

The econometric analysis uses heteroskedasticity-robust or neighborhood-clustered standard errors, matched estimation samples, and sensitivity checks for thin markets. Imputed rental observations are excluded from regressions and forecast evaluation.

## Policy relevance and limitations

The results favor monitoring sustained changes in local affordability, especially across income groups, rather than relying on citywide averages or short-term neighborhood-level forecasts alone. The dataset cannot establish causal mechanisms, measure household-level rent burdens, or evaluate specific housing policies. Income data end in 2023, and the number of annual observations limits the scope of forecasting.

The research report contains the full interpretation, data-source references, and supporting evidence.
