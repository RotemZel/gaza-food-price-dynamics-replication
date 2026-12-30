# Food prices in Gaza before and during the war

R code for *Conflict-induced disruptions create a new regime of food price dynamics in the Gaza Strip*.

The scripts compare monthly food prices and their rates of change in Gaza before the war (January 2007–September 2023) and during the war (October 2023–October 2026). They forecast the monthly change in each food price at horizons of **1 to 12 months** and compare the forecasts with a benchmark of zero change.

| Price unit | R setting | Foods in Gaza |
|---|---|---|
| Nominal Israeli shekels | `NIS` | All nine foods |
| Inflation-adjusted shekels | `NIS_real` | All nine foods |
| US dollars | `USD` | The six imported foods |

The three locally produced foods are bread, chicken meat and olive oil. The imports are long-grain rice, short-grain rice, milk, semolina, sugar and wheat flour.

## Data

The analysis starts from three prepared files in [input/](input/). The scripts use the supplied observations through October 2026 and require no data downloads.

| File | R object | Series |
|---|---|---|
| [price_food.RData](input/price_food.RData) | `local_p` | FAO retail prices for nine foods in Gaza and the West Bank |
| [price_il.RData](input/price_il.RData) | `il_p` | FAO retail prices for long-grain rice, milk, sugar and wheat flour in Israel |
| [global_p.RData](input/global_p.RData) | `global_p` | World Bank commodity prices for rice, sugar and wheat |

Run script 01 to build the food-only panel before using the other scripts. No other files in `input/` are required. The supplied data determine the end date.

## Running the analysis

Start a fresh R session in the directory containing this README, `codes/` and `input/`. Run the following blocks in order. **For the descriptive analysis and figures only, stop after step 2.**

The scripts clear their working environments and reuse output filenames. The commands below run each script in a separate environment. Use a fresh copy of the repository to keep earlier results.

### 1. Set up R

Use the first block to install missing packages and create the output directories. The scripts write LaTeX tables without requiring a LaTeX installation.

The code was checked with R 4.6.1, including `dplyr` 1.2.1, `ggplot2` 4.0.3, `forecast` 9.0.2, `stochvol` 3.2.9, `ranger` 0.18.0, `gbm` 2.2.3 and `multDM` 1.1.5. The installation command uses the available package versions.

```r
packages <- c(
  "here", "tidyverse", "magrittr", "modelsummary", "kableExtra", "knitr",
  "tseries", "urca", "lmtest", "sandwich", "scales", "patchwork", "viridis",
  "forecast", "stochvol", "zoo", "ranger", "gbm", "quantreg", "multDM"
)
missing_packages <- setdiff(packages, rownames(installed.packages()))
if (length(missing_packages)) install.packages(missing_packages)

here::i_am("codes/01organise_prices.R")
for (folder in c("output", "output/case_output", "tables", "graphs")) {
  if (!dir.exists(folder)) dir.create(folder)
}

units <- c("NIS", "NIS_real", "USD")
```

For the baseline analysis alone, set `units <- "NIS"`. Keep the same selection throughout the run.

### 2. Prepare prices, estimate descriptive statistics and draw the figures

[01organise_prices.R](codes/01organise_prices.R) combines the price series and calculates the change from the previous month. It saves `output/price_data.RDS` and the nominal price table.

[02analyse_prices.R](codes/02analyse_prices.R) estimates trends, autocorrelations, seasonal effects and correlations across foods. It tests for unit roots, differences in means and changes in seasonality. Run it twice per unit, once for levels and once for monthly changes.

[03simple_viz_prices.R](codes/03simple_viz_prices.R) uses the nominal price panel and the `NIS_change` results. Run it once for Figures 1, 2 and A.1.

```r
source("codes/01organise_prices.R", local = new.env())

for (unit in units) {
  options(gaza.price_unit = unit)
  source("codes/02analyse_prices.R", local = new.env())

  options(gaza.price_unit = paste0(unit, "_change"))
  source("codes/02analyse_prices.R", local = new.env())
}
options(gaza.price_unit = NULL)

if ("NIS" %in% units) source("codes/03simple_viz_prices.R", local = new.env())
```

With all three units, this step produces six `output/price_statistics_*_lag1.RDS` files, seven nominal-price and price-change tables in `tables/` and three PDFs in `graphs/`.

### 3. Estimate the forecasts

Both scripts use rolling windows of 60 observations. Each forecast concerns the change in the **target month**. For example, a three-month-ahead forecast made in December predicts the change from February to March.

- [04compare_expectations_univariate.R](codes/04compare_expectations_univariate.R) uses each food’s own price history and the monthly-change estimates from 02. It fits ARIMA, exponential smoothing and two autoregressive models with stochastic volatility. It also saves their mean and median forecasts and the no-change benchmark.
- [05compare_expectations_multivariate.R](codes/05compare_expectations_multivariate.R) uses the price panel from 01. It fits a random forest and a gradient boosting model separately for each food and horizon. It saves both forecasts, their simple average (`rf_gbm`) and their combination weighted to minimise past absolute error (`rf_gbm_mae`).

```r
for (unit in units) {
  options(gaza.price_unit = unit)
  source("codes/04compare_expectations_univariate.R", local = new.env())
  source("codes/05compare_expectations_multivariate.R", local = new.env())
}
options(gaza.price_unit = NULL)
```

The models are refitted monthly, so this step takes longer than the descriptive analysis. Each unit produces two files in `output/`, named `forecast_univariate_<unit>_relative1.RDS` and `forecast_multivariate_<unit>_relative1.RDS`. If these files are already available for the same sample and settings, continue with step 4.

### 4. Copy the forecasts and compare accuracy

[06merge_comparison.R](codes/06merge_comparison.R) reads every `forecast_*.RDS` file in `output/case_output/`. Copy the two files per unit from step 3 into that folder. Preserve the filenames because the merge uses them to identify the model type.

```r
case_dir <- file.path("output", "case_output")
files <- c(paste0("forecast_univariate_", units, "_relative1.RDS"),
           paste0("forecast_multivariate_", units, "_relative1.RDS"))
if (length(list.files(case_dir, pattern = "^forecast_.*[.]RDS$"))) {
  stop("Move forecasts from previous runs out of output/case_output/ before copying.")
}
paths <- file.path("output", files)
if (!all(file.exists(paths))) stop("Check that step 3 produced both files for each unit.")
if (!all(file.copy(paths, case_dir))) stop("Check the files in output/case_output/.")
```

If `output/case_output/` already contains exactly the files for this run, skip the copy block. With all three units there should be six files. Script 06 also needs `output/price_data.RDS`.

```r
source("codes/06merge_comparison.R", local = new.env())
source("codes/07analyse_forecasts.R", local = new.env())
```

If `output/forecasts.RDS` already contains the intended run, only the last command is needed.

## Reading the results

**Individual forecasts.** In `output/forecasts.RDS`, `origin_date` is the last training month and `forecast_date` determines the evaluation period. The October 2023 observation includes the change from September to October. The columns `lower` and `upper` give the 95% prediction limits. Limits based on past errors remain missing until 60 errors are available.

**Accuracy.** [07analyse_forecasts.R](codes/07analyse_forecasts.R) calculates mean absolute error (MAE) and root mean squared error (RMSE) at **every horizon from 1 to 12 months**. For each food, unit, period, horizon and metric, it retains the best-performing univariate and multivariate forecasts, including ties, and the no-change benchmark. The file `output/accuracy.RDS` contains two tables, `mae` and `rmse`. Changes and errors are stored as fractions. Multiply by 100 to express errors in percentage points.

At each horizon, the joint Diebold–Mariano test compares the selected univariate and multivariate forecasts with the no-change benchmark on common target months. It uses absolute loss for MAE and squared loss for RMSE, with `q = 0` for both. The `better_forecast` column records the joint p-value on the rows with the lowest error and zero elsewhere. A rejection indicates a difference among the three types. It does not identify which pairs differ.

## Interpreting the comparison

- **Forecast timing.** The exercise is retrospective. Some interpolated prices depend on later observations. Script 04 uses seasonal effects and stationarity decisions estimated over a full period in 02, which can include observations after the forecast origin. It removes monthly effects before fitting the models and restores them afterwards. ARIMA uses no seasonal terms, and the model labelled `TBATS` fits nonseasonal BATS to the adjusted series.
- **Evaluation periods.** Script 07 scores all available point forecasts before aligning dates for the joint test. The paper’s forecast tables use common evaluation periods. For example, the one-month tables use March 2017 through September 2023 for the prewar comparison. Even over those common periods, the combined forecast did not reproduce all the reported interval statistics in a one-month check.
- **Scope.** The scripts produce estimates and individual forecasts for further analysis. The tables in `accuracy.RDS` summarise the selected models by food. The pooled tables in the paper and the predictor-replacement exercise in Table A.3 require separate calculations.
