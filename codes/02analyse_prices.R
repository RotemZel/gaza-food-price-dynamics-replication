# Gaza Price Analysis: estimates monthly prices or their relative changes before and during the war.

rm(list = ls())
library(tidyverse)

#----------- Settings --------------

wd_main <- here::here()

# Choose one of: 'NIS', 'NIS_real', 'USD', 'NIS_change', 'NIS_real_change' or 'USD_change'.
price_unit <- getOption('gaza.price_unit', 'NIS_change')

# Maximum lag in months analysis.
max_lag <- 12

# Monthly changes compare each month with the previous one.
change_lag <- 1

# Significance level for the unit root tests.
significance_alpha <- 0.05

#----------- 1. Prices by Period --------------

# Keep the selected series for each Gaza food and use it in every period.
price_data <- readr::read_rds(paste0(wd_main, '/output/price_data.RDS'))

price_data <- price_data %>%
  dplyr::filter(currency == price_unit,
                # in case of relative price changes, choose the requested lag
                !endsWith(currency, '_change') | lag == change_lag,
                # In dollars, keep only imported foods.
                !currency %in% c('USD', 'USD_change') | origin == 'imported') %>%
  dplyr::select(date, area, period, commodity, value) %>%
  dplyr::arrange(period, commodity, date)

gaza_data <- price_data %>%
  dplyr::filter(area == 'gaza')

#----------- 2. Analysis --------------

# How to interpret each analysis
# Method                | Price (NIS, NIS_real, USD).        | Relative changes (_change)
# OLS trend             | Monthly trend in the price         | Monthly shift in the rate of price change
# ADF test              | Unit root in the price level       | Unit root in the rate of price change
# Autocorrelation       | Persistence of price levels        | Persistence of relative changes
# Pearson correlation   | Co-movement of prices across foods | Co-movement of relative changes across foods
# Seasonality           | Monthly effects in prices          | Monthly effects in relative changes
# Test of equal means   | Difference in mean prices          | Difference in mean relative changes

# Time advances monthly. See Hyndman and Athanasopoulos (2021), Sections 7.2 and 7.4.
trend <- gaza_data %>%
  dplyr::group_by(period, commodity) %>%
  dplyr::summarise(
    # yₜ = α + βt + εₜ
    trend = coef(lm(value ~ seq_along(value)))[[2]],
    # ADF tests for a unit root against stationarity around a linear trend.
    # See tseries::adf.test and Banerjee et al. (1993), Table 4.2.
    adf_p_value = tseries::adf.test(value)$p.value,
    .groups = 'drop'
  )

# Autocorrelations measure dependence on observations one to twelve months earlier.
# See Hyndman and Athanasopoulos (2021), Section 2.8.
autocorrelation <- gaza_data %>%
  dplyr::group_by(period, commodity) %>%
  dplyr::reframe(
    #each commodity-period gets a lag value (1,2,...) and its autocorrelation
    lag = 1:max_lag,
    # [-1] excludes lag zero (self-correlation).
    autocorrelation = as.numeric(acf(value, lag.max = max_lag, plot = FALSE)$acf[-1])
  )


############################# Seasonality #####################################

# 1. Estimate each food's monthly seasonal effects separately before and during the war.
# See Hyndman and Athanasopoulos (2021), Section 3.6, and stats::stl, s.window.
seasonality <- gaza_data %>%
  dplyr::mutate(
    month = lubridate::month(date),
    seasonality = as.numeric(stl(ts(value, frequency = 12),
                                 s.window = "periodic")$time.series[, "seasonal"]),
    .by = c(commodity, period)) %>%
  dplyr::arrange(commodity, date)

# 2. Measure how seasonality changed
# Compare the same calendar months, giving each month equal weight.
# See Hyndman and Athanasopoulos (2021), Sections 2.6 and 3.6.
seasonality_results <- seasonality %>%
  dplyr::distinct(commodity, period, month, .keep_all = TRUE) %>%
  # Put both patterns in the same order, starting with the first month in the data.
  dplyr::arrange(match(month, unique(month))) %>%
  dplyr::group_by(commodity, period) %>%
  dplyr::summarise(start = min(date), seasonal_sd = sd(seasonality),
                   pattern = list(seasonality)) %>%
  # Compare the earlier and later periods for the same food.
  dplyr::arrange(start) %>%
  dplyr::summarise(seasonal_r = cor(dplyr::first(pattern), dplyr::last(pattern)),
                   amplitude_ratio = dplyr::last(seasonal_sd) / dplyr::first(seasonal_sd))

# 3. Test whether seasonality changed significantly
# Sₘ = monthly seasonal effect before the war
# λₘ = change in the monthly seasonal effect during the war
# H0: All λₘ = 0 (unchanged seasonal pattern)
# H1: At least one λₘ ≠ 0 (changed seasonal pattern)

# Both tests use the original monthly observations in date order.
# Test for a change only when the ADF test rejects a unit root in both periods.
test_data <- gaza_data %>%
  dplyr::left_join(trend, by = c("commodity", "period")) %>%
  dplyr::arrange(date) %>%
  dplyr::group_by(commodity)

# Compare the monthly effects allowing for a separate trend in each period.
# See lmtest::waldtest and sandwich::NeweyWest.
seasonality_results <- test_data %>%
  dplyr::mutate(t = seq_along(date), month = factor(lubridate::month(date))) %>%
  dplyr::summarise(p_value = if (all(adf_p_value < significance_alpha)) {
    # Model 1: unchanged seasonality (yₜ = α + βt + δWarₜ + θ(t × Warₜ) + Sₘ + εₜ)
    mod_same_seasonality <- lm(value ~ t * period + month)
    # Model 2: changing seasonality ( yₜ = α + βt + δWarₜ + θ(t × Warₜ) + Sₘ + λₘWarₜ + εₜ)
    mod_changing_seasonality <- lm(value ~ t * period + month * period)
    V <- sandwich::NeweyWest(mod_changing_seasonality, lag = max_lag, prewhite = FALSE, adjust = TRUE)
    lmtest::waldtest(mod_same_seasonality, mod_changing_seasonality, vcov = V, test = "Chisq")[2, "Pr(>Chisq)"]
  } else NA_real_) %>%
  dplyr::left_join(seasonality_results, by = "commodity")

########################### Correlation #################################
# Calculate contemporaneous Pearson correlations between foods in each period.
# See Hyndman and Athanasopoulos (2021), Section 2.6, and stats::cor.
correlation <- gaza_data %>%
  tidyr::pivot_wider(names_from = commodity) %>%
  split(.$period) %>%
  purrr::map(~ .x %>%
               dplyr::select(-date, -period,-area) %>%
               cor() %>%
               tibble::as_tibble(rownames = "commodity")) %>%
  dplyr::bind_rows(.id = "period")

########################### Equality of means #################################

# yₜ = α + β × Warₜ + εₜ
# β = wartime mean minus pre-war mean
# H0: β = 0

# Test for equal means only if the ADF test in trend rejects a unit root in both periods.
difference_test <- test_data %>%
  dplyr::summarise(p_value = if (all(adf_p_value < significance_alpha)) {
    # War equals 0 before the war and 1 during it. The intercept is the pre-war mean.
    model <- lm(value ~ period)
    # Newey-West adjusts the standard error for unequal variances and serial correlation up to max_lag months.
    V <- sandwich::NeweyWest(model, lag = max_lag, prewhite = FALSE, adjust = TRUE)
    # The two-sided t-test asks whether the mean rose or fell significantly.
    lmtest::coeftest(model, vcov. = V)["periodWar", "Pr(>|t|)"]
  } else NA_real_)

# Calculate each period's mean and standard deviation, then compare the means.
difference <- gaza_data %>%
  dplyr::group_by(commodity, period = tolower(stringr::word(period))) %>%
  dplyr::summarise(mean = mean(value), sd = sd(value), .groups = "drop") %>%
  tidyr::pivot_wider(names_from = period, values_from = c(mean, sd)) %>%
  dplyr::left_join(difference_test, by = "commodity")

# Save the estimates for the descriptive results and forecasts.
analysis_results <- list('trend'= trend,
                         'autocorrelation' = autocorrelation,
                         'correlation' = correlation,
                         'seasonality' = seasonality,
                         'seasonality_results' = seasonality_results,
                         'difference' = difference)

# Script 04 uses a separate unit-root screen for ARIMA on monthly changes.
# ur.df includes an intercept and k lagged differences. punitroot gives the MacKinnon p-value.
# A small p-value rejects the unit root. Use the smallest p-value across lags 0 to 12.
if (endsWith(price_unit, '_change')) {
  analysis_results$stationarity <- gaza_data %>%
    tidyr::expand_grid(df_lag = 0:max_lag) %>%
    dplyr::group_by(commodity, period, df_lag) %>%
    dplyr::summarise(
      df_statistic = urca::ur.df(value, type = 'drift',
                                 lags = dplyr::first(df_lag))@teststat[, 'tau2'],
      df_p_value = urca::punitroot(df_statistic, N = dplyr::n() - 1 - dplyr::first(df_lag)),
      .groups = 'drop'
    ) %>%
    dplyr::slice_min(df_p_value, by = c(commodity, period), with_ties = FALSE)
}

readr::write_rds(analysis_results,
                 file.path(wd_main, 'output', paste0('price_statistics_', price_unit, '_lag', change_lag, '.RDS')))

#----------- 3. Estimates for Tables 2 and A.2 --------------

if (price_unit %in% c('NIS', 'NIS_change')) {
  tables <- list()
  captions <- list()
  series <- if (price_unit == 'NIS') 'NIS' else 'NIS (1-month relative change)'
  test_note <- paste("'-': test was omitted because at least one ADF p-value ≥", significance_alpha)

  periods <- unique(test_data$period)

  # The ADF table ends at 0.01 and 0.99. See tseries::adf.test and Banerjee et al. (1993), Table 4.2.
  captions$trend <- 'Monthly slopes and augmented Dickey-Fuller tests for a unit root.'
  tables$trend <- trend %>%
    dplyr::arrange(match(period, periods)) %>%
    dplyr::mutate(adf_p_value = dplyr::case_when(
      adf_p_value == 0.01 ~ paste0('<', adf_p_value),
      adf_p_value == 0.99 ~ paste0('>', adf_p_value),
      .default = scales::pvalue(adf_p_value))) %>%
    dplyr::summarise(Before = dplyr::first(trend), War = dplyr::last(trend),
                     `ADF p before` = dplyr::first(adf_p_value), `ADF p war` = dplyr::last(adf_p_value), .by = commodity)

  # Peak and low months of the seasonal component in each period.
  # See Hyndman and Athanasopoulos (2021), Section 3.6, and lmtest::waldtest for the joint test.
  captions$seasonality <- paste('Peak / low months, correlation between seasonal patterns and ratio of seasonal SDs.',
                                'Ratio is wartime SD divided by pre-war SD. The Wald test compares monthly effects',
                                'allowing for separate trends.', test_note)
  tables$seasonality <- seasonality %>%
    dplyr::summarise(peak = month.abb[month[which.max(seasonality)]],
                     low = month.abb[month[which.min(seasonality)]], .by = c(commodity, period)) %>%
    tidyr::unite(timing, peak, low, sep = ' / ') %>%
    tidyr::pivot_wider(names_from = period, values_from = timing) %>%
    dplyr::left_join(seasonality_results, by = 'commodity') %>%
    dplyr::relocate(p_value, .after = tidyselect::last_col())

  # Compare the means and standard deviations.
  captions$difference_test <- paste('Means and standard deviations.',
                                    'The test of equal means uses Newey-West standard errors.', test_note)
  tables$difference_test <- difference

  # Save each table separately. Three significant digits keep small monthly slopes visible.
  for (name in names(tables)) {
    title <- paste0('price_', price_unit, '_', name)
    tab <- tables[[name]]
    if ('p_value' %in% names(tab)) tab$p_value <- dplyr::coalesce(scales::pvalue(tab$p_value), '--')
    headers <- stringr::str_replace_all(names(tab), c(commodity = 'Food', sd_ = 'SD ', '_' = ' '))
    tab %>%
      dplyr::mutate(dplyr::across(tidyselect::where(is.numeric), ~ formatC(.x, digits = 3, format = 'fg'))) %>%
      knitr::kable(format = 'latex', booktabs = TRUE, label = title, caption = paste0(series, '. ', captions[[name]]),
                   col.names = headers, align = ifelse(sapply(tab, is.numeric), 'r', 'l'), linesep = '') %>%
      kableExtra::kable_styling(latex_options = 'scale_down') %>%
      stringr::str_replace_all(c(' <' = ' $<$', ' >' = ' $>$', '≥' = '$\\\\geq$')) %>%
      writeLines(file.path(wd_main, 'tables', paste0(title, '.tex')))
  }
}
