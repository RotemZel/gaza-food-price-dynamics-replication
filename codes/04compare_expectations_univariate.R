# Forecast each Gaza food's relative price changes with four models, their mean and median, and no change.
# Re-estimate the models every month using a fixed window (Hyndman and Athanasopoulos, 2021, Section 5.10).

rm(list = ls())
library(magrittr)

#--------------------- Settings ---------------------------

wd_main <- here::here()

# Relative changes only. Choose 'NIS', 'NIS_real' or 'USD'.
price_unit <- getOption('gaza.price_unit', 'NIS')

change_lag <- 1L                  # number of months covered by each price change
training_observations <- 60L      # months per model and earlier errors per combined forecast interval
max_horizon <- 12                 # forecast up to one year ahead
interval_level <- 95              # prediction interval coverage in percent
alpha <- (100 - interval_level) / 100  # probability outside the prediction interval
quantile_method <- 1L             # use the value at the requested rank for empirical limits (stats::quantile, type 1)

models <- list(conventional = c('ARIMA', 'TBATS', 'no_change'), volatility = c('AR_SV', 'AR_SV_t'))
sv <- list(coefficient_prior = c(0, 1), # mean and standard deviation of the coefficient prior
           chains = 4L,                 # independent runs pooled for each forecast
           draws = 2000L,               # draws retained from each run
           seed = 2026L)                # repeat the same simulations across runs

#--------------------- 1. Select the relevant data ---------------------------

# Use the change over change_lag months saved by script 04. A value of 0.10 means a 10% rise over that span.
# In USD, keep imported foods.
price_data <- readr::read_rds(file.path(wd_main, 'output', 'price_data.RDS'))

gaza_data <- price_data %>%
  dplyr::filter(area == 'gaza', currency == paste0(price_unit, '_change'), lag == change_lag,
                origin != 'non-food', price_unit != 'USD' | origin == 'imported') %>%
  dplyr::select(date, period, commodity, observed = value) %>%
  dplyr::arrange(commodity, date)

#--------------------- 2. Retrieve analysis results ---------------------------

analysis_results <- readr::read_rds(file.path(wd_main, 'output', 
                                              paste0('price_statistics_', price_unit, '_change_lag', change_lag, '.RDS')))

# Restrict ARIMA to stationary models when the Dickey-Fuller test in 05 rejects a unit root.
stationarity <- analysis_results$stationarity %>%
  dplyr::mutate(stationary = df_p_value <= alpha)

# Keep one effect per calendar month for each food and period.
# The full-period estimates can include months after the last training month.
seasonality <- analysis_results$seasonality %>%
  dplyr::distinct(commodity, period, month, seasonality) %>%
  dplyr::arrange(month)

#--------------------- 3. Forecast each food ---------------------------

set.seed(sv$seed)
forecast_list <- list()

for (food in unique(gaza_data$commodity)) {
  print(paste0("Item is ", food))

  food_prices <- dplyr::filter(gaza_data, commodity == food)

  # Move the training window forward one month at a time, leaving a later month for comparison.
  training_ends <- seq_len(nrow(food_prices) - 1L)

  for (last_month in training_ends[training_ends >= training_observations]) {
    first_month <- last_month - training_observations + 1L
    training_end <- food_prices$date[last_month]
    training <- ts(food_prices$observed[first_month:last_month],
                   end = c(lubridate::year(training_end), lubridate::month(training_end)),
                   frequency = 12)

    # Use the period covering most of the training months. The later middle month breaks a tie.
    training_period <- food_prices$period[ceiling(mean(c(first_month, last_month)))]
    isStat <- dplyr::filter(stationarity, commodity == food, period == training_period)$stationary
    monthly_effect <- dplyr::filter(seasonality, commodity == food, period == training_period)$seasonality

    # Remove the same monthly effects before fitting ARIMA, TBATS and both SV models.
    # See Hyndman and Athanasopoulos (2021), Section 5.7.
    adjusted <- training - monthly_effect[cycle(training)]
    forecast_month <- lubridate::month(training_end + lubridate::period(months = seq_len(max_horizon)))

    # Fit every model to the same training window.
    for (model in c(models$conventional, models$volatility)) 
      {
      if (model == 'ARIMA') {
        # If 05 rejects a unit root, restrict ARIMA to stationary models. Otherwise let it choose differencing.
        # See urca::ur.df and forecast::auto.arima, stationary and seasonal arguments.
        # Compare lag orders by AICc (forecast::auto.arima, ic and stepwise arguments).
        fit <- forecast::auto.arima(adjusted, stationary = isStat, seasonal = FALSE, stepwise = FALSE)
      } else if (model == 'TBATS') {
        # With seasonality supplied by 05, TBATS fits BATS to the remaining variation.
        # See Hyndman and Athanasopoulos (2021), Section 5.7, and forecast::tbats.
        fit <- forecast::tbats(as.numeric(adjusted), use.box.cox = FALSE)
      }

      prediction <- if (model == 'no_change') {
        # Forecast zero change at every horizon. Past changes determine the width of the interval.
        # Hyndman and Athanasopoulos (2021), Table 9.1 and Section 9.8.
        margin <- qnorm(1 - alpha / 2) * sqrt(mean(training^2))
        cbind(lower = -margin, forecast = rep(0, max_horizon), upper = margin)
      } else if (model %in% models$conventional) {
        forecast_i <- forecast::forecast(fit, h = max_horizon, level = interval_level)
        cbind(forecast_i$lower[, 1L], forecast_i$mean, forecast_i$upper[, 1L])
      } else {
        # Let the size of shocks change over time, with normal or Student-t shocks.
        # Clark and Ravazzolo (2012), Working Paper 12-18, Section 3.1.
        # Estimate each chain and simulate its forecasts (Hosszejni and Kastner, 2021, Sections 2.1–2.2 and 4).
        chains <- list()
        for (chain in seq_len(sv$chains)) {
          # Stochastic volatility (SV) lets the typical size of a surprise vary from month to month.
          # AR_SV assumes normal shocks. 
          # AR_SV_t allows unusual shocks more often at the same volatility.
          # Hosszejni and Kastner (2021), Sections 2.1 and 2.2, equations 1 and 2.
          fit <- if (model == 'AR_SV_t') {
            # student's T
            stochvol::svtsample(adjusted, designmatrix = 'ar1',
                               priorbeta = sv$coefficient_prior, draws = sv$draws, quiet = TRUE)
          } else {
            # normal
            stochvol::svsample(adjusted, designmatrix = 'ar1',
                              priorbeta = sv$coefficient_prior, draws = sv$draws, quiet = TRUE)
          }
          chains[[chain]] <- as.matrix(stochvol::predy(predict(fit, steps = max_horizon)))
        }

        # For each month ahead, take the median and interval limits across all simulated forecasts.
        do.call(rbind, chains) %>%
          apply(2L, quantile, probs = c(lower = alpha / 2, median = 0.5, upper = 1 - alpha / 2),
                type = quantile_method) %>%
          t()
      }

      # Restore each forecast month's effect to the forecast and both limits. No change stays at zero.
      if (model != 'no_change') prediction <- prediction + monthly_effect[forecast_month]

      forecast_list[[length(forecast_list) + 1L]] <- tibble::tibble(
        commodity = food, origin_date = training_end, model, horizon = seq_len(max_horizon),
        lower = prediction[, 1L], forecast = prediction[, 2L], upper = prediction[, 3L])
    }
  }
}

#--------------------- 3. Compare forecasts with observed changes ---------------------------

forecasts <- dplyr::bind_rows(forecast_list) %>%
  dplyr::mutate(forecast_date = origin_date + lubridate::period(months = horizon),
                relative_change = change_lag, currency = price_unit) %>%
  dplyr::inner_join(dplyr::select(gaza_data, -period), by = c('commodity', 'forecast_date' = 'date'))

# Combine the four forecasts for the same food and month. Keep no change as a separate benchmark.
# See Wang et al. (2023), Section 2.1, on the mean and median of point forecasts.
combined <- forecasts %>%
  dplyr::filter(model != 'no_change') %>%
  dplyr::summarise(univariate_mean = mean(forecast), univariate_median = median(forecast),
                   .by = c(commodity, origin_date, horizon, forecast_date, relative_change, currency, observed)) %>%
  tidyr::pivot_longer(c(univariate_mean, univariate_median), names_to = 'model', values_to = 'forecast')

# For each food and horizon, take the 95th percentile of each combination's last 60 absolute errors.
# See zoo::rollapplyr for the moving window and stats::quantile, type 1, for the percentile.
margins <- combined %>%
  dplyr::transmute(commodity, model, horizon, forecast_date, error = abs(observed - forecast)) %>%
  dplyr::filter(is.finite(error)) %>%
  dplyr::arrange(forecast_date) %>%
  dplyr::mutate(margin = zoo::rollapplyr(error, training_observations, quantile, probs = 1 - alpha,
                                        type = quantile_method, fill = NA_real_),
                .by = c(commodity, model, horizon))

# Use only errors known by the last training month. The limits start once 60 such errors are available.
combined <- combined %>%
  dplyr::left_join(margins, suffix = c('', '_past'),
                   by = dplyr::join_by(commodity, model, horizon, closest(origin_date >= forecast_date))) %>%
  dplyr::mutate(lower = forecast - margin, upper = forecast + margin) %>%
  dplyr::select(dplyr::all_of(names(forecasts)))

forecasts <- dplyr::bind_rows(forecasts, combined)

#--------------------- 4. Save ---------------------------

readr::write_rds(forecasts, file.path(wd_main, 'output',
                 paste0('forecast_univariate_', price_unit, '_relative', change_lag, '.RDS')))
