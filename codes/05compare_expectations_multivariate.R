# Forecast each Gaza food's relative price changes, measured monthly, using its history and changes across markets.
# Random forest and gradient boosting, combined with equal weights and with weights that minimise past MAE.
# See Breiman (2001), Section 11, and Friedman (2001), Sections 4.1 and 5, for the two regression models.
# https://doi.org/10.1023/A:1010933404324 and https://doi.org/10.1214/aos/1013203451
# Rolling forecasts and MAE: Hyndman and Athanasopoulos (2021), Sections 5.8 and 5.10, https://otexts.com/fpp3/toolbox.html

rm(list = ls())
library(magrittr)

#--------------------- Settings ---------------------------

wd_main <- here::here()

# Relative changes only. Choose 'NIS', 'NIS_real' or 'USD'.
price_unit <- getOption('gaza.price_unit', 'NIS')

change_lag <- 1L                  # months covered by each price change
training_observations <- 60L      # months per model and past outcomes used for weights and intervals
weight_limits <- c(0, 1)          # restrict weight each model can receive
interval_level <- 95
quantile_method <- 1L             # 95th percentile absolute errors without interpolation.
max_horizon <- 12                 # longest forecast horizon, in months
seed <- 2026L                     # repeat the same tree fits on each run

# The additive GBM estimates separate effects. The other GBM also allows two predictors to interact.
gbm_settings <- list(
  interactions = list(first = 1L, depth = 2L, rate = 1 / training_observations),
  additive = list(first = formals(gbm::gbm)$n.trees, depth = 1L, rate = formals(gbm::gbm)$shrinkage))

#--------------------- 1. Prepare the monthly changes ---------------------------

# Use the change over change_lag months.
gaza_data <- readr::read_rds(file.path(wd_main, 'output', 'price_data.RDS')) %>%
  dplyr::filter(currency == paste0(price_unit, '_change'),
                lag == change_lag,
                # In USD, keep imported foods.
                price_unit != 'USD' | origin == 'imported') %>%
  # Add the market to the names of series outside Gaza.
  dplyr::mutate(commodity = ifelse(area == 'gaza', commodity, paste(commodity, area, sep = '_')))

# Only Gaza foods are forecast. Keep the price series in the selected currency together.
foods <- sort(unique(gaza_data$commodity[gaza_data$area == 'gaza']))
gaza_data <- gaza_data %>%
  tidyr::pivot_wider(id_cols = date, names_from = commodity, names_sort = TRUE) %>%
  dplyr::arrange(date)

#--------------------- 2. Forecast each food at each horizon ---------------------------

forecast_list <- list()

for (food in foods)
{
  # Include the target food's past change alongside the other price series.
  other_prices <- setdiff(names(gaza_data), c('date', food))
  predictors <- c('observed_lag', other_prices)

  for (h in seq_len(max_horizon))
  {
    # Pair each month's price change with the predictors observed one forecast horizon earlier.
    data <- gaza_data %>%
      dplyr::transmute(date, observed = .data[[food]],
                       observed_lag = dplyr::lag(observed, h),
                       factor_date = dplyr::lag(date, h),
                       dplyr::across(dplyr::all_of(other_prices), ~ dplyr::lag(.x, h))) %>%
      dplyr::filter(factor_date == date - lubridate::period(months = h)) %>%
      as.data.frame()

    monthly_forecasts <- list()

    # Estimate RF and GBM using rolling windows of 60 observations.
    # Start once a full training window is available.
    test_obs <- dplyr::filter(data, factor_date >= data$date[training_observations])
    tree_gain <- data.frame(date = as.Date(character()), model = character(), trees = integer(), gain = numeric())

    for (i in seq_len(nrow(test_obs)))
    {
      # Use only price changes known by the last training month.
      training_end <- test_obs$factor_date[i]
      training <- tail(data[data$date <= training_end, ], training_observations)
      x <- as.matrix(training[predictors])
      testing <- as.matrix(test_obs[i, predictors])
      past_obs <- test_obs[test_obs$date <= training_end, ]

      # Each forest split considers one randomly chosen predictor. See Hastie et al. (2009), p. 588.
      forest <- ranger::ranger(x = x, y = training$observed, mtry = 1L,
                               seed = seed, oob.error = FALSE, num.threads = 0)
      rf <- predict(forest, testing, num.threads = 0)$predictions

      # Start with the additive GBM. Then compare the absolute errors recorded for both GBMs.
      best <- 'additive'
      if (nrow(past_obs) > 0) {
        mae <- colMeans(past_obs[names(gbm_settings)])
        best <- names(which.min(mae))
      }

      # Add trees while their mean reduction in earlier absolute errors stays positive.
      for (form in names(gbm_settings)) {
        setting <- gbm_settings[[form]]
        earlier <- subset(tree_gain, date <= training_end & model == form)
        mean_gain <- tapply(earlier$gain, earlier$trees, mean)
        trees <- setting$first + sum(dplyr::cumall(mean_gain > 0))

        set.seed(seed)
        fit <- gbm::gbm.fit(x = x, y = training$observed, distribution = 'gaussian',
                            # Fit one extra tree to test for later months.
                            n.trees = trees + 1L, interaction.depth = setting$depth,
                            shrinkage = setting$rate, verbose = FALSE)
        if (form == best) gbm <- predict(fit, testing, n.trees = trees)

        # Record each GBM's absolute error and the reduction in error from each extra tree.
        trial <- setting$first:(trees + 1L)
        error <- abs(test_obs$observed[i] - as.numeric(predict(fit, testing, n.trees = trial)))
        test_obs[i, form] <- error[trial == trees]
        tree_gain <- rbind(tree_gain, data.frame(date = test_obs$date[i], model = form,
                                                 trees = trial[-1], gain = -diff(error)))
      }

      # Combined forecast = rf_weight × RF + (1 − rf_weight) × GBM.
      # Use equal weights until 60 past outcomes are known. Then minimise MAE by median regression.
      past_obs <- tail(past_obs, training_observations)
      rf_weight <- 1 / 2
      if (nrow(past_obs) == training_observations && any(past_obs$rf != past_obs$gbm)) {
        rf_weight <- coef(quantreg::rq(I(observed - gbm) ~ 0 + I(rf - gbm), data = past_obs))[[1]]
        rf_weight <- max(weight_limits[1], min(weight_limits[2], rf_weight))
      }

      # Combine the two forecasts. See Wang et al. (2023), Sections 2.1 and 2.6.
      test_obs[i, c('rf', 'gbm')] <- c(rf[1], gbm[1])
      monthly_forecasts[[length(monthly_forecasts) + 1L]] <- data.frame(
        commodity = food, origin_date = training_end, horizon = h,
        forecast_date = test_obs$date[i], observed = test_obs$observed[i],
        rf, gbm, rf_gbm = (rf + gbm) / 2, rf_gbm_mae = rf_weight * rf + (1 - rf_weight) * gbm)
    }

    # Use the 95th percentile of the last 60 absolute errors known at the forecast origin.
    forecast_list[[length(forecast_list) + 1L]] <- dplyr::bind_rows(monthly_forecasts) %>%
      dplyr::arrange(forecast_date) %>%
      tidyr::pivot_longer(rf:rf_gbm_mae, names_to = 'model', values_to = 'forecast') %>%
      dplyr::mutate(error = abs(observed - forecast)) %>%
      dplyr::mutate(prediction_interval = zoo::rollapplyr(error,
                                                          width = list(-seq(from = h, length.out = training_observations)),
                                                          FUN = quantile,
                                                          probs = interval_level / 100,
                                                          type = quantile_method, fill = NA_real_), .by = model) %>%
      dplyr::transmute(commodity, origin_date, model, horizon,
                       lower = forecast - prediction_interval, forecast,
                       upper = forecast + prediction_interval, forecast_date,
                       relative_change = change_lag, currency = price_unit, observed)
  }
}

forecasts <- dplyr::bind_rows(forecast_list)

#--------------------- 3. Save ---------------------------

readr::write_rds(forecasts, file.path(wd_main, 'output',
                                      paste0('forecast_multivariate_', price_unit, '_relative', change_lag, '.RDS')))
