rm(list = ls())
library(dplyr)

wd_main <- here::here()
forecasts <- readr::read_rds(paste0(wd_main, '/output/forecasts.RDS'))

# Compare forecasts using MAE and RMSE at each horizon from 1 to 12 months.
accuracy <- list()
for (m in c('mae', 'rmse')) {
  if (m == 'mae') {
    scores <- forecasts %>%
      dplyr::mutate(mae = mean(error), .by = c(period, model, model_type, commodity, horizon, currency))
  } else {
    scores <- forecasts %>%
      dplyr::mutate(rmse = sqrt(mean(error^2)), .by = c(period, model, model_type, commodity, horizon, currency))
  }

  cases <- scores %>%
    dplyr::distinct(period, commodity, horizon, currency)
  accuracy_m <- list()

  for (i in seq_len(nrow(cases))) {
    case <- cases[i, ]

    # Compare the lowest-error forecast of each type with the no-change benchmark.
    error_case <- scores %>%
      dplyr::semi_join(case, by = names(case)) %>%
      dplyr::group_by(model_type) %>%
      dplyr::slice_min(order_by = .data[[m]]) %>%
      dplyr::arrange(forecast_date) %>%
      dplyr::ungroup()

    # Match the three types by month. Count identical errors from tied models once.
    errors <- error_case %>%
      dplyr::distinct(forecast_date, model_type, error) %>%
      tidyr::pivot_wider(names_from = model_type, values_from = error) %>%
      tidyr::drop_na() %>%
      dplyr::select(-forecast_date) %>%
      as.matrix()
    
    # Joint test of equal predictive accuracy across the three types.
    # See Mariano and Preve (2012) and multDM::MDM.test.
    DM_test <- multDM::MDM.test(
      realized = rep(0, nrow(errors)),
      evaluated = t(errors),
      q = 0,
      loss.type = if (m == 'mae') 'AE' else 'SE'
    )

    # Store the joint p-value with the smallest error for each comparison.
    accuracy_m[[i]] <- error_case %>%
      dplyr::mutate(better_forecast = dplyr::if_else(.data[[m]] == min(.data[[m]]),
                                                    as.numeric(DM_test$p.value), 0)) %>%
      dplyr::distinct(commodity, origin, model, model_type, horizon, relative_change,
                      currency, period, .data[[m]], better_forecast)
  }
  accuracy[[m]] <- do.call(rbind, accuracy_m)
}

readr::write_rds(accuracy, file = paste0(wd_main, '/output/accuracy.RDS'))
