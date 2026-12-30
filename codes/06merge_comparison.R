rm(list = ls())

library(dplyr)

wd_main <- here::here()

# Identify each forecast type from the file written by script 04 or 05.
forecasts <- list()
files <- list.files(paste0(wd_main, '/output/case_output'),
                    pattern = '^forecast_.*[.]RDS$', full.names = TRUE)

for (i in files) {
  file_i <- readRDS(i)
  file_i$model_type <- if (startsWith(basename(i), 'forecast_multivariate_')) {
    'multivariate'
  } else {
    'univariate'
  }
  forecasts[[i]] <- file_i
}

forecasts <- do.call(rbind, forecasts)

price_data <- readr::read_rds(paste0(wd_main, '/output/price_data.RDS'))

commodities <- price_data %>%
  dplyr::filter(area == 'gaza') %>%
  dplyr::distinct(origin, commodity)

war_date <- as.Date('2023-10-01')

#--------------------- Organise forecast results ---------------------------

forecasts <- forecasts %>%
  tibble::remove_rownames() %>%
  dplyr::mutate(period = dplyr::case_when(forecast_date < war_date ~ 'Before war',
                                          forecast_date >= war_date ~ 'War')) %>%
  dplyr::mutate(model_type = dplyr::if_else(model == 'no_change', '-', model_type)) %>%
  dplyr::relocate(model_type, .after = period) %>%
  dplyr::mutate(origin = commodities$origin[match(commodity, commodities$commodity)],
                .after = commodity) %>%
  dplyr::mutate(dplyr::across(where(is.character), as.factor)) %>%
  dplyr::mutate(error = abs(observed-forecast), .after = upper)

readr::write_rds(forecasts, file.path(wd_main, 'output', 'forecasts.RDS'))
