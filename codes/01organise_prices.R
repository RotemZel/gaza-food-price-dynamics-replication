# Monthly food prices and relative changes in Gaza, the West Bank, Israel and world markets.

rm(list = ls())

library(tidyverse)

wd_main <- here::here()

#--------------------- 1. Combine food prices ---------------------------

load(paste0(wd_main, '/input/price_food.RData'))     # local_p: food prices in Gaza and the West Bank
load(paste0(wd_main, '/input/global_p.RData'))       # global_p: global prices of rice, sugar and wheat
load(paste0(wd_main, '/input/price_il.RData'))       # il_p: Israeli food prices

min_date = min(local_p$date)

# Use common currency names and start with the first month of the Palestinian series.
price_data <- dplyr::bind_rows(local_p, global_p, il_p) %>%
  dplyr::mutate(area = as.factor(area),
                commodity = as.factor(commodity),
                currency = dplyr::case_when(currency %in% c('local', 'price') ~ 'NIS',
                                            currency == 'local_real' ~ 'NIS_real',
                                            currency %in% c('usd', 'usdprice') ~ 'USD',
                                            .default = currency)) %>%
  dplyr::filter(date >= min_date)

# First month classified as part of the war.
war_date <- as.Date('2023-10-01')

#--------------------- 2. Monthly changes ---------------------------

# A relative change of 0.10 is a 10% rise from the preceding month.
price_data <- price_data %>%
  dplyr::group_by(area, currency, commodity) %>%
  dplyr::arrange(date, .by_group = TRUE) %>%
  dplyr::mutate(perc_change = (price - lag(price)) / lag(price)) %>%
  dplyr::ungroup() %>%
  dplyr::select(date, area, commodity, price, currency, origin, perc_change)

price_data <- price_data %>%
  dplyr::mutate(
    commodity = commodity %>% stringr::str_replace_all(c(rice_long = 'long rice', rice_small = 'short rice', '_' = ' ')),
    commodity = stringr::str_to_sentence(commodity)
  ) %>%
  dplyr::mutate(period = case_when(date < war_date ~ 'Before the war',
                                   date >= war_date ~ 'War'))

price_data <- price_data %>%
  tidyr::pivot_longer(cols = c(price, perc_change),
                      names_to = "measure") %>%
  dplyr::mutate(lag = dplyr::if_else(measure == 'perc_change', 1L, NA_integer_),
                currency = dplyr::if_else(measure == 'perc_change', paste0(currency, '_change'), currency),
                .keep = 'unused') %>%
  tidyr::drop_na(value) %>%
  dplyr::relocate(lag, .before = period)

#--------------------- 3. Save Data ---------------------------

readr::write_rds(price_data, file = paste0(wd_main, '/output/price_data.RDS'))

#--------------------- 4. Table 3. Prices in nominal shekels ---------------------------

gaza_data <- price_data %>%
  dplyr::filter(area == 'gaza', currency == 'NIS') %>%
  dplyr::arrange(period, commodity, date)

# Order commodities by origin
commodities <- gaza_data %>%
  dplyr::group_by(origin, commodity) %>%
  dplyr::summarise(Peak = format(date[which.max(value)], "%b %Y"),
                   .groups = "drop") %>%
  dplyr::arrange(origin, commodity)

# Descriptive statistics
price_table <- gaza_data %>%
  dplyr::mutate(Commodity = factor(commodity, levels = commodities$commodity)) %>%
  modelsummary::datasummary(
    Commodity ~ value * ((`Median price` = median) + (`Maximum price` = max)) * period,
    data = .,
    add_columns = dplyr::select(commodities, Peak),
    align = "lrrrrc",
    output = "kableExtra",
    format = "latex",
    title = 'Food prices in the Gaza Strip before and during the war (NIS)'
  ) %>%
  kableExtra::pack_rows(index = table(stringr::str_to_title(commodities$origin)))

price_table %>%
  writeLines(file.path(wd_main, "tables", "descriptive_price_NIS.tex"))
