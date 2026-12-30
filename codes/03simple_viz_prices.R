# Gaza food prices before and during the war. Run the settings, then any one figure.

rm(list = ls())
library(tidyverse)

#--------------------- Settings ---------------------------

wd_main <- here::here()
# Figures 1, 2 and A.1 use nominal shekels.
price_unit <- 'NIS'
change_lag <- 1             # monthly change in script 02
multiplier <- 100           # display fractional changes as percentages
significance_alpha <- 0.05  # significance level used in 02
save_graphs <- TRUE         # save each figure as a PDF
a4 <- c(short = 210, long = 297)  # A4 sides in millimetres
r_precision <- 0.01         # show correlations to two decimal places

# Colours for the three markets and the two periods.
market_colours <- c(gaza = '#222222', wb = '#0072B2', il = '#D55E00')
period_colours <- c(before = '#999999', war = '#D55E00')
war_line <- '#b2182b'

# Figures 1B, 2 and A.1 use the monthly changes analysed in script 02.
series <- paste0(price_unit, '_change_lag', change_lag)
analysis_results <- readr::read_rds(file.path(wd_main, 'output', paste0('price_statistics_', series, '.RDS')))
periods <- analysis_results$seasonality %>%
  dplyr::summarise(start = min(date), end = max(date), .by = period) %>%
  dplyr::arrange(start)

# Label the periods covered by the relative changes.
period_dates <- paste(periods$period, format(periods$start, '(%b %Y'), 'to', format(periods$end, '%b %Y)'),
                      collapse = '   |   ')
subtitle <- paste0('Price changes in NIS (%/', change_lag, '-month)\n', period_dates)
war_date <- max(periods$start)
graph_folder <- file.path(wd_main, 'graphs')

# Keep the white background and grey food labels.
figure_theme <- ggplot2::theme_minimal() +
  ggplot2::theme(
    plot.background = ggplot2::element_rect(fill = 'white', colour = NA),
    panel.background = ggplot2::element_rect(fill = 'white', colour = NA),
    panel.grid.minor = ggplot2::element_blank(),
    strip.background = ggplot2::element_rect(fill = '#f2f2f2', colour = NA),
    strip.text = ggplot2::element_text(face = 'bold'),
    legend.position = 'bottom',
    legend.title = ggplot2::element_blank()
  )

#--------------------- Figure 1. Prices and variability of price changes ---------------------------

# A. Recorded prices across markets
prices <- readr::read_rds(file.path(wd_main, 'output', 'price_data.RDS')) %>%
  dplyr::filter(currency == price_unit,
                commodity %in% analysis_results$difference$commodity)

origins <- table(as.character(dplyr::distinct(prices, origin, commodity)$origin))
trajectories <- list()

for (o in names(origins)) {
  trajectories[[o]] <- prices %>%
    dplyr::filter(origin == o) %>%
    ggplot2::ggplot(ggplot2::aes(date, value, colour = area)) +
    ggplot2::annotate('rect', xmin = war_date, xmax = max(prices$date),
                      ymin = -Inf, ymax = Inf, fill = period_colours['war'], alpha = 0.1) +
    ggplot2::geom_vline(xintercept = war_date, colour = war_line,
                        linetype = 'dashed', linewidth = 0.5) +
    ggplot2::geom_line(linewidth = 0.65, show.legend = TRUE) +
    ggplot2::facet_wrap(~commodity, scales = 'free_y', ncol = 3) +
    ggplot2::scale_colour_manual(values = market_colours, limits = names(market_colours),
                                 labels = c(gaza = 'Gaza', wb = 'West Bank', il = 'Israel')) +
    ggplot2::scale_x_date(date_labels = '%Y', limits = range(prices$date)) +
    ggplot2::labs(x = NULL, y = stringr::str_to_title(o)) +
    figure_theme +
    ggplot2::theme(
      axis.title.y = ggplot2::element_text(face = 'bold', margin = ggplot2::margin(r = 3)),
      axis.text.x = if (o == tail(names(origins), 1))
        ggplot2::element_text(angle = 45, hjust = 1) else ggplot2::element_blank()
    )
}

trajectories <- patchwork::wrap_plots(
  trajectories, ncol = 1, heights = ceiling(as.numeric(origins) / 3), guides = 'collect'
) +
  patchwork::plot_annotation(
    title = 'A. Prices in NIS per kg or litre', theme = figure_theme
  ) &
  ggplot2::theme(legend.position = 'bottom')

trajectories

# B. Mean and standard deviation of relative price changes in Gaza
variability <- analysis_results$difference %>%
  tidyr::pivot_longer(c(mean_before, mean_war, sd_before, sd_war),
                      names_to = c('statistic', 'period'), names_sep = '_') %>%
  dplyr::mutate(
    p = ifelse(statistic == 'mean' & period == 'war' & !is.na(p_value),
               scales::pvalue(p_value, add_p = TRUE), ''),
    statistic = ifelse(statistic == 'mean', 'Mean (%)',
                       'Standard deviation (percentage points)')
  ) %>%
  ggplot2::ggplot(ggplot2::aes(multiplier * value, forcats::fct_rev(commodity))) +
  ggplot2::geom_line(ggplot2::aes(group = commodity), colour = period_colours['before']) +
  ggplot2::geom_point(ggplot2::aes(colour = period, shape = period), size = 3) +
  ggplot2::geom_text(ggplot2::aes(x = Inf, label = p), hjust = 1, size = 3) +
  ggplot2::facet_wrap(~statistic, scales = 'free_x') +
  ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0.05, 0.3))) +
  ggplot2::scale_colour_manual(values = period_colours, labels = periods$period) +
  ggplot2::scale_shape_discrete(labels = periods$period) +
  ggplot2::labs(x = NULL, y = NULL, title = paste0('B. ', change_lag, '-month price changes in Gaza')) +
  figure_theme


# Combine and save Figure 1
viz_prices <- patchwork::wrap_plots(
  patchwork::wrap_elements(full = trajectories),
  variability, ncol = 1, heights = c(1.4, 1)
) +
  patchwork::plot_annotation(
    theme = figure_theme
  )

print(viz_prices)

if (save_graphs) {
  ggplot2::ggsave(
    file.path(tempdir(), paste0('viz_prices_', price_unit, '_lag', change_lag, '.pdf')),
    viz_prices, width = a4['short'], height = a4['long'], units = 'mm'
  ) %>%
    file.copy(to = graph_folder, overwrite = TRUE)
}

#--------------------- Figure A.1. Temporal structure in Gaza ---------------------------

# For each food, show the earlier period above the later one.
heatmap_theme <- list(
  figure_theme,
  ggplot2::scale_y_discrete(limits = rev(periods$period), expand = c(0, 0)),
  ggplot2::theme(strip.text.y.left = ggplot2::element_text(angle = 0),
                 strip.text.y.right = ggplot2::element_text(angle = 0),
                 strip.placement = 'outside',
                 legend.title = ggplot2::element_text(face = 'bold'))
)

# A. A star marks rejection of a unit root in that period.
# See Hyndman and Athanasopoulos (2021), Section 2.8, and tseries::adf.test, Banerjee et al. (1993), Table 4.2.
lags <- sort(unique(analysis_results$autocorrelation$lag))
dependence <- analysis_results$autocorrelation %>%
  ggplot2::ggplot(ggplot2::aes(y = period)) +
  ggplot2::geom_tile(ggplot2::aes(x = lag, fill = autocorrelation), colour = 'white') +
  ggplot2::geom_text(data = dplyr::filter(analysis_results$trend, adf_p_value < significance_alpha),
                     x = 0, label = '*', size = 5, vjust = 0.75) +
  ggplot2::facet_grid(commodity ~ ., switch = 'y') +
  ggplot2::scale_x_continuous(breaks = c(0, lags), labels = c('ADF', lags), position = 'top') +
  viridis::scale_fill_viridis(option = 'F', direction = -1, limits = c(-1, 1)) +
  ggplot2::labs(x = 'Lag in months', y = NULL, fill = 'Autocorrelation', 
                title = 'A. Dependence on earlier price') +
  heatmap_theme

# B. Compare the seasonal pattern and its magnitude. The Wald test allows separate trends.
# See Hyndman and Athanasopoulos (2021), Section 3.6, and 02, seasonality_results, lmtest::waldtest.
seasonal_labels <- analysis_results$seasonality_results %>%
  dplyr::mutate(wald = scales::pvalue(p_value, add_p = TRUE),
                wald = dplyr::case_when(is.na(p_value) ~ 'No test', p_value < significance_alpha ~ paste0(wald, '*'),
                                        .default = wald)) %>%
  dplyr::transmute(commodity, label = sprintf('Ratio %.1f\n%s', amplitude_ratio, wald)) %>%
  tibble::deframe()

seasonality <- analysis_results$seasonality %>%
  dplyr::distinct(commodity, period, month, seasonality) %>%
  ggplot2::ggplot(ggplot2::aes(month, period, fill = multiplier * seasonality)) +
  ggplot2::geom_tile(colour = 'white') +
  ggplot2::facet_grid(commodity ~ ., labeller = ggplot2::labeller(commodity = seasonal_labels)) +
  ggplot2::scale_x_continuous(breaks = seq_along(month.abb), labels = month.abb, position = 'top', expand = c(0, 0)) +
  viridis::scale_fill_viridis(option = 'F', direction = -1,
                               limits = c(-1, 1) * multiplier * max(abs(analysis_results$seasonality$seasonality))) +
  ggplot2::labs(x = NULL, y = NULL, fill = '%',
                title = 'B. Monthly seasonal effects') +
  heatmap_theme

viz_seasonality_dependence <- patchwork::wrap_plots(dependence, seasonality) +
  patchwork::plot_annotation(
    title = 'Persistence and seasonality of price changes in Gaza', subtitle = subtitle, theme = figure_theme
  )

print(viz_seasonality_dependence)
if (save_graphs) {
  filename <- paste0('viz_seasonality_dependence_', series, '.pdf')
  ggplot2::ggsave(file.path(tempdir(), filename), viz_seasonality_dependence, width = a4['long'], height = a4['short'], units = 'mm') %>%
    file.copy(to = graph_folder, overwrite = TRUE)
}

#--------------------- Figure 2. Price synchronisation in Gaza ---------------------------

# Show each food pair once. Read the correlations from before the war to wartime.
# See Hyndman and Athanasopoulos (2021), Section 2.6.
correlations <- analysis_results$correlation %>%
  tidyr::pivot_longer(-c(period, commodity), names_to = 'other', values_to = 'r') %>%
  dplyr::filter(commodity > other) %>%
  dplyr::summarise(before = r[period == dplyr::first(periods$period)],
                   war = r[period == dplyr::last(periods$period)], .by = c(commodity, other)) %>%
  dplyr::mutate(change = war - before,
                label = sprintf('"%s" %%->%% "%s"', scales::number(before, accuracy = r_precision),
                                scales::number(war, accuracy = r_precision)))

viz_correlation <- correlations %>%
  ggplot2::ggplot(ggplot2::aes(other, forcats::fct_rev(commodity))) +
  ggplot2::geom_tile(ggplot2::aes(fill = change), colour = 'white') +
  ggplot2::geom_label(ggplot2::aes(label = label), parse = TRUE, linewidth = 0, size = 3.5) +
  viridis::scale_fill_viridis(option = 'F', direction = -1,
                               limits = c(-1, 1) * max(abs(correlations$change))) +
  ggplot2::labs(x = NULL, y = NULL, fill = 'Change in correlation', title = 'Correlation change of food price changes in Gaza',
                subtitle = subtitle) +
  figure_theme +
  ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1),
                 legend.title = ggplot2::element_text(face = 'bold'))

print(viz_correlation)

if (save_graphs) {
  filename <- paste0('viz_correlation_', series, '.pdf')
  ggplot2::ggsave(file.path(tempdir(), filename), viz_correlation, width = a4['long'], height = a4['short'], units = 'mm') %>%
    file.copy(to = graph_folder, overwrite = TRUE)
}
