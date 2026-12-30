# Compare the final pre-invasion half-year with the preceding 19 half-years.
# Months are indexed by their starts, so August 2021 belongs to the last bin.
change_point_models <- function(monthly_counts) {
  starts <- seq(as.Date("2012-02-01"), as.Date("2021-08-01"), by = "6 months")
  cutoff <- as.Date("2022-02-01")
  themes <- unique(monthly_counts$theme)
  data <- monthly_counts |>
    dplyr::filter(date >= starts[1], date < cutoff) |>
    dplyr::mutate(period = findInterval(date, starts)) |>
    dplyr::group_by(theme, period) |>
    dplyr::summarise(countries = sum(count), .groups = "drop") |>
    tidyr::complete(theme = themes, period = seq_along(starts), fill = list(countries = 0)) |>
    dplyr::mutate(pre_invasion = as.integer(period == length(starts)))

  fits <- lapply(split(data, data$theme), function(x) {
    fit <- lm(countries ~ pre_invasion, data = x)
    coefficients <- summary(fit)$coefficients
    data.frame(theme = x$theme[1],
               earlier_mean = coefficients["(Intercept)", "Estimate"],
               pre_count = x$countries[x$pre_invasion == 1],
               difference = coefficients["pre_invasion", "Estimate"],
               se = coefficients["pre_invasion", "Std. Error"],
               p = coefficients["pre_invasion", "Pr(>|t|)"])
  })
  dplyr::bind_rows(fits)
}
