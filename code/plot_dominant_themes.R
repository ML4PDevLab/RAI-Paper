# Display the leading theme for each actor, country and period.
# Equal-month means are used in the paper and pooled article weights in the alternative.
dominant_theme_map <- function(panel, normalize_country, pool_articles = FALSE) {
  colors <- c(
    bal = "#6A3D9A", di = "#E31A1C", dip = "#1F78B4",
    ep = "#33A02C", hp = "#FF7F00", sp = "#F4C430"
  )
  labels <- c("Backlash", "Domestic Interference", "Diplomacy",
              "Economic Power", "Hard Power", "Soft Power")
  by_period <- panel |>
    dplyr::filter(influencer %in% c("China", "Russia")) |>
    dplyr::mutate(period = dplyr::case_when(
      date < as.Date("2017-01-01") ~ "2012–2016",
      date < as.Date("2022-01-01") ~ "2017–2021",
      TRUE ~ "2022–Aug 2025"
    )) |>
    tidyr::pivot_longer(dplyr::all_of(paste0("rai_idx_", names(colors))),
                        names_prefix = "rai_idx_", names_to = "theme") |>
    dplyr::group_by(country, influencer, period, theme) |>
    dplyr::summarise(rate = if (pool_articles) weighted.mean(value, article_total)
                            else mean(value), .groups = "drop") |>
    dplyr::group_by(country, influencer, period) |>
    dplyr::filter(rate == max(rate)) |>
    dplyr::ungroup() |>
    dplyr::mutate(region = normalize_country(country))
  if (anyDuplicated(by_period[c("region", "influencer", "period")])) {
    stop("Multiple themes tie for the lead. Resolve ties before mapping.")
  }

  world <- ggplot2::map_data("world") |> dplyr::filter(region != "Antarctica")
  stopifnot(all(by_period$region %in% world$region))
  study <- dplyr::inner_join(world, by_period, by = "region", relationship = "many-to-many")
  ggplot2::ggplot(mapping = ggplot2::aes(long, lat, group = group)) +
    ggplot2::geom_polygon(data = world, fill = "grey90", color = "white", linewidth = 0.1) +
    ggplot2::geom_polygon(data = study, ggplot2::aes(fill = theme),
                          color = "grey30", linewidth = 0.15, show.legend = TRUE) +
    ggplot2::scale_fill_manual(values = colors, limits = names(colors), labels = labels) +
    ggplot2::facet_grid(period ~ influencer, switch = "y") +
    ggplot2::coord_quickmap(xlim = c(-120, 170), ylim = c(-37, 58), expand = FALSE) +
    ggplot2::guides(fill = ggplot2::guide_legend(nrow = 2, byrow = TRUE)) +
    ggplot2::theme_void(base_size = 9) +
    ggplot2::theme(
      strip.text = ggplot2::element_text(face = "bold"),
      panel.border = ggplot2::element_rect(fill = NA, color = "grey75", linewidth = 0.25),
      panel.spacing = grid::unit(3, "pt"), legend.position = "bottom",
      legend.title = ggplot2::element_blank(), legend.key.size = grid::unit(9, "pt")
    )
}
