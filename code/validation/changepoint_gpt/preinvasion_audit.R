# Read the original human-coded summaries for the three pre-invasion themes.
read_preinvasion_audit <- function(path) {
  rows <- readr::read_csv(path, show_col_types = FALSE) |>
    dplyr::mutate(Date = as.Date(Date, "%m/%d/%Y")) |>
    dplyr::filter(Date >= as.Date("2021-08-01"), Date <= as.Date("2022-01-01"),
                  Event %in% c("Diplomacy", "Economic Power", "Hard Power")) |>
    dplyr::mutate(signal_code = dplyr::case_when(
      is.na(Signal) | trimws(Signal) == "" ~ "Uncoded",
      trimws(Signal) == "Nothing" ~ "No substantive activity coded",
      TRUE ~ "Substantive activity coded"
    ))
  stopifnot(nrow(rows) > 0L, !anyDuplicated(rows[c("Country", "Date", "Event")]),
            !anyNA(rows$Num_Articles), all(rows$Num_Articles >= 0))
  rows
}
