# Reproduce JPR Table 2 and refit after dropping each estimation country.
# Run with Rscript. Only base R and the archived repository inputs are needed.
arg <- grep("^--file=", commandArgs(), value = TRUE)
out <- dirname(normalizePath(gsub("~+~", " ", sub("^--file=", "", arg), fixed = TRUE)))
repo <- normalizePath(file.path(out, "../../../.."))
read_input <- function(path) read.csv(file.path(repo, path), stringsAsFactors = FALSE)

gpt <- read_input("code/validation/changepoint_gpt/event_summaries_gpt_summary.csv")
date <- as.Date(gpt$Date, format = "%m/%d/%Y")
before <- date < as.Date("2022-02-01") |
  (date == as.Date("2022-02-01") & gpt$Flag == "before invasion")
pre <- gpt[before, ]
stopifnot(!anyDuplicated(pre[c("Country", "Event")]), !anyNA(pre$Signal),
          min(date[before]) == as.Date("2021-08-01"))
countries <- read_input("data/strategic_countries.csv")
codes <- read.csv(file.path(out, "country_codes.csv"))
stopifnot(setequal(codes$country, countries$country), !anyDuplicated(codes$ccode1))
dat <- merge(countries, codes, by = "country")
u <- read_input("data/un_ideal_points_avg.csv")
avg <- aggregate(IdealPointDistance ~ ccode1 + country, u, mean, na.rm = TRUE)
partners <- c(west = "AVG_UKO_FRA_USA", russia = "RUS", china = "CHN")
for (term in names(partners)) {
  partner <- avg[avg$country == partners[[term]], ]
  dat[[term]] <- partner$IdealPointDistance[match(dat$ccode1, partner$ccode1)]
}
dat$importer <- dat$impt_export_reliance_import_reliant
dat$exporter <- dat$expt_import_reliance_exporter
themes <- c(diplomacy = "Diplomacy", hard_power = "Hard Power", economic_power = "Economic Power")
for (theme in names(themes)) {
  hits <- pre$Country[pre$Event == themes[[theme]] & pre$Signal != "Nothing"]
  dat[[theme]] <- as.integer(dat$country %in% hits)
}
terms_by_fit <- list(full = c("west", "russia", "importer", "exporter"), china_only = "china")
estimates <- list()
models <- list()
for (theme in names(themes)) {
  for (spec in names(terms_by_fit)) {
    rhs <- terms_by_fit[[spec]]
    sample <- dat[complete.cases(dat[, c(theme, rhs)]), ]
    col_id <- length(models) + 1L
    model <- lm(reformulate(rhs, theme), data = sample)
    models[[col_id]] <- model
    for (omitted in c("(none)", sample$country)) {
      fit <- if (omitted == "(none)") model else update(model, data = sample[sample$country != omitted, ])
      sm <- summary(fit)
      co <- coef(sm)
      estimates[[length(estimates) + 1]] <- data.frame(
        column = col_id, theme = theme, model = spec, omitted = omitted,
        n = nobs(fit), onset_countries = sum(fit$model[[theme]]),
        term = rownames(co), estimate = co[, 1], se = co[, 2], p = co[, 4],
        adj_r2 = sm$adj.r.squared, row.names = NULL
      )
    }
  }
}
fits <- do.call(rbind, estimates)
full <- fits[fits$omitted == "(none)", ]
leave <- fits[fits$omitted != "(none)", ]

# Compare every printed estimate, SE, significance marker, N, and adjusted R-squared.
tex <- readLines(file.path(repo, "writing/figures/tp_full.tex"), warn = FALSE)
entry <- function(label, column) {
  line <- tex[startsWith(trimws(tex), paste(label, "&"))]
  stopifnot(length(line) == 1L)
  trimws(strsplit(line, "&", fixed = TRUE)[[1]][column + 1L])
}
numbers <- function(cell) {
  values <- regmatches(cell, gregexpr("\\\\num\\{[-0-9.]+\\}", cell))[[1]]
  as.numeric(sub("\\}$", "", sub("^\\\\num\\{", "", values)))
}
row_label <- c("(Intercept)" = "Intercept", importer = "Importer", exporter = "Exporter",
               west = "UNIPD (West)", china = "UNIPD (China)", russia = "UNIPD (Russia)")
symbol <- function(p) if (p < .001) "***" else if (p < .01) "**" else if (p < .05) "*" else if (p < .1) "+" else ""
for (i in seq_len(nrow(full))) {
  r <- full[i, ]
  cell <- entry(row_label[[r$term]], r$column)
  vals <- numbers(cell)
  marker <- regmatches(cell, regexpr("[*+]+", cell))
  stopifnot(length(vals) == 2L,
            all(abs(vals - c(r$estimate, r$se)) < .00501),
            identical(paste(marker, collapse = ""), symbol(r$p)),
            numbers(entry("Num.Obs.", r$column)) == r$n,
            abs(numbers(entry("R2 Adj.", r$column)) - r$adj_r2) < .000501)
}
range_rows <- lapply(split(leave, list(leave$column, leave$term), drop = TRUE), function(group) {
  b <- full[full$column == group$column[1] & full$term == group$term[1], ]
  mx <- group[group$omitted == "Mexico", ]
  data.frame(column = b$column, theme = b$theme, model = b$model, term = b$term,
    full_n = b$n, full_estimate = b$estimate, full_se = b$se, full_p = b$p,
    without_mexico = mx$estimate, without_mexico_p = mx$p,
    min_estimate = min(group$estimate), omitted_at_min = group$omitted[which.min(group$estimate)],
    max_estimate = max(group$estimate), omitted_at_max = group$omitted[which.max(group$estimate)],
    min_p = min(group$p), max_p = max(group$p), n_refits_below_05 = sum(group$p < .05))
})
write.csv(do.call(rbind, range_rows), file.path(out, "table2_sensitivity.csv"), row.names = FALSE)
write.csv(fits, file.path(out, "table2_all_refits.csv"), row.names = FALSE)
message("All six original model columns matched. Checked ", nrow(full),
        " estimate/SE/marker cells plus N and adjusted R-squared.")
