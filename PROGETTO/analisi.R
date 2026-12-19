required_packages <- c("dplyr", "ggplot2")
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages) > 0) {
  stop(
    "Installa prima i pacchetti richiesti: ",
    paste(missing_packages, collapse = ", "),
    call. = FALSE
  )
}

matches_file <- "LoL_matches_2021_2026.csv"
if (!file.exists(matches_file)) {
  stop(
    "File non trovato: ", matches_file,
    ". Esegui lo script dalla cartella PROGETTO.",
    call. = FALSE
  )
}

required_columns <- c("league", "year", "playoffs", "gamelength")
column_names <- names(utils::read.csv(
  matches_file,
  nrows = 0,
  check.names = FALSE
))
missing_columns <- setdiff(required_columns, column_names)
if (length(missing_columns) > 0) {
  stop(
    "Nel CSV mancano le colonne necessarie: ",
    paste(missing_columns, collapse = ", "),
    call. = FALSE
  )
}

column_classes <- setNames(rep("NULL", length(column_names)), column_names)
column_classes[c("league", "year", "playoffs", "gamelength")] <-
  c("character", "integer", "integer", "numeric")

matches <- utils::read.csv(
  matches_file,
  colClasses = column_classes,
  na.strings = c("", "NA"),
  check.names = FALSE
)

missing_summary <- data.frame(
  variable = required_columns,
  missing_values = vapply(matches[required_columns], function(x) sum(is.na(x)), integer(1)),
  row.names = NULL
)
complete_rows <- stats::complete.cases(matches[required_columns])
excluded_rows <- sum(!complete_rows)
matches <- matches[complete_rows, , drop = FALSE]

if (nrow(matches) == 0) {
  stop("Non restano partite complete per le variabili richieste.", call. = FALSE)
}
if (any(!matches$playoffs %in% c(0L, 1L))) {
  stop("La variabile playoffs deve contenere solo 0 e 1.", call. = FALSE)
}
if (any(!is.finite(matches$gamelength)) || any(matches$gamelength <= 0)) {
  stop("La durata delle partite deve essere positiva e finita.", call. = FALSE)
}

league_frequency <- sort(table(matches$league), decreasing = TRUE)
if (length(league_frequency) < 10) {
  stop("Il dataset contiene meno di 10 campionati.", call. = FALSE)
}
top_leagues <- names(league_frequency)[seq_len(10)]
league_counts <- data.frame(
  league = top_leagues,
  matches = as.integer(league_frequency[top_leagues]),
  row.names = NULL
)

analysis_data <- matches[matches$league %in% top_leagues, , drop = FALSE]
analysis_data$gamelength_minutes <- analysis_data$gamelength / 60
analysis_data$playoffs <- factor(
  analysis_data$playoffs,
  levels = c(0, 1),
  labels = c("Regular season", "Playoffs")
)
analysis_data$year <- factor(
  analysis_data$year,
  levels = sort(unique(analysis_data$year))
)
analysis_data$league <- factor(
  analysis_data$league,
  levels = top_leagues
)

if (nlevels(droplevels(analysis_data$playoffs)) < 2) {
  stop("Nel campione selezionato manca una delle due fasi.", call. = FALSE)
}

duration_by_playoffs <- dplyr::summarise(
  dplyr::group_by(analysis_data, playoffs),
  matches = dplyr::n(),
  mean_minutes = mean(gamelength_minutes),
  sd_minutes = stats::sd(gamelength_minutes),
  median_minutes = stats::median(gamelength_minutes),
  q1_minutes = unname(stats::quantile(gamelength_minutes, 0.25)),
  q3_minutes = unname(stats::quantile(gamelength_minutes, 0.75)),
  .groups = "drop"
)

duration_by_year_phase <- dplyr::summarise(
  dplyr::group_by(analysis_data, year, playoffs),
  matches = dplyr::n(),
  mean_minutes = mean(gamelength_minutes),
  .groups = "drop"
)

lm_base <- stats::lm(
  gamelength_minutes ~ year + league,
  data = analysis_data
)
lm_playoffs <- stats::lm(
  gamelength_minutes ~ playoffs + year + league,
  data = analysis_data
)
gamma_base <- stats::glm(
  gamelength_minutes ~ year + league,
  family = stats::Gamma(link = "log"),
  data = analysis_data
)
gamma_playoffs <- stats::glm(
  gamelength_minutes ~ playoffs + year + league,
  family = stats::Gamma(link = "log"),
  data = analysis_data
)

aic_raw <- stats::AIC(lm_base, lm_playoffs, gamma_base, gamma_playoffs)
aic_comparison <- data.frame(
  model = rownames(aic_raw),
  degrees_of_freedom = aic_raw$df,
  AIC = aic_raw$AIC,
  row.names = NULL
)

gamma_model_comparison <- stats::anova(
  gamma_base,
  gamma_playoffs,
  test = "F"
)

gamma_coefficients <- summary(gamma_playoffs)$coefficients
playoff_coefficient <- gamma_coefficients["playoffsPlayoffs", "Estimate"]
playoff_p_value <- gamma_coefficients["playoffsPlayoffs", "Pr(>|t|)"]
playoff_ratio_ci <- exp(stats::confint.default(gamma_playoffs)[
  "playoffsPlayoffs",
  c("2.5 %", "97.5 %")
])

regular_scenario <- analysis_data
regular_scenario$playoffs <- factor(
  "Regular season",
  levels = levels(analysis_data$playoffs)
)
playoff_scenario <- analysis_data
playoff_scenario$playoffs <- factor(
  "Playoffs",
  levels = levels(analysis_data$playoffs)
)

marginal_predictions <- data.frame(
  phase = c("Regular season", "Playoffs"),
  predicted_minutes = c(
    mean(stats::predict(gamma_playoffs, newdata = regular_scenario, type = "response")),
    mean(stats::predict(gamma_playoffs, newdata = playoff_scenario, type = "response"))
  )
)
marginal_difference_seconds <- diff(marginal_predictions$predicted_minutes) * 60

cat("Partite lette:", nrow(matches) + excluded_rows, "\n")
cat("Partite escluse per valori mancanti:", excluded_rows, "\n")
cat("Partite nei 10 campionati selezionati:", nrow(analysis_data), "\n\n")
cat("Campionati selezionati:\n")
print(league_counts, row.names = FALSE)
cat("\nValori mancanti nelle variabili di analisi:\n")
print(missing_summary, row.names = FALSE)
cat("\nDurata per fase (minuti):\n")
print(duration_by_playoffs, n = Inf)
cat("\nConfronto AIC:\n")
print(aic_comparison, row.names = FALSE)
cat("\nConfronto tra i modelli Gamma annidati:\n")
print(gamma_model_comparison)
cat("\nDifferenza marginale prevista playoff - regular season (secondi): ",
    round(marginal_difference_seconds, 1), "\n", sep = "")
