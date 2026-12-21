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

data_file <- "filtered_league.csv"
if (!file.exists(data_file)) {
  stop(
    "File non trovato: ", data_file,
    ". Esegui lo script dalla cartella PROGETTO2.",
    call. = FALSE
  )
}

timepoints <- c(10L, 20L, 25L)
timepoint_columns <- unlist(lapply(timepoints, function(minute) {
  paste0(
    c("golddiffat", "xpdiffat", "killsat", "opp_killsat",
      "assistsat", "opp_assistsat"),
    minute
  )
}))
objective_columns <- c(
  "dragons", "opp_dragons",
  "barons", "opp_barons",
  "towers", "opp_towers"
)
required_columns <- c(
  "gameid", "league", "year", "patch", "side", "result",
  timepoint_columns, objective_columns
)

column_names <- names(utils::read.csv(
  data_file,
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

character_columns <- c("gameid", "league", "patch", "side")
numeric_columns <- setdiff(required_columns, c(character_columns, "year", "result"))
column_classes <- setNames(rep("NULL", length(column_names)), column_names)
column_classes[character_columns] <- "character"
column_classes[c("year", "result")] <- "integer"
column_classes[numeric_columns] <- "numeric"

matches <- utils::read.csv(
  data_file,
  colClasses = column_classes,
  na.strings = c("", "NA"),
  check.names = FALSE
)

if (nrow(matches) == 0) {
  stop("Il dataset non contiene partite.", call. = FALSE)
}
if (anyDuplicated(matches$gameid)) {
  stop("Il dataset contiene gameid duplicati: verificare l'unità di analisi.", call. = FALSE)
}
if (any(!matches$result %in% c(0L, 1L))) {
  stop("La variabile result deve contenere solo 0 e 1.", call. = FALSE)
}
if (any(matches$side != "Blue", na.rm = TRUE)) {
  stop("Il dataset atteso deve contenere una riga per partita dal lato Blue.", call. = FALSE)
}

matches$win_blue <- matches$result
matches$year <- factor(matches$year)
matches$league <- factor(matches$league)

timestamp_data <- list()
timestamp_missing <- vector("list", length(timepoints))
names(timestamp_missing) <- as.character(timepoints)
timestamp_coverage_by_league <- vector("list", length(timepoints))
names(timestamp_coverage_by_league) <- as.character(timepoints)

for (minute in timepoints) {
  gold_column <- paste0("golddiffat", minute)
  xp_column <- paste0("xpdiffat", minute)
  kills_column <- paste0("killsat", minute)
  opponent_kills_column <- paste0("opp_killsat", minute)
  assists_column <- paste0("assistsat", minute)
  opponent_assists_column <- paste0("opp_assistsat", minute)

  model_data <- data.frame(
    win_blue = matches$win_blue,
    league = matches$league,
    year = matches$year,
    gold_diff_1000 = matches[[gold_column]] / 1000,
    xp_diff_1000 = matches[[xp_column]] / 1000,
    kills_diff = matches[[kills_column]] - matches[[opponent_kills_column]],
    assists_diff = matches[[assists_column]] - matches[[opponent_assists_column]]
  )
  complete_rows <- stats::complete.cases(model_data)
  timestamp_missing[[as.character(minute)]] <- data.frame(
    minute = minute,
    total_matches = nrow(matches),
    excluded = sum(!complete_rows),
    analyzed = sum(complete_rows)
  )
  timestamp_coverage_by_league[[as.character(minute)]] <- dplyr::summarise(
    dplyr::group_by(
      data.frame(league = matches$league, complete = complete_rows),
      league
    ),
    total_matches = dplyr::n(),
    analyzed = sum(complete),
    excluded = total_matches - analyzed,
    excluded_percent = 100 * excluded / total_matches,
    minute = minute,
    .groups = "drop"
  )
  timestamp_data[[as.character(minute)]] <- model_data[complete_rows, , drop = FALSE]
  if (nrow(timestamp_data[[as.character(minute)]]) == 0) {
    stop("Nessuna partita completa al minuto ", minute, ".", call. = FALSE)
  }
}
timestamp_missing <- do.call(rbind, timestamp_missing)
timestamp_coverage_by_league <- do.call(rbind, timestamp_coverage_by_league)

timestamp_models <- lapply(timestamp_data, function(model_data) {
  stats::glm(
    win_blue ~ gold_diff_1000 + xp_diff_1000 + kills_diff + assists_diff +
      league + year,
    family = stats::binomial(link = "logit"),
    data = model_data
  )
})

model_results <- do.call(rbind, lapply(names(timestamp_models), function(minute) {
  model <- timestamp_models[[minute]]
  coefficients <- summary(model)$coefficients
  interval <- stats::confint.default(model)
  terms <- c("gold_diff_1000", "xp_diff_1000", "kills_diff", "assists_diff")
  data.frame(
    minute = as.integer(minute),
    variable = terms,
    estimate = coefficients[terms, "Estimate"],
    odds_ratio = exp(coefficients[terms, "Estimate"]),
    conf_low = exp(interval[terms, 1]),
    conf_high = exp(interval[terms, 2]),
    p_value = coefficients[terms, "Pr(>|z|)"],
    row.names = NULL
  )
}))
model_results$adjusted_p_value <- stats::p.adjust(
  model_results$p_value,
  method = "holm"
)

timestamp_correlations <- do.call(rbind, lapply(names(timestamp_data), function(minute) {
  model_data <- timestamp_data[[minute]]
  correlation_matrix <- stats::cor(
    model_data[c("gold_diff_1000", "xp_diff_1000", "kills_diff", "assists_diff")]
  )
  pairs <- which(lower.tri(correlation_matrix), arr.ind = TRUE)
  strongest_pair <- which.max(abs(correlation_matrix[pairs]))
  data.frame(
    minute = as.integer(minute),
    variable_1 = rownames(correlation_matrix)[pairs[strongest_pair, 1]],
    variable_2 = colnames(correlation_matrix)[pairs[strongest_pair, 2]],
    correlation = correlation_matrix[pairs[strongest_pair, 1], pairs[strongest_pair, 2]],
    row.names = NULL
  )
}))

timestamp_model_fit <- do.call(rbind, lapply(names(timestamp_models), function(minute) {
  model <- timestamp_models[[minute]]
  null_model <- stats::glm(
    win_blue ~ 1,
    family = stats::binomial(link = "logit"),
    data = timestamp_data[[minute]]
  )
  comparison <- stats::anova(null_model, model, test = "Chisq")
  data.frame(
    minute = as.integer(minute),
    observations = stats::nobs(model),
    blue_win_rate = mean(timestamp_data[[minute]]$win_blue),
    AIC = stats::AIC(model),
    null_deviance_p_value = comparison[2, "Pr(>Chi)"],
    row.names = NULL
  )
}))

metric_names <- c(
  gold_diff_1000 = "Differenza oro (migliaia)",
  xp_diff_1000 = "Differenza XP (migliaia)",
  kills_diff = "Differenza uccisioni",
  assists_diff = "Differenza assist"
)

win_rate_by_metric_quartile <- do.call(rbind, lapply(names(timestamp_data), function(minute) {
  model_data <- timestamp_data[[minute]]
  do.call(rbind, lapply(names(metric_names), function(metric) {
    quartile_data <- data.frame(
      win_blue = model_data$win_blue,
      mean_difference = model_data[[metric]],
      quartile = factor(
        dplyr::ntile(model_data[[metric]], 4),
        levels = 1:4,
        labels = c("Q1", "Q2", "Q3", "Q4")
      )
    )
    dplyr::summarise(
      dplyr::group_by(quartile_data, quartile),
      minute = as.integer(minute),
      metric = unname(metric_names[metric]),
      matches = dplyr::n(),
      mean_difference = mean(mean_difference),
      blue_win_rate = mean(win_blue),
      .groups = "drop"
    )
  }))
}))

objective_data <- data.frame(
  win_blue = matches$win_blue,
  league = matches$league,
  year = matches$year,
  dragon_diff = matches$dragons - matches$opp_dragons,
  baron_diff = matches$barons - matches$opp_barons,
  tower_diff = matches$towers - matches$opp_towers
)
objective_rows <- stats::complete.cases(objective_data)
objective_data <- objective_data[objective_rows, , drop = FALSE]
if (nrow(objective_data) == 0) {
  stop("Nessuna partita completa per gli obiettivi finali selezionati.", call. = FALSE)
}

objective_terms <- c("dragon_diff", "baron_diff", "tower_diff")
objective_models <- lapply(objective_terms, function(variable) {
  stats::glm(
    stats::reformulate(c(variable, "league", "year"), response = "win_blue"),
    family = stats::binomial(link = "logit"),
    data = objective_data
  )
})
names(objective_models) <- objective_terms

objective_results <- do.call(rbind, lapply(objective_terms, function(variable) {
  model <- objective_models[[variable]]
  coefficients <- summary(model)$coefficients
  interval <- stats::confint.default(model)
  data.frame(
    variable = variable,
    estimate = coefficients[variable, "Estimate"],
    odds_ratio = exp(coefficients[variable, "Estimate"]),
    conf_low = exp(interval[variable, 1]),
    conf_high = exp(interval[variable, 2]),
    p_value = coefficients[variable, "Pr(>|z|)"],
    row.names = NULL
  )
}))
objective_results$adjusted_p_value <- stats::p.adjust(
  objective_results$p_value,
  method = "holm"
)

objective_summary <- do.call(rbind, lapply(objective_terms, function(variable) {
  direction <- ifelse(
    objective_data[[variable]] > 0,
    "Vantaggio Blue",
    ifelse(objective_data[[variable]] < 0, "Vantaggio Red", "Parità")
  )
  do.call(rbind, lapply(
    c("Vantaggio Red", "Parità", "Vantaggio Blue"),
    function(level) {
      in_group <- direction == level
      data.frame(
        objective = variable,
        direction = level,
        matches = sum(in_group),
        blue_win_rate = mean(objective_data$win_blue[in_group]),
        row.names = NULL
      )
    }
  ))
}))

overall_summary <- data.frame(
  measure = c(
    "Partite nel database",
    "Vittorie Blue",
    "Percentuale vittorie Blue",
    "Leghe incluse",
    "Anni inclusi"
  ),
  value = c(
    nrow(matches),
    sum(matches$win_blue),
    paste0(round(100 * mean(matches$win_blue), 1), "%"),
    nlevels(matches$league),
    paste(levels(matches$year), collapse = ", ")
  ),
  row.names = NULL
)

cat("Riepilogo dataset:\n")
print(overall_summary, row.names = FALSE)
cat("\nCampione per timestamp:\n")
print(timestamp_missing, row.names = FALSE)
cat("\nCopertura per timestamp e lega:\n")
print(timestamp_coverage_by_league, row.names = FALSE)
cat("\nRisultati dei modelli logistici per timestamp:\n")
print(model_results, row.names = FALSE)
cat("\nMassima correlazione tra i predittori ai timestamp:\n")
print(timestamp_correlations, row.names = FALSE)
cat("\nIndicatori di adattamento dei modelli per timestamp:\n")
print(timestamp_model_fit, row.names = FALSE)
cat("\nCampione per il modello degli obiettivi finali:", nrow(objective_data), "\n")
cat("\nRisultati del modello degli obiettivi finali:\n")
print(objective_results, row.names = FALSE)
cat("\nPercentuale vittorie Blue per vantaggio sugli obiettivi:\n")
print(objective_summary, row.names = FALSE)
