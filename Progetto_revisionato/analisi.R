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
    ". Esegui lo script dalla cartella Progetto_revisionato.",
    call. = FALSE
  )
}

timepoints <- c(10L, 20L, 25L)
timepoint_columns <- unlist(lapply(timepoints, function(minute) {
  paste0(
    c(
      "golddiffat", "xpdiffat", "csdiffat",
      "killsat", "opp_killsat",
      "assistsat", "opp_assistsat"
    ),
    minute
  )
}))
objective_columns <- c(
  "dragons", "opp_dragons",
  "barons", "opp_barons",
  "towers", "opp_towers",
  "inhibitors", "opp_inhibitors"
)
required_columns <- c(
  "gameid", "league", "year", "side", "result",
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

character_columns <- c("gameid", "league", "side")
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

candidate_labels <- c(
  gold_diff_1000 = "Differenza oro (per 1.000)",
  xp_diff_1000 = "Differenza XP (per 1.000)",
  cs_diff_10 = "Differenza CS (per 10)",
  kills_diff = "Differenza uccisioni (per 1)",
  assists_diff = "Differenza assist (per 1)"
)
candidate_variables <- names(candidate_labels)
timestamp_data <- list()
timestamp_models <- list()
timestamp_full_models <- list()
timestamp_selection <- list()
timestamp_missing <- vector("list", length(timepoints))
names(timestamp_missing) <- as.character(timepoints)
timestamp_coverage_by_league <- vector("list", length(timepoints))
names(timestamp_coverage_by_league) <- as.character(timepoints)

for (minute in timepoints) {
  suffix <- as.character(minute)
  model_data <- data.frame(
    win_blue = matches$win_blue,
    league = matches$league,
    year = matches$year,
    gold_diff_1000 = matches[[paste0("golddiffat", suffix)]] / 1000,
    xp_diff_1000 = matches[[paste0("xpdiffat", suffix)]] / 1000,
    cs_diff_10 = matches[[paste0("csdiffat", suffix)]] / 10,
    kills_diff = matches[[paste0("killsat", suffix)]] -
      matches[[paste0("opp_killsat", suffix)]],
    assists_diff = matches[[paste0("assistsat", suffix)]] -
      matches[[paste0("opp_assistsat", suffix)]]
  )

  complete_rows <- stats::complete.cases(model_data)
  timestamp_missing[[suffix]] <- data.frame(
    minute = minute,
    total_matches = nrow(matches),
    excluded = sum(!complete_rows),
    analyzed = sum(complete_rows)
  )
  timestamp_coverage_by_league[[suffix]] <- dplyr::summarise(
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

  model_data <- model_data[complete_rows, , drop = FALSE]
  if (nrow(model_data) == 0) {
    stop("Nessuna partita completa al minuto ", minute, ".", call. = FALSE)
  }
  timestamp_data[[suffix]] <- model_data

  base_formula <- win_blue ~ league + year
  full_formula <- stats::reformulate(
    c(candidate_variables, "league", "year"),
    response = "win_blue"
  )
  base_model <- stats::glm(
    base_formula,
    family = stats::binomial(link = "logit"),
    data = model_data
  )
  full_model <- stats::glm(
    full_formula,
    family = stats::binomial(link = "logit"),
    data = model_data
  )
  forward_model <- stats::step(
    base_model,
    scope = list(lower = base_formula, upper = full_formula),
    direction = "both",
    trace = 0
  )
  backward_model <- stats::step(
    full_model,
    scope = list(lower = base_formula, upper = full_formula),
    direction = "both",
    trace = 0
  )
  selection_candidates <- list(
    "Modello base" = base_model,
    "Modello completo" = full_model,
    "Selezione in avanti" = forward_model,
    "Selezione all'indietro" = backward_model
  )
  candidate_aic <- vapply(selection_candidates, stats::AIC, numeric(1))
  selected_method <- names(which.min(candidate_aic))
  selected_model <- selection_candidates[[selected_method]]

  timestamp_full_models[[suffix]] <- full_model
  timestamp_models[[suffix]] <- selected_model
  selected_variables <- intersect(
    candidate_variables,
    attr(stats::terms(selected_model), "term.labels")
  )
  timestamp_selection[[suffix]] <- data.frame(
    minute = minute,
    observations = stats::nobs(selected_model),
    selected_variables = if (length(selected_variables) == 0) {
      "Nessuna"
    } else {
      paste(unname(candidate_labels[selected_variables]), collapse = "; ")
    },
    selection_method = selected_method,
    n_selected = length(selected_variables),
    AIC_base = stats::AIC(base_model),
    AIC_full = stats::AIC(full_model),
    AIC_selected = stats::AIC(selected_model),
    row.names = NULL
  )
}

timestamp_missing <- do.call(rbind, timestamp_missing)
timestamp_coverage_by_league <- do.call(rbind, timestamp_coverage_by_league)
rownames(timestamp_missing) <- NULL
timestamp_coverage_by_league <- as.data.frame(timestamp_coverage_by_league)
rownames(timestamp_coverage_by_league) <- NULL
timestamp_selection <- do.call(rbind, timestamp_selection)
rownames(timestamp_selection) <- NULL

model_results <- do.call(rbind, lapply(names(timestamp_models), function(minute) {
  model <- timestamp_models[[minute]]
  coefficients <- summary(model)$coefficients
  terms <- intersect(candidate_variables, rownames(coefficients))
  if (length(terms) == 0) {
    return(NULL)
  }
  interval <- stats::confint.default(model)
  data.frame(
    minute = as.integer(minute),
    variable = terms,
    label = unname(candidate_labels[terms]),
    estimate = coefficients[terms, "Estimate"],
    odds_ratio = exp(coefficients[terms, "Estimate"]),
    conf_low = exp(interval[terms, 1]),
    conf_high = exp(interval[terms, 2]),
    p_value = coefficients[terms, "Pr(>|z|)"],
    row.names = NULL
  )
}))
if (is.null(model_results)) {
  model_results <- data.frame(
    minute = integer(),
    variable = character(),
    label = character(),
    estimate = numeric(),
    odds_ratio = numeric(),
    conf_low = numeric(),
    conf_high = numeric(),
    p_value = numeric()
  )
}
rownames(model_results) <- NULL

timestamp_correlations <- do.call(rbind, lapply(names(timestamp_data), function(minute) {
  model_data <- timestamp_data[[minute]]
  correlation_matrix <- stats::cor(model_data[candidate_variables])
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
rownames(timestamp_correlations) <- NULL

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
rownames(timestamp_model_fit) <- NULL

win_rate_by_metric_quartile <- do.call(rbind, lapply(names(timestamp_data), function(minute) {
  model_data <- timestamp_data[[minute]]
  do.call(rbind, lapply(candidate_variables, function(variable) {
    quartile_data <- data.frame(
      win_blue = model_data$win_blue,
      mean_difference = model_data[[variable]],
      quartile = factor(
        dplyr::ntile(model_data[[variable]], 4),
        levels = 1:4,
        labels = c("Q1", "Q2", "Q3", "Q4")
      )
    )
    dplyr::summarise(
      dplyr::group_by(quartile_data, quartile),
      minute = as.integer(minute),
      metric = unname(candidate_labels[variable]),
      matches = dplyr::n(),
      mean_difference = mean(mean_difference),
      blue_win_rate = mean(win_blue),
      .groups = "drop"
    )
  }))
}))
rownames(win_rate_by_metric_quartile) <- NULL

objective_candidate_labels <- c(
  dragon_diff = "Differenza draghi",
  baron_diff = "Differenza baroni",
  tower_diff = "Differenza torri",
  inhibitor_diff = "Differenza inibitori"
)
objective_data <- data.frame(
  win_blue = matches$win_blue,
  league = matches$league,
  year = matches$year,
  dragon_diff = matches$dragons - matches$opp_dragons,
  baron_diff = matches$barons - matches$opp_barons,
  tower_diff = matches$towers - matches$opp_towers,
  inhibitor_diff = matches$inhibitors - matches$opp_inhibitors
)
objective_rows <- stats::complete.cases(objective_data)
objective_missing <- data.frame(
  total_matches = nrow(matches),
  excluded = sum(!objective_rows),
  analyzed = sum(objective_rows)
)
objective_data <- objective_data[objective_rows, , drop = FALSE]
if (nrow(objective_data) == 0) {
  stop("Nessuna partita completa per gli obiettivi finali selezionati.", call. = FALSE)
}

objective_variables <- names(objective_candidate_labels)
objective_base_model <- stats::glm(
  win_blue ~ league + year,
  family = stats::binomial(link = "logit"),
  data = objective_data
)
objective_model_warnings <- stats::setNames(vector("list", length(objective_variables)), objective_variables)
objective_models <- lapply(objective_variables, function(variable) {
  model_warnings <- character()
  model <- withCallingHandlers(
    stats::glm(
      stats::reformulate(c(variable, "league", "year"), response = "win_blue"),
      family = stats::binomial(link = "logit"),
      data = objective_data
    ),
    warning = function(warning_condition) {
      model_warnings <<- c(model_warnings, conditionMessage(warning_condition))
      invokeRestart("muffleWarning")
    }
  )
  objective_model_warnings[[variable]] <<- unique(model_warnings)
  model
})
names(objective_models) <- objective_variables
objective_candidate_results <- do.call(rbind, lapply(objective_variables, function(variable) {
  model <- objective_models[[variable]]
  coefficients <- summary(model)$coefficients
  interval <- stats::confint.default(model)
  data.frame(
    variable = variable,
    label = unname(objective_candidate_labels[variable]),
    AIC = stats::AIC(model),
    odds_ratio = exp(coefficients[variable, "Estimate"]),
    conf_low = exp(interval[variable, 1]),
    conf_high = exp(interval[variable, 2]),
    p_value = coefficients[variable, "Pr(>|z|)"],
    row.names = NULL
  )
}))
rownames(objective_candidate_results) <- NULL
objective_candidate_results$delta_AIC_vs_base <-
  objective_candidate_results$AIC - stats::AIC(objective_base_model)
objective_model_comparison <- rbind(
  data.frame(
    label = "Solo controlli (anno e lega)",
    AIC = stats::AIC(objective_base_model),
    delta_AIC_vs_base = 0,
    odds_ratio = NA_real_,
    conf_low = NA_real_,
    conf_high = NA_real_,
    p_value = NA_real_,
    row.names = NULL
  ),
  objective_candidate_results[c(
    "label", "AIC", "delta_AIC_vs_base",
    "odds_ratio", "conf_low", "conf_high", "p_value"
  )]
)
rownames(objective_model_comparison) <- NULL
objective_aic <- c(
  "Solo controlli (anno e lega)" = stats::AIC(objective_base_model),
  setNames(objective_candidate_results$AIC, objective_candidate_results$label)
)
selected_objective_label <- names(which.min(objective_aic))
selected_objective_variables <- objective_candidate_results$variable[
  match(selected_objective_label, objective_candidate_results$label)
]
if (is.na(selected_objective_variables)) {
  selected_objective_variables <- character()
  objective_model <- objective_base_model
} else {
  objective_model <- objective_models[[selected_objective_variables]]
}
objective_selection <- data.frame(
  observations = stats::nobs(objective_model),
  selected_variable = if (length(selected_objective_variables) == 0) {
    "Solo controlli (anno e lega)"
  } else {
    unname(objective_candidate_labels[selected_objective_variables])
  },
  AIC_base = stats::AIC(objective_base_model),
  AIC_selected = stats::AIC(objective_model),
  row.names = NULL
)
objective_warning_summary <- data.frame(
  variable = objective_variables,
  label = unname(objective_candidate_labels[objective_variables]),
  warning = vapply(objective_model_warnings, function(x) {
    if (length(x) == 0) "" else paste(x, collapse = "; ")
  }, character(1)),
  row.names = NULL
)

objective_coefficients <- summary(objective_model)$coefficients
selected_objective_coefficients <- intersect(
  selected_objective_variables,
  rownames(objective_coefficients)
)
if (length(selected_objective_coefficients) == 0) {
  objective_results <- data.frame(
    variable = character(),
    label = character(),
    estimate = numeric(),
    odds_ratio = numeric(),
    conf_low = numeric(),
    conf_high = numeric(),
    p_value = numeric()
  )
} else {
  objective_interval <- stats::confint.default(objective_model)
  objective_results <- data.frame(
    variable = selected_objective_coefficients,
    label = unname(objective_candidate_labels[selected_objective_coefficients]),
    estimate = objective_coefficients[selected_objective_coefficients, "Estimate"],
    odds_ratio = exp(objective_coefficients[selected_objective_coefficients, "Estimate"]),
    conf_low = exp(objective_interval[selected_objective_coefficients, 1]),
    conf_high = exp(objective_interval[selected_objective_coefficients, 2]),
    p_value = objective_coefficients[selected_objective_coefficients, "Pr(>|z|)"],
    row.names = NULL
  )
}
rownames(objective_results) <- NULL

objective_summary <- do.call(rbind, lapply(objective_variables, function(variable) {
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
        label = unname(objective_candidate_labels[variable]),
        direction = level,
        matches = sum(in_group),
        blue_win_rate = mean(objective_data$win_blue[in_group]),
        row.names = NULL
      )
    }
  ))
}))
rownames(objective_summary) <- NULL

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
cat("\nSelezione AIC per timestamp:\n")
print(timestamp_selection, row.names = FALSE)
cat("\nConfronto AIC dei modelli sugli obiettivi (un obiettivo per modello):\n")
print(objective_candidate_results, row.names = FALSE)
cat("\nAvvertimenti dei modelli candidati sugli obiettivi:\n")
print(objective_warning_summary[objective_warning_summary$warning != "", ], row.names = FALSE)
cat("\nCoefficienti dei predittori selezionati:\n")
print(model_results, row.names = FALSE)
cat("\nMassime correlazioni tra variabili candidate:\n")
print(timestamp_correlations, row.names = FALSE)
cat("\nCampione per gli obiettivi finali:\n")
print(objective_missing, row.names = FALSE)
cat("\nSelezione AIC per gli obiettivi:\n")
print(objective_selection, row.names = FALSE)
cat("\nCoefficienti degli obiettivi selezionati:\n")
print(objective_results, row.names = FALSE)
