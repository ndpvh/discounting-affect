################################################################################
# PURPOSE:
#
# Separate realistic-recovery bias sources with paired simulations. Each
# simulated response series is fitted four ways: clipped/unclipped responses,
# with all mean parameters free or with forgetting parameters fixed at their
# generating values. Oracle residual covariance separates response clipping
# from residual variance lost by fitting the mean.
# It saves separate figures for one paired response example, sigma variance
# contrasts, signed alpha/beta errors, kappa recovery, and clipping frequency.
#
# Run from the repository root or analysis/:
#   Rscript analysis/realistic_recovery/05_separate_bias_sources.R pilot
#   Rscript analysis/realistic_recovery/05_separate_bias_sources.R full
# Optional arguments are mode, participants per saved result (or "all"),
# repetitions per participant, and seed.
#
# The default pilot uses one participant and one repetition per saved
# dataset/model result. The full mode uses all participants and 20 repetitions
# unless overridden. The randomized a priori sweep is included as a clean,
# unclipped reference; the paired refits use every saved realistic result.
# bias_source_flow.svg diagrams how each paired contrast separates causes.
################################################################################

args <- commandArgs(trailingOnly = TRUE)
mode <- if (length(args) >= 1L) args[[1L]] else "pilot"
if (!mode %in% c("pilot", "full") || length(args) > 4L) {
  stop(
    "Usage: Rscript analysis/realistic_recovery/05_separate_bias_sources.R ",
    "[pilot|full] [participants-per-result|all] [replicates] [seed]"
  )
}

parse_positive_integer <- function(value, name) {
  parsed <- suppressWarnings(as.integer(value))
  if (length(parsed) != 1L || is.na(parsed) || parsed < 1L) {
    stop("\"", name, "\" must be a positive integer.")
  }
  parsed
}

participant_arg <- if (length(args) >= 2L) args[[2L]] else {
  if (mode == "pilot") "1" else "all"
}
participant_limit <- if (identical(participant_arg, "all")) {
  Inf
} else {
  parse_positive_integer(participant_arg, "participants-per-result")
}
replicates <- if (length(args) >= 3L) {
  parse_positive_integer(args[[3L]], "replicates")
} else if (mode == "pilot") {
  1L
} else {
  20L
}
seed <- if (length(args) >= 4L) {
  parse_positive_integer(args[[4L]], "seed")
} else {
  20261209L
}

config_file <- if (file.exists(file.path("analysis", "_config.R"))) {
  file.path("analysis", "_config.R")
} else if (file.exists("_config.R")) {
  "_config.R"
} else {
  stop("Run this script from the repository root or the analysis/ directory.")
}
source(config_file)
source(file.path(PATHS$analysis, "_helpers.R"))
rm(config_file)

required_packages <- c("devtools", "DEoptim", "nloptr", "MASS", "ggplot2")
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages) > 0L) {
  stop(
    "Install the required package(s) before running the diagnostic: ",
    paste(missing_packages, collapse = ", ")
  )
}
devtools::load_all(PROJECT_ROOT)

models <- list(
  exponential = exponential,
  quasi_hyperbolic = quasi_hyperbolic,
  double_exponential = double_exponential
)
model_files <- paste0(names(models), ".Rds")
realistic_root <- file.path(PATHS$recovery, "realistic")
result_files <- sort(list.files(
  realistic_root,
  pattern = "\\.Rds$",
  recursive = TRUE,
  full.names = TRUE
))
result_files <- result_files[basename(result_files) %in% model_files]
if (length(result_files) == 0L) {
  stop("No saved realistic model recovery results found under: ", realistic_root)
}
apriori_root <- file.path(PATHS$recovery, "apriori")
apriori_result_files <- sort(list.files(
  apriori_root,
  pattern = "\\.Rds$",
  recursive = TRUE,
  full.names = TRUE
))
apriori_result_files <- apriori_result_files[
  grepl("_(d[12])_(k[12])\\.Rds$", basename(apriori_result_files))
]
if (length(apriori_result_files) == 0L) {
  warning(
    "No saved a priori recovery results found under ", apriori_root,
    "; the synthetic benchmark will be omitted."
  )
}

optimizer <- function(obj, lower, upper,
                      algorithm = "NLOPT_LN_BOBYQA",
                      maxeval = 1e3,
                      ftol_abs = 1e-15,
                      xtol_abs = 1e-15,
                      print_level = 0,
                      ...) {
  global <- DEoptim::DEoptim(
    obj,
    lower,
    upper,
    control = DEoptim::DEoptim.control(...)
  )
  local <- nloptr::nloptr(
    global$optim$bestmem,
    eval_f = obj,
    lb = lower,
    ub = upper,
    opts = list(
      algorithm = algorithm,
      maxeval = maxeval,
      ftol_abs = ftol_abs,
      xtol_abs = xtol_abs,
      print_level = print_level
    )
  )
  list(parameters = local$solution, objective = local$objective)
}

fixed_dynamics_optimizer <- function(free_indices, fixed_parameters) {
  function(obj, lower, upper,
           algorithm = "NLOPT_LN_BOBYQA",
           maxeval = 1e3,
           ftol_abs = 1e-15,
           xtol_abs = 1e-15,
           print_level = 0,
           ...) {
    objective_free <- function(free_values) {
      candidate <- fixed_parameters
      candidate[free_indices] <- free_values
      obj(candidate)
    }
    global <- DEoptim::DEoptim(
      objective_free,
      lower[free_indices],
      upper[free_indices],
      control = DEoptim::DEoptim.control(...)
    )
    local <- nloptr::nloptr(
      global$optim$bestmem,
      eval_f = objective_free,
      lb = lower[free_indices],
      ub = upper[free_indices],
      opts = list(
        algorithm = algorithm,
        maxeval = maxeval,
        ftol_abs = ftol_abs,
        xtol_abs = xtol_abs,
        print_level = print_level
      )
    )
    parameters <- fixed_parameters
    parameters[free_indices] <- local$solution
    list(parameters = parameters, objective = obj(parameters))
  }
}

load_participant_data <- function(participant_id, source_dataset, d) {
  processed_directory <- file.path(PATHS$processed_data, source_dataset)
  processed_file <- file.path(processed_directory, paste0(participant_id, ".rds"))
  if (file.exists(processed_file)) {
    return(readRDS(processed_file))
  }

  raw_file <- file.path(PATHS$raw_data, paste0(source_dataset, ".csv"))
  if (!file.exists(raw_file)) {
    stop("Missing processed participant data and raw source file: ", raw_file)
  }
  raw <- utils::read.csv(raw_file, check.names = FALSE)
  id_column <- if (source_dataset == "NIEMEIJER_2022") "participant" else "id"
  if (!id_column %in% names(raw)) {
    stop("Raw source file is missing participant identifier column: ", id_column)
  }
  id_value <- sub(paste0("^", source_dataset, "_"), "", participant_id)
  participant_data <- raw[as.character(raw[[id_column]]) == id_value, , drop = FALSE]
  if (nrow(participant_data) == 0L) {
    stop("No raw rows match participant ", participant_id, " in ", raw_file)
  }

  # Match the transformations in 01_process_data.R without writing generated
  # processed files into the repository.
  if (source_dataset == "VANHASBROECK_2021") {
    y_cols <- "happiness"
    x_cols <- c("cr", "ev", "rpe")
    sorting_variable <- "trial"
    participant_data[, x_cols] <- participant_data[, x_cols] / 100
  } else if (source_dataset == "VANHASBROECK_2022") {
    y_cols <- c("positive_affect", "negative_affect")
    x_cols <- "outcome"
    sorting_variable <- "trial"
  } else if (source_dataset == "VANHASBROECK_2024") {
    y_cols <- if (d == 1L) "valence" else c("positive_affect", "negative_affect")
    x_cols <- "outcome"
    sorting_variable <- "trial"
  } else {
    stop("Unsupported realistic recovery dataset: ", source_dataset)
  }

  participant_data <- participant_data[
    order(participant_data[[sorting_variable]]),
    ,
    drop = FALSE
  ]
  dataset(
    data = participant_data,
    y_cols = y_cols,
    x_cols = x_cols,
    sorting_variable = sorting_variable
  )
}

complete_residuals <- function(residuals) {
  residuals[!is.na(rowSums(residuals)), , drop = FALSE]
}

covariance_values <- function(covariance) {
  values <- covariance[lower.tri(covariance, diag = TRUE)]
  names(values) <- paste0(
    "sigma_",
    row(covariance)[lower.tri(covariance, diag = TRUE)],
    col(covariance)[lower.tri(covariance, diag = TRUE)]
  )
  values
}

adjust_residual_covariance <- function(covariance, n, df_by_dimension) {
  factors <- rep(NA_real_, length(df_by_dimension))
  valid <- n > df_by_dimension
  factors[valid] <- (n - 1) / (n - df_by_dimension[valid])
  adjusted <- covariance
  for (i in seq_len(nrow(covariance))) {
    for (j in seq_len(ncol(covariance))) {
      adjusted[i, j] <- covariance[i, j] * sqrt(factors[i] * factors[j])
    }
  }
  adjusted
}

make_condition_data <- function(original_data, response, observed, clip) {
  condition_data <- original_data
  if (clip) response <- pmin(pmax(response, 0), 1)
  condition_data@Y[] <- response
  condition_data@Y[!observed] <- NA_real_
  condition_data
}

result_rows <- list()
clipping_rows <- list()
response_example <- NULL
task_number <- 0L

for (result_file in result_files) {
  result <- readRDS(result_file)
  required_components <- c("simulate", "fit", "metadata", "settings")
  missing_components <- setdiff(required_components, names(result))
  if (length(missing_components) > 0L) {
    stop(
      "Saved result lacks required component(s): ",
      paste(missing_components, collapse = ", "),
      " (", result_file, ")"
    )
  }
  settings <- result$settings
  model_name <- settings$model
  result_dataset <- settings$dataset
  if (is.null(models[[model_name]])) {
    stop("Unsupported model in saved result: ", model_name)
  }
  if (!is.character(result_dataset) || length(result_dataset) != 1L ||
      is.na(result_dataset) || !nzchar(result_dataset)) {
    stop("Saved result lacks a valid dataset label: ", result_file)
  }
  d <- as.integer(settings$d)
  k <- as.integer(settings$k)
  source_dataset <- result_dataset
  result_label <- paste0(result_dataset, "_d", d)
  empty_model <- models[[model_name]](d = d, k = k)
  parameter_columns <- parameter_names(
    empty_model,
    dynamics = "isotropic",
    covariance = "symmetric",
    parameters_only = FALSE
  )
  mean_columns <- parameter_names(
    empty_model,
    dynamics = "isotropic",
    covariance = "symmetric",
    parameters_only = TRUE
  )
  if (!all(parameter_columns %in% names(result$simulate)) ||
      !all(parameter_columns %in% names(result$fit))) {
    stop("Saved parameter columns do not match model settings: ", result_file)
  }

  participant_ids <- unique(as.character(result$metadata$participant_id))
  if (is.finite(participant_limit) && length(participant_ids) > participant_limit) {
    selected <- unique(round(seq(
      from = 1,
      to = length(participant_ids),
      length.out = participant_limit
    )))
    participant_ids <- participant_ids[selected]
  }

  optimizer_settings <- settings$optimizer_settings
  if (is.null(optimizer_settings)) {
    stop("Saved recovery settings lack optimizer_settings: ", result_file)
  }
  optimizer_settings[c("dynamics", "covariance")] <- NULL
  if (mode == "pilot") {
    optimizer_settings$itermax <- min(optimizer_settings$itermax, 20)
    optimizer_settings$NP <- min(optimizer_settings$NP, 20)
    optimizer_settings$maxeval <- min(optimizer_settings$maxeval, 500)
  }

  message(
    mode, ": ", basename(dirname(dirname(result_file))), " / ", model_name,
    " (", length(participant_ids), " participant(s), ", replicates,
    " repetition(s) each)"
  )

  for (participant_id in participant_ids) {
    rows <- which(as.character(result$metadata$participant_id) == participant_id)
    generating_row <- rows[[1L]]
    generating_parameters <- unlist(
      result$simulate[generating_row, parameter_columns, drop = FALSE],
      use.names = TRUE
    )
    generating_parameters <- as.numeric(generating_parameters) |>
      stats::setNames(parameter_columns)
    original_data <- load_participant_data(participant_id, source_dataset, d)
    if (ncol(original_data@X) != k || ncol(original_data@Y) != d) {
      stop("Dataset dimensions disagree with saved model settings for ", participant_id)
    }
    observed <- !is.na(original_data@Y)

    generating_model <- fill(
      empty_model,
      generating_parameters,
      dynamics = "isotropic",
      covariance = "symmetric",
      parameters_only = FALSE,
      cholesky = FALSE
    )
    true_mean <- predict(generating_model, original_data)@Y
    dynamic_indices <- seq.int(d + d * k + 1L, length(mean_columns))
    free_indices <- seq_len(d + d * k)
    dynamic_columns <- mean_columns[dynamic_indices]
    df_by_dimension <- vapply(seq_len(d), function(dimension) {
      dynamic_per_dimension <- sum(grepl(
        paste0("_", dimension, dimension, "$"),
        dynamic_columns
      ))
      1L + k + dynamic_per_dimension
    }, integer(1))

    for (replicate in seq_len(replicates)) {
      task_number <- task_number + 1L
      current_seed <- as.integer((
        as.double(seed) + as.double(task_number) * 1009 + replicate
      ) %% (.Machine$integer.max - 1))
      set.seed(current_seed)
      # Use the same generated noise for clipped and unclipped branches; this
      # makes their covariance contrast a clipping comparison, not a resampling
      # comparison.
      generated <- simulate(generating_model, X = original_data@X)@Y
      if (!identical(dim(generated), dim(original_data@Y)) ||
          any(!is.finite(generated[observed]))) {
        stop("Simulation returned invalid observed responses for ", participant_id)
      }

      raw_residuals <- generated - true_mean
      raw_residuals[!observed] <- NA_real_
      raw_covariance <- stats::cov(complete_residuals(raw_residuals))
      raw_covariance_values <- covariance_values(raw_covariance)
      generating_sigma <- generating_parameters[names(raw_covariance_values)]
      clip_lower <- sum(generated[observed] < 0)
      clip_upper <- sum(generated[observed] > 1)
      clip_fraction <- (clip_lower + clip_upper) / sum(observed)

      # Keep one deterministic, data-backed example to show how the exact
      # same noisy series changes when values outside [0, 1] are clipped.
      if (is.null(response_example) &&
          result_dataset == "VANHASBROECK_2022" &&
          model_name == "quasi_hyperbolic" &&
          d >= 1L) {
        example_observed <- observed[, 1L]
        response_example <- data.frame(
          trial = seq_len(nrow(generated))[example_observed],
          true_mean = true_mean[example_observed, 1L],
          unclipped = generated[example_observed, 1L],
          clipped = pmin(pmax(generated[example_observed, 1L], 0), 1),
          participant_id = participant_id,
          stringsAsFactors = FALSE
        )
        response_example$residual_unclipped <-
          response_example$unclipped - response_example$true_mean
        response_example$residual_clipped <-
          response_example$clipped - response_example$true_mean
      }

      # The oracle branches measure the response/clipping effect before any
      # parameters are refitted.
      for (clip in c(FALSE, TRUE)) {
        condition <- if (clip) "clipped" else "unclipped"
        condition_data <- make_condition_data(
          original_data, generated, observed, clip
        )
        oracle_residuals <- condition_data@Y - true_mean
        oracle_residuals[!observed] <- NA_real_
        oracle_covariance <- stats::cov(complete_residuals(oracle_residuals))
        oracle_values <- covariance_values(oracle_covariance)
        n_complete <- nrow(complete_residuals(oracle_residuals))

        # Full vs fixed_dynamics isolates the additional effect associated
        # with estimating forgetting parameters; it is not assumed additive.
        for (estimate_type in c("oracle", "full", "fixed_dynamics")) {
          if (estimate_type == "oracle") {
            estimated_sigma <- oracle_values
            fit_parameters <- NULL
            sigma_estimators <- list(oracle = estimated_sigma)
          } else {
            fit_optimizer <- if (estimate_type == "full") {
              optimizer
            } else {
              fixed_dynamics_optimizer(
                free_indices,
                fixed_parameters = generating_parameters[mean_columns]
              )
            }
            fit_call <- c(
              list(
                model = empty_model,
                data = condition_data,
                dynamics = "isotropic",
                covariance = "symmetric",
                optimizer = fit_optimizer
              ),
              optimizer_settings
            )
            optimizer_seed <- as.integer(
              (as.double(current_seed) + 424243) %% (.Machine$integer.max - 1)
            )
            set.seed(optimizer_seed)
            fit_object <- do.call(fit, fit_call)
            fit_parameters <- fit_object$parameters[mean_columns]
            residuals <- complete_residuals(fit_object$residuals)
            fitted_covariance <- stats::cov(residuals)
            # Compare the ordinary residual covariance with a transparent,
            # approximate degrees-of-freedom correction for fitted means.
            adjusted_covariance <- adjust_residual_covariance(
              fitted_covariance,
              n = nrow(residuals),
              df_by_dimension = if (estimate_type == "full") {
                df_by_dimension
              } else {
                rep(1L + k, d)
              }
            )
            sigma_estimators <- list(
              fitted = covariance_values(fitted_covariance),
              df_adjusted = covariance_values(adjusted_covariance)
            )
          }

          if (!is.null(fit_parameters)) {
            for (parameter in mean_columns) {
              family <- sub("_.*$", "", parameter)
              result_rows[[length(result_rows) + 1L]] <- data.frame(
                dataset = result_label,
                model = model_name,
                participant_id = participant_id,
                replicate = replicate,
                clipping = condition,
                fit_mode = estimate_type,
                family = family,
                parameter = parameter,
                estimate_type = "refit",
                generating = generating_parameters[[parameter]],
                estimate = fit_parameters[[parameter]],
                error = fit_parameters[[parameter]] -
                  generating_parameters[[parameter]],
                clip_fraction = clip_fraction,
                stringsAsFactors = FALSE
              )
            }
          }

          for (sigma_estimator in names(sigma_estimators)) {
            sigma_values <- sigma_estimators[[sigma_estimator]]
            for (parameter in names(sigma_values)) {
              result_rows[[length(result_rows) + 1L]] <- data.frame(
                dataset = result_label,
                model = model_name,
                participant_id = participant_id,
                replicate = replicate,
                clipping = condition,
                fit_mode = estimate_type,
                family = "sigma",
                parameter = parameter,
                estimate_type = sigma_estimator,
                generating = generating_sigma[[parameter]],
                estimate = sigma_values[[parameter]],
                error = sigma_values[[parameter]] -
                  generating_sigma[[parameter]],
                clip_fraction = clip_fraction,
                stringsAsFactors = FALSE
              )
            }
          }
        }
      }

      clipping_rows[[length(clipping_rows) + 1L]] <- data.frame(
        dataset = result_label,
        model = model_name,
        participant_id = participant_id,
        replicate = replicate,
        n_observed = sum(observed),
        n_clipped_lower = clip_lower,
        n_clipped_upper = clip_upper,
        clip_fraction = clip_fraction,
        stringsAsFactors = FALSE
      )
    }
  }
}

# The saved randomized a priori sweep is an external unclipped benchmark, not
# another arm of the participant-paired experiment.
apriori_rows <- list()
apriori_clipping_rows <- list()
for (apriori_file in apriori_result_files) {
  result <- readRDS(apriori_file)
  if (!all(c("simulate", "fit", "settings") %in% names(result))) {
    stop("Saved a priori result lacks simulate, fit, or settings: ", apriori_file)
  }
  settings <- result$settings
  model_name <- settings$model
  if (is.null(models[[model_name]])) {
    stop("Unsupported model in a priori result: ", apriori_file)
  }
  d <- as.integer(settings$d)
  k <- as.integer(settings$k)
  model <- models[[model_name]](d = d, k = k)
  parameter_columns <- parameter_names(
    model,
    dynamics = "isotropic",
    covariance = "symmetric",
    parameters_only = FALSE
  )
  if (!all(parameter_columns %in% names(result$simulate)) ||
      !all(parameter_columns %in% names(result$fit))) {
    stop("A priori parameter columns do not match model settings: ", apriori_file)
  }
  dataset_label <- paste0(
    "apriori_", basename(dirname(apriori_file)), "_d", d, "_k", k
  )
  replication_ids <- paste0(
    tools::file_path_sans_ext(basename(apriori_file)),
    "_", seq_len(nrow(result$simulate))
  )
  for (parameter in parameter_columns) {
    family <- sub("_.*$", "", parameter)
    estimate_type <- if (family == "sigma") "fitted" else "refit"
    apriori_rows[[length(apriori_rows) + 1L]] <- data.frame(
      dataset = dataset_label,
      model = model_name,
      participant_id = replication_ids,
      replicate = seq_len(nrow(result$simulate)),
      clipping = "unclipped",
      fit_mode = "full",
      family = family,
      parameter = parameter,
      estimate_type = estimate_type,
      generating = result$simulate[[parameter]],
      estimate = result$fit[[parameter]],
      error = result$fit[[parameter]] - result$simulate[[parameter]],
      clip_fraction = 0,
      stringsAsFactors = FALSE
    )
  }
  apriori_clipping_rows[[length(apriori_clipping_rows) + 1L]] <- data.frame(
    dataset = dataset_label,
    model = model_name,
    participant_id = replication_ids,
    replicate = seq_len(nrow(result$simulate)),
    n_observed = as.integer(settings$N),
    n_clipped_lower = 0L,
    n_clipped_upper = 0L,
    clip_fraction = 0,
    stringsAsFactors = FALSE
  )
}

replication_results <- do.call(rbind, result_rows)
if (length(apriori_rows) > 0L) {
  replication_results <- rbind(replication_results, do.call(rbind, apriori_rows))
}
clipping_summary <- do.call(rbind, clipping_rows)
if (length(apriori_clipping_rows) > 0L) {
  clipping_summary <- rbind(
    clipping_summary,
    do.call(rbind, apriori_clipping_rows)
  )
}
replication_results$relative_error <- with(
  replication_results,
  ifelse(generating == 0, NA_real_, error / abs(generating))
)
if (is.null(response_example)) {
  stop(
    "Could not select an illustrative VANHASBROECK_2022 quasi-hyperbolic ",
    "simulation. Ensure that result is included in the saved realistic runs."
  )
}

group_columns <- c(
  "dataset", "model", "clipping", "fit_mode", "family",
  "parameter", "estimate_type"
)
group_key <- do.call(
  interaction,
  c(replication_results[group_columns], list(drop = TRUE, lex.order = TRUE))
)
summary_rows <- lapply(split(replication_results, group_key), function(group) {
  participant_bias <- tapply(group$error, group$participant_id, mean)
  data.frame(
    group[1L, group_columns, drop = FALSE],
    n = sum(is.finite(group$error)),
    n_participants = length(participant_bias),
    mean_generating = mean(group$generating, na.rm = TRUE),
    mean_estimate = mean(group$estimate, na.rm = TRUE),
    mean_bias = mean(group$error, na.rm = TRUE),
    median_bias = stats::median(group$error, na.rm = TRUE),
    mae = mean(abs(group$error), na.rm = TRUE),
    rmse = sqrt(mean(group$error^2, na.rm = TRUE)),
    bias_se = stats::sd(participant_bias, na.rm = TRUE) /
      sqrt(sum(is.finite(participant_bias))),
    stringsAsFactors = FALSE
  )
})
bias_summary <- do.call(rbind, summary_rows)

run_id <- paste0(mode, "_", format(Sys.time(), "%Y%m%d_%H%M%S"))
output_directory <- file.path(PATHS$recovery, "bias_separation", run_id)
figure_directory <- file.path(PATHS$figures, "recovery", "bias_separation")
if (dir.exists(output_directory)) {
  stop("This diagnostic output directory already exists: ", output_directory)
}
ensure_dir(output_directory)
ensure_dir(figure_directory)
saveRDS(
  list(
    mode = mode,
    participants_per_result = participant_limit,
    replicates_per_participant = replicates,
    seed = seed,
    result_files = result_files,
    apriori_result_files = apriori_result_files,
    optimizer_settings = if (mode == "pilot") "capped pilot settings" else
      "settings saved with source result files"
  ),
  file.path(output_directory, "run_settings.Rds")
)
utils::write.csv(
  replication_results,
  file.path(output_directory, "paired_replications.csv"),
  row.names = FALSE
)
utils::write.csv(
  bias_summary,
  file.path(output_directory, "parameter_bias_summary.csv"),
  row.names = FALSE
)
utils::write.csv(
  clipping_summary,
  file.path(output_directory, "clipping_summary.csv"),
  row.names = FALSE
)

plot_data <- bias_summary
plot_data$study_group <- ifelse(
  grepl("^apriori_", plot_data$dataset),
  "a_priori",
  sub("_d[12]$", "", plot_data$dataset)
)
plot_data$model_run <- paste(plot_data$dataset, plot_data$model, sep = "\n")
plot_data$fit_mode_label <- factor(
  plot_data$fit_mode,
  levels = c("oracle", "full", "fixed_dynamics"),
  labels = c(
    "Oracle: true mean",
    "All mean parameters fitted",
    "Forgetting parameters fixed"
  )
)

sigma_suffix <- sub("^sigma_", "", plot_data$parameter)
is_diagonal_sigma <- nchar(sigma_suffix) == 2L &
  substr(sigma_suffix, 1L, 1L) == substr(sigma_suffix, 2L, 2L)
sigma_plot_data <- plot_data[plot_data$family == "sigma" & is_diagonal_sigma, ]
sigma_plot_data$bias_percent <- 100 *
  sigma_plot_data$mean_bias / abs(sigma_plot_data$mean_generating)
mean_plot_data <- subset(
  plot_data,
  family %in% c("alpha", "beta") & estimate_type == "refit"
)
mean_plot_data$condition <- paste(
  mean_plot_data$clipping,
  ifelse(
    mean_plot_data$fit_mode == "fixed_dynamics",
    "forgetting fixed",
    "all mean params fitted"
  ),
  sep = "\n"
)
replication_results$study_group <- ifelse(
  grepl("^apriori_", replication_results$dataset),
  "a_priori",
  sub("_d[12]$", "", replication_results$dataset)
)
clipping_summary$study_group <- ifelse(
  grepl("^apriori_", clipping_summary$dataset),
  "a_priori",
  sub("_d[12]$", "", clipping_summary$dataset)
)

save_diagnostic_plot <- function(plot, prefix, group, width, height) {
  safe_group <- gsub("[^A-Za-z0-9_-]+", "_", group)
  path <- file.path(
    figure_directory,
    paste0(prefix, "_", safe_group, "_", run_id, ".jpeg")
  )
  if (file.exists(path)) stop("This diagnostic figure already exists: ", path)
  ggplot2::ggsave(path, plot, width = width, height = height, dpi = 300)
  if (!file.exists(path) || file.info(path)$size == 0) {
    stop("Diagnostic figure was not created: ", path)
  }
  path
}

response_long <- rbind(
  data.frame(
    trial = response_example$trial, panel = "Response",
    series = "unclipped noisy response", value = response_example$unclipped
  ),
  data.frame(
    trial = response_example$trial, panel = "Response",
    series = "clipped response", value = response_example$clipped
  ),
  data.frame(
    trial = response_example$trial, panel = "Residual from true mean",
    series = "unclipped residual", value = response_example$residual_unclipped
  ),
  data.frame(
    trial = response_example$trial, panel = "Residual from true mean",
    series = "clipped residual", value = response_example$residual_clipped
  )
)
response_mean_line <- data.frame(
  trial = response_example$trial,
  panel = "Response",
  value = response_example$true_mean
)
response_reference_lines <- data.frame(
  panel = c("Response", "Response", "Residual from true mean"),
  value = c(0, 1, 0),
  linetype = c("dashed", "dashed", "solid")
)
p_response <- ggplot2::ggplot() +
  ggplot2::geom_hline(
    data = response_reference_lines,
    ggplot2::aes(yintercept = value, linetype = linetype),
    color = "grey55",
    linewidth = 0.35
  ) +
  ggplot2::geom_line(
    data = response_mean_line,
    ggplot2::aes(x = trial, y = value),
    color = "black",
    linewidth = 0.45
  ) +
  ggplot2::geom_point(
    data = response_long,
    ggplot2::aes(x = trial, y = value, color = series),
    alpha = 0.7,
    size = 1.3
  ) +
  ggplot2::facet_grid(panel ~ ., scales = "free_y") +
  ggplot2::labs(
    title = "Clipping changes the same noisy response series",
    subtitle = paste(
      "VANHASBROECK_2022 quasi-hyperbolic participant",
      response_example$participant_id[[1L]],
      "|",
      sum(response_example$unclipped != response_example$clipped),
      "of", nrow(response_example), "observed trials clipped."
    ),
    x = "Observed trial",
    y = "Response / residual",
    color = NULL,
    linetype = NULL,
    caption = "Black line: generating mean. Dashed lines: response limits 0 and 1."
  ) +
  ggplot2::scale_color_manual(
    values = c(
      "unclipped noisy response" = "#8250df",
      "clipped response" = "#cf222e",
      "unclipped residual" = "#8250df",
      "clipped residual" = "#cf222e"
    )
  ) +
  ggplot2::scale_linetype_identity() +
  ggplot2::theme_minimal(base_size = 10) +
  ggplot2::theme(legend.position = "bottom")

figure_files <- save_diagnostic_plot(
  p_response, "response_clipping", "VANHASBROECK_2022_QH", 12, 8
)

for (study_group in unique(sigma_plot_data$study_group)) {
  group_data <- sigma_plot_data[sigma_plot_data$study_group == study_group, ]
  p_sigma <- ggplot2::ggplot(
    group_data,
    ggplot2::aes(x = clipping, y = bias_percent, color = estimate_type)
  ) +
    ggplot2::geom_hline(yintercept = 0, linewidth = 0.35, color = "grey45") +
    ggplot2::geom_errorbar(
      ggplot2::aes(
        ymin = 100 * (mean_bias - bias_se) / abs(mean_generating),
        ymax = 100 * (mean_bias + bias_se) / abs(mean_generating)
      ),
      width = 0.1,
      position = ggplot2::position_dodge(width = 0.55)
    ) +
    ggplot2::geom_point(
      size = 1.8,
      position = ggplot2::position_dodge(width = 0.55)
    ) +
    ggplot2::facet_grid(. ~ fit_mode_label, scales = "free_y") +
    ggplot2::labs(
      title = paste("Residual variance:", study_group),
      subtitle = paste(
        "Diagonal covariance entries; bias is relative to generating variance.",
        "Oracle uses the true mean; df adjustment is approximate."
      ),
      x = "Responses",
      y = "Mean variance bias (%)",
      color = "Estimate"
    ) +
    ggplot2::scale_color_manual(
      values = c(oracle = "#8250df", fitted = "#0969da", df_adjusted = "#1a7f37"),
      breaks = c("oracle", "fitted", "df_adjusted"),
      labels = c(
        oracle = "oracle covariance",
        fitted = "fitted covariance",
        df_adjusted = "approx. df-adjusted"
      )
    ) +
    ggplot2::scale_x_discrete(limits = c("unclipped", "clipped")) +
    ggplot2::theme_minimal(base_size = 10) +
    ggplot2::theme(
      legend.position = "bottom",
      strip.text = ggplot2::element_text(size = 9)
    )
  figure_files <- c(
    figure_files,
    save_diagnostic_plot(p_sigma, "sigma_bias", study_group, 13, 5)
  )
}

for (study_group in unique(mean_plot_data$study_group)) {
  group_data <- mean_plot_data[mean_plot_data$study_group == study_group, ]
  p_mean <- ggplot2::ggplot(
    group_data,
    ggplot2::aes(x = condition, y = mean_bias, color = clipping)
  ) +
    ggplot2::geom_hline(yintercept = 0, linewidth = 0.35, color = "grey45") +
    ggplot2::geom_errorbar(
      ggplot2::aes(ymin = mean_bias - bias_se, ymax = mean_bias + bias_se),
      width = 0.1
    ) +
    ggplot2::geom_point(size = 1.8) +
    ggplot2::facet_wrap(~model_run + parameter, scales = "free_y", ncol = 2) +
    ggplot2::labs(
      title = paste("Alpha/beta recovery:", study_group),
      subtitle = paste(
        "Signed error: above zero means over-recovery; below zero means under-recovery.",
        "Bars show +/- 1 participant-cluster SE."
      ),
      x = "Responses and fitting",
      y = "Mean signed parameter error",
      color = "Responses"
    ) +
    ggplot2::scale_color_manual(
      values = c(unclipped = "#0969da", clipped = "#cf222e")
    ) +
    ggplot2::theme_minimal(base_size = 9) +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(size = 7, angle = 35, hjust = 1),
      strip.text = ggplot2::element_text(size = 8),
      legend.position = "bottom"
    )
  figure_files <- c(
    figure_files,
    save_diagnostic_plot(p_mean, "alpha_beta_bias", study_group, 14, 9)
  )
}

kappa_data <- subset(
  replication_results,
  family == "kappa" & fit_mode == "full" & estimate_type == "refit"
)
for (study_group in unique(kappa_data$study_group)) {
  group_data <- kappa_data[kappa_data$study_group == study_group, ]
  p_kappa <- ggplot2::ggplot(
    group_data,
    ggplot2::aes(x = generating, y = estimate, color = clipping)
  ) +
    ggplot2::geom_abline(
      slope = 1, intercept = 0, linewidth = 0.4, color = "grey45"
    ) +
    ggplot2::geom_hline(yintercept = 1, linetype = "dashed", color = "firebrick") +
    ggplot2::geom_point(alpha = 0.35, size = 0.9) +
    ggplot2::facet_wrap(~parameter, ncol = 2) +
    ggplot2::coord_cartesian(xlim = c(0, 1), ylim = c(0, 1)) +
    ggplot2::labs(
      title = paste("Kappa recovery:", study_group),
      subtitle = "The diagonal is perfect recovery; the dashed line is kappa = 1.",
      x = "Generating kappa",
      y = "Recovered kappa",
      color = "Responses"
    ) +
    ggplot2::scale_color_manual(
      values = c(unclipped = "#0969da", clipped = "#cf222e")
    ) +
    ggplot2::theme_minimal(base_size = 10) +
    ggplot2::theme(legend.position = "bottom")
  figure_files <- c(
    figure_files,
    save_diagnostic_plot(p_kappa, "kappa_recovery", study_group, 9, 6)
  )
}

for (study_group in unique(clipping_summary$study_group)) {
  group_data <- clipping_summary[clipping_summary$study_group == study_group, ]
  p_clipping <- ggplot2::ggplot(
    group_data,
    ggplot2::aes(x = model, y = 100 * clip_fraction)
  ) +
    ggplot2::geom_hline(yintercept = 0, linewidth = 0.35, color = "grey45") +
    ggplot2::geom_point(
      position = ggplot2::position_jitter(width = 0.12, height = 0),
      alpha = 0.35,
      size = 0.9,
      color = "#8250df"
    ) +
    ggplot2::labs(
      title = paste("Frequency of clipping:", study_group),
      subtitle = "Each point is one simulated participant replicate.",
      x = NULL,
      y = "Observed responses clipped (%)"
    ) +
    ggplot2::theme_minimal(base_size = 10) +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 20, hjust = 1))
  figure_files <- c(
    figure_files,
    save_diagnostic_plot(p_clipping, "clipping_frequency", study_group, 8, 5)
  )
}

flow_source <- file.path(
  PATHS$analysis, "realistic_recovery", "bias_source_flow.svg"
)
if (!file.exists(flow_source)) {
  stop("Missing cause-flow diagram source: ", flow_source)
}
flow_file <- file.path(output_directory, "bias_source_flow.svg")
if (!file.copy(flow_source, flow_file, overwrite = TRUE)) {
  stop("Could not copy cause-flow diagram to: ", flow_file)
}

message("Saved paired results to: ", output_directory)
message(
  "Saved ", length(figure_files), " separate diagnostic figures to: ",
  figure_directory
)
message("Saved cause-flow diagram to: ", flow_file)
