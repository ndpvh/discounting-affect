################################################################################
# PURPOSE:
#
# Describe the data themselves, to help interpret the cross-validation results.
#
#   (a) Affect distributions: mean, SD, skewness and excess kurtosis.
#   (b) Bimodality coefficient (BC) of affect.
#   (c) The task input (stimuli): total, spread, and fluctuations, plus how
#       much affect fluctuates from one observation to the next.
#
# Everything is computed per participant and then summarized across
# participants for each dataset, so that datasets can be compared. Pooled
# distributions of affect are also saved.
#
# Participant data are read in the same way as in 12_run_cross_validation.R.
#
# Save results in analysis/results/data_description/.
#
# This script uses the processed data only and does not use any model fits.
################################################################################


config_file <- if (file.exists(file.path("analysis", "_config.R"))) {
  file.path("analysis", "_config.R")
} else if (file.exists("_config.R")) {
  "_config.R"
} else {
  stop("Could not find analysis/_config.R. Run from the repository root.")
}
source(config_file)
source(file.path(PATHS$analysis, "_helpers.R"))
rm(config_file)

devtools::load_all(PROJECT_ROOT)

datasets <- commandArgs(trailingOnly = TRUE)
if (length(datasets) == 0L) {
  datasets <- RAW_DATASETS
}

unknown <- setdiff(datasets, RAW_DATASETS)
if (length(unknown) > 0L) {
  stop("Unknown dataset(s): ", paste(unknown, collapse = ", "))
}

MIN_OBS <- 10L          # minimum observations for a participant's statistics
BC_THRESHOLD <- 5 / 9   # BC above this suggests bimodality

output_dir <- file.path(PATHS$results, "data_description")
ensure_dir(output_dir)

message("Datasets:         ", paste(datasets, collapse = ", "))
message("Output directory: ", normalizePath(output_dir, mustWork = FALSE))


################################################################################
# HELPERS
################################################################################

# Experimental datasets use the row (trial) index as time. Niemeijer rows are
# 11-row days (10 beeps and a separator), so time is the running beep number
# across the study; separator rows get NA and are dropped.
get_time_function <- function(dataset_name) {
  if (dataset_name == "NIEMEIJER_2022") {
    return(function(n_rows) {
      rows <- seq_len(n_rows)
      time <- rows - (ceiling(rows / 11L) - 1L)
      time[rows %% 11L == 0L] <- NA_real_
      time
    })
  }
  
  function(n_rows) seq_len(n_rows)
}


# Read all participants of a dataset exactly as cv_dataset() does. Returns a
# list with, per participant, the id, the time index, the affect matrix Y and
# the predictor matrix X (rows without a valid time are dropped).
read_participants <- function(folder, base_name) {
  rds_files <- list.files(
    folder,
    pattern = "\\.rds$",
    full.names = TRUE,
    ignore.case = TRUE
  )
  
  if (length(rds_files) == 0L) {
    stop("No RDS files found in: ", folder)
  }
  
  message("Found ", length(rds_files), " participants in ", basename(folder))
  
  time_function <- get_time_function(base_name)
  
  lapply(rds_files, function(path) {
    data <- readRDS(path)
    
    Y <- as.matrix(data@Y)
    X <- as.matrix(data@X)
    
    if (nrow(Y) != nrow(X)) {
      stop("Y and X have different numbers of rows in: ", basename(path))
    }
    
    if (is.null(colnames(Y))) colnames(Y) <- paste0("y", seq_len(ncol(Y)))
    if (is.null(colnames(X))) colnames(X) <- paste0("x", seq_len(ncol(X)))
    
    time <- time_function(nrow(Y))
    keep <- is.finite(time)
    
    list(
      id = tools::file_path_sans_ext(basename(path)),
      time = time[keep],
      Y = Y[keep, , drop = FALSE],
      X = X[keep, , drop = FALSE]
    )
  })
}


# Moments of a set of values: n, mean, SD, sample skewness (G1), sample excess
# kurtosis (G2), and the bimodality coefficient
# BC = (G1^2 + 1) / (G2 + 3 (n-1)^2 / ((n-2)(n-3))).
# BC above 5/9 flags possible bimodality, but it is also high for skewed or
# heavy-tailed unimodal data. Shape measures are NA for constant series or
# fewer than 4 values.
describe_values <- function(x) {
  x <- x[is.finite(x)]
  n <- length(x)
  
  out <- c(
    n = n,
    mean = NA_real_,
    sd = NA_real_,
    skewness = NA_real_,
    excess_kurtosis = NA_real_,
    bimodality_coefficient = NA_real_
  )
  
  if (n == 0L) return(out)
  
  m <- mean(x)
  out[["mean"]] <- m
  
  if (n < 2L) return(out)
  
  out[["sd"]] <- stats::sd(x)
  
  s2 <- mean((x - m)^2)
  if (n < 4L || !is.finite(s2) || s2 <= 0) return(out)
  
  g1 <- mean((x - m)^3) / s2^1.5
  g2 <- mean((x - m)^4) / s2^2 - 3
  
  G1 <- g1 * sqrt(n * (n - 1)) / (n - 2)
  G2 <- ((n - 1) / ((n - 2) * (n - 3))) * ((n + 1) * g2 + 6)
  
  out[["skewness"]] <- G1
  out[["excess_kurtosis"]] <- G2
  out[["bimodality_coefficient"]] <-
    (G1^2 + 1) / (G2 + 3 * (n - 1)^2 / ((n - 2) * (n - 3)))
  
  out
}


# Fluctuations of a series, computed on the observed values in time order:
# lag-1 autocorrelation (persistence) and RMSSD (typical size of the change
# from one observation to the next). When values are missing, "successive"
# means successive observed values.
series_dynamics <- function(x, time) {
  ok <- is.finite(x) & is.finite(time)
  x <- x[ok][order(time[ok])]
  n <- length(x)
  
  rmssd <- if (n >= 2L) sqrt(mean(diff(x)^2)) else NA_real_
  
  lag1 <- NA_real_
  if (n >= 3L && stats::sd(x[-n]) > 0 && stats::sd(x[-1L]) > 0) {
    lag1 <- stats::cor(x[-n], x[-1L])
  }
  
  c(lag1 = lag1, rmssd = rmssd)
}


# Summarize participant-level measures across participants, per group:
# mean, median and quartiles of each measure. For the bimodality coefficient,
# also the share of participants above the threshold.
summarize_measures <- function(df, id_cols, measures) {
  if (nrow(df) == 0L) return(NULL)
  
  groups <- split(df, interaction(df[id_cols], drop = TRUE))
  
  do.call(rbind, lapply(groups, function(g) {
    do.call(rbind, lapply(measures, function(m) {
      v <- g[[m]]
      v <- v[is.finite(v)]
      
      q <- if (length(v) > 0L) {
        stats::quantile(v, c(0.25, 0.5, 0.75), names = FALSE)
      } else {
        rep(NA_real_, 3L)
      }
      
      data.frame(
        g[1L, id_cols, drop = FALSE],
        measure = m,
        n_participants = length(v),
        mean = if (length(v) > 0L) mean(v) else NA_real_,
        median = q[2L],
        q25 = q[1L],
        q75 = q[3L],
        share_above_bc_threshold =
          if (m == "bimodality_coefficient" && length(v) > 0L) {
            mean(v > BC_THRESHOLD)
          } else {
            NA_real_
          },
        row.names = NULL
      )
    }))
  }))
}


################################################################################
# RUN
################################################################################

affect_participant_list <- list()
affect_pooled_list <- list()
task_participant_list <- list()
task_sequence_list <- list()

for (dataset_name in datasets) {
  message("\nDescribing: ", dataset_name)
  
  participants <- read_participants(
    folder = file.path(PATHS$processed_data, dataset_name),
    base_name = dataset_name
  )
  
  outcomes <- unique(unlist(lapply(participants, function(p) colnames(p$Y))))
  predictors <- unique(unlist(lapply(participants, function(p) colnames(p$X))))
  
  message(
    "Outcomes: ", paste(outcomes, collapse = ", "),
    "; predictors: ", paste(predictors, collapse = ", ")
  )
  
  # (a), (b) Affect: per participant and pooled -------------------------------
  for (outcome in outcomes) {
    rows <- lapply(participants, function(p) {
      if (!outcome %in% colnames(p$Y)) return(NULL)
      y <- p$Y[, outcome]
      
      data.frame(
        dataset = dataset_name,
        outcome = outcome,
        participant_id = p$id,
        t(describe_values(y)),
        t(series_dynamics(y, p$time)),
        row.names = NULL
      )
    })
    
    affect_participant_list[[paste(dataset_name, outcome)]] <-
      do.call(rbind, rows)
    
    pooled <- unlist(lapply(participants, function(p) {
      if (outcome %in% colnames(p$Y)) p$Y[, outcome] else NULL
    }))
    
    affect_pooled_list[[paste(dataset_name, outcome)]] <- data.frame(
      dataset = dataset_name,
      outcome = outcome,
      t(describe_values(pooled)),
      row.names = NULL
    )
  }
  
  # (c) Task input: per participant, plus how much sequences differ between
  # participants ---------------------------------------------------------------
  for (predictor in predictors) {
    rows <- lapply(participants, function(p) {
      if (!predictor %in% colnames(p$X)) return(NULL)
      x <- p$X[, predictor]
      ok <- is.finite(x)
      
      d <- describe_values(x)
      
      data.frame(
        dataset = dataset_name,
        predictor = predictor,
        participant_id = p$id,
        n = d[["n"]],
        total = sum(x[ok]),
        mean = d[["mean"]],
        sd = d[["sd"]],
        min = min(x[ok]),
        max = max(x[ok]),
        n_unique = length(unique(x[ok])),
        t(series_dynamics(x, p$time)),
        row.names = NULL
      )
    })
    
    task_participant_list[[paste(dataset_name, predictor)]] <-
      do.call(rbind, rows)
    
    # Average, over time points, of the SD of the stimulus across participants.
    # Near 0 means everyone saw (almost) the same sequence.
    has_predictor <- vapply(
      participants,
      function(p) predictor %in% colnames(p$X),
      logical(1)
    )
    with_predictor <- participants[has_predictor]
    long <- data.frame(
      time = unlist(lapply(participants, function(p) p$time)),
      x = unlist(lapply(participants, function(p) p$X[, predictor]))
    )
    
    sd_by_time <- tapply(long$x, long$time, function(v) {
      v <- v[is.finite(v)]
      if (length(v) >= 2L) stats::sd(v) else NA_real_
    })
    
    within_sd <- vapply(with_predictor, function(p) {
      x <- p$X[, predictor]
      x <- x[is.finite(x)]
      if (length(x) >= 2L) stats::sd(x) else NA_real_
    }, numeric(1))
    
    task_sequence_list[[paste(dataset_name, predictor)]] <- data.frame(
      dataset = dataset_name,
      predictor = predictor,
      mean_between_participant_sd = mean(sd_by_time, na.rm = TRUE),
      mean_within_participant_sd = mean(within_sd, na.rm = TRUE),
      row.names = NULL
    )
  }
}


################################################################################
# SUMMARIZE AND SAVE
################################################################################

affect_participants <- do.call(rbind, affect_participant_list)
affect_pooled <- do.call(rbind, affect_pooled_list)
task_participants <- do.call(rbind, task_participant_list)
task_sequences <- do.call(rbind, task_sequence_list)

for (df_name in c("affect_participants", "affect_pooled",
                  "task_participants", "task_sequences")) {
  df <- get(df_name)
  if (is.null(df) || nrow(df) == 0L) {
    stop("No results for ", df_name, ". Check the processed data.")
  }
  rownames(df) <- NULL
  assign(df_name, df)
}

affect_summary <- summarize_measures(
  affect_participants,
  id_cols = c("dataset", "outcome"),
  measures = c(
    "mean", "sd", "skewness", "excess_kurtosis",
    "bimodality_coefficient", "lag1", "rmssd"
  )
)

task_summary <- summarize_measures(
  task_participants,
  id_cols = c("dataset", "predictor"),
  measures = c("total", "mean", "sd", "min", "max", "n_unique", "lag1", "rmssd")
)

rownames(affect_summary) <- NULL
rownames(task_summary) <- NULL

outputs <- list(
  affect_participants = affect_participants,
  affect_summary = affect_summary,
  affect_pooled = affect_pooled,
  task_participants = task_participants,
  task_summary = task_summary,
  task_sequences = task_sequences
)

for (name in names(outputs)) {
  path <- file.path(output_dir, paste0(name, ".csv"))
  write.csv(outputs[[name]], path, row.names = FALSE)
  message("Saved: ", path)
}


################################################################################
# CONSOLE REPORT
################################################################################

wide_medians <- function(summary, id_cols) {
  stats::reshape(
    summary[, c(id_cols, "measure", "median")],
    idvar = id_cols,
    timevar = "measure",
    direction = "wide"
  )
}

cat("\n", strrep("=", 79), "\n", sep = "")
cat("AFFECT: median across participants (shape measures compare across scales)\n")
cat(strrep("=", 79), "\n", sep = "")
affect_wide <- wide_medians(affect_summary, c("dataset", "outcome"))
names(affect_wide) <- sub("^median\\.", "", names(affect_wide))
print(
  cbind(
    affect_wide[, c("dataset", "outcome")],
    round(affect_wide[, -(1:2)], 3)
  ),
  row.names = FALSE
)

cat("\nShare of participants with BC above ", round(BC_THRESHOLD, 3), ":\n", sep = "")
bc <- affect_summary[affect_summary$measure == "bimodality_coefficient", ]
print(
  data.frame(
    bc[, c("dataset", "outcome")],
    share_above = round(bc$share_above_bc_threshold, 3)
  ),
  row.names = FALSE
)

cat("\nAFFECT, POOLED over all observations:\n")
print(
  cbind(
    affect_pooled[, c("dataset", "outcome")],
    round(affect_pooled[, -(1:2)], 3)
  ),
  row.names = FALSE
)

cat("\n", strrep("=", 79), "\n", sep = "")
cat("TASK INPUT: median across participants\n")
cat(strrep("=", 79), "\n", sep = "")
task_wide <- wide_medians(task_summary, c("dataset", "predictor"))
names(task_wide) <- sub("^median\\.", "", names(task_wide))
print(
  cbind(
    task_wide[, c("dataset", "predictor")],
    round(task_wide[, -(1:2)], 3)
  ),
  row.names = FALSE
)

cat("\nSTIMULUS SEQUENCES: SD across participants at each time point (0 = same sequence)\n")
print(
  cbind(
    task_sequences[, c("dataset", "predictor")],
    round(task_sequences[, -(1:2)], 3)
  ),
  row.names = FALSE
)

cat("\nAll outputs saved inside:\n  ", output_dir, "\n", sep = "")