################################################################################
# PURPOSE:
#
# Within-subject nonstationarity analysis. For every participant, a moving
# window of WINDOW consecutive observed datapoints is slid over the time
# series. In each window, affect is regressed on the stimuli and the slopes are
# kept. The slope of each participant is then regressed on time, giving one
# trend per participant. The participant trends are summarized across
# participants (mean, one-sample t-test, and how consistent the direction is).
#
# Participant data are read in the same way as in 12_run_cross_validation.R.
#
# Save per-participant results, and one summary across participants, in
# analysis/results/nonstationarity/.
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

WINDOW <- 10L       # datapoints per moving window
MIN_WINDOWS <- 10L  # minimum estimable windows for a participant trend
MIN_PARTICIPANTS <- 5L # minimum participants to summarize a predictor
ALPHA <- 0.05       # significance level for flagging a primacy effect

output_dir <- file.path(PATHS$results, "nonstationarity", "within")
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


# Read all participants of a dataset exactly as cv_dataset() does, and stack
# them into one long table: one row per participant x time point x outcome,
# with the predictors (prefixed "x_") as columns. Rows with a missing time,
# outcome, or predictor are dropped.
read_dataset_long <- function(folder, base_name) {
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
  
  rows <- lapply(seq_along(rds_files), function(i) {
    data <- readRDS(rds_files[i])
    participant_id <- tools::file_path_sans_ext(basename(rds_files[i]))
    
    Y <- as.matrix(data@Y)
    X <- as.matrix(data@X)
    
    y_names <- colnames(Y)
    if (is.null(y_names)) {
      y_names <- paste0("y", seq_len(ncol(Y)))
    }
    
    x_names <- colnames(X)
    if (is.null(x_names)) {
      x_names <- paste0("x", seq_len(ncol(X)))
    }
    
    colnames(X) <- paste0("x_", make.names(x_names, unique = TRUE))
    
    time <- time_function(nrow(Y))
    
    do.call(rbind, lapply(seq_len(ncol(Y)), function(j) {
      data.frame(
        participant_id = participant_id,
        outcome = y_names[j],
        time = time,
        y = Y[, j],
        X,
        check.names = FALSE
      )
    }))
  })
  
  stacked <- do.call(rbind, rows)
  
  predictors <- grep("^x_", names(stacked), value = TRUE)
  
  complete <- is.finite(stacked$time) &
    is.finite(stacked$y) &
    rowSums(!is.finite(as.matrix(stacked[predictors]))) == 0L
  
  stacked <- stacked[complete, , drop = FALSE]
  rownames(stacked) <- NULL
  
  stacked
}


# Step 1 (one participant, one outcome): slide a window of `window`
# consecutive observed datapoints over the series and regress affect on the
# stimuli in each window. Returns the window times (mean time of the datapoints
# in the window) and a matrix of slopes (windows x predictors). A window where
# the regression is rank deficient (e.g. a stimulus does not vary) gives NA.
window_slopes <- function(df, predictors, window = 10L) {
  df <- df[order(df$time), , drop = FALSE]
  n <- nrow(df)
  
  if (n < window) {
    return(NULL)
  }
  
  y <- df$y
  X <- as.matrix(df[predictors])
  time <- df$time
  starts <- seq_len(n - window + 1L)
  
  slopes <- matrix(NA_real_, nrow = length(starts), ncol = length(predictors))
  window_time <- numeric(length(starts))
  
  for (k in seq_along(starts)) {
    idx <- starts[k]:(starts[k] + window - 1L)
    Z <- cbind(1, X[idx, , drop = FALSE])
    fit <- stats::lm.fit(Z, y[idx])
    
    window_time[k] <- mean(time[idx])
    
    if (fit$rank == ncol(Z)) {
      slopes[k, ] <- unname(fit$coefficients[-1L])
    }
  }
  
  list(time = window_time, slopes = slopes)
}


# Step 2 (one participant, one outcome): regress the window slopes of each
# predictor on window time. Returns one row per predictor with the number of
# estimable windows, the participant's mean slope, the SD of the window slopes
# (how much the slope moves within the person), and the trend (OLS slope of
# slope on time).
participant_trend <- function(ws, predictors) {
  do.call(rbind, lapply(seq_along(predictors), function(j) {
    ok <- is.finite(ws$slopes[, j])
    n_ok <- sum(ok)
    
    trend <- NA_real_
    if (n_ok >= MIN_WINDOWS && stats::var(ws$time[ok]) > 0) {
      trend <- stats::cov(ws$time[ok], ws$slopes[ok, j]) /
        stats::var(ws$time[ok])
    }
    
    data.frame(
      predictor = sub("^x_", "", predictors[j]),
      n_windows = length(ok),
      n_estimable = n_ok,
      mean_slope = if (n_ok > 0L) mean(ws$slopes[ok, j]) else NA_real_,
      sd_slope = if (n_ok > 1L) stats::sd(ws$slopes[ok, j]) else NA_real_,
      trend = trend,
      row.names = NULL
    )
  }))
}

# Per-participant test of whether the slope in the first block (the first
# `window` datapoints) differs from the slope in the rest of the series. One
# regression y ~ (stimuli) * first_block per participant; the test is on the
# stimulus x first-block interaction. Returns the difference (first block minus
# rest) and its p-value per predictor (NA if the series is too short or the
# term is not estimable).
first_block_test <- function(df, predictors, window = 10L) {
  df <- df[order(df$time), , drop = FALSE]
  n <- nrow(df)
  
  out <- data.frame(
    predictor = sub("^x_", "", predictors),
    first_block_diff = NA_real_,
    p_first_block = NA_real_,
    primacy_first_block = NA
  )
  
  if (n < 2L * window) {
    return(out)
  }
  
  df$first_block <- as.numeric(seq_len(n) <= window)
  
  formula <- stats::reformulate(
    paste0("(", paste(predictors, collapse = " + "), ") * first_block"),
    response = "y"
  )
  
  coefficients <- summary(stats::lm(formula, data = df))$coefficients
  idx <- match(paste0(predictors, ":first_block"), rownames(coefficients))
  ok <- !is.na(idx)
  
  diff_first <- coefficients[idx[ok], "Estimate"]
  p_first <- coefficients[idx[ok], "Pr(>|t|)"]
  
  rest <- coefficients[match(predictors[ok], rownames(coefficients)), "Estimate"]
  
  out$first_block_diff[ok] <- diff_first
  out$p_first_block[ok] <- p_first
  
  # Primacy: the difference is significant AND the first-block slope is
  # stronger (larger in absolute size) than the slope in the rest of the series.
  out$primacy_first_block[ok] <- p_first < ALPHA &
    abs(rest + diff_first) > abs(rest)
  
  out
}


# Step 3: summarize the participant trends across participants. Participants

# Step 3: summarize the participant trends across participants. Participants
# are independent, so a one-sample t-test of the trends against 0 is used.
# prop_negative / prop_positive show how consistent the direction is, with a
# sign test (binomial test of the number of negative trends against 0.5).
summarize_across_participants <- function(trends) {
  do.call(rbind, lapply(split(trends, trends$predictor), function(s) {
    p_first <- s$p_first_block
    primacy_first <- s$primacy_first_block
    s <- s[is.finite(s$trend), , drop = FALSE]
    n <- nrow(s)
    
    if (n < MIN_PARTICIPANTS) {
      return(NULL)
    }
    
    tt <- stats::t.test(s$trend)
    n_neg <- sum(s$trend < 0)
    n_testable <- sum(is.finite(p_first))
    n_primacy <- sum(primacy_first, na.rm = TRUE)
    
    mean_slope <- mean(s$mean_slope, na.rm = TRUE)
    
    data.frame(
      predictor = s$predictor[1L],
      n_participants = n,
      mean_slope = mean_slope,
      mean_within_sd = mean(s$sd_slope, na.rm = TRUE),
      mean_trend = unname(tt$estimate),
      se = unname(tt$stderr),
      ci_lo = tt$conf.int[1L],
      ci_hi = tt$conf.int[2L],
      t_value = unname(tt$statistic),
      p_value = tt$p.value,
      prop_negative = n_neg / n,
      prop_positive = sum(s$trend > 0) / n,
      sign_p = stats::binom.test(n_neg, n, 0.5)$p.value,
      n_primacy = n_primacy,
      pct_primacy = if(n_testable > 0L) 100 * n_primacy / n_testable else NA_real_,
      # Primacy effect: the stimulus effect is strongest early and fades. That
      # means the mean trend is significant and has the opposite sign to the
      # mean slope (the slope shrinks toward 0).
      primacy_effect = tt$p.value < ALPHA && unname(tt$estimate) * mean_slope < 0,
      row.names = NULL
    )
  }))
}


################################################################################
# RUN
################################################################################

summary_list <- list()

for (dataset_name in datasets) {
  message("\nWithin-subject nonstationarity: ", dataset_name)
  
  stacked <- read_dataset_long(
    folder = file.path(PATHS$processed_data, dataset_name),
    base_name = dataset_name
  )
  
  predictors <- grep("^x_", names(stacked), value = TRUE)
  
  message(
    "Observations: ", nrow(stacked),
    "; predictors: ", paste(predictors, collapse = ", "),
    "; window: ", WINDOW
  )
  
  participant_list <- list()
  
  for (outcome in unique(stacked$outcome)) {
    message("Outcome: ", outcome)
    
    outcome_data <- stacked[stacked$outcome == outcome, , drop = FALSE]
    by_participant <- split(outcome_data, outcome_data$participant_id)
    
    trends <- lapply(names(by_participant), function(id) {
      ws <- window_slopes(by_participant[[id]], predictors, window = WINDOW)
      
      if (is.null(ws)) {
        return(NULL)
      }
      
      data.frame(
        dataset = dataset_name,
        outcome = outcome,
        participant_id = id,
        merge(
          participant_trend(ws, predictors),
          first_block_test(by_participant[[id]], predictors, window = WINDOW),
          by = "predictor",
          sort = FALSE
        )
      )
    })
    
    trends <- do.call(rbind, trends)
    
    if (is.null(trends) || nrow(trends) == 0L) {
      warning(
        "No participant has at least ", WINDOW, " observations for ",
        dataset_name, " / ", outcome
      )
      next
    }
    
    message(
      "Participants with a window series: ",
      length(unique(trends$participant_id)),
      " of ", length(by_participant),
      "; share of windows estimable: ",
      round(sum(trends$n_estimable) / sum(trends$n_windows), 3)
    )
    
    participant_list[[outcome]] <- trends
    
    summary <- summarize_across_participants(trends)
    if (is.null(summary)) {
      warning("Too few participants to summarize ", dataset_name, " / ", outcome)
      next
    }
    
    summary_list[[paste(dataset_name, outcome)]] <- data.frame(
      dataset = dataset_name,
      outcome = outcome,
      summary
    )
  }
  
  if (length(participant_list) == 0L) next
  
  participant_path <- file.path(
    output_dir, paste0(dataset_name, "_within_participants.csv")
  )
  write.csv(do.call(rbind, participant_list), participant_path, row.names = FALSE)
  message("Saved: ", participant_path)
}

if (length(summary_list) == 0L) {
  stop("No within-subject trends could be estimated for any dataset.")
}

within <- do.call(rbind, summary_list)
rownames(within) <- NULL

within_path <- file.path(output_dir, "within_trends.csv")
write.csv(within, within_path, row.names = FALSE)
message("\nSaved: ", within_path)

print(within, row.names = FALSE)

message("\nFiles in ", output_dir, ":")
print(list.files(output_dir))