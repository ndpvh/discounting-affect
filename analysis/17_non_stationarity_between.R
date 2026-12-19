################################################################################
# PURPOSE:
#
# Between-subject nonstationarity analysis. At each time point, regress affect
# on the stimuli across participants and extract the slopes. Then regress the
# slopes on time (OLS) to estimate whether the effect of the stimuli changes
# linearly over the course of the experiment.
#
# Uncertainty around the trend is also estimated with a participant bootstrap
# (whole participants are resampled, and both steps are repeated), which keeps
# the dependence between time points that comes from the same participants.
#
# Participant data are read in the same way as in 12_run_cross_validation.R.
#
# Save per-time-point slopes for each dataset, and one trend summary, in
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

MIN_N <- 20L    # minimum participants for a regression at a time point
N_BOOT <- 1000L # participant-bootstrap replicates
SEED <- 1L      # random seed for the bootstrap
ALPHA <- 0.05   # significance level for flagging primacy effects

output_dir <- file.path(PATHS$results, "nonstationarity", "between")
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
    
    # Prefix predictor columns so they can never collide with the bookkeeping
    # columns (e.g. a predictor called "outcome").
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


# Step 1: regress affect on the stimuli across participants at each time
# point. Time points with too few participants, or where a predictor has no
# variance across participants (e.g. everyone saw the same stimulus), give NA
# slopes.
timepoint_slopes <- function(df, predictors, min_n = 20L) {
  formula <- stats::reformulate(predictors, response = "y")
  
  rows <- lapply(split(df, df$time), function(g) {
    if (nrow(g) < max(min_n, length(predictors) + 3L)) {
      return(NULL)
    }
    
    coefficients <- summary(stats::lm(formula, data = g))$coefficients
    idx <- match(predictors, rownames(coefficients))
    
    data.frame(
      time = g$time[1L],
      predictor = sub("^x_", "", predictors),
      n = nrow(g),
      slope = coefficients[idx, "Estimate"],
      se = coefficients[idx, "Std. Error"],
      row.names = NULL
    )
  })
  
  do.call(rbind, rows)
}


# Step 2: regress the per-time-point slopes on time (ordinary least squares).
# `trend` is the average change in slope per time point. The standard error,
# p-value, and confidence interval are the ordinary OLS ones, which treat the
# slopes as independent.
slope_trend <- function(slopes) {
  time_range <- range(slopes$time)
  do.call(rbind, lapply(split(slopes, slopes$predictor), function(s) {
    s <- s[is.finite(s$slope), , drop = FALSE]
    
    if (nrow(s) < 3L) {
      return(NULL)
    }
    
    fit <- summary(stats::lm(slope ~ time, data = s))
    cf <- fit$coefficients["time", ]
    margin <- stats::qt(0.975, df = fit$df[2L]) * cf[["Std. Error"]]
    
    # Quadratic curve of slope on time (time rescaled to 0-1 over the
    # session). The coefficient of the squared term is the curvature;
    # fit_start and fit_end are the fitted slope at the start and end.
    quad <- rep(NA_real_, 5L)
    if (nrow(s) >= 4L) {
      s$u <- (s$time - time_range[1L]) / diff(time_range)
      cf2 <- summary(stats::lm(slope ~ u + I(u^2), data = s))$coefficients
      
      if ("I(u^2)" %in% rownames(cf2)) {
        b <- cf2[, "Estimate"]
        quad <- c(
          cf2["I(u^2)", "Estimate"],
          cf2["I(u^2)", "Std. Error"],
          cf2["I(u^2)", "Pr(>|t|)"],
          b[["(Intercept)"]],
          sum(b)
        )
      }
    }
    
    data.frame(
      predictor = s$predictor[1L],
      n_timepoints = nrow(s),
      mean_slope = mean(s$slope),
      trend = cf[["Estimate"]],
      se = cf[["Std. Error"]],
      ci_lo = cf[["Estimate"]] - margin,
      ci_hi = cf[["Estimate"]] + margin,
      t_value = cf[["t value"]],
      p_value = cf[["Pr(>|t|)"]],
      quad = quad[1L],
      quad_se = quad[2L],
      quad_p = quad[3L],
      fit_start = quad[4L],
      fit_end = quad[5L],
      row.names = NULL
    )
  }))
}


# Bootstrap helpers ------------------------------------------------------------

# Weighted least-squares slopes at one time point. Each participant enters
# with a weight equal to the number of times it was drawn in the bootstrap
# sample (weight 0 = not drawn), which gives the same slopes as duplicating
# the drawn participants. Returns one slope per predictor (NA if not
# estimable).
fit_slopes <- function(y, X, w) {
  keep <- w > 0
  sw <- sqrt(w[keep])
  Z <- cbind(1, X[keep, , drop = FALSE]) * sw
  y <- y[keep] * sw
  
  if (nrow(Z) <= ncol(Z)) {
    return(rep(NA_real_, ncol(X)))
  }
  
  unname(stats::lm.fit(Z, y)$coefficients[-1L])
}


# OLS slope of the per-time-point slopes on time (same as the point estimate
# of `trend` in slope_trend()).
trend_estimate <- function(time, slope) {
  ok <- is.finite(slope)
  
  if (sum(ok) < 3L) {
    return(NA_real_)
  }
  
  stats::cov(time[ok], slope[ok]) / stats::var(time[ok])
}

# Quadratic coefficient of the slopes on time (time rescaled to 0-1 using the
# range of all time points). Used in the bootstrap.
quad_estimate <- function(time, slope) {
  ok <- is.finite(slope)
  
  if (sum(ok) < 4L) {
    return(NA_real_)
  }
  
  u <- (time[ok] - min(time)) / (max(time) - min(time))
  unname(stats::lm.fit(cbind(1, u, u^2), slope[ok])$coefficients[3L])
}


# Participant bootstrap of the trend. In each replicate, participants are
# Participant bootstrap of the trend. In each replicate, participants are
# drawn with replacement, the slope at every time point is re-estimated, and
# the trend of slope on time is re-estimated. Only time points that passed
# MIN_N in the original data are used. Returns a matrix of trend estimates
# (replicates x predictors).
bootstrap_trend <- function(df, predictors, times, n_boot = 1000L, seed = 1L) {
  set.seed(seed)
  
  ids <- unique(df$participant_id)
  pid <- match(df$participant_id, ids)
  X <- as.matrix(df[predictors])
  
  rows_by_time <- split(seq_len(nrow(df)), df$time)[as.character(times)]
  y_by_time <- lapply(rows_by_time, function(rows) df$y[rows])
  X_by_time <- lapply(rows_by_time, function(rows) X[rows, , drop = FALSE])
  pid_by_time <- lapply(rows_by_time, function(rows) pid[rows])
  
  boot <- matrix(
    NA_real_,
    nrow = n_boot,
    ncol = length(predictors),
    dimnames = list(NULL, sub("^x_", "", predictors))
  )
  
  boot_quad <- boot
  
  for (b in seq_len(n_boot)) {
    counts <- tabulate(
      sample.int(length(ids), replace = TRUE),
      nbins = length(ids)
    )
    
    slopes <- do.call(rbind, lapply(seq_along(times), function(k) {
      fit_slopes(y_by_time[[k]], X_by_time[[k]], counts[pid_by_time[[k]]])
    }))
    
    for (j in seq_along(predictors)) {
      boot[b, j] <- trend_estimate(times, slopes[, j])
      boot_quad[b, j] <- quad_estimate(times, slopes[, j])
    }
  }
  
  list(trend = boot, quad = boot_quad)
}


# Bootstrap standard error, 95% percentile interval, and two-sided p-value
# (share of replicates on either side of 0, with a +1 correction so that p is
# never exactly 0; its resolution is about 1 / n_boot).
summarize_bootstrap <- function(boot) {
  do.call(rbind, lapply(colnames(boot), function(predictor) {
    b <- boot[, predictor]
    b <- b[is.finite(b)]
    
    if (length(b) < 100L) {
      return(data.frame(
        predictor = predictor,
        boot_se = NA_real_,
        boot_ci_lo = NA_real_,
        boot_ci_hi = NA_real_,
        boot_p = NA_real_
      ))
    }
    
    data.frame(
      predictor = predictor,
      boot_se = stats::sd(b),
      boot_ci_lo = unname(stats::quantile(b, 0.025)),
      boot_ci_hi = unname(stats::quantile(b, 0.975)),
      boot_p = min(
        1,
        2 * (1 + min(sum(b <= 0), sum(b >= 0))) / (length(b) + 1)
      )
    )
  }))
}


################################################################################
# RUN
################################################################################

trend_list <- list()

for (dataset_name in datasets) {
  message("\nBetween-subject nonstationarity: ", dataset_name)
  
  stacked <- read_dataset_long(
    folder = file.path(PATHS$processed_data, dataset_name),
    base_name = dataset_name
  )
  
  predictors <- grep("^x_", names(stacked), value = TRUE)
  
  message(
    "Observations: ", nrow(stacked),
    "; time points: ", length(unique(stacked$time)),
    "; predictors: ", paste(predictors, collapse = ", ")
  )
  
  slope_list <- list()
  
  for (outcome in unique(stacked$outcome)) {
    message("Outcome: ", outcome)
    
    outcome_data <- stacked[stacked$outcome == outcome, , drop = FALSE]
    
    slopes <- timepoint_slopes(
      outcome_data,
      predictors = predictors,
      min_n = MIN_N
    )
    
    if (is.null(slopes) || nrow(slopes) == 0L) {
      warning(
        "No time point has enough participants for ",
        dataset_name, " / ", outcome
      )
      next
    }
    
    n_per_time <- slopes$n[!duplicated(slopes$time)]
    message(
      "Time points with a regression: ", length(n_per_time),
      "; participants per time point (min/median/max): ",
      min(n_per_time), "/", stats::median(n_per_time), "/", max(n_per_time)
    )
    
    slope_list[[outcome]] <- data.frame(
      dataset = dataset_name,
      outcome = outcome,
      slopes
    )
    
    trend <- slope_trend(slopes)
    if (!is.null(trend)) {
      message("Bootstrapping the trend (", N_BOOT, " replicates)")
      
      boot <- bootstrap_trend(
        outcome_data,
        predictors = predictors,
        times = sort(unique(slopes$time)),
        n_boot = N_BOOT,
        seed = SEED
      )
      
      boot_summary <- summarize_bootstrap(boot$trend)
      quad_summary <- summarize_bootstrap(boot$quad)
      idx <- match(trend$predictor, boot_summary$predictor)
      
      trend$boot_se <- boot_summary$boot_se[idx]
      trend$boot_ci_lo <- boot_summary$boot_ci_lo[idx]
      trend$boot_ci_hi <- boot_summary$boot_ci_hi[idx]
      trend$boot_p <- boot_summary$boot_p[idx]
      trend$boot_quad_se <- quad_summary$boot_se[idx]
      trend$boot_quad_ci_lo <- quad_summary$boot_ci_lo[idx]
      trend$boot_quad_ci_hi <- quad_summary$boot_ci_hi[idx]
      trend$boot_quad_p <- quad_summary$boot_p[idx]
      
      # Primacy effect: the stimulus effect is strongest early and fades over
      # the experiment. That means the trend is significant (bootstrap p) and
      # has the opposite sign to the average slope (the slope shrinks toward 0).
      trend$primacy_effect <- trend$boot_p < ALPHA &
        trend$trend * trend$mean_slope < 0
      
      trend_list[[paste(dataset_name, outcome)]] <- data.frame(
        dataset = dataset_name,
        outcome = outcome,
        trend
      )
    }
  }
  
  if (length(slope_list) == 0L) next
  
  slopes_path <- file.path(output_dir, paste0(dataset_name, "_between_slopes.csv"))
  write.csv(do.call(rbind, slope_list), slopes_path, row.names = FALSE)
  message("Saved: ", slopes_path)
}

if (length(trend_list) == 0L) {
  stop("No trends could be estimated for any dataset.")
}

trends <- do.call(rbind, trend_list)
rownames(trends) <- NULL

trends_path <- file.path(output_dir, "between_trends.csv")
write.csv(trends, trends_path, row.names = FALSE)
message("\nSaved: ", trends_path)

print(trends, row.names = FALSE)

message("\nFiles in ", output_dir, ":")
print(list.files(output_dir))