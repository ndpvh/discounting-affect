# Blocked cross-validation of affect discounting models.
# Model fitting excludes held-out ratings; prediction uses the known predictors.
# This evaluates out-of-sample fit, not strictly forward-time forecasting.


################################################################################
# FOLD CONSTRUCTION

#' Make consecutive folds
#' 
#' Splits a time series of \code{n} observations into \code{k} folds of 
#' approximately equal size, each fold containing consecutive observations.
#' Used for blocked cross-validation, so that the held-out observations of a 
#' fold form a single block in time.
#' 
#' @param n Integer denoting the number of observations.
#' @param k Integer denoting the number of folds. Should lie between \code{2}
#' and \code{n}.
#' 
#' @return List of length \code{k} containing the row indices of each fold.
#' 
#' @examples
#' # Split 10 observations into 3 folds
#' make_folds(10, 3)
#' 
#' @rdname make_folds
#' 
#' @concept cross_validate
#' 
#' @noRd
make_folds <- function(n, 
                       k) {

    # Check whether the number of folds is possible
    if(k < 2 || k > n) {
        stop("k must be between 2 and n.")
    }

    # Define the edges of the folds and create them
    edges <- round(seq(0, n, length.out = k + 1))

    folds <- lapply(
        seq_len(k), 
        function(i) seq.int(edges[i] + 1, edges[i + 1])
    )

    return(folds)
}


#' Make consecutive folds of blocks
#' 
#' Splits a time series of \code{n_rows} observations into \code{k} folds of 
#' consecutive observations without splitting blocks of \code{block_size} 
#' observations across folds. Useful for data with a fixed structure, such as
#' experience sampling data with a fixed number of beeps per day.
#' 
#' @param n_rows Integer denoting the number of observations.
#' @param block_size Integer denoting the number of observations in a block.
#' The last block may contain fewer observations.
#' @param k Integer denoting the number of folds. Should lie between \code{2}
#' and the number of blocks.
#' 
#' @return List of length \code{k} containing the row indices of each fold.
#' 
#' @examples
#' # Split 33 observations into 3 folds that each contain one block of 11
#' make_block_folds(33, block_size = 11, k = 3)
#' 
#' @rdname make_block_folds
#' 
#' @concept cross_validate
#' 
#' @noRd
make_block_folds <- function(n_rows, 
                             block_size, 
                             k) {

    # Create the folds on the level of the blocks
    n_units <- ceiling(n_rows / block_size)
    unit_folds <- make_folds(n_units, k)

    # Translate the blocks back to the rows of the data
    folds <- lapply(
        unit_folds, 
        function(units) {
            first_row <- (min(units) - 1L) * block_size + 1L
            last_row <- min(max(units) * block_size, n_rows)

            return(seq.int(first_row, last_row))
        }
    )

    return(folds)
}


#' Select fold construction for a dataset
#' 
#' Returns the function with which the folds of the cross-validation are 
#' constructed for a particular dataset. For \code{"NIEMEIJER_2022"}, folds
#' preserve complete days of 11 rows (10 beeps and a separator). For other 
#' datasets, \code{NULL} is returned, meaning that 
#' \code{\link[discounting]{cv_participant}} uses folds of approximately equal
#' numbers of consecutive rows instead.
#' 
#' @param dataset_name Character denoting the name of the dataset.
#' @param k Integer denoting the number of folds.
#' 
#' @return Function that takes in an instance of the 
#' \code{\link[discounting]{dataset-class}} and returns a list containing the
#' row indices of each fold, or \code{NULL} if the default folds should be 
#' used.
#' 
#' @examples
#' # Folds of the NIEMEIJER_2022 dataset preserve complete days
#' folds_function <- get_folds_function("NIEMEIJER_2022", k = 2)
#' 
#' data <- dataset(Y = rnorm(44), X = rnorm(44)) |>
#'   suppressWarnings()
#' folds_function(data)
#' 
#' # Other datasets use the default folds
#' get_folds_function("VANHASBROECK_2022", k = 5)
#' 
#' @rdname get_folds_function
#' 
#' @concept cross_validate
#' 
#' @export
get_folds_function <- function(dataset_name, 
                               k) {

    # Niemeijer folds preserve complete 11-row days (10 beeps and a separator)
    if(dataset_name == "NIEMEIJER_2022") {
        return(
            function(data) {
                make_block_folds(
                    nrow(data@Y), 
                    block_size = 11L, 
                    k = k
                )
            }
        )
    }

    # Other datasets use approximately equal consecutive rows
    return(NULL)
}


################################################################################
# FITTING AND PREDICTION

#' Predict affect from estimated parameters
#' 
#' Fills an empty model with estimated parameters and predicts the dependent
#' variables based on the independent variables in the data. Predictions 
#' depend only on the independent variables and the parameters, never on the
#' observed values of the dependent variables.
#' 
#' @param model_empty Instance of the \code{\link[discounting]{model-class}}
#' without estimated parameters.
#' @param parameters Numeric vector containing the values of the parameters 
#' that should be assigned to the model, including those of the covariance 
#' matrix (cf. the \code{"parameters"} in the output of 
#' \code{\link[discounting]{fit}}).
#' @param data Instance of the \code{\link[discounting]{dataset-class}}
#' containing the independent variables to base the predictions on.
#' @param dynamics Character denoting the structure of the dynamical matrices.
#' Can either be \code{"anisotropic"} (completely free), \code{"symmetric"}
#' (symmetric around the diagonal), and \code{"isotropic"} (diagonal). Note that
#' this influences different parameters for different models, namely 
#' \eqn{\Gamma} for the exponential discounting model, \eqn{N} and \eqn{K} for
#' the quasi-hyperbolic discounting model, and \eqn{\Gamma} and \eqn{N} for the
#' double-exponential discounting model. Defaults to \code{"isotropic"}.
#' @param covariance Character denoting the structure of covariance matrix.
#' Can either by \code{"symmetric"} (symmetric around the diagonal) and 
#' \code{"isotropic"} (diagonal). Defaults to \code{"symmetric"}.
#' 
#' @return Numeric matrix containing the predicted values of the dependent 
#' variables, with one row per observation and one column per dependent 
#' variable.
#' 
#' @examples
#' # Simulate data of a single participant from the exponential discounting 
#' # model
#' data <- simulate(
#'   exponential(
#'     parameters = list(
#'       "alpha" = 0, 
#'       "beta" = as.matrix(1),
#'       "gamma" = as.matrix(0.5)
#'     ),
#'     covariance = as.matrix(0.25)
#'   ),
#'   X = rnorm(50)
#' )
#' 
#' # Estimate the model and predict the dependent variable
#' fitobj <- fit(
#'   exponential(),
#'   data,
#'   optimizer = "DEoptim",
#'   itermax = 10,
#'   trace = FALSE
#' )
#' predict_affect(exponential(), fitobj$parameters, data)
#' 
#' @rdname predict_affect
#' 
#' @concept cross_validate
#' 
#' @noRd
predict_affect <- function(model_empty, 
                           parameters, 
                           data,
                           dynamics = "isotropic", 
                           covariance = "symmetric") {

    # Put the parameters inside the model
    model <- fill(
        model_empty,
        parameters,
        dynamics = dynamics,
        covariance = covariance,
        parameters_only = FALSE,
        cholesky = FALSE
    )

    # Predict the dependent variables based on the independent ones
    return(predict(model, data)@Y)
}


#' Cross-validate a single fold
#' 
#' Estimates the model on the data with the dependent variables of the 
#' held-out fold set to missing, and evaluates the predictions of the model on
#' these held-out observations. The independent variables of the held-out fold
#' remain known, so that this evaluates out-of-sample fit rather than 
#' forecasting forward in time.
#' 
#' @param data Instance of the \code{\link[discounting]{dataset-class}}
#' containing the data of a single participant.
#' @param model_empty Instance of the \code{\link[discounting]{model-class}}
#' without estimated parameters (e.g., \code{exponential(d = 1, k = 1)}), of 
#' which the dimensionalities \code{d} and \code{k} correspond to the number 
#' of dependent and independent variables in \code{data}.
#' @param test_rows Integer vector containing the row indices of the held-out
#' fold.
#' @param optimizer Character or function denoting the optimizer to use for 
#' the estimation, passed on to \code{\link[discounting]{fit}}. Can either be 
#' \code{"DEoptim"}, \code{"nloptr"}, \code{"optim"}, or a custom function 
#' that defines the estimation routine (see the details of 
#' \code{\link[discounting]{fit}}).
#' @param dynamics Character denoting the structure of the dynamical matrices.
#' Can either be \code{"anisotropic"} (completely free), \code{"symmetric"}
#' (symmetric around the diagonal), and \code{"isotropic"} (diagonal). Note that
#' this influences different parameters for different models, namely 
#' \eqn{\Gamma} for the exponential discounting model, \eqn{N} and \eqn{K} for
#' the quasi-hyperbolic discounting model, and \eqn{\Gamma} and \eqn{N} for the
#' double-exponential discounting model. Defaults to \code{"isotropic"}.
#' @param covariance Character denoting the structure of covariance matrix.
#' Can either by \code{"symmetric"} (symmetric around the diagonal) and 
#' \code{"isotropic"} (diagonal). Defaults to \code{"symmetric"}.
#' @param ... Additional arguments passed on to 
#' \code{\link[discounting]{fit}}, such as the control parameters of the 
#' optimizer or the specification of the initial conditions.
#' 
#' @return Named list containing the root mean squared error of the held-out 
#' observations per dependent variable (\code{"rmse"}), the number of 
#' held-out observations per dependent variable (\code{"n_ratings"}), and 
#' the estimated parameters (\code{"parameters"}).
#' 
#' @examples
#' # Simulate data of a single participant from the exponential discounting 
#' # model
#' data <- simulate(
#'   exponential(
#'     parameters = list(
#'       "alpha" = 0, 
#'       "beta" = as.matrix(1),
#'       "gamma" = as.matrix(0.5)
#'     ),
#'     covariance = as.matrix(0.25)
#'   ),
#'   X = rnorm(50)
#' )
#' 
#' # Hold out the first 10 observations
#' cv_one_fold(
#'   data,
#'   exponential(),
#'   test_rows = 1:10,
#'   optimizer = "DEoptim",
#'   itermax = 10,
#'   trace = FALSE
#' )
#' 
#' @rdname cv_one_fold
#' 
#' @concept cross_validate
#' 
#' @noRd
cv_one_fold <- function(data, 
                        model_empty, 
                        test_rows, 
                        optimizer,
                        dynamics = "isotropic", 
                        covariance = "symmetric", 
                        ...) {

    # Mask the held-out affect ratings
    data_masked <- data
    data_masked@Y[test_rows, ] <- NA_real_

    # Estimate the model on the remaining data
    fitobj <- fit(
        model_empty,
        data_masked,
        dynamics = dynamics,
        covariance = covariance,
        optimizer = optimizer,
        ...
    )

    # Predict affect and compute the prediction errors for the held-out ratings
    predicted <- predict_affect(
        model_empty,
        fitobj$parameters,
        data_masked,
        dynamics = dynamics,
        covariance = covariance
    )

    errors <- data@Y[test_rows, , drop = FALSE] -
        predicted[test_rows, , drop = FALSE]

    # Join everything together in a named list and return
    return(
        list(
            rmse = sqrt(colMeans(errors^2, na.rm = TRUE)),
            n_ratings = colSums(!is.na(errors)),
            parameters = fitobj$parameters
        )
    )
}


#' Cross-validate one model for one participant
#' 
#' Performs blocked cross-validation for a single model and participant. The 
#' model is estimated with each consecutive fold of the dependent variables 
#' withheld in turn, after which its predictions are evaluated on the held-out
#' observations. The returned pooled RMSE pools the squared errors across all
#' held-out observations, rather than averaging fold-level RMSE values. Folds
#' of which the estimation fails are skipped.
#' 
#' @param data Instance of the \code{\link[discounting]{dataset-class}}
#' containing the data of a single participant.
#' @param model_empty Instance of the \code{\link[discounting]{model-class}}
#' without estimated parameters (e.g., \code{exponential(d = 1, k = 1)}), of 
#' which the dimensionalities \code{d} and \code{k} correspond to the number 
#' of dependent and independent variables in \code{data}.
#' @param optimizer Character or function denoting the optimizer to use for 
#' the estimation, passed on to \code{\link[discounting]{fit}}. Can either be 
#' \code{"DEoptim"}, \code{"nloptr"}, \code{"optim"}, or a custom function 
#' that defines the estimation routine (see the details of 
#' \code{\link[discounting]{fit}}).
#' @param k Integer denoting the number of folds of approximately equal size,
#' used when \code{folds} is \code{NULL}. Defaults to \code{5}.
#' @param folds List containing the row indices of each held-out fold. 
#' Defaults to \code{NULL}, in which case \code{k} folds of approximately
#' equal size are made.
#' @param ... Additional arguments passed on to 
#' \code{\link[discounting]{fit}}, such as the control parameters of the 
#' optimizer or the specification of the initial conditions.
#' 
#' @return Named list containing the pooled RMSE per dependent variable 
#' (\code{"pooled_rmse"}), the RMSE per fold and dependent variable 
#' (\code{"fold_rmse"}), the number of folds that could be evaluated per 
#' dependent variable (\code{"n_valid_folds"}), the number of held-out 
#' observations per fold and dependent variable (\code{"n_ratings"}), and 
#' the estimated parameters per fold (\code{"fold_parameters"}).
#' 
#' @examples
#' # Simulate data of a single participant from the exponential discounting 
#' # model
#' data <- simulate(
#'   exponential(
#'     parameters = list(
#'       "alpha" = 0, 
#'       "beta" = as.matrix(1),
#'       "gamma" = as.matrix(0.5)
#'     ),
#'     covariance = as.matrix(0.25)
#'   ),
#'   X = rnorm(50)
#' )
#' 
#' # Cross-validate the exponential discounting model using 2 folds
#' cv_participant(
#'   data,
#'   exponential(),
#'   optimizer = "DEoptim",
#'   k = 2,
#'   itermax = 10,
#'   trace = FALSE
#' )
#' 
#' @rdname cv_participant
#' 
#' @concept cross_validate
#' 
#' @export
cv_participant <- function(data, 
                           model_empty, 
                           optimizer, 
                           k = 5,
                           folds = NULL, 
                           ...) {

    # Create the folds if they were not provided
    if(is.null(folds)) {
        folds <- make_folds(nrow(data@Y), k)
    }

    # Prepare the containers of the results
    n_folds <- length(folds)
    n_outcomes <- ncol(data@Y)

    fold_rmse <- matrix(NA_real_, n_folds, n_outcomes)
    n_ratings <- matrix(NA_real_, n_folds, n_outcomes)
    fold_parameters <- vector("list", n_folds)

    colnames(fold_rmse) <- colnames(data@Y)
    colnames(n_ratings) <- colnames(data@Y)

    # Loop over the folds and perform the cross-validation for each. Failed 
    # folds are skipped
    for(i in seq_along(folds)) {
        result <- tryCatch(
            cv_one_fold(
                data = data,
                model_empty = model_empty,
                test_rows = folds[[i]],
                optimizer = optimizer,
                ...
            ),
            error = function(e) {
                message("Fold ", i, " failed: ", conditionMessage(e))
                NULL
            }
        )

        if(is.null(result)) {
            next
        }

        fold_rmse[i, ] <- result$rmse
        n_ratings[i, ] <- result$n_ratings
        fold_parameters[[i]] <- result$parameters
    }

    # Weight fold-level mean squared errors by the number of observed ratings.
    n_observed <- colSums(n_ratings, na.rm = TRUE)

    pooled_rmse <- sqrt(
        colSums(fold_rmse^2 * n_ratings, na.rm = TRUE) / n_observed
    )
    pooled_rmse[n_observed == 0] <- NA_real_

    # Join everything together in a named list and return
    return(
        list(
            pooled_rmse = pooled_rmse,
            fold_rmse = fold_rmse,
            n_valid_folds = colSums(!is.na(fold_rmse)),
            n_ratings = n_ratings,
            fold_parameters = fold_parameters
        )
    )
}

################################################################################
# DATASET EXECUTION

#' Cross-validate models across participants in a dataset
#' 
#' Performs blocked cross-validation through 
#' \code{\link[discounting]{cv_participant}} for each participant and model,
#' and saves the participant-level pooled RMSE and the number of valid folds 
#' to one CSV file per model. Participants are processed in parallel. 
#' Participants with different numbers of dependent variables are saved in 
#' separate files.
#' 
#' @param folder Character denoting the directory containing the data of each
#' participant, saved as an instance of the 
#' \code{\link[discounting]{dataset-class}} in a separate RDS file.
#' @param base_name Character denoting the name of the dataset, used to name 
#' the CSV files with the cross-validation results (e.g., 
#' \code{"<base_name>_<model>_cv.csv"}).
#' @param models Named list of functions that take in the arguments \code{d}
#' and \code{k} and return an instance of the 
#' \code{\link[discounting]{model-class}} (e.g., 
#' \code{list("exponential" = exponential)}).
#' @param optimizer Character or function denoting the optimizer to use for 
#' the estimation, passed on to \code{\link[discounting]{fit}}. Can either be 
#' \code{"DEoptim"}, \code{"nloptr"}, \code{"optim"}, or a custom function 
#' that defines the estimation routine (see the details of 
#' \code{\link[discounting]{fit}}).
#' @param output_dir Character denoting the directory in which the 
#' cross-validation results are saved.
#' @param k Integer denoting the number of folds of approximately equal size,
#' used when \code{folds_function} is \code{NULL}. Defaults to \code{5}.
#' @param folds_function Function that takes in an instance of the 
#' \code{\link[discounting]{dataset-class}} and returns a list containing the
#' row indices of each fold (cf. 
#' \code{\link[discounting]{get_folds_function}}). Defaults to \code{NULL}, 
#' in which case \code{k} folds of approximately equal size are made.
#' @param ... Additional arguments passed on to 
#' \code{\link[discounting]{fit}}, such as the control parameters of the 
#' optimizer or the specification of the initial conditions.
#' 
#' @return Invisibly returns \code{NULL} after writing the CSV files.
#' 
#' @examples
#' \donttest{
#' # Save the data of two participants
#' folder <- file.path(tempdir(), "data")
#' dir.create(folder, showWarnings = FALSE)
#' 
#' for(i in 1:2) {
#'   data <- dataset(Y = rnorm(50), X = rnorm(50)) |>
#'     suppressWarnings()
#'   saveRDS(data, file.path(folder, paste0("pp_", i, ".rds")))
#' }
#' 
#' # Cross-validate the exponential discounting model on these data
#' output_dir <- file.path(tempdir(), "cv")
#' cv_dataset(
#'   folder,
#'   "my_data",
#'   models = list("exponential" = exponential),
#'   optimizer = "DEoptim",
#'   output_dir = output_dir,
#'   k = 2,
#'   itermax = 10,
#'   trace = FALSE
#' )
#' 
#' read.csv(file.path(output_dir, "my_data_exponential_cv.csv"))
#' }
#' 
#' @rdname cv_dataset
#' 
#' @concept cross_validate
#' 
#' @export
cv_dataset <- function(folder, 
                       base_name, 
                       models, 
                       optimizer, 
                       output_dir,
                       k = 5, 
                       folds_function = NULL, 
                       ...) {

    # Find the data of all participants
    rds_files <- list.files(
        folder,
        pattern = "\\.rds$",
        full.names = TRUE,
        ignore.case = TRUE
    )

    if(length(rds_files) == 0L) {
        stop("No RDS files found in: ", folder)
    }

    dir.create(
        output_dir, 
        recursive = TRUE, 
        showWarnings = FALSE
    )

    # Reserve some CPU capacity for the expensive participant-level fits.
    detected_cores <- parallel::detectCores()
    if(is.na(detected_cores)) {
        detected_cores <- 1L
    }

    participant_cores <- if(.Platform$OS.type == "windows") {
        1L
    } else {
        max(1L, as.integer(round(detected_cores / 2) - 1L))
    }

    message("Found ", length(rds_files), " participants in ", basename(folder))

    # Loop over the models and perform the cross-validation for each 
    # participant in parallel
    for(model_name in names(models)) {
        message("\nCross-validating model: ", model_name)

        rows <- parallel::mclapply(
            seq_along(rds_files),
            function(i) {
                # Load the data of this participant
                data <- readRDS(rds_files[i])
                participant_id <- tools::file_path_sans_ext(basename(rds_files[i]))

                message("Participant ", i, "/", length(rds_files), ": ", participant_id)

                # Create an empty model of the correct dimensionality
                d <- ncol(data@Y)
                model_empty <- models[[model_name]](d = d, k = ncol(data@X))

                y_names <- colnames(data@Y)
                if(is.null(y_names)) {
                    y_names <- paste0("y", seq_len(d))
                }

                # Create the folds
                folds <- if(is.null(folds_function)) {
                    NULL
                } else {
                    folds_function(data)
                }

                # Perform the cross-validation
                result <- tryCatch(
                    cv_participant(
                        data = data,
                        model_empty = model_empty,
                        optimizer = optimizer,
                        k = k,
                        folds = folds,
                        ...
                    ),
                    error = function(e) {
                        message("Cross-validation failed: ", conditionMessage(e))
                        NULL
                    }
                )

                # Preserve a result row even when all folds fail for a participant.
                if(is.null(result)) {
                    rmse <- rep(NA_real_, d)
                    valid_folds <- rep(NA_real_, d)
                } else {
                    rmse <- result$pooled_rmse
                    valid_folds <- result$n_valid_folds
                }

                values <- c(
                    setNames(rmse, paste0("rmse_", y_names)),
                    setNames(valid_folds, paste0("n_valid_folds_", y_names))
                )

                return(list(id = participant_id, d = d, values = values))
            },
            mc.cores = participant_cores
        )

        # Check whether any of the parallel workers failed
        failed <- which(
            vapply(
                rows, 
                inherits, 
                logical(1), 
                "try-error"
            )
        )

        if(length(failed) > 0L) {
            stop(
                "Parallel worker failure for ", base_name, " / ", model_name,
                " at participant indices: ", paste(failed, collapse = ", ")
            )
        }

        # Keep one- and two-outcome participants in separate result files.
        dims <- vapply(
            rows, 
            function(x) x$d, 
            integer(1)
        )
        split_dimensions <- length(unique(dims)) > 1L

        for(d_value in sort(unique(dims))) {
            df <- do.call(
                rbind,
                lapply(
                    rows[dims == d_value], 
                    function(x) {
                        data.frame(
                            participant_id = x$id,
                            t(x$values),
                            check.names = FALSE
                        )
                    }
                )
            )

            rownames(df) <- NULL

            suffix <- if(split_dimensions) paste0("_", d_value) else ""
            file_name <- paste0(base_name, suffix, "_", model_name, "_cv.csv")

            write.csv(
                df, 
                file.path(output_dir, file_name), 
                row.names = FALSE
            )
        }
    }

    return(invisible(NULL))
}

################################################################################
# MODEL COMPARISON

#' Load cross-validation results
#' 
#' Loads the participant-level cross-validation results of a dataset for 
#' several models, as saved by \code{\link[discounting]{cv_dataset}}.
#' 
#' @param output_dir Character denoting the directory containing the CSV files
#' with the cross-validation results.
#' @param base_name Character denoting the name of the dataset, used to name 
#' the CSV files with the cross-validation results (e.g., 
#' \code{"<base_name>_<model>_cv.csv"}).
#' @param model_names Character vector containing the names of the models to
#' load the results of.
#' 
#' @return Named list containing a data.frame with the cross-validation 
#' results per model.
#' 
#' @examples
#' # Create cross-validation results for two models and three participants, 
#' # as would be written by cv_dataset
#' output_dir <- file.path(tempdir(), "cv")
#' dir.create(output_dir, showWarnings = FALSE)
#' 
#' for(model in c("exponential", "quasi_hyperbolic")) {
#'   write.csv(
#'     data.frame(
#'       participant_id = paste0("pp_", 1:3),
#'       rmse_y1 = runif(3),
#'       n_valid_folds_y1 = 5
#'     ),
#'     file.path(output_dir, paste0("my_data_", model, "_cv.csv")),
#'     row.names = FALSE
#'   )
#' }
#' 
#' # Load these results
#' load_cv_results(output_dir, "my_data", c("exponential", "quasi_hyperbolic"))
#' 
#' @rdname load_cv_results
#' 
#' @concept cross_validate
#' 
#' @noRd
load_cv_results <- function(output_dir, 
                            base_name, 
                            model_names) {

    # Define the files containing the results and check whether they exist
    files <- file.path(
        output_dir,
        paste0(base_name, "_", model_names, "_cv.csv")
    )

    missing <- files[!file.exists(files)]
    if(length(missing) > 0L) {
        stop("Missing CV results: ", paste(missing, collapse = ", "))
    }

    # Load the results and return
    return(setNames(lapply(files, read.csv), model_names))
}

#' Build a matrix of RMSE values
#' 
#' Combines the RMSE of a single dependent variable across models into one 
#' matrix. Only participants with at least \code{min_valid_folds} valid folds
#' for every model are retained, so that all models are compared on the same
#' participants.
#' 
#' @param results Named list containing a data.frame with the 
#' cross-validation results per model (cf. \code{load_cv_results}).
#' @param column Character denoting the column containing the RMSE of the 
#' dependent variable of interest (e.g., \code{"rmse_y1"}).
#' @param min_valid_folds Integer denoting the minimal number of valid folds 
#' a participant should have for each model. Defaults to \code{3}.
#' 
#' @return Numeric matrix with one row per retained participant and one 
#' column per model.
#' 
#' @examples
#' # Create cross-validation results for two models and three participants, 
#' # as would be written by cv_dataset
#' output_dir <- file.path(tempdir(), "cv")
#' dir.create(output_dir, showWarnings = FALSE)
#' 
#' for(model in c("exponential", "quasi_hyperbolic")) {
#'   write.csv(
#'     data.frame(
#'       participant_id = paste0("pp_", 1:3),
#'       rmse_y1 = runif(3),
#'       n_valid_folds_y1 = 5
#'     ),
#'     file.path(output_dir, paste0("my_data_", model, "_cv.csv")),
#'     row.names = FALSE
#'   )
#' }
#' 
#' # Combine the RMSE of both models into one matrix
#' results <- load_cv_results(
#'   output_dir, 
#'   "my_data", 
#'   c("exponential", "quasi_hyperbolic")
#' )
#' build_rmse_matrix(results, "rmse_y1")
#' 
#' @rdname build_rmse_matrix
#' 
#' @concept cross_validate
#' 
#' @noRd
build_rmse_matrix <- function(results, 
                              column, 
                              min_valid_folds = 3) {

    # Extract the participants and the column with the number of valid folds
    ids <- results[[1]]$participant_id
    folds_column <- sub("^rmse_", "n_valid_folds_", column)

    # Put the RMSE of each model in a matrix, only retaining the values of 
    # participants with sufficient valid folds
    rmse <- matrix(
        NA_real_,
        nrow = length(ids),
        ncol = length(results),
        dimnames = list(ids, names(results))
    )

    for(model_name in names(results)) {
        df <- results[[model_name]]
        df <- df[match(ids, df$participant_id), , drop = FALSE]

        valid <- is.finite(df[[folds_column]]) &
            df[[folds_column]] >= min_valid_folds

        rmse[, model_name] <- ifelse(valid, df[[column]], NA_real_)
    }

    # Keep participants with sufficient valid folds in every model
    return(rmse[rowSums(is.finite(rmse)) == ncol(rmse), , drop = FALSE])
}


#' Summarize the RMSE of models
#' 
#' Summarizes the RMSE of each model across participants through its mean and
#' standard deviation, together with the percentage of participants for which
#' the model has the lowest RMSE. Participants for which several models share
#' the lowest RMSE are not counted as wins, but reported as ties instead.
#' 
#' @param rmse_matrix Numeric matrix with one row per participant and one 
#' column per model, containing the pooled RMSE of each model for each 
#' participant, as created by \code{build_rmse_matrix}.
#' 
#' @return Data.frame with one row per model, containing the number of 
#' participants (\code{"n"}), the mean (\code{"mean_rmse"}) and standard
#' deviation (\code{"sd_rmse"}) of the RMSE, the percentage of participants
#' for which the model has the lowest RMSE (\code{"win_pct"}), and the 
#' percentage of ties (\code{"tie_pct"}).
#' 
#' @examples
#' # RMSE of two models for five participants
#' rmse_matrix <- matrix(
#'   runif(10), 
#'   nrow = 5, 
#'   dimnames = list(NULL, c("exponential", "quasi_hyperbolic"))
#' )
#' summarize_cv(rmse_matrix)
#' 
#' @rdname summarize_cv
#' 
#' @concept cross_validate
#' 
#' @noRd
summarize_cv <- function(rmse_matrix) {

    # Check whether there are participants to summarize
    if(nrow(rmse_matrix) == 0L) {
        stop("No participants with valid RMSE values for all models.")
    }

    # Determine the winning model per participant. Ties are not counted as 
    # wins
    best_rmse <- apply(rmse_matrix, 1, min)
    winners <- sweep(rmse_matrix, 1, best_rmse, "==")

    ties <- rowSums(winners) > 1
    winners[ties, ] <- FALSE

    # Summarize the RMSE and wins per model
    return(
        data.frame(
            model = colnames(rmse_matrix),
            n = nrow(rmse_matrix),
            mean_rmse = colMeans(rmse_matrix),
            sd_rmse = apply(rmse_matrix, 2, sd),
            win_pct = 100 * colMeans(winners),
            tie_pct = 100 * mean(ties),
            row.names = NULL
        )
    )
}


#' Compare models pairwise
#' 
#' Compares each pair of models through the percentage of participants for 
#' which each model has the lower RMSE and through the mean difference in 
#' RMSE. Confidence intervals are obtained through a paired bootstrap over 
#' participants. A positive difference in wins or a negative difference in 
#' RMSE favors the first model of the pair.
#' 
#' @param rmse_matrix Numeric matrix with one row per participant and one 
#' column per model, containing the pooled RMSE of each model for each 
#' participant, as created by \code{build_rmse_matrix}.
#' @param n_boot Integer denoting the number of bootstrap samples. Defaults to
#' \code{10000}.
#' @param seed Integer denoting the seed for the bootstrap. Defaults to 
#' \code{1}.
#' 
#' @return Data.frame with one row per pair of models, containing the 
#' percentage of wins of each model (\code{"wins_1"}, \code{"wins_2"}) and
#' of ties (\code{"tie_pct"}), the difference in wins in percentage points 
#' (\code{"delta_pp"}) and the mean difference in RMSE 
#' (\code{"mean_diff"}), each with the bounds of their 95\% bootstrap 
#' confidence interval (suffixes \code{"_lo"} and \code{"_hi"}).
#' 
#' @examples
#' # RMSE of three models for five participants
#' rmse_matrix <- matrix(
#'   runif(15), 
#'   nrow = 5, 
#'   dimnames = list(NULL, c("exponential", "quasi_hyperbolic", "double_exponential"))
#' )
#' pairwise_cv(rmse_matrix, n_boot = 100)
#' 
#' @rdname pairwise_cv
#' 
#' @concept cross_validate
#' 
#' @noRd
pairwise_cv <- function(rmse_matrix, 
                        n_boot = 10000, 
                        seed = 1) {

    # Check whether there are participants to compare
    if(nrow(rmse_matrix) == 0L) {
        stop("No participants with valid RMSE values for all models.")
    }

    set.seed(seed)

    # Compare each pair of models using a paired bootstrap over participants. 
    # Positive win difference or negative RMSE difference favors the first 
    # model.
    pairs <- combn(colnames(rmse_matrix), 2, simplify = FALSE)

    output <- lapply(
        pairs, 
        function(models) {
            a <- rmse_matrix[, models[1]]
            b <- rmse_matrix[, models[2]]

            difference <- a - b
            wins <- sign(-difference)

            boot <- replicate(
                n_boot, 
                {
                    idx <- sample.int(length(difference), replace = TRUE)

                    c(
                        delta_pp = 100 * mean(wins[idx]),
                        mean_diff = mean(difference[idx])
                    )
                }
            )

            return(
                data.frame(
                    model_1 = models[1],
                    model_2 = models[2],
                    wins_1 = 100 * mean(a < b),
                    wins_2 = 100 * mean(b < a),
                    tie_pct = 100 * mean(a == b),
                    delta_pp = 100 * mean(wins),
                    delta_pp_lo = unname(quantile(boot["delta_pp", ], 0.025)),
                    delta_pp_hi = unname(quantile(boot["delta_pp", ], 0.975)),
                    mean_diff = mean(difference),
                    mean_diff_lo = unname(quantile(boot["mean_diff", ], 0.025)),
                    mean_diff_hi = unname(quantile(boot["mean_diff", ], 0.975))
                )
            )
        }
    )

    return(do.call(rbind, output))
}

#' Summarize cross-validation results for one dataset
#' 
#' Compares the cross-validation results of several models for a single 
#' dataset, as saved by \code{\link[discounting]{cv_dataset}}. Per dependent
#' variable, models are compared on the same participants, namely those with
#' sufficient valid folds for all models. Returns an overview of the RMSE per
#' model and pairwise comparisons of the models, with participant-bootstrap 
#' confidence intervals for the latter.
#' 
#' @param output_dir Character denoting the directory containing the CSV files
#' with the cross-validation results.
#' @param base_name Character denoting the name of the dataset, used to name 
#' the CSV files with the cross-validation results (e.g., 
#' \code{"<base_name>_<model>_cv.csv"}).
#' @param model_names Character vector containing the names of the models to
#' compare.
#' @param min_valid_folds Integer denoting the minimal number of valid folds 
#' a participant should have for each model to be included. Defaults to 
#' \code{3}.
#' @param n_boot Integer denoting the number of bootstrap samples for the 
#' confidence intervals. Defaults to \code{10000}.
#' 
#' @return Named list with one element per dependent variable, each a named 
#' list containing an overview of the RMSE per model (\code{"overview"}) and
#' the pairwise comparisons of the models (\code{"pairwise"}).
#' 
#' @examples
#' # Create cross-validation results for two models and three participants, 
#' # as would be written by cv_dataset
#' output_dir <- file.path(tempdir(), "cv")
#' dir.create(output_dir, showWarnings = FALSE)
#' 
#' for(model in c("exponential", "quasi_hyperbolic")) {
#'   write.csv(
#'     data.frame(
#'       participant_id = paste0("pp_", 1:3),
#'       rmse_y1 = runif(3),
#'       n_valid_folds_y1 = 5
#'     ),
#'     file.path(output_dir, paste0("my_data_", model, "_cv.csv")),
#'     row.names = FALSE
#'   )
#' }
#' 
#' # Summarize these results
#' summarize_cv_dataset(
#'   output_dir,
#'   "my_data",
#'   c("exponential", "quasi_hyperbolic"),
#'   n_boot = 100
#' )
#' 
#' @rdname summarize_cv_dataset
#' 
#' @concept cross_validate
#' 
#' @export
summarize_cv_dataset <- function(output_dir, 
                                 base_name, 
                                 model_names,
                                 min_valid_folds = 3, 
                                 n_boot = 10000) {

    # Load the results and find the RMSE of each dependent variable
    results <- load_cv_results(output_dir, base_name, model_names)
    rmse_columns <- grep("^rmse_", names(results[[1]]), value = TRUE)

    # Summarize the results for each dependent variable separately
    summaries <- lapply(
        rmse_columns, 
        function(column) {
            rmse <- build_rmse_matrix(results, column, min_valid_folds)

            return(
                list(
                    overview = summarize_cv(rmse),
                    pairwise = pairwise_cv(rmse, n_boot = n_boot)
                )
            )
        }
    )

    return(setNames(summaries, rmse_columns))
}
