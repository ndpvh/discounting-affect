#' Objective function
#' 
#' This method defines how the objective function of the estimation procedure 
#' looks like. The result of this objective function is the sum squared error,
#' meaning the estimation routine makes use of a least-squares procedure.
#' 
#' @details 
#' For the purposes of the package, the objective function defines how the 
#' estimation routine should go about, therefore defining the procedure with 
#' which the fit of the model to the data under a particular set of parameters
#' is evaluated. Within this package, we use the least-squares procedure, 
#' therefore minimizing the sum of squared error (\eqn{SSE}), defined as:
#' 
#' \deqn{SSE = Y - \hat{Y}}
#' 
#' where \eqn{Y} represents the observed data and \eqn{\hat{Y}} the predictions
#' of the model under the proposed parameter set. 
#' 
#' The procedure as used here relies heavily on the implementation of the 
#' \code{\link[discounting]{predict}} method to get the predictions 
#' \eqn{\hat{Y}}. If a recovery does not go well, it may be useful to take a 
#' look at how this method is defined for your particular model.
#' 
#' Note that the objective function is only useful when using a non-analytic 
#' approach to estimation, as the one used in this package.
#' 
#' @param model Instance of the \code{\link[discounting]{model-class}}, 
#' defining the model to evaluate the objective function for.
#' @param data Instance of the \code{\link[discounting]{dataset-class}}
#' containing the data to fit the model to.
#' @param parameters Numeric vector containing the parameters of the model to 
#' compute the \eqn{SSE} for.
#' @param dynamics Character denoting the structure of the dynamical matrices.
#' Can either be \code{"anisotropic"} (completely free), \code{"symmetric"}
#' (symmetric around the diagonal), and \code{"isotropic"} (diagonal). Note that
#' this influences different parameters for different models, namely 
#' \eqn{\Gamma} for the exponential discounting model, \eqn{N} and \eqn{K} for
#' the quasi-hyperbolic discounting model, and \eqn{\Gamma} and \eqn{N} for the
#' double-exponential discounting model. Defaults to \code{"isotropic"}.
#' @param na.rm Logical denoting whether to remove NAs in the calculation of the 
#' sum squared error. Defaults to \code{TRUE}.
#' @param ... Additional arguments passed on to the methods.
#' 
#' @return The sum of squared error or \eqn{SSE}, quantifying misfit of the model
#' to the data.
#' 
#' @examples
#' # Simulate data to use for this example
#' data <- simulate(
#'   quasi_hyperbolic(
#'     parameters = list(
#'       "alpha" = 1, 
#'       "beta" = as.matrix(2),
#'       "nu" = as.matrix(0.75),
#'       "kappa" = as.matrix(0.5)
#'     ),
#'     covariance = as.matrix(1)
#'   ),
#'   X = rnorm(100)
#' )
#' 
#' # Evaluate the objective function for an exponential model with a particular
#' # set of parameters
#' objective_function(
#'   exponential(),
#'   data,
#'   c(1, 2, 0.75)
#' )
#' 
#' # Evaluate the objective function when using exactly the model and the 
#' # parameters that generated the data
#' objective_function(
#'   quasi_hyperbolic(),
#'   data,
#'   c(1, 2, 0.75, 0.5)
#' )
#' 
#' @rdname objective_function
#' 
#' @concept estimation
#' 
#' @export 
setGeneric(
    "objective_function",
    function(model, data, parameters, ...) standardGeneric("objective_function") 
)

#' @rdname objective_function
#' @export 
setMethod(
    "objective_function",
    c("model", "dataset"),
    function(model, 
             data,
             parameters,
             dynamics = "isotropic",
             na.rm = TRUE) {

        # Check whether the parameters are inside the bounds. If not, return a 
        # penalty
        bounds <- get_bounds(
            model,
            dynamics = dynamics,
            parameters_only = TRUE
        )

        if(any(parameters < bounds$lower | parameters > bounds$upper)) {
            return(Inf)
        }
        
        # Put the parameters inside the model format
        model <- fill(
            model, 
            parameters, 
            dynamics = dynamics, 
            parameters_only = TRUE
        )

        # Use the model to predict what the data should look like according to 
        # the model
        prediction <- predict(model, data)

        # Compare model predictions to the data
        residuals <- data@Y - prediction@Y 

        # Compute the sum squared error and return
        SSE <- sum(residuals^2, na.rm = na.rm)

        return(SSE)
    }
)


#' Fit a model to data
#' 
#' This method enables the user to fit a model (defined in \code{model}) on a
#' particular dataset (defined in \code{data}). The estimation procedure makes
#' use of numerical optimization using either \code{\link[DEoptim]{DEoptim}} or
#' \code{\link[nloptr]{nloptr}}, as specified by the user. Estimation proceeds
#' through an optimization according to the output of the objective function 
#' of the provided model, as defined through 
#' \code{\link[discounting]{objective_function}}, thus using least-squares
#' as optimization standard.
#' 
#' @details 
#' Note that currently, least-squares estimation is assumed, meaning that the 
#' covariance matrix is left out of the objective function. If maximum-likelihood
#' were needed instead, then this function would need to change.
#' 
#' By default, the \code{fit} function performs optimizations through the 
#' \code{optim} function in R, alternatively allowing users to make use of the
#' \code{DEoptim} or \code{nloptr} packages instead. For more difficult models,
#' however, it may be useful to have greater control over the optimization 
#' procedure, for example by specifying your own initial conditions, by using 
#' a combination of different optimization algorithms at once, or by using 
#' another library not provided through this package. 
#' 
#' In these cases, one can provide a function to the argument \code{optimizer}
#' instead of a string. This function should at least take in 3 argument: A
#' function representing the objective function, a lower bound for the 
#' parameters, and an upper bound for these same parameters (cf. \code{optim}, 
#' \code{DEoptim}, and \code{nloptr}). This function can furthermore take in 
#' additional argument, for example specifying the maximal number of iterations
#' or controlling other aspects of the estimation routine. These can be specified
#' in the \code{fit} function through the optional arguments \code{...}.
#' 
#' The custom optimization function should, minimally, output a named list with
#' slots \code{"parameters"} and \code{"objective"}, containing the final
#' result of the parameter estimation and the value of the objective function
#' for this final parameter set respectively. These will then be used by the
#' \code{fit} function as final results of the optimization procedure.
#'
#' Initial conditions can be provided through the arguments \code{initial},
#' \code{n_initial}, \code{sd}, and \code{adjust}. These result in a matrix of
#' initial conditions with one row per initial condition, which is used 
#' differently depending on the optimizer. For \code{"DEoptim"}, the matrix is 
#' used as the initial population (\code{initialpop} in
#' \code{\link[DEoptim]{DEoptim.control}}), unless an initial population was 
#' provided by the user in \code{...}. If the population size \code{NP} was 
#' provided as well, it takes precedence over \code{n_initial} (see 
#' \code{n_initial}). If more initial conditions are generated than requested 
#' (e.g., by a user-specified function in \code{initial}), only the first 
#' ones are retained.
#' For \code{"nloptr"} and \code{"optim"}, only the initial condition with the 
#' lowest value of the objective function is used as the starting point of the
#' optimization. For a custom optimizer, the initial conditions are passed on 
#' through the argument \code{initial}, but only if the custom function has an 
#' argument with this name. Otherwise, the initial conditions are not passed 
#' on. The same precedence of \code{NP} as for \code{"DEoptim"} applies. 
#' Whenever \code{n_initial = 1}, a single initial condition (a vector) is used
#' for all optimizers, in which case \code{"DEoptim"} ignores it.
#'
#' @param model Instance of the \code{\link[discounting]{model-class}}, 
#' defining the model to evaluate the objective function for.
#' @param data Instance of the \code{\link[discounting]{dataset-class}}
#' containing the data to fit the model to.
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
#' @param optimizer Character denoting the optimizer to use for the estimation.
#' Can either be \code{"DEoptim"} for the differential evolution algorithm in 
#' \code{\link[DEoptim]{DEoptim}}, \code{"nloptr"} for the library implemented
#' in \code{\link[nloptr]{nloptr}}, or \code{"optim"} for the default 
#' optimization library in R. Defaults to \code{"optim"}. Alternatively, 
#' \code{optimizer} can also be a custom function that defines the estimation 
#' routine. To see what this function should look like, we refer the interested
#' reader to the details.
#' @param lower,upper Numeric vector containing lower and upper bounds for the 
#' parameters in the estimation routine. Uses the same defaults as 
#' \code{\link[discounting]{get_bounds}}.
#' @param method Character denoting the method to be used for estimation. Ignored
#' if \code{optimizer} is not \code{"optim"}, in which case the native arguments
#' of the other optimization packages can be used.
#' @param na.rm Logical denoting whether to remove NAs in the calculation of the
#' sum squared error. Defaults to \code{TRUE}.
#' @param initial Specification of the initial conditions of the optimization.
#' Can be one of three things. First, \code{NULL} (default), in which case the
#' optimizer generates its own initial conditions (a random draw within the
#' bounds for \code{"nloptr"} and \code{"optim"}, the default initial population
#' of \code{"DEoptim"}, or whatever a custom optimizer does). Second, a
#' character vector containing \code{"varx"} and/or \code{"hannan_rissanen"},
#' in which case the initial conditions are derived from
#' \code{\link[discounting]{initial_condition}} using the provided method(s).
#' Methods that fail (e.g., due to too many missing values) are dropped, and 
#' if all of them fail, a warning is given and the optimizer's own initial 
#' conditions are used instead. For each of the \code{m} remaining methods, 
#' \code{ceiling(n_initial / m)} initial conditions are generated: The 
#' deterministic estimate is used as the first one and the remaining ones are 
#' drawn around it through \code{\link[discounting]{rbounded}}. Afterwards, 
#' only the first \code{n_initial} initial conditions are retained. Third, a 
#' function that generates the initial conditions itself. 
#' This function is called with the arguments \code{n} (\code{n_initial}), 
#' \code{model}, \code{data}, \code{lower} and \code{upper} (the bounds of 
#' the parameters, with one value per parameter, as used in the optimization),
#' and \code{dynamics}. It is therefore advised to include \code{...} in the 
#' definition of this function, so that arguments that are not needed can be
#' ignored. The function should return a matrix with one row per initial 
#' condition and one column per parameter, or a vector in case of a single 
#' initial condition. Note that the output of this function is used as is: It 
#' is the responsibility of the user to ensure that the initial conditions 
#' fall within the bounds of the parameters. See Details for how the initial
#' conditions are used by the different optimizers.
#' @param n_initial Integer denoting the number of initial conditions to
#' generate when \code{initial} is not \code{NULL}. Defaults to \code{NULL}, in
#' which case the argument \code{NP} in \code{...} is used if provided. 
#' Otherwise, a warning is given and a single initial condition is used. If 
#' both \code{n_initial} and \code{NP} are provided, a warning is given and 
#' \code{NP} initial conditions are generated instead. Should be larger than 
#' \code{0}, otherwise an error is thrown.
#' @param sd Numeric denoting the standard deviation used by
#' \code{\link[discounting]{rbounded}} when drawing initial conditions around
#' the estimates of \code{\link[discounting]{initial_condition}}. Only used
#' when \code{initial} is a character vector. Defaults to \code{0.25}.
#' @param adjust Logical denoting whether \code{\link[discounting]{rbounded}} 
#' should adjust the estimates of \code{\link[discounting]{initial_condition}}
#' when drawing initial conditions around them, ensuring variation in the 
#' initial conditions even when estimates lie on the bounds. Only used when 
#' \code{initial} is a character vector. Defaults to \code{FALSE}.
#' @param lags Integer denoting the number of lags of the long \eqn{VARX} used
#' in the first step of the Hannan-Rissanen method, passed on to 
#' \code{\link[discounting]{initial_condition}}. Only used when \code{initial}
#' is a character vector. Defaults to \code{10}.
#' @param ... Arguments passed on to the control parameters of the optimizer,
#' either to \code{\link[DEoptim]{DEoptim.control}}, the \code{opts} 
#' argument of \code{\link[nloptr]{nloptr}}, the \code{control} list of the 
#' \code{\link[stats]{optim}} function, or to the additional arguments of your
#' own \code{optimizer} function (see Details).
#' 
#' @return An named list containing an instance of the 
#' \code{\link[discounting]{model-class}} with the estimated parameters 
#' (\code{"model"}), the results of the optimization procedure (\code{"fit"}), 
#' the value of the objective after ending the optimization procedure 
#' (\code{"objective"}), the residuals of the model (\code{"residuals"}), and a 
#' named vector containing the values of the estimated parameters linked to a 
#' character vector explaining their content (\code{"parameters"}). 
#' 
#' @examples
#' # Simulate data to use for this example
#' data <- simulate(
#'   quasi_hyperbolic(
#'     parameters = list(
#'       "alpha" = c(1, -1) ,
#'       "beta" = matrix(2, nrow = 2, ncol = 2),
#'       "nu" = diag(2) * 0.75,
#'       "kappa" = diag(2) * 0.5
#'     ),
#'     covariance = matrix(c(1, 0.25, 0.25, 1), nrow = 2, ncol = 2)
#'   ),
#'   X = matrix(rnorm(200), nrow = 100, ncol = 2)
#' )
#' 
#' # Evaluate the objective function for an exponential model with a particular
#' # set of parameters
#' fit(
#'   exponential(d = 2, k = 2),
#'   data,
#'   dynamics = "isotropic",
#'   covariance = "isotropic",
#'   optimizer = "DEoptim",
#'   itermax = 50,
#'   trace = FALSE
#' )
#' 
#' @rdname fit
#' 
#' @concept estimation
#' 
#' @export 
setGeneric(
    "fit",
    function(model, data, ...) standardGeneric("fit") 
)

#' @rdname fit
#' @export  
setMethod(
    "fit",
    c("model", "dataset"),
    function(model, 
             data, 
             dynamics = "isotropic",
             covariance = "symmetric",
             optimizer = "optim",
             lower = NULL, 
             upper = NULL,
             method = "Nelder-Mead",
             na.rm = TRUE,
             initial = NULL,
             n_initial = NULL,
             sd = 0.25,
             adjust = FALSE,
             lags = 10,
             ...) {

        # Extract the bounds of the model to be optimized
        bounds <- get_bounds(
            model,
            dynamics = dynamics,
            lower = lower,
            upper = upper
        )

        # Prepare the objective function for the optimization
        obj <- function(x) objective_function(
            model,
            data,
            x,
            dynamics = dynamics,
            na.rm = na.rm
        )

        # Capture the additional arguments, as these may need to be changed
        # in accordance with the initial conditions (e.g., NP for DEoptim)
        dots <- list(...)

        # If requested, generate initial conditions for the estimation. If none
        # are requested, the defaults of the optimizers will be used instead. 
        inx <- NULL
        if(!is.null(initial)) {
            # If no number is provided, check whether the optimizer may be 
            # population-based. Checked against the presence of the NP argument
            # in the unlisted arguments. Otherwise, keeps it at 1.
            if(is.null(n_initial)) {
                if(!is.null(dots$NP) && !is.na(dots$NP)) {
                    n_initial <- dots$NP
                } else {
                    warning("Argument `n_initial` is empty. Resuming with 1 initial condition.")

                    n_initial <- 1
                }

            } else if(n_initial <= 0) {
                stop("The argument `n_initial` is set equal to or lower than 0.")

            } else if(!is.null(dots$NP)) {
                warning("Both `n_initial` and `NP` are defined. Generating `NP` initial conditions.")

                n_initial <- dots$NP
            }

            # Check whether `initial` is a function or a method. 
            if(is.function(initial)) {
                # In case of a function, we just execute it and take the output
                # as the initial condition.
                inx <- initial(
                    n = n_initial,
                    model = model,
                    data = data,
                    lower = bounds$lower,
                    upper = bounds$upper,
                    dynamics = dynamics
                )

                # A vector is interpreted as a single initial condition
                if(!is.matrix(inx)) {
                    inx <- matrix(inx, nrow = 1)
                }

            } else if(is.character(initial)) {
                # Check whether the requested methods are known
                if(!all(initial %in% c("varx", "hannan_rissanen"))) {
                    stop("Method for the creation of an initial condition not recognized.")
                }

                # If a character, we use the package-internal initial-condition
                # functions to determine the initial condition. Loop over all 
                # requested methods and retain those that worked (e.g., a method
                # may fail due to too many missing values). Warnings are 
                # suppressed, as a failed method is dealt with below.
                inx <- lapply(
                    initial, 
                    function(method) {
                        inx <- initial_condition(
                            model, 
                            data, 
                            method = method, 
                            dynamics = dynamics,
                            lower = lower,
                            upper = upper, 
                            lags = lags
                        ) |> 
                            suppressWarnings()

                        if(any(is.na(inx))) {
                            inx <- rep(NA, length(inx))
                        }

                        return(inx)
                    }
                )
                inx <- do.call("rbind", inx) 

                # Check whether the initial conditions remain. If not, then we 
                # need to continue without any
                idx <- !is.na(inx[, 1])
                inx <- inx[idx, , drop = FALSE]
                
                if(nrow(inx) == 0) {
                    inx <- NULL

                } else {
                    # Check whether multiple initial conditions are requested and 
                    # generate them if they are, dividing them across the methods
                    # that worked. Per method, the deterministic estimate is always
                    # the first one, while the others are generated using the 
                    # `rbounded` function.
                    n_method <- ceiling(n_initial / nrow(inx))
                    if(n_method > 1) {
                        inx <- lapply(
                            seq_len(nrow(inx)), 
                            function(i) {
                                Inx <- rbounded(
                                    n_method, 
                                    inx[i, ], 
                                    bounds$lower, 
                                    bounds$upper, 
                                    sd = sd, 
                                    adjust = adjust
                                )
                                Inx[1, ] <- inx[i, ]

                                return(Inx)
                            }
                        )
                        inx <- do.call("rbind", inx)
                    }
                }                

                # If none of the methods worked, we use the defaults of the 
                # optimizer instead
                if(is.null(inx)) {
                    warning(
                        "No valid initial conditions could be generated. ",
                        "Using the default initial conditions of the optimizer instead."
                    )
                }

            } else {
                stop("Method for the creation of an initial condition not recognized.")
            }

            if(!is.null(inx)) {
                # Whenever only a single initial condition is needed but multiple
                # have been generated, we select only the initial condition for 
                # which the objective function is minimized. This is also the 
                # case for optimizers that can only take in a single initial
                # condition (nloptr and optim).
                single <- (n_initial == 1) || 
                    (is.character(optimizer) && optimizer %in% c("nloptr", "optim"))

                if(single) {
                    sse <- sapply(
                        seq_len(nrow(inx)), 
                        function(i) obj(inx[i, ])
                    )
                    inx <- inx[which.min(sse)[1], ] |> 
                        as.numeric()

                } else {
                    # Otherwise, only retain the requested number of initial 
                    # conditions
                    inx <- inx[seq_len(min(n_initial, nrow(inx))), , drop = FALSE]
                }
            }
        }

        # Population-based optimizers (DEoptim and custom ones) require the 
        # population size NP to correspond to the number of initial conditions
        if(is.matrix(inx) && !is.null(dots$NP) && !is.na(dots$NP) && (dots$NP != nrow(inx))) {
            warning(
                "Population size NP (", dots$NP, ") does not match the ",
                "number of initial conditions (", nrow(inx), "). Using ", 
                dots$NP, " instead."
            )

            inx <- inx[1:dots$NP, , drop = FALSE]
        }

        # Perform the estimation procedure according to the optimizer chosen
        # by the user
        if(!is.character(optimizer) & is.function(optimizer)) {
            # Pass on the initial conditions if the custom optimizer allows 
            # for them
            if(!is.null(inx) && "initial" %in% names(formals(optimizer))) {
                dots$initial <- inx
            }

            # Run the custom optimization
            result <- do.call(
                optimizer,
                c(
                    list(
                        obj,
                        lower = bounds$lower,
                        upper = bounds$upper
                    ),
                    dots
                )
            )

            # Extract those things we need
            parameters <- result$parameters 
            objective <- result$objective
        
        } else if(optimizer == "DEoptim") {
            # Check whether DEoptim is installed
            if(!require("DEoptim", quietly = TRUE)) {
                stop("The package \"DEoptim\" is required for the estimation but not installed.")
            }

            # Use the initial conditions as the initial population, unless the
            # user provided one through the control arguments. A single 
            # initial condition is not used, as DEoptim requires a population.
            if(is.matrix(inx) && is.null(dots$initialpop)) {
                dots$initialpop <- inx
            }

            # Run the optimization
            result <- DEoptim::DEoptim(
                obj,
                lower = bounds$lower,
                upper = bounds$upper,
                control = do.call(DEoptim::DEoptim.control, dots)
            )

            # Extract those things we definitely need
            parameters <- result$optim$bestmem
            objective <- result$optim$bestval

        } else if(optimizer == "nloptr") {
            # Check whether DEoptim is installed
            if(!require("nloptr", quietly = TRUE)) {
                stop("The package \"nloptr\" is required for the estimation but not installed.")
            }

            # Define the initial condition: Either the best of the provided 
            # initial conditions or a random draw within the bounds
            if(!is.null(inx)) {
                x0 <- inx
            } else {
                x0 <- runif(
                    length(bounds$lower),
                    min = bounds$lower, 
                    max = bounds$upper
                )
            }

            # Run the optimization
            result <- nloptr::nloptr(
                x0, 
                eval_f = obj,
                lb = bounds$lower,
                ub = bounds$upper,
                opts = list(
                    ...
                )
            )

            # Extract those things we definitely need
            parameters <- result$solution
            objective <- result$objective

        } else if(optimizer == "optim") {
            # Define the initial condition: Either the best of the provided 
            # initial conditions or a random draw within the bounds
            if(!is.null(inx)) {
                x0 <- inx
            } else {
                x0 <- runif(
                    length(bounds$lower),
                    min = bounds$lower, 
                    max = bounds$upper
                )
            }

            # Change the upper and lower bounds if necessary: Only L-BFGS-B 
            # allows for bounded estimation in optim. Change back to the 
            # defaults in this case
            if(method != "L-BFGS-B") {
                bounds$lower <- -Inf
                bounds$upper <- Inf
            }

            # Run the optimization
            result <- stats::optim(
                x0, 
                fn = obj,
                method = method,
                lower = bounds$lower,
                upper = bounds$upper,
                control = list(
                    ...
                )
            )

            # Extract those things we definitely need
            parameters <- result$par
            objective <- result$value

        } else {
            stop("Optimizer is not recognized. Please use \"DEoptim\", \"nloptr\", or \"optim\".")
        }

        # Add the parameters to the model that was estimated
        model <- fill(
            model,
            parameters,
            dynamics = dynamics,
            parameters_only = TRUE
        )

        # Estimate the covariance matrix according to the structure of the 
        # model
        residuals <- data@Y - predict(model, data)@Y
        non_missing_residuals <- residuals[!is.na(rowSums(residuals)), , drop = FALSE]

        if(covariance == "symmetric") {
            v <- cov(non_missing_residuals)

            model@covariance <- as.matrix(v)
            parameters <- c(parameters, v[lower.tri(v, diag = TRUE)])

        } else if(covariance == "isotropic") {
            if(is.matrix(non_missing_residuals)) {
                v <- sapply(
                    seq_len(ncol(non_missing_residuals)),
                    \(i) var(non_missing_residuals[, i])
                )
            } else {
                v <- var(non_missing_residuals)
            }

            diag(model@covariance) <- v
            parameters <- c(parameters, v)
        }

        # Define the number of parameters of the model and adjust accordingly
        model@n <- count_parameters(
            model,
            dynamics = dynamics,
            covariance = covariance,
            parameters_only = FALSE
        )

        # Add context to the vector of parameters of the model.
        names(parameters) <- parameter_names(
            model,
            dynamics = dynamics,
            covariance = covariance,
            parameters_only = FALSE
        )

        # Join everything together in a named list and return
        fitobj <- list(
            "model" = model,
            "fit" = result,
            "objective" = objective,
            "residuals" = residuals,
            "parameters" = parameters
        )

        return(fitobj)
    }
)

#' @param deterministic_fit Logical denoting whether to estimate the parameters 
#' of the distributed lag model through the analytic least-squares solution 
#' (\code{TRUE}) or through the numerical optimization used for the other 
#' models (\code{FALSE}). Only used for the 
#' \code{\link[discounting]{distributed_lag-class}}. When \code{TRUE}, the 
#' arguments \code{dynamics}, \code{optimizer}, \code{lower}, \code{upper}, 
#' \code{method}, and \code{...} are ignored, as no numerical optimization 
#' (and therefore no bounds) is involved. Defaults to the value of the option
#' \code{"discounting.deterministic_fit"}, or \code{FALSE} if this option is not
#' set. Setting \code{options(discounting.deterministic_fit = TRUE)} therefore 
#' makes all fits of the distributed lag model analytic, including those 
#' performed inside of other functions (e.g., \code{\link[discounting]{recovery}}),
#' while the other models remain estimated through numerical optimization.
#' 
#' @rdname fit
#' @export  
setMethod(
    "fit",
    c("distributed_lag", "dataset"),
    function(model, 
             data, 
             deterministic_fit = getOption("discounting.deterministic_fit", FALSE),
             dynamics = "isotropic",
             covariance = "symmetric",
             optimizer = "optim",
             lower = NULL, 
             upper = NULL,
             method = "Nelder-Mead",
             na.rm = TRUE,
             ...) {

        # If no deterministic fit is requested, default to the numerical 
        # optimization defined for all models
        if(!deterministic_fit) {
            return(
                callNextMethod(
                    model, 
                    data, 
                    dynamics = dynamics,
                    covariance = covariance,
                    optimizer = optimizer,
                    lower = lower,
                    upper = upper,
                    method = method,
                    na.rm = na.rm,
                    ...
                )
            )
        }

        # Extract the dimensionalities of the model
        d <- model@d
        k <- model@k
        lag <- model@lag

        # Extract the data and check whether these are consistent with the 
        # model
        X <- data@X
        Y <- data@Y

        if(ncol(X) != k) {
            stop("Number of independent variables in the data does not match k of the model.")
        }

        if(ncol(Y) != d) {
            stop("Number of dependent variables in the data does not match d of the model.")
        }

        # Create the design matrix containing an intercept and the lagged 
        # values of the independent variables. This is done in the same way as
        # in `predict`: Values before the start of the data are assumed to be 
        # 0, and the history is reset whenever the independent variables 
        # contain an NA. The ordering of the columns follows the ordering of 
        # the columns in beta, namely B = [B_0, B_1, ..., B_lag].
        Z <- matrix(0, nrow = data@N, ncol = 1 + k * (lag + 1))
        H <- matrix(0, nrow = k, ncol = lag + 1)

        for(i in seq_len(data@N)) {
            if(any(is.na(X[i, ]))) {
                Z[i, ] <- NA
                H[] <- 0

                next
            }

            H <- cbind(X[i, ], H[, seq_len(lag), drop = FALSE])
            Z[i, ] <- c(1, as.numeric(H))
        }

        # Only use the complete cases for the estimation
        idx <- stats::complete.cases(Z, Y)
        if(sum(idx) < ncol(Z)) {
            stop("Not enough complete observations to estimate the parameters of the model.")
        }

        # Compute the analytic least-squares solution
        Z_c <- Z[idx, , drop = FALSE]
        Y_c <- Y[idx, , drop = FALSE]
        coefficients <- solve(t(Z_c) %*% Z_c) %*% t(Z_c) %*% Y_c
        
        # Put the estimated parameters in the model. Ordering of the parameters
        # follows the conventions of `fill` and `index`
        model@parameters[["alpha"]] <- as.numeric(coefficients[1, ])
        model@parameters[["beta"]] <- t(coefficients[-1, , drop = FALSE])

        parameters <- c(
            model@parameters[["alpha"]], 
            as.numeric(model@parameters[["beta"]])
        )

        # Compute the residuals and the objective function
        residuals <- Y - predict(model, data)@Y
        objective <- sum(residuals^2, na.rm = na.rm)

        # Estimate the covariance matrix according to the structure of the 
        # model
        non_missing_residuals <- residuals[!is.na(rowSums(residuals)), , drop = FALSE]

        if(covariance == "symmetric") {
            v <- cov(non_missing_residuals)

            model@covariance <- as.matrix(v)
            parameters <- c(parameters, v[lower.tri(v, diag = TRUE)])

        } else if(covariance == "isotropic") {
            v <- sapply(
                seq_len(ncol(non_missing_residuals)),
                \(i) var(non_missing_residuals[, i])
            )

            model@covariance[] <- 0
            diag(model@covariance) <- v
            parameters <- c(parameters, v)

        } else {
            stop(
                paste(
                    "Structure for covariance is not know.",
                    "Please use \"isotropic\" or \"symmetric\"."
                )
            )
        }

        # Define the number of parameters of the model and adjust accordingly
        model@n <- count_parameters(
            model,
            covariance = covariance,
            parameters_only = FALSE
        )

        # Add context to the vector of parameters of the model.
        names(parameters) <- parameter_names(
            model,
            covariance = covariance,
            parameters_only = FALSE
        )

        # Join everything together in a named list and return
        fitobj <- list(
            "model" = model,
            "fit" = coefficients,
            "objective" = objective,
            "residuals" = residuals,
            "parameters" = parameters
        )

        return(fitobj)
    }
)


#' Define an initial condition for the estimation procedure
#' 
#' This function defines starting values from which the estimation procedure can
#' be initialized, usually leading to a more robust and more speedy estimation.
#' 
#' @details 
#' For all discounting models, initial conditions are based on the autoregressive
#' representations of the models. Specifically, the exponential discounting model 
#' is a special case of the \eqn{VARMAX(1, 1, 0)}, the quasi-hyperbolic of the 
#' \eqn{VARMAX(1, 1, 1)}, and the double-exponential of the \eqn{VARMAX(2, 2, 1)}.
#' 
#' Parameters of each \eqn{VARMAX} are estimated through a closed-form least 
#' squares solution, using one of two methods (defined through the \code{methods}
#' argument. First, \code{"varx"} (default) uses the parameters of a corresponding 
#' \eqn{VARX} instead of a \eqn{VARMAX}. Second, \code{"hannan_rissanen"} uses 
#' the two-step procedure proposed by Hannan and Rissanen (1982) in which first 
#' a multi-lagged \eqn{VARX} is estimated and used to estimate the innovations 
#' \eqn{\bm{\epsilon}}, after which these residuals are included in the 
#' estimation of the more general \eqn{VARMAX}. The second procedure is a bit 
#' more involved but may lead to more accurate parameter estimates to-be-used as 
#' initial conditions in the estimation procedure.
#' 
#' From these estimates, parameters of the discounting models are then computed
#' according to their relationship to these models, as described in Vanhasbroeck
#' et al. (2024) and in the Supplementary Materials of the paper.
#' 
#' @param model Instance of the \code{\link[discounting]{model-class}}, 
#' defining the model to compute the starting values for.
#' @param data Instance of the \code{\link[discounting]{dataset-class}}
#' containing the data to fit the model to.
#' @param method Character denoting the least-squares solution to use. Either 
#' \code{"varx"} or \code{"hannan_rissanen"}. Defaults to \code{"varx"}.
#' @param dynamics Character denoting the structure of the dynamical matrices.
#' Can either be \code{"anisotropic"}, \code{"symmetric"}, or \code{"isotropic"}. 
#' Assuming you will use these initial conditions in the estimation procedure, 
#' this should have the same value as the one passed on to 
#' \code{\link[discounting]{fit}}. Defaults to \code{"isotropic"}.
#' @param lower,upper Numeric vector containing lower and upper bounds for the 
#' parameters. Uses the same defaults as \code{\link[discounting]{get_bounds}}.
#' @param lags Integer denoting the number of lags of the long \eqn{VARX}
#' in the first step of the \code{"hannan_rissanen"} method. Ignored when 
#' \code{method = "varx"}. Defaults to \code{10}.
#' @param ... Additional arguments passed on to the methods.
#' 
#' @return Numeric vector containing the starting values of the parameters, in
#' the same shape and order as the parameter vector used in the optimization of 
#' \code{\link[discounting]{fit}}.
#' 
#' @examples
#' # Create an exponential discounting model 
#' model <- exponential(
#'   parameters = list(
#'     "alpha" = 0.5, 
#'     "beta" = as.matrix(2),
#'     "gamma" = as.matrix(0.75)
#'   ),
#'   covariance = as.matrix(1)
#' )
#' 
#' # Simulate data from this model
#' data <- simulate(
#'   model,
#'   X = rnorm(200)
#' )
#' 
#' # Starting values based on the VARX solution
#' initial_condition(
#'   exponential(), 
#'   data
#' )
#' 
#' # Starting values based on the Hannan-Rissanen solution
#' initial_condition(
#'   exponential(), 
#'   data, 
#'   method = "hannan_rissanen"
#' )
#' 
#' @rdname initial_condition
#' 
#' @concept estimation
#' 
#' @export 
setGeneric(
    "initial_condition",
    function(model, data, ...) standardGeneric("initial_condition") 
)

#' @rdname initial_condition
#' 
#' @export 
setMethod(
    "initial_condition",
    c("exponential", "dataset"),
    function(model, 
             data,
             method = "varx",
             dynamics = "isotropic",
             lower = NULL,
             upper = NULL,
             lags = 10) {
        
        check <- check_initial_conditions(
            model, 
            data, 
            method = method, 
            dynamics = dynamics, 
            lower = lower, 
            upper = upper, 
            lags = lags
        )

        # Extract the dimensionalities
        d <- model@d
        k <- model@k

        # Extract the data and define the number of rows
        X <- data@X
        Y <- data@Y
        N <- nrow(Y)

        # Retrieve the bounds of the model parameters. Used to make estimates 
        # fall within their model-determined bounds
        bounds <- get_bounds(
            model,
            dynamics = dynamics,
            lower = lower,
            upper = upper,
            parameters_only = TRUE
        )

        # Define a fallback for the initial conditions, here NAs. Forces the 
        # researcher to define their own way of dealing with non-determined 
        # initial conditions.
        fallback <- rep(NA_real_, times = length(bounds$lower))
        
        
        
        # Analyis 1: Hannan-Rissanen.
        if(method == "hannan_rissanen") {
            # Define the lagged versions of the dependent variables Y and the 
            # predictor variables X to be used for the estimation of the long-run
            # VARX
            Y_lagged <- lapply(
                seq_len(lags), 
                function(t) rbind(
                    matrix(NA_real_, nrow = t, ncol = ncol(Y)), 
                    Y[seq_len(N - t), , drop = FALSE]
                )
            )
            X_lagged <- lapply(
                seq_len(lags), 
                function(t) rbind(
                    matrix(NA_real_, nrow = t, ncol = ncol(X)), 
                    X[seq_len(N - t), , drop = FALSE]
                )
            )

            # Bind these together in a big matrix Z that will serve as the 
            # predictor matrix in the least-squares estimation procedure
            Z <- cbind(
                1,
                do.call("cbind", Y_lagged),
                X,
                do.call("cbind", X_lagged)
            )

            # Delete NAs from this matrix Z, dealing with complete cases only
            idx <- stats::complete.cases(Z, Y)
            Z_c <- Z[idx, , drop = FALSE]

            # If there are too few datapoints left, throw a warning
            if(nrow(Z_c) <= ncol(Z_c)) {
                warning(
                    paste(
                        "Too few non-missing values to estimate the long-run VARX.",
                        "Returning NA."
                    )
                )

                return(fallback)
            }

            # Perform the actual estimation using the analytic result of the 
            # least-squares procedure. Check whether the system is sufficiently
            # defined. If not, throw a warning and return the fallback
            coefficients <- tryCatch(
                solve(t(Z_c) %*% Z_c) %*% t(Z_c) %*% Y[idx, , drop = FALSE], 
                error = function(e) NA
            )

            # Yet another warning, this time looking at the values of the 
            # coefficients themselves
            if(any(is.na(coefficients))) {
                warning(
                    paste(
                        "The long VARX in the Hannan-Rissanen procedure is rank",
                        "deficient. Returning NA."
                    )
                )

                return(fallback)
            }

            # Define the innovations using the coefficients estimated in the 
            # first step
            E <- Y - Z %*% coefficients

            # With this, we're ready for step 2: Estimating the VARMAX(1, 1, 1)
            # for the exponential discounting model
            Z <- lapply(
                list(Y, E), 
                function(Z) rbind(
                    matrix(NA_real_, nrow = 1, ncol = ncol(Z)), 
                    Z[seq_len(N - 1), , drop = FALSE]
                )
            )
            Z <- cbind(1, Z[[1]], X, Z[[2]])

            # Only consider complete cases again and reperform the estimation 
            # procedure
            idx <- stats::complete.cases(Z, Y)
            Z <- Z[idx, , drop = FALSE]

            coefficients <- tryCatch(
                solve(t(Z) %*% Z) %*% t(Z) %*% Y[idx, , drop = FALSE], 
                error = function(e) NA
            )


        
        # Analysis 2: Using the VARX
        } else {
            # Define the lagged versions of the dependent variables Y and the 
            # predictor variables X to be used for the estimation of the long-run
            # VARX
            Y_lagged <- rbind(
                matrix(NA_real_, nrow = 1, ncol = ncol(Y)), 
                Y[seq_len(N - 1), , drop = FALSE]
            )

            # Bind these together in a big matrix Z that will serve as the 
            # predictor matrix in the least-squares estimation procedure
            Z <- cbind(
                1,
                Y_lagged,
                X
            )

            # Delete NAs from this matrix Z, dealing with complete cases only
            idx <- stats::complete.cases(Z, Y)
            Z_c <- Z[idx, , drop = FALSE]

            # If there are too few datapoints left, throw a warning
            if(nrow(Z_c) <= ncol(Z_c)) {
                warning(
                    paste(
                        "Too few non-missing values to estimate the long-run VARX.",
                        "Returning NA."
                    )
                )

                return(fallback)
            }

            # Perform the actual estimation using the analytic result of the 
            # least-squares procedure
            coefficients <- tryCatch(
                solve(t(Z_c) %*% Z_c) %*% t(Z_c) %*% Y[idx, , drop = FALSE], 
                error = function(e) NA
            )
        }

        # Check rank deficiency
        if(any(is.na(coefficients))) {
            warning("The estimation procedure is rank deficient. Returning NA.")

            return(fallback)
        }

        # Extract the parameters
        delta <- coefficients[1, ]
        theta <- coefficients[1 + 1:d, , drop = FALSE] |> 
            t()
        beta <- coefficients[1 + d + 1:k, , drop = FALSE] |> 
            t() |> 
            as.numeric()

        # Transform to the exponential discounting model, ignoring the (potentially)
        # estimated value of the moving-average component
        alpha <- (solve(diag(d) - theta) %*% delta) |> 
            as.numeric()

        if(dynamics == "isotropic") {
            gamma <- diag(theta) |> 
                as.numeric()

        } else if(dynamics == "symmetric") {
            gamma <- (theta + t(theta)) / 2
            gamma <- gamma[lower.tri(gamma, diag = TRUE)]

        } else {
            gamma <- theta |> 
                as.numeric()

        }

        # Combine everything in the vector to be used in the optimization and
        # make them fall within the bounds to ensure a good estimation
        parameters <- c(alpha, beta, gamma)
        parameters <- pmax(parameters, bounds$lower) |> 
            pmin(bounds$upper)

        return(parameters)
    }
)

#' @rdname initial_condition
#' 
#' @export 
setMethod(
    "initial_condition",
    c("quasi_hyperbolic", "dataset"),
    function(model, 
             data,
             method = "varx",
             dynamics = "isotropic",
             lower = NULL,
             upper = NULL,
             lags = 10) {
        
        check <- check_initial_conditions(
            model, 
            data, 
            method = method, 
            dynamics = dynamics, 
            lower = lower, 
            upper = upper, 
            lags = lags
        )

        # Extract the dimensionalities
        d <- model@d
        k <- model@k

        # Extract the data and define the number of rows
        X <- data@X
        Y <- data@Y
        N <- nrow(Y)

        # Retrieve the bounds of the model parameters. Used to make estimates 
        # fall within their model-determined bounds
        bounds <- get_bounds(
            model,
            dynamics = dynamics,
            lower = lower,
            upper = upper,
            parameters_only = TRUE
        )

        # Define a fallback for the initial conditions, here NAs. Forces the 
        # researcher to define their own way of dealing with non-determined 
        # initial conditions.
        fallback <- rep(NA_real_, times = length(bounds$lower))
        
        
        
        # Analyis 1: Hannan-Rissanen.
        if(method == "hannan_rissanen") {
            # Define the lagged versions of the dependent variables Y and the 
            # predictor variables X to be used for the estimation of the long-run
            # VARX
            Y_lagged <- lapply(
                seq_len(lags), 
                function(t) rbind(
                    matrix(NA_real_, nrow = t, ncol = ncol(Y)), 
                    Y[seq_len(N - t), , drop = FALSE]
                )
            )
            X_lagged <- lapply(
                seq_len(lags), 
                function(t) rbind(
                    matrix(NA_real_, nrow = t, ncol = ncol(X)), 
                    X[seq_len(N - t), , drop = FALSE]
                )
            )

            # Bind these together in a big matrix Z that will serve as the 
            # predictor matrix in the least-squares estimation procedure
            Z <- cbind(
                1,
                do.call("cbind", Y_lagged),
                X,
                do.call("cbind", X_lagged)
            )

            # Delete NAs from this matrix Z, dealing with complete cases only
            idx <- stats::complete.cases(Z, Y)
            Z_c <- Z[idx, , drop = FALSE]

            # If there are too few datapoints left, throw a warning
            if(nrow(Z_c) <= ncol(Z_c)) {
                warning(
                    paste(
                        "Too few non-missing values to estimate the long-run VARX.",
                        "Returning NA."
                    )
                )

                return(fallback)
            }

            # Perform the actual estimation using the analytic result of the 
            # least-squares procedure. Check whether the system is sufficiently
            # defined. If not, throw a warning and return the fallback
            coefficients <- tryCatch(
                solve(t(Z_c) %*% Z_c) %*% t(Z_c) %*% Y[idx, , drop = FALSE], 
                error = function(e) NA
            )

            # Yet another warning, this time looking at the values of the 
            # coefficients themselves
            if(any(is.na(coefficients))) {
                warning(
                    paste(
                        "The long VARX in the Hannan-Rissanen procedure is rank",
                        "deficient. Returning NA."
                    )
                )

                return(fallback)
            }

            # Define the innovations using the coefficients estimated in the 
            # first step, and lag them by one time point
            E <- Y - Z %*% coefficients
            
            # With this, we're ready for step 2: Estimating the VARMAX(1, 1, 1)
            # for the exponential discounting model
            Z <- lapply(
                list(Y, X, E), 
                function(Z) rbind(
                    matrix(NA_real_, nrow = 1, ncol = ncol(Z)), 
                    Z[seq_len(N - 1), , drop = FALSE]
                )
            )
            Z <- cbind(1, Z[[1]], X, Z[[2]], Z[[3]])

            # Only consider complete cases again and reperform the estimation 
            # procedure
            idx <- stats::complete.cases(Z, Y)
            Z_c <- Z[idx, , drop = FALSE]

            coefficients <- tryCatch(
                solve(t(Z_c) %*% Z_c) %*% t(Z_c) %*% Y[idx, , drop = FALSE], 
                error = function(e) NA
            )


        
        # Analysis 2: Using the VARX
        } else {
            # Define the lagged versions of the dependent variables Y and the 
            # predictor variables X to be used for the estimation of the long-run
            # VARX
            Y_lagged <- rbind(
                matrix(NA_real_, nrow = 1, ncol = ncol(Y)), 
                Y[seq_len(N - 1), , drop = FALSE]
            )
            X_lagged <- rbind(
                matrix(NA_real_, nrow = 1, ncol = ncol(X)), 
                X[seq_len(N - 1), , drop = FALSE]
            )
            
            # Bind the predictors together in a big matrix Z that will serve as
            # the predictor matrix in the least-squares estimation procedure
            Z <- cbind(
                1,
                Y_lagged,
                X,
                X_lagged
            )

            # Delete NAs from this matrix Z, dealing with complete cases only
            idx <- stats::complete.cases(Z, Y)
            Z_c <- Z[idx, , drop = FALSE]

            # If there are too few datapoints left, throw a warning
            if(nrow(Z_c) <= ncol(Z_c)) {
                warning(
                    paste(
                        "Too few non-missing values to estimate the VARX.",
                        "Returning NA."
                    )
                )

                return(fallback)
            }

            # Perform the actual estimation using the analytic result of the 
            # least-squares procedure
            coefficients <- tryCatch(
                solve(t(Z_c) %*% Z_c) %*% t(Z_c) %*% Y[idx, , drop = FALSE], 
                error = function(e) NA
            )
        }

        # Check rank deficiency
        if(any(is.na(coefficients))) {
            warning("The estimation procedure is rank deficient. Returning NA.")

            return(fallback)
        }

        # Extract the parameters of the VARX or VARMAX
        delta <- coefficients[1, ]
        theta <- coefficients[1 + 1:d, , drop = FALSE] |> 
            t()
        beta_0 <- coefficients[1 + d + seq_len(k), , drop = FALSE] |> 
            t()
        beta_1 <- coefficients[1 + d + k + seq_len(k), , drop = FALSE] |> 
            t()

        # Transform to the exponential discounting model, ignoring the (potentially)
        # estimated value of the moving-average component. For the different 
        # parameters, we use the following representations: 
        #   - alpha = (I - \Theta)^{-1} \delta
        #   - N = \Theta
        #   - B = \beta_0
        #   - K = N^{-1} \beta_1 B^{-1} + I
        #
        # The latter is derived from the identities shown in Vanhasbroeck et al.
        # (2024). Note that we can only derive all exact values for K when the 
        # predictors outnumber the dependent variables, so that k >= d. In 
        # other cases, we restrict kappa to be diagonal instead for purpose
        # of initial conditions.
        alpha <- (solve(diag(d) - theta) %*% delta) |> 
            as.numeric()
        beta <- as.numeric(beta_0)

        if(k >= d) {
            kappa <- solve(theta) %*% beta_1 %*% t(beta_0) %*% solve(beta_0 %*% t(beta_0))
            kappa <- kappa + diag(d)

        } else {
            kappa <- solve(theta) %*% beta_1
            kappa <- sapply(
                seq_len(d),
                function(i) {
                    norm <- sum(beta_0[i, ]^2)
                    if(norm == 0) {
                        return(1)
                    }

                    return(1 + sum(kappa[i, ] * beta_0[i, ]) / norm)
                }
            )

            kappa <- diag(kappa)
        }

        if(dynamics == "isotropic") {
            nu <- diag(theta) |> 
                as.numeric()
            kappa <- diag(kappa) |> 
                as.numeric()

        } else if(dynamics == "symmetric") {
            nu <- (theta + t(theta)) / 2
            nu <- nu[lower.tri(nu, diag = TRUE)]

            kappa <- (kappa + t(kappa)) / 2
            kappa <- kappa[lower.tri(kappa, diag = TRUE)]

        } else {
            nu <- theta |> 
                as.numeric()
            kappa <- kappa |> 
                as.numeric()

        }

        # Combine everything in the vector to be used in the optimization and
        # make them fall within the bounds to ensure a good estimation
        parameters <- c(alpha, beta, nu, kappa)
        parameters <- pmax(parameters, bounds$lower) |> 
            pmin(bounds$upper)

        return(parameters)
    }
)

#' @rdname initial_condition
#' 
#' @export 
setMethod(
    "initial_condition",
    c("double_exponential", "dataset"),
    function(model, 
             data,
             method = "varx",
             dynamics = "isotropic",
             lower = NULL,
             upper = NULL,
             lags = 10) {
        
        check <- check_initial_conditions(
            model, 
            data, 
            method = method, 
            dynamics = dynamics, 
            lower = lower, 
            upper = upper, 
            lags = lags
        )

        # Extract the dimensionalities
        d <- model@d
        k <- model@k

        # Extract the data and define the number of rows
        X <- data@X
        Y <- data@Y
        N <- nrow(Y)

        # Retrieve the bounds of the model parameters. Used to make estimates 
        # fall within their model-determined bounds
        bounds <- get_bounds(
            model,
            dynamics = dynamics,
            lower = lower,
            upper = upper,
            parameters_only = TRUE
        )

        # Define a fallback for the initial conditions, here NAs. Forces the 
        # researcher to define their own way of dealing with non-determined 
        # initial conditions.
        fallback <- rep(NA_real_, times = length(bounds$lower))
        
        
        
        # Analyis 1: Hannan-Rissanen.
        if(method == "hannan_rissanen") {
            # Define the lagged versions of the dependent variables Y and the 
            # predictor variables X to be used for the estimation of the long-run
            # VARX
            Y_lagged <- lapply(
                seq_len(lags), 
                function(t) rbind(
                    matrix(NA_real_, nrow = t, ncol = ncol(Y)), 
                    Y[seq_len(N - t), , drop = FALSE]
                )
            )
            X_lagged <- lapply(
                seq_len(lags), 
                function(t) rbind(
                    matrix(NA_real_, nrow = t, ncol = ncol(X)), 
                    X[seq_len(N - t), , drop = FALSE]
                )
            )

            # Bind these together in a big matrix Z that will serve as the 
            # predictor matrix in the least-squares estimation procedure
            Z <- cbind(
                1,
                do.call("cbind", Y_lagged),
                X,
                do.call("cbind", X_lagged)
            )

            # Delete NAs from this matrix Z, dealing with complete cases only
            idx <- stats::complete.cases(Z, Y)
            Z_c <- Z[idx, , drop = FALSE]

            # If there are too few datapoints left, throw a warning
            if(nrow(Z_c) <= ncol(Z_c)) {
                warning(
                    paste(
                        "Too few non-missing values to estimate the long-run VARX.",
                        "Returning NA."
                    )
                )

                return(fallback)
            }

            # Perform the actual estimation using the analytic result of the 
            # least-squares procedure. Check whether the system is sufficiently
            # defined. If not, throw a warning and return the fallback
            coefficients <- tryCatch(
                solve(t(Z_c) %*% Z_c) %*% t(Z_c) %*% Y[idx, , drop = FALSE], 
                error = function(e) NA
            )

            # Yet another warning, this time looking at the values of the 
            # coefficients themselves
            if(any(is.na(coefficients))) {
                warning(
                    paste(
                        "The long VARX in the Hannan-Rissanen procedure is rank",
                        "deficient. Returning NA."
                    )
                )

                return(fallback)
            }

            # Define the innovations using the coefficients estimated in the 
            # first step
            E <- Y - Z %*% coefficients
            
            # With this, we're ready for step 2: Estimating the VARMAX(2, 2, 1)
            # for the double-exponential discounting model, containing 2 lags 
            # in y, 2 lags in the moving average, and 1 lag in x (so x_t and 
            # x_{t - 1})
            Z_1 <- lapply(
                list(Y, X, E), 
                function(Z) rbind(
                    matrix(NA_real_, nrow = 1, ncol = ncol(Z)), 
                    Z[seq_len(N - 1), , drop = FALSE]
                )
            )
            Z_2 <- lapply(
                list(Y, E), 
                function(Z) rbind(
                    matrix(NA_real_, nrow = 2, ncol = ncol(Z)), 
                    Z[seq_len(N - 2), , drop = FALSE]
                )
            )
            Z <- cbind(1, Z_1[[1]], Z_2[[1]], X, Z_1[[2]], Z_1[[3]], Z_2[[2]])

            # Only consider complete cases again and reperform the estimation 
            # procedure
            idx <- stats::complete.cases(Z, Y)
            Z_c <- Z[idx, , drop = FALSE]

            # If there are too few datapoints left, throw a warning
            if(nrow(Z_c) <= ncol(Z_c)) {
                warning(
                    paste(
                        "Too few non-missing values to estimate the VARMAX.",
                        "Returning NA."
                    )
                )

                return(fallback)
            }

            coefficients <- tryCatch(
                solve(t(Z_c) %*% Z_c) %*% t(Z_c) %*% Y[idx, , drop = FALSE], 
                error = function(e) NA
            )


        
        # Analysis 2: Using the VARX
        } else {
            # Define the lagged versions of the dependent variables Y and the 
            # predictor variables X 
            Y_lagged <- lapply(
                1:2, 
                function(t) rbind(
                    matrix(NA_real_, nrow = t, ncol = ncol(Y)), 
                    Y[seq_len(N - t), , drop = FALSE]
                )
            )
            X_lagged <- rbind(
                matrix(NA_real_, nrow = 1, ncol = ncol(X)), 
                X[seq_len(N - 1), , drop = FALSE]
            )
            
            # Bind the predictors together in a big matrix Z that will serve as
            # the predictor matrix in the least-squares estimation procedure
            Z <- cbind(
                1,
                Y_lagged[[1]],
                Y_lagged[[2]],
                X,
                X_lagged
            )

            # Delete NAs from this matrix Z, dealing with complete cases only
            idx <- stats::complete.cases(Z, Y)
            Z_c <- Z[idx, , drop = FALSE]

            # If there are too few datapoints left, throw a warning
            if(nrow(Z_c) <= ncol(Z_c)) {
                warning(
                    paste(
                        "Too few non-missing values to estimate the VARX.",
                        "Returning NA."
                    )
                )

                return(fallback)
            }

            # Perform the actual estimation using the analytic result of the 
            # least-squares procedure
            coefficients <- tryCatch(
                solve(t(Z_c) %*% Z_c) %*% t(Z_c) %*% Y[idx, , drop = FALSE], 
                error = function(e) NA
            )
        }

        # Check rank deficiency
        if(any(is.na(coefficients))) {
            warning("The estimation procedure is rank deficient. Returning NA.")

            return(fallback)
        }

        # Extract the parameters of the VARX or VARMAX, each in the shape of the
        # model (rows are the dependent variables)
        delta <- coefficients[1, ]
        theta_1 <- coefficients[1 + 1:d, , drop = FALSE] |> 
            t()
        theta_2 <- coefficients[1 + d + 1:d, , drop = FALSE] |> 
            t()
        beta_0 <- coefficients[1 + 2 * d + 1:k, , drop = FALSE] |> 
            t()
        beta_1 <- coefficients[1 + 2 * d + k + 1:k, , drop = FALSE] |> 
            t()

        # Transform the parameters. Specifically, use the following mappings:
        #   - \alpha = (I - \Theta_1 - \Theta_2)^{-1} \delta
        #   - B = beta_0
        #   - \omega = (\Gamma + N)^{-1} (\Gamma B - B_1) (B_0 B_0^T)^{-1}
        #
        # For the recovery of \Gamma and N, we need to use a trick. Specifically,
        # we can rewrite the pair of equations 
        #   \Theta_1 = \Gamma + N 
        #   \Theta_2 = -\Gamma N
        #
        # To a quadratic for \Gamma, so that we have to solve 
        #   \Gamma^2 - \Gamma \Theta_1 - \Theta_2 = 0
        #
        # To do this, we have to perform the following steps: 
        #   1. Derive the eigenvectors for \Theta_1
        #   2. Transform \Theta_2 to the same basis by using -Q^{-1} \Theta_2 Q
        #   3. Take its diagonal elements
        #   4. Solve the quadratic per eigen-dimension
        #   5. Transform back to the real space
        #
        # In this computation, we discard complex values.
        alpha <- solve(diag(d) - theta_1 - theta_2) %*% delta 
        beta <- beta_0 

        # Step 1: Derive the eigenvectors and eigenvalues
        Q <- eigen(theta_1)
        L <- Q$values 
        Q <- Q$vectors 

        # Step 2 & 3: Transform \Theta_2 and get its diagonal elements
        th <- (- solve(Q) %*% theta_2 %*% Q) |> 
            diag()

        # Step 4: Solve the quadratic. First, we compute the discriminant in the 
        # eigenspace, apply the formula for. One discriminant per dimension of 
        # the model (d)
        D <- L^2 - 4 * th
        gamma <- (L - sqrt(as.complex(D))) / 2

        # Step 5: Transform back to the real space and derive N
        gamma <- Q %*% diag(gamma, nrow = d, ncol = d) %*% solve(Q)
        gamma <- Re(gamma)

        nu <- Re(theta_1 - gamma)

        # Derive omega through least squares estimation, reworking the equation
        # for beta_1, so that:
        #    B_1 = -(\omega N + (1 - \omega) \Gamma) B_0
        #
        # Calling Y = B_1 + \Gamma B_0 and X = - (N - \Gamma) B_0, then we can 
        # derive \omega for each independent variable k and each dimension d
        # using the least squares. We then use the mean to derive a single 
        # value across dimensions. If the system is computationally singular 
        # (e.g., because there is not difference between N and \Gamma, or because
        # the slopes are almost 0), then we use the default 0.5 as estimate for 
        # omega
        #
        # Least-squares is computed in a scalar-type of way, treating each entry
        # in each matrices Y and X as a separate observations defined by an 
        # unknown slope \omega.
        Y <- beta_1 + gamma %*% beta_0 
        X <- - (nu - gamma) %*% beta_0 

        omega <- tryCatch(
            sum(X * Y) / sum(X^2), 
            error = function(e) 0.5
        )

        # Restrict gamma and nu to the structure in `dynamics`
        Gamma <- gamma
        Nu <- nu
        if(dynamics == "isotropic") {
            gamma <- diag(gamma) |> 
                as.numeric()
            nu <- diag(nu) |> 
                as.numeric()

        } else if(dynamics == "symmetric") {
            gamma <- (gamma + t(gamma)) / 2
            gamma <- gamma[lower.tri(gamma, diag = TRUE)]

            nu <- (nu + t(nu)) / 2
            nu <- nu[lower.tri(nu, diag = TRUE)]

        } else {
            gamma <- gamma |> 
                as.numeric()
            nu <- nu |> 
                as.numeric()

        }

        # Ensure that gamma is the faster of the two processes, using the same
        # rule as in `fill`: If the mean of the eigenvalues of gamma is larger 
        # than that of nu, switch them around and adjust omega accordingly
        if(mean(Re(eigen(Gamma)$values)) > mean(Re(eigen(Nu)$values))) {
            gamma_old <- gamma
            gamma <- nu
            nu <- gamma_old

            omega <- 1 - omega
        }

        # Combine everything in the vector to be used in the optimization and
        # make them fall within the bounds to ensure a good estimation
        parameters <- c(
            as.numeric(alpha), 
            as.numeric(beta), 
            omega, 
            gamma, 
            nu
        )
        parameters <- pmax(parameters, bounds$lower) |> 
            pmin(bounds$upper)

        return(parameters)
    }
)

#' @rdname initial_condition
#' 
#' @export 
setMethod(
    "initial_condition",
    c("distributed_lag", "dataset"),
    function(model, 
             data,
             lower = NULL,
             upper = NULL, 
             ...) {
        
        # Use the deterministic fit of the distributed lag as the initial 
        # condition
        fitobj <- fit(
            model, 
            data, 
            deterministic_fit = TRUE,
            lower = lower, 
            upper = upper
        )

        # Extract the parameter values
        parameters <- fitobj$parameters 
        parameters <- parameters[!grepl("sigma", names(parameters), fixed = TRUE)] |> 
            `names<-` (NULL)

        # Ensure everything remains within bounds
        bounds <- get_bounds(
            model,
            dynamics = "isotropic",
            lower = lower,
            upper = upper,
            parameters_only = TRUE
        )

        parameters <- pmax(parameters, bounds$lower) |> 
            pmin(bounds$upper)

        return(parameters)
    }
)

#' Check initial conditions
#' 
#' Helper function that allows for checking some things prior to creating the 
#' initial conditions. These are shared across models and can therefore be used
#' for each of them.
#' 
#' @noRd
check_initial_conditions <- function(model, 
                                     data,
                                     method = "varx",
                                     dynamics = "isotropic",
                                     lower = NULL,
                                     upper = NULL,
                                     lags = 5) {

        # Check whether the method is known
        if(!(method %in% c("varx", "hannan_rissanen"))) {
            stop("Method is not recognized. Please use \"varx\" or \"hannan_rissanen\".")
        }

        # Check whether model and data correspond to each other
        if(ncol(data@Y) != model@d) {
            stop(
                "Number of dependent variables in the data does not match ",
                "the dimensionality \"d\" of the model"
            )
        }

        if(ncol(data@X) != model@k) {
            stop(
                "Number of independent variables in the data does not match ",
                "the number of predictors \"k\" of the model."
            )
        }
    
    return(NULL)
}