################################################################################
# INDICES

#' Index model parameters
#' 
#' Fill the model parameters with indices denoting which values to use for a 
#' particular model. 
#' 
#' @param model Instance of the \code{\link[discounting]{model-class}}
#' @param dynamics Character denoting the structure of the dynamical matrices.
#' Can either be \code{"anisotropic"} (completely free), \code{"symmetric"}
#' (symmetric around the diagonal), and \code{"isotropic"} (diagonal). Note that
#' this influences different parameters for different models, namely 
#' \eqn{\Gamma} for the exponential discounting model, \eqn{N} and \eqn{K} for
#' the quasi-hyperbolic discounting model, and \eqn{\Gamma} and \eqn{N} for the
#' double-exponential discounting model. Defaults to \code{"isotropic"}.
#' @param parameters_only Logical denoting whether to only fill the 
#' parameters in de \code{parameter} slot of the model (\code{TRUE}), or to 
#' fill the covariance matrix as well (\code{FALSE}). Defaults to \code{TRUE}.
#' @param full Logical denoting whether to provide the full matrices or 
#' whether a partial fill is sufficient. Makes the distinction between a 
#' symmetric matrix being lower-triangular or fully filled. Defaults to 
#' \code{TRUE} as for most purposes, you would want the complete matrix. An 
#' example of where this is \code{FALSE} can be found in 
#' \code{\link[discounting]{parameters}}. Note that if \code{full = FALSE} and 
#' \code{parameters_only = FALSE}, this will automatically let the 
#' \code{cholesky} argument become \code{TRUE}, ensuring only the 
#' lower-triangular of the covariance matrix is indexed (as required by 
#' \code{full}).
#' @param ... Additional arguments passed on to the methods.
#' @inheritParams index_covariance
#' 
#' @return Instance of the \code{\link[discounting]{model-class}} with the 
#' parameters being indexed 
#' 
#' @examples 
#' index(
#'   double_exponential(d = 2, k = 3),
#'   full = TRUE
#' )
#' 
#' index(
#'   double_exponential(d = 2, k = 3),
#'   full = FALSE
#' )
#' 
#' @rdname index
#' 
#' @concept utility
#' 
#' @export 
setGeneric(
    "index",
    function(model, ...) standardGeneric("index")
)

#' @rdname index
#' @export 
setMethod(
    "index",
    "exponential",
    function(model,
             dynamics = "isotropic",
             parameters_only = TRUE,
             full = TRUE, 
             cholesky = TRUE,
             ...) {
        
        # Get the dimensions of the model
        d <- model@d 
        k <- model@k

        # Extract the parameter list 
        params <- model@parameters

        # Once defined, we can start assigning values to the parameters of the 
        # model. When necessary, dispath on the structure of the parameters
        params[["alpha"]][] <- 1:d
        params[["beta"]][] <- (d + 1):(d + d * k)

        # Isotropic: Only requires d values on its diagonal. 
        params[["gamma"]][] <- 0
        if(dynamics == "isotropic") {
            diag(params[["gamma"]]) <- (d + d * k + 1):(d + d * k + d)
        
        # Symmetric: Requires d * (d + 1) / 2 values in the lower triangular 
        # region of its matrix, which is then mirrored on the upper triangular 
        # region of the matrix. Note that this mirrroring is only done when 
        # required through the full argument
        } else if(dynamics == "symmetric") {
            idx <- lower.tri(
                params[["gamma"]], 
                diag = TRUE
            )

            params[["gamma"]][idx] <- (d + d * k + 1):(d + d * k + d * (d + 1) / 2)

            if(full) {
                idx <- upper.tri(
                    params[["gamma"]], 
                    diag = FALSE
                )

                params[["gamma"]][idx] <- t(params[["gamma"]])[idx]
            }
            
        # Anisotropic: Requires d^2 values to be put in the matrix, as all 
        # individual parameters of the matrix are freely chosen or estimated
        } else if(dynamics == "anisotropic") {
            params[["gamma"]][] <- (d + d * k + 1):(d + d * k + d^2)
        }

        # If we need to full the covariance as well, then do so
        if(!parameters_only) {
            model@covariance[] <- 0
            model@covariance <- index_covariance(
                d,
                max(params[["gamma"]]) + 1,
                cholesky = !full | cholesky,
                ...
            )
        }

        # Assign the parameters to the model and return
        model@parameters <- params

        return(model)
    }
)

#' @rdname index
#' @export 
setMethod(
    "index",
    "quasi_hyperbolic",
    function(model,
             dynamics = "isotropic",
             parameters_only = TRUE,
             full = TRUE, 
             cholesky = TRUE,
             ...) {
        
        # Get the dimensions of the model
        d <- model@d 
        k <- model@k

        # Extract the parameter list 
        params <- model@parameters

        # Once defined, we can start assigning values to the parameters of the 
        # model. When necessary, dispath on the structure of the parameters
        params[["alpha"]][] <- 1:d
        params[["beta"]][] <- (d + 1):(d + d * k)

        # Isotropic: Only requires d values on the diagonal of its two dynamic
        # matrices. 
        params[["nu"]][] <- 0
        params[["kappa"]][] <- 0
        if(dynamics == "isotropic") {
            diag(params[["nu"]]) <- (d + d * k + 1):(d + d * k + d)
            diag(params[["kappa"]]) <- (d + d * k + d + 1):(d + d * k + 2 * d)
        
        # Symmetric: Requires d * (d + 1) / 2 values in the lower triangular 
        # region of its two dynamic matrices, afterwards mirroring the same 
        # values on the upper triangular region of the same matrices. Note that 
        # this mirrroring is only done when required through the full argument
        } else if(dynamics == "symmetric") {
            idx <- lower.tri(
                params[["nu"]], 
                diag = TRUE
            )

            params[["nu"]][idx] <- (d + d * k + 1):(d + d * k + d * (d + 1) / 2)
            params[["kappa"]][idx] <- (d + d * k + d * (d + 1) / 2 + 1):(d + d * k + 2 * d * (d + 1) / 2)

            if(full) {
                idx <- upper.tri(
                    params[["nu"]], 
                    diag = FALSE
                )

                params[["nu"]][idx] <- t(params[["nu"]])[idx]
                params[["kappa"]][idx] <- t(params[["kappa"]])[idx]
            }

        # Anisotropic: Requires d^2 values to be put in the matrices, as all 
        # individual parameters of the matrix are freely chosen or estimated
        } else if(dynamics == "anisotropic") {
            params[["nu"]][] <- (d + d * k + 1):(d + d * k + d^2)
            params[["kappa"]][] <- (d + d * k + d^2 + 1):(d + d * k + 2 * d^2)

        } 

        # If we need to full the covariance as well, then do so
        if(!parameters_only) {
            model@covariance[] <- 0
            model@covariance <- index_covariance(
                d,
                max(params[["kappa"]]) + 1,
                cholesky = !full | cholesky,
                ...
            )
        }

        # Assign the parameters to the model and return
        model@parameters <- params

        return(model)
    }
)

#' @rdname index
#' @export 
setMethod(
    "index",
    "double_exponential",
    function(model,
             dynamics = "isotropic",
             parameters_only = TRUE,
             full = TRUE, 
             cholesky = TRUE,
             ...) {
        
        # Get the dimensions of the model
        d <- model@d 
        k <- model@k

        # Extract the parameter list 
        params <- model@parameters

        # Once defined, we can start assigning values to the parameters of the 
        # model. When necessary, dispath on the structure of the parameters
        params[["alpha"]][] <- 1:d
        params[["beta"]][] <- (d + 1):(d + d * k)
        params[["omega"]][] <- d + d * k + 1

        # Isotropic: Only requires d values on the diagonal of its two dynamic
        # matrices. 
        params[["gamma"]][] <- 0
        params[["nu"]][] <- 0
        if(dynamics == "isotropic") {
            diag(params[["gamma"]]) <- (d + d * k + 2):(d + d * k + d + 1)
            diag(params[["nu"]]) <- (d + d * k + d + 2):(d + d * k + 2 * d + 1)
        
        # Symmetric: Requires d * (d + 1) / 2 values in the lower triangular 
        # region of its two dynamic matrices, afterwards mirroring the same 
        # values on the upper triangular region of the same matrices. Note that 
        # this mirrroring is only done when required through the full argument
        } else if(dynamics == "symmetric") {
            idx <- lower.tri(
                params[["gamma"]], 
                diag = TRUE
            )

            params[["gamma"]][idx] <- (d + d * k + 2):(d + d * k + d * (d + 1) / 2 + 1)
            params[["nu"]][idx] <- (d + d * k + d * (d + 1) / 2 + 2):(d + d * k + 2 * d * (d + 1) / 2 + 1)

            if(full) {
                idx <- upper.tri(
                    params[["gamma"]], 
                    diag = FALSE
                )

                params[["gamma"]][idx] <- t(params[["gamma"]])[idx]
                params[["nu"]][idx] <- t(params[["nu"]])[idx]
            }

        # Anisotropic: Requires d^2 values to be put in the matrices, as all 
        # individual parameters of the matrix are freely chosen or estimated
        } else if(dynamics == "anisotropic") {
            params[["gamma"]][] <- (d + d * k + 2):(d + d * k + d^2 + 1)
            params[["nu"]][] <- (d + d * k + d^2 + 2):(d + d * k + 2 * d^2 + 1)

        } 

        # If we need to full the covariance as well, then do so
        if(!parameters_only) {
            model@covariance[] <- 0
            model@covariance <- index_covariance(
                d,
                max(params[["nu"]]) + 1,
                cholesky = !full | cholesky,
                ...
            )
        }

        # Assign the parameters to the model and return
        model@parameters <- params

        return(model)
    }
)

#' @rdname index
#' @export
setMethod(
    "index",
    "distributed_lag",
    function(model,
             dynamics = "isotropic",
             parameters_only = TRUE,
             full = TRUE,
             cholesky = TRUE,
             ...) {

        # Get the dimensions of the model. Note that the distributed lag model
        # has no dynamical matrices, so that the argument `dynamics` is ignored
        d <- model@d
        k <- model@k
        lag <- model@lag

        # Extract the parameter list
        params <- model@parameters

        # Once defined, we can start assigning values to the parameters of the
        # model. Here, beta contains the slopes for all lags
        params[["alpha"]][] <- 1:d
        params[["beta"]][] <- (d + 1):(d + d * k * (lag + 1))

        # If we need to full the covariance as well, then do so
        if(!parameters_only) {
            model@covariance[] <- 0
            model@covariance <- index_covariance(
                d,
                max(params[["beta"]]) + 1,
                cholesky = !full | cholesky,
                ...
            )
        }

        # Assign the parameters to the model and return
        model@parameters <- params

        return(model)
    }
)

#' Index the covariance matrix
#' 
#' @param d Integer denoting the dimensionality of the model.
#' @param start Integer denoting the index at which to start the indexing of 
#' the covariance matrix, so that it is the first value of the index.
#' @param covariance Character denoting the structure of the covariance matrix.
#' Can either be \code{"symmetric"} (symmetric around the diagonal) or 
#' \code{"isotropic"} (diagonal). Defaults to \code{"symmetric"}.
#' @param cholesky Logical denoting whether the idea is to use the Cholesky 
#' decomposition to create the values of the covariance matrix. In this case, 
#' the indices should only span the lower-triangular of the matrix. Defaults 
#' to \code{TRUE}.
#' 
#' @return Indexed covariance matrix.
#' 
#' @examples 
#' index_covariance(
#'   2,
#'   6,
#'   covariance = "symmetric",
#'   cholesky = FALSE
#' )
#' 
#' index_covariance(
#'   2,
#'   6,
#'   covariance = "isotropic",
#'   cholesky = FALSE
#' )
#' 
#' @rdname index_covariance
#' 
#' @concept utility
#' 
#' @export 
index_covariance <- function(d, 
                             start,
                             covariance = "symmetric",
                             cholesky = TRUE) {

    # Create a placeholder for the covariance matrix of the correct 
    # dimensionality
    result <- matrix(
        0, 
        nrow = d, 
        ncol = d
    )

    # Symmetric: If the covariance matrix is symmetric, then we need to index 
    # the lower-triangular at minimum, and otherwise mirror if `cholesky`is 
    # `TRUE`.
    if(covariance == "symmetric") {
        idx <- lower.tri(
            result, 
            diag = TRUE
        )

        result[idx] <- start:(start + d * (d + 1) / 2 - 1)

        # If the Cholesky decomposition is not used, then we have to mirror the 
        # lower-triangular indices into the upper-triangular region of the matrix
        if(!cholesky) {
            idx <- upper.tri(
                result, 
                diag = FALSE
            )

            result[idx] <- t(result)[idx]
        }

    # Isotropic: Indices are only added on the diagonal of the matrix. 
    } else if(covariance == "isotropic") {
        diag(result) <- start:(start + d - 1)

    } 

    return(result)
}





################################################################################
# FILL

#' Change model parameters
#' 
#' Fill the model parameters of a particular instance of the 
#' \code{\link[discounting]{model-class}} with the ones provided in a numeric
#' vector. Used in \code{\link[discounting]{objective_function}} to allow for
#' predictions with the model while cohering to the input typical numerical 
#' optimizers such as \code{\link[DEoptim]{DEoptim}} and 
#' \code{\link[nloptr]{nloptr}} provide within the objective function.
#' 
#' @param model Instance of the \code{\link[discounting]{model-class}}
#' @param parameters Numeric vector containing the values of the parameters 
#' that should be assigned to the model. Importantly, the number of parameters
#' within this vector should correspond exactly to the number of parameters 
#' needed by the model. Ideally, you let functions internal to this package
#' handle this for you, rather than you defining these parameters manually.
#' @param dynamics Character denoting the structure of the dynamical matrices.
#' Can either be \code{"anisotropic"} (completely free), \code{"symmetric"}
#' (symmetric around the diagonal), and \code{"isotropic"} (diagonal). Note that
#' this influences different parameters for different models, namely 
#' \eqn{\Gamma} for the exponential discounting model, \eqn{N} and \eqn{K} for
#' the quasi-hyperbolic discounting model, and \eqn{\Gamma} and \eqn{N} for the
#' double-exponential discounting model. Defaults to \code{"isotropic"}.
#' @param parameters_only Logical denoting whether to only fill the 
#' parameters in de \code{parameter} slot of the model (\code{TRUE}), or to 
#' fill the covariance matrix as well (\code{FALSE}). Defaults to \code{TRUE}.
#' @inheritParams index_covariance
#' @param ... Additional arguments passed on to the methods.
#' 
#' @return Instance of the \code{\link[discounting]{model-class}} containing 
#' the values \code{parameters} in its \code{parameter}-slot.
#' 
#' @examples 
#' # Create an empty instance of the exponential discounting model
#' my_model <- exponential()
#' 
#' # Assign the parameters of a vector to this exponential function
#' fill(
#'   my_model,
#'   c(1, 2, 0.5)
#' )
#' 
#' @rdname fill
#' 
#' @concept utility
#' 
#' @export 
setGeneric(
    "fill",
    function(model, parameters, ...) standardGeneric("fill")
)

#' @rdname fill 
#' @export
setMethod(
    "fill",
    "model",
    function(model, 
             parameters,
             dynamics = "isotropic",
             covariance = "symmetric",
             parameters_only = TRUE,
             cholesky = TRUE,
             ...) {
        
        # Get the number of parameters that are needed for this model
        n <- count_parameters(
            model, 
            dynamics = dynamics,
            covariance = covariance,
            parameters_only = parameters_only,
            ...
        )

        # Check whether this is sufficient. If not, then throw an error. If 
        # too many parameters are provided, then only select the needed number.
        if(length(parameters) < n) {
            stop(
                paste(
                    n, 
                    "parameters needed, but only",
                    length(parameters),
                    "provided for a model with",
                    dynamics,
                    "forgetting matrix",
                    ifelse(
                        parameters_only,
                        ".",
                        paste(
                            "and",
                            covariance,
                            "covariance matrix."
                        )
                    )
                )
            )
        } else if(length(parameters) > n) {
            warning(
                paste(
                    n, 
                    "parameters needed, but",
                    length(parameters),
                    "provided for a model with",
                    dynamics,
                    "forgetting matrix",
                    ifelse(
                        parameters_only,
                        ".",
                        paste(
                            "and",
                            covariance,
                            "covariance matrix."
                        )
                    ),
                    "Using only the first",
                    n, 
                    "to define the model."
                )
            )

            parameters <- parameters[1:n]
        }

        # Index the matrices of the model so to fill them with the correct 
        # parameters
        indexed <- index(
            model, 
            dynamics = dynamics,
            covariance = covariance,
            parameters_only = parameters_only,
            full = TRUE,
            cholesky = cholesky,
            ...
        )

        # Go over the list of model parameters and fill them with the provided
        # values
        param_names <- names(model@parameters)
        params <- lapply(
            param_names,
            function(x) indexed@parameters[[x]][] <- ifelse(
                indexed@parameters[[x]] != 0,
                parameters[indexed@parameters[[x]]],
                0
            )
        ) |>
            `names<-` (param_names)

        # If the covariances are also included, then do the same for them
        if(!parameters_only) {
            model@covariance[] <- ifelse(
                indexed@covariance != 0,
                parameters[indexed@covariance],
                0
            )

            if(cholesky) {
                model@covariance <- model@covariance %*% t(model@covariance)
            }
        }

        # Add the filled parameters to the model and return
        model@parameters <- params

        # For the double-exponential model, we need to check whether the 
        # eigenvalues of \Gamma are larger than those of N. If so, we need to 
        # switch them around and adjust \omega accordingly
        if(inherits(model, "double_exponential")) {
            decomposed_1 <- eigen(model@parameters[["gamma"]])
            decomposed_2 <- eigen(model@parameters[["nu"]])

            if(mean(decomposed_1$values) > mean(decomposed_2$values)) {
                gamma <- model@parameters[["gamma"]]
                model@parameters[["gamma"]] <- model@parameters[["nu"]]
                model@parameters[["nu"]] <- gamma
                model@parameters[["omega"]] <- 1 - model@parameters[["omega"]]
            }
        }

        return(model)
    }
)



################################################################################
# COUNT_PARAMETERS

#' Count number of parameters for a model
#' 
#' @param model An instance of the \code{\link[discounting]{model-class}}
#' @param dynamics Character denoting the structure of the dynamical matrices.
#' Can either be \code{"anisotropic"} (completely free), \code{"symmetric"}
#' (symmetric around the diagonal), and \code{"isotropic"} (diagonal). Note that
#' this influences different parameters for different models, namely 
#' \eqn{\Gamma} for the exponential discounting model, \eqn{N} and \eqn{K} for
#' the quasi-hyperbolic discounting model, and \eqn{\Gamma} and \eqn{N} for the
#' double-exponential discounting model. Defaults to \code{"isotropic"}.
#' @param covariance Character denoting the structure of the covariance matrix.
#' Can either be \code{"symmetric"} (symmetric around the diagonal) or 
#' \code{"isotropic"} (diagonal). Defaults to \code{"symmetric"}.
#' @param parameters_only Logical denoting whether to only count the number of 
#' parameters in de \code{parameter} slot of the model (\code{TRUE}), or to 
#' count the number of parameters in the covariance matrix as well 
#' (\code{FALSE}). Defaults to \code{FALSE}.
#' @param ... Arguments passed on to the methods.
#' 
#' @return Integer denoting the number of parameters the model contains within
#' the current specifications.
#' 
#' @examples 
#' # Define a model with a particular dimensionality
#' my_model <- exponential(
#'   parameters = list(
#'     "alpha" = numeric(2),
#'     "beta" = matrix(0, nrow = 2, ncol = 5),
#'     "gamma" = matrix(0, nrow = 2, ncol = 2)
#'   ),
#'   covariance = matrix(0, nrow = 2, ncol = 2)
#' )
#' 
#' # Get the number of parameters for this model under no restrictions (i.e., 
#' # anisotropic forgetting factors and symmetric covariances)
#' count_parameters(
#'   my_model, 
#'   dynamics = "anisotropic",
#'   covariance = "symmetric"
#' )
#' 
#' # Get the number of parameters for this model in the most limited case 
#' # (i.e., isotropic forgetting factors and covariances)
#' count_parameters(
#'   my_model,
#'   dynamics = "isotropic",
#'   covariance = "isotropic"
#' )
#' 
#' @rdname count_parameters
#' 
#' @concept utility
#' 
#' @export 
setGeneric(
    "count_parameters",
    function(model, ...) standardGeneric("count_parameters")
)

#' @rdname count_parameters
#' @export 
setMethod(
    "count_parameters",
    "exponential",
    function(model, 
             dynamics = "isotropic",
             covariance = "symmetric",
             parameters_only = FALSE) {
        
        # Extract relevant dimensionalities from the model
        d <- model@d 
        k <- model@k
        
        # Define the number of parameters needed for each the different structures
        # for \Gamma
        if(dynamics == "isotropic") {
            n <- d + d * k + d

        } else if(dynamics == "symmetric") {
            n <- d + d * k + d * (d + 1) / 2

        } else if(dynamics == "anisotropic") {
            n <- d + d * k + d^2
            
        } else {
            stop(
                paste(
                    "Structure for dynamics is not know.",
                    "Please use \"isotropic\", \"symmetric\", or \"anisotropic\"."
                )
            )
        }

        # Check whether the covariances should be counted as well. If not, we 
        # can immediately skip ahead. If so, then we need to account for them
        # here
        if(!parameters_only) {
            n <- n + count_covariance(model@d, covariance = covariance)
        }

        return(n)
    }
)

#' @rdname count_parameters
#' @export 
setMethod(
    "count_parameters",
    "quasi_hyperbolic",
    function(model, 
             dynamics = "isotropic",
             covariance = "symmetric",
             parameters_only = FALSE) {
        
        # Extract relevant dimensionalities from the model
        d <- model@d 
        k <- model@k
        
        # Define the number of parameters needed for each the different structures
        # for \Gamma
        if(dynamics == "isotropic") {
            n <- d + d * k + 2 * d

        } else if(dynamics == "symmetric") {
            n <- d + d * k + 2 * d * (d + 1) / 2

        } else if(dynamics == "anisotropic") {
            n <- d + d * k + 2 * d^2
            
        } else {
            stop(
                paste(
                    "Structure for dynamics is not know.",
                    "Please use \"isotropic\", \"symmetric\", or \"anisotropic\"."
                )
            )
        }

        # Check whether the covariances should be counted as well. If not, we 
        # can immediately skip ahead. If so, then we need to account for them
        # here
        if(!parameters_only) {
            n <- n + count_covariance(model@d, covariance = covariance)
        }

        return(n)
    }
)

#' @rdname count_parameters
#' @export 
setMethod(
    "count_parameters",
    "double_exponential",
    function(model, 
             dynamics = "isotropic",
             covariance = "symmetric",
             parameters_only = FALSE) {
        
        # Extract relevant dimensionalities from the model
        d <- model@d 
        k <- model@k
        
        # Define the number of parameters needed for each the different structures
        # for \Gamma
        if(dynamics == "isotropic") {
            n <- d + d * k + 2 * d + 1

        } else if(dynamics == "symmetric") {
            n <- d + d * k + 2 * d * (d + 1) / 2 + 1

        } else if(dynamics == "anisotropic") {
            n <- d + d * k + 2 * d^2 + 1
            
        } else {
            stop(
                paste(
                    "Structure for dynamics is not know.",
                    "Please use \"isotropic\", \"symmetric\", or \"anisotropic\"."
                )
            )
        }

        # Check whether the covariances should be counted as well. If not, we 
        # can immediately skip ahead. If so, then we need to account for them
        # here
        if(!parameters_only) {
            n <- n + count_covariance(model@d, covariance = covariance)
        }

        return(n)
    }
)

#' @rdname count_parameters
#' @export
setMethod(
    "count_parameters",
    "distributed_lag",
    function(model,
             covariance = "symmetric",
             parameters_only = FALSE,
             ...) {

        # Extract relevant dimensionalities from the model
        d <- model@d
        k <- model@k
        lag <- model@lag

        # Define the number of parameters needed. As the distributed lag model
        # has no dynamical matrices, the argument `dynamics` is ignored
        n <- d + d * k * (lag + 1)

        # Check whether the covariances should be counted as well. If not, we
        # can immediately skip ahead. If so, then we need to account for them
        # here
        if(!parameters_only) {
            n <- n + count_covariance(model@d, covariance = covariance)
        }

        return(n)
    }
)

#' Count the number of parameters in the covariance matrix
#' 
#' @param d Integer denoting the dimensionality of the model.
#' @param covariance Character denoting the structure of the covariance matrix.
#' Can either be \code{"symmetric"} (symmetric around the diagonal) or 
#' \code{"isotropic"} (diagonal). Defaults to \code{"symmetric"}.
#' 
#' @return Integer denoting the number of parameters in the covariance matrix
#' under the specified conditions.
#' 
#' @examples 
#' count_covariance(2, "symmetric")
#' count_covariance(2, "isotropic")
#' 
#' @rdname count_covariance
#' 
#' @concept utility
#' 
#' @export 
count_covariance <- function(d, 
                             covariance = "symmetric") {

    # Dispatch on structure
    if(covariance == "symmetric") {
        n <- d * (d + 1) / 2

    } else if(covariance == "isotropic") {
        n <- d

    } else {
        stop(
            paste(
                "Structure for covariance is not know.",
                "Please use \"isotropic\" or \"symmetric\"."
            )
        )
    }

    return(n)
}



################################################################################
# GET_BOUNDS

#' Get bounds of the parameters of a model
#' 
#' @param model Instance of the \code{\link[discounting]{model-class}}.
#' @param dynamics Character denoting the structure of the dynamical matrices.
#' Can either be \code{"anisotropic"} (completely free), \code{"symmetric"}
#' (symmetric around the diagonal), and \code{"isotropic"} (diagonal). Note that
#' this influences different parameters for different models, namely 
#' \eqn{\Gamma} for the exponential discounting model, \eqn{N} and \eqn{K} for
#' the quasi-hyperbolic discounting model, and \eqn{\Gamma} and \eqn{N} for the
#' double-exponential discounting model. Defaults to \code{"isotropic"}.
#' @param covariance Character denoting the structure of the covariance matrix.
#' Can either be \code{"symmetric"} (symmetric around the diagonal) or 
#' \code{"isotropic"} (diagonal). Defaults to \code{"symmetric"}.
#' @param parameters_only Logical denoting whether to only get bounds for the 
#' parameters in de \code{parameter} slot of the model (\code{TRUE}), or to 
#' fill the covariance matrix as well (\code{FALSE}). Defaults to \code{TRUE}.
#' @param lower Numeric vector of the same length as the substantive parameters
#' in the model, denoting the lower bounds for each one. For the exponential
#' discounting model, for example, a value of `c(0, 0, 0, 0)` would denote a 
#' minimal value of 0 for all values in \eqn{\bm{\alpha}}, \eqn{B}, \eqn{\Gamma},
#' and \eqn{\Sigma}. Defaults depend on the model itself and have been chosen 
#' while accounting for natural bounds in the data used in this project. Note
#' that if \code{parameters_only = TRUE}, there is no need to specify a bound 
#' for the covariances.
#' @param upper Numeric vector that functions the same as \code{lower}, but 
#' specifying the upper bounds instead.
#' @param ... Additional arguments passed on to the methods.
#' 
#' @return Named list containing numeric vectors denoting the lower and upper 
#' bounds for the parameters (under \code{"lower"} and \code{"upper"} resp.).
#' The order maintained in this 
#' 
#' @examples 
#' # Create an empty instance of the exponential discounting model
#' my_model <- exponential()
#' 
#' # Get the bounds for the model
#' get_bounds(
#'   my_model,
#'   dynamics = "anisotropic",
#'   covariance = "isotropic",
#'   parameters_only = FALSE
#' )
#' 
#' # Get the bounds for the model when specifying your personal lower and upper
#' # bounds
#' get_bounds(
#'   my_model,
#'   dynamics = "anisotropic",
#'   covariance = "isotropic",
#'   parameters_only = FALSE,
#'   lower = c(0, -100, 0, 0.01),
#'   upper = c(1, 100, 0.5, 1)
#' )
#' 
#' @rdname get_bounds
#' 
#' @concept utility
#' 
#' @export 
setGeneric(
    "get_bounds",
    function(model, ...) standardGeneric("get_bounds")
)

#' @rdname get_bounds
#' @export 
setMethod(
    "get_bounds",
    "exponential",
    function(model,
             dynamics = "isotropic",
             covariance = "symmetric",
             parameters_only = TRUE,
             lower = NULL,
             upper = NULL) {

        # Check whether the bounds are specified by the user, or whether we 
        # should use the defaults instead
        if(is.null(lower)) {
            if(parameters_only) {
                lower <- c(-1, -5, 10^(-3))
            } else {
                lower <- c(-1, -5, 10^(-3), 10^(-5))
            }
        }

        if(is.null(upper)) {
            if(parameters_only) {
                upper <- c(1, 5, 1 - 10^(-3))
            } else {
                upper <- c(1, 5, 1 - 10^(-3), 1)
            }
        }

        # Check whether enough lower and upper bounds are provided. If too few,
        # throw an error. If too many, only use the first few. Note that the 
        # correct specification depends on whether the bounds of the covariances
        # are also needed.
        if(parameters_only) {
            bounds <- check_bound_length(3, lower, upper)

        } else {
            bounds <- check_bound_length(4, lower, upper)

        }

        lower <- bounds[[1]]
        upper <- bounds[[2]]
        
        # Extract relevant dimensionalities from the model
        d <- model@d 
        k <- model@k

        # Assign the lower and upper bounds to the particular values of the 
        # parameters, which also depends on the structure of the model.
        alpha_lb <- rep(lower[1], each = d)
        alpha_ub <- rep(upper[1], each = d)

        beta_lb <- rep(lower[2], each = d * k)
        beta_ub <- rep(upper[2], each = d * k)

        repetition <- ifelse(
            dynamics == "anisotropic",
            d^2,
            ifelse(
                dynamics == "symmetric",
                d * (d + 1) / 2,
                ifelse(
                    dynamics == "isotropic",
                    d,
                    stop("Structure of the dynamics is not recognized.")
                )
            )
        )

        gamma_lb <- rep(lower[3], each = repetition)
        gamma_ub <- rep(upper[3], each = repetition)

        # If we need to fill the covariance as well, then do so. Additionally, 
        # create the list that we will return to the user
        if(!parameters_only) {
            v <- get_bounds_covariance(
                d,
                lower[4],
                upper[4],
                covariance = covariance
            )

            bounds <- list(
                "lower" = c(alpha_lb, beta_lb, gamma_lb, v[[1]]),
                "upper" = c(alpha_ub, beta_ub, gamma_ub, v[[2]])
            )

        } else {
            bounds <- list(
                "lower" = c(alpha_lb, beta_lb, gamma_lb),
                "upper" = c(alpha_ub, beta_ub, gamma_ub)
            )
        }

        return(bounds)
    }
)

#' @rdname get_bounds
#' @export 
setMethod(
    "get_bounds",
    "quasi_hyperbolic",
    function(model,
             dynamics = "isotropic",
             covariance = "symmetric",
             parameters_only = TRUE,
             lower = NULL,
             upper = NULL) {

        # Check whether the bounds are specified by the user, or whether we 
        # should use the defaults instead
        if(is.null(lower)) {
            if(parameters_only) {
                lower <- c(-1, -5, 10^(-3), 10^(-3))
            } else {
                lower <- c(-1, -5, 10^(-3), 10^(-3), 10^(-5))
            }
        }

        if(is.null(upper)) {
            if(parameters_only) {
                upper <- c(1, 5, 1 - 10^(-3), 1 - 10^(-3))
            } else {
                upper <- c(1, 5, 1 - 10^(-3), 1 - 10^(-3), 1)
            }
        }

        # Check whether enough lower and upper bounds are provided. If too few,
        # throw an error. If too many, only use the first few. Note that the 
        # correct specification depends on whether the bounds of the covariances
        # are also needed.
        if(parameters_only) {
            bounds <- check_bound_length(4, lower, upper)

        } else {
            bounds <- check_bound_length(5, lower, upper)

        }

        lower <- bounds[[1]]
        upper <- bounds[[2]]
        
        # Extract relevant dimensionalities from the model
        d <- model@d 
        k <- model@k

        # Assign the lower and upper bounds to the particular values of the 
        # parameters, which also depends on the structure of the model.
        alpha_lb <- rep(lower[1], each = d)
        alpha_ub <- rep(upper[1], each = d)

        beta_lb <- rep(lower[2], each = d * k)
        beta_ub <- rep(upper[2], each = d * k)

        repetition <- ifelse(
            dynamics == "anisotropic",
            d^2,
            ifelse(
                dynamics == "symmetric",
                d * (d + 1) / 2,
                ifelse(
                    dynamics == "isotropic",
                    d,
                    stop("Structure of the dynamics is not recognized.")
                )
            )
        )

        nu_lb <- rep(lower[3], each = repetition)
        nu_ub <- rep(upper[3], each = repetition)

        kappa_lb <- rep(lower[4], each = repetition)
        kappa_ub <- rep(upper[4], each = repetition)

        # If we need to fill the covariance as well, then do so. Additionally, 
        # create the list that we will return to the user
        if(!parameters_only) {
            v <- get_bounds_covariance(
                d,
                lower[5],
                upper[5],
                covariance = covariance
            )

            bounds <- list(
                "lower" = c(alpha_lb, beta_lb, nu_lb, kappa_lb, v[[1]]),
                "upper" = c(alpha_ub, beta_ub, nu_ub, kappa_ub, v[[2]])
            )

        } else {
            bounds <- list(
                "lower" = c(alpha_lb, beta_lb, nu_lb, kappa_lb),
                "upper" = c(alpha_ub, beta_ub, nu_ub, kappa_ub)
            )
        }

        return(bounds)
    }
)

#' @rdname get_bounds
#' @export 
setMethod(
    "get_bounds",
    "double_exponential",
    function(model,
             dynamics = "isotropic",
             covariance = "symmetric",
             parameters_only = TRUE,
             lower = NULL,
             upper = NULL) {

        # Check whether the bounds are specified by the user, or whether we 
        # should use the defaults instead
        if(is.null(lower)) {
            if(parameters_only) {
                lower <- c(-1, -5, 10^(-3), 10^(-3), 10^(-3))
            } else {
                lower <- c(-1, -5, 10^(-3), 10^(-3), 10^(-3), 10^(-5))
            }
        }

        if(is.null(upper)) {
            if(parameters_only) {
                upper <- c(1, 5, 1 - 10^(-3), 1 - 10^(-3), 1 - 10^(-3))
            } else {
                upper <- c(1, 5, 1 - 10^(-3), 1 - 10^(-3), 1 - 10^(-3), 1)
            }
        }

        # Check whether enough lower and upper bounds are provided. If too few,
        # throw an error. If too many, only use the first few. Note that the 
        # correct specification depends on whether the bounds of the covariances
        # are also needed.
        if(parameters_only) {
            bounds <- check_bound_length(5, lower, upper)

        } else {
            bounds <- check_bound_length(6, lower, upper)

        }

        lower <- bounds[[1]]
        upper <- bounds[[2]]
        
        # Extract relevant dimensionalities from the model
        d <- model@d 
        k <- model@k

        # Assign the lower and upper bounds to the particular values of the 
        # parameters, which also depends on the structure of the model.
        alpha_lb <- rep(lower[1], each = d)
        alpha_ub <- rep(upper[1], each = d)

        beta_lb <- rep(lower[2], each = d * k)
        beta_ub <- rep(upper[2], each = d * k)

        repetition <- ifelse(
            dynamics == "anisotropic",
            d^2,
            ifelse(
                dynamics == "symmetric",
                d * (d + 1) / 2,
                ifelse(
                    dynamics == "isotropic",
                    d,
                    stop("Structure of the dynamics is not recognized.")
                )
            )
        )

        omega_lb <- lower[3]
        omega_ub <- upper[3]

        gamma_lb <- rep(lower[4], each = repetition)
        gamma_ub <- rep(upper[4], each = repetition)

        nu_lb <- rep(lower[5], each = repetition)
        nu_ub <- rep(upper[5], each = repetition)

        # If we need to fill the covariance as well, then do so. Additionally, 
        # create the list that we will return to the user
        if(!parameters_only) {
            v <- get_bounds_covariance(
                d,
                lower[6],
                upper[6],
                covariance = covariance
            )

            bounds <- list(
                "lower" = c(alpha_lb, beta_lb, omega_lb, gamma_lb, nu_lb, v[[1]]),
                "upper" = c(alpha_ub, beta_ub, omega_ub, gamma_ub, nu_ub, v[[2]])
            )

        } else {
            bounds <- list(
                "lower" = c(alpha_lb, beta_lb, omega_lb, gamma_lb, nu_lb),
                "upper" = c(alpha_ub, beta_ub, omega_ub, gamma_ub, nu_ub)
            )
        }

        return(bounds)
    }
)

#' @rdname get_bounds
#' @export
setMethod(
    "get_bounds",
    "distributed_lag",
    function(model,
             covariance = "symmetric",
             parameters_only = TRUE,
             lower = NULL,
             upper = NULL,
             ...) {

        # Check whether the bounds are specified by the user, or whether we
        # should use the defaults instead
        if(is.null(lower)) {
            if(parameters_only) {
                lower <- c(-1, -5)
            } else {
                lower <- c(-1, -5, 10^(-5))
            }
        }

        if(is.null(upper)) {
            if(parameters_only) {
                upper <- c(1, 5)
            } else {
                upper <- c(1, 5, 1)
            }
        }

        # Check whether enough lower and upper bounds are provided. If too few,
        # throw an error. If too many, only use the first few. Note that the
        # correct specification depends on whether the bounds of the covariances
        # are also needed.
        if(parameters_only) {
            bounds <- check_bound_length(2, lower, upper)

        } else {
            bounds <- check_bound_length(3, lower, upper)

        }

        lower <- bounds[[1]]
        upper <- bounds[[2]]

        # Extract relevant dimensionalities from the model. Note that the
        # distributed lag model has no dynamical matrices, so that the argument
        # `dynamics` is ignored
        d <- model@d
        k <- model@k
        lag <- model@lag

        # Assign the lower and upper bounds to the particular values of the
        # parameters. Beta contains the slopes for all lags.
        alpha_lb <- rep(lower[1], each = d)
        alpha_ub <- rep(upper[1], each = d)

        beta_lb <- rep(lower[2], each = d * k * (lag + 1))
        beta_ub <- rep(upper[2], each = d * k * (lag + 1))

        # If we need to fill the covariance as well, then do so. Additionally,
        # create the list that we will return to the user
        if(!parameters_only) {
            v <- get_bounds_covariance(
                d,
                lower[3],
                upper[3],
                covariance = covariance
            )

            bounds <- list(
                "lower" = c(alpha_lb, beta_lb, v[[1]]),
                "upper" = c(alpha_ub, beta_ub, v[[2]])
            )

        } else {
            bounds <- list(
                "lower" = c(alpha_lb, beta_lb),
                "upper" = c(alpha_ub, beta_ub)
            )
        }

        return(bounds)
    }
)

#' Get bounds for the parameters in the covariance matrix
#' 
#' @param d Integer denoting the dimensionality of the model.
#' @param lower,upper Numeric value containing the value of the lower and 
#' upper bounds for the covariance matrix.
#' @param covariance Character denoting the structure of the covariance matrix.
#' Can either be \code{"symmetric"} (symmetric around the diagonal) or 
#' \code{"isotropic"} (diagonal). Defaults to \code{"symmetric"}.
#' 
#' @return List containing two numeric vectors of lower and upper bounds for the 
#' covariance matrix in that order.
#' 
#' @examples 
#' get_bounds_covariance(
#'   2, 
#'   0,
#'   1,
#'   covariance = "symmetric"
#' )
#' 
#' get_bounds_covariance(
#'   2,
#'   0, 
#'   1,
#'   covariance = "isotropic"
#' )
#' 
#' @rdname get_bounds_covariance
#' 
#' @concept utility
#' 
#' @export 
get_bounds_covariance <- function(d, 
                                  lower,
                                  upper,
                                  covariance = "symmetric") {

    # Dispatch on structure
    if(covariance == "symmetric") {
        bounds <- list(
            rep(lower, each = d * (d + 1) / 2),
            rep(upper, each = d * (d + 1) / 2)
        )

    } else if(covariance == "isotropic") {
        bounds <- list(
            rep(lower, each = d),
            rep(upper, each = d)
        )

    } else {
        stop(
            paste(
                "Structure for covariance is not know.",
                "Please use \"isotropic\" or \"symmetric\"."
            )
        )
    }

    return(bounds)
}

#' Check performed within the \code{\link[discounting]{get_bounds}} function
#' 
#' @param n Integer denoting the needed length of the bounds
#' @param lower,upper Numeric vector containing the user-specified lower and 
#' upper bounds for which the length should be checked.
#' 
#' @return List containing the corrected lower and upper bounds (in that order)
#' 
#' @rdname check_bound_length
#' @keywords internal
check_bound_length <- function(n, 
                               lower, 
                               upper){

    # If there are fewer than n values in lower or upper, we should throw an 
    # error
    if(length(lower) < n | length(upper) < n) {
        stop(
            paste(
                "Too few values for the lower and/or upper bound are given.",
                "To proceed, please specify",
                n, 
                "values for \"lower\" and \"upper\"."
            )
        )

    # If there are more than n values, we throw a warning and change the values
    # of lower and upper
    } else if(length(lower) > n | length(upper) > n) {
        warning(
            paste(
                "Too many values for the lower and/or upper bounds are given.",
                "Only using the first",
                n,
                "values."
            )
        )

        lower <- lower[1:n]
        upper <- upper[1:n]
    }

    return(
        list(
            lower, 
            upper
        )
    )
}



################################################################################
# PARAMETER_NAMES

#' Name the relevant parameters of the model
#' 
#' @param model Instance of the \code{\link[discounting]{model-class}}.
#' @param dynamics Character denoting the structure of the dynamical matrices.
#' Can either be \code{"anisotropic"} (completely free), \code{"symmetric"}
#' (symmetric around the diagonal), and \code{"isotropic"} (diagonal). Note that
#' this influences different parameters for different models, namely 
#' \eqn{\Gamma} for the exponential discounting model, \eqn{N} and \eqn{K} for
#' the quasi-hyperbolic discounting model, and \eqn{\Gamma} and \eqn{N} for the
#' double-exponential discounting model. Defaults to \code{"isotropic"}.
#' @param covariance Character denoting the structure of the covariance matrix.
#' Can either be \code{"symmetric"} (symmetric around the diagonal) or 
#' \code{"isotropic"} (diagonal). Defaults to \code{"symmetric"}.
#' @param parameters_only Logical denoting whether to only name the 
#' parameters in de \code{parameter} slot of the model (\code{TRUE}), or to 
#' fill the covariance matrix as well (\code{FALSE}). Defaults to \code{TRUE}.
#' @param ... Additional arguments passed on to the methods.
#' 
#' @return Character vector containing the names for the parameters in the 
#' model. The order corresponds to the assumptions of 
#' \code{\link[discounting]{get_bounds}} and \code{\link[discounting]{fill}}.
#' 
#' @examples 
#' # Create an empty instance of the exponential discounting model
#' my_model <- exponential()
#' 
#' # Get the names for the model, once with and once without the covariances 
#' # included
#' parameter_names(
#'   my_model,
#'   dynamics = "anisotropic",
#'   covariance = "isotropic",
#'   parameters_only = FALSE
#' )
#' 
#' parameter_names(
#'   my_model,
#'   dynamics = "anisotropic",
#'   covariance = "isotropic",
#'   parameters_only = TRUE
#' )
#' 
#' @rdname parameter_names
#' 
#' @concept utility
#' 
#' @export 
setGeneric(
    "parameter_names",
    function(model, ...) standardGeneric("parameter_names")
)

#' @rdname parameter_names
#' @export 
setMethod(
    "parameter_names",
    "exponential",
    function(model,
             dynamics = "isotropic", 
             covariance = "symmetric",
             parameters_only = TRUE) {
        
        # Get the dimensionality of the model
        d <- model@d 
        k <- model@k 

        # Generate the names for "alpha"
        alpha <- paste(
            "alpha_",
            1:d, 
            sep = ""
        )

        # Generate the names for "beta"
        rows <- matrix(1:d, nrow = d, ncol = k) |>
            as.numeric()
        columns <- matrix(1:k, nrow = d, ncol = k, byrow = TRUE) |>
            as.numeric()

        beta <- paste(
            "beta_", 
            rows, 
            columns,
            sep = ""
        )

        # Generate the names for "gamma". Here, we need to take the structure 
        # of the matrix into account
        rows <- matrix(1:d, nrow = d, ncol = d)
        columns <- matrix(1:d, nrow = d, ncol = d, byrow = TRUE) 

        if(dynamics == "isotropic") {
            gamma <- paste(
                "gamma_",
                1:d,
                1:d,
                sep = ""
            )

        } else if(dynamics == "symmetric") {
            gamma <- paste(
                "gamma_",
                rows[lower.tri(rows, diag = TRUE)],
                columns[lower.tri(columns, diag = TRUE)],
                sep = ""
            )

        } else if(dynamics == "anisotropic") {
            gamma <- paste(
                "gamma_",
                as.numeric(rows),
                as.numeric(columns),
                sep = ""
            )

        } else {
            stop(
                paste(
                    "Structure for the forgetting matrix is not know.",
                    "Please use \"isotropic\", \"symmetric\", or \"anisotropic\"."
                )
            )

        }

        # Check whether the covariances should be given a name as well.
        if(parameters_only) {
            names <- c(alpha, beta, gamma)

        } else {
            names <- c(
                alpha, 
                beta,
                gamma,
                parameter_names_covariance(d, covariance = covariance)
            )

        }

        return(names)        
    }
)

#' @rdname parameter_names
#' @export 
setMethod(
    "parameter_names",
    "quasi_hyperbolic",
    function(model,
             dynamics = "isotropic", 
             covariance = "symmetric",
             parameters_only = TRUE) {
        
        # Get the dimensionality of the model
        d <- model@d 
        k <- model@k 

        # Generate the names for "alpha"
        alpha <- paste(
            "alpha_",
            1:d, 
            sep = ""
        )

        # Generate the names for "beta"
        rows <- matrix(1:d, nrow = d, ncol = k) |>
            as.numeric()
        columns <- matrix(1:k, nrow = d, ncol = k, byrow = TRUE) |>
            as.numeric()

        beta <- paste(
            "beta_", 
            rows, 
            columns,
            sep = ""
        )

        # Generate the names for "nu" and "kappa". Here, we need to take the 
        # structure of the matrix into account
        rows <- matrix(1:d, nrow = d, ncol = d)
        columns <- matrix(1:d, nrow = d, ncol = d, byrow = TRUE) 

        if(dynamics == "isotropic") {
            nu <- paste(
                "nu_",
                1:d,
                1:d,
                sep = ""
            )
            kappa <- paste(
                "kappa_",
                1:d,
                1:d,
                sep = ""
            )

        } else if(dynamics == "symmetric") {
            nu <- paste(
                "nu_",
                rows[lower.tri(rows, diag = TRUE)],
                columns[lower.tri(columns, diag = TRUE)],
                sep = ""
            )
            kappa <- paste(
                "kappa_",
                rows[lower.tri(rows, diag = TRUE)],
                columns[lower.tri(columns, diag = TRUE)],
                sep = ""
            )

        } else if(dynamics == "anisotropic") {
            nu <- paste(
                "nu_",
                as.numeric(rows),
                as.numeric(columns),
                sep = ""
            )
            kappa <- paste(
                "kappa_",
                as.numeric(rows),
                as.numeric(columns),
                sep = ""
            )

        } else {
            stop(
                paste(
                    "Structure for the forgetting matrices is not know.",
                    "Please use \"isotropic\", \"symmetric\", or \"anisotropic\"."
                )
            )

        }

        # Check whether the covariances should be given a name as well.
        if(parameters_only) {
            names <- c(alpha, beta, nu, kappa)

        } else {
            names <- c(
                alpha, 
                beta,
                nu,
                kappa,
                parameter_names_covariance(d, covariance = covariance)
            )

        }

        return(names)        
    }
)

#' @rdname parameter_names
#' @export 
setMethod(
    "parameter_names",
    "double_exponential",
    function(model,
             dynamics = "isotropic", 
             covariance = "symmetric",
             parameters_only = TRUE) {
        
        # Get the dimensionality of the model
        d <- model@d 
        k <- model@k 

        # Generate the names for "alpha"
        alpha <- paste(
            "alpha_",
            1:d, 
            sep = ""
        )

        # Generate the names for "beta"
        rows <- matrix(1:d, nrow = d, ncol = k) |>
            as.numeric()
        columns <- matrix(1:k, nrow = d, ncol = k, byrow = TRUE) |>
            as.numeric()

        beta <- paste(
            "beta_", 
            rows, 
            columns,
            sep = ""
        )

        # Generate the names for "nu" and "kappa". Here, we need to take the 
        # structure of the matrix into account
        rows <- matrix(1:d, nrow = d, ncol = d)
        columns <- matrix(1:d, nrow = d, ncol = d, byrow = TRUE) 

        if(dynamics == "isotropic") {
            gamma <- paste(
                "gamma_",
                1:d,
                1:d,
                sep = ""
            )
            nu <- paste(
                "nu_",
                1:d,
                1:d,
                sep = ""
            )

        } else if(dynamics == "symmetric") {
            gamma <- paste(
                "gamma_",
                rows[lower.tri(rows, diag = TRUE)],
                columns[lower.tri(columns, diag = TRUE)],
                sep = ""
            )
            nu <- paste(
                "nu_",
                rows[lower.tri(rows, diag = TRUE)],
                columns[lower.tri(columns, diag = TRUE)],
                sep = ""
            )

        } else if(dynamics == "anisotropic") {
            gamma <- paste(
                "gamma_",
                as.numeric(rows),
                as.numeric(columns),
                sep = ""
            )
            nu <- paste(
                "nu_",
                as.numeric(rows),
                as.numeric(columns),
                sep = ""
            )

        } else {
            stop(
                paste(
                    "Structure for the forgetting matrices is not know.",
                    "Please use \"isotropic\", \"symmetric\", or \"anisotropic\"."
                )
            )

        }

        # Check whether the covariances should be given a name as well.
        if(parameters_only) {
            names <- c(alpha, beta, "omega", gamma, nu)

        } else {
            names <- c(
                alpha, 
                beta,
                "omega",
                gamma,
                nu,
                parameter_names_covariance(d, covariance = covariance)
            )

        }

        return(names)
    }
)

#' @rdname parameter_names
#' @export
setMethod(
    "parameter_names",
    "distributed_lag",
    function(model,
             covariance = "symmetric",
             parameters_only = TRUE,
             ...) {

        # Get the dimensionality of the model. Note that the distributed lag
        # model has no dynamical matrices, so that the argument `dynamics` is
        # ignored
        d <- model@d
        k <- model@k
        lag <- model@lag

        # Generate the names for "alpha"
        alpha <- paste(
            "alpha_",
            1:d,
            sep = ""
        )

        # Generate the names for "beta". The columns of beta are ordered first
        # by lag and then by independent variable, so that the name
        # "beta_ij_l" denotes the slope of independent variable j on dependent
        # variable i at lag l.
        n_col <- k * (lag + 1)

        rows <- matrix(1:d, nrow = d, ncol = n_col) |>
            as.numeric()
        columns <- matrix(
            rep(1:k, times = lag + 1),
            nrow = d,
            ncol = n_col,
            byrow = TRUE
        ) |>
            as.numeric()
        lags <- matrix(
            rep(0:lag, each = k),
            nrow = d,
            ncol = n_col,
            byrow = TRUE
        ) |>
            as.numeric()

        beta <- paste(
            "beta_",
            rows,
            columns,
            "_",
            lags,
            sep = ""
        )

        # Check whether the covariances should be given a name as well.
        if(parameters_only) {
            names <- c(alpha, beta)

        } else {
            names <- c(
                alpha,
                beta,
                parameter_names_covariance(d, covariance = covariance)
            )

        }

        return(names)
    }
)

#' Get the names for the parameters in the covariance matrix
#' 
#' @param d Integer denoting the dimensionality of the model.
#' @param covariance Character denoting the structure of the covariance matrix.
#' Can either be \code{"symmetric"} (symmetric around the diagonal) or 
#' \code{"isotropic"} (diagonal). Defaults to \code{"symmetric"}.
#' 
#' @return Character vector containing the names for all parameters in the 
#' covariance matrix. The order corresponds to the assumptions of 
#' \code{\link[discounting]{get_bounds}} and \code{\link[discounting]{fill}}.
#' 
#' @examples 
#' parameter_names_covariance(2, covariance = "symmetric")
#' 
#' parameter_names_covariance(2, covariance = "isotropic")
#' 
#' @rdname parameter_names_covariance
#' 
#' @concept utility
#' 
#' @export 
parameter_names_covariance <- function(d, 
                                       covariance = "symmetric") {
    
    # Dimensionality as rows and columns in a matrix
    rows <- matrix(1:d, nrow = d, ncol = d)
    columns <- matrix(1:d, nrow = d, ncol = d, byrow = TRUE)

    # Dispatch on structure
    if(covariance == "symmetric") {
        names <- paste(
            "sigma_",
            rows[lower.tri(rows, diag = TRUE)],
            columns[lower.tri(columns, diag = TRUE)],
            sep = ""
        )

    } else if(covariance == "isotropic") {
        names <- paste(
            "sigma_",
            diag(rows),
            diag(columns),
            sep = ""
        )

    } else {
        stop(
            paste(
                "Structure for covariance is not know.",
                "Please use \"isotropic\" or \"symmetric\"."
            )
        )
    }

    return(names)
}



################################################################################
# GENERATE_PARAMETERS

#' Generate model parameters
#' 
#' Generation of model parameters within this function always occurs according 
#' to a uniform distribution within the bounds defined for the models.
#' 
#' @param model Instance of the \code{\link[discounting]{model-class}}
#' @param ... Additional arguments passed on to 
#' \code{\link[discounting]{get_bounds}}
#' 
#' @return Numeric vector of parameters for the model.
#' 
#' @examples 
#' generate_parameters(
#'   double_exponential(d = 2, k = 3),
#'   dynamics = "isotropic",
#'   covariance = "isotropic",
#'   parameters_only = FALSE
#' )
#' 
#' @rdname generate_parameters
#' 
#' @concept utility
#' 
#' @export 
setGeneric(
    "generate_parameters",
    function(model, ...) standardGeneric("generate_parameters")
)

#' @rdname generate_parameters
#' @export 
setMethod(
    "generate_parameters",
    "model",
    function(model,
             ...) {
        
        # Extract the bounds of the model
        bounds <- get_bounds(
            model,
            ...
        )

        # Sample parameters from a uniform distribution and return
        parameters <- runif(
            length(bounds$lower),
            min = bounds$lower,
            max = bounds$upper
        )
        
        return(parameters)
    }
)



################################################################################
# PARAMETERS

#' Extract model parameters
#' 
#' Extract the parameters of a particular model.
#' 
#' @param model Instance of the \code{\link[discounting]{model-class}}
#' @param parameters_only Logical denoting whether to only extract the 
#' determinstic parameters of the model (\code{TRUE}) or also include the 
#' covariance parameters (\code{FALSE}). Defaults to \code{FALSE}.
#' @param ... Additional arguments passed on to \code{\link[discounting]{index}}
#' 
#' @return Numeric vector containing all parameters of the model.
#' 
#' @examples 
#' parameters(double_exponential(d = 2, k = 3))
#' 
#' parameters(double_exponential(d = 2, k = 3))
#' 
#' @rdname parameters
#' 
#' @concept utility
#' 
#' @export 
setGeneric(
    "parameters",
    function(model, ...) standardGeneric("parameters")
)

#' @rdname parameters
#' @export 
setMethod(
    "parameters",
    "model",
    function(model,
             parameters_only = FALSE,
             ...) {
        
        # Index the model parameters. 
        indexed <- index(
            model,
            parameters_only = parameters_only,
            full = FALSE,
            cholesky = FALSE,
            ...
        )

        # Extract the unique parameters of the model and return
        params <- lapply(
            seq_along(model@parameters),
            function(i) model@parameters[[i]][indexed@parameters[[i]] != 0]
        )

        # Add the covariances into the mix, but only when requested. Note that
        # when `parameters_only = TRUE`, `index` leaves the covariance matrix
        # untouched, so that it cannot be used to select the covariances.
        if(!parameters_only) {
            params <- append(
                params,
                model@covariance[indexed@covariance != 0]
            )
        }

        # Unlist these parameters into a single vector
        params <- unlist(params)
        
        return(params)
    }
)



################################################################################
# OTHER STUFF

#' Random draw from bounded distribution
#' 
#' Draws from a bounded distribution through a combination of steps, namely 
#' (a) by transforming a set of mean values in the bounded space to the real
#' numbers through probit transformation, (b) drawing random numbers from a 
#' normal distribution with the means being the transformed values and using a
#' particular standard deviation, and (c) transforming this back to the 
#' bounded space through the inverse probit transformation. In practice can be 
#' useful for the definition of random variations in but yet informative initial 
#' conditions for estimation with \code{DEoptim}.
#' 
#' @param n Integer denoting the number of values to generate
#' @param x Vector of mean values in the bounded space
#' @param lower,upper Vector of upper and lower bounds on the bounded space in 
#' the same order as \code{x}
#' @param sd Numeric denoting the standard deviation to use in the real space 
#' for the random generation of values. Defaults to \code{0.25}
#' @param adjust Logical denoting whether to provide a lower bound to the real
#' values. If set to \code{TRUE}, a lower and upper bound of -3 and 3 will be 
#' established in the real space, ensuring that variation in the parameters even
#' if values of \code{x} lie on the boundaries. Defaults to \code{FALSE}. 
#' 
#' @return Matrix of randomly generated values that respect the bounds
#' 
#' @examples 
#' rbounded(
#'   10,
#'   seq(0, 1, 0.1), 
#'   rep(0, 11), 
#'   rep(1, 11)
#' )
#' 
#' rbounded(
#'   10,
#'   seq(0, 1, 0.1), 
#'   rep(0, 11), 
#'   rep(1, 11), 
#'   adjust = TRUE
#' )
#' 
#' @rdname rbounded
#' 
#' @concept utility
#' 
#' @export
rbounded <- function(n,
                     x, 
                     lower,
                     upper,
                     sd = 0.25, 
                     adjust = FALSE) {

    # Check whether all vectors are of the same length
    if(length(lower) != length(upper)) {
        stop("Lower and upper bounds are not of the same length.")
    }

    if(length(x) != length(lower)) {
        stop("Bounds are not of the same length as the provided vector.")
    }

    # Check whether `x` actually falls within the bounds. If not, throw an error
    if(!all((x >= lower) & (x <= upper))) {
        stop("Not all values of `x` fall within the provided bounds.")
    }

    # Check whether the standard deviation is lower than 0. If so, than we throw
    # a warning and use the package-default instead
    if(sd < 0) {
        warning("Standard deviation is lower than 0. Using the default 0.25 instead.")
        sd <- 0.25
    }

    # Perform a probit transformation, bringing the bounded values `x` to the 
    # real axis. Also check whether `x`
    x <- (x - lower) / (upper - lower)
    x <- qnorm(x)

    # Adjust the values if asked for
    if(adjust) {
        x <- ifelse(
            x < -3, 
            -3, 
            ifelse(
                x > 3, 
                3, 
                x
            )
        )
    }

    # Draw random numbers from a normal distribution with a mean `x` and standard
    # deviation provided by the user
    X <- rnorm(n * length(x), mean = x, sd = sd) |> 
        matrix(nrow = n, ncol = length(x), byrow = TRUE)

    # Transform back to the bounded space
    X <- pnorm(X)
    X <- lapply(
        seq_len(nrow(X)), 
        function(i) (upper - lower) * X[i, ] + lower
    )
    X <- do.call("rbind", X)

    return(X)
}

