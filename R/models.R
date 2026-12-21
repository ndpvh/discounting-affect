#' Model Class
#' 
#' Class that created the general structure of all models introduced within this 
#' package. 
#' 
#' @slot d Integer denoting the number of dimensions of the model
#' @slot k Integer denoting the number of independent variables
#' @slot n Integer denoting the number of parameters in the model
#' @slot parameters List containing the parameters relevant to a particular 
#' model instance
#' @slot covariance Numeric matrix denoting the residual covariance of the 
#' model
#' 
#' @seealso 
#' \code{\link[discounting]{model}}
#' 
#' @concept models
#' 
#' @export 
setClass(
    "model",
    slots = c(
        d = "numeric",
        k = "numeric",
        n = "numeric",
        parameters = "list",
        covariance = "matrix"
    ),
    prototype = list(
        d = as.integer(1),
        k = as.integer(0), 
        n = 0,
        parameters = list(),
        covariance = matrix(0, nrow = 1, ncol = 1)
    )
)

#' Constructor for the \code{\link[discounting]{model-class}}
#' 
#' @param d Integer denoting the number of dimensions of the model. Defaults to 
#' \code{1}.
#' @param k Integer denoting the number of independent variables. Defaults to 
#' \code{0}.
#' @param n Integer denoting the number of parameters in the model. Defaults to
#' \code{NA}, in which case the number of parameters in the model will be 
#' counted.
#' @param parameters List containing the parameters relevant to a particular 
#' model instance. Defaults to an empty list, meaning the model cannot be 
#' properly used.
#' @param covariance Numeric matrix denoting the residual covariance of the 
#' model. Default to a matrix of \code{0}s with the dimensionality implied by 
#' \code{d}
#' 
#' @return Instance of \code{\link[discounting]{model-class}}
#' 
#' @examples 
#' model(
#'   d = 2,
#'   k = 2,
#'   parameters = list(
#'     "delta" = numeric(2),
#'     "theta" = diag(2)
#'   ),
#'   covariance = diag(2)
#' )
#' 
#' @seealso 
#' \code{\link[discounting]{exponential-class}}
#' 
#' @concept models
#' 
#' @export 
model <- function(d = 1, 
                  k = 0,
                  n = NA,
                  parameters = list(), 
                  covariance = matrix(0, nrow = d, ncol = d)) {
        
    # If d or k are ill-defined, then we cannot proceed
    if(!is.numeric(d) | !is.numeric(k)) {
        stop("Dimensionalities d and k are not numerics.")
    }

    if(length(d) > 1) {
        warning("Too many dimensions d provided. Using only the first one.")
        d <- d[1]
    }

    if(length(k) > 1) {
        warning("Too many dimensions k provided. Using only the first one.")
        k <- k[1]
    }

    if(d <= 0) {
        stop("An impossible dimensionality d of smaller than or equal to 0 is defined.")
    }

    if(k < 0) {
        stop("An impossible dimensionality k of smaller than 0 is defined.")
    }
    
    # Check whether the numerics are whole numbers
    if(as.integer(d) != d | as.integer(k) != k) {
        stop("Dimensionalities d and k are not whole numbers.")
    }

    # If the parameters are not defined, then we cannot proceed
    if(is.null(parameters)) {
        stop("Parameters should be defined when creating a model")
    }

    if(any(is.na(parameters))) {
        stop("Missing values found in the defined parameters.")
    }

    # Parameters should be of the correct type
    if(length(parameters) > 0) {
        if(!all(sapply(parameters, \(x) is.numeric(x)))) {
            stop("Some of the provided parameters are not numeric.")
        }
    }

    # If the covariance is not defined, then we will assume 0 covariance
    if(is.null(covariance)) {
        warning("Covariance is left undefined. Returning empty matrix.")
        covariance <- matrix(
            0, 
            nrow = d, 
            ncol = d
        )
    }

    if(any(is.na(covariance))) {
        stop("Missing values found in the covariance matrix.")
    }

    # Check whether the provided dimensionality and the dimensionality of 
    # the covariance matches
    if(nrow(covariance) != d | ncol(covariance) != d) {
        stop("Provided dimensionality d does not match the covariance matrix.")
    }

    # Check positive definiteness of covariance matrix
    # <TO DO>

    # Find out how many parameters are in the model
    if(is.na(n)) {
        n <- sapply(parameters, length) |> 
            as.numeric() |>
            sum() 
        n <- n + d * (d + 1) / 2
    }
    
    # Add the dimensionality to the object. Default dimensionality 
    # corresponds to a mean model
    .Object <- new(
        "model",
        d = d,
        k = k,
        n = n,
        parameters = parameters,
        covariance = covariance
    )

    return(.Object)
}

#' Show method for the \code{\link[discounting]{model-class}}
#' 
#' @param object Object of the \code{\link[discounting]{model-class}}
#' 
#' @noRd
setMethod(
    "show",
    "model",
    function(object) {
        # Which model is it exactly?
        cat(
            "Model of class \"", 
            class(object), 
            "\":\n\n",
            sep = ""
        )

        # What is its dimensionality?
        cat("Dimension: ", object@d, "\n", sep = "")
        cat("Number of predictors: ", object@k, "\n", sep = "")
        cat("Number of parameters: ", object@n, "\n\n", sep = "")

        # What are its parameters?
        cat("Parameters:\n")
        params <- object@parameters
        for(i in seq_along(params)) {
            # Print parameter names
            cat("  ", names(params)[i], ": ", sep = "")

            # Get the amount of whitespace that we need for this parameter
            len_white <- nchar(names(params)[i]) + 2 + 1
            whitespace <- paste(
                rep(" ", each = len_white),
                collapse = ""
            )

            # Print the content of the parameters. Differs between matrices and
            # numerics
            if(!is.matrix(params[[i]])) {
                sapply(
                    seq_along(params[[i]]),
                    function(x) {
                        if(x == 1) {
                            out <- paste(
                                "| ", 
                                format(params[[i]][x], nsmall = 2),
                                " |\n",
                                collapse = ""
                            )
                        } else {
                            out <- paste(
                                whitespace,
                                "| ", 
                                format(params[[i]][x], nsmall = 2),
                                " |\n",
                                collapse = ""
                            )
                        }

                        return(out)
                    }
                ) |>
                    paste(collapse = "") |>
                    cat(sep = "")

            } else {
                # Loop over each of the rows in the matrix
                for(j in seq_len(nrow(params[[i]]))) {
                    if(j != 1) {
                        cat(whitespace, " ", sep = "")
                    }

                    cat(
                        "| ",
                        sapply(
                            params[[i]][j, ],
                            \(x) format(x, nsmall = 2) 
                        ) |>
                            paste(collapse = "  "),
                        " |\n",
                        sep = ""
                    )
                }
            }
            cat("\n")
        }
        cat("\n", sep = "")

        # What is its covariance?
        cat("Covariance: ", sep = "")
        covariance <- object@covariance

        if(!is.matrix(covariance)) {
            cat(
                "| ",
                covariance, 
                " |\n", 
                sep = ""
            )

        } else {
            whitespace <- paste(
                rep(" ", each = 12),
                collapse = ""
            )

            for(i in seq_len(nrow(covariance))) {
                if(i != 1) {
                    cat(whitespace, sep = "")
                }

                cat(
                    "| ",
                    sapply(
                        covariance[i, ],
                        \(x) format(x, nsmall = 2) 
                    ) |>
                        paste(collapse = "  "),
                    " |\n",
                    sep = ""
                )
            }
        }
    }
)

#' Exponential Class
#' 
#' Class for the exponential discounting model. Follows a similar structure to
#' the \code{\link[discounting]{model-class}}.
#' 
#' @slot d Integer denoting the number of dimensions of the model
#' @slot k Integer denoting the number of independent variables
#' @slot n Integer denoting the number of parameters
#' @slot parameters List containing the parameters relevant to a particular 
#' model instance
#' @slot covariance Numeric matrix denoting the residual covariance of the 
#' model
#' 
#' @seealso 
#' \code{\link[discounting]{exponential}}
#' 
#' @concept models
#' 
#' @export 
setClass(
    "exponential",
    slots = c(
        d = "numeric",
        k = "numeric",
        n = "numeric",
        parameters = "list",
        covariance = "matrix"
    ),
    prototype = list(
        d = as.integer(1),
        k = as.integer(1), 
        n = 4,
        parameters = list(
            "alpha" = 0,
            "beta" = matrix(0, nrow = 1, ncol = 1),
            "gamma" = matrix(0, nrow = 1, ncol = 1)
        ),
        covariance = matrix(0, nrow = 1, ncol = 1)
    ),
    contains = "model"
)

#' Constructor for the \code{\link[discounting]{exponential-class}}
#' 
#' Defines an instance of the \code{\link[discounting]{exponential-class}}, 
#' that is the class defining the exponential discounting model. For the 
#' mathematical equations and how to specify them in this constructor, users can 
#' look at the details. For more information on the model itself, see the 
#' vignette on the model definitions.
#' 
#' @details 
#' The exponential discounting model assumes that the effect of stimuli on affect
#' fades away at an exponential rate and can be defined as:
#' 
#' \deqn{\boldsymbol{y}_t = \boldsymbol{\alpha} + \sum_{j = 0}^t \Gamma^j B
#' \boldsymbol{x}_{t - j} + \boldsymbol{\epsilon}_t}
#' 
#' where \eqn{\boldsymbol{\alpha}} is a \eqn{d}-dimensional vector representing
#' the mean of the process \eqn{\boldsymbol{y}}, \eqn{\Gamma} is a 
#' \eqn{d \times d} matrix containing the forgetting factors, determining how 
#' long the effect of the independent variables \eqn{\boldsymbol{x}} on the 
#' process \eqn{\boldsymbol{y}} lingers on and therefore determining the 
#' dynamics of the system, \eqn{B} is a \eqn{d \times k}matrix containing the 
#' slopes of the independent variables \eqn{\boldsymbol{x}}, and 
#' \eqn{\boldsymbol{\epsilon}} represents the residuals of the system. Within 
#' this package, we assume that:
#' 
#' \deqn{\boldsymbol{\epsilon} \overset{iid}{\sim} N(\boldsymbol{0}, \Sigma)}
#' 
#' where \eqn{\Sigma} is a \eqn{d \times d} matrix representing the residual 
#' covariance matrix.
#' 
#' The exponential discounting model can also be written as an instance of the
#' \eqn{VARMAX(1, 1)}, so that:
#' 
#' \deqn{\boldsymbol{y}_t = (I_d - \Gamma) \boldsymbol{\alpha} + 
#' B \boldsymbol{x}_t + \Gamma \boldsymbol{y}_{t - 1} - 
#' \Gamma \boldsymbol{\epsilon}_{t - 1} + \boldsymbol{\epsilon}_t}
#' 
#' where \eqn{I_d} is a \eqn{d \times d} identity matrix.
#' 
#' To define the model, one should minimally define the parameters of the model
#' through \code{parameters} and \code{covariance}. In \code{covariance}, one 
#' either provides the \eqn{d \times d} residual covariance matrix \eqn{\Sigma}
#' (\code{cholesky = FALSE}) or a lower-triangular \eqn{d \times d} matrix 
#' \eqn{G} that represents part of the decomposition of this matrix 
#' (\code{cholesky = TRUE}), so that we can retrieve the covariance matrix as:
#' 
#' \deqn{\Sigma = G G^T}
#' 
#' The latter option ensures that the covariance matrix \eqn{\Sigma} defined 
#' within the model is positive-definite, but may require some additional 
#' thinking on the side of the user.
#' 
#' In \code{parameters}, one should provide a named list with instances 
#' \code{"alpha"}, \code{"beta"}, and \code{"gamma"}, each defining the 
#' respective parameters \eqn{\boldsymbol{\alpha}}, \eqn{B}, and \eqn{\Gamma}
#' of the model. Note that the dimensionalities of these parameters should 
#' match up and are actively checked when constructing this class. 
#' 
#' There are some important restrictions to take into account when defining the 
#' model:
#' \itemize{
#'   \item{The eigenvalues \eqn{\lambda_i} of \eqn{\Gamma} should all lie 
#'         between 0 and 1, or \eqn{\lambda_i \in [0, 1)}, a restriction
#'         that imposes exponential decay rather than sawtooth or more complex
#'         dynamics}
#'   \item{The covariance matrix \eqn{\Sigma} should be positive definite, as 
#'         explained above}
#' }
#' 
#' @param d Integer denoting the number of dimensions of the model. Defaults to 
#' \code{NA}, in which case this dimensionality is inferred from the parameters.
#' Note that if \code{d} and \code{k} are both defined while \code{parameters}
#' is left unspecified, then the model will automatically create an empty 
#' model of the specified dimensionality.
#' @param k Integer denoting the number of independent variables. Defaults to 
#' \code{NA}, in which case this dimensionality is inferred from the parameters.
#' @param parameters List containing the parameters relevant to a particular 
#' model instance. Defaults to \code{NULL}, creating an empty model with 
#' \eqn{d = 1} and \eqn{k = 1} (unless \code{d} and \code{k} are specified).
#' @param covariance Numeric matrix denoting the residual covariance of the 
#' model. Default to \code{NULL}, creating a matrix of \code{0}s with the 
#' dimensionality implied by \code{d}.
#' @param cholesky Logical denoting whether \code{covariance} is a 
#' lower-triangular decomposition matrix instead of an actual covariance matrix.
#' Defaults to \code{FALSE}.
#' 
#' @return Instance of \code{\link[discounting]{exponential-class}}
#' 
#' @examples 
#' exponential(
#'   d = 2,
#'   k = 2,
#'   parameters = list(
#'     "alpha" = numeric(2),
#'     "beta" = diag(2) * 2,
#'     "gamma" = diag(2) * 0.5
#'   ),
#'   covariance = diag(2)
#' )
#' 
#' exponential(
#'   d = 2,
#'   k = 2
#' )
#' 
#' @seealso 
#' \code{\link[discounting]{model-class}}
#' \code{\link[discounting]{exponential-class}}
#' 
#' @concept models
#' 
#' @export 
exponential <- function(d = NA, 
                        k = NA,
                        parameters = NULL, 
                        covariance = NULL,
                        cholesky = FALSE) {

    # If the parameters and covariances are NULL, and if the dimensionalities
    # are provided, then we return an empty exponential model of the speciifed
    # size.
    if(!is.na(d) & !is.na(k) & is.null(parameters) & is.null(covariance)) {
        # Create a new model and change its class to exponential. This ensures some
        # additional checks are performed
        .Object <- model(
            d = d,
            k = k,
            n = d + d * k + d^2 + d * (d + 1) / 2,
            parameters = list(
                "alpha" = numeric(d),
                "beta" = matrix(0, nrow = d, ncol = k),
                "gamma" = matrix(0, nrow = d, ncol = d)
            ),
            covariance = matrix(0, nrow = d, ncol = d)
        )
        class(.Object) <- "exponential"

        return(.Object)
    }
        
    # Check if the parameters are NULL. If so, then we invoke the default 
    # parameter set
    if(is.null(parameters)) {
        parameters <- list(
            "alpha" = 0,
            "beta" = matrix(0, nrow = 1, ncol = 1),
            "gamma" = matrix(0, nrow = 1, ncol = 1)
        )
    }

    # Check if the covariances are NULL. If so, then we invoke the default 
    # covariances
    if(is.null(covariance)) {
        covariance <- matrix(0, nrow = 1, ncol = 1)
    }

    # Check whether all parameters are defined in the list of parameters
    if(!all(c("alpha", "beta", "gamma") %in% names(parameters))) {
        stop(
            paste(
                "Not all parameters are defined in the list.",
                "Ensure that the list contains slots \"alpha\", \"beta\", and \"gamma\"."
            )
        )
    }

    # Check whether too many parameters are defined in the list. If so, delete 
    # them from the list
    if(length(names(parameters)) > 3) {
        warning(
            paste(
                "Too many different parameters provided to `parameters`.",
                "Deleting the redundant ones."
            )
        )

        idx <- names(parameters) %in% c("alpha", "beta", "gamma")
        parameters <- parameters[idx]
    }

    # Parameters should be of the correct type
    if(!is.matrix(parameters[["gamma"]]) & length(parameters[["gamma"]]) == 1) {
        warning("The parameter \"gamma\" should be a matrix: Changing type.")
        parameters[["gamma"]] <- as.matrix(parameters[["gamma"]])

    } else if(!is.matrix(parameters[["gamma"]])) {
        stop("The parameter \"gamma\" should be a matrix.")
    }

    if(!is.matrix(parameters[["beta"]])) {
        warning(
            paste(
                "The parameter \"beta\" should be a matrix:",
                "Changing type assuming a single independent variable."
            )
        )

        parameters[["beta"]] <- matrix(parameters[["beta"]], ncol = 1)
    }

    if(!is.matrix(covariance) & length(covariance) == 1) {
        warning("The argument \"covariance\" should be a matrix: Changing type.")
        covariance <- as.matrix(covariance)

    } else if(!is.matrix(covariance)) {
        stop("The argument \"covariance\" should be a matrix.")
    }

    # If the dimensionalities d and/or k are not defined, try to derive them 
    # from the parameters that were given.
    if(is.na(d)) {
        d <- length(parameters[["alpha"]])
    }

    if(is.na(k)) {
        k <- ncol(parameters[["beta"]])
    }

    # Check for inconsistencies in the parameter dimensions and whatever 
    # dimensionalities have been provided.
    if(length(parameters[["alpha"]]) != d) {
        stop("Dimensionality d is not in accord with the dimensionality of \"alpha\".")
    } 

    if(any(dim(parameters[["gamma"]]) != d)) {
        stop("Dimensionality d is not in accord with the dimensionality of \"gamma\".")
    }

    if(any(dim(parameters[["beta"]]) != c(d, k))) {
        stop("Dimensionalities d and/or k are not in accord with the dimensionalilty of \"beta\".")
    }

    # Check whether the covariance matrix needs to be derived through the 
    # Cholesky decomposition
    if(cholesky) {
        covariance <- covariance %*% t(covariance)
    }

    # Check eigenvalues of Gamma
    decomposed <- eigen(parameters[["gamma"]])
    if(any(decomposed$values < 0) | any(decomposed$values >= 1)) {
        stop("The eigenvalues of \"gamma\" should lie between 0 and 1.")
    }

    # Move the parameters around so that they follow a fixed structure
    parameters <- parameters[c("alpha", "beta", "gamma")]
    
    # Create a new model and change its class to exponential. This ensures some
    # additional checks are performed
    .Object <- model(
        d = d,
        k = k,
        n = d + d * k + d^2 + d * (d + 1) / 2,
        parameters = parameters,
        covariance = covariance
    )
    class(.Object) <- "exponential"

    return(.Object)
}

#' Quasi-hyperbolic Class
#' 
#' Class for the quasi-hyperbolic discounting model. Follows a similar structure 
#' to the \code{\link[discounting]{model-class}}.
#' 
#' @slot d Integer denoting the number of dimensions of the model
#' @slot k Integer denoting the number of independent variables
#' @slot n Integer denoting the number of parameters
#' @slot parameters List containing the parameters relevant to a particular 
#' model instance
#' @slot covariance Numeric matrix denoting the residual covariance of the 
#' model
#' 
#' @seealso 
#' \code{\link[discounting]{quasi_hyperbolic}}
#' 
#' @concept models
#' 
#' @export 
setClass(
    "quasi_hyperbolic",
    slots = c(
        d = "numeric",
        k = "numeric",
        n = "numeric",
        parameters = "list",
        covariance = "matrix"
    ),
    prototype = list(
        d = as.integer(1),
        k = as.integer(1), 
        n = 5, 
        parameters = list(
            "alpha" = 0,
            "beta" = matrix(0, nrow = 1, ncol = 1),
            "nu" = matrix(0, nrow = 1, ncol = 1),
            "kappa" = matrix(0, nrow = 1, ncol = 1)
        ),
        covariance = matrix(0, nrow = 1, ncol = 1)
    ),
    contains = "model"
)

#' Constructor for the \code{\link[discounting]{quasi_hyperbolic-class}}
#' 
#' Defines an instance of the \code{\link[discounting]{quasi_hyperbolic-class}}, 
#' that is the class defining the quasi-hyperbolic discounting model. For the 
#' mathematical equations and how to specify them in this constructor, users can 
#' look at the details. For more information on the model itself, see the 
#' vignette on the model definitions.
#' 
#' @details 
#' The quasi-hyperbolic discounting model assumes that the effect of stimuli on 
#' affect fades away at a quasi-hyperbolic rate, that is first decreasing by a 
#' certain proportion after the first iteration and then decreasing at an 
#' exponential rate. The model can be defined as:
#' 
#' \deqn{\boldsymbol{y}_t = \boldsymbol{\alpha} + \sum_{j = 0}^t N^j K^i(j) B
#' \boldsymbol{x}_{t - j} + \boldsymbol{\epsilon}_t}
#' 
#' where \eqn{i} is an indicator function that is \eqn{0} when \eqn{j = 0} and 
#' \eqn{1} otherwise, \eqn{\boldsymbol{\alpha}} is a \eqn{d}-dimensional vector 
#' representing the mean of the process \eqn{\boldsymbol{y}}, \eqn{N} and 
#' \eqn{K} are \eqn{d \times d} matrices containing the forgetting factors, 
#' determining how long the effect of the independent variables 
#' \eqn{\boldsymbol{x}} on the process \eqn{\boldsymbol{y}} lingers on and 
#' therefore determining the dynamics of the system, \eqn{B} is a 
#' \eqn{d \times k}matrix containing the slopes of the independent variables 
#' \eqn{\boldsymbol{x}}, and \eqn{\boldsymbol{\epsilon}} represents the 
#' residuals of the system. Within this package, we assume that:
#' 
#' \deqn{\boldsymbol{\epsilon} \overset{iid}{\sim} N(\boldsymbol{0}, \Sigma)}
#' 
#' where \eqn{\Sigma} is a \eqn{d \times d} matrix representing the residual 
#' covariance matrix. 
#' 
#' The quasi-hyperbolic discounting model can also be written as an instance of 
#' the \eqn{VARMAX(1, 1)}, so that:
#' 
#' \deqn{\boldsymbol{y}_t = (I_d - N) \boldsymbol{\alpha} + B \boldsymbol{x}_t
#' N (K - I_d) B \boldsymbol{x}_{t - 1} + N \boldsymbol{y}_{t - 1} - 
#' N \boldsymbol{\epsilon}_{t - 1} + \boldsymbol{\epsilon}_t}
#' 
#' where \eqn{I_d} is a \eqn{d \times d} identity matrix.
#'
#' Interestingly, in multiple dimensions (\eqn{d > 1}), there is an alternative 
#' definition of the quasi-hyperbolic discounting model, specifically one where 
#' the matrices \eqn{N} and \eqn{K} are flipped, so that:
#' 
#' \deqn{\boldsymbol{y}_t = \boldsymbol{\alpha} + \sum_{j = 0}^t \K^i(j) N^j B
#' \boldsymbol{x}_{t - j} + \boldsymbol{\epsilon}_t}
#' 
#' Its \eqn{VARMAX(1, 1)} representation then becomes:
#' 
#' <TO DO>
#' 
#' For simplicity, we only use the first definition of the quasi-hyperbolic model
#' within this package. 
#' 
#' To define the model, one should minimally define the parameters of the model
#' through \code{parameters} and \code{covariance}. In \code{covariance}, one 
#' either provides the \eqn{d \times d} residual covariance matrix \eqn{\Sigma}
#' (\code{cholesky = FALSE}) or a lower-triangular \eqn{d \times d} matrix 
#' \eqn{G} that represents part of the decomposition of this matrix 
#' (\code{cholesky = TRUE}), so that we can retrieve the covariance matrix as:
#' 
#' \deqn{\Sigma = G G^T}
#' 
#' The latter option ensures that the covariance matrix \eqn{\Sigma} defined 
#' within the model is positive-definite, but may require some additional 
#' thinking on the side of the user.
#' 
#' In \code{parameters}, one should provide a named list with instances 
#' \code{"alpha"}, \code{"beta"}, \code{"nu"}, and \code{"kappa"}, each defining 
#' the respective parameters \eqn{\boldsymbol{\alpha}}, \eqn{B}, \eqn{N} and 
#' \eqn{K} of the model. Note that the dimensionalities of these parameters 
#' should match up and are actively checked when constructing this class. 
#' 
#' There are some important restrictions to take into account when defining the 
#' model:
#' \itemize{
#'   \item{The eigenvalues \eqn{\lambda_i} of \eqn{N} and \eqn{K} should
#'         all lie between 0 and 1, or \eqn{\lambda_i \in [0, 1)}, a restriction
#'         that imposes exponential decay rather than sawtooth or more complex
#'         dynamics}
#'   \item{The covariance matrix \eqn{\Sigma} should be positive definite, as 
#'         explained above}
#' }
#' 
#' @param d Integer denoting the number of dimensions of the model. Defaults to 
#' \code{NA}, in which case this dimensionality is inferred from the parameters.
#' Note that if \code{d} and \code{k} are both defined while \code{parameters}
#' is left unspecified, then the model will automatically create an empty 
#' model of the specified dimensionality.
#' @param k Integer denoting the number of independent variables. Defaults to 
#' \code{NA}, in which case this dimensionality is inferred from the parameters.
#' @param parameters List containing the parameters relevant to a particular 
#' model instance. Defaults to \code{NULL}, creating an empty model with 
#' \eqn{d = 1} and \eqn{k = 1} (unless \code{d} and \code{k} are specified).
#' @param covariance Numeric matrix denoting the residual covariance of the 
#' model. Default to \code{NULL}, creating a matrix of \code{0}s with the 
#' dimensionality implied by \code{d}.
#' @param cholesky Logical denoting whether \code{covariance} is a 
#' lower-triangular decomposition matrix instead of an actual covariance matrix.
#' Defaults to \code{FALSE}.
#' 
#' @return Instance of \code{\link[discounting]{quasi_hyperbolic-class}}
#' 
#' @examples 
#' quasi_hyperbolic(
#'   d = 2,
#'   k = 2,
#'   parameters = list(
#'     "alpha" = numeric(2),
#'     "beta" = diag(2) * 2,
#'     "nu" = diag(2) * 0.5,
#'     "kappa" = diag(2) * 0.75
#'   ),
#'   covariance = diag(2)
#' )
#' 
#' quasi_hyperbolic(
#'   d = 2,
#'   k = 2
#' )
#' 
#' @seealso 
#' \code{\link[discounting]{model-class}}
#' \code{\link[discounting]{exponential-class}}
#' \code{\link[discounting]{quasi_hyperbolic-class}}
#' 
#' @concept models
#' 
#' @export 
quasi_hyperbolic <- function(d = NA, 
                             k = NA,
                             parameters = NULL, 
                             covariance = NULL,
                             cholesky = FALSE) {

    # If the parameters and covariances are NULL, and if the dimensionalities
    # are provided, then we return an empty exponential model of the speciifed
    # size.
    if(!is.na(d) & !is.na(k) & is.null(parameters) & is.null(covariance)) {
        # Create a new model and change its class to exponential. This ensures some
        # additional checks are performed
        .Object <- model(
            d = d,
            k = k,
            n = d + d * k + 2 * d^2 + d * (d + 1) / 2,
            parameters = list(
                "alpha" = numeric(d),
                "beta" = matrix(0, nrow = d, ncol = k),
                "nu" = matrix(0, nrow = d, ncol = d),
                "kappa" = matrix(0, nrow = d, ncol = d)
            ),
            covariance = matrix(0, nrow = d, ncol = d)
        )
        class(.Object) <- "quasi_hyperbolic"

        return(.Object)
    }
        
    # Check if the parameters are NULL. If so, then we invoke the default 
    # parameter set
    if(is.null(parameters)) {
        parameters <- list(
            "alpha" = 0,
            "beta" = matrix(0, nrow = 1, ncol = 1),
            "nu" = matrix(0, nrow = 1, ncol = 1),
            "kappa" = matrix(0, nrow = 1, ncol = 1)
        )
    }

    # Check if the covariances are NULL. If so, then we invoke the default 
    # covariances
    if(is.null(covariance)) {
        covariance <- matrix(0, nrow = 1, ncol = 1)
    }
        
    # Check whether all parameters are defined in the list of parameters
    if(!all(c("alpha", "beta", "nu", "kappa") %in% names(parameters))) {
        stop(
            paste(
                "Not all parameters are defined in the list.",
                "Ensure that the list contains slots \"alpha\", \"beta\", \"nu\", and \"kappa\"."
            )
        )
    }

    # Check whether too many parameters are defined in the list. If so, delete 
    # them from the list
    if(length(names(parameters)) > 4) {
        warning(
            paste(
                "Too many different parameters provided to `parameters`.",
                "Deleting the redundant ones."
            )
        )

        idx <- names(parameters) %in% c("alpha", "beta", "nu", "kappa")
        parameters <- parameters[idx]
    }

    # Parameters should be of the correct type
    if(!is.matrix(parameters[["nu"]]) & length(parameters[["nu"]]) == 1) {
        warning("The parameter \"nu\" should be a matrix: Changing type.")
        parameters[["nu"]] <- as.matrix(parameters[["nu"]])

    } else if(!is.matrix(parameters[["nu"]])) {
        stop("The parameter \"nu\" should be a matrix.")
    }

    if(!is.matrix(parameters[["kappa"]]) & length(parameters[["kappa"]]) == 1) {
        warning("The parameter \"kappa\" should be a matrix: Changing type.")
        parameters[["kappa"]] <- as.matrix(parameters[["kappa"]])

    } else if(!is.matrix(parameters[["kappa"]])) {
        stop("The parameter \"kappa\" should be a matrix.")
    }

    if(!is.matrix(parameters[["beta"]])) {
        warning(
            paste(
                "The parameter \"beta\" should be a matrix:",
                "Changing type assuming a single independent variable."
            )
        )

        parameters[["beta"]] <- matrix(parameters[["beta"]], ncol = 1)
    }

    if(!is.matrix(covariance) & length(covariance) == 1) {
        warning("The argument \"covariance\" should be a matrix: Changing type.")
        covariance <- as.matrix(covariance)

    } else if(!is.matrix(covariance)) {
        stop("The argument \"covariance\" should be a matrix.")
    }

    # If the dimensionalities d and/or k are not defined, try to derive them 
    # from the parameters that were given.
    if(is.na(d)) {
        d <- length(parameters[["alpha"]])
    }

    if(is.na(k)) {
        k <- ncol(parameters[["beta"]])
    }

    # Check for inconsistencies in the parameter dimensions and whatever 
    # dimensionalities have been provided.
    if(length(parameters[["alpha"]]) != d) {
        stop("Dimensionality d is not in accord with the dimensionality of \"alpha\".")
    } 

    if(any(dim(parameters[["nu"]]) != d)) {
        stop("Dimensionality d is not in accord with the dimensionality of \"nu\".")
    }

    if(any(dim(parameters[["kappa"]]) != d)) {
        stop("Dimensionality d is not in accord with the dimensionality of \"kappa\".")
    }

    if(any(dim(parameters[["beta"]]) != c(d, k))) {
        stop("Dimensionalities d and/or k are not in accord with the dimensionalilty of \"beta\".")
    }

    # Check whether the covariance matrix needs to be derived through the 
    # Cholesky decomposition
    if(cholesky) {
        covariance <- covariance %*% t(covariance)
    }

    # Check eigenvalues of N and K
    decomposed <- eigen(parameters[["nu"]])
    if(any(decomposed$values < 0) | any(decomposed$values >= 1)) {
        stop("The eigenvalues of \"nu\" should lie between 0 and 1.")
    }

    decomposed <- eigen(parameters[["kappa"]])
    if(any(decomposed$values < 0) | any(decomposed$values >= 1)) {
        stop("The eigenvalues of \"kappa\" should lie between 0 and 1.")
    }

    # Move the parameters around so that they follow a fixed structure
    parameters <- parameters[c("alpha", "beta", "nu", "kappa")]
    
    # Create a new model and change its class to quasi_hyperbolic. This ensures 
    # some additional checks are performed
    .Object <- model(
        d = d,
        k = k,
        n = d + d * k + 2 * d^2 + d * (d + 1) / 2,
        parameters = parameters,
        covariance = covariance
    )
    class(.Object) <- "quasi_hyperbolic"

    return(.Object)
}

#' Double-exponential Class
#' 
#' Class for the double-exponential discounting model. Follows a similar 
#' structure to the \code{\link[discounting]{model-class}}.
#' 
#' @slot d Integer denoting the number of dimensions of the model
#' @slot k Integer denoting the number of independent variables
#' @slot n Integer denoting the number of parameters
#' @slot parameters List containing the parameters relevant to a particular 
#' model instance
#' @slot covariance Numeric matrix denoting the residual covariance of the 
#' model
#' 
#' @seealso 
#' \code{\link[discounting]{double_exponential}}
#' 
#' @concept models
#' 
#' @export 
setClass(
    "double_exponential",
    slots = c(
        d = "numeric",
        k = "numeric",
        n = "numeric",
        parameters = "list",
        covariance = "matrix"
    ),
    prototype = list(
        d = as.integer(1),
        k = as.integer(1), 
        n = 6,
        parameters = list(
            "alpha" = 0,
            "beta" = matrix(0, nrow = 1, ncol = 1),
            "omega" = 0.5,
            "gamma" = matrix(0, nrow = 1, ncol = 1),
            "nu" = matrix(0, nrow = 1, ncol = 1)
        ),
        covariance = matrix(0, nrow = 1, ncol = 1)
    ),
    contains = "model"
)

#' Constructor for the \code{\link[discounting]{double_exponential-class}}
#' 
#' Defines an instance of the \code{\link[discounting]{double_exponential-class}}, 
#' that is the class defining the double-exponential discounting model. For the 
#' mathematical equations and how to specify them in this constructor, users can 
#' look at the details. For more information on the model itself, see the 
#' vignette on the model definitions.
#' 
#' @details 
#' The double-exponential discounting model assumes that the effect of stimuli on 
#' affect fades away at an exponential rate as constructed through two processes,
#' one representing longer and the other slower discounting rates, where each 
#' process' effect is accounted for through a weighted sum. The model can be 
#' defined as:
#' 
#' \deqn{\boldsymbol{y}_t = \boldsymbol{\alpha} + \sum_{j = 0}^t \left( 
#' \omega \Gamma^j + (1 - \omega) N^j \right) B \boldsymbol{x}_{t - j} + 
#' \boldsymbol{\epsilon}_t}
#' 
#' where \eqn{\boldsymbol{\alpha}} is a \eqn{d}-dimensional vector 
#' representing the mean of the process \eqn{\boldsymbol{y}}, \eqn{\Gamma} and 
#' \eqn{N} are \eqn{d \times d} matrices containing the forgetting factors, 
#' determining how long the effect of the independent variables 
#' \eqn{\boldsymbol{x}} on the process \eqn{\boldsymbol{y}} lingers on and 
#' therefore determining the dynamics of the system, \eqn{\omega \in [0, 0.5]}
#' determines the strength with which \eqn{\Gamma} and \eqn{N} influence the 
#' discounting process, \eqn{B} is a \eqn{d \times k}matrix containing the 
#' slopes of the independent variables \eqn{\boldsymbol{x}}, and 
#' \eqn{\boldsymbol{\epsilon}} represents the residuals of the system. 
#' Within this package, we assume that:
#' 
#' \deqn{\boldsymbol{\epsilon} \overset{iid}{\sim} N(\boldsymbol{0}, \Sigma)}
#' 
#' where \eqn{\Sigma} is a \eqn{d \times d} matrix representing the residual 
#' covariance matrix. 
#' 
#' To define the model, one should minimally define the parameters of the model
#' through \code{parameters} and \code{covariance}. In \code{covariance}, one 
#' either provides the \eqn{d \times d} residual covariance matrix \eqn{\Sigma}
#' (\code{cholesky = FALSE}) or a lower-triangular \eqn{d \times d} matrix 
#' \eqn{G} that represents part of the decomposition of this matrix 
#' (\code{cholesky = TRUE}), so that we can retrieve the covariance matrix as:
#' 
#' \deqn{\Sigma = G G^T}
#' 
#' The latter option ensures that the covariance matrix \eqn{\Sigma} defined 
#' within the model is positive-definite, but may require some additional 
#' thinking on the side of the user.
#' 
#' In \code{parameters}, one should provide a named list with instances 
#' \code{"alpha"}, \code{"beta"}, \code{"omega"}, \code{"gamma"}, and 
#' \code{"nu"}, each defining the respective parameters 
#' \eqn{\boldsymbol{\alpha}}, \eqn{B}, \eqn{\omega}, \eqn{\Gamma} and \eqn{N} 
#' of the model. Note that the dimensionalities of these parameters should match 
#' up and are actively checked when constructing this class. 
#' 
#' There are some important restrictions to take into account when defining the 
#' model:
#' \itemize{
#'   \item{The eigenvalues \eqn{\lambda_i} of \eqn{\Gamma} and \eqn{N} should
#'         all lie between 0 and 1, or \eqn{\lambda_i \in [0, 1)}, a restriction
#'         that imposes exponential decay rather than sawtooth or more complex
#'         dynamics. We furthermore restrict the average eigenvalues 
#'         \eqn{\lambda_i} of \eqn{\Gamma} < \eqn{N}, ensuring the latter 
#'         on average represents long-term memory processes.}
#'   \item{The weight \eqn{\omega} should lie between 0 and 1, or 
#'         \eqn{\omega \in [0, 1]}}
#'   \item{The covariance matrix \eqn{\Sigma} should be positive definite, as 
#'         explained above}
#' }
#' 
#' @param d Integer denoting the number of dimensions of the model. Defaults to 
#' \code{NA}, in which case this dimensionality is inferred from the parameters.
#' Note that if \code{d} and \code{k} are both defined while \code{parameters}
#' is left unspecified, then the model will automatically create an empty 
#' model of the specified dimensionality.
#' @param k Integer denoting the number of independent variables. Defaults to 
#' \code{NA}, in which case this dimensionality is inferred from the parameters.
#' @param parameters List containing the parameters relevant to a particular 
#' model instance. Defaults to \code{NULL}, creating an empty model with 
#' \eqn{d = 1} and \eqn{k = 1} (unless \code{d} and \code{k} are specified).
#' @param covariance Numeric matrix denoting the residual covariance of the 
#' model. Default to \code{NULL}, creating a matrix of \code{0}s with the 
#' dimensionality implied by \code{d}.
#' @param cholesky Logical denoting whether \code{covariance} is a 
#' lower-triangular decomposition matrix instead of an actual covariance matrix.
#' Defaults to \code{FALSE}.
#' 
#' @return Instance of \code{\link[discounting]{double_exponential-class}}. 
#' Note that if the eigenvalues of \eqn{\Gamma} are larger than those of \eqn{N}, 
#' the two are switched in order and \eqn{\omega} is adjusted to fit this switch
#' 
#' @examples 
#' double_exponential(
#'   d = 2,
#'   k = 2,
#'   parameters = list(
#'     "alpha" = numeric(2),
#'     "beta" = diag(2) * 2,
#'     "omega" = 0.25,
#'     "gamma" = diag(2) * 0.5,
#'     "nu" = diag(2) * 0.75
#'   ),
#'   covariance = diag(2)
#' )
#' 
#' double_exponential(
#'   d = 2,
#'   k = 2
#' )
#' 
#' @seealso 
#' \code{\link[discounting]{model-class}}
#' \code{\link[discounting]{exponential-class}}
#' \code{\link[discounting]{quasi_hyperbolic-class}}
#' \code{\link[discounting]{double_exponential-class}}
#' 
#' @concept models
#' 
#' @export 
double_exponential <- function(d = NA, 
                               k = NA,
                               parameters = NULL, 
                               covariance = NULL,
                               cholesky = FALSE) {
    
    # If the parameters and covariances are NULL, and if the dimensionalities
    # are provided, then we return an empty exponential model of the speciifed
    # size.
    if(!is.na(d) & !is.na(k) & is.null(parameters) & is.null(covariance)) {
        # Create a new model and change its class to exponential. This ensures some
        # additional checks are performed
        .Object <- model(
            d = d,
            k = k,
            n = d + d * k + 1 + 2 * d^2 + d * (d + 1) / 2,
            parameters = list(
                "alpha" = numeric(d),
                "beta" = matrix(0, nrow = d, ncol = k),
                "omega" = 0,
                "gamma" = matrix(0, nrow = d, ncol = d),
                "nu" = matrix(0, nrow = d, ncol = d)
            ),
            covariance = matrix(0, nrow = d, ncol = d)
        )
        class(.Object) <- "double_exponential"

        return(.Object)
    }
        
    # Check if the parameters are NULL. If so, then we invoke the default 
    # parameter set
    if(is.null(parameters)) {
        parameters <- list(
            "alpha" = 0,
            "beta" = matrix(0, nrow = 1, ncol = 1),
            "omega" = 0.5,
            "gamma" = matrix(0, nrow = 1, ncol = 1),
            "nu" = matrix(0, nrow = 1, ncol = 1)
        )
    }

    # Check if the covariances are NULL. If so, then we invoke the default 
    # covariances
    if(is.null(covariance)) {
        covariance <- matrix(0, nrow = 1, ncol = 1)
    }

    # Check whether all parameters are defined in the list of parameters
    if(!all(c("alpha", "beta", "omega", "gamma", "nu") %in% names(parameters))) {
        stop(
            paste(
                "Not all parameters are defined in the list.",
                "Ensure that the list contains slots",
                "\"alpha\", \"beta\", \"omega\", \"gamma\", and \"nu\"."
            )
        )
    }

    # Check whether too many parameters are defined in the list. If so, delete 
    # them from the list
    if(length(names(parameters)) > 5) {
        warning(
            paste(
                "Too many different parameters provided to `parameters`.",
                "Deleting the redundant ones."
            )
        )

        idx <- names(parameters) %in% c("alpha", "beta", "omega", "gamma", "nu")
        parameters <- parameters[idx]
    }

    # Parameters should be of the correct type
    if(!is.numeric(parameters[["omega"]])) {
        stop("The parameter \"omega\" should be numeric.")
    }

    if(length(parameters[["omega"]]) > 1) {
        warning(
            paste(
                "The parameter \"omega\" has received too many values.",
                "Using the first one in the vector."
            )
        )

        parameters[["omega"]] <- parameters[["omega"]][1]
    }

    if(!is.matrix(parameters[["gamma"]]) & length(parameters[["gamma"]]) == 1) {
        warning("The parameter \"gamma\" should be a matrix: Changing type.")
        parameters[["gamma"]] <- as.matrix(parameters[["gamma"]])

    } else if(!is.matrix(parameters[["gamma"]])) {
        stop("The parameter \"gamma\" should be a matrix.")
    }

    if(!is.matrix(parameters[["nu"]]) & length(parameters[["nu"]]) == 1) {
        warning("The parameter \"nu\" should be a matrix: Changing type.")
        parameters[["nu"]] <- as.matrix(parameters[["nu"]])

    } else if(!is.matrix(parameters[["nu"]])) {
        stop("The parameter \"nu\" should be a matrix.")
    }

    if(!is.matrix(parameters[["beta"]])) {
        warning(
            paste(
                "The parameter \"beta\" should be a matrix:",
                "Changing type assuming a single independent variable."
            )
        )

        parameters[["beta"]] <- matrix(parameters[["beta"]], ncol = 1)
    }

    if(!is.matrix(covariance) & length(covariance) == 1) {
        warning("The argument \"covariance\" should be a matrix: Changing type.")
        covariance <- as.matrix(covariance)

    } else if(!is.matrix(covariance)) {
        stop("The argument \"covariance\" should be a matrix.")
    }

    # If the dimensionalities d and/or k are not defined, try to derive them 
    # from the parameters that were given.
    if(is.na(d)) {
        d <- length(parameters[["alpha"]])
    }

    if(is.na(k)) {
        k <- ncol(parameters[["beta"]])
    }

    # Check for inconsistencies in the parameter dimensions and whatever 
    # dimensionalities have been provided.
    if(length(parameters[["alpha"]]) != d) {
        stop("Dimensionality d is not in accord with the dimensionality of \"alpha\".")
    } 

    if(any(dim(parameters[["gamma"]]) != d)) {
        stop("Dimensionality d is not in accord with the dimensionality of \"gamma\".")
    }

    if(any(dim(parameters[["nu"]]) != d)) {
        stop("Dimensionality d is not in accord with the dimensionality of \"nu\".")
    }

    if(any(dim(parameters[["beta"]]) != c(d, k))) {
        stop("Dimensionalities d and/or k are not in accord with the dimensionalilty of \"beta\".")
    }

    # Check whether the covariance matrix needs to be derived through the 
    # Cholesky decomposition
    if(cholesky) {
        covariance <- covariance %*% t(covariance)
    }

    # Check eigenvalues of \Gamma and N
    decomposed_1 <- eigen(parameters[["gamma"]])
    if(any(decomposed_1$values < 0) | any(decomposed_1$values >= 1)) {
        stop("The eigenvalues of \"gamma\" should lie between 0 and 1.")
    }

    decomposed_2 <- eigen(parameters[["nu"]])
    if(any(decomposed_2$values < 0) | any(decomposed_2$values >= 1)) {
        stop("The eigenvalues of \"nu\" should lie between 0 and 1.")
    }

    # Check whether \omega falls within bounds
    if(parameters[["omega"]] < 0 | parameters[["omega"]] > 1) {
        stop("The parameter \"omega\" should lie between 0 and 1.")
    }

    # Check whether the average eigenvalues of \Gamma are smaller than those of 
    # N. If not, we switch them and adjust \omega accordingly
    if(mean(decomposed_1$values) > mean(decomposed_2$values)) {
        warning(
            "The average eigenvalues of \"gamma\" are larger than those of",
            "\"nu\".",
            "Switching the two and adjusting \"omega\" accordingly."
        )

        gamma <- parameters[["gamma"]]
        parameters[["gamma"]] <- parameters[["nu"]]
        parameters[["nu"]] <- gamma
        parameters[["omega"]] <- 1 - parameters[["omega"]]
    }

    # Move the parameters around so that they follow a fixed structure
    parameters <- parameters[c("alpha", "beta", "omega", "gamma", "nu")]
    
    # Create a new model and change its class to double_exponential. This ensures 
    # some additional checks are performed
    .Object <- model(
        d = d,
        k = k,
        n = d + d * k + 1 + 2 * d^2 + d * (d + 1) / 2,
        parameters = parameters,
        covariance = covariance
    )
    class(.Object) <- "double_exponential"

    return(.Object)
}

#' Distributed Lag Class
#' 
#' Class for the distributed lag model. Follows a similar structure to the 
#' \code{\link[discounting]{model-class}}.
#' 
#' @slot d Integer denoting the number of dimensions of the model
#' @slot k Integer denoting the number of independent variables
#' @slot n Integer denoting the number of parameters
#' @slot lag Integer denoting the number of lags in the model. Having lag at 
#' `0` is equivalent a linear regression with no lagged covariates.
#' @slot parameters List containing the parameters relevant to a particular 
#' model instance
#' @slot covariance Numeric matrix denoting the residual covariance of the 
#' model
#' 
#' @seealso 
#' \code{\link[discounting]{distributed_lag}}
#' 
#' @concept models
#' 
#' @export 
setClass(
    "distributed_lag",
    slots = c(
        d = "numeric",
        k = "numeric",
        n = "numeric",
        lag = "numeric",
        parameters = "list",
        covariance = "matrix"
    ),
    prototype = list(
        d = as.integer(1),
        k = as.integer(1), 
        n = 3,
        lag = as.integer(0),
        parameters = list(
            "alpha" = 0,
            "beta" = matrix(0, nrow = 1, ncol = 1)
        ),
        covariance = matrix(0, nrow = 1, ncol = 1)
    ),
    contains = "model"
)

#' Constructor for the \code{\link[discounting]{distributed_lag-class}}
#' 
#' Defines an instance of the \code{\link[discounting]{distributed_lag-class}}, 
#' that is the class defining the distributed lag model. For the mathematical 
#' equations and how to specify them in this constructor, users can look at the
#' details. For more information on the model itself, see the 
#' vignette on the model definitions.
#' 
#' @details 
#' Compared to the discounting models defined in this package, the distributed 
#' lag model is a completely free model, assuming that the stimuli have an effect
#' that lasts until a particular `lag` is reached, after which the effect 
#' reduces to zero. Before that lag, the model allows for complete flexibility in
#' the effect the stimuli may have on current affect, therefore not restricting
#' potential decay of such influence to a particular shape (unlike the 
#' discounting models). The model can be defined as:
#' 
#' \deqn{\boldsymbol{y}_t = \boldsymbol{\alpha} + \sum_{j = 0}^t B_j 
#' \boldsymbol{x}_{t - j} + \boldsymbol{\epsilon}_t}
#' 
#' where \eqn{\boldsymbol{\alpha}} is a \eqn{d}-dimensional vector 
#' representing the mean of the process \eqn{\boldsymbol{y}}, \eqn{B_j} is a 
#' \eqn{d \times k} matrix containing the slopes of the independent variables 
#' \eqn{\boldsymbol{x}} at time \eqn{t - j}, and \eqn{\boldsymbol{\epsilon}} 
#' represents the residuals of the system. Within this package, we assume that:
#' 
#' \deqn{\boldsymbol{\epsilon} \overset{iid}{\sim} N(\boldsymbol{0}, \Sigma)}
#' 
#' where \eqn{\Sigma} is a \eqn{d \times d} matrix representing the residual 
#' covariance matrix. 
#' 
#' To define the model, one should minimally define the parameters of the model
#' through \code{parameters} and \code{covariance}. In \code{covariance}, one 
#' either provides the \eqn{d \times d} residual covariance matrix \eqn{\Sigma}
#' (\code{cholesky = FALSE}) or a lower-triangular \eqn{d \times d} matrix 
#' \eqn{G} that represents part of the decomposition of this matrix 
#' (\code{cholesky = TRUE}), so that we can retrieve the covariance matrix as:
#' 
#' \deqn{\Sigma = G G^T}
#' 
#' The latter option ensures that the covariance matrix \eqn{\Sigma} defined 
#' within the model is positive-definite, but may require some additional 
#' thinking on the side of the user.
#' 
#' In \code{parameters}, one should provide a named list with instances 
#' \code{"alpha"} and \code{"beta"}, each defining the respective parameters 
#' \eqn{\boldsymbol{\alpha}} and \eqn{B}, where:
#' 
#' \deqn{B = \left[ B_0, B_1, \cdots, B_{lag} \right]}
#' 
#' In other words, the provided value to \eqn{"beta"} is a 
#' \eqn{d \times (lag + 1) * k} matrix, ordering the slopes in function of 
#' lag and independent variables. For example, for a model with \eqn{d = 2}, 
#' \eqn{k = 2}, and \code{lag = 1}, the \eqn{B} matrix is defined as:
#' 
#' \deqn{B = 
#'  \begin{bmatrix} 
#'      \beta_{1, 1, 0} & \beta_{1, 2, 0} & \beta_{1, 1, 1} & \beta_{1, 2, 1} \\
#'      \beta_{2, 1, 0} & \beta_{2, 2, 0} & \beta_{2, 1, 1} & \beta_{2, 2, 1} 
#'  \end{bmatrix}
#' }
#' 
#' where \eqn{\beta_{i, j, l}} denotes the slope of the independent variable 
#' \eqn{j} on the dependent variable \eqn{i} at lag \eqn{l}. 
#' 
#' There are some important restrictions to take into account when defining the 
#' model:
#' \itemize{
#'   \item{The covariance matrix \eqn{\Sigma} should be positive definite, as 
#'         explained above}
#' }
#' 
#' @param d Integer denoting the number of dimensions of the model. Defaults to 
#' \code{NA}, in which case this dimensionality is inferred from the parameters.
#' Note that if \code{d} and \code{k} are both defined while \code{parameters}
#' is left unspecified, then the model will automatically create an empty 
#' model of the specified dimensionality.
#' @param k Integer denoting the number of independent variables. Defaults to 
#' \code{NA}, in which case this dimensionality is inferred from the parameters.
#' @param lag Integer denoting the number of lags in the model. Having lag at 
#' `0` is equivalent a linear regression with no lagged covariates. Defaults to
#' `0`.
#' @param parameters List containing the parameters relevant to a particular 
#' model instance. Defaults to \code{NULL}, creating an empty model with 
#' \eqn{d = 1} and \eqn{k = 1} (unless \code{d} and \code{k} are specified).
#' @param covariance Numeric matrix denoting the residual covariance of the 
#' model. Default to \code{NULL}, creating a matrix of \code{0}s with the 
#' dimensionality implied by \code{d}.
#' @param cholesky Logical denoting whether \code{covariance} is a 
#' lower-triangular decomposition matrix instead of an actual covariance matrix.
#' Defaults to \code{FALSE}.
#' 
#' @return Instance of \code{\link[discounting]{double_exponential-class}}. 
#' Note that if the eigenvalues of \eqn{\Gamma} are larger than those of \eqn{N}, 
#' the two are switched in order and \eqn{\omega} is adjusted to fit this switch
#' 
#' @examples 
#' distributed_lag(
#'   d = 2,
#'   k = 2,
#'   lag = 1,
#'   parameters = list(
#'     "alpha" = numeric(2),
#'     "beta" = cbind(
#'        diag(2) * 2,
#'        diag(2) * 1
#'     )
#'   ),
#'   covariance = diag(2)
#' )
#' 
#' distributed_lag(
#'   d = 2,
#'   k = 2,
#'   lag = 1
#' )
#' 
#' @seealso 
#' \code{\link[discounting]{model-class}}
#' \code{\link[discounting]{exponential-class}}
#' \code{\link[discounting]{quasi_hyperbolic-class}}
#' \code{\link[discounting]{double_exponential-class}}
#' \code{\link[discounting]{distributed_lag-class}}
#' 
#' @concept models
#' 
#' @export 
distributed_lag <- function(d = NA, 
                            k = NA,
                            lag = 0,
                            parameters = NULL, 
                            covariance = NULL,
                            cholesky = FALSE) {
    
    # If the parameters and covariances are NULL, and if the dimensionalities
    # are provided, then we return an empty exponential model of the speciifed
    # size.
    if(!is.na(d) & !is.na(k) & is.null(parameters) & is.null(covariance)) {
        # Create a new model and change its class to distributed_lag. This ensures 
        # some additional checks are performed
        .Object <- model(
            d = d,
            k = k,
            n = d + d * k * (lag + 1) + d * (d + 1) / 2,
            parameters = list(
                "alpha" = numeric(d),
                "beta" = matrix(0, nrow = d, ncol = k * (lag + 1))
            ),
            covariance = matrix(0, nrow = d, ncol = d)
        )
        class(.Object) <- "distributed_lag"
        
        .Object@lag <- lag

        return(.Object)
    }
        
    # Check if the parameters are NULL. If so, then we invoke the default 
    # parameter set
    if(is.null(parameters)) {
        parameters <- list(
            "alpha" = 0,
            "beta" = matrix(0, nrow = 1, ncol = 1)
        )
    }

    # Check if the covariances are NULL. If so, then we invoke the default 
    # covariances
    if(is.null(covariance)) {
        covariance <- matrix(0, nrow = 1, ncol = 1)
    }

    # Check whether all parameters are defined in the list of parameters
    if(!all(c("alpha", "beta") %in% names(parameters))) {
        stop(
            paste(
                "Not all parameters are defined in the list.",
                "Ensure that the list contains slots",
                "\"alpha\" and \"beta\"."
            )
        )
    }

    # Check whether too many parameters are defined in the list. If so, delete 
    # them from the list
    if(length(names(parameters)) > 2) {
        warning(
            paste(
                "Too many different parameters provided to `parameters`.",
                "Deleting the redundant ones."
            )
        )

        idx <- names(parameters) %in% c("alpha", "beta")
        parameters <- parameters[idx]
    }

    # Parameter should be of the correct type
    if(!is.matrix(parameters[["beta"]])) {
        warning(
            paste(
                "The parameter \"beta\" should be a matrix:",
                "Changing type assuming a single independent variable."
            )
        )

        parameters[["beta"]] <- matrix(parameters[["beta"]], ncol = 1)
    }

    if(!is.matrix(covariance) & length(covariance) == 1) {
        warning("The argument \"covariance\" should be a matrix: Changing type.")
        covariance <- as.matrix(covariance)

    } else if(!is.matrix(covariance)) {
        stop("The argument \"covariance\" should be a matrix.")
    }

    # If the dimensionalities d and/or k are not defined, try to derive them 
    # from the parameters that were given.
    if(is.na(d)) {
        d <- length(parameters[["alpha"]])
    }

    if(is.na(k)) {
        k <- ncol(parameters[["beta"]]) / (lag + 1)
    }

    # Check for inconsistencies in the parameter dimensions and whatever
    # dimensionalities have been provided.
    if(length(parameters[["alpha"]]) != d) {
        stop("Dimensionality d is not in accord with the dimensionality of \"alpha\".")
    }

    if(any(dim(parameters[["beta"]]) != c(d, k * (lag + 1)))) {
        stop("Dimensionalities d and/or k are not in accord with the dimensionalilty of \"beta\".")
    }

    # Check whether the covariance matrix needs to be derived through the 
    # Cholesky decomposition
    if(cholesky) {
        covariance <- covariance %*% t(covariance)
    }

    # Move the parameters around so that they follow a fixed structure
    parameters <- parameters[c("alpha", "beta")]
    
    # Create a new model and change its class to distributed_lag. This ensures 
    # some additional checks are performed
    .Object <- model(
        d = d,
        k = k,
        n = d + d * k * (lag + 1) + d * (d + 1) / 2,
        parameters = parameters,
        covariance = covariance
    )
    class(.Object) <- "distributed_lag"

    .Object@lag <- lag

    return(.Object)
}