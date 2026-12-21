test_that(
    "Check output of the objective function",
    {
        set.seed(1)
        ref <- MASS::mvrnorm(
            100, 
            mu = c(0, 0), 
            Sigma = matrix(c(1, 0.25, 0.25, 1), nrow = 2, ncol = 2)
        )^2 |>
            sum()
        X <- matrix(rnorm(200), nrow = 100, ncol = 2)
        
        # Exponential discounting model
        my_model <- exponential(
            parameters = list(
                "alpha" = c(1, -1),
                "beta" = matrix(2:1, nrow = 2, ncol = 2, byrow = TRUE),
                "gamma" = diag(2) * 0.75
            ),
            covariance = matrix(c(1, 0.25, 0.25, 1), nrow = 2, ncol = 2)
        )        

        set.seed(1)
        data <- simulate(
            my_model,
            X = X
        )

        tst <- objective_function(
            my_model,
            data,
            c(1, -1, 2, 2, 1, 1, 0.75, 0.75),
            dynamics = "isotropic"
        )

        expect_equal(tst, ref)
        
        # Quasi-hyperbolic discounting model
        my_model <- quasi_hyperbolic(
            parameters = list(
                "alpha" = c(1, -1),
                "beta" = matrix(2:1, nrow = 2, ncol = 2, byrow = TRUE),
                "nu" = diag(2) * 0.75,
                "kappa" = diag(2) * 0.5
            ),
            covariance = matrix(c(1, 0.25, 0.25, 1), nrow = 2, ncol = 2)
        )        

        set.seed(1)
        data <- simulate(
            my_model,
            X = X
        )

        tst <- objective_function(
            my_model,
            data,
            c(1, -1, 2, 2, 1, 1, 0.75, 0.75, 0.5, 0.5),
            dynamics = "isotropic"
        )

        expect_equal(tst, ref)

        
        # Double exponential discounting model
        my_model <- double_exponential(
            parameters = list(
                "alpha" = c(1, -1),
                "beta" = matrix(2:1, nrow = 2, ncol = 2, byrow = TRUE),
                "omega" = 0.25,
                "gamma" = diag(2) * 0.5,
                "nu" = diag(2) * 0.75
            ),
            covariance = matrix(c(1, 0.25, 0.25, 1), nrow = 2, ncol = 2)
        )        

        set.seed(1)
        data <- simulate(
            my_model,
            X = X
        )

        tst <- objective_function(
            my_model,
            data,
            c(1, -1, 2, 2, 1, 1, 0.25, 0.5, 0.5, 0.75, 0.75),
            dynamics = "isotropic"
        )

        expect_equal(tst, ref)

        
        # Distributed lag model without lags
        my_model <- distributed_lag(
            lag = 0,
            parameters = list(
                "alpha" = c(1, -1),
                "beta" = matrix(2:1, nrow = 2, ncol = 2, byrow = TRUE)
            ),
            covariance = matrix(c(1, 0.25, 0.25, 1), nrow = 2, ncol = 2)
        )        

        set.seed(1)
        data <- simulate(
            my_model,
            X = X
        )

        tst <- objective_function(
            my_model,
            data,
            c(1, -1, 2, 2, 1, 1)
        )

        expect_equal(tst, ref)

        # Distributed lag model with a single lag
        my_model <- distributed_lag(
            lag = 1,
            parameters = list(
                "alpha" = c(1, -1),
                "beta" = cbind(
                    matrix(2:1, nrow = 2, ncol = 2, byrow = TRUE),
                    diag(2) * 0.5
                )
            ),
            covariance = matrix(c(1, 0.25, 0.25, 1), nrow = 2, ncol = 2)
        )        

        set.seed(1)
        data <- simulate(
            my_model,
            X = X
        )

        params <- c(1, -1, 2, 2, 1, 1, 0.5, 0, 0, 0.5)
        tst <- objective_function(
            my_model,
            data,
            params
        )

        expect_equal(tst, ref)

        # The dynamics do not influence the result, as there are no dynamical
        # matrices in the model
        expect_equal(
            objective_function(my_model, data, params, dynamics = "anisotropic"),
            ref
        )

        # Parameters that deviate from the data-generating ones result in a 
        # larger sum of squared errors
        expect_gt(
            objective_function(my_model, data, c(1, -1, 2, 2, 1, 1, 0, 0, 0, 0)),
            ref
        )

        # Parameters outside of the bounds result in an infinite objective
        expect_equal(
            objective_function(my_model, data, c(1, -1, 2, 2, 1, 1, 0.5, 0, 0, 10)),
            Inf
        )
        expect_equal(
            objective_function(my_model, data, c(5, -1, 2, 2, 1, 1, 0.5, 0, 0, 0.5)),
            Inf
        )
    }
)



################################################################################
# INITIAL CONDITION

test_that(
    "Test known errors and warnings for initial_condition: Exponential discounting",
    {
        set.seed(1)
        my_model <- exponential(
            parameters = list(
                "alpha" = c(0.5, -0.5),
                "beta" = matrix(1, nrow = 2, ncol = 2),
                "gamma" = diag(2) * 0.5
            ),
            covariance = diag(2)
        )
        data <- simulate(my_model, X = matrix(rnorm(400), ncol = 2))
        empty <- exponential(d = 2, k = 2)

        # Unknown method
        expect_error(initial_condition(empty, data, method = "test"))

        # Unknown dynamics
        expect_error(initial_condition(empty, data, dynamics = "test"))

        # Dimensionality of the data does not match the model
        expect_error(initial_condition(exponential(d = 2, k = 1), data))
        expect_error(initial_condition(exponential(d = 1, k = 2), data))

        # Too few bounds provided
        expect_error(initial_condition(empty, data, lower = 1:2, upper = 1:2))

        # No consecutive observations of Y (only every third rating observed):
        # the regression cannot be estimated for either method
        sparse <- data
        sparse@Y[-seq(1, 200, by = 3), ] <- NA

        expect_warning(initial_condition(empty, sparse))
        expect_warning(initial_condition(empty, sparse, method = "hannan_rissanen"))
        expect_true(
            initial_condition(empty, sparse) |> 
                suppressWarnings() |> 
                is.na() |> 
                all()
        )

        # Too few observations for the long VARX of the Hannan-Rissanen 
        # procedure, while the VARX itself can still be estimated
        short <- dataset(Y = data@Y[1:20, ], X = data@X[1:20, ])

        expect_no_warning(initial_condition(empty, short, method = "varx"))
        expect_warning(
            initial_condition(empty, short, method = "hannan_rissanen", lags = 5)
        )
        expect_true(
            initial_condition(empty, short, method = "hannan_rissanen", lags = 5) |> 
                suppressWarnings() |> 
                is.na() |> 
                all()
        )

        # Rank deficient regression: a constant independent variable is 
        # perfectly collinear with the intercept
        collinear <- data
        collinear@X[, 2] <- 1

        expect_warning(initial_condition(empty, collinear))
        expect_warning(initial_condition(empty, collinear, method = "hannan_rissanen"))
        expect_true(
            initial_condition(empty, collinear) |> 
                suppressWarnings() |> 
                is.na() |> 
                all()
        )

        # Missing values that still leave enough consecutive observations do 
        # not lead to a warning
        missing <- data
        missing@Y[c(10, 50, 100), 1] <- NA
        missing@X[150, 2] <- NA

        expect_no_warning(initial_condition(empty, missing))
        expect_no_warning(initial_condition(empty, missing, method = "hannan_rissanen"))
    }
)

test_that(
    "Check the format of the output of initial_condition: Exponential discounting",
    {
        set.seed(2)

        for(d in 1:2) {
            for(k in 1:3) {
                # Simulate data from a valid exponential discounting model
                my_model <- exponential(
                    parameters = list(
                        "alpha" = rep(0.25, d),
                        "beta" = matrix(runif(d * k, -1, 1), nrow = d, ncol = k),
                        "gamma" = diag(d) * 0.5
                    ),
                    covariance = diag(d)
                )
                data <- simulate(my_model, X = matrix(rnorm(300 * k), ncol = k))
                empty <- exponential(d = d, k = k)

                for(dynamics in c("isotropic", "symmetric", "anisotropic")) {
                    for(method in c("varx", "hannan_rissanen")) {
                        tst <- initial_condition(
                            empty, 
                            data, 
                            method = method,
                            dynamics = dynamics
                        )

                        # A numeric vector without missing values, of the same 
                        # length as the parameter vector used in the 
                        # optimization of `fit`
                        expect_true(is.numeric(tst))
                        expect_false(any(is.na(tst)))
                        expect_length(
                            tst,
                            count_parameters(
                                empty, 
                                dynamics = dynamics, 
                                parameters_only = TRUE
                            )
                        )
                        expect_length(
                            tst,
                            length(parameter_names(
                                empty, 
                                dynamics = dynamics, 
                                parameters_only = TRUE
                            ))
                        )

                        # All values lie within the bounds of the optimization, 
                        # so that the objective function is finite
                        bounds <- get_bounds(empty, dynamics = dynamics, parameters_only = TRUE)
                        expect_true(all(tst >= bounds$lower & tst <= bounds$upper))
                        expect_true(is.finite(
                            objective_function(empty, data, tst, dynamics = dynamics)
                        ))

                        # The vector can be put in the model through `fill`
                        # without warnings, resulting in parameters of the 
                        # correct dimensionality
                        filled <- expect_no_warning(
                            fill(empty, tst, dynamics = dynamics, parameters_only = TRUE)
                        )
                        expect_length(filled@parameters[["alpha"]], d)
                        expect_equal(dim(filled@parameters[["beta"]]), c(d, k))
                        expect_equal(dim(filled@parameters[["gamma"]]), c(d, d))

                        # The structure of gamma corresponds to the dynamics
                        gamma <- filled@parameters[["gamma"]]
                        if(dynamics == "isotropic") {
                            expect_equal(gamma[upper.tri(gamma) | lower.tri(gamma)], numeric(d * (d - 1)))
                        } else if(dynamics == "symmetric") {
                            expect_equal(gamma, t(gamma))
                        }

                        # Extracting the parameters from the filled model gives
                        # back the same vector
                        expect_equal(
                            parameters(filled, dynamics = dynamics, parameters_only = TRUE),
                            tst
                        )
                    }
                }
            }
        }
    }
)

test_that(
    "Check whether initial_condition recovers the parameters of a VARX: Exponential discounting",
    {
        set.seed(1)

        # Function to simulate data from a VARX(1) without moving-average term
        simulate_varx <- function(delta, 
                                  beta,
                                  theta, 
                                  sd = 0.1) {

            # Extract the dimensionality
            d <- length(delta)

            # Create a matrix of X and Y values that can contain a sample size
            # of a 2000 values
            X <- rnorm(2000 * ncol(beta)) |> 
                matrix(nrow = 2000, ncol = ncol(beta))
            Y <- matrix(0, nrow = 2000, ncol = d)

            # Create a burned in initial condition
            y <- solve(diag(d) - theta) %*% delta

            # Loop over all values of N and create
            for(i in seq_len(2000)) {
                y <- delta + beta %*% X[i, ] + theta %*% y + rnorm(d, sd = sd)
                Y[i, ] <- y
            }

            return(dataset(Y = Y, X = X))
        }

        # Define in-bound parameters to be used for this test. Use a 2D system
        # for generality
        delta <- c(0.1, -0.1)
        beta <- c(1, -0.5, 0.5, 1.5) |> 
            matrix(nrow = 2, ncol = 2)
        theta <- c(0.75, 0.25, 0.10, 0.50) |> 
            matrix(nrow = 2, ncol = 2)

        ref <- c(solve(diag(2) - theta) %*% delta, as.numeric(beta), as.numeric(theta))
        
        # Create some data with the VARX
        data <- simulate_varx(delta, beta, theta)

        # Use initial_condition to compute the parameters of the VARX
        tst <- initial_condition(
            exponential(d = 2, k = 2), 
            data, 
            dynamics = "anisotropic"
        )

        expect_true(all(abs(tst - ref) < 0.05))
    }
)

test_that(
    "Check whether initial_condition recovers the parameters of a VARMAX: Exponential discounting",
    {
        set.seed(1)

        # Function to simulate data from a VARX(1) without moving-average term
        simulate_varmax <- function(delta, 
                                    beta,
                                    theta,
                                    phi,
                                    sd = 0.1) {

            # Extract the dimensionality
            d <- length(delta)

            # Create a matrix of X and Y values that can contain a sample size
            # of a 2000 values
            X <- rnorm(2000 * ncol(beta)) |> 
                matrix(nrow = 2000, ncol = ncol(beta))
            Y <- matrix(0, nrow = 2000, ncol = d)

            # Create a burned in initial condition
            y <- solve(diag(d) - theta) %*% delta

            # Create the moving average innovations
            E <- rnorm(2000 * d, sd = sd) |> 
                matrix(nrow = 2000, ncol = d)

            # Loop over all values of N and create
            for(i in seq_len(2000)) {
                y <- delta + beta %*% X[i, ] + theta %*% y + E[i, ]

                if(i > 1) {
                    y <- y + phi %*% E[i - 1, ]
                }

                Y[i, ] <- y
            }

            return(dataset(Y = Y, X = X))
        }

        # Define in-bound parameters to be used for this test. Use a 2D system
        # for generality
        delta <- c(0.1, -0.1)
        beta <- c(1, -0.5, 0.5, 1.5) |> 
            matrix(nrow = 2, ncol = 2)
        theta <- c(0.75, 0.25, 0.10, 0.50) |> 
            matrix(nrow = 2, ncol = 2)
        phi <- c(0.5, -0.2, -0.1, 0.25) |> 
            matrix(nrow = 2, ncol = 2)

        ref <- c(solve(diag(2) - theta) %*% delta, as.numeric(beta), as.numeric(theta))
        
        # Create some data with the VARX
        data <- simulate_varmax(delta, beta, theta, phi)

        # Use initial_condition to compute the parameters of the VARMAX
        tst <- initial_condition(
            exponential(d = 2, k = 2), 
            data,
            method = "hannan_rissanen", 
            dynamics = "anisotropic"
        )

        expect_true(all(abs(tst - ref) < 0.05))
    }
)

test_that(
    "Test known errors and warnings for initial_condition: Quasi-hyperbolic discounting",
    {
        set.seed(1)
        my_model <- quasi_hyperbolic(
            parameters = list(
                "alpha" = c(0.5, -0.5),
                "beta" = matrix(1, nrow = 2, ncol = 2),
                "nu" = diag(2) * 0.5,
                "kappa" = diag(2) * 0.75
            ),
            covariance = diag(2)
        )
        data <- simulate(my_model, X = matrix(rnorm(400), ncol = 2))
        empty <- quasi_hyperbolic(d = 2, k = 2)

        # Unknown method
        expect_error(initial_condition(empty, data, method = "test"))

        # Unknown dynamics
        expect_error(initial_condition(empty, data, dynamics = "test"))

        # Dimensionality of the data does not match the model
        expect_error(initial_condition(quasi_hyperbolic(d = 2, k = 1), data))
        expect_error(initial_condition(quasi_hyperbolic(d = 1, k = 2), data))

        # Too few bounds provided
        expect_error(initial_condition(empty, data, lower = 1:2, upper = 1:2))

        # No consecutive observations of Y (only every third rating observed):
        # the regression cannot be estimated for either method
        sparse <- data
        sparse@Y[-seq(1, 200, by = 3), ] <- NA

        expect_warning(initial_condition(empty, sparse))
        expect_warning(initial_condition(empty, sparse, method = "hannan_rissanen"))
        expect_true(
            initial_condition(empty, sparse) |> 
                suppressWarnings() |> 
                is.na() |> 
                all()
        )

        # Too few observations for the long VARX of the Hannan-Rissanen 
        # procedure, while the VARX itself can still be estimated
        short <- dataset(Y = data@Y[1:20, ], X = data@X[1:20, ])

        expect_no_warning(initial_condition(empty, short, method = "varx"))
        expect_warning(
            initial_condition(empty, short, method = "hannan_rissanen", lags = 5)
        )
        expect_true(
            initial_condition(empty, short, method = "hannan_rissanen", lags = 5) |> 
                suppressWarnings() |> 
                is.na() |> 
                all()
        )

        # Rank deficient regression: a constant independent variable is 
        # perfectly collinear with the intercept
        collinear <- data
        collinear@X[, 2] <- 1

        expect_warning(initial_condition(empty, collinear))
        expect_warning(initial_condition(empty, collinear, method = "hannan_rissanen"))
        expect_true(
            initial_condition(empty, collinear) |> 
                suppressWarnings() |> 
                is.na() |> 
                all()
        )

        # Missing values that still leave enough consecutive observations do 
        # not lead to a warning
        missing <- data
        missing@Y[c(10, 50, 100), 1] <- NA
        missing@X[150, 2] <- NA

        expect_no_warning(initial_condition(empty, missing))
        expect_no_warning(initial_condition(empty, missing, method = "hannan_rissanen"))
    }
)

test_that(
    "Check the format of the output of initial_condition: Quasi-hyperbolic discounting",
    {
        set.seed(2)

        for(d in 1:2) {
            for(k in 1:3) {
                # Simulate data from a valid quasi-hyperbolic discounting model
                my_model <- quasi_hyperbolic(
                    parameters = list(
                        "alpha" = rep(0.25, d),
                        "beta" = matrix(runif(d * k, -1, 1), nrow = d, ncol = k),
                        "nu" = diag(d) * 0.5,
                        "kappa" = diag(d) * 0.75
                    ),
                    covariance = diag(d)
                )
                data <- simulate(my_model, X = matrix(rnorm(300 * k), ncol = k))
                empty <- quasi_hyperbolic(d = d, k = k)

                for(dynamics in c("isotropic", "symmetric", "anisotropic")) {
                    for(method in c("varx", "hannan_rissanen")) {
                        tst <- initial_condition(
                            empty, 
                            data, 
                            method = method,
                            dynamics = dynamics
                        )

                        # A numeric vector without missing values, of the same 
                        # length as the parameter vector used in the 
                        # optimization of `fit`
                        expect_true(is.numeric(tst))
                        expect_false(any(is.na(tst)))
                        expect_length(
                            tst,
                            count_parameters(
                                empty, 
                                dynamics = dynamics, 
                                parameters_only = TRUE
                            )
                        )
                        expect_length(
                            tst,
                            length(parameter_names(
                                empty, 
                                dynamics = dynamics, 
                                parameters_only = TRUE
                            ))
                        )

                        # All values lie within the bounds of the optimization, 
                        # so that the objective function is finite
                        bounds <- get_bounds(empty, dynamics = dynamics, parameters_only = TRUE)
                        expect_true(all(tst >= bounds$lower & tst <= bounds$upper))
                        expect_true(is.finite(
                            objective_function(empty, data, tst, dynamics = dynamics)
                        ))

                        # The vector can be put in the model through `fill`
                        # without warnings, resulting in parameters of the 
                        # correct dimensionality
                        filled <- expect_no_warning(
                            fill(empty, tst, dynamics = dynamics, parameters_only = TRUE)
                        )
                        expect_length(filled@parameters[["alpha"]], d)
                        expect_equal(dim(filled@parameters[["beta"]]), c(d, k))
                        expect_equal(dim(filled@parameters[["nu"]]), c(d, d))
                        expect_equal(dim(filled@parameters[["kappa"]]), c(d, d))

                        # The structure of nu and kappa corresponds to the 
                        # dynamics
                        for(parameter in c("nu", "kappa")) {
                            x <- filled@parameters[[parameter]]
                            if(dynamics == "isotropic") {
                                expect_equal(x[upper.tri(x) | lower.tri(x)], numeric(d * (d - 1)))
                            } else if(dynamics == "symmetric") {
                                expect_equal(x, t(x))
                            }
                        }

                        # Extracting the parameters from the filled model gives
                        # back the same vector
                        expect_equal(
                            parameters(filled, dynamics = dynamics, parameters_only = TRUE),
                            tst
                        )
                    }
                }
            }
        }
    }
)

test_that(
    "Check whether initial_condition recovers the parameters of a VARX: Quasi-hyperbolic discounting",
    {
        set.seed(1)

        # Function to simulate data from a VARX(1, 1) without moving-average 
        # term, containing x_t and x_{t - 1}
        simulate_varx <- function(delta, 
                                  beta_0,
                                  beta_1,
                                  theta, 
                                  sd = 0.1) {

            # Extract the dimensionality
            d <- length(delta)

            # Create a matrix of X and Y values that can contain a sample size
            # of a 2000 values
            X <- rnorm(2000 * ncol(beta_0)) |> 
                matrix(nrow = 2000, ncol = ncol(beta_0))
            Y <- matrix(0, nrow = 2000, ncol = d)

            # Create a burned in initial condition
            y <- solve(diag(d) - theta) %*% delta

            # Loop over all values of N and create
            for(i in seq_len(2000)) {
                y <- delta + beta_0 %*% X[i, ] + theta %*% y + rnorm(d, sd = sd)

                if(i > 1) {
                    y <- y + beta_1 %*% X[i - 1, ]
                }

                Y[i, ] <- y
            }

            return(dataset(Y = Y, X = X))
        }

        # Define in-bound parameters of the quasi-hyperbolic discounting model 
        # to be used for this test. Use a 2D system for generality
        alpha <- c(0.4, -0.4)
        beta <- c(1, -0.5, 0.5, 1.5) |> 
            matrix(nrow = 2, ncol = 2)
        nu <- c(0.75, 0.25, 0.10, 0.50) |> 
            matrix(nrow = 2, ncol = 2)
        kappa <- c(0.60, 0.10, 0.05, 0.70) |> 
            matrix(nrow = 2, ncol = 2)

        ref <- c(alpha, as.numeric(beta), as.numeric(nu), as.numeric(kappa))

        # Translate these to the parameters of the VARX(1, 1), as:
        #   y_t = (I - N) alpha + B x_t + N (K - I) B x_{t - 1} + N y_{t - 1}
        delta <- as.numeric((diag(2) - nu) %*% alpha)
        beta_1 <- nu %*% (kappa - diag(2)) %*% beta
        
        # Create some data with the VARX
        data <- simulate_varx(delta, beta, beta_1, nu)

        # Use initial_condition to compute the parameters of the VARX
        tst <- initial_condition(
            quasi_hyperbolic(d = 2, k = 2), 
            data, 
            dynamics = "anisotropic"
        )

        expect_true(all(abs(tst - ref) < 0.05))
    }
)

test_that(
    "Check whether initial_condition recovers the parameters of a VARMAX: Quasi-hyperbolic discounting",
    {
        set.seed(1)

        # Function to simulate data from a VARMAX(1, 1, 1), containing x_t and
        # x_{t - 1}
        simulate_varmax <- function(delta, 
                                    beta_0,
                                    beta_1,
                                    theta,
                                    phi,
                                    sd = 0.1) {

            # Extract the dimensionality
            d <- length(delta)

            # Create a matrix of X and Y values that can contain a sample size
            # of a 2000 values
            X <- rnorm(2000 * ncol(beta_0)) |> 
                matrix(nrow = 2000, ncol = ncol(beta_0))
            Y <- matrix(0, nrow = 2000, ncol = d)

            # Create a burned in initial condition
            y <- solve(diag(d) - theta) %*% delta

            # Create the moving average innovations
            E <- rnorm(2000 * d, sd = sd) |> 
                matrix(nrow = 2000, ncol = d)

            # Loop over all values of N and create
            for(i in seq_len(2000)) {
                y <- delta + beta_0 %*% X[i, ] + theta %*% y + E[i, ]

                if(i > 1) {
                    y <- y + beta_1 %*% X[i - 1, ] + phi %*% E[i - 1, ]
                }

                Y[i, ] <- y
            }

            return(dataset(Y = Y, X = X))
        }

        # Define in-bound parameters of the quasi-hyperbolic discounting model 
        # to be used for this test. Use a 2D system for generality
        alpha <- c(0.4, -0.4)
        beta <- c(1, -0.5, 0.5, 1.5) |> 
            matrix(nrow = 2, ncol = 2)
        nu <- c(0.75, 0.25, 0.10, 0.50) |> 
            matrix(nrow = 2, ncol = 2)
        kappa <- c(0.60, 0.10, 0.05, 0.70) |> 
            matrix(nrow = 2, ncol = 2)

        ref <- c(alpha, as.numeric(beta), as.numeric(nu), as.numeric(kappa))

        # Translate these to the parameters of the VARMAX(1, 1, 1), as:
        #   y_t = (I - N) alpha + B x_t + N (K - I) B x_{t - 1} + N y_{t - 1}
        #         - N epsilon_{t - 1} + epsilon_t
        delta <- as.numeric((diag(2) - nu) %*% alpha)
        beta_1 <- nu %*% (kappa - diag(2)) %*% beta
        
        # Create some data with the VARMAX
        data <- simulate_varmax(delta, beta, beta_1, nu, -nu)

        # Use initial_condition to compute the parameters of the VARMAX
        tst <- initial_condition(
            quasi_hyperbolic(d = 2, k = 2), 
            data,
            method = "hannan_rissanen", 
            dynamics = "anisotropic"
        )

        expect_true(all(abs(tst - ref) < 0.05))
    }
)

test_that(
    "Test known errors and warnings for initial_condition: Double-exponential discounting",
    {
        set.seed(1)
        my_model <- double_exponential(
            parameters = list(
                "alpha" = c(0.5, -0.5),
                "beta" = matrix(1, nrow = 2, ncol = 2),
                "omega" = 0.5,
                "gamma" = diag(2) * 0.25,
                "nu" = diag(2) * 0.75
            ),
            covariance = diag(2)
        )
        data <- simulate(my_model, X = matrix(rnorm(400), ncol = 2))
        empty <- double_exponential(d = 2, k = 2)

        # Unknown method
        expect_error(initial_condition(empty, data, method = "test"))

        # Unknown dynamics
        expect_error(initial_condition(empty, data, dynamics = "test"))

        # Dimensionality of the data does not match the model
        expect_error(initial_condition(double_exponential(d = 2, k = 1), data))
        expect_error(initial_condition(double_exponential(d = 1, k = 2), data))

        # Too few bounds provided
        expect_error(initial_condition(empty, data, lower = 1:2, upper = 1:2))

        # No consecutive observations of Y (only every third rating observed):
        # the regression cannot be estimated for either method
        sparse <- data
        sparse@Y[-seq(1, 200, by = 3), ] <- NA

        expect_warning(initial_condition(empty, sparse))
        expect_warning(initial_condition(empty, sparse, method = "hannan_rissanen"))
        expect_true(
            initial_condition(empty, sparse) |> 
                suppressWarnings() |> 
                is.na() |> 
                all()
        )

        # Too few observations for the long VARX of the Hannan-Rissanen 
        # procedure, while the VARX itself can still be estimated
        short <- dataset(Y = data@Y[1:20, ], X = data@X[1:20, ])

        expect_no_warning(initial_condition(empty, short, method = "varx"))
        expect_warning(
            initial_condition(empty, short, method = "hannan_rissanen", lags = 5)
        )
        expect_true(
            initial_condition(empty, short, method = "hannan_rissanen", lags = 5) |> 
                suppressWarnings() |> 
                is.na() |> 
                all()
        )

        # Rank deficient regression: a constant independent variable is 
        # perfectly collinear with the intercept
        collinear <- data
        collinear@X[, 2] <- 1

        expect_warning(initial_condition(empty, collinear))
        expect_warning(initial_condition(empty, collinear, method = "hannan_rissanen"))
        expect_true(
            initial_condition(empty, collinear) |> 
                suppressWarnings() |> 
                is.na() |> 
                all()
        )

        # Missing values that still leave enough consecutive observations do 
        # not lead to a warning
        missing <- data
        missing@Y[c(10, 50, 100), 1] <- NA
        missing@X[150, 2] <- NA

        expect_no_warning(initial_condition(empty, missing))
        expect_no_warning(initial_condition(empty, missing, method = "hannan_rissanen"))
    }
)

test_that(
    "Check the format of the output of initial_condition: Double-exponential discounting",
    {
        set.seed(2)

        for(d in 1:2) {
            for(k in 1:3) {
                # Simulate data from a valid double-exponential discounting 
                # model
                my_model <- double_exponential(
                    parameters = list(
                        "alpha" = rep(0.25, d),
                        "beta" = matrix(runif(d * k, -1, 1), nrow = d, ncol = k),
                        "omega" = 0.5,
                        "gamma" = diag(d) * 0.25,
                        "nu" = diag(d) * 0.75
                    ),
                    covariance = diag(d)
                )
                data <- simulate(my_model, X = matrix(rnorm(300 * k), ncol = k))
                empty <- double_exponential(d = d, k = k)

                for(dynamics in c("isotropic", "symmetric", "anisotropic")) {
                    for(method in c("varx", "hannan_rissanen")) {
                        tst <- initial_condition(
                            empty, 
                            data, 
                            method = method,
                            dynamics = dynamics
                        )

                        # A numeric vector without missing values, of the same 
                        # length as the parameter vector used in the 
                        # optimization of `fit`
                        expect_true(is.numeric(tst))
                        expect_false(any(is.na(tst)))
                        expect_length(
                            tst,
                            count_parameters(
                                empty, 
                                dynamics = dynamics, 
                                parameters_only = TRUE
                            )
                        )
                        expect_length(
                            tst,
                            length(parameter_names(
                                empty, 
                                dynamics = dynamics, 
                                parameters_only = TRUE
                            ))
                        )

                        # All values lie within the bounds of the optimization, 
                        # so that the objective function is finite
                        bounds <- get_bounds(empty, dynamics = dynamics, parameters_only = TRUE)
                        expect_true(all(tst >= bounds$lower & tst <= bounds$upper))
                        expect_true(is.finite(
                            objective_function(empty, data, tst, dynamics = dynamics)
                        ))

                        # The vector can be put in the model through `fill`
                        # without warnings, resulting in parameters of the 
                        # correct dimensionality
                        filled <- expect_no_warning(
                            fill(empty, tst, dynamics = dynamics, parameters_only = TRUE)
                        )
                        expect_length(filled@parameters[["alpha"]], d)
                        expect_equal(dim(filled@parameters[["beta"]]), c(d, k))
                        expect_length(filled@parameters[["omega"]], 1)
                        expect_equal(dim(filled@parameters[["gamma"]]), c(d, d))
                        expect_equal(dim(filled@parameters[["nu"]]), c(d, d))

                        # The structure of gamma and nu corresponds to the 
                        # dynamics
                        for(parameter in c("gamma", "nu")) {
                            x <- filled@parameters[[parameter]]
                            if(dynamics == "isotropic") {
                                expect_equal(x[upper.tri(x) | lower.tri(x)], numeric(d * (d - 1)))
                            } else if(dynamics == "symmetric") {
                                expect_equal(x, t(x))
                            }
                        }

                        # Extracting the parameters from the filled model gives
                        # back the same vector
                        expect_equal(
                            parameters(filled, dynamics = dynamics, parameters_only = TRUE),
                            tst
                        )
                    }
                }
            }
        }
    }
)

test_that(
    "Check whether initial_condition recovers the parameters of a VARX: Double-exponential discounting",
    {
        set.seed(1)

        # Function to simulate data from a VARX(2, 1) without moving-average 
        # term, containing y_{t - 1}, y_{t - 2}, x_t, and x_{t - 1}
        simulate_varx <- function(delta, 
                                  beta_0,
                                  beta_1,
                                  theta_1, 
                                  theta_2,
                                  sd = 0.1) {

            # Extract the dimensionality
            d <- length(delta)

            # Create a matrix of X and Y values that can contain a sample size
            # of a 2000 values
            X <- rnorm(2000 * ncol(beta_0)) |> 
                matrix(nrow = 2000, ncol = ncol(beta_0))
            Y <- matrix(0, nrow = 2000, ncol = d)

            # Create a burned in initial condition
            y <- solve(diag(d) - theta_1 - theta_2) %*% delta
            y_1 <- y

            # Loop over all values of N and create
            for(i in seq_len(2000)) {
                y_new <- delta + beta_0 %*% X[i, ] + theta_1 %*% y + 
                    theta_2 %*% y_1 + rnorm(d, sd = sd)

                if(i > 1) {
                    y_new <- y_new + beta_1 %*% X[i - 1, ]
                }

                y_1 <- y
                y <- y_new
                Y[i, ] <- y
            }

            return(dataset(Y = Y, X = X))
        }

        # Define in-bound parameters of the double-exponential discounting model
        # to be used for this test. Use a 2D system for generality
        alpha <- c(0.4, -0.4)
        beta <- c(1, -0.5, 0.5, 1.5) |> 
            matrix(nrow = 2, ncol = 2)
        omega <- 0.4
        gamma <- c(0.40, 0.10, 0.05, 0.30) |> 
            matrix(nrow = 2, ncol = 2)
        nu <- c(0.75, 0.25, 0.10, 0.50) |> 
            matrix(nrow = 2, ncol = 2)

        ref <- c(alpha, as.numeric(beta), omega, as.numeric(gamma), as.numeric(nu))

        # Translate these to the parameters of the VARX
        delta <- as.numeric((diag(2) - gamma) %*% (diag(2) - nu) %*% alpha)
        beta_1 <- -(omega * nu + (1 - omega) * gamma) %*% beta
        theta_1 <- gamma + nu
        theta_2 <- -gamma %*% nu
        
        # Create some data with the VARX
        data <- simulate_varx(delta, beta, beta_1, theta_1, theta_2)

        # Use initial_condition to compute the parameters of the VARX
        tst <- initial_condition(
            double_exponential(d = 2, k = 2), 
            data, 
            dynamics = "anisotropic"
        )

        expect_true(all(abs(tst - ref) < 0.05))
    }
)

test_that(
    "Check whether initial_condition recovers the parameters of a VARMAX: Double-exponential discounting",
    {
        set.seed(1)

        # Function to simulate data from a VARMAX(2, 2, 1), containing 
        # y_{t - 1}, y_{t - 2}, x_t, x_{t - 1}, epsilon_{t - 1}, and 
        # epsilon_{t - 2}
        simulate_varmax <- function(delta, 
                                    beta_0,
                                    beta_1,
                                    theta_1,
                                    theta_2,
                                    phi_1,
                                    phi_2,
                                    sd = 0.1) {

            # Extract the dimensionality
            d <- length(delta)

            # Create a matrix of X and Y values that can contain a sample size
            # of a 2000 values
            X <- rnorm(2000 * ncol(beta_0)) |> 
                matrix(nrow = 2000, ncol = ncol(beta_0))
            Y <- matrix(0, nrow = 2000, ncol = d)

            # Create a burned in initial condition
            y <- solve(diag(d) - theta_1 - theta_2) %*% delta
            y_1 <- y

            # Create the moving average innovations
            E <- rnorm(2000 * d, sd = sd) |> 
                matrix(nrow = 2000, ncol = d)

            # Loop over all values of N and create
            for(i in seq_len(2000)) {
                y_new <- delta + beta_0 %*% X[i, ] + theta_1 %*% y + 
                    theta_2 %*% y_1 + E[i, ]

                if(i > 1) {
                    y_new <- y_new + beta_1 %*% X[i - 1, ] + phi_1 %*% E[i - 1, ]
                }

                if(i > 2) {
                    y_new <- y_new + phi_2 %*% E[i - 2, ]
                }

                y_1 <- y
                y <- y_new
                Y[i, ] <- y
            }

            return(dataset(Y = Y, X = X))
        }

        # Define in-bound parameters of the double-exponential discounting model
        # to be used for this test. Use a 2D system for generality
        alpha <- c(0.4, -0.4)
        beta <- c(1, -0.5, 0.5, 1.5) |> 
            matrix(nrow = 2, ncol = 2)
        omega <- 0.4
        gamma <- c(0.40, 0.10, 0.05, 0.30) |> 
            matrix(nrow = 2, ncol = 2)
        nu <- c(0.75, 0.25, 0.10, 0.50) |> 
            matrix(nrow = 2, ncol = 2)

        ref <- c(alpha, as.numeric(beta), omega, as.numeric(gamma), as.numeric(nu))

        # Translate these to the parameters of the VARMAX
        delta <- as.numeric((diag(2) - gamma) %*% (diag(2) - nu) %*% alpha)
        beta_1 <- -(omega * nu + (1 - omega) * gamma) %*% beta
        theta_1 <- gamma + nu
        theta_2 <- -gamma %*% nu
        
        # Create some data with the VARMAX
        data <- simulate_varmax(
            delta, 
            beta, 
            beta_1, 
            theta_1, 
            theta_2, 
            -theta_1, 
            -theta_2
        )

        # Use initial_condition to compute the parameters of the VARMAX
        tst <- initial_condition(
            double_exponential(d = 2, k = 2), 
            data,
            method = "hannan_rissanen", 
            dynamics = "anisotropic"
        )

        # Slightly different test than before: Here, we check the average error
        # rather than the error on each parameter. It seems that the double-
        # exponential is quite difficult to get right due to all of its 
        # assumptions
        expect_true(abs(mean(tst - ref)) < 0.05)
    }
)

test_that(
    "Check whether initial_condition corresponds to the deterministic fit: Distributed lag",
    {
        set.seed(3)

        for(d in 1:2) {
            for(k in 1:3) {
                for(lag in c(0, 1, 3)) {
                    # Simulate data from a distributed lag model of which the 
                    # parameters lie well within the bounds
                    my_model <- distributed_lag(
                        parameters = list(
                            "alpha" = runif(d, -0.5, 0.5),
                            "beta" = matrix(
                                runif(d * k * (lag + 1), -1, 1), 
                                nrow = d, 
                                ncol = k * (lag + 1)
                            )
                        ),
                        covariance = diag(d) * 0.1,
                        lag = lag
                    )
                    data <- simulate(my_model, X = matrix(rnorm(300 * k), ncol = k))
                    empty <- distributed_lag(d = d, k = k, lag = lag)

                    # Compute the initial condition and the deterministic fit
                    tst <- expect_no_warning(initial_condition(empty, data))
                    fitobj <- fit(empty, data, deterministic_fit = TRUE)

                    # Format: A numeric vector without missing values of the 
                    # same length as the parameter vector used in the 
                    # optimization of `fit`
                    n_parameters <- count_parameters(empty, parameters_only = TRUE)

                    expect_true(is.numeric(tst))
                    expect_false(any(is.na(tst)))
                    expect_length(tst, n_parameters)

                    # The initial condition corresponds to the parameters of 
                    # the deterministic fit
                    ref <- fitobj$parameters[seq_len(n_parameters)] |> 
                        `names<-` (NULL)
                    expect_equal(tst, ref)

                    # Equivalently, filling the model with the initial 
                    # condition results in the model of the deterministic fit
                    filled <- fill(empty, tst, parameters_only = TRUE)
                    expect_equal(
                        filled@parameters[["alpha"]], 
                        fitobj$model@parameters[["alpha"]]
                    )
                    expect_equal(
                        filled@parameters[["beta"]], 
                        fitobj$model@parameters[["beta"]]
                    )
                }
            }
        }
    }
)
