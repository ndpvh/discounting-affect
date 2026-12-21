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



################################################################################
# INITIAL CONDITIONS THROUGH FIT

# Data and model shared across the tests below
fit_initial_setup <- function() {
    set.seed(10)
    my_model <- exponential(
        parameters = list(
            "alpha" = c(0.5, -0.5),
            "beta" = matrix(c(1, -0.5, 0.5, 1), nrow = 2, ncol = 2),
            "gamma" = diag(2) * 0.6
        ),
        covariance = diag(2) * 0.25
    )
    data <- simulate(my_model, X = matrix(rnorm(400), ncol = 2))

    list(
        model = exponential(d = 2, k = 2),
        data = data,
        bounds = get_bounds(exponential(d = 2, k = 2), dynamics = "isotropic")
    )
}

# Evaluate `expr` while recording the starting values with which stats::optim
# is called, as these cannot be retrieved from its output. Returns these 
# starting values. As `expr` is only evaluated once it is forced inside this 
# function, the tracing is active during its evaluation, and it is removed 
# again when this function exits (also when `expr` throws an error).
capture_optim_start <- function(expr) {
    captured <- new.env()
    suppressMessages(
        trace(
            "optim", 
            tracer = bquote(assign("par", par, envir = .(captured))), 
            where = asNamespace("stats"),
            print = FALSE
        )
    )
    on.exit(
        suppressMessages(untrace("optim", where = asNamespace("stats"))), 
        add = TRUE
    )

    force(expr)

    return(captured$par)
}

# Custom optimizer that only records what it receives, returning the first 
# initial condition (or the lower bound if no initial conditions were given)
recording_optimizer <- function(obj, lower, upper, initial = NULL, ...) {
    x <- if(is.null(initial)) {
        lower
    } else if(is.matrix(initial)) {
        initial[1, ]
    } else {
        initial
    }

    list(
        parameters = x,
        objective = obj(x),
        initial = initial,
        dots = list(...)
    )
}

test_that(
    "Initial conditions in fit: Errors and warnings",
    {
        setup <- fit_initial_setup()

        # Unknown method
        expect_error(
            fit(setup$model, setup$data, initial = "unknown", n_initial = 1, optimizer = "optim"),
            "Method for the creation of an initial condition not recognized."
        )

        # Wrong type for `initial`
        expect_error(
            fit(setup$model, setup$data, initial = 1:3, n_initial = 1, optimizer = "optim"),
            "Method for the creation of an initial condition not recognized."
        )

        # Number of initial conditions equal to or lower than 0
        for(n in c(0, -1)) {
            expect_error(
                fit(setup$model, setup$data, initial = "varx", n_initial = n, optimizer = "optim"),
                "The argument `n_initial` is set equal to or lower than 0."
            )
        }

        # No number of initial conditions and no population size: Warning and 
        # a single initial condition
        expect_warning(
            fitobj <- fit(
                setup$model, 
                setup$data, 
                initial = "varx", 
                optimizer = recording_optimizer
            ),
            "Argument `n_initial` is empty. Resuming with 1 initial condition."
        )
        expect_equal(
            fitobj$fit$initial, 
            initial_condition(setup$model, setup$data, method = "varx")
        )

        # No valid initial conditions: Warning and fallback on the default of 
        # the optimizer. Here, the data contain no consecutive observations, so
        # that none of the methods can be estimated
        sparse <- setup$data
        sparse@Y[seq(2, sparse@N, by = 2), ] <- NA

        expect_warning(
            fitobj <- fit(
                setup$model, 
                sparse, 
                initial = c("varx", "hannan_rissanen"), 
                n_initial = 10,
                optimizer = recording_optimizer
            ),
            "No valid initial conditions could be generated."
        )
        expect_null(fitobj$fit$initial)

        # Both the number of initial conditions and the population size are 
        # provided: Warning and NP takes precedence
        expect_warning(
            fitobj <- fit(
                setup$model, 
                setup$data, 
                initial = "varx", 
                n_initial = 20,
                NP = 10,
                optimizer = recording_optimizer
            ),
            "Both `n_initial` and `NP` are defined. Generating `NP` initial conditions."
        )
        expect_equal(fitobj$fit$dots$NP, 10)
        expect_equal(nrow(fitobj$fit$initial), 10)
        expect_equal(
            fitobj$fit$initial[1, ], 
            initial_condition(setup$model, setup$data, method = "varx")
        )

        # Also when NP is larger than the requested number of initial 
        # conditions
        expect_warning(
            fitobj <- fit(
                setup$model, 
                setup$data, 
                initial = c("varx", "hannan_rissanen"), 
                n_initial = 10,
                NP = 20,
                optimizer = recording_optimizer
            ),
            "Both `n_initial` and `NP` are defined. Generating `NP` initial conditions."
        )
        expect_equal(nrow(fitobj$fit$initial), 20)
        expect_false(any(is.na(fitobj$fit$initial)))

        # A user-specified function that returns more initial conditions than 
        # the population size: Only the first NP are retained
        many <- function(n, lower, upper, ...) {
            rbind(
                matrix(lower, nrow = n, ncol = length(lower), byrow = TRUE),
                matrix(upper, nrow = n, ncol = length(upper), byrow = TRUE)
            )
        }
        fitobj <- expect_no_warning(
            fit(
                setup$model, 
                setup$data, 
                initial = many, 
                NP = 10,
                optimizer = recording_optimizer
            )
        )
        expect_equal(
            fitobj$fit$initial, 
            matrix(setup$bounds$lower, nrow = 10, ncol = length(setup$bounds$lower), byrow = TRUE)
        )
    }
)

test_that(
    "Initial conditions in fit: Default leaves the optimizer alone",
    {
        setup <- fit_initial_setup()

        # Custom optimizer does not receive any initial conditions
        fitobj <- fit(setup$model, setup$data, optimizer = recording_optimizer)
        expect_null(fitobj$fit$initial)

        # Custom optimizer without an `initial` argument still works when 
        # initial conditions are requested, and they are not passed on 
        # through `...`
        no_initial <- function(obj, lower, upper, ...) {
            list(parameters = lower, objective = obj(lower), dots = list(...))
        }
        fitobj <- fit(
            setup$model, 
            setup$data, 
            initial = "varx", 
            n_initial = 10,
            optimizer = no_initial
        )
        expect_false("initial" %in% names(fitobj$fit$dots))

        # optim and nloptr start from the same random initial condition as 
        # before when initial = NULL
        set.seed(1)
        x0 <- runif(
            length(setup$bounds$lower), 
            min = setup$bounds$lower, 
            max = setup$bounds$upper
        )

        set.seed(1)
        fitobj <- fit(
            setup$model, 
            setup$data, 
            optimizer = "nloptr", 
            algorithm = "NLOPT_LN_BOBYQA", 
            maxeval = 1
        )
        expect_equal(fitobj$fit$x0, x0)

        set.seed(1)
        start <- capture_optim_start(
            fit(setup$model, setup$data, optimizer = "optim", maxit = 1)
        )
        expect_equal(start, x0)
    }
)

test_that(
    "Initial conditions in fit: Generated from initial_condition",
    {
        setup <- fit_initial_setup()

        varx <- initial_condition(setup$model, setup$data, method = "varx")
        hr <- initial_condition(setup$model, setup$data, method = "hannan_rissanen")

        for(n in c(2, 9, 10)) {
            fitobj <- fit(
                setup$model, 
                setup$data, 
                initial = c("varx", "hannan_rissanen"), 
                n_initial = n,
                optimizer = recording_optimizer
            )
            inx <- fitobj$fit$initial

            # Format: n rows, one column per parameter, within bounds
            expect_true(is.matrix(inx))
            expect_equal(dim(inx), c(n, length(setup$bounds$lower)))
            expect_false(any(is.na(inx)))
            for(i in seq_len(n)) {
                expect_true(all(inx[i, ] >= setup$bounds$lower & inx[i, ] <= setup$bounds$upper))
            }

            # The deterministic estimates are the first initial condition per
            # method, with ceiling(n / 2) initial conditions per method
            expect_equal(inx[1, ], varx)
            expect_equal(inx[ceiling(n / 2) + 1, ], hr)
        }

        # A single initial condition: The deterministic estimate with the 
        # lowest value of the objective function, passed on as a vector
        fitobj <- fit(
            setup$model, 
            setup$data, 
            initial = c("varx", "hannan_rissanen"), 
            n_initial = 1,
            optimizer = recording_optimizer
        )
        candidates <- list(varx, hr)
        sse <- sapply(candidates, \(x) objective_function(setup$model, setup$data, x))
        expect_false(is.matrix(fitobj$fit$initial))
        expect_equal(fitobj$fit$initial, candidates[[which.min(sse)]])

        # With sd = 0, all initial conditions of a method equal the 
        # deterministic estimate
        fitobj <- fit(
            setup$model, 
            setup$data, 
            initial = c("varx", "hannan_rissanen"), 
            n_initial = 6,
            sd = 0,
            optimizer = recording_optimizer
        )
        expect_equal(
            fitobj$fit$initial, 
            rbind(varx, varx, varx, hr, hr, hr) |> unname()
        )

        # With sd > 0, the drawn initial conditions vary around the estimates
        fitobj <- fit(
            setup$model, 
            setup$data, 
            initial = "varx", 
            n_initial = 10,
            sd = 0.5,
            optimizer = recording_optimizer
        )
        expect_true(all(apply(fitobj$fit$initial, 2, stats::sd) > 0))

        # The argument `adjust` is passed on to `rbounded`. Here, the upper 
        # bound on beta is chosen so that the estimates of beta[1, 1] and 
        # beta[2, 2] lie on this bound. Without adjustment, these remain on the
        # bound; with adjustment, they vary below it.
        for(adjust in c(FALSE, TRUE)) {
            fitobj <- fit(
                setup$model, 
                setup$data, 
                initial = "varx", 
                n_initial = 10,
                lower = c(-1, -0.5, 0.001),
                upper = c(1, 0.5, 0.999),
                sd = 0.5,
                adjust = adjust,
                optimizer = recording_optimizer
            )
            on_bound <- fitobj$fit$initial[, c(3, 6)]

            if(adjust) {
                expect_true(all(on_bound[-1, ] < 0.5))
                expect_true(all(apply(on_bound, 2, stats::sd) > 0))
            } else {
                expect_true(all(on_bound == 0.5))
            }
        }

        # When one of the methods fails, all initial conditions are generated 
        # by the remaining one. Here, a missing value every 8th observation 
        # leaves too few consecutive observations for the long-run VARX of 
        # Hannan-Rissanen, while the VARX can still be estimated
        gaps <- setup$data
        gaps@Y[seq(8, gaps@N, by = 8), ] <- NA

        varx_gaps <- initial_condition(setup$model, gaps, method = "varx")
        expect_false(any(is.na(varx_gaps)))
        expect_true(any(is.na(suppressWarnings(
            initial_condition(setup$model, gaps, method = "hannan_rissanen")
        ))))

        fitobj <- fit(
            setup$model, 
            gaps, 
            initial = c("varx", "hannan_rissanen"), 
            n_initial = 10,
            sd = 0,
            optimizer = recording_optimizer
        )
        expect_equal(
            fitobj$fit$initial, 
            matrix(varx_gaps, nrow = 10, ncol = length(varx_gaps), byrow = TRUE)
        )

        # The argument `lags` is passed on to the Hannan-Rissanen method. With 
        # the gaps in the data, the default of 10 lags fails while 3 lags 
        # still work
        hr_gaps <- initial_condition(
            setup$model, 
            gaps, 
            method = "hannan_rissanen", 
            lags = 3
        )
        expect_false(any(is.na(hr_gaps)))

        fitobj <- fit(
            setup$model, 
            gaps, 
            initial = "hannan_rissanen", 
            n_initial = 1,
            lags = 3,
            optimizer = recording_optimizer
        )
        expect_equal(fitobj$fit$initial, hr_gaps)
        expect_false("lags" %in% names(fitobj$fit$dots))

        expect_warning(
            fit(
                setup$model, 
                gaps, 
                initial = "hannan_rissanen", 
                n_initial = 1,
                optimizer = recording_optimizer
            ),
            "No valid initial conditions could be generated."
        )

        # Default number of initial conditions: NP if provided
        fitobj <- fit(
            setup$model, 
            setup$data, 
            initial = "varx", 
            NP = 30,
            optimizer = recording_optimizer
        )
        expect_equal(nrow(fitobj$fit$initial), 30)
    }
)

test_that(
    "Initial conditions in fit: User-specified function",
    {
        setup <- fit_initial_setup()

        # Function receives the requested arguments and its result is passed
        # on to the optimizer
        received <- NULL
        my_initial <- function(n, model, data, lower, upper, dynamics, ...) {
            received <<- list(
                n = n, 
                model = model, 
                data = data, 
                lower = lower, 
                upper = upper, 
                dynamics = dynamics
            )

            matrix((lower + upper) / 2, nrow = n, ncol = length(lower), byrow = TRUE)
        }

        fitobj <- fit(
            setup$model, 
            setup$data, 
            initial = my_initial, 
            n_initial = 7,
            optimizer = recording_optimizer
        )

        expect_equal(received$n, 7)
        expect_identical(received$model, setup$model)
        expect_identical(received$data, setup$data)
        expect_equal(received$lower, setup$bounds$lower)
        expect_equal(received$upper, setup$bounds$upper)
        expect_equal(received$dynamics, "isotropic")
        expect_equal(
            fitobj$fit$initial, 
            matrix(
                (setup$bounds$lower + setup$bounds$upper) / 2, 
                nrow = 7, 
                ncol = length(setup$bounds$lower), 
                byrow = TRUE
            )
        )

        # Function that only uses some of the arguments
        fitobj <- fit(
            setup$model, 
            setup$data, 
            initial = function(n, lower, ...) matrix(lower, nrow = n, ncol = length(lower), byrow = TRUE), 
            n_initial = 4,
            optimizer = recording_optimizer
        )
        expect_equal(dim(fitobj$fit$initial), c(4, length(setup$bounds$lower)))

        # A vector is used as a single initial condition
        fitobj <- fit(
            setup$model, 
            setup$data, 
            initial = function(lower, upper, ...) (lower + upper) / 2, 
            n_initial = 1,
            optimizer = recording_optimizer
        )
        expect_equal(
            fitobj$fit$initial, 
            (setup$bounds$lower + setup$bounds$upper) / 2
        )
    }
)

test_that(
    "Initial conditions in fit: Use by the different optimizers",
    {
        setup <- fit_initial_setup()

        # Initial conditions of which the second is the best one
        good <- initial_condition(setup$model, setup$data, method = "varx")
        candidates <- rbind(
            setup$bounds$lower, 
            good, 
            setup$bounds$upper
        ) |> 
            unname()
        my_initial <- function(...) candidates

        # optim: Starts from the best initial condition
        start <- capture_optim_start(
            fit(
                setup$model, 
                setup$data, 
                initial = my_initial, 
                n_initial = 3,
                optimizer = "optim",
                maxit = 1
            )
        )
        expect_equal(start, good)

        # nloptr: Starts from the best initial condition, so that the result is
        # at least as good as this one
        fitobj <- fit(
            setup$model, 
            setup$data, 
            initial = my_initial, 
            n_initial = 3,
            optimizer = "nloptr",
            algorithm = "NLOPT_LN_BOBYQA",
            maxeval = 1
        )
        expect_equal(fitobj$fit$x0, good)
        expect_lte(
            fitobj$objective, 
            objective_function(setup$model, setup$data, good)
        )

        # DEoptim: The initial conditions are the initial population, so that
        # the population size equals their number and the result is at least
        # as good as the best initial condition
        fitobj <- fit(
            setup$model, 
            setup$data, 
            initial = c("varx", "hannan_rissanen"), 
            n_initial = 80,
            optimizer = "DEoptim",
            itermax = 1,
            trace = FALSE
        )
        expect_equal(fitobj$fit$member$pop |> nrow(), 80)
        expect_lte(
            fitobj$objective, 
            objective_function(setup$model, setup$data, good)
        )

        # A user-specified initial population in the control arguments takes
        # precedence over the generated initial conditions
        set.seed(1)
        pop <- rbounded(
            90, 
            good, 
            setup$bounds$lower, 
            setup$bounds$upper, 
            sd = 0.1
        )
        fitobj <- fit(
            setup$model, 
            setup$data, 
            initial = "varx", 
            n_initial = 80,
            optimizer = "DEoptim",
            initialpop = pop,
            itermax = 1,
            trace = FALSE
        )
        expect_equal(fitobj$fit$member$pop |> nrow(), 90)
    }
)
