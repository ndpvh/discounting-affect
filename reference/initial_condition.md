# Define an initial condition for the estimation procedure

This function defines starting values from which the estimation
procedure can be initialized, usually leading to a more robust and more
speedy estimation.

## Usage

``` r
initial_condition(model, data, ...)

# S4 method for class 'exponential,dataset'
initial_condition(
  model,
  data,
  method = "varx",
  dynamics = "isotropic",
  lower = NULL,
  upper = NULL,
  lags = 10
)

# S4 method for class 'quasi_hyperbolic,dataset'
initial_condition(
  model,
  data,
  method = "varx",
  dynamics = "isotropic",
  lower = NULL,
  upper = NULL,
  lags = 10
)

# S4 method for class 'double_exponential,dataset'
initial_condition(
  model,
  data,
  method = "varx",
  dynamics = "isotropic",
  lower = NULL,
  upper = NULL,
  lags = 10
)

# S4 method for class 'distributed_lag,dataset'
initial_condition(model, data, lower = NULL, upper = NULL, ...)
```

## Arguments

- model:

  Instance of the
  [`model-class`](https://github.com/ndpvh/discounting-affect/reference/model-class.md),
  defining the model to compute the starting values for.

- data:

  Instance of the
  [`dataset-class`](https://github.com/ndpvh/discounting-affect/reference/dataset-class.md)
  containing the data to fit the model to.

- ...:

  Additional arguments passed on to the methods.

- method:

  Character denoting the least-squares solution to use. Either `"varx"`
  or `"hannan_rissanen"`. Defaults to `"varx"`.

- dynamics:

  Character denoting the structure of the dynamical matrices. Can either
  be `"anisotropic"`, `"symmetric"`, or `"isotropic"`. Assuming you will
  use these initial conditions in the estimation procedure, this should
  have the same value as the one passed on to
  [`fit`](https://github.com/ndpvh/discounting-affect/reference/fit.md).
  Defaults to `"isotropic"`.

- lower, upper:

  Numeric vector containing lower and upper bounds for the parameters.
  Uses the same defaults as
  [`get_bounds`](https://github.com/ndpvh/discounting-affect/reference/get_bounds.md).

- lags:

  Integer denoting the number of lags of the long \\VARX\\ in the first
  step of the `"hannan_rissanen"` method. Ignored when
  `method = "varx"`. Defaults to `10`.

## Value

Numeric vector containing the starting values of the parameters, in the
same shape and order as the parameter vector used in the optimization of
[`fit`](https://github.com/ndpvh/discounting-affect/reference/fit.md).

## Details

For all discounting models, initial conditions are based on the
autoregressive representations of the models. Specifically, the
exponential discounting model is a special case of the \\VARMAX(1, 1,
0)\\, the quasi-hyperbolic of the \\VARMAX(1, 1, 1)\\, and the
double-exponential of the \\VARMAX(2, 2, 1)\\.

Parameters of each \\VARMAX\\ are estimated through a closed-form least
squares solution, using one of two methods (defined through the
`methods` argument. First, `"varx"` (default) uses the parameters of a
corresponding \\VARX\\ instead of a \\VARMAX\\. Second,
`"hannan_rissanen"` uses the two-step procedure proposed by Hannan and
Rissanen (1982) in which first a multi-lagged \\VARX\\ is estimated and
used to estimate the innovations \\\bm{\epsilon}\\, after which these
residuals are included in the estimation of the more general \\VARMAX\\.
The second procedure is a bit more involved but may lead to more
accurate parameter estimates to-be-used as initial conditions in the
estimation procedure.

From these estimates, parameters of the discounting models are then
computed according to their relationship to these models, as described
in Vanhasbroeck et al. (2024) and in the Supplementary Materials of the
paper.

## Examples

``` r
# Create an exponential discounting model 
model <- exponential(
  parameters = list(
    "alpha" = 0.5, 
    "beta" = as.matrix(2),
    "gamma" = as.matrix(0.75)
  ),
  covariance = as.matrix(1)
)

# Simulate data from this model
data <- simulate(
  model,
  X = rnorm(200)
)

# Starting values based on the VARX solution
initial_condition(
  exponential(), 
  data
)
#> [1] 0.4494653 1.8417865 0.6462390

# Starting values based on the Hannan-Rissanen solution
initial_condition(
  exponential(), 
  data, 
  method = "hannan_rissanen"
)
#> [1] 0.3830233 2.0426539 0.7309712
```
