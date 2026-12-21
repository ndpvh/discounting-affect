# Simulate and estimate a model

This function takes in one or two models of a same dimensionality and
simulates data with the first and estimates the second model on those
data. This allows users to perform recovery studies – the topic of which
is to find out how accurately the parameters a model can be estimated –
and to perform distinguishability studies – the topic of which is to
find out how well we can distinguish between one or the other model
based on their fit or some statistics.

## Usage

``` r
recovery(sim_model, ...)

# S4 method for class 'model'
recovery(
  sim_model,
  fit_model = NULL,
  iterations = 100,
  fx = list(),
  X = NULL,
  Xfun = NULL,
  N = NULL,
  dynamics = "isotropic",
  covariance = "symmetric",
  sim_dynamics = dynamics,
  sim_covariance = covariance,
  fit_dynamics = dynamics,
  fit_covariance = covariance,
  print_iteration = TRUE,
  print_content = "",
  ...
)
```

## Arguments

- sim_model:

  An instance of the
  [`model-class`](https://github.com/ndpvh/discounting-affect/reference/model-class.md)
  with which the data will be generated/simulated. Note that this model
  can be empty: Parameters will be simulated automatically within this
  function.

- ...:

  Arguments passed on to
  [`fit`](https://github.com/ndpvh/discounting-affect/reference/fit.md).

- fit_model:

  An instance of the
  [`model-class`](https://github.com/ndpvh/discounting-affect/reference/model-class.md)
  that will be estimated on the simulated data. Note that this model can
  be empty, but should have a same dimensionality (that is, `d` and `k`)
  as `sim_model`. By default, `fit_model` is equal to `sim_model`

- iterations:

  Integer denoting the number of iterations to run for the
  recovery/distinguishability study. Defaults to `100`.

- fx:

  Named list of functions that take the output of the estimation
  procedure and summarize it in a way. The function should take in the
  output of
  [`fit`](https://github.com/ndpvh/discounting-affect/reference/fit.md)
  as its first argument and should return a single value. If the
  function additionally has an argument `data`, the simulated dataset on
  which the model was estimated is passed to it as well (e.g.,
  [`rsquared`](https://github.com/ndpvh/discounting-affect/reference/rsquared.md)).
  Examples of functions that may be useful to include are estimates of
  \\AIC\\ and \\BIC\\. Defaults to an empty list.

- X:

  Numeric vector or numeric matrix containing the values of the
  predictor variable(s). If a numeric vector, the dimension `k` of the
  predictor variables within `object` should be equal to `1`. If a
  numeric matrix, the dimension `k` of the predictor variables within
  `object` should be equal to the number of columns provided to this
  argument. The length of the provided vector or the number of rows of
  the provided matrix will determine the number of simulated datapoints.
  Defaults to `NULL`. If provided, it overrides the value of `Xfun`.

- Xfun:

  Function or a list of functions that define how the values of the
  predictor variable(s) should be generated. The functions should take
  in a single argument `N` defining the number of values generated for
  this predictor variable, and hence the number of datapoints that
  should be generated for the simulation. If a list, then the result of
  each function in the list will be bound together in a matrix. Defaults
  to `NULL`.

- N:

  Number of datapoints to simulate. Passed on to `Xfun` when defined.
  Defaults to `NULL`.

- dynamics, sim_dynamics, fit_dynamics:

  Character denoting the structure of the dynamic parameters of the
  models. See
  [`fill`](https://github.com/ndpvh/discounting-affect/reference/fill.md)
  for guidance on their potential values. By default, both the
  simulation and fitting model are `"isotropic"`.

- covariance, sim_covariance, fit_covariance:

  Character denoting the structure of the covariance matrix for the
  models. See
  [`fill`](https://github.com/ndpvh/discounting-affect/reference/fill.md)
  for guidance on their potential values. By default, both the
  simulation and fitting model are `"symmetric"`.

- print_iteration:

  Logical denoting whether to print the iteration of the recovery at
  this moment. Defaults to `TRUE`.

- print_content:

  Character containing information that you would wish to print
  alongside the iteration. Gets printed before the iteration itself.
  Defaults to an empty string.

## Value

Named list containing a `data.frame` with simulated parameters (under
`"simulate"`) and a `data.frame` with estimated parameters, the result
of the objective function, and other statistics that users can compute
based on the output of
[`fit`](https://github.com/ndpvh/discounting-affect/reference/fit.md).

## Examples

``` r
# Create a study in which we simulate from a slightly more complicated model
# and estimate a simpler model, both based on the exponential discounting 
# model
recovery(
  exponential(d = 1, k = 1),

  # Specifications of the recovery
  iterations = 10,
  fx = list(
    "aic" = function(x) 
      (length(x$residuals) * log(x$objective) / length(x$residuals) + 2 * length(x$parameters))
  ),

  # Arguments for simulate
  Xfun = \(x) rnorm(x),
  N = 25, 
  sim_dynamics = "symmetric",
  sim_covariance = "symmetric",

  # Arguments for fit
  fit_dynamics = "isotropic",
  fit_covariance = "isotropic",
  itermax = 25,
  trace = FALSE
)
#> 
  1                    
#> Warning: unknown names in control: itermax
#> 
  2                    
#> Warning: unknown names in control: itermax
#> 
  3                    
#> Warning: unknown names in control: itermax
#> 
  4                    
#> Warning: unknown names in control: itermax
#> 
  5                    
#> Warning: unknown names in control: itermax
#> 
  6                    
#> Warning: unknown names in control: itermax
#> 
  7                    
#> Warning: unknown names in control: itermax
#> 
  8                    
#> Warning: unknown names in control: itermax
#> 
  9                    
#> Warning: unknown names in control: itermax
#> 
  10                    
#> Warning: unknown names in control: itermax
#> $simulate
#>        alpha_1    beta_11    gamma_11   sigma_11
#> 1   0.53695037  2.2154394 0.022966856 0.14765134
#> 2   0.86017039 -4.4066647 0.320740206 0.96430158
#> 3   0.71714989 -1.4595655 0.580737810 0.60423057
#> 4   0.04900596  2.8833509 0.489174475 0.64684467
#> 5  -0.25157239 -4.6839235 0.122464146 0.04334646
#> 6   0.76427866 -2.8849322 0.283830304 0.36607427
#> 7   0.78980136  2.7977305 0.229686864 0.15570168
#> 8  -0.74556566  2.9568844 0.191389656 0.82048537
#> 9   0.45654421 -0.2737825 0.916250912 0.09383665
#> 10 -0.58829064 -4.9993409 0.005337048 0.01359942
#> 
#> $fit
#>        alpha_1    beta_11   gamma_11   sigma_11  objective       aic
#> 1   0.52744430  2.2136857 0.05621419 0.13807869  3.3139156  9.198130
#> 2   0.92675415 -4.4648961 0.26190687 0.34496644  8.2791947 10.113746
#> 3   0.82895554 -1.4933889 0.68000774 0.59124114 14.1897873 10.652522
#> 4  -0.09896713  2.7087652 0.47372617 0.59896745 14.3752189 10.665506
#> 5  -0.27884304 -4.6514319 0.12191590 0.03052626  0.7329008  7.689255
#> 6   0.96171974 -3.0386898 0.30647338 0.28500243  6.8400591  9.922796
#> 7   0.91159033  2.7145574 0.22460251 0.23041381  5.5299327  9.710176
#> 8  -0.79624610  2.9703950 0.14606690 0.87859669 21.0863207 11.048625
#> 9   0.77226001 -0.1582322 0.72761790 0.11747010  2.8192826  9.036482
#> 10 -0.54694404 -4.9968929 0.00555779 0.01264386  0.3039241  6.809023
#> 
```
