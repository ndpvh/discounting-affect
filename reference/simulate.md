# Method for simulating from a model

Takes in an instance of the
[`model-class`](https://github.com/ndpvh/discounting-affect/reference/model-class.md)
and simulates data according to this model and the specifications of the
user. Depends heavily on the trajectories created by
[`predict`](https://rdrr.io/r/stats/predict.html).

## Usage

``` r
# S4 method for class 'model'
simulate(object, X = NULL, Xfun = NULL, N = NULL)
```

## Arguments

- object:

  An instance of the
  [`model-class`](https://github.com/ndpvh/discounting-affect/reference/model-class.md)
  defining the model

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

## Value

An instance of the
[`dataset-class`](https://github.com/ndpvh/discounting-affect/reference/dataset-class.md)
containing the simulated data.

## Examples

``` r
# Define the model
my_model <- exponential(
  parameters = list(
    "alpha" = numeric(2), 
    "beta" = matrix(1:2, ncol = 1),
    "gamma" = diag(2) * 0.75
  ),
  covariance = diag(2)
)

# Simulate data for this model using a function for generating X
simulate(
  my_model,
  Xfun = \(x) rnorm(x, mean = 0, sd = 1),
  N = 10
)
#> An object of class "dataset"
#> 
#> Slot "Y": 10x2matrix
#>            [,1]       [,2]
#> [1,] -1.2176632  0.6663251
#> [2,] -1.6993306  0.6278055
#> [3,] -0.7359294 -3.3619319
#> [4,] -0.5889987 -2.5765699
#> [5,] -0.8193392  0.7752502
#> [6,]  3.1166478  3.1215656
#> 
#> Slot "X": 10x1matrix
#>            [,1]
#> [1,]  0.4837432
#> [2,] -0.1808893
#> [3,] -1.5902153
#> [4,] -0.8619526
#> [5,]  1.7387067
#> [6,]  0.5907821

# Simulate data for this model using predefined values of X
simulate(
  my_model,
  X = rnorm(10, mean = 0, sd = 1)
)
#> An object of class "dataset"
#> 
#> Slot "Y": 10x2matrix
#>            [,1]       [,2]
#> [1,] 0.06034245 -1.3559312
#> [2,] 1.61161401  1.7879175
#> [3,] 2.02296117  3.4074208
#> [4,] 0.81465428  3.5995229
#> [5,] 0.54021978 -0.4945725
#> [6,] 1.81976185  1.9889472
#> 
#> Slot "X": 10x1matrix
#>            [,1]
#> [1,] -0.2712448
#> [2,]  1.4377937
#> [3,]  0.4259820
#> [4,]  0.4078491
#> [5,] -0.9108618
#> [6,]  0.6139573
```
