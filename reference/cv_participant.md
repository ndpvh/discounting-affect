# Cross-validate one model for one participant

Performs blocked cross-validation for a single model and participant.
The model is estimated with each consecutive fold of the dependent
variables withheld in turn, after which its predictions are evaluated on
the held-out observations. The returned pooled RMSE pools the squared
errors across all held-out observations, rather than averaging
fold-level RMSE values. Folds of which the estimation fails are skipped.

## Usage

``` r
cv_participant(data, model_empty, optimizer, k = 5, folds = NULL, ...)
```

## Arguments

- data:

  Instance of the
  [`dataset-class`](https://github.com/ndpvh/discounting-affect/reference/dataset-class.md)
  containing the data of a single participant.

- model_empty:

  Instance of the
  [`model-class`](https://github.com/ndpvh/discounting-affect/reference/model-class.md)
  without estimated parameters (e.g., `exponential(d = 1, k = 1)`), of
  which the dimensionalities `d` and `k` correspond to the number of
  dependent and independent variables in `data`.

- optimizer:

  Character or function denoting the optimizer to use for the
  estimation, passed on to
  [`fit`](https://github.com/ndpvh/discounting-affect/reference/fit.md).
  Can either be `"DEoptim"`, `"nloptr"`, `"optim"`, or a custom function
  that defines the estimation routine (see the details of
  [`fit`](https://github.com/ndpvh/discounting-affect/reference/fit.md)).

- k:

  Integer denoting the number of folds of approximately equal size, used
  when `folds` is `NULL`. Defaults to `5`.

- folds:

  List containing the row indices of each held-out fold. Defaults to
  `NULL`, in which case `k` folds of approximately equal size are made.

- ...:

  Additional arguments passed on to
  [`fit`](https://github.com/ndpvh/discounting-affect/reference/fit.md),
  such as the control parameters of the optimizer or the specification
  of the initial conditions.

## Value

Named list containing the pooled RMSE per dependent variable
(`"pooled_rmse"`), the RMSE per fold and dependent variable
(`"fold_rmse"`), the number of folds that could be evaluated per
dependent variable (`"n_valid_folds"`), the number of held-out
observations per fold and dependent variable (`"n_ratings"`), and the
estimated parameters per fold (`"fold_parameters"`).

## Examples

``` r
# Simulate data of a single participant from the exponential discounting 
# model
data <- simulate(
  exponential(
    parameters = list(
      "alpha" = 0, 
      "beta" = as.matrix(1),
      "gamma" = as.matrix(0.5)
    ),
    covariance = as.matrix(0.25)
  ),
  X = rnorm(50)
)

# Cross-validate the exponential discounting model using 2 folds
cv_participant(
  data,
  exponential(),
  optimizer = "DEoptim",
  k = 2,
  itermax = 10,
  trace = FALSE
)
#> $pooled_rmse
#> [1] 0.5686451
#> 
#> $fold_rmse
#>           [,1]
#> [1,] 0.5252725
#> [2,] 0.6089362
#> 
#> $n_valid_folds
#> [1] 2
#> 
#> $n_ratings
#>      [,1]
#> [1,]   25
#> [2,]   25
#> 
#> $fold_parameters
#> $fold_parameters[[1]]
#>     alpha_1     beta_11    gamma_11    sigma_11 
#> 0.001317891 1.072035092 0.593021453 0.340159269 
#> 
#> $fold_parameters[[2]]
#>   alpha_1   beta_11  gamma_11  sigma_11 
#> 0.1890816 0.9581142 0.3609184 0.1574769 
#> 
#> 
```
