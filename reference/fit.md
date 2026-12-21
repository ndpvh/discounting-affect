# Fit a model to data

This method enables the user to fit a model (defined in `model`) on a
particular dataset (defined in `data`). The estimation procedure makes
use of numerical optimization using either
[`DEoptim`](https://rdrr.io/pkg/DEoptim/man/DEoptim.html) or
[`nloptr`](https://astamm.github.io/nloptr/reference/nloptr.html), as
specified by the user. Estimation proceeds through an optimization
according to the output of the objective function of the provided model,
as defined through
[`objective_function`](https://github.com/ndpvh/discounting-affect/reference/objective_function.md),
thus using least-squares as optimization standard.

## Usage

``` r
fit(model, data, ...)

# S4 method for class 'model,dataset'
fit(
  model,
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
  ...
)

# S4 method for class 'distributed_lag,dataset'
fit(
  model,
  data,
  deterministic_fit = getOption("discounting.deterministic_fit", FALSE),
  dynamics = "isotropic",
  covariance = "symmetric",
  optimizer = "optim",
  lower = NULL,
  upper = NULL,
  method = "Nelder-Mead",
  na.rm = TRUE,
  ...
)
```

## Arguments

- model:

  Instance of the
  [`model-class`](https://github.com/ndpvh/discounting-affect/reference/model-class.md),
  defining the model to evaluate the objective function for.

- data:

  Instance of the
  [`dataset-class`](https://github.com/ndpvh/discounting-affect/reference/dataset-class.md)
  containing the data to fit the model to.

- ...:

  Arguments passed on to the control parameters of the optimizer, either
  to
  [`DEoptim.control`](https://rdrr.io/pkg/DEoptim/man/DEoptim.control.html),
  the `opts` argument of
  [`nloptr`](https://astamm.github.io/nloptr/reference/nloptr.html), the
  `control` list of the [`optim`](https://rdrr.io/r/stats/optim.html)
  function, or to the additional arguments of your own `optimizer`
  function (see Details).

- dynamics:

  Character denoting the structure of the dynamical matrices. Can either
  be `"anisotropic"` (completely free), `"symmetric"` (symmetric around
  the diagonal), and `"isotropic"` (diagonal). Note that this influences
  different parameters for different models, namely \\\Gamma\\ for the
  exponential discounting model, \\N\\ and \\K\\ for the
  quasi-hyperbolic discounting model, and \\\Gamma\\ and \\N\\ for the
  double-exponential discounting model. Defaults to `"isotropic"`.

- covariance:

  Character denoting the structure of covariance matrix. Can either by
  `"symmetric"` (symmetric around the diagonal) and `"isotropic"`
  (diagonal). Defaults to `"symmetric"`.

- optimizer:

  Character denoting the optimizer to use for the estimation. Can either
  be `"DEoptim"` for the differential evolution algorithm in
  [`DEoptim`](https://rdrr.io/pkg/DEoptim/man/DEoptim.html), `"nloptr"`
  for the library implemented in
  [`nloptr`](https://astamm.github.io/nloptr/reference/nloptr.html), or
  `"optim"` for the default optimization library in R. Defaults to
  `"optim"`. Alternatively, `optimizer` can also be a custom function
  that defines the estimation routine. To see what this function should
  look like, we refer the interested reader to the details.

- lower, upper:

  Numeric vector containing lower and upper bounds for the parameters in
  the estimation routine. Uses the same defaults as
  [`get_bounds`](https://github.com/ndpvh/discounting-affect/reference/get_bounds.md).

- method:

  Character denoting the method to be used for estimation. Ignored if
  `optimizer` is not `"optim"`, in which case the native arguments of
  the other optimization packages can be used.

- na.rm:

  Logical denoting whether to remove NAs in the calculation of the sum
  squared error. Defaults to `TRUE`.

- initial:

  Specification of the initial conditions of the optimization. Can be
  one of three things. First, `NULL` (default), in which case the
  optimizer generates its own initial conditions (a random draw within
  the bounds for `"nloptr"` and `"optim"`, the default initial
  population of `"DEoptim"`, or whatever a custom optimizer does).
  Second, a character vector containing `"varx"` and/or
  `"hannan_rissanen"`, in which case the initial conditions are derived
  from
  [`initial_condition`](https://github.com/ndpvh/discounting-affect/reference/initial_condition.md)
  using the provided method(s). Methods that fail (e.g., due to too many
  missing values) are dropped, and if all of them fail, a warning is
  given and the optimizer's own initial conditions are used instead. For
  each of the `m` remaining methods, `ceiling(n_initial / m)` initial
  conditions are generated: The deterministic estimate is used as the
  first one and the remaining ones are drawn around it through
  [`rbounded`](https://github.com/ndpvh/discounting-affect/reference/rbounded.md).
  Afterwards, only the first `n_initial` initial conditions are
  retained. Third, a function that generates the initial conditions
  itself. This function is called with the arguments `n` (`n_initial`),
  `model`, `data`, `lower` and `upper` (the bounds of the parameters,
  with one value per parameter, as used in the optimization), and
  `dynamics`. It is therefore advised to include `...` in the definition
  of this function, so that arguments that are not needed can be
  ignored. The function should return a matrix with one row per initial
  condition and one column per parameter, or a vector in case of a
  single initial condition. Note that the output of this function is
  used as is: It is the responsibility of the user to ensure that the
  initial conditions fall within the bounds of the parameters. See
  Details for how the initial conditions are used by the different
  optimizers.

- n_initial:

  Integer denoting the number of initial conditions to generate when
  `initial` is not `NULL`. Defaults to `NULL`, in which case the
  argument `NP` in `...` is used if provided. Otherwise, a warning is
  given and a single initial condition is used. If both `n_initial` and
  `NP` are provided, a warning is given and `NP` initial conditions are
  generated instead. Should be larger than `0`, otherwise an error is
  thrown.

- sd:

  Numeric denoting the standard deviation used by
  [`rbounded`](https://github.com/ndpvh/discounting-affect/reference/rbounded.md)
  when drawing initial conditions around the estimates of
  [`initial_condition`](https://github.com/ndpvh/discounting-affect/reference/initial_condition.md).
  Only used when `initial` is a character vector. Defaults to `0.25`.

- adjust:

  Logical denoting whether
  [`rbounded`](https://github.com/ndpvh/discounting-affect/reference/rbounded.md)
  should adjust the estimates of
  [`initial_condition`](https://github.com/ndpvh/discounting-affect/reference/initial_condition.md)
  when drawing initial conditions around them, ensuring variation in the
  initial conditions even when estimates lie on the bounds. Only used
  when `initial` is a character vector. Defaults to `FALSE`.

- lags:

  Integer denoting the number of lags of the long \\VARX\\ used in the
  first step of the Hannan-Rissanen method, passed on to
  [`initial_condition`](https://github.com/ndpvh/discounting-affect/reference/initial_condition.md).
  Only used when `initial` is a character vector. Defaults to `10`.

- deterministic_fit:

  Logical denoting whether to estimate the parameters of the distributed
  lag model through the analytic least-squares solution (`TRUE`) or
  through the numerical optimization used for the other models
  (`FALSE`). Only used for the
  [`distributed_lag-class`](https://github.com/ndpvh/discounting-affect/reference/distributed_lag-class.md).
  When `TRUE`, the arguments `dynamics`, `optimizer`, `lower`, `upper`,
  `method`, and `...` are ignored, as no numerical optimization (and
  therefore no bounds) is involved. Defaults to the value of the option
  `"discounting.deterministic_fit"`, or `FALSE` if this option is not
  set. Setting `options(discounting.deterministic_fit = TRUE)` therefore
  makes all fits of the distributed lag model analytic, including those
  performed inside of other functions (e.g.,
  [`recovery`](https://github.com/ndpvh/discounting-affect/reference/recovery.md)),
  while the other models remain estimated through numerical
  optimization.

## Value

An named list containing an instance of the
[`model-class`](https://github.com/ndpvh/discounting-affect/reference/model-class.md)
with the estimated parameters (`"model"`), the results of the
optimization procedure (`"fit"`), the value of the objective after
ending the optimization procedure (`"objective"`), the residuals of the
model (`"residuals"`), and a named vector containing the values of the
estimated parameters linked to a character vector explaining their
content (`"parameters"`).

## Details

Note that currently, least-squares estimation is assumed, meaning that
the covariance matrix is left out of the objective function. If
maximum-likelihood were needed instead, then this function would need to
change.

By default, the `fit` function performs optimizations through the
`optim` function in R, alternatively allowing users to make use of the
`DEoptim` or `nloptr` packages instead. For more difficult models,
however, it may be useful to have greater control over the optimization
procedure, for example by specifying your own initial conditions, by
using a combination of different optimization algorithms at once, or by
using another library not provided through this package.

In these cases, one can provide a function to the argument `optimizer`
instead of a string. This function should at least take in 3 argument: A
function representing the objective function, a lower bound for the
parameters, and an upper bound for these same parameters (cf. `optim`,
`DEoptim`, and `nloptr`). This function can furthermore take in
additional argument, for example specifying the maximal number of
iterations or controlling other aspects of the estimation routine. These
can be specified in the `fit` function through the optional arguments
`...`.

The custom optimization function should, minimally, output a named list
with slots `"parameters"` and `"objective"`, containing the final result
of the parameter estimation and the value of the objective function for
this final parameter set respectively. These will then be used by the
`fit` function as final results of the optimization procedure.

Initial conditions can be provided through the arguments `initial`,
`n_initial`, `sd`, and `adjust`. These result in a matrix of initial
conditions with one row per initial condition, which is used differently
depending on the optimizer. For `"DEoptim"`, the matrix is used as the
initial population (`initialpop` in
[`DEoptim.control`](https://rdrr.io/pkg/DEoptim/man/DEoptim.control.html)),
unless an initial population was provided by the user in `...`. If the
population size `NP` was provided as well, it takes precedence over
`n_initial` (see `n_initial`). If more initial conditions are generated
than requested (e.g., by a user-specified function in `initial`), only
the first ones are retained. For `"nloptr"` and `"optim"`, only the
initial condition with the lowest value of the objective function is
used as the starting point of the optimization. For a custom optimizer,
the initial conditions are passed on through the argument `initial`, but
only if the custom function has an argument with this name. Otherwise,
the initial conditions are not passed on. The same precedence of `NP` as
for `"DEoptim"` applies. Whenever `n_initial = 1`, a single initial
condition (a vector) is used for all optimizers, in which case
`"DEoptim"` ignores it.

## Examples

``` r
# Simulate data to use for this example
data <- simulate(
  quasi_hyperbolic(
    parameters = list(
      "alpha" = c(1, -1) ,
      "beta" = matrix(2, nrow = 2, ncol = 2),
      "nu" = diag(2) * 0.75,
      "kappa" = diag(2) * 0.5
    ),
    covariance = matrix(c(1, 0.25, 0.25, 1), nrow = 2, ncol = 2)
  ),
  X = matrix(rnorm(200), nrow = 100, ncol = 2)
)

# Evaluate the objective function for an exponential model with a particular
# set of parameters
fit(
  exponential(d = 2, k = 2),
  data,
  dynamics = "isotropic",
  covariance = "isotropic",
  optimizer = "DEoptim",
  itermax = 50,
  trace = FALSE
)
#> $model
#> Model of class "exponential":
#> 
#> Dimension: 2
#> Number of predictors: 2
#> Number of parameters: 10
#> 
#> Parameters:
#>   alpha: |  0.7935321  |
#>          |  -0.9454853  |
#> 
#>   beta: | 1.768492  2.042765 |
#>         | 1.990609  2.023304 |
#> 
#>   gamma: | 0.5357251  0.00 |
#>          | 0.00  0.4127304 |
#> 
#> 
#> Covariance: | 1.314203  0.00 |
#>             | 0.00  1.349098 |
#> 
#> $fit
#> $optim
#> $optim$bestmem
#>       par1       par2       par3       par4       par5       par6       par7 
#>  0.7935321 -0.9454853  1.7684921  1.9906091  2.0427647  2.0233037  0.5357251 
#>       par8 
#>  0.4127304 
#> 
#> $optim$bestval
#> [1] 274.7882
#> 
#> $optim$nfeval
#> [1] 4080
#> 
#> $optim$iter
#> [1] 50
#> 
#> 
#> $member
#> $member$lower
#>   par1   par2   par3   par4   par5   par6   par7   par8 
#> -1.000 -1.000 -5.000 -5.000 -5.000 -5.000  0.001  0.001 
#> 
#> $member$upper
#>  par1  par2  par3  par4  par5  par6  par7  par8 
#> 1.000 1.000 5.000 5.000 5.000 5.000 0.999 0.999 
#> 
#> $member$bestmemit
#>          par1       par2     par3     par4     par5     par6      par7
#> 1  -0.1170645 -0.7154018 1.886474 3.255927 1.279506 2.277159 0.1881756
#> 2  -0.1170645 -0.7154018 1.886474 3.255927 1.279506 2.277159 0.1881756
#> 3  -0.1170645 -0.7154018 1.886474 3.255927 1.279506 2.277159 0.1881756
#> 4  -0.1170645 -0.7154018 1.886474 3.255927 1.279506 2.277159 0.1881756
#> 5  -0.1170645 -0.7154018 1.886474 3.255927 1.279506 2.277159 0.1881756
#> 6  -0.1170645 -0.7154018 1.886474 3.255927 1.279506 2.277159 0.1881756
#> 7  -0.1170645 -0.7154018 1.886474 3.255927 1.279506 2.277159 0.1881756
#> 8   0.8083688 -0.5716925 3.182980 2.228702 2.013339 1.699002 0.3504470
#> 9   0.8083688 -0.5716925 3.182980 2.228702 2.013339 1.699002 0.3504470
#> 10  0.8083688 -0.5716925 3.182980 2.228702 2.013339 1.699002 0.3504470
#> 11  0.6933085 -0.8077475 1.835227 2.646756 1.462636 1.933118 0.3919607
#> 12  0.6933085 -0.8077475 1.835227 2.646756 1.462636 1.933118 0.3919607
#> 13  0.6933085 -0.8077475 1.835227 2.646756 1.462636 1.933118 0.3919607
#> 14  0.6933085 -0.8077475 1.835227 2.646756 1.462636 1.988222 0.3997920
#> 15  0.6933085 -0.8077475 1.835227 2.646756 1.462636 1.988222 0.3997920
#> 16  0.3022818 -0.7067537 1.897287 1.645893 2.660129 1.472875 0.4772433
#> 17  0.3022818 -0.7067537 1.897287 1.645893 2.660129 1.472875 0.4772433
#> 18  0.3022818 -0.7067537 1.897287 1.645893 2.660129 1.472875 0.4772433
#> 19  0.5469653 -0.5040822 1.369571 2.681050 1.932555 2.214463 0.6023489
#> 20  0.3022818 -0.7067537 1.897287 1.645893 2.440202 1.472875 0.4772433
#> 21  0.5469653 -0.5334359 1.369571 2.681050 1.932555 2.214463 0.6023489
#> 22  0.3353648 -0.8131150 1.847717 2.465136 2.693795 1.900145 0.3586251
#> 23  0.3892522 -0.7349467 1.501689 1.568950 2.279125 2.162018 0.4613102
#> 24  0.9607560 -0.6917257 1.664429 1.554145 2.054773 2.160469 0.6050045
#> 25  0.9607560 -0.6917257 1.664429 1.554145 2.054773 2.160469 0.6050045
#> 26  0.7472033 -0.7306861 1.953370 2.436537 2.064339 2.341014 0.5240818
#> 27  0.7472033 -0.7306861 1.953370 2.436537 2.064339 2.341014 0.5240818
#> 28  0.7472033 -0.7306861 1.953370 2.436537 2.064339 2.341014 0.5240818
#> 29  0.7428887 -0.7819923 1.971765 2.196022 1.800766 2.242222 0.4562821
#> 30  0.2935264 -0.9722731 1.909234 1.709365 2.120167 2.113211 0.5375201
#> 31  0.2935264 -0.9722731 1.909234 1.709365 2.120167 2.113211 0.5375201
#> 32  0.6985428 -0.9053732 1.768492 1.812243 1.939467 2.023304 0.4846949
#> 33  0.6985428 -0.9053732 1.768492 1.812243 1.939467 2.023304 0.4846949
#> 34  0.6985428 -0.9053732 1.768492 1.812243 1.939467 2.023304 0.4846949
#> 35  0.4909995 -0.9332635 1.900944 1.999151 2.157626 2.083400 0.5365491
#> 36  0.4909995 -0.9332635 1.900944 1.999151 2.157626 2.083400 0.5365491
#> 37  0.4909995 -0.9332635 1.900944 1.999151 2.157626 2.083400 0.5365491
#> 38  0.4909995 -0.9332635 1.900944 1.999151 2.157626 2.083400 0.5365491
#> 39  0.9478183 -0.9880250 1.971765 2.196022 2.018677 2.091101 0.5287322
#> 40  0.9478183 -0.9880250 1.971765 2.196022 2.018677 2.091101 0.5287322
#> 41  0.8895815 -0.9439771 1.901074 2.074873 1.985269 1.894640 0.5501818
#> 42  0.5770104 -0.9753177 1.913647 2.134032 2.121054 2.016961 0.5238310
#> 43  0.5770104 -0.9753177 1.913647 2.134032 2.121054 2.016961 0.5238310
#> 44  0.5770104 -0.9753177 1.913647 2.134032 2.121054 2.016961 0.5238310
#> 45  0.5770104 -0.9753177 1.913647 2.134032 2.121054 2.016961 0.5238310
#> 46  0.5770104 -0.9753177 1.913647 2.134032 2.121054 2.016961 0.5238310
#> 47  0.5770104 -0.9753177 1.913647 2.134032 2.121054 2.016961 0.5238310
#> 48  0.6985428 -0.9053732 1.768492 1.990609 2.042765 2.023304 0.5357251
#> 49  0.8071675 -0.9710004 1.869967 2.188471 2.145172 2.010734 0.5079031
#> 50  0.7935321 -0.9454853 1.768492 1.990609 2.042765 2.023304 0.5357251
#>         par8
#> 1  0.2397272
#> 2  0.2397272
#> 3  0.2397272
#> 4  0.2397272
#> 5  0.2397272
#> 6  0.2397272
#> 7  0.2397272
#> 8  0.6787942
#> 9  0.6787942
#> 10 0.6787942
#> 11 0.5127371
#> 12 0.5127371
#> 13 0.5127371
#> 14 0.5127371
#> 15 0.5127371
#> 16 0.6140904
#> 17 0.6140904
#> 18 0.6140904
#> 19 0.4677046
#> 20 0.6140904
#> 21 0.4677046
#> 22 0.3510593
#> 23 0.4072051
#> 24 0.4219077
#> 25 0.4219077
#> 26 0.3805130
#> 27 0.3805130
#> 28 0.3805130
#> 29 0.4738763
#> 30 0.4028380
#> 31 0.4028380
#> 32 0.4617891
#> 33 0.4617891
#> 34 0.4617891
#> 35 0.4229641
#> 36 0.4229641
#> 37 0.4229641
#> 38 0.4229641
#> 39 0.4314347
#> 40 0.4314347
#> 41 0.4724136
#> 42 0.4360355
#> 43 0.4360355
#> 44 0.4360355
#> 45 0.4360355
#> 46 0.4360355
#> 47 0.4360355
#> 48 0.4127304
#> 49 0.4372892
#> 50 0.4127304
#> 
#> $member$bestvalit
#>  [1] 729.1047 729.1047 729.1047 729.1047 729.1047 729.1047 729.1047 619.1258
#>  [9] 619.1258 619.1258 433.4275 433.4275 433.4275 431.6678 431.6678 418.6087
#> [17] 418.6087 418.6087 394.6981 392.0948 391.8335 389.5691 353.8747 345.0774
#> [25] 345.0774 325.9771 325.9771 325.9771 323.2835 312.6396 312.6396 291.3905
#> [33] 291.3905 291.3905 285.0267 285.0267 285.0267 285.0267 279.6492 279.6492
#> [41] 278.7989 278.0867 278.0867 278.0867 278.0867 278.0867 278.0867 277.7373
#> [49] 276.1849 274.7882
#> 
#> $member$pop
#>            [,1]       [,2]     [,3]     [,4]     [,5]     [,6]      [,7]
#>  [1,] 0.7368487 -0.9733232 1.760692 2.122269 2.080894 2.010578 0.5146382
#>  [2,] 0.5600656 -0.9874553 1.762203 1.963072 2.006439 1.992856 0.5368376
#>  [3,] 0.6303436 -0.9982267 1.827282 1.833238 2.377303 2.243507 0.4687248
#>  [4,] 0.9643553 -0.9849086 1.894235 1.823141 1.921529 1.993360 0.5507726
#>  [5,] 0.7191418 -0.9649808 1.694680 1.794523 2.259924 2.235684 0.4783890
#>  [6,] 0.5399658 -0.8922239 1.850997 2.243024 2.456321 2.066650 0.4797780
#>  [7,] 0.5584031 -0.8650666 1.833987 2.329475 2.310936 2.052799 0.4999930
#>  [8,] 0.8739930 -0.8261615 2.004063 1.792614 2.353566 2.033341 0.5123235
#>  [9,] 0.8106288 -0.9803511 1.971765 2.196022 2.018677 2.036453 0.5357538
#> [10,] 0.8248241 -0.9513502 1.801375 2.066825 2.120167 2.113211 0.5375201
#> [11,] 0.9324259 -0.9675151 2.213397 2.228702 1.766245 1.881934 0.4822706
#> [12,] 0.8957889 -0.9959393 1.985988 2.201824 1.929049 2.062016 0.5209429
#> [13,] 0.7478386 -0.9956395 1.761837 2.039155 2.256303 1.808305 0.5163200
#> [14,] 0.7827678 -0.8532283 1.925742 1.923581 1.968391 1.948106 0.4858655
#> [15,] 0.7055746 -0.9845574 1.783951 1.817083 2.242767 2.031281 0.5002123
#> [16,] 0.9395397 -0.9096237 1.579106 1.937577 2.145056 1.957850 0.5534153
#> [17,] 0.5117936 -0.9222217 1.653674 2.123017 2.117432 2.221284 0.5399251
#> [18,] 0.7472033 -0.9326261 1.925172 1.911918 1.874780 2.011441 0.5399471
#> [19,] 0.8895815 -0.9439771 1.901074 2.074873 1.985269 2.019649 0.5399099
#> [20,] 0.7573153 -0.9171391 1.413415 2.095336 1.735415 2.148489 0.6341790
#> [21,] 0.8144553 -0.9464052 1.960339 2.291291 2.164596 2.106310 0.5195361
#> [22,] 0.7245921 -0.9485830 1.878435 2.007900 1.969935 2.010230 0.5650483
#> [23,] 0.7935321 -0.9454853 1.768492 1.990609 2.042765 2.023304 0.5357251
#> [24,] 0.9394881 -0.9224506 1.968850 2.212100 2.288158 1.904304 0.5130425
#> [25,] 0.3492786 -0.8430283 1.447252 1.918177 2.260370 2.082067 0.5386952
#> [26,] 0.8835925 -0.8971021 1.719965 2.266436 2.268579 1.903041 0.4879192
#> [27,] 0.8543175 -0.8699465 1.951518 1.899984 2.193173 1.889500 0.4681786
#> [28,] 0.6722380 -0.8733123 1.767540 2.016815 2.155129 1.985489 0.5519220
#> [29,] 0.3516284 -0.9789377 1.771242 1.822546 1.820261 2.017656 0.4772433
#> [30,] 0.9559059 -0.9505074 2.141608 2.031848 2.212647 2.106291 0.5235226
#> [31,] 0.8853631 -0.9975168 2.043367 2.239881 1.979592 1.925724 0.5169919
#> [32,] 0.5852178 -0.8760178 1.526057 2.017360 1.856329 1.856445 0.5724194
#> [33,] 0.5770104 -0.9753177 1.913647 2.134032 2.121054 2.016961 0.5238310
#> [34,] 0.8824166 -0.9408168 1.832256 2.047076 2.053329 2.064521 0.5966788
#> [35,] 0.5763417 -0.8060785 1.893978 2.303647 2.286620 1.915492 0.5080454
#> [36,] 0.9087677 -0.9330309 2.052644 2.099103 2.164735 1.896324 0.5493260
#> [37,] 0.8455238 -0.8894771 1.835227 2.086061 2.166375 1.988222 0.5408381
#> [38,] 0.5921437 -0.9850797 1.668910 2.123316 2.163632 2.006742 0.5795214
#> [39,] 0.5420414 -0.9294847 1.843791 1.901309 2.054740 2.032942 0.5538903
#> [40,] 0.8703597 -0.9792706 1.942409 2.132359 2.023408 1.732513 0.5615843
#> [41,] 0.3174863 -0.9201253 1.813117 2.157876 2.128395 1.907338 0.3964339
#> [42,] 0.8265252 -0.9247163 2.071567 2.052824 2.236738 2.131505 0.5077511
#> [43,] 0.8895187 -0.8778845 1.967229 1.745726 2.080833 2.240328 0.5009847
#> [44,] 0.6584741 -0.8252901 1.955132 2.003865 2.256174 2.091984 0.4716656
#> [45,] 0.7383149 -0.9416866 1.420294 1.984263 1.932555 2.214463 0.6023489
#> [46,] 0.7883100 -0.9776104 1.884931 1.951540 1.879936 1.900145 0.5137027
#> [47,] 0.6756476 -0.8124363 1.758291 2.173335 2.122677 2.041034 0.4946979
#> [48,] 0.7232656 -0.9889403 1.829476 2.223739 2.054773 2.160469 0.5263376
#> [49,] 0.7473080 -0.8542812 2.040139 2.059614 2.155295 2.011311 0.5032171
#> [50,] 0.3418103 -0.9879760 1.858806 2.097870 2.583107 2.074673 0.4754125
#> [51,] 0.5111293 -0.8728543 1.918771 2.929718 2.044976 1.951599 0.4999063
#> [52,] 0.4722244 -0.9735126 1.833336 1.907849 2.057388 1.822361 0.5447853
#> [53,] 0.9580017 -0.9485569 2.108581 2.098189 1.931174 2.024963 0.4948166
#> [54,] 0.6040091 -0.9256572 1.382651 1.800974 2.497416 2.227272 0.4752193
#> [55,] 0.5506087 -0.9219496 1.795162 1.951042 2.167726 1.977383 0.5000497
#> [56,] 0.8679312 -0.9581081 1.774564 2.127977 1.818473 1.950237 0.5214996
#> [57,] 0.7025657 -0.9907206 1.861732 1.833398 2.034486 1.950912 0.5089698
#> [58,] 0.5698246 -0.9181862 1.737769 2.049632 2.157626 2.083400 0.5365491
#> [59,] 0.4746032 -0.9851242 1.703549 1.731773 2.182648 2.049586 0.4969627
#> [60,] 0.7609678 -0.9699703 1.936621 2.096717 2.036084 1.997365 0.4931998
#> [61,] 0.5620540 -0.9418008 1.837347 1.960244 2.026007 2.015585 0.4962565
#> [62,] 0.6631345 -0.9308047 1.900334 2.144965 2.385778 2.041521 0.4817157
#> [63,] 0.9098757 -0.8630364 2.016312 2.095678 2.198154 2.097145 0.5269456
#> [64,] 0.7889802 -0.8931804 1.971582 1.965582 1.963230 2.089307 0.5325734
#> [65,] 0.9258838 -0.9766767 1.527618 2.435218 2.271781 1.911967 0.5214446
#> [66,] 0.7360065 -0.8150116 2.041100 1.970965 1.545823 2.024114 0.5156348
#> [67,] 0.6589646 -0.8428379 1.796480 1.997473 2.030727 2.054412 0.4566283
#> [68,] 0.6991872 -0.7935693 1.712709 2.179891 2.171111 2.094103 0.5481742
#> [69,] 0.6716196 -0.8984927 1.864917 1.949274 2.302474 2.005481 0.4895390
#> [70,] 0.8141574 -0.9648829 1.951912 1.982858 2.187643 1.922638 0.4821808
#> [71,] 0.6866668 -0.8544701 1.570098 2.088255 1.983815 2.100546 0.5607067
#> [72,] 0.8071675 -0.9710004 1.869967 2.188471 2.145172 2.010734 0.5079031
#> [73,] 0.5197519 -0.9115016 1.592576 2.031877 2.048654 2.051744 0.5356821
#> [74,] 0.4934775 -0.9849186 1.791506 1.915308 2.013184 2.063021 0.5374380
#> [75,] 0.7161877 -0.8388057 1.677313 2.253339 1.847116 2.120603 0.5388675
#> [76,] 0.5750537 -0.8731764 1.488523 2.174853 2.057602 2.023644 0.6104956
#> [77,] 0.8283119 -0.9879026 1.816645 2.273963 2.019675 1.939084 0.5698986
#> [78,] 0.8747408 -0.9694531 1.851838 2.027721 1.990932 2.062534 0.4826504
#> [79,] 0.8273508 -0.9807441 1.967265 2.006770 2.060842 2.076750 0.5700565
#> [80,] 0.6895202 -0.9905630 1.652624 1.877370 2.442215 1.972699 0.5081205
#>            [,8]
#>  [1,] 0.5087664
#>  [2,] 0.3557839
#>  [3,] 0.4115184
#>  [4,] 0.5100320
#>  [5,] 0.3738455
#>  [6,] 0.4753280
#>  [7,] 0.3723300
#>  [8,] 0.3923120
#>  [9,] 0.4290639
#> [10,] 0.3741154
#> [11,] 0.4253830
#> [12,] 0.3767995
#> [13,] 0.4826281
#> [14,] 0.4619494
#> [15,] 0.4777317
#> [16,] 0.4426746
#> [17,] 0.4263704
#> [18,] 0.4374921
#> [19,] 0.4724136
#> [20,] 0.4224267
#> [21,] 0.4572782
#> [22,] 0.4162341
#> [23,] 0.4127304
#> [24,] 0.3705694
#> [25,] 0.4663336
#> [26,] 0.4396109
#> [27,] 0.4559334
#> [28,] 0.4382862
#> [29,] 0.4525722
#> [30,] 0.3938988
#> [31,] 0.4426385
#> [32,] 0.4937785
#> [33,] 0.4360355
#> [34,] 0.4277990
#> [35,] 0.4101718
#> [36,] 0.4850723
#> [37,] 0.4448390
#> [38,] 0.4801551
#> [39,] 0.4122800
#> [40,] 0.4605724
#> [41,] 0.3849250
#> [42,] 0.4370022
#> [43,] 0.4105323
#> [44,] 0.4746954
#> [45,] 0.4493900
#> [46,] 0.4532677
#> [47,] 0.4072051
#> [48,] 0.4150114
#> [49,] 0.4469227
#> [50,] 0.4144603
#> [51,] 0.3907929
#> [52,] 0.4936082
#> [53,] 0.4566924
#> [54,] 0.4346787
#> [55,] 0.3974464
#> [56,] 0.5016390
#> [57,] 0.4636740
#> [58,] 0.4229641
#> [59,] 0.4149609
#> [60,] 0.4725980
#> [61,] 0.4810740
#> [62,] 0.3598728
#> [63,] 0.4451952
#> [64,] 0.4610507
#> [65,] 0.4384443
#> [66,] 0.4512342
#> [67,] 0.4539711
#> [68,] 0.4384710
#> [69,] 0.4544869
#> [70,] 0.3634290
#> [71,] 0.4484813
#> [72,] 0.4372892
#> [73,] 0.4851821
#> [74,] 0.4320349
#> [75,] 0.3985063
#> [76,] 0.4900399
#> [77,] 0.3856686
#> [78,] 0.4367373
#> [79,] 0.4055279
#> [80,] 0.3989405
#> 
#> $member$storepop
#> list()
#> 
#> 
#> attr(,"class")
#> [1] "DEoptim"
#> 
#> $objective
#> [1] 274.7882
#> 
#> $residuals
#>                [,1]        [,2]
#>   [1,] -1.013782116  0.57417688
#>   [2,] -0.179170270 -0.87853985
#>   [3,]  1.056282681 -0.19006637
#>   [4,]  0.355947450  0.34848908
#>   [5,] -0.246308967  0.77436529
#>   [6,] -1.608536935 -2.25140944
#>   [7,] -0.215430567  0.29787773
#>   [8,]  1.673937711 -0.01058515
#>   [9,] -0.551647987 -0.63592751
#>  [10,]  2.452879706  0.90533788
#>  [11,]  1.851248407 -0.43762502
#>  [12,] -1.515590262 -0.20654695
#>  [13,] -0.325464654 -1.14034146
#>  [14,] -0.001399359  0.04075755
#>  [15,]  1.466493624  1.94427832
#>  [16,]  0.385989683 -1.56774134
#>  [17,] -0.650611729 -1.71635189
#>  [18,] -0.213225634  0.99723079
#>  [19,] -1.214147659  0.83221088
#>  [20,]  2.454163162  1.41992048
#>  [21,] -0.040838045  0.21731417
#>  [22,] -1.288297306 -0.98314774
#>  [23,]  0.384455171 -0.78918536
#>  [24,]  0.703528498  2.11670858
#>  [25,] -1.523197149 -0.86894625
#>  [26,]  2.263764572  1.03473409
#>  [27,]  0.127721464  0.71770315
#>  [28,]  0.548167167 -2.53832031
#>  [29,]  0.141015521 -0.76422697
#>  [30,] -0.637652458 -2.03133625
#>  [31,]  1.483562336 -0.04626669
#>  [32,] -0.277526528 -0.12395884
#>  [33,]  0.842333420  0.62467669
#>  [34,]  0.709008276  1.71004514
#>  [35,] -1.309452659 -0.78537321
#>  [36,]  0.416930661 -0.38297159
#>  [37,] -0.726492796 -2.24305299
#>  [38,]  0.436888192 -0.64941386
#>  [39,] -1.646498013 -1.15610615
#>  [40,] -1.463058009 -2.53929032
#>  [41,]  0.026745118  1.61488478
#>  [42,] -0.139214948  0.98123772
#>  [43,] -0.864909099  0.05431933
#>  [44,] -0.064406871 -0.54742923
#>  [45,]  1.150009739  0.49959029
#>  [46,] -1.079802816 -1.96393512
#>  [47,]  0.891594416  0.63760175
#>  [48,]  1.070712303  0.36794564
#>  [49,] -0.994993296  0.09273197
#>  [50,]  2.022980095  0.08877399
#>  [51,]  0.790423146 -0.30880156
#>  [52,]  2.299412823  1.14388642
#>  [53,]  0.639161169  0.16169995
#>  [54,] -1.788978833 -1.75780716
#>  [55,] -0.880417154  0.93986478
#>  [56,]  0.818570698  0.57150640
#>  [57,] -0.318341605 -0.41363142
#>  [58,]  0.174647645  0.67566586
#>  [59,]  0.944767934 -0.55733912
#>  [60,]  1.606733412  0.90618423
#>  [61,] -1.240593807  1.36209122
#>  [62,] -0.438754877 -0.12293410
#>  [63,] -1.563172101 -1.55500160
#>  [64,] -3.050393856 -2.53439349
#>  [65,] -0.915460313 -2.07914429
#>  [66,]  0.451548535  0.23104722
#>  [67,] -0.439702568 -1.37644015
#>  [68,] -0.748852510 -0.19118663
#>  [69,]  0.767828668 -0.74262707
#>  [70,] -1.208502920  0.59243227
#>  [71,]  0.687597404 -0.35788322
#>  [72,]  1.030445544 -0.20084658
#>  [73,] -1.183498613 -0.87942419
#>  [74,]  0.683805698  0.45878253
#>  [75,] -0.067822462 -1.62449886
#>  [76,]  1.579768971 -1.88640111
#>  [77,] -1.551367307 -0.84656837
#>  [78,] -1.014671484 -1.48070617
#>  [79,] -1.552883817 -3.79963090
#>  [80,] -3.008948507 -0.70141918
#>  [81,] -0.704697783 -1.18014927
#>  [82,]  0.575290482 -1.08024091
#>  [83,] -1.196574768 -2.05351782
#>  [84,]  0.335276473 -0.12624246
#>  [85,]  0.796496498 -0.18201688
#>  [86,] -2.045382317 -1.92666126
#>  [87,] -1.180882362 -1.71391797
#>  [88,]  1.227870842  1.76231611
#>  [89,]  0.099266017 -0.09305542
#>  [90,] -0.105445280 -0.24401701
#>  [91,] -0.734340464  0.73013096
#>  [92,]  0.797913478  1.20342842
#>  [93,]  0.951891837  0.13910957
#>  [94,] -0.306498994 -0.77515562
#>  [95,] -0.552533326 -1.42583855
#>  [96,] -0.303471846  0.22742040
#>  [97,]  1.495005215  0.86035418
#>  [98,]  0.209133623 -1.67525911
#>  [99,]  0.556393646 -0.90083628
#> [100,] -0.593018293  0.28103099
#> 
#> $parameters
#>    alpha_1    alpha_2    beta_11    beta_21    beta_12    beta_22   gamma_11 
#>  0.7935321 -0.9454853  1.7684921  1.9906091  2.0427647  2.0233037  0.5357251 
#>   gamma_22   sigma_11   sigma_22 
#>  0.4127304  1.3142026  1.3490979 
#> 
```
