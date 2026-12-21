# Constructor for the [`distributed_lag-class`](https://github.com/ndpvh/discounting-affect/reference/distributed_lag-class.md)

Defines an instance of the
[`distributed_lag-class`](https://github.com/ndpvh/discounting-affect/reference/distributed_lag-class.md),
that is the class defining the distributed lag model. For the
mathematical equations and how to specify them in this constructor,
users can look at the details. For more information on the model itself,
see the vignette on the model definitions.

## Usage

``` r
distributed_lag(
  d = NA,
  k = NA,
  lag = 0,
  parameters = NULL,
  covariance = NULL,
  cholesky = FALSE
)
```

## Arguments

- d:

  Integer denoting the number of dimensions of the model. Defaults to
  `NA`, in which case this dimensionality is inferred from the
  parameters. Note that if `d` and `k` are both defined while
  `parameters` is left unspecified, then the model will automatically
  create an empty model of the specified dimensionality.

- k:

  Integer denoting the number of independent variables. Defaults to
  `NA`, in which case this dimensionality is inferred from the
  parameters.

- lag:

  Integer denoting the number of lags in the model. Having lag at \`0\`
  is equivalent a linear regression with no lagged covariates. Defaults
  to \`0\`.

- parameters:

  List containing the parameters relevant to a particular model
  instance. Defaults to `NULL`, creating an empty model with \\d = 1\\
  and \\k = 1\\ (unless `d` and `k` are specified).

- covariance:

  Numeric matrix denoting the residual covariance of the model. Default
  to `NULL`, creating a matrix of `0`s with the dimensionality implied
  by `d`.

- cholesky:

  Logical denoting whether `covariance` is a lower-triangular
  decomposition matrix instead of an actual covariance matrix. Defaults
  to `FALSE`.

## Value

Instance of
[`double_exponential-class`](https://github.com/ndpvh/discounting-affect/reference/double_exponential-class.md).
Note that if the eigenvalues of \\\Gamma\\ are larger than those of
\\N\\, the two are switched in order and \\\omega\\ is adjusted to fit
this switch

## Details

Compared to the discounting models defined in this package, the
distributed lag model is a completely free model, assuming that the
stimuli have an effect that lasts until a particular \`lag\` is reached,
after which the effect reduces to zero. Before that lag, the model
allows for complete flexibility in the effect the stimuli may have on
current affect, therefore not restricting potential decay of such
influence to a particular shape (unlike the discounting models). The
model can be defined as:

\$\$\boldsymbol{y}\_t = \boldsymbol{\alpha} + \sum\_{j = 0}^t B_j
\boldsymbol{x}\_{t - j} + \boldsymbol{\epsilon}\_t\$\$

where \\\boldsymbol{\alpha}\\ is a \\d\\-dimensional vector representing
the mean of the process \\\boldsymbol{y}\\, \\B_j\\ is a \\d \times k\\
matrix containing the slopes of the independent variables
\\\boldsymbol{x}\\ at time \\t - j\\, and \\\boldsymbol{\epsilon}\\
represents the residuals of the system. Within this package, we assume
that:

\$\$\boldsymbol{\epsilon} \overset{iid}{\sim} N(\boldsymbol{0},
\Sigma)\$\$

where \\\Sigma\\ is a \\d \times d\\ matrix representing the residual
covariance matrix.

To define the model, one should minimally define the parameters of the
model through `parameters` and `covariance`. In `covariance`, one either
provides the \\d \times d\\ residual covariance matrix \\\Sigma\\
(`cholesky = FALSE`) or a lower-triangular \\d \times d\\ matrix \\G\\
that represents part of the decomposition of this matrix
(`cholesky = TRUE`), so that we can retrieve the covariance matrix as:

\$\$\Sigma = G G^T\$\$

The latter option ensures that the covariance matrix \\\Sigma\\ defined
within the model is positive-definite, but may require some additional
thinking on the side of the user.

In `parameters`, one should provide a named list with instances
`"alpha"` and `"beta"`, each defining the respective parameters
\\\boldsymbol{\alpha}\\ and \\B\\, where:

\$\$B = \left\[ B_0, B_1, \cdots, B\_{lag} \right\]\$\$

In other words, the provided value to \\"beta"\\ is a \\d \times
(lag + 1) \* k\\ matrix, ordering the slopes in function of lag and
independent variables. For example, for a model with \\d = 2\\, \\k =
2\\, and `lag = 1`, the \\B\\ matrix is defined as:

\$\$B = \begin{bmatrix} \beta\_{1, 1, 0} & \beta\_{1, 2, 0} & \beta\_{1,
1, 1} & \beta\_{1, 2, 1} \\ \beta\_{2, 1, 0} & \beta\_{2, 2, 0} &
\beta\_{2, 1, 1} & \beta\_{2, 2, 1} \end{bmatrix} \$\$

where \\\beta\_{i, j, l}\\ denotes the slope of the independent variable
\\j\\ on the dependent variable \\i\\ at lag \\l\\.

There are some important restrictions to take into account when defining
the model:

- The covariance matrix \\\Sigma\\ should be positive definite, as
  explained above

## See also

[`model-class`](https://github.com/ndpvh/discounting-affect/reference/model-class.md)
[`exponential-class`](https://github.com/ndpvh/discounting-affect/reference/exponential-class.md)
[`quasi_hyperbolic-class`](https://github.com/ndpvh/discounting-affect/reference/quasi_hyperbolic-class.md)
[`double_exponential-class`](https://github.com/ndpvh/discounting-affect/reference/double_exponential-class.md)
[`distributed_lag-class`](https://github.com/ndpvh/discounting-affect/reference/distributed_lag-class.md)

## Examples

``` r
distributed_lag(
  d = 2,
  k = 2,
  lag = 1,
  parameters = list(
    "alpha" = numeric(2),
    "beta" = cbind(
       diag(2) * 2,
       diag(2) * 1
    )
  ),
  covariance = diag(2)
)
#> Model of class "distributed_lag":
#> 
#> Dimension: 2
#> Number of predictors: 2
#> Number of parameters: 13
#> 
#> Parameters:
#>   alpha: |  0.00  |
#>          |  0.00  |
#> 
#>   beta: | 2.00  0.00  1.00  0.00 |
#>         | 0.00  2.00  0.00  1.00 |
#> 
#> 
#> Covariance: | 1.00  0.00 |
#>             | 0.00  1.00 |

distributed_lag(
  d = 2,
  k = 2,
  lag = 1
)
#> Model of class "distributed_lag":
#> 
#> Dimension: 2
#> Number of predictors: 2
#> Number of parameters: 13
#> 
#> Parameters:
#>   alpha: |  0.00  |
#>          |  0.00  |
#> 
#>   beta: | 0.00  0.00  0.00  0.00 |
#>         | 0.00  0.00  0.00  0.00 |
#> 
#> 
#> Covariance: | 0.00  0.00 |
#>             | 0.00  0.00 |
```
