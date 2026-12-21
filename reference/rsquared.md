# Compute the \\R^2\\ of a fitted model

Compute the \\R^2\\ of a fitted model

## Usage

``` r
rsquared(fitobj, data, per_dimension = FALSE)
```

## Arguments

- fitobj:

  Output of the
  [`fit`](https://github.com/ndpvh/discounting-affect/reference/fit.md)
  function.

- data:

  Instance of the
  [`dataset-class`](https://github.com/ndpvh/discounting-affect/reference/dataset-class.md)
  containing the data that the model was fitted on. Needed as `fitobj`
  does not contain the observed values of the dependent variables.

- per_dimension:

  Logical denoting whether to return the \\R^2\\ for each dependent
  variable separately (`TRUE`) or their average (`FALSE`). Defaults to
  `FALSE`.

## Value

Numeric denoting the \\R^2\\. If multiple dimensions exist in the data,
then the \\R^2\\ will be computed for each dimension separately and the
average of them will be returned, unless `per_dimension = TRUE`.

## Details

The \\R^2\\ is computed for each dependent variable \\j\\ separately as:

\$\$R^2_j = 1 - \frac{SSE_j}{SST_j}\$\$

where \\SSE_j\\ is the sum of squared residuals and \\SST_j\\ the total
sum of squares of the observed values around their mean. Only time
points for which the residuals are available (i.e., no missing values in
the dependent or independent variables) are used, so that \\SSE_j\\ and
\\SST_j\\ are based on the same observations.

Note that as the models in this package are nonlinear and not
necessarily estimated to the least-squares optimum, the \\R^2\\ is not
guaranteed to lie between 0 and 1: Negative values indicate a fit that
is worse than the mean of the data.

## Examples

``` r
# Generate a dataset
data <- dataset(Y = rnorm(100), X = rnorm(100)) |>
  suppressWarnings()

# Estimate the exponential discounting model on these data
fitobj <- fit(
  exponential(),
  data,
  itermax = 50,
  trace = FALSE
)
#> Warning: unknown names in control: itermax

# Compute the R^2 based on this fitobj
rsquared(fitobj, data)
#> [1] 2.390444e-06
```
