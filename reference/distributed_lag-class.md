# Distributed Lag Class

Class for the distributed lag model. Follows a similar structure to the
[`model-class`](https://github.com/ndpvh/discounting-affect/reference/model-class.md).

## Slots

- `d`:

  Integer denoting the number of dimensions of the model

- `k`:

  Integer denoting the number of independent variables

- `n`:

  Integer denoting the number of parameters

- `lag`:

  Integer denoting the number of lags in the model. Having lag at \`0\`
  is equivalent a linear regression with no lagged covariates.

- `parameters`:

  List containing the parameters relevant to a particular model instance

- `covariance`:

  Numeric matrix denoting the residual covariance of the model

## See also

[`distributed_lag`](https://github.com/ndpvh/discounting-affect/reference/distributed_lag.md)
