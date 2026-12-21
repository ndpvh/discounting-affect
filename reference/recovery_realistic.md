# Participant-based parameter recovery

Participant-based parameter recovery

## Usage

``` r
recovery_realistic(sim_model, data, ...)

# S4 method for class 'model,dataset'
recovery_realistic(
  sim_model,
  data,
  estimated_parameters,
  participant_id,
  iterations = 1L,
  fx = list(),
  dynamics = "isotropic",
  covariance = "symmetric",
  seed = NULL,
  print_iteration = TRUE,
  print_content = "",
  ...
)
```

## Arguments

- sim_model:

  Empty model with the dimensionality of the participant's dataset. The
  same model is fitted back to the simulated data.

- data:

  Original participant dataset, containing X and the original Y
  missingness pattern. The observed Y values are not used as simulated
  values.

- ...:

  Additional arguments forwarded to fit(), including the optimizer.

- estimated_parameters:

  Named numeric vector of estimated parameters, including the residual
  covariance entries returned by fit(). These entries are actual
  covariances, not Cholesky factors.

- participant_id:

  Character identifier for the participant.

- iterations:

  Number of simulated datasets per participant.

- fx:

  Optional named list of functions that each take a fit object and
  return one numeric statistic. Functions that have a `data` argument
  (e.g.,
  [`rsquared`](https://github.com/ndpvh/discounting-affect/reference/rsquared.md))
  also receive the simulated data on which the model was refitted. No
  statistics are requested by default.

- dynamics:

  Structure of the dynamical matrices.

- covariance:

  Structure of the residual covariance matrix.

- seed:

  Optional seed used to generate a reproducible seed per repetition.

- print_iteration:

  Whether to print progress.

- print_content:

  Additional text in the progress message.

## Value

List with paired generating-parameter and recovered-parameter tables
(simulate and fit), and a metadata table identifying each repetition.
