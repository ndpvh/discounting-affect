# Package index

## Model definition

- [`distributed_lag-class`](https://github.com/ndpvh/discounting-affect/reference/distributed_lag-class.md)
  : Distributed Lag Class

- [`distributed_lag()`](https://github.com/ndpvh/discounting-affect/reference/distributed_lag.md)
  :

  Constructor for the
  [`distributed_lag-class`](https://rdrr.io/pkg/discounting/man/distributed_lag-class.html)

- [`double_exponential-class`](https://github.com/ndpvh/discounting-affect/reference/double_exponential-class.md)
  : Double-exponential Class

- [`double_exponential()`](https://github.com/ndpvh/discounting-affect/reference/double_exponential.md)
  :

  Constructor for the
  [`double_exponential-class`](https://rdrr.io/pkg/discounting/man/double_exponential-class.html)

- [`exponential-class`](https://github.com/ndpvh/discounting-affect/reference/exponential-class.md)
  : Exponential Class

- [`exponential()`](https://github.com/ndpvh/discounting-affect/reference/exponential.md)
  :

  Constructor for the
  [`exponential-class`](https://rdrr.io/pkg/discounting/man/exponential-class.html)

- [`model-class`](https://github.com/ndpvh/discounting-affect/reference/model-class.md)
  : Model Class

- [`model()`](https://github.com/ndpvh/discounting-affect/reference/model.md)
  :

  Constructor for the
  [`model-class`](https://rdrr.io/pkg/discounting/man/model-class.html)

- [`quasi_hyperbolic-class`](https://github.com/ndpvh/discounting-affect/reference/quasi_hyperbolic-class.md)
  : Quasi-hyperbolic Class

- [`quasi_hyperbolic()`](https://github.com/ndpvh/discounting-affect/reference/quasi_hyperbolic.md)
  :

  Constructor for the
  [`quasi_hyperbolic-class`](https://rdrr.io/pkg/discounting/man/quasi_hyperbolic-class.html)

## Data

- [`dataset-class`](https://github.com/ndpvh/discounting-affect/reference/dataset-class.md)
  : Dataset Class

- [`dataset()`](https://github.com/ndpvh/discounting-affect/reference/dataset.md)
  :

  Constructor for the
  [`dataset-class`](https://rdrr.io/pkg/discounting/man/dataset-class.html)

## Simulation

- [`predict(`*`<exponential>`*`)`](https://github.com/ndpvh/discounting-affect/reference/predict.md)
  [`predict(`*`<quasi_hyperbolic>`*`)`](https://github.com/ndpvh/discounting-affect/reference/predict.md)
  [`predict(`*`<double_exponential>`*`)`](https://github.com/ndpvh/discounting-affect/reference/predict.md)
  [`predict(`*`<distributed_lag>`*`)`](https://github.com/ndpvh/discounting-affect/reference/predict.md)
  : Compute the model expectations
- [`recovery()`](https://github.com/ndpvh/discounting-affect/reference/recovery.md)
  : Simulate and estimate a model
- [`recovery_realistic()`](https://github.com/ndpvh/discounting-affect/reference/recovery_realistic.md)
  : Participant-based parameter recovery
- [`simulate(`*`<model>`*`)`](https://github.com/ndpvh/discounting-affect/reference/simulate.md)
  : Method for simulating from a model

## Estimation

- [`fit()`](https://github.com/ndpvh/discounting-affect/reference/fit.md)
  : Fit a model to data
- [`initial_condition()`](https://github.com/ndpvh/discounting-affect/reference/initial_condition.md)
  : Define an initial condition for the estimation procedure
- [`objective_function()`](https://github.com/ndpvh/discounting-affect/reference/objective_function.md)
  : Objective function

## Statistics

- [`aic()`](https://github.com/ndpvh/discounting-affect/reference/aic.md)
  : Compute the \\AIC\\ based on \\SSE\\
- [`autocorrelation()`](https://github.com/ndpvh/discounting-affect/reference/autocorrelation.md)
  : Compute the autocorrelation of the residuals
- [`bias()`](https://github.com/ndpvh/discounting-affect/reference/bias.md)
  : Compute the mean of the residuals
- [`bic()`](https://github.com/ndpvh/discounting-affect/reference/bic.md)
  : Compute the \\BIC\\ based on \\SSE\\
- [`rsquared()`](https://github.com/ndpvh/discounting-affect/reference/rsquared.md)
  : Compute the \\R^2\\ of a fitted model

## Cross-validation

- [`cv_dataset()`](https://github.com/ndpvh/discounting-affect/reference/cv_dataset.md)
  : Cross-validate models across participants in a dataset
- [`cv_participant()`](https://github.com/ndpvh/discounting-affect/reference/cv_participant.md)
  : Cross-validate one model for one participant
- [`get_folds_function()`](https://github.com/ndpvh/discounting-affect/reference/get_folds_function.md)
  : Select fold construction for a dataset
- [`summarize_cv_dataset()`](https://github.com/ndpvh/discounting-affect/reference/summarize_cv_dataset.md)
  : Summarize cross-validation results for one dataset

## Utility

- [`count_covariance()`](https://github.com/ndpvh/discounting-affect/reference/count_covariance.md)
  : Count the number of parameters in the covariance matrix
- [`count_parameters()`](https://github.com/ndpvh/discounting-affect/reference/count_parameters.md)
  : Count number of parameters for a model
- [`fill()`](https://github.com/ndpvh/discounting-affect/reference/fill.md)
  : Change model parameters
- [`generate_parameters()`](https://github.com/ndpvh/discounting-affect/reference/generate_parameters.md)
  : Generate model parameters
- [`get_bounds()`](https://github.com/ndpvh/discounting-affect/reference/get_bounds.md)
  : Get bounds of the parameters of a model
- [`get_bounds_covariance()`](https://github.com/ndpvh/discounting-affect/reference/get_bounds_covariance.md)
  : Get bounds for the parameters in the covariance matrix
- [`index()`](https://github.com/ndpvh/discounting-affect/reference/index-topic.md)
  : Index model parameters
- [`index_covariance()`](https://github.com/ndpvh/discounting-affect/reference/index_covariance.md)
  : Index the covariance matrix
- [`parameter_names()`](https://github.com/ndpvh/discounting-affect/reference/parameter_names.md)
  : Name the relevant parameters of the model
- [`parameter_names_covariance()`](https://github.com/ndpvh/discounting-affect/reference/parameter_names_covariance.md)
  : Get the names for the parameters in the covariance matrix
- [`parameters()`](https://github.com/ndpvh/discounting-affect/reference/parameters.md)
  : Extract model parameters
- [`rbounded()`](https://github.com/ndpvh/discounting-affect/reference/rbounded.md)
  : Random draw from bounded distribution
