# Cross-validate models across participants in a dataset

Performs blocked cross-validation through
[`cv_participant`](https://github.com/ndpvh/discounting-affect/reference/cv_participant.md)
for each participant and model, and saves the participant-level pooled
RMSE and the number of valid folds to one CSV file per model.
Participants are processed in parallel. Participants with different
numbers of dependent variables are saved in separate files.

## Usage

``` r
cv_dataset(
  folder,
  base_name,
  models,
  optimizer,
  output_dir,
  k = 5,
  folds_function = NULL,
  ...
)
```

## Arguments

- folder:

  Character denoting the directory containing the data of each
  participant, saved as an instance of the
  [`dataset-class`](https://github.com/ndpvh/discounting-affect/reference/dataset-class.md)
  in a separate RDS file.

- base_name:

  Character denoting the name of the dataset, used to name the CSV files
  with the cross-validation results (e.g.,
  `"<base_name>_<model>_cv.csv"`).

- models:

  Named list of functions that take in the arguments `d` and `k` and
  return an instance of the
  [`model-class`](https://github.com/ndpvh/discounting-affect/reference/model-class.md)
  (e.g., `list("exponential" = exponential)`).

- optimizer:

  Character or function denoting the optimizer to use for the
  estimation, passed on to
  [`fit`](https://github.com/ndpvh/discounting-affect/reference/fit.md).
  Can either be `"DEoptim"`, `"nloptr"`, `"optim"`, or a custom function
  that defines the estimation routine (see the details of
  [`fit`](https://github.com/ndpvh/discounting-affect/reference/fit.md)).

- output_dir:

  Character denoting the directory in which the cross-validation results
  are saved.

- k:

  Integer denoting the number of folds of approximately equal size, used
  when `folds_function` is `NULL`. Defaults to `5`.

- folds_function:

  Function that takes in an instance of the
  [`dataset-class`](https://github.com/ndpvh/discounting-affect/reference/dataset-class.md)
  and returns a list containing the row indices of each fold (cf.
  [`get_folds_function`](https://github.com/ndpvh/discounting-affect/reference/get_folds_function.md)).
  Defaults to `NULL`, in which case `k` folds of approximately equal
  size are made.

- ...:

  Additional arguments passed on to
  [`fit`](https://github.com/ndpvh/discounting-affect/reference/fit.md),
  such as the control parameters of the optimizer or the specification
  of the initial conditions.

## Value

Invisibly returns `NULL` after writing the CSV files.

## Examples

``` r
# \donttest{
# Save the data of two participants
folder <- file.path(tempdir(), "data")
dir.create(folder, showWarnings = FALSE)

for(i in 1:2) {
  data <- dataset(Y = rnorm(50), X = rnorm(50)) |>
    suppressWarnings()
  saveRDS(data, file.path(folder, paste0("pp_", i, ".rds")))
}

# Cross-validate the exponential discounting model on these data
output_dir <- file.path(tempdir(), "cv")
cv_dataset(
  folder,
  "my_data",
  models = list("exponential" = exponential),
  optimizer = "DEoptim",
  output_dir = output_dir,
  k = 2,
  itermax = 10,
  trace = FALSE
)
#> Found 2 participants in data
#> 
#> Cross-validating model: exponential
#> Participant 1/2: pp_1
#> 
#> DEoptim package
#> Differential Evolution algorithm in R
#> Authors: D. Ardia, K. Mullen, B. Peterson and J. Ulrich
#> Participant 2/2: pp_2

read.csv(file.path(output_dir, "my_data_exponential_cv.csv"))
#>   participant_id  rmse_y1 n_valid_folds_y1
#> 1           pp_1 1.150273                2
#> 2           pp_2 1.014268                2
# }
```
