# Summarize cross-validation results for one dataset

Compares the cross-validation results of several models for a single
dataset, as saved by
[`cv_dataset`](https://github.com/ndpvh/discounting-affect/reference/cv_dataset.md).
Per dependent variable, models are compared on the same participants,
namely those with sufficient valid folds for all models. Returns an
overview of the RMSE per model and pairwise comparisons of the models,
with participant-bootstrap confidence intervals for the latter.

## Usage

``` r
summarize_cv_dataset(
  output_dir,
  base_name,
  model_names,
  min_valid_folds = 3,
  n_boot = 10000
)
```

## Arguments

- output_dir:

  Character denoting the directory containing the CSV files with the
  cross-validation results.

- base_name:

  Character denoting the name of the dataset, used to name the CSV files
  with the cross-validation results (e.g.,
  `"<base_name>_<model>_cv.csv"`).

- model_names:

  Character vector containing the names of the models to compare.

- min_valid_folds:

  Integer denoting the minimal number of valid folds a participant
  should have for each model to be included. Defaults to `3`.

- n_boot:

  Integer denoting the number of bootstrap samples for the confidence
  intervals. Defaults to `10000`.

## Value

Named list with one element per dependent variable, each a named list
containing an overview of the RMSE per model (`"overview"`) and the
pairwise comparisons of the models (`"pairwise"`).

## Examples

``` r
# Create cross-validation results for two models and three participants, 
# as would be written by cv_dataset
output_dir <- file.path(tempdir(), "cv")
dir.create(output_dir, showWarnings = FALSE)

for(model in c("exponential", "quasi_hyperbolic")) {
  write.csv(
    data.frame(
      participant_id = paste0("pp_", 1:3),
      rmse_y1 = runif(3),
      n_valid_folds_y1 = 5
    ),
    file.path(output_dir, paste0("my_data_", model, "_cv.csv")),
    row.names = FALSE
  )
}

# Summarize these results
summarize_cv_dataset(
  output_dir,
  "my_data",
  c("exponential", "quasi_hyperbolic"),
  n_boot = 100
)
#> $rmse_y1
#> $rmse_y1$overview
#>              model n mean_rmse   sd_rmse  win_pct tie_pct
#> 1      exponential 3 0.4413342 0.1031839 66.66667       0
#> 2 quasi_hyperbolic 3 0.6660129 0.1015600 33.33333       0
#> 
#> $rmse_y1$pairwise
#>       model_1          model_2   wins_1   wins_2 tie_pct delta_pp delta_pp_lo
#> 1 exponential quasi_hyperbolic 66.66667 33.33333       0 33.33333        -100
#>   delta_pp_hi  mean_diff mean_diff_lo mean_diff_hi
#> 1         100 -0.2246787   -0.3495925   0.01141971
#> 
#> 
```
