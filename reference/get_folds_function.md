# Select fold construction for a dataset

Returns the function with which the folds of the cross-validation are
constructed for a particular dataset. For `"NIEMEIJER_2022"`, folds
preserve complete days of 11 rows (10 beeps and a separator). For other
datasets, `NULL` is returned, meaning that
[`cv_participant`](https://github.com/ndpvh/discounting-affect/reference/cv_participant.md)
uses folds of approximately equal numbers of consecutive rows instead.

## Usage

``` r
get_folds_function(dataset_name, k)
```

## Arguments

- dataset_name:

  Character denoting the name of the dataset.

- k:

  Integer denoting the number of folds.

## Value

Function that takes in an instance of the
[`dataset-class`](https://github.com/ndpvh/discounting-affect/reference/dataset-class.md)
and returns a list containing the row indices of each fold, or `NULL` if
the default folds should be used.

## Examples

``` r
# Folds of the NIEMEIJER_2022 dataset preserve complete days
folds_function <- get_folds_function("NIEMEIJER_2022", k = 2)

data <- dataset(Y = rnorm(44), X = rnorm(44)) |>
  suppressWarnings()
folds_function(data)
#> [[1]]
#>  [1]  1  2  3  4  5  6  7  8  9 10 11 12 13 14 15 16 17 18 19 20 21 22
#> 
#> [[2]]
#>  [1] 23 24 25 26 27 28 29 30 31 32 33 34 35 36 37 38 39 40 41 42 43 44
#> 

# Other datasets use the default folds
get_folds_function("VANHASBROECK_2022", k = 5)
#> NULL
```
