#' @description
#' Functions created to aid with a large-scale evaluation of discounting 
#' models for capturing affect in experimental and daily-life datasets. 
#' Introduces a class for each separate model as well as a class for datasets,
#' making every function internal to the package run within a standardized 
#' framework
#' 
#' @keywords internal
"_PACKAGE"

## usethis namespace: start
#' @import MASS
#' @import DEoptim
#' @import nloptr
#' @import rlang
#' @import matrixStats
#' @importFrom methods new callNextMethod
#' @importFrom utils head combn read.csv write.csv
#' @importFrom stats cov runif var cor quantile sd setNames complete.cases pnorm qnorm rnorm
## usethis namespace: end
NULL
