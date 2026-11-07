library(testthat)
library(regional)
if (requireNamespace("sf", quietly = TRUE)) {
  test_check("regional")
}
