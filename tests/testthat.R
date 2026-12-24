# Standard testthat setup file: R CMD check runs it, so the packages are
# attached with library() here (the usual testthat template).
library(testthat) # nolint: library_require_linter.
library(foodmatchr) # nolint: library_require_linter.

test_check("foodmatchr")
