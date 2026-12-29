# This file is part of the standard setup for testthat.
# It is recommended that you do not modify it.
#
# Where should you do additional test configuration?
# Learn more about the roles of various files in:
# * https://r-pkgs.org/testing-design.html#sec-tests-files-overview
# * https://testthat.r-lib.org/articles/special-files.html

library(testthat)
suppressPackageStartupMessages(library(metacheck))

# covr gives no result at all when a test fails, so the coverage run goes on
# after one (covr sets R_COVR). The full tests report failed tests, before the
# code reaches main.
test_check("metacheck", stop_on_failure = !identical(Sys.getenv("R_COVR"), "true"))
