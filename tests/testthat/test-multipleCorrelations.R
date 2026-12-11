########## Correlation matrix delegates to jaspRegression ##########
# multipleCorrelations forwards to jaspRegression::CorrelationInternal (an optional
# runtime dependency), so this test only confirms the wiring produces the expected
# pairwise Pearson results.
testthat::skip_if_not_installed("jaspRegression")

options <- analysisOptions("multipleCorrelations")
options$variables <- c("contcor1", "contcor2")
options$ci        <- TRUE
set.seed(1)
results <- suppressWarnings(runAnalysis("multipleCorrelations", "debug.csv", options))

test_that("Multiple Correlations main table matches", {
  table <- results[["results"]][["mainTable"]]
  jaspTools::expect_snapshot_table(table, "multiple-correlations-main")
})
