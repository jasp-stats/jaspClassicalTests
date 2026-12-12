.mpOptions <- function() {
  jaspTools::analysisOptions("multipleProportions")
}

# Aggregated input used across several tests: one row per group.
.mpAggData <- function() {
  data.frame(grp = factor(c("A", "B", "C")), succ = c(20, 30, 40), n = c(50, 50, 50))
}

test_that("Equal-proportions test (individual data) matches", {
  options <- .mpOptions()
  options$factor              <- "facGender"
  options$successes           <- "contBinom"
  options$vovkSellke          <- TRUE
  options$descriptivesTable   <- TRUE
  options$descriptivesTableCi <- TRUE
  options$descriptivesDisplay <- "counts"
  results <- jaspTools::runAnalysis("multipleProportions", "debug.csv", options)

  snapshotTableNode <- results[["results"]][["mainTable"]]
  main <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "equal-proportions-test-individual-data-main")

  # The CI is an interval for the proportion, so it is suppressed on the count scale:
  # level, observed, size only.
  snapshotTableNode <- results[["results"]][["descriptivesTable"]]
  desc <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "equal-proportions-test-individual-data-descriptives")
})

test_that("Descriptives CI is shown on the proportion scale", {
  options <- .mpOptions()
  options$factor              <- "facGender"
  options$successes           <- "contBinom"
  options$descriptivesTable   <- TRUE
  options$descriptivesTableCi <- TRUE
  options$descriptivesDisplay <- "proportions"
  results <- jaspTools::runAnalysis("multipleProportions", "debug.csv", options)

  snapshotTableNode <- results[["results"]][["descriptivesTable"]]
  desc <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "descriptives-ci-is-shown-on-the-proportion-scale")
})

test_that("Equal-proportions test (aggregated data) matches", {
  options <- .mpOptions()
  options$factor               <- "grp"
  options$successes            <- "succ"
  options$sampleSize           <- "n"
  options$descriptivesTable    <- TRUE
  options$descriptivesTableCi  <- TRUE
  options$descriptivesDisplay  <- "proportions"
  results <- jaspTools::runAnalysis("multipleProportions", .mpAggData(), options)

  snapshotTableNode <- results[["results"]][["mainTable"]]
  main <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "equal-proportions-test-aggregated-data-main")

  snapshotTableNode <- results[["results"]][["descriptivesTable"]]
  desc <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "equal-proportions-test-aggregated-data-descriptives")
})

test_that("Trailing empty rows are dropped and reported", {
  # Blank spreadsheet rows below the data arrive as NA in every assigned column.
  naData <- rbind(.mpAggData(),
                  data.frame(grp = factor(NA, levels = c("A", "B", "C")), succ = NA, n = NA))
  options <- .mpOptions()
  options$factor            <- "grp"
  options$successes         <- "succ"
  options$sampleSize        <- "n"
  options$descriptivesTable <- TRUE
  results <- jaspTools::runAnalysis("multipleProportions", naData, options)

  expect_equal(results[["status"]], "complete")

  # Same numbers as the clean frame above.
  snapshotTableNode <- results[["results"]][["mainTable"]]
  main <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "trailing-empty-rows-are-dropped-and-reported")

  notes <- vapply(results[["results"]][["mainTable"]][["footnotes"]], `[[`, character(1), "text")
  expect_true(any(grepl("1 row with missing values was removed", notes)))
})

test_that("Descriptives plot (aggregated data) matches", {
  # descriptivesPlotCi is on, but the count scale suppresses the error bars.
  options <- .mpOptions()
  options$factor              <- "grp"
  options$successes           <- "succ"
  options$sampleSize          <- "n"
  options$descriptivesPlot    <- TRUE
  options$descriptivesPlotCi  <- TRUE
  options$descriptivesDisplay <- "counts"
  results <- jaspTools::runAnalysis("multipleProportions", .mpAggData(), options)

  plotName <- results[["results"]][["descriptivesPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "descriptives-plot-counts")
})

test_that("Descriptives plot with confidence intervals matches", {
  options <- .mpOptions()
  options$factor              <- "grp"
  options$successes           <- "succ"
  options$sampleSize          <- "n"
  options$descriptivesPlot    <- TRUE
  options$descriptivesPlotCi  <- TRUE
  options$descriptivesDisplay <- "proportions"
  results <- jaspTools::runAnalysis("multipleProportions", .mpAggData(), options)

  plotName <- results[["results"]][["descriptivesPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "descriptives-plot-proportions-ci")
})
