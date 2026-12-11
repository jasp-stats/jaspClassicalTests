.tpOptions <- function() {
  jaspTools::analysisOptions("twoProportions")
}

test_that("Two proportions (individual data) matches", {
  options <- .tpOptions()
  options$factor              <- "facGender"
  options$successes           <- "contBinom"
  options$relativeRisk        <- TRUE
  options$oddsRatio           <- TRUE
  options$vovkSellke          <- TRUE
  options$descriptivesTable   <- TRUE
  options$descriptivesTableCi <- TRUE
  options$descriptivesDisplay <- "counts"
  results <- jaspTools::runAnalysis("twoProportions", "debug.csv", options)

  # fields per row flattened alphabetically: df, p, statistic, test, vovkSellke
  snapshotTableNode <- results[["results"]][["mainTable"]]
  main <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "two-proportions-individual-data-main")

  # rows flattened alphabetically: estimate, lower, measure, upper
  snapshotTableNode <- results[["results"]][["effectSizeTable"]]
  es <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "two-proportions-individual-data-effect-size")

  # The CI is an interval for the proportion, so it is suppressed on the count scale:
  # level, observed, size only.
  snapshotTableNode <- results[["results"]][["descriptivesTable"]]
  desc <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "two-proportions-individual-data-descriptives")
})

test_that("Descriptives CI is shown on the proportion scale", {
  options <- .tpOptions()
  options$factor              <- "facGender"
  options$successes           <- "contBinom"
  options$descriptivesTable   <- TRUE
  options$descriptivesTableCi <- TRUE
  options$descriptivesDisplay <- "proportions"
  results <- jaspTools::runAnalysis("twoProportions", "debug.csv", options)

  # rows flattened alphabetically: level, lowerCI, observed, size, upperCI
  snapshotTableNode <- results[["results"]][["descriptivesTable"]]
  desc <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "descriptives-ci-is-shown-on-the-proportion-scale")
})

test_that("Fisher's exact test adds a test row and exact odds ratio", {
  options <- .tpOptions()
  options$factor     <- "facGender"
  options$successes  <- "contBinom"
  options$fisherTest <- TRUE
  options$oddsRatio  <- TRUE
  results <- jaspTools::runAnalysis("twoProportions", "debug.csv", options)

  # Main table has a χ² row and a Fisher row (blank statistic/df on Fisher).
  # Fields alphabetical per row: df, p, statistic, test.
  snapshotTableNode <- results[["results"]][["mainTable"]]
  main <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "fisher-s-exact-test-adds-a-test-row-and-exact-odds-ratio-main")

  # Effect sizes gain the conditional-MLE odds ratio with an exact CI.
  # Fields alphabetical per row: estimate, lower, measure, upper.
  snapshotTableNode <- results[["results"]][["effectSizeTable"]]
  es <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "fisher-s-exact-test-adds-a-test-row-and-exact-odds-ratio-effect-size")
})

test_that("One-sided alternative changes the p-value", {
  options <- .tpOptions()
  options$factor      <- "facGender"
  options$successes   <- "contBinom"
  options$alternative <- "greater"
  options$vovkSellke  <- TRUE
  results <- jaspTools::runAnalysis("twoProportions", "debug.csv", options)

  snapshotTableNode <- results[["results"]][["mainTable"]]
  main <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "one-sided-alternative-changes-the-p-value")
})

test_that("Two proportions (aggregated data) matches", {
  aggData <- data.frame(grp = factor(c("A", "B")), succ = c(20, 35), n = c(50, 50))
  options <- .tpOptions()
  options$factor    <- "grp"
  options$successes <- "succ"
  options$sampleSize <- "n"
  options$oddsRatio <- TRUE
  results <- jaspTools::runAnalysis("twoProportions", aggData, options)

  snapshotTableNode <- results[["results"]][["mainTable"]]
  main <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "two-proportions-aggregated-data-main")

  snapshotTableNode <- results[["results"]][["effectSizeTable"]]
  es <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "two-proportions-aggregated-data-effect-size")
})

test_that("Zero success count yields NA relative-risk/odds-ratio CI with warnings", {
  aggData <- data.frame(grp = factor(c("A", "B")), succ = c(8, 0), n = c(20, 20))
  options <- .tpOptions()
  options$factor       <- "grp"
  options$successes    <- "succ"
  options$sampleSize   <- "n"
  options$relativeRisk <- TRUE
  options$oddsRatio    <- TRUE
  options$ci           <- TRUE
  results <- jaspTools::runAnalysis("twoProportions", aggData, options)

  expect_equal(results[["status"]], "complete")
  es <- results[["results"]][["effectSizeTable"]][["data"]]

  # Difference CI still computed; RR and OR CI bounds are empty (NA).
  expect_true(es[[1]][["lower"]] != "" && es[[1]][["upper"]] != "")   # Difference
  expect_identical(es[[2]][["lower"]], "")                            # Relative risk
  expect_identical(es[[2]][["upper"]], "")
  expect_identical(es[[3]][["lower"]], "")                            # Odds ratio
  expect_identical(es[[3]][["upper"]], "")

  notes <- vapply(results[["results"]][["effectSizeTable"]][["footnotes"]], `[[`, character(1), "text")
  expect_true(any(grepl("relative-risk confidence interval is undefined", notes)))
  expect_true(any(grepl("odds-ratio confidence interval is undefined", notes)))
})

test_that("Trailing empty rows are dropped and reported", {
  # Blank spreadsheet rows below the data arrive as NA in every assigned column.
  naData <- data.frame(grp  = factor(c("A", "B", NA, NA)),
                       succ = c(20, 35, NA, NA),
                       n    = c(50, 50, NA, NA))
  options <- .tpOptions()
  options$factor     <- "grp"
  options$successes  <- "succ"
  options$sampleSize <- "n"
  options$oddsRatio  <- TRUE
  results <- jaspTools::runAnalysis("twoProportions", naData, options)

  expect_equal(results[["status"]], "complete")

  # Same numbers as the clean frame in "Two proportions (aggregated data) matches".
  snapshotTableNode <- results[["results"]][["mainTable"]]
  main <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "trailing-empty-rows-are-dropped-and-reported-main")

  snapshotTableNode <- results[["results"]][["effectSizeTable"]]
  es <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "trailing-empty-rows-are-dropped-and-reported-effect-size")

  notes <- vapply(results[["results"]][["mainTable"]][["footnotes"]], `[[`, character(1), "text")
  expect_true(any(grepl("2 rows with missing values were removed", notes)))
})

test_that("A partially filled row is dropped and reported in the singular", {
  naData <- data.frame(grp  = factor(c("A", "B", "A")),
                       succ = c(20, 35, NA),
                       n    = c(50, 50, 10))
  options <- .tpOptions()
  options$factor     <- "grp"
  options$successes  <- "succ"
  options$sampleSize <- "n"
  results <- jaspTools::runAnalysis("twoProportions", naData, options)

  expect_equal(results[["status"]], "complete")

  snapshotTableNode <- results[["results"]][["mainTable"]]
  main <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "a-partially-filled-row-is-dropped-and-reported-in-the-singular")

  notes <- vapply(results[["results"]][["mainTable"]][["footnotes"]], `[[`, character(1), "text")
  expect_true(any(grepl("1 row with missing values was removed", notes)))
})

test_that("An all-empty frame does not abort", {
  naData <- data.frame(grp  = factor(c(NA, NA), levels = c("A", "B")),
                       succ = c(NA_real_, NA_real_),
                       n    = c(NA_real_, NA_real_))
  options <- .tpOptions()
  options$factor     <- "grp"
  options$successes  <- "succ"
  options$sampleSize <- "n"
  results <- jaspTools::runAnalysis("twoProportions", naData, options)

  expect_equal(results[["status"]], "complete")
  expect_length(results[["results"]][["mainTable"]][["data"]], 0)
})

test_that("Factor with more than two levels aborts", {
  aggData <- data.frame(grp = factor(c("A", "B", "C")), succ = c(20, 30, 40), n = c(50, 50, 50))
  options <- .tpOptions()
  options$factor     <- "grp"
  options$successes  <- "succ"
  options$sampleSize <- "n"
  results <- jaspTools::runAnalysis("twoProportions", aggData, options)

  expect_equal(results[["status"]], "validationError")
})
