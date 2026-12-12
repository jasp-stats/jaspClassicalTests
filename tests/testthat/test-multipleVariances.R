.mvOptions <- function() {
  jaspTools::analysisOptions("multipleVariances")
}

test_that("Levene's test table (5 groups) matches", {
  options <- .mvOptions()
  options$dependent  <- "contNormal"
  options$factor     <- "facFive"
  options$leveneTest <- TRUE
  set.seed(1)
  results <- jaspTools::runAnalysis("multipleVariances", "debug.csv", options)
  snapshotTableNode <- results[["results"]][["outputTable"]]
  table   <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "levene-s-test-table-5-groups")
})

test_that("All four tests table (2 groups) matches", {
  options <- .mvOptions()
  options$dependent    <- "contNormal"
  options$factor       <- "facGender"
  options$fTest        <- TRUE
  options$leveneTest   <- TRUE
  options$bartlettTest <- TRUE
  options$bonettTest   <- TRUE
  set.seed(1)
  results <- jaspTools::runAnalysis("multipleVariances", "debug.csv", options)
  snapshotTableNode <- results[["results"]][["outputTable"]]
  table   <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "all-four-tests-table-2-groups")
})

test_that("F-test footnote shown for > 2 groups", {
  options <- .mvOptions()
  options$dependent  <- "contNormal"
  options$factor     <- "facFive"
  options$fTest      <- TRUE
  options$leveneTest <- FALSE
  set.seed(1)
  results   <- jaspTools::runAnalysis("multipleVariances", "debug.csv", options)
  footnotes <- results[["results"]][["outputTable"]][["footnotes"]]
  expect_length(footnotes, 1)
  expect_equal(footnotes[[1]]$text, "F-test is only available for 2 groups.")
})

test_that("Descriptives table with chi-square CI matches", {
  options <- .mvOptions()
  options$dependent    <- "contNormal"
  options$factor       <- "facGender"
  options$leveneTest   <- TRUE
  options$descriptives <- TRUE
  options$varianceCi   <- TRUE
  options$confLevel    <- 0.95
  options$ciMethod     <- "chiSquare"
  set.seed(1)
  results <- jaspTools::runAnalysis("multipleVariances", "debug.csv", options)
  snapshotTableNode <- results[["results"]][["descriptivesTable"]]
  table   <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "descriptives-table-with-chi-square-ci")
})

test_that("Descriptives table with Bonett CI matches", {
  options <- .mvOptions()
  options$dependent    <- "contNormal"
  options$factor       <- "facGender"
  options$leveneTest   <- TRUE
  options$descriptives <- TRUE
  options$varianceCi   <- TRUE
  options$confLevel    <- 0.95
  options$ciMethod     <- "bonett"
  set.seed(1)
  results <- jaspTools::runAnalysis("multipleVariances", "debug.csv", options)
  snapshotTableNode <- results[["results"]][["descriptivesTable"]]
  table   <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "descriptives-table-with-bonett-ci")
})

test_that("Bootstrap CI is shared by the descriptives table and the variance estimate plot", {
  options <- .mvOptions()
  options$dependent       <- "contNormal"
  options$factor          <- "facGender"
  options$leveneTest      <- TRUE
  options$descriptives    <- TRUE
  options$varianceCi      <- TRUE
  options$sdCi            <- TRUE
  options$varEstimatePlot <- TRUE
  options$ciMethod        <- "bootstrap"
  options$setSeed         <- TRUE
  options$seed            <- 1
  results <- jaspTools::runAnalysis("multipleVariances", "debug.csv", options)
  skip_if(results$status == "fatalError", "jaspGraphs/ggplot2 version incompatibility")

  table    <- results[["results"]][["descriptivesTable"]][["data"]]
  plotName <- results[["results"]][["summaryPlots"]][["collection"]][["summaryPlots_varEstimatePlot"]][["collection"]][["summaryPlots_varEstimatePlot_contNormal"]][["data"]]
  plotData <- results[["state"]][["figures"]][[plotName]][["obj"]][["data"]]

  tableCol <- function(name) vapply(table, function(row) row[[name]], numeric(1))

  # the bootstrap is random, so both outputs must come from the same cached draw
  expect_equal(tableCol("lower"), plotData$lower)
  expect_equal(tableCol("upper"), plotData$upper)

  # and the SD interval is exactly the square root of the variance interval
  expect_equal(tableCol("sdLower"), sqrt(tableCol("lower")))
  expect_equal(tableCol("sdUpper"), sqrt(tableCol("upper")))

  notes <- vapply(results[["results"]][["descriptivesTable"]][["footnotes"]], function(x) x$text, character(1))
  expect_true(any(grepl("BCa bootstrap intervals based on 1000 replicates", notes)))
})

test_that("Summarized input falls back to the chi-square interval", {
  summarizedOptions <- function(method) {
    options <- .mvOptions()
    options$inputType        <- "summarized"
    options$summarizedGroups <- list(list(groupName = "A", variance = 4.2, n = 30),
                                     list(groupName = "B", variance = 6.1, n = 28))
    options$bartlettTest     <- TRUE
    options$descriptives     <- TRUE
    options$varianceCi       <- TRUE
    options$sdCi             <- TRUE
    options$ciMethod         <- method
    return(options)
  }

  bootstrapResults <- jaspTools::runAnalysis("multipleVariances", data.frame(dummy = rnorm(3)), summarizedOptions("bootstrap"))
  chiResults       <- jaspTools::runAnalysis("multipleVariances", data.frame(dummy = rnorm(3)), summarizedOptions("chiSquare"))

  expect_equal(bootstrapResults[["results"]][["descriptivesTable"]][["data"]],
               chiResults[["results"]][["descriptivesTable"]][["data"]])

  notes <- vapply(bootstrapResults[["results"]][["descriptivesTable"]][["footnotes"]], function(x) x$text, character(1))
  expect_true(any(grepl("require the raw observations", notes)))
})

test_that("Variance ratio table (2 groups) matches", {
  options <- .mvOptions()
  options$dependent       <- "contNormal"
  options$factor          <- "facGender"
  options$leveneTest      <- TRUE
  options$varianceRatioCi <- TRUE
  options$confLevel       <- 0.95
  set.seed(1)
  results <- jaspTools::runAnalysis("multipleVariances", "debug.csv", options)
  snapshotTableNode <- results[["results"]][["varianceRatioTable"]]
  table   <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "variance-ratio-table-2-groups")
})

test_that("Variance ratio footnote for > 2 groups", {
  options <- .mvOptions()
  options$dependent       <- "contNormal"
  options$factor          <- "facFive"
  options$leveneTest      <- TRUE
  options$varianceRatioCi <- TRUE
  set.seed(1)
  results   <- jaspTools::runAnalysis("multipleVariances", "debug.csv", options)
  footnotes <- results[["results"]][["varianceRatioTable"]][["footnotes"]]
  expect_length(footnotes, 1)
  expect_equal(footnotes[[1]]$text, "Variance ratio confidence interval is only available for 2 groups.")
})

test_that("Normality test (Shapiro-Wilk) table matches", {
  options <- .mvOptions()
  options$dependent     <- "contNormal"
  options$factor        <- "facFive"
  options$leveneTest    <- TRUE
  options$normalityTest <- TRUE
  set.seed(1)
  results <- jaspTools::runAnalysis("multipleVariances", "debug.csv", options)
  snapshotTableNode <- results[["results"]][["assumptionChecks"]][["collection"]][["assumptionChecks_normalityTest"]]
  table   <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "normality-test-shapiro-wilk")
})

test_that("Q-Q plots are created per group", {
  options <- .mvOptions()
  options$dependent  <- "contNormal"
  options$factor     <- "facFive"
  options$leveneTest <- TRUE
  options$qqPlot     <- TRUE
  set.seed(1)
  results <- jaspTools::runAnalysis("multipleVariances", "debug.csv", options)
  skip_if(results$status == "fatalError", "jaspGraphs/ggplot2 version incompatibility")
  varColl <- results[["results"]][["assumptionChecks"]][["collection"]][["assumptionChecks_qqPlots"]][["collection"]][["assumptionChecks_qqPlots_contNormal"]][["collection"]]
  expect_equal(length(varColl), 5)
})

test_that("Raincloud plot is created", {
  options <- .mvOptions()
  options$dependent     <- "contNormal"
  options$factor        <- "facFive"
  options$leveneTest    <- TRUE
  options$rainCloudPlot  <- TRUE
  set.seed(1)
  results <- jaspTools::runAnalysis("multipleVariances", "debug.csv", options)
  skip_if(results$status == "fatalError", "jaspGraphs/ggplot2 version incompatibility")
  plotData <- results[["results"]][["summaryPlots"]][["collection"]][["summaryPlots_rainCloudPlot"]][["collection"]]
  expect_true(length(plotData) > 0)
})


test_that("Summarized input (2 groups): F-test, Bartlett, descriptives and ratio match", {
  options <- .mvOptions()
  options$inputType       <- "summarized"
  options$summarizedGroups <- list(list(groupName = "1", variance = 4.2, n = 30),
                                   list(groupName = "2", variance = 6.1, n = 28))
  options$fTest           <- TRUE
  options$bartlettTest    <- TRUE
  options$descriptives    <- TRUE
  options$varianceCi      <- TRUE
  options$ciMethod        <- "chiSquare"
  options$varianceRatioCi <- TRUE
  options$ratioCiMethod   <- "fTest"
  results <- jaspTools::runAnalysis("multipleVariances", data.frame(dummy = rnorm(3)), options)

  # equivalent to var.test / bartlett.test on samples with the same per-group (n, variance)
  jaspTools::expect_snapshot_table(results[["results"]][["outputTable"]], "summarized-input-2-groups-f-test-bartlett-descriptives-and-ratio-output")

  jaspTools::expect_equal_tables(results[["results"]][["descriptivesTable"]][["data"]], list(
    "1", 2.66390881072003, 30, 2.04939015319192, 7.59016986477236, "", 4.2,
    "2", 3.81298448150151, 28, 2.46981780704569, 11.3014255538401, "", 6.1
  ))

  jaspTools::expect_snapshot_table(results[["results"]][["varianceRatioTable"]], "summarized-input-2-groups-f-test-bartlett-descriptives-and-ratio-variance-ratio")
})

test_that("Summarized group data preserves custom labels and sample variances", {
  options <- list(inputType = "summarized",
                  summarizedGroups = list(list(groupName = "A", variance = 4.2, n = 30),
                                          list(groupName = "B", variance = 6.1, n = 28)))
  groupData <- jaspClassicalTests:::.getGroupDataMV(NULL, options, "")

  expect_identical(as.character(groupData$group), rep(c("A", "B"), c(30, 28)))
  expect_equal(vapply(split(groupData$y, groupData$group), stats::var, numeric(1)), c(A = 4.2, B = 6.1))
})

test_that("Summarized input (3 groups): Bartlett only, F-test footnote shown", {
  options <- .mvOptions()
  options$inputType       <- "summarized"
  options$summarizedGroups <- list(list(groupName = "A", variance = 4.2, n = 30),
                                   list(groupName = "B", variance = 6.1, n = 28),
                                   list(groupName = "C", variance = 5.0, n = 31))
  options$fTest        <- TRUE
  options$bartlettTest <- TRUE
  results <- jaspTools::runAnalysis("multipleVariances", data.frame(dummy = rnorm(3)), options)

  jaspTools::expect_snapshot_table(results[["results"]][["outputTable"]], "summarized-input-3-groups-bartlett-only-f-test-footnote-shown")
  expect_true(any(grepl("only available for 2 groups",
                        sapply(results[["results"]][["outputTable"]][["footnotes"]], `[[`, "text"))))
})
