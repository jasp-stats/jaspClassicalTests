.osprOptions <- function() {
  jaspTools::analysisOptions("oneSamplePoissonRate")
}

test_that("Summarized data: exact + normal approximation with CI matches", {
  options <- .osprOptions()
  options$inputType           <- "summarized"
  options$observedOccurrences <- 12
  options$interval            <- 10
  options$testRate            <- 1
  options$exactTest           <- TRUE
  options$normalApprox        <- TRUE
  options$rateCi              <- TRUE
  results <- jaspTools::runAnalysis("oneSamplePoissonRate", "debug.csv", options)

  # rows flattened alphabetically: ciLower, ciUpper, events, method, pValue, rate, statistic, time
  snapshotTableNode <- results[["results"]][["outputTable"]]
  main <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "summarized-data-exact-normal-approximation-with-ci")
})

test_that("Summarized data: one-sided alternative changes the p-value", {
  options <- .osprOptions()
  options$inputType           <- "summarized"
  options$observedOccurrences <- 12
  options$interval            <- 10
  options$testRate            <- 1
  options$alternative         <- "greater"
  results <- jaspTools::runAnalysis("oneSamplePoissonRate", "debug.csv", options)

  snapshotTableNode <- results[["results"]][["outputTable"]]
  main <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "summarized-data-one-sided-alternative-changes-the-p-value")
})

test_that("Raw data: counts and interval are aggregated", {
  rawData <- data.frame(events = c(2, 0, 3, 1, 4, 2), exposure = c(1, 1, 1, 1, 1, 1))
  options <- .osprOptions()
  options$inputType <- "rawData"
  options$count     <- "events"
  options$time      <- "exposure"
  options$testRate  <- 1.5
  options$rateCi    <- TRUE
  results <- jaspTools::runAnalysis("oneSamplePoissonRate", rawData, options)

  snapshotTableNode <- results[["results"]][["outputTable"]]
  main <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "raw-data-counts-and-interval-are-aggregated")
})
