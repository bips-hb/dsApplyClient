# test_that("poolMeanDS accounts for unequal site sizes and missing data", {
#   x <- list(server1 = c(1, NA, 3), server2 = c(6, 7, 9, 10))
#   res <- lapply(x, site_summary)
#   s <- poolMeanDS(lapply(res, `[[`, "MeanDS"))
#   expect_equal(pool(res)$pooled$MeanDS, s)
#   expect_equal(s$EstimatedMean, mean(unlist(x), na.rm = TRUE))
#   expect_equal(c(s$Nvalid, s$Nmissing, s$Ntotal), c(6, 1, 7))
#   expect_identical(s$ValidityMessage, "VALID POOLED ANALYSIS")
# })
#
# test_that("poolMeanDS excludes invalid studies", {
#   good <- site_summary(c(2, 4))$MeanDS
#   bad <- site_summary(c(100, 200))$MeanDS
#   bad$ValidityMessage <- "INVALID ANALYSIS"
#   s <- via_pool("MeanDS", list(server1 = good, server2 = bad))
#   expect_equal(s$EstimatedMean, 3)
#   expect_equal(s$Ntotal, 2)
#   expect_identical(s$ValidityMessage, "INVALID STUDIES: 1")
#   invalid <- poolMeanDS(list(bad))
#   expect_equal(invalid$Nvalid, 0)
#   expect_identical(invalid$ValidityMessage, "NO VALID SERVER RESULTS")
# })

test_that("poolMeanDS returns the correct pooled mean", {

  cur_conn <- setup_dslite()

  res <- ds.tapplyAggregateMethod(
    X.name = "pooled$LAB_TRIG",
    FUN.name = "meanDS",
    checks = FALSE,
    datasources = cur_conn
  )
  # $server1
  # $server1$MeanDS
  # $server1$MeanDS$EstimatedMean
  # [1] 2.099295
  #
  # $server1$MeanDS$Nmissing
  # [1] 0
  #
  # $server1$MeanDS$Nvalid
  # [1] 1801
  #
  # $server1$MeanDS$Ntotal
  # [1] 1801
  #
  # $server1$MeanDS$ValidityMessage
  # [1] "VALID ANALYSIS"
  #
  #
  #
  # $server2
  # $server2$MeanDS
  # $server2$MeanDS$EstimatedMean
  # [1] 2.046618
  #
  # $server2$MeanDS$Nmissing
  # [1] 0
  #
  # $server2$MeanDS$Nvalid
  # [1] 2526
  #
  # $server2$MeanDS$Ntotal
  # [1] 2526
  #
  # $server2$MeanDS$ValidityMessage
  # [1] "VALID ANALYSIS"

  direct <- poolMeanDS(lapply(res, `[[`, "MeanDS"))
  by_pool <- pool(res)$pooled$MeanDS
  utils::data("CNSIM1", "CNSIM2", package = "DSLite", envir = environment())
  expectedMean <- mean(c(CNSIM1$LAB_TRIG, CNSIM2$LAB_TRIG), na.rm = TRUE)

  expect_equal(direct$EstimatedMean, expectedMean)
  expect_equal(by_pool, direct)
})
