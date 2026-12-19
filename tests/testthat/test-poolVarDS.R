# test_that("poolVarDS accounts for unequal site sizes and missing data", {
#   x <- list(server1 = c(1, NA, 3), server2 = c(6, 7, 9, 10))
#   res <- lapply(x, site_summary)
#   s <- poolVarDS(lapply(res, `[[`, "VarDS"))
#   expect_equal(pool(res)$pooled$VarDS, s)
#   expect_equal(s$Global.Variance, stats::var(unlist(x), na.rm = TRUE))
#   expect_equal(c(s$Nvalid, s$Nmissing, s$Ntotal), c(6, 1, 7))
#   expect_identical(s$ValidityMessage, "VALID POOLED ANALYSIS")
#   expect_equal(s$Nstudies, 2)
# })
#
# test_that("poolVarDS excludes invalid studies", {
#   good <- site_summary(c(2, 4))$VarDS
#   bad <- site_summary(c(100, 200))$VarDS
#   bad$ValidityMessage <- "INVALID ANALYSIS"
#   s <- via_pool("VarDS", list(server1 = good, server2 = bad))
#   expect_equal(s$Global.Variance, 2)
#   expect_equal(s$Ntotal, 2)
#   expect_identical(s$ValidityMessage, "INVALID STUDIES: 1")
#   invalid <- poolVarDS(list(bad))
#   expect_equal(invalid$Nvalid, 0)
#   expect_identical(invalid$ValidityMessage, "NO VALID SERVER RESULTS")
# })

test_that("poolVarDS  returns the correct pooled variance", {

  cur_conn <- setup_dslite()

  res <- ds.tapplyAggregateMethod(
    X.name = "pooled$LAB_TRIG",
    FUN.name = "varDS",
    checks = FALSE,
    datasources = cur_conn
  )
  # $server1
  # $server1$VarDS
  # $server1$VarDS$Sum
  # [1] 3780.829
  #
  # $server1$VarDS$SumOfSquares
  # [1] 12424.27
  #
  # $server1$VarDS$Nmissing
  # [1] 0
  #
  # $server1$VarDS$Nvalid
  # [1] 1801
  #
  # $server1$VarDS$Ntotal
  # [1] 1801
  #
  # $server1$VarDS$ValidityMessage
  # [1] "VALID ANALYSIS"
  #
  #
  #
  # $server2
  # $server2$VarDS
  # $server2$VarDS$Sum
  # [1] 5169.757
  #
  # $server2$VarDS$SumOfSquares
  # [1] 16867.68
  #
  # $server2$VarDS$Nmissing
  # [1] 0
  #
  # $server2$VarDS$Nvalid
  # [1] 2526
  #
  # $server2$VarDS$Ntotal
  # [1] 2526
  #
  # $server2$VarDS$ValidityMessage
  # [1] "VALID ANALYSIS"

  direct <- poolVarDS(lapply(res, `[[`, "VarDS"))
  by_pool <- pool(res)$pooled$VarDS
  utils::data("CNSIM1", "CNSIM2", package = "DSLite", envir = environment())
  data <- rbind(CNSIM1, CNSIM2)
  expectedVariance <- stats::var(data$LAB_TRIG, na.rm = TRUE)

  # expect_setequal(names(res), c("server1", "server2"))
  expect_equal(direct$Global.Variance, expectedVariance)
  expect_equal(by_pool, direct)
})
