# test_that("poolBySumDS handles missing counts", {
#   expect_true(is.na(poolBySumDS(list(2, NA, 5))))
#   expect_equal(poolBySumDS(list(2, NA, 5), na.rm = TRUE), 7)
# })

test_that("poolBySumDS pools lengths and missing counts", {

  cur_conn <- setup_dslite()

  res <- ds.tapplyAggregateMethod(
    X.name = "pooled$LAB_TRIG",
    FUN.name = c("numNaDS", "length"),
    checks = FALSE,
    datasources = cur_conn
  )
  # $server1
  # $server1$NumNaDS
  # [1] 362
  #
  # $server1$Length
  # [1] 2163
  #
  #
  # $server2
  # $server2$NumNaDS
  # [1] 562
  #
  # $server2$Length
  # [1] 3088

  numNa <- lapply(res, `[[`, "NumNaDS")
  lengths <- lapply(res, `[[`, "Length")

  directNumNa <- poolBySumDS(numNa)
  directLength <- poolBySumDS(lengths)

  bypoolNumNa <- pool(res)$pooled$NumNaDS
  bypoolLength <- pool(res)$pooled$Length

  utils::data("CNSIM1", "CNSIM2", package = "DSLite", envir = environment())
  data_obs <- c(CNSIM1$LAB_TRIG, CNSIM2$LAB_TRIG)
  expectedLength <- length(data_obs)
  expectedNumNa <- sum(is.na(data_obs))

  expect_equal(directNumNa, expectedNumNa)
  expect_equal(directLength, expectedLength)

  expect_equal(bypoolNumNa, directNumNa)
  expect_equal(bypoolLength, directLength)
})
