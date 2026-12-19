# test_that("poolIsValidDS handles empty and missing flags", {
#   expect_true(poolIsValidDS(list(TRUE, TRUE)))
#   expect_false(poolIsValidDS(list()))
#   expect_identical(poolIsValidDS(list(TRUE, NA)), NA)
# })

test_that("DSLite: poolIsValidDS checks both sites", {

  cur_conn <- setup_dslite()

  res <- ds.tapplyAggregateMethod(
    X.name = "pooled$LAB_TRIG",
    FUN.name = "isValidDS",
    checks = FALSE,
    datasources = cur_conn
  )
  # $server1
  # $server1$IsValidDS
  # [1] TRUE
  #
  #
  # $server2
  # $server2$IsValidDS
  # [1] TRUE

  direct <- poolIsValidDS(lapply(res, `[[`, "IsValidDS"))
  by_pool <- pool(res)$pooled$IsValidDS

  expect_true(direct)
  expect_identical(by_pool, direct)
})
