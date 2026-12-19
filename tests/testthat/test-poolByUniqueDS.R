# test_that("poolByUniqueDS keeps distinct classes in order", {
#   expect_identical(poolByUniqueDS(list("numeric", "factor", "numeric")),
#                    c("numeric", "factor"))
# })

test_that("poolByUniqueDS returns the common class across servers", {

  cur_conn <- setup_dslite()

  res <- ds.tapplyAggregateMethod(
    X.name = "pooled$LAB_TRIG",
    FUN.name = "classDS",
    checks = FALSE,
    datasources = cur_conn
  )
  # $server1
  # $server1$ClassDS
  # [1] "numeric"
  #
  #
  # $server2
  # $server2$ClassDS
  # [1] "numeric"

  rstest <- lapply(res, `[[`, "ClassDS")
  direct <- poolByUniqueDS(rstest)
  by_pool <- pool(res)$pooled$ClassDS
  expected <- "numeric"

  expect_identical(direct, expected)
  expect_identical(by_pool, expected)
})
