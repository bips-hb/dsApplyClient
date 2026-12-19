# test_that("quantile means use non-missing counts and default extras", {
#   res <- list(
#     server1 = list(QuantileMeanDS = c(q25 = 1, q75 = 5), Length = 5, NumNaDS = 3),
#     server2 = list(QuantileMeanDS = c(q25 = 7, q75 = 8), Length = 4, NumNaDS = 0)
#   )
#   q <- lapply(res, `[[`, "QuantileMeanDS")
#   extras <- list(Length = lapply(res, `[[`, "Length"),
#                  NumNaDS = lapply(res, `[[`, "NumNaDS"))
#   expected <- c(q25 = 5, q75 = 7)
#   expect_equal(poolQuantileMeanDS(q, extras), expected)
#   out <- pool(res)
#   expect_equal(out$pooled$QuantileMeanDS, expected)
#   expect_equal(out$pooled$Length, 9)
#   expect_equal(out$pooled$NumNaDS, 3)
#   expect_equal(pool(res, extras = list(poolQuantileMeanDS = names(extras))), out)
#   extras$NumNaDS <- extras$Length
#   expect_identical(poolQuantileMeanDS(q, extras), c(q25 = NA_real_, q75 = NA_real_))
# })

test_that("DSLite: default extras match explicit non-missing weights", {

  cur_conn <- setup_dslite()

  res <- ds.tapplyAggregateMethod(
    X.name = "pooled$LAB_TRIG",
    FUN.name = c("quantileMeanDS", "length", "numNaDS"),
    checks = FALSE,
    datasources = cur_conn
  )
  # $server1
  # $server1$QuantileMeanDS
  # 5%       10%       25%       50%       75%       90%       95%      Mean
  # -0.364300  0.173100  1.037000  2.112000  3.116000  4.066000  4.605000  2.099295
  #
  # $server1$Length
  # [1] 2163
  #
  # $server1$NumNaDS
  # [1] 362
  #
  #
  # $server2
  # $server2$QuantileMeanDS
  # 5%        10%        25%        50%        75%        90%        95%       Mean
  # -0.5474250  0.0080275  1.0017500  2.0510000  3.0637500  4.0330000  4.5730000  2.0466178
  #
  # $server2$Length
  # [1] 3088
  #
  # $server2$NumNaDS
  # [1] 562

  extras <- list(Length = lapply(res, `[[`, "Length"),
                 NumNaDS = lapply(res, `[[`, "NumNaDS"))
  direct <- poolQuantileMeanDS(lapply(res, `[[`, "QuantileMeanDS"), extras)
  by_pool <- pool(res)$pooled$QuantileMeanDS

  utils::data("CNSIM1", "CNSIM2", package = "DSLite", envir = environment())
  data <- rbind(CNSIM1, CNSIM2)
  exact <- c(stats::quantile(data$LAB_TRIG,
                                probs=c(.05,.1,.25,.5,.75,.9,.95),
                                na.rm = TRUE),
                setNames(mean(data$LAB_TRIG, na.rm=TRUE),"Mean"))

  expect_equal(by_pool, direct)
  expect_equal(direct, exact, tolerance = 0.5 )
})
