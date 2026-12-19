# test_that("categorical tables sum counts before computing percentages", {
#   values <- list(server1 = list(rbind(c(a = 1, b = 3, total = 4)), "valid"),
#                  server2 = list(rbind(c(a = 5, b = 1, total = 6)), "valid"))
#   direct <- poolTable1DDS(values)
#   expect_s3_class(direct, "dsPooledTable1D")
#   for (out in list(direct, via_pool("Table1DDS", values))) {
#     expect_equal(out$combined$counts[, 1], c(a = 6, b = 4, total = 10))
#     expect_equal(out$combined$percentages[, 1], c(a = 60, b = 40, total = 100))
#   }
#   values$server2[[2]] <- "invalid table - invalid counts present"
#   expect_message(masked <- poolTable1DDS(values), "server2")
#   expect_equal(unname(masked$combined$counts[, 1]), c(NA, NA, 10))
#   expect_equal(unname(masked$combined$percentages[, 1]), c(NA, NA, 100))
#   expect_error(poolTable1DDS(list(server1 = 42)), "count table")
# })

test_that("DSLite tables count observed categories and wrap disclosure errors", {

  cur_conn <- setup_dslite()

  res <- ds.tapplyAggregateMethod(
    X.name = "pooled$PM_BMI_CATEGORICAL",
    FUN.name = "table1DDS",
    checks = FALSE,
    datasources = cur_conn
  )
  # $server1
  # $server1$Table1DDS
  # $server1$Table1DDS$table
  # 1   2   3 Total
  # 1 641 816 609  2066
  #
  # $server1$Table1DDS$message
  # [1] "valid Table"
  #
  #
  #
  # $server2
  # $server2$Table1DDS
  # $server2$Table1DDS$table
  # 1    2   3 Total
  # 1 899 1173 866  2938
  #
  # $server2$Table1DDS$message
  # [1] "valid Table"

  direct <- poolTable1DDS(lapply(res, `[[`, "Table1DDS"))
  by_pool <- pool(res)$pooled$Table1DDS
  utils::data("CNSIM1", "CNSIM2", package = "DSLite", envir = environment())
  data <- rbind(CNSIM1, CNSIM2)

  expect_equal(by_pool$combined, direct$combined)

  counts <- direct$combined$counts[, 1]
  ref <- table(data$PM_BMI_CATEGORICAL)
  expect_equal(counts,
               stats::setNames(c(as.numeric(ref), sum(ref)),
                               c(names(ref),"Total")))

  bad <- ds.tapplyAggregateMethod(
    X.name = "pooled$LAB_TRIG",
    FUN.name = "table1DDS",
    checks = FALSE,
    datasources = cur_conn
  )
  for (site in bad) {
    expect_false(site$Table1DDS$ok)
    expect_true(nzchar(site$Table1DDS$error))
  }
})
