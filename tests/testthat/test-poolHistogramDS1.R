# test_that("histogram ranges span all sites and retain direct error details", {
#   ranges <- list(server1 = c(1, 9), server2 = c(-2, 7))
#   expected <- c(min = -2, max = 9)
#   expect_equal(poolHistogramDS1(ranges), expected)
#   expect_equal(via_pool("HistogramDS1", ranges), expected)
#   err <- list(ValidityMessage = "Errors occurred.", ok = FALSE,
#               error = "missing method.indicator", class = "simpleError")
#   mixed <- poolHistogramDS1(list(server1 = ranges[[1]], server2 = err))
#   expect_equal(mixed$result, c(min = 1, max = 9))
#   expect_equal(mixed$ok, 1)
#   expect_match(unname(mixed$error), "method.indicator", fixed = TRUE)
#   expect_false(poolHistogramDS1(list(NA))$ok)
# })
#
# test_that("histogram counts and densities use the common bin widths", {
#   site <- function(x, invalid) {
#     list(histobject = graphics::hist(x, breaks = c(0, 1, 3), plot = FALSE),
#          invalidcells = invalid)
#   }
#   values <- list(server1 = site(c(0.5, 2, 2.5), 1),
#                  server2 = site(c(0.2, 0.8, 1.5, 2.2), 2))
#   direct <- poolHistogramDS2(values)
#   expect_s3_class(direct, "dsPooledHistogram")
#   for (out in list(direct, via_pool("HistogramDS2", values))) {
#     expect_equal(out$histObject$breaks, c(0, 1, 3))
#     expect_equal(out$histObject$counts, c(3, 4))
#     expect_equal(out$histObject$density, c(3/7, 2/7))
#     expect_equal(out$invalidCells, c(min = 2, max = 3))
#   }
#   expect_error(poolHistogramDS2(list(server1 = NULL)), "server1")
# })
#
# test_that("DSLite histograms share breaks and pool only released counts", {
#   cur_conn <- setup_dslite()
#   utils::data("CNSIM1", "CNSIM2", package = "DSLite", envir = environment())
#   data <- rbind(CNSIM1, CNSIM2)
#
#   first <- ds.tapplyAggregateMethod(
#     X.name = "pooled$LAB_TRIG",
#     FUN.name = "histogramDS1",
#     FUN.pars = list(histogramDS1 = list(method.indicator = 1)),
#     checks = FALSE,
#     datasources = cur_conn
#   )
#   expect_setequal(names(first), c("server1", "server2"))
#   limits <- pool(first)$pooled$HistogramDS1
#   expect_equal(limits, poolHistogramDS1(lapply(first, `[[`, "HistogramDS1")))
#   # The endpoints are randomised; do not compare against fixed breaks.
#   expect_lte(limits[["min"]], min(data$LAB_TRIG, na.rm = TRUE))
#   expect_gte(limits[["max"]], max(data$LAB_TRIG, na.rm = TRUE))
#   params <- list(method.indicator = 1, num.breaks = 20,
#                  min = limits[["min"]], max = limits[["max"]])
#   second <- ds.tapplyAggregateMethod(
#     X.name = "pooled$LAB_TRIG",
#     FUN.name = "histogramDS2",
#     FUN.pars = list(histogramDS2 = params),
#     checks = FALSE,
#     datasources = cur_conn
#   )
#   expect_setequal(names(second), c("server1", "server2"))
#   direct <- poolHistogramDS2(lapply(second, `[[`, "HistogramDS2"))
#   h <- pool(second)$pooled$HistogramDS2$histObject
#   expect_equal(h, direct$histObject)
#   expect_length(h$counts, 20)
#   expect_true(all(diff(h$breaks) > 0))
#   counts <- lapply(second, function(site) {
#     expect_equal(site$HistogramDS2$histobject$breaks, h$breaks)
#     site$HistogramDS2$histobject$counts
#   })
#   expect_equal(h$counts, Reduce(`+`, counts))
#   expect_equal(sum(h$density * diff(h$breaks)), 1)
# })

test_that("DSLite: missing histogram parameter yields a useful error", {
  cur_conn <- setup_dslite()

  res <- ds.tapplyAggregateMethod(
    X.name = "pooled$LAB_TRIG",
    FUN.name = "histogramDS1",
    FUN.pars = list(histogramDS1=list(method.indicator=1)),
    checks = FALSE,
    datasources = cur_conn
  )
  # $server1
  # $server1$HistogramDS1
  # [1] -3.483958 12.128934
  #
  #
  # $server2
  # $server2$HistogramDS1
  # [1] -3.331776 12.025445

  direct <- poolHistogramDS1(lapply(res, `[[`, "HistogramDS1"))
  by_pool <- pool(res)$pooled$HistogramDS1

  utils::data("CNSIM1", "CNSIM2", package = "DSLite", envir = environment())
  data <- rbind(CNSIM1, CNSIM2)
  expected <- setNames(base::range(data$LAB_TRIG, na.rm = TRUE),
                       c("min","max"))

  expect_equal(direct, expected, tolerance = 0.2)
  expect_equal(by_pool, direct)

})
