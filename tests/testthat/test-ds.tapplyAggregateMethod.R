test_that("the client transmits indices, methods and histogram parameters", {
  # Intercept the external boundary; never consult a user's connections.
  local_mocked_bindings(
    datashield.aggregate = function(conns, expr) {
      expect_identical(conns, list())
      expect_identical(expr[[1]], as.name("tapplyAggregateMethodDS"))
      expect_identical(expr[[2]], "pooled$LAB_TRIG")
      expect_identical(expr[[3]], "pooled$GENDER,pooled$PM_BMI_CATEGORICAL")
      expect_identical(expr[[4]], "histogramDS1,length")
      encoded <- expr[[5]]
      padding <- strrep("=", (-nchar(encoded)) %% 4)
      pars <- jsonlite::fromJSON(rawToChar(base64enc::base64decode(paste0(encoded, padding))))
      expect_equal(pars$histogramDS1$method.indicator, 1)
      expect_identical(as.list(expr)[6:8], list(FALSE, FALSE, TRUE))
      list(server1 = list(Length = 4), server2 = list(Length = 7))
    },
    .package = "DSI"
  )
  res <- ds.tapplyAggregateMethod(
    X.name = "pooled$LAB_TRIG",
    INDEX.names = c("pooled$GENDER", "pooled$PM_BMI_CATEGORICAL"),
    FUN.name = c("histogramDS1", "length"),
    FUN.pars = list(histogramDS1 = list(method.indicator = 1)),
    checks = FALSE, datasources = list()
  )
  expect_equal(pool(res)$pooled$Length, 11)
})

test_that("the client rejects invalid input before aggregation", {
  expect_error(ds.tapplyAggregateMethod("x", FUN.name = "length", datasources = list(1)),
               "DSConnection")
  expect_error(ds.tapplyAggregateMethod(NULL, FUN.name = "length", datasources = list()),
               "name of the variable")
  expect_error(ds.tapplyAggregateMethod("x", FUN.name = NULL, datasources = list()),
               "aggregate function")
})

test_that("array2DF converts each server's result before pooling", {
  skip_if_not(exists("array2DF", envir = baseenv()))
  cur_conn <- setup_dslite()

  flat <- ds.tapplyAggregateMethod(
    X.name = "pooled$LAB_TRIG",
    FUN.name = "meanDS",
    array2DF = TRUE,
    checks = FALSE,
    datasources = cur_conn
  )
  expect_setequal(names(flat), c("server1", "server2"))
  for (site in flat) expect_s3_class(site$MeanDS, "data.frame")
  methods <- c("meanDS", "varDS")
  raw <- ds.tapplyAggregateMethod(
    X.name = "pooled$LAB_TRIG",
    INDEX.names = "pooled$GENDER",
    FUN.name = methods,
    checks = FALSE,
    datasources = cur_conn
  )
  expect_setequal(names(raw), c("server1", "server2"))
  converted <- ds.tapplyAggregateMethod(
    X.name = "pooled$LAB_TRIG",
    INDEX.names = "pooled$GENDER",
    FUN.name = methods,
    array2DF = TRUE,
    checks = FALSE,
    datasources = cur_conn
  )
  expect_setequal(names(converted), c("server1", "server2"))
  expect_equal(converted, lapply(raw, function(site) lapply(site, base::array2DF)))
})
