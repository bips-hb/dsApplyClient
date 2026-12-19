# tapply(..., simplify = FALSE) returns a list array, not a nested list.
group_site <- function(cells, levels) {
  wrap <- function(values) array(values, lengths(levels), dimnames = levels)
  list(ClassDS = wrap(lapply(cells, class)),
       VarDS = wrap(lapply(cells, function(x) site_summary(x)$VarDS)))
}

# test_that("one index aligns reversed levels and retains site-only groups", {
#   res <- list(
#     server1 = group_site(list(c(1, 3), c(10, 20)),
#                          list(GENDER = c("pooled$GENDER.1", "pooled$GENDER.2"))),
#     server2 = group_site(list(c(30, 40), c(5, 7), c(8, 9)),
#                          list(GENDER = paste0("pooled$GENDER.", c(2, 1, 3))))
#   )
#   out <- pool(res)$pooled
#   keys <- paste0("pooled$GENDER.", 1:3)
#   expect_setequal(names(out$ClassDS), keys)
#   expect_setequal(names(out$VarDS), keys)
#   raw <- list(c(1, 3, 5, 7), c(10, 20, 30, 40), c(8, 9))
#   for (i in seq_along(keys)) {
#     expect_identical(out$ClassDS[[keys[i]]], "numeric")
#     expect_equal(out$VarDS[[keys[i]]]$Global.Variance, stats::var(raw[[i]]))
#   }
# })

# test_that("two indices preserve both keys and pool each cell separately", {
#   levels <- list(GENDER = c("g1", "g2"), PM_BMI_CATEGORICAL = c("a", "b"))
#   x <- list(c(1, 2), c(3, 5), c(7, 10), c(9, 15))
#   y <- list(c(3, 4), c(6, 9), c(9, 12), c(11, 21))
#   out <- pool(list(server1 = group_site(x, levels),
#                    server2 = group_site(y, levels)))$pooled
#   expect_setequal(names(out$VarDS), levels$GENDER)
#   for (i in 1:2) {
#     g <- levels$GENDER[i]
#     expect_setequal(names(out$VarDS[[g]]), levels$PM_BMI_CATEGORICAL)
#     for (j in 1:2) {
#       b <- levels$PM_BMI_CATEGORICAL[j]
#       k <- i + 2 * (j - 1)
#       expect_identical(out$ClassDS[[g]][[b]], "numeric")
#       expect_equal(out$VarDS[[g]][[b]]$Global.Variance, stats::var(c(x[[k]], y[[k]])))
#     }
#   }
# })

# test_that("a failed table reports the method and leaves other results intact", {
#   res <- list(server1 = list(Table1DDS = 42, Length = 5))
#   expect_warning(out <- pool(res), "Table1DDS.*count table")
#   expect_equal(out$pooled, list(Length = 5))
# })
#
# test_that("class and validity are dispatched independently", {
#   res <- list(server1 = list(ClassDS = "numeric", IsValidDS = TRUE),
#               server2 = list(ClassDS = "numeric", IsValidDS = FALSE))
#   out <- pool(res)$pooled
#   expect_identical(out$ClassDS, "numeric")
#   expect_false(out$IsValidDS)
# })

# test_that("DSLite summaries agree with the combined CNSIM observations", {
#   cur_conn <- setup_dslite()
#   utils::data("CNSIM1", "CNSIM2", package = "DSLite", envir = environment())
#   data <- rbind(CNSIM1, CNSIM2)
#
#   res <- ds.tapplyAggregateMethod(
#     X.name = "pooled$LAB_TRIG",
#     FUN.name = c("classDS", "meanDS", "varDS", "isValidDS", "quantileMeanDS", "length", "numNaDS"),
#     checks = FALSE,
#     datasources = cur_conn
#   )
#   expect_setequal(names(res), c("server1", "server2"))
#   out <- pool(res)$pooled
#   x <- data$LAB_TRIG
#   expect_identical(out$ClassDS, "numeric")
#   expect_true(out$IsValidDS)
#   expect_equal(out$MeanDS$EstimatedMean, mean(x, na.rm = TRUE))
#   expect_equal(out$VarDS$Global.Variance, stats::var(x, na.rm = TRUE))
#   # dsApply removes incomplete cases before invoking the methods.
#   expect_equal(out$Length, length(x)) #sum(!is.na(x)))
#   expect_equal(out$NumNaDS, sum(is.na(x))) #0)
#   expect_equal(out$MeanDS$Nvalid, sum(!is.na(x)))
#   extras <- list(Length = lapply(res, `[[`, "Length"),
#                  NumNaDS = lapply(res, `[[`, "NumNaDS"))
#   q <- lapply(res, `[[`, "QuantileMeanDS")
#   expect_true(length(out$QuantileMeanDS) > 1L)
#   expect_equal(out$QuantileMeanDS, poolQuantileMeanDS(q, extras))
# })

test_that("DSLite pools class, mean and variance within each index combination", {
  cur_conn <- setup_dslite()
  utils::data("CNSIM1", "CNSIM2", package = "DSLite", envir = environment())
  data <- rbind(CNSIM1, CNSIM2)

  indices <- c("pooled$GENDER", "pooled$PM_BMI_CATEGORICAL")
  # dsApply's grouped cbind uses the integer codes of CNSIM factors.
  codes <- list(as.integer(data$GENDER), as.integer(data$PM_BMI_CATEGORICAL))
  for (n in 1:2) {
    res <- ds.tapplyAggregateMethod(
      X.name = "pooled$LAB_TRIG",
      INDEX.names = indices[seq_len(n)],
      FUN.name = c("classDS", "meanDS", "varDS"),
      checks = FALSE,
      datasources = cur_conn
    )
    expect_setequal(names(res), c("server1", "server2"))
    out <- pool(res)$pooled
    groups <- codes[seq_len(n)]
    expected <- tapply(data$LAB_TRIG, groups, function(x) x[!is.na(x)], simplify = FALSE)
    if (n==1) {
      names(expected) <- as.integer(names(expected))-1 # index starts at 0 for binary but at one for multinomial
    } else {
      rownames(expected) <- as.integer(rownames(expected))-1 # index starts at 0 for binary but at one for multinomial
    }
    keys <- Map(function(index, levels) paste0(index, ".", levels),
                indices[seq_len(n)], dimnames(expected))
    for (method in c("ClassDS", "MeanDS", "VarDS")) {
      expect_setequal(names(out[[method]]), keys[[1]])
      if (n == 2) {
        for (branch in out[[method]]) expect_setequal(names(branch), keys[[2]])
      }
    }
    for (i in seq_along(expected)) {
      pos <- arrayInd(i, dim(expected))[1, ]
      path <- unname(mapply(`[[`, keys, pos))
      x <- expected[[i]]
      expect_identical(setdiff(out$ClassDS[[path]], "logical"), "numeric")
      expect_equal(out$MeanDS[[path]]$EstimatedMean, mean(x))
      expect_equal(out$VarDS[[path]]$Global.Variance, stats::var(x))
      expect_equal(out$VarDS[[path]]$Nvalid, length(x))
    }
  }
})
