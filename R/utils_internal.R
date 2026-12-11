# Internal helper functions - local copies to avoid dsBaseClient::: dependencies.
# These are adapted from datashield/dsBaseClient (GPL-3) and kept here so that
# dsApplyClient has no non-API dependency on that package.
#
# Sources:
#   isDefined            - dsBaseClient/R/isDefined.R
#   checkClass           - dsBaseClient/R/checkClass.R
#   computeWeightedMeans - dsBaseClient/R/computeWeightedMeans.R (orig. panelaggregation)

# ---------------------------------------------------------------------------
#' @title Check whether server-side objects are defined in all studies
#' @description Internal utility. Calls `exists()` on the server and stops
#'   (or returns a named logical vector) depending on `error.message`.
#' @param datasources a list of \code{\link[DSI]{DSConnection-class}} objects.
#' @param obj character (vector of) object name(s) to look for.
#' @param error.message logical; if \code{TRUE} (default) the function stops
#'   when an object is missing; otherwise returns a named logical vector.
#' @return A named logical vector or stops with an error.
#' @keywords internal
#' @importFrom DSI datashield.aggregate
.isDefined <- function(datasources = NULL, obj = NULL, error.message = TRUE) {
  .extract <- function(x) {
    parts <- strsplit(x, "[$]", perl = TRUE)[[1]]
    if (length(parts) == 1L)
      list(holders = NA_character_, elements = x)
    else
      list(holders = paste(parts[-length(parts)], collapse = "$"),
           elements = parts[length(parts)])
  }
  inputobj <- unlist(obj)
  for (i in seq_along(inputobj)) {
    ex <- .extract(inputobj[i])
    if (is.na(ex$holders)) {
      cally <- call("exists", ex$elements)
      out   <- DSI::datashield.aggregate(datasources, cally)
    } else {
      dfname <- as.name(ex$holders)
      cally  <- call("exists", ex$elements, dfname)
      out    <- DSI::datashield.aggregate(datasources, cally)
    }
    if (isTRUE(error.message) && any(out == FALSE)) {
      stop("The input object ", inputobj[i], " is not defined in ",
           paste(names(which(out == FALSE)), collapse = ", "), "!",
           call. = FALSE)
    } else {
      return(out)
    }
  }
}

# ---------------------------------------------------------------------------
#' @title Check that a server-side object has the same class in all studies
#' @description Internal utility. Uses `classDS` on the server.
#' @param datasources a list of \code{\link[DSI]{DSConnection-class}} objects.
#' @param obj character; the name of the server-side object.
#' @return A character vector of the unique class(es), identical across studies.
#' @keywords internal
#' @importFrom DSI datashield.aggregate
.checkClass <- function(datasources = NULL, obj = NULL) {
  cally     <- call("classDS", obj)
  classesBy <- DSI::datashield.aggregate(datasources, cally, async = FALSE)
  classes   <- unique(unlist(classesBy))
  for (n in names(classesBy)) {
    if (!all(classes == classesBy[[n]])) {
      message("The input data is not of the same class in all studies!")
      message("Use ds.class() to verify the class in each study.")
      stop(" End of process!", call. = FALSE)
    }
  }
  classes
}

# ---------------------------------------------------------------------------
#' @title Compute weighted means by group
#' @description Internal utility (originally from the panelaggregation package,
#'   ported into dsBaseClient, re-ported here).
#' @param data_table a \code{data.table}.
#' @param variables character; column name(s) to aggregate.
#' @param weight character; column holding weights, or \code{NULL} for plain means.
#' @param by character vector of grouping column names.
#' @return A \code{data.table} with one row per group and weighted means.
#' @keywords internal
#' @importFrom data.table .SD
#' @importFrom stats weighted.mean
.computeWeightedMeans <- function(data_table, variables, weight, by) {
  if (is.null(weight)) {
    data_table[, lapply(.SD, mean, na.rm = TRUE),
               .SDcols = variables, by = by]
  } else {
    data_table[, lapply(.SD, weighted.mean,
                        w = eval(as.name(weight)), na.rm = TRUE),
               .SDcols = variables, by = by]
  }
}
