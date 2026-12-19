site_summary <- function(x) {
  counts <- list(Nmissing = sum(is.na(x)), Nvalid = sum(!is.na(x)),
                 Ntotal = length(x), ValidityMessage = "VALID ANALYSIS")
  list(
    MeanDS = c(list(EstimatedMean = mean(x, na.rm = TRUE)), counts),
    VarDS = c(list(Sum = sum(x, na.rm = TRUE),
                   SumOfSquares = sum(x^2, na.rm = TRUE)), counts)
  )
}

# Supply one method per site in the same envelope as the client.
via_pool <- function(method, values) {
  res <- lapply(values, function(value) stats::setNames(list(value), method))
  pool(res)$pooled[[method]]
}
