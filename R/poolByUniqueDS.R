#' Pool results across DataSHIELD servers by returning unique values
#'
#' Returns the unique values of e.g. \code{dsBase::classDS} across multiple
#' DataSHIELD servers. Useful to verify that all servers agree on a single
#' class or to collect all distinct values returned by any server.
#'
#' @param server_results A list; each element is a scalar value (or short
#'   vector) returned by a server-side function, e.g. a class name string.
#'
#' @return A vector of unique values across all server results.
#'
#' @examples
#' res <- list(server1 = "numeric", server2 = "numeric", server3 = "numeric")
#' poolByUniqueDS(res)   # returns "numeric"
#'
#' res2 <- list(server1 = "numeric", server2 = "factor", server3 = "numeric")
#' poolByUniqueDS(res2)  # returns c("numeric", "factor")
#'
#' @export
poolByUniqueDS <- function(server_results) {
  unique(unlist(server_results))
}
