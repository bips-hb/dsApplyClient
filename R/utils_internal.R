# Internal helper functions - local copies to avoid dsBaseClient::: dependencies.
# Copied from datashield/dsBaseClient (GPL-3), only renamed with a leading dot.
#
# Sources:
#   extract              - dsBaseClient/R/extract.R
#   isDefined            - dsBaseClient/R/isDefined.R
#   checkClass           - dsBaseClient/R/checkClass.R
#   computeWeightedMeans - dsBaseClient/R/computeWeightedMeans.R
#                          (originally from the panelaggregation package)

#' @keywords internal
.extract <- function(input){
  input <- unlist(input)
  output1 <- c()
  output2 <- c()
  for (i in 1:length(input)){
    inputterms <- unlist(strsplit(input[i], "\\$", perl=TRUE))
    if(length(inputterms) > 1){
      obj1 <- strsplit(input[i], "\\$", perl=TRUE)[[1]][1]
      obj2 <- strsplit(input[i], "\\$", perl=TRUE)[[1]][2]
    }else{
      obj1 <- NA
      obj2 <- strsplit(input[i], "\\$", perl=TRUE)[[1]][1]
    }
    output1 <- append(output1, obj1)
    output2 <- append(output2, obj2)
  }
  output <- list('holders'=output1, 'elements'=output2)
  return(output)
}

#' @keywords internal
#' @importFrom DSI datashield.aggregate
.isDefined <- function(datasources=NULL, obj=NULL, error.message=TRUE){

  inputobj <- unlist(obj)

  for(i in 1:length(inputobj)){

    extractObj <- .extract(inputobj[i])

    if(is.na(extractObj$holders)){
      cally <- call('exists', extractObj$elements)
      out <- DSI::datashield.aggregate(datasources, cally)
    }else{
      dfname <- as.name(extractObj$holders)
      cally <- call('exists', extractObj$elements, dfname)
      out <- DSI::datashield.aggregate(datasources, cally)
    }

    if(error.message==TRUE & any(out==FALSE)){
      stop("The input object ", inputobj[i], " is not defined in ", paste(names(which(out==FALSE)), collapse=", "), "!" , call.=FALSE)
    }else{
      return(out)
    }
  }
}

#' @keywords internal
#' @importFrom DSI datashield.aggregate
.checkClass <- function(datasources=NULL, obj=NULL){
  # check the class of the input object
  cally <- call("classDS", obj)
  classesBy <- DSI::datashield.aggregate(datasources, cally, async = FALSE)
  classes <- unique(unlist(classesBy))
  for (n in names(classesBy)) {
    if (!all(classes == classesBy[[n]])) {
      message("The input data is not of the same class in all studies!")
      message("Use the function 'ds.class' to verify the class of the input object in each study.")
      stop(" End of process!", call.=FALSE)
    }
  }
  return(classes)
}

#' @keywords internal
#' @importFrom data.table .SD
#' @importFrom stats weighted.mean
.computeWeightedMeans <- function(data_table, variables, weight, by) {

  if (is.null(weight)) {
    res_dt <- data_table[, lapply(.SD, mean, na.rm = TRUE), .SDcols = variables, by = by]
  } else {
    #res_dt <- data_table[, lapply(.SD, weighted.mean, weight = eval(as.name(weight)), na.rm = TRUE),
    #                     .SDcols = variables, by = by]
    res_dt <- data_table[, lapply(.SD, stats::weighted.mean, w = get(weight), na.rm = TRUE),
                         .SDcols = variables, by = by]
  }

  res_dt
}
