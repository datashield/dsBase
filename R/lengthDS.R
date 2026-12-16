#'
#' @title Returns the length of a vector or list
#' @description This function is similar to R function \code{length}.
#' @details The function returns the length of the input vector or list.
#' @param x a string character, the name of a vector or list
#' @return a list with two elements: \code{length} (the number of elements of the input
#'   vector or list) and \code{class} (the class of the input object, for client-side
#'   consistency checking)
#' @author Demetris Avraam, for DataSHIELD Development Team
#' @author Tim Cadman, Genomics Coordination Centre, UMCG, Netherlands
#'
#' @statbarnClass Frequencies @ Frequency Tables
#' @hasRiskEvaluation ClassDisclosure: Non-Technical Mitigation Recommended @ No Automated Disclosure Method Available
#' @hasRiskEvaluation Differencing: Non-Technical Mitigation Recommended @ No Automated Disclosure Method Available
#' @hasRiskEvaluation LowCount: Non-Technical Mitigation Recommended @ No Automated Disclosure Method Available
#'
#' @export
#'
lengthDS <- function(x){
  x.val <- .loadServersideObject(x)
  list(length = length(x.val), class = class(x.val))
}
#AGGREGATE FUNCTION
# lengthDS
