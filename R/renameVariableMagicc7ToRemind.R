#' renameVariableMagicc7ToRemind
#'
#' Substitutes parts of MAGICC7 variable names to create REMIND compatible variable names
#'
#' @md
#' @param varName Variable to be renamed
#' @return Renamed variable
#'
#' @author Tonn Rüter
#' @export
renameVariableMagicc7ToRemind <- function(varName) {
  # Drop the MAGICC version segment, e.g. "|MAGICCv7.5.3" or "|MAGICCmagicc-v7.5.3-slr-b1fa246" (in case of SLR MAGICC)
  varName <- gsub("\\|MAGICC[^|]*v7\\.[^|]*", "", varName)
  varName <- gsub("AR6 climate diagnostics|", "MAGICC7 AR6|", varName, fixed = TRUE)
  return(varName)
}
