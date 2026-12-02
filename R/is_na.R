#' Determines if \code{locus} is NA
#' 
#' Convenience function to determine if the \code{locus} object is NA
#' @param x The \code{locus} object
#' @return A logical flag indicating if \code{x} is NA
#' @examples
#'  x <- locus( c("A:A", "A:B", "", "B:B"), type = "separated" )
#'  is.na( x )
#' @method is.na locus
#' @export
#' @author Rodney J. Dyer \email{rjdyer@@vcu.edu}
is.na.locus <- function( x ) {
  ch <- unclass(x)
  is.na(ch) | ch == "" | ch == "NA:NA" | ch == "NA"
}
