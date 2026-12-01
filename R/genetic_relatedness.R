#' Estimates pair-wise relatedness
#' 
#' This is the primary front-end function for estimating pairwise genetic relatedness
#'  among individuals.
#' @param x A \code{data.frame} with \code{locus} columns, or a single \code{locus} vector.
#' @param loci The loci to use (if omitted, all loci are used).
#' @param mode The relatedness metric to use:
#'    \describe{
#'      \item{Nason}{Fij estimator of coancestry (Nason)}
#'      \item{LynchRitland}{Lynch & Ritland (1999) regression estimator}
#'      \item{Ritland}{Ritland (1996) estimator}
#'      \item{Queller}{Queller & Goodnight (1989) allele-wise relatedness}
#'    }
#' @param freqs An optional \code{data.frame} of allele frequencies as returned by \code{\link{frequencies}}.
#'  If omitted, estimated from the data.
#' @return A matrix of pairwise relatedness estimates.
#' @note This function operates on diploid data and will return NA for any 
#'  comparison of missing genotypes.
#' @export
#' @examples
#' loc1 <- c( locus(c("A","A")), locus(c("A","B")), locus(c("B","B")) )
#' loc2 <- c( locus(c("1","1")), locus(c("1","2")), locus(c("2","2")) )
#' df <- data.frame( TPI=loc1, PGM=loc2 )
#' genetic_relatedness( df, mode="Nason" )
#' genetic_relatedness( df, mode="LynchRitland" )
#' genetic_relatedness( df, mode="Ritland" )
#' genetic_relatedness( df, mode="Queller" )

genetic_relatedness  <- function( x, loci=NA, mode=c("Nason","LynchRitland","Ritland","Queller")[1],freqs=NA ) {
  
  if( is(x,"locus"))
    x <- data.frame(x)
  if( !is(x,"data.frame"))
    stop("Cannot perform relatedness estimates on data that is not either a data.frame or a locus vector.")
  if( !length(column_class(x,"locus")) )
    stop("You need to have genetic loci in the data.frame to estimate relatedness")
  if( is.na(all(freqs)) )
    freqs <- frequencies( x )
  
  if( length(loci) == 1 && is.na(loci) )
    loci <- column_class(x,"locus")
  N <- nrow(x)
  
  ret <- matrix(0,nrow=N,ncol=N)
  
  mode_clean <- tolower(mode)
  
  if( mode_clean %in% c("nason", "fij") ){
    for( locus_name in loci)
      ret <- ret + rel_nason(x[[locus_name]])
    ret <- ret * 1/length(loci)
  }
  else if( mode_clean %in% c("lynchritland", "lynch") ){
    ret <- rel_lynch( x[, loci, drop=FALSE] )
  }
  else if( mode_clean == "ritland" ){
    ret <- rel_ritland( x[, loci, drop=FALSE] )
  }
  else if( mode_clean %in% c("queller", "quellergoodnight") ){
    ret <- rel_queller( x[, loci, drop=FALSE] )
  }
  else
    stop("Unrecognized relatedness statistic requested: ", mode)
  
  
  diag(ret) <- 1
  
  return( ret )
}
