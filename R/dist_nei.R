#' Estimation of Nei's Genetic distance
#' 
#' This function returns a measure of genetic distance based upon
#'  the Nei's Genetic distance metric.  Assumes drift/mutation equilibrium
#'  is the main force governing your observed differences.
#' @param x A data frame with locus objects in it as well as a stratum object.
#' @param stratum A factor indicating the stratum to use.
#' @return The Nei Genetic distance
#' @note This is Nei's (1978) unbiased standard genetic distance,
#'   D = -ln( Jxy / sqrt( Jx Jy ) ), with Jx and Jy corrected for sample size,
#'   Jx = ( n sum(x^2) - 1 ) / ( n - 1 ) for n gene copies at the locus.
#'   Each locus uses only the individuals genotyped at it, so n is counted per
#'   locus and stratum (a stratum with a single gene copy at a locus is left
#'   out there), and a pair of strata is compared over the loci
#'   genotyped in both.  A pair with no such locus, or whose corrected
#'   identities are not positive (possible with very few gene copies), has
#'   distance \code{NA}; a pair that shares no alleles at any of its loci
#'   (Jxy = 0) has distance \code{Inf}.
#' @author Rodney J. Dyer \email{rjdyer@@vcu.edu}
#' @noRd
#' @examples
#'   AA <- locus( c("A","A") )
#'   AB <- locus( c("A","B") )
#'   BB <- locus( c("B","B") )
#'   AC <- locus( c("A","C") )
#'   AD <- locus( c("A","D") )
#'   BC <- locus( c("B","C") )
#'   BD <- locus( c("B","D") )
#'   CC <- locus( c("C","C") )
#'   CD <- locus( c("C","D") )
#'   DD <- locus( c("D","D") )
#'   loc1 <- c(AA,AB,AC,AD,BB,BC,BD,CC,CD,DD)
#'   loc2 <- c(AA,AA,AC,AA,CC,CC,AC,CC,AA,AC)
#'   df <- data.frame( Population=c(rep("Pop-A",5),rep("Pop-B",5)), TPI=loc1, PGM=loc2 )
#'   dist_nei( df )
dist_nei <- function( x, stratum = "Population" ) {

  if( !is( x, "data.frame" ) & !is( x, "locus" ) )
    stop( "This function requires a data.frame to work." )

  if( !( stratum %in% names( x ) ) )
    stop( "You need to have a stratum column in the data.frame to indicate which sample is in which population." )

  x <- x[ !is.na( x[[stratum]] ), , drop = FALSE ]
  strata_names <- sort( unique( as.character( x[[stratum]] ) ) )
  K <- length( strata_names )
  grp <- factor( as.character( x[[stratum]] ), levels = strata_names )
  loci <- column_class( x, "locus" )

  # Sums over loci of each pair's identities, using only loci genotyped in
  # both strata of the pair.
  Jxy <- Jx <- Jy <- matrix( 0, K, K, dimnames = list( strata_names, strata_names ) )
  n_loci <- matrix( 0L, K, K )

  for( locus in loci ) {
    loc <- x[[locus]]
    # gene copies per stratum from the individuals genotyped at this locus
    copies <- as.numeric( tapply( ploidy( loc ), grp, sum ) )
    copies[is.na( copies )] <- 0
    # one gene copy gives no unbiased estimate, so such a stratum is treated
    # as not genotyped at this locus
    ok <- copies >= 2
    if( sum( ok ) < 2 )
      next

    f <- frequencies( data.frame( Stratum = grp, L = loc ), stratum = "Stratum" )
    # allele-by-stratum frequencies, zero for strata not genotyped here
    f <- f[ as.character( f$Stratum ) %in% strata_names, , drop = FALSE ]
    alleles <- sort( unique( as.character( f$Allele ) ) )
    P <- matrix( 0, length( alleles ), K,
                 dimnames = list( alleles, strata_names ) )
    P[ cbind( match( as.character( f$Allele ), alleles ),
              match( as.character( f$Stratum ), strata_names ) ) ] <- f$Frequency
    P[ , !ok ] <- 0

    sxy <- crossprod( P )                     # sum_k p_ik p_jk for every pair
    sx2 <- as.numeric( diag( sxy ) )
    jx <- ifelse( ok, ( copies * sx2 - 1 ) / ( copies - 1 ), 0 )   # Nei (1978)

    V <- outer( ok, ok ) * 1                  # pairs genotyped in both
    Jxy <- Jxy + sxy * V
    Jx  <- Jx  + jx * V                       # row stratum's identity
    Jy  <- Jy  + t( jx * V )                  # column stratum's identity
    n_loci <- n_loci + V
  }

  ret <- -log( Jxy / sqrt( Jx * Jy ) )
  ret[ n_loci == 0 | !is.finite( Jx ) | !is.finite( Jy ) | Jx <= 0 | Jy <= 0 ] <- NA
  ret[ is.na( ret ) & n_loci > 0 & Jxy == 0 & Jx > 0 & Jy > 0 ] <- Inf
  diag( ret ) <- 0

  return( ret )
}
