#' Match probability of a multilocus genotype
#'
#' The probability that a second person has the same genotype as
#' \code{individual}, at each locus and across loci (the product rule), as
#' used to weigh a forensic DNA match.  For an unrelated person in a randomly
#' mating population this is the random match probability, the
#' Hardy-Weinberg frequency of the genotype: \eqn{p_i^2} or \eqn{2p_ip_j}.
#'
#' \code{theta} corrects for population structure with the match
#' probabilities of Balding and Nichols (1994), also given by the National
#' Research Council (1996) for subpopulations: the probability that a second
#' person has the genotype, given that the first does and that both come from
#' a subpopulation with coancestry \eqn{\theta} (equivalent to
#' \eqn{F_{ST}}),
#' \deqn{P(A_iA_i | A_iA_i) = \frac{[2\theta + (1 - \theta)p_i]
#'   [3\theta + (1 - \theta)p_i]}{(1 + \theta)(1 + 2\theta)}}
#' \deqn{P(A_iA_j | A_iA_j) = \frac{2[\theta + (1 - \theta)p_i]
#'   [\theta + (1 - \theta)p_j]}{(1 + \theta)(1 + 2\theta)}}
#' The NRC suggested \eqn{\theta} = 0.01 for most populations and 0.03 for
#' small, isolated ones.
#'
#' \code{relationship} gives the match probability for a relative of the
#' individual, from the probabilities \eqn{k_0}, \eqn{k_1} and \eqn{k_2} that
#' the two share zero, one or two alleles identical by descent:
#' \eqn{k_2 + k_1 P_1 + k_0 P_0}, where \eqn{P_0} is the random match
#' probability and \eqn{P_1} is \eqn{p_i} for a homozygote and
#' \eqn{(p_i + p_j)/2} for a heterozygote.  The coefficients are
#' (\eqn{k_0}, \eqn{k_1}, \eqn{k_2}) = (1/4, 1/2, 1/4) for full sibs,
#' (1/2, 1/2, 0) for half sibs, (0, 1, 0) for parent and child, and
#' (3/4, 1/4, 0) for first cousins.  Relatives are evaluated without the
#' coancestry correction.
#'
#' @param individual A \code{data.frame} with a single row holding the
#'  genotype (the evidence profile) in one or more \code{locus} columns.
#'  Loci at which it is not genotyped are skipped.
#' @param frequencies A \code{data.frame} of allele frequencies from
#'  \code{frequencies()} for the reference population, with every locus of
#'  \code{individual}.  If it has a \code{Stratum} column, match probabilities
#'  are given for each stratum.
#' @param theta The coancestry coefficient (default = 0, the product rule).
#' @param relationship The relationship of the second person to the
#'  individual: one of "unrelated" (default), "full-sib", "half-sib",
#'  "parent-child" or "first-cousin".
#' @param min_freq The frequency given to an allele missing from the
#'  reference frequencies (default = 0).  The NRC suggests \eqn{5/2N} for a
#'  database of \eqn{N} people.
#' @return A \code{data.frame} with one row per genotyped locus and a final
#'  \code{Multilocus} row (for each stratum, when there is one):
#'  \describe{
#'    \item{Stratum}{The reference stratum (only if \code{frequencies} has
#'      one).}
#'    \item{Locus}{The locus, or "Multilocus" for the product across loci.}
#'    \item{Genotype}{The genotype (\code{NA} on the Multilocus row).}
#'    \item{Probability}{The match probability.}
#'  }
#' @references Balding DJ, Nichols RA (1994) DNA profile match probability
#'  calculation: how to allow for population stratification, relatedness,
#'  database selection and single bands.  Forensic Science International
#'  64: 125-140.
#'
#'  National Research Council (1996) The Evaluation of Forensic DNA
#'  Evidence.  National Academies Press, Washington, DC.
#' @seealso \code{\link{multilocus_assignment}}
#' @export
#' @author Rodney J. Dyer \email{rjdyer@@vcu.edu}
#' @examples
#' reference <- data.frame(
#'   TH01 = locus( c( "7:9.3", "6:6", "8:9.3", "6:7", "9.3:9.3",
#'                    "7:8", "6:9", "9:9.3", "6:8", "6:9.3" ),
#'                 type = "separated" ),
#'   vWA = locus( c( "16:17", "15:17", "17:18", "14:16", "16:17",
#'                   "17:19", "15:18", "16:16", "18:19", "17:17" ),
#'                type = "separated" ) )
#' freqs <- frequencies( reference )
#' evidence <- data.frame( TH01 = locus( "6:9.3", type = "separated" ),
#'                         vWA = locus( "17:17", type = "separated" ) )
#'
#' match_probability( evidence, freqs )
#' match_probability( evidence, freqs, theta = 0.03 )
#' match_probability( evidence, freqs, relationship = "full-sib" )
match_probability <- function( individual,
                               frequencies,
                               theta = 0,
                               relationship = c( "unrelated",
                                                 "full-sib",
                                                 "half-sib",
                                                 "parent-child",
                                                 "first-cousin" ),
                               min_freq = 0 ) {
  relationship <- match.arg( relationship )
  if( !is.data.frame( individual ) || length( column_class( individual, "locus" ) ) < 1 )
    stop( "individual must be a data.frame with locus columns" )
  if( nrow( individual ) > 1 ) {
    warning( "Only the first individual will be used." )
    individual <- individual[1, , drop = FALSE]
  }
  if( !is.data.frame( frequencies ) ||
      !all( c( "Locus", "Allele", "Frequency" ) %in% names( frequencies ) ) )
    stop( "frequencies must be a data.frame from frequencies()" )
  if( !is.numeric( theta ) || length( theta ) != 1 || is.na( theta ) ||
      theta < 0 || theta >= 1 )
    stop( "theta must be a single number in [0, 1)" )
  if( theta > 0 && relationship != "unrelated" )
    stop( "theta is only used for relationship = 'unrelated'" )
  .check_assignment_args( 0, min_freq )

  loci <- column_class( individual, "locus" )
  absent <- setdiff( loci, unique( frequencies$Locus ) )
  if( length( absent ) > 0 )
    stop( "no frequencies for locus ", paste( absent, collapse = ", " ) )

  has_stratum <- "Stratum" %in% names( frequencies )
  if( !has_stratum )
    frequencies$Stratum <- "All"
  pops <- sort( unique( as.character( frequencies$Stratum ) ) )

  k <- switch( relationship,
               "unrelated" = c( 1, 0, 0 ),
               "full-sib" = c( 1 / 4, 1 / 2, 1 / 4 ),
               "half-sib" = c( 1 / 2, 1 / 2, 0 ),
               "parent-child" = c( 0, 1, 0 ),
               "first-cousin" = c( 3 / 4, 1 / 4, 0 ) )

  rows <- list()
  for( l in loci ) {
    a <- .diploid_alleles( individual[[l]], l )[1, ]
    if( is.na( a[1] ) )
      next
    f <- .frequency_matrix( frequencies[frequencies$Locus == l, ], pops )
    freq_of <- function( allele ) {
      v <- if( allele %in% colnames( f ) ) f[, allele] else rep( 0, length( pops ) )
      if( any( v == 0 ) && min_freq == 0 )
        warning( "allele ", allele, " at locus ", l, " is not in the reference ",
                 "frequencies, so its match probability is 0; set min_freq =" )
      ifelse( v > 0, v, min_freq )
    }
    p1 <- freq_of( a[1] )
    hom <- a[1] == a[2]
    p2 <- if( hom ) p1 else freq_of( a[2] )

    if( theta > 0 ) {
      denom <- ( 1 + theta ) * ( 1 + 2 * theta )
      if( hom )
        P <- ( 2 * theta + ( 1 - theta ) * p1 ) * ( 3 * theta + ( 1 - theta ) * p1 ) / denom
      else
        P <- 2 * ( theta + ( 1 - theta ) * p1 ) * ( theta + ( 1 - theta ) * p2 ) / denom
    } else {
      P0 <- if( hom ) p1^2 else 2 * p1 * p2
      P1 <- if( hom ) p1 else ( p1 + p2 ) / 2
      P <- k[3] + k[2] * P1 + k[1] * P0
    }
    rows[[l]] <- data.frame( Stratum = pops,
                             Locus = l,
                             Genotype = paste( a, collapse = ":" ),
                             Probability = P,
                             stringsAsFactors = FALSE )
  }
  if( length( rows ) == 0 )
    stop( "individual has no genotypes" )

  ret <- do.call( rbind, rows )
  multi <- data.frame( Stratum = pops,
                       Locus = "Multilocus",
                       Genotype = NA_character_,
                       Probability = as.numeric( tapply( ret$Probability,
                                                         factor( ret$Stratum, levels = pops ),
                                                         prod ) ),
                       stringsAsFactors = FALSE )
  ret <- rbind( ret, multi )
  ret <- ret[order( match( ret$Stratum, pops ) ), ]
  rownames( ret ) <- NULL
  if( !has_stratum )
    ret$Stratum <- NULL
  ret
}
