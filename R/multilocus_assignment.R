#' Returns multilocus assignment probability
#'
#' Estimates the probability of one individual's multilocus genotype in each
#' stratum of a table of allele frequencies, and the posterior probability that
#' it came from each stratum (Paetkau et al. 1995).
#'
#' At each locus the genotype probability is \eqn{p_i^2(1 - F) + p_iF} for a
#' homozygote and \eqn{2p_ip_j(1 - F)} for a heterozygote, and the multilocus
#' probability is the product across loci.  The calculation is done with
#' log-likelihoods, so the posterior stays accurate with many loci even when
#' \code{Probability} itself is too small to represent.  The posterior
#' assumes the individual came from one of the strata, each equally likely
#' beforehand: \eqn{\lambda_k = P_k / \sum_j P_j}.
#'
#' An allele that a stratum lacks gives that stratum a probability of zero,
#' excluding it, unless \code{min_freq} is set.  Alleles missing from a sample
#' are often present at low frequency in the population, so a small
#' \code{min_freq} (such as 0.01) is usual for real data.
#'
#' With a single stratum, \code{Probability} is the random match probability
#' of the genotype under Hardy-Weinberg equilibrium (the product rule); see
#' \code{\link{match_probability}} for per-locus values, the coancestry
#' correction and relatives.
#'
#' @param individual A \code{data.frame} with a single row for an individual
#'  with one or more \code{locus} objects.
#' @param frequencies A \code{data.frame} of allele frequencies from
#'  \code{frequencies()} estimated among strata (with a \code{Stratum} column).
#' @param F The inbreeding coefficient (default = 0).
#' @param min_freq The frequency given to an allele that a stratum lacks
#'  (default = 0, which excludes that stratum).
#' @param verbose Print the per-locus probabilities and keep excluded strata
#'  in the result (default = FALSE).
#' @return A \code{data.frame} with one row per stratum, most probable first:
#'  \describe{
#'    \item{Stratum}{The stratum.}
#'    \item{Probability}{The multilocus genotype probability.}
#'    \item{LogLik}{Its natural logarithm.}
#'    \item{Posterior}{The posterior probability of coming from the stratum.}
#'  }
#'  Strata with probability zero are dropped unless \code{verbose = TRUE}.
#' @references Paetkau D, Calvert W, Stirling I, Strobeck C (1995)
#'  Microsatellite analysis of population structure in Canadian polar bears.
#'  Molecular Ecology 4: 347-354.
#' @seealso \code{\link{assignment_test}}, \code{\link{exclusion_test}},
#'  \code{\link{match_probability}}
#' @export
#' @author Rodney J. Dyer \email{rjdyer@@vcu.edu}
#' @examples
#' data( arapat )
#' beetle <- arapat[arapat$ID == "101_4A", ]
#' freqs <- frequencies( arapat, stratum = "Cluster" )
#' multilocus_assignment( beetle, freqs )
#'
#' # Keep strata that lack one of the individual's alleles
#' freqs <- frequencies( arapat, stratum = "Population" )
#' head( multilocus_assignment( beetle, freqs, min_freq = 0.01 ) )
multilocus_assignment <- function( individual,
                                   frequencies,
                                   F = 0,
                                   min_freq = 0,
                                   verbose = FALSE ) {

  if( !is( individual, "data.frame" ) ||
      length( column_class( individual, "locus" ) ) < 1 )
    stop( "You must pass a data frame of individuals with locus columns to this function" )
  if( nrow( individual ) > 1 ) {
    warning( "Only the first individual will be used." )
    individual <- individual[1, , drop = FALSE]
  }
  if( !is( frequencies, "data.frame" ) ||
      !all( c( "Stratum", "Locus", "Allele", "Frequency" ) %in% names( frequencies ) ) )
    stop( "You must pass a data.frame from frequencies() estimated among strata" )
  .check_assignment_args( F, min_freq )

  loci <- column_class( individual, "locus" )
  if( !setequal( loci, unique( frequencies$Locus ) ) )
    stop( "Using a subset of loci, individuals and frequencies are out of sync." )

  pops <- sort( unique( as.character( frequencies$Stratum ) ) )
  ll <- stats::setNames( rep( 0, length( pops ) ), pops )
  has_missing <- FALSE

  for( l in loci ) {
    geno <- .diploid_alleles( individual[[l]], l )[1, ]
    if( is.na( geno[1] ) ) {
      has_missing <- TRUE
      next
    }
    f <- .frequency_matrix( frequencies[frequencies$Locus == l, ], pops )
    locus_ll <- .locus_loglik( geno, f, F, min_freq )
    ll <- ll + locus_ll

    if( verbose ) {
      for( pop in pops[locus_ll == -Inf] )
        message( "Excluded from ", pop, " at locus ", l )
      message( "Locus: ", l, " ",
               paste( pops, signif( exp( locus_ll ), 4 ), collapse = ", " ) )
    }
  }

  ret <- data.frame( Stratum = pops,
                     Probability = exp( unname( ll ) ),
                     LogLik = unname( ll ),
                     Posterior = .posterior( ll ),
                     stringsAsFactors = FALSE )
  ret <- ret[order( -ret$LogLik ), ]

  if( has_missing )
    warning( "This individual has missing genotypes, cannot compare assignment probability ",
             "to individuals who do not have missing data." )

  if( !verbose )
    ret <- ret[ret$LogLik > -Inf, ]

  ret
}


#' Internal: strata x alleles frequency matrix for one locus
#'
#' @param sub The rows of a \code{frequencies()} table for one locus.
#' @param pops The strata, in the order wanted for the rows.
#' @noRd
.frequency_matrix <- function( sub, pops ) {
  al <- sort( unique( as.character( sub$Allele ) ) )
  f <- matrix( 0,
               nrow = length( pops ),
               ncol = length( al ),
               dimnames = list( pops, al ) )
  f[cbind( as.character( sub$Stratum ), as.character( sub$Allele ) )] <- sub$Frequency
  f
}
