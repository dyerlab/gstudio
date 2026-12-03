#' Internal: diploid allele matrix for a locus vector
#'
#' @param loc A \code{locus} vector.
#' @param name The locus name, for error messages.
#' @return A character matrix with one row per individual and two columns;
#'   rows for missing genotypes are \code{NA}.
#' @noRd
.diploid_alleles <- function( loc, name ) {
  p <- ploidy( loc )
  if( any( p != 0 & p != 2 ) )
    stop( "locus ", name, " is not diploid; assignment needs diploid genotypes" )
  a <- matrix( NA_character_, nrow = length( loc ), ncol = 2 )
  ok <- p == 2
  if( any( ok ) )
    a[ok, ] <- matrix( unlist( strsplit( unclass( loc )[ok], ":" ) ),
                       ncol = 2,
                       byrow = TRUE )
  a
}


#' Internal: genotypes and per-stratum allele counts for assignment
#'
#' @param x A plain \code{data.frame} with locus columns.
#' @param stratum The name of the stratum column.
#' @return A list with \code{loci}, \code{strata} (one per individual),
#'   \code{pops} (sorted strata), \code{geno} (one allele matrix per locus)
#'   and \code{counts} (one strata x alleles count matrix per locus).
#' @noRd
.assignment_data <- function( x, stratum ) {
  if( !is.data.frame( x ) )
    stop( "x must be a data.frame with locus columns" )
  if( is.null( stratum ) || !( stratum %in% names( x ) ) )
    stop( "cannot find column '", stratum, "'; set stratum =" )
  loci <- column_class( x, "locus" )
  if( length( loci ) == 0 )
    stop( "x has no locus columns" )
  strata <- as.character( x[[stratum]] )
  if( anyNA( strata ) )
    stop( "the stratum column '", stratum, "' has missing values" )
  pops <- sort( unique( strata ) )

  geno <- lapply( loci, function( l ) .diploid_alleles( x[[l]], l ) )
  names( geno ) <- loci
  counts <- lapply( geno, function( a ) {
    keep <- !is.na( a[, 1] )
    all_a <- sort( unique( c( a[keep, ] ) ) )
    tab <- table( factor( rep( strata[keep], 2 ), levels = pops ),
                  factor( c( a[keep, 1], a[keep, 2] ), levels = all_a ) )
    matrix( as.numeric( tab ),
            nrow = length( pops ),
            dimnames = list( pops, all_a ) )
  } )

  list( loci = loci, strata = strata, pops = pops, geno = geno, counts = counts )
}


#' Internal: allele frequencies from a strata x alleles count matrix
#' @noRd
.count_freqs <- function( counts ) {
  n <- rowSums( counts )
  f <- counts / n
  f[n == 0, ] <- 0
  f
}


#' Internal: log probability of one diploid genotype in each stratum
#'
#' @param a The two alleles of the genotype.
#' @param f A strata x alleles frequency matrix (column names are alleles).
#' @param F The inbreeding coefficient.
#' @param min_freq The frequency given to an allele a stratum lacks.
#' @return The log probability of the genotype in each row of \code{f}.
#' @noRd
.locus_loglik <- function( a, f, F, min_freq ) {
  freq_of <- function( allele ) {
    v <- if( allele %in% colnames( f ) ) f[, allele] else rep( 0, nrow( f ) )
    ifelse( v > 0, v, min_freq )
  }
  p1 <- freq_of( a[1] )
  if( a[1] == a[2] )
    return( log( p1^2 * ( 1 - F ) + p1 * F ) )
  p2 <- freq_of( a[2] )
  log( 2 * p1 * p2 * ( 1 - F ) )
}


#' Internal: multilocus log-likelihood of individual i in every stratum
#'
#' @param d The list from \code{.assignment_data()}.
#' @param i The row of the individual.
#' @param leave_one_out Remove the individual's alleles from its own stratum's
#'   counts first.
#' @return A named vector of log-likelihoods, with attribute \code{loci}, the
#'   number of loci at which the individual is genotyped.
#' @noRd
.individual_loglik <- function( d, i, F, min_freq, leave_one_out ) {
  ll <- stats::setNames( rep( 0, length( d$pops ) ), d$pops )
  n_loci <- 0
  for( l in d$loci ) {
    a <- d$geno[[l]][i, ]
    if( is.na( a[1] ) )
      next
    cnt <- d$counts[[l]]
    if( leave_one_out ) {
      s <- d$strata[i]
      cnt[s, a[1]] <- cnt[s, a[1]] - 1
      cnt[s, a[2]] <- cnt[s, a[2]] - 1
    }
    ll <- ll + .locus_loglik( a, .count_freqs( cnt ), F, min_freq )
    n_loci <- n_loci + 1
  }
  attr( ll, "loci" ) <- n_loci
  ll
}


#' Internal: posterior probabilities from log-likelihoods (equal priors)
#' @noRd
.posterior <- function( ll ) {
  if( all( ll == -Inf ) )
    return( rep( NA_real_, length( ll ) ) )
  w <- exp( ll - max( ll ) )
  w / sum( w )
}


#' Internal: log-likelihoods of genotypes simulated from frequencies
#'
#' @param f A named vector of allele frequencies for one stratum and locus.
#' @param nsim The number of genotypes to simulate.
#' @return \code{nsim} log probabilities.
#' @noRd
.simulate_locus_loglik <- function( f, nsim, F ) {
  f <- f[f > 0]
  al <- names( f )
  a1 <- al[sample.int( length( al ), nsim, replace = TRUE, prob = f )]
  a2 <- al[sample.int( length( al ), nsim, replace = TRUE, prob = f )]
  if( F > 0 ) {
    ibd <- stats::runif( nsim ) < F
    a2[ibd] <- a1[ibd]
  }
  p1 <- f[a1]
  p2 <- f[a2]
  log( ifelse( a1 == a2, p1^2 * ( 1 - F ) + p1 * F, 2 * p1 * p2 * ( 1 - F ) ) )
}


#' Internal: check the F and min_freq arguments
#' @noRd
.check_assignment_args <- function( F, min_freq ) {
  if( !is.numeric( F ) || length( F ) != 1 || is.na( F ) || F < 0 || F > 1 )
    stop( "F must be a single number between 0 and 1" )
  if( !is.numeric( min_freq ) || length( min_freq ) != 1 || is.na( min_freq ) ||
      min_freq < 0 || min_freq >= 1 )
    stop( "min_freq must be a single number in [0, 1)" )
  invisible( TRUE )
}
