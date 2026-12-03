#' Test whether individuals belong to the stratum they were sampled in
#'
#' An exclusion test (Cornuet et al. 1999) for detecting likely migrants.  For
#' each individual, the null hypothesis is that it is a resident of its own
#' stratum: a genotype drawn from that stratum's allele frequencies.  Its
#' log-likelihood in its stratum is compared with those of \code{nsim}
#' genotypes simulated from the same frequencies (in Hardy-Weinberg
#' proportions, or with inbreeding \code{F}), using only the loci at which the
#' individual is genotyped.  The p-value is the proportion of simulated
#' residents with a log-likelihood as low as or lower than the individual's,
#' counting the individual as one of them: \eqn{(b + 1) / (nsim + 1)}.
#'
#' A small p-value says only that the genotype is unusual for its stratum.
#' The individual may be a migrant from another sampled stratum, a migrant
#' from one that was not sampled, the offspring of a migrant, or an unusual
#' resident; \code{\link{assignment_test}} shows where it is most probable.
#' With many individuals, some are expected to fall below any threshold by
#' chance (about one in a hundred at 0.01).
#'
#' By default each individual is left out of its own stratum's frequencies,
#' for the reasons given in \code{\link{assignment_test}}; an allele it alone
#' carries is then given the frequency \code{min_freq}.
#'
#' @param x A \code{data.frame} with locus columns and a stratum column.  If
#'  \code{x} is grouped with \code{dplyr::group_by()} and \code{stratum} is not
#'  given, the grouping column is used.
#' @param stratum The name of the column holding each individual's stratum
#'  (default = "Population").
#' @param nsim The number of resident genotypes to simulate for each
#'  individual (default = 999).
#' @param F The inbreeding coefficient used for the genotype probabilities and
#'  the simulated genotypes (default = 0).
#' @param min_freq The frequency given to an allele that the stratum lacks
#'  (default = 0.01).
#' @param leave_one_out Remove each individual from its own stratum's allele
#'  frequencies before testing it (default = TRUE).
#' @return A \code{data.frame} with one row per individual, in the order of
#'  \code{x}:
#'  \describe{
#'    \item{Stratum}{The stratum the individual was sampled from.}
#'    \item{LogLik}{The log-likelihood of its genotype in that stratum.}
#'    \item{p.value}{The proportion of simulated residents at least as
#'      unlikely.}
#'  }
#'  \code{LogLik} and \code{p.value} are \code{NA} for an individual with no
#'  genotypes, or none at loci where its stratum has other genotypes.
#' @references Cornuet J-M, Piry S, Luikart G, Estoup A, Solignac M (1999)
#'  New methods employing multilocus genotypes to select or exclude
#'  populations as origins of individuals.  Genetics 153: 1989-2000.
#' @seealso \code{\link{assignment_test}}, \code{\link{multilocus_assignment}}
#' @export
#' @author Rodney J. Dyer \email{rjdyer@@vcu.edu}
#' @examples
#' data( arapat )
#' set.seed( 1234 )
#' res <- cbind( ID = arapat$ID, exclusion_test( arapat, stratum = "Cluster" ) )
#' res[res$p.value < 0.01, ]
#' sum( res$p.value < 0.01 )   # about 3.6 expected by chance
exclusion_test <- function( x,
                            stratum = "Population",
                            nsim = 999,
                            F = 0,
                            min_freq = 0.01,
                            leave_one_out = TRUE ) {
  stratum <- .detect_stratum( x,
                              stratum,
                              default = "Population",
                              explicit = !missing( stratum ) )
  x <- .plain_df( x )
  .check_assignment_args( F, min_freq )
  if( !is.numeric( nsim ) || length( nsim ) != 1 || is.na( nsim ) || nsim < 1 )
    stop( "nsim must be a positive number of simulated genotypes" )
  nsim <- as.integer( nsim )
  d <- .assignment_data( x, stratum )

  ret <- data.frame( Stratum = d$strata,
                     LogLik = NA_real_,
                     p.value = NA_real_,
                     stringsAsFactors = FALSE )
  for( i in seq_len( nrow( x ) ) ) {
    s <- d$strata[i]
    obs <- 0
    null <- rep( 0, nsim )
    n_loci <- 0
    for( l in d$loci ) {
      a <- d$geno[[l]][i, ]
      if( is.na( a[1] ) )
        next
      cnt <- d$counts[[l]][s, ]
      if( leave_one_out ) {
        cnt[a[1]] <- cnt[a[1]] - 1
        cnt[a[2]] <- cnt[a[2]] - 1
      }
      if( sum( cnt ) == 0 )
        next
      f <- cnt / sum( cnt )
      fm <- matrix( f, nrow = 1, dimnames = list( s, names( f ) ) )
      obs <- obs + .locus_loglik( a, fm, F, min_freq )
      null <- null + .simulate_locus_loglik( f, nsim, F )
      n_loci <- n_loci + 1
    }
    if( n_loci == 0 )
      next
    ret$LogLik[i] <- obs
    ret$p.value[i] <- ( sum( null <= obs ) + 1 ) / ( nsim + 1 )
  }
  ret
}
