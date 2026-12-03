#' Assign individuals to their most likely stratum
#'
#' The assignment test of Paetkau et al. (1995).  Each individual is assigned
#' to the stratum in which its multilocus genotype is most probable, as in
#' \code{\link{multilocus_assignment}}, so that comparing \code{Assigned} with
#' \code{Stratum} measures how accurately the loci place individuals.
#'
#' By default each individual is tested by leaving it out: its own alleles are
#' removed from its stratum's allele frequencies before it is assigned.
#' Otherwise its genotype pulls those frequencies towards itself, and accuracy
#' is overstated, badly so for small samples.  With \code{leave_one_out = TRUE}
#' a stratum with a single individual cannot attract that individual, since
#' no other genotypes remain to estimate its frequencies.
#'
#' Because leaving an individual out can remove the only copy of an allele from
#' its own stratum, \code{min_freq} gives absent alleles a small frequency
#' rather than zero.  Loci at which an individual is not genotyped are skipped
#' for every stratum.
#'
#' @param x A \code{data.frame} with locus columns and a stratum column.  If
#'  \code{x} is grouped with \code{dplyr::group_by()} and \code{stratum} is not
#'  given, the grouping column is used.
#' @param stratum The name of the column holding each individual's stratum
#'  (default = "Population").
#' @param F The inbreeding coefficient used for the genotype probabilities
#'  (default = 0).
#' @param min_freq The frequency given to an allele that a stratum lacks
#'  (default = 0.01).
#' @param leave_one_out Remove each individual from its own stratum's allele
#'  frequencies before assigning it (default = TRUE).
#' @return A \code{data.frame} with one row per individual, in the order of
#'  \code{x}:
#'  \describe{
#'    \item{Stratum}{The stratum the individual was sampled from.}
#'    \item{Assigned}{The stratum in which its genotype is most probable.}
#'    \item{Posterior}{The posterior probability of the assigned stratum,
#'      with equal priors.}
#'  }
#'  \code{Assigned} and \code{Posterior} are \code{NA} for an individual with
#'  no genotypes.
#' @references Paetkau D, Calvert W, Stirling I, Strobeck C (1995)
#'  Microsatellite analysis of population structure in Canadian polar bears.
#'  Molecular Ecology 4: 347-354.
#' @seealso \code{\link{multilocus_assignment}}, \code{\link{exclusion_test}}
#' @export
#' @author Rodney J. Dyer \email{rjdyer@@vcu.edu}
#' @examples
#' data( arapat )
#' res <- assignment_test( arapat, stratum = "Cluster" )
#' table( res$Stratum, res$Assigned )
#' mean( res$Stratum == res$Assigned )
#'
#' # Testing individuals against their own genotypes overstates accuracy
#' mainland <- droplevels( arapat[arapat$Species == "Mainland", ] )
#' loo <- assignment_test( mainland )
#' naive <- assignment_test( mainland, leave_one_out = FALSE )
#' c( LOO = mean( loo$Stratum == loo$Assigned ),
#'    Naive = mean( naive$Stratum == naive$Assigned ) )
assignment_test <- function( x,
                             stratum = "Population",
                             F = 0,
                             min_freq = 0.01,
                             leave_one_out = TRUE ) {
  stratum <- .detect_stratum( x,
                              stratum,
                              default = "Population",
                              explicit = !missing( stratum ) )
  x <- .plain_df( x )
  .check_assignment_args( F, min_freq )
  d <- .assignment_data( x, stratum )

  ret <- data.frame( Stratum = d$strata,
                     Assigned = NA_character_,
                     Posterior = NA_real_,
                     stringsAsFactors = FALSE )
  for( i in seq_len( nrow( x ) ) ) {
    ll <- .individual_loglik( d, i, F, min_freq, leave_one_out )
    post <- .posterior( ll )
    if( attr( ll, "loci" ) == 0 || all( is.na( post ) ) )
      next
    k <- which.max( ll )
    ret$Assigned[i] <- d$pops[k]
    ret$Posterior[i] <- post[k]
  }
  ret
}
