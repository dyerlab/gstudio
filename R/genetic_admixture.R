#' Estimate individual admixture proportions
#'
#' Fits the admixture model of Pritchard, Stephens and Donnelly (2000): each
#' individual draws a fraction \eqn{q_{ik}} of its genome from each of
#' \code{K} ancestral clusters, and each allele copy it carries is drawn from
#' the allele frequencies of the cluster it came from.  The probability that
#' a copy of allele \eqn{a} at locus \eqn{l} in individual \eqn{i} is seen is
#' therefore \eqn{\sum_k q_{ik} p_{kla}}, and loci are assumed to be unlinked
#' and in Hardy-Weinberg equilibrium within clusters.  Loci may have any
#' number of alleles.
#'
#' This is a quick, transparent version of the model for teaching and for a
#' first look at a data set.  It omits the options of STRUCTURE itself
#' (correlated allele frequencies, sampling-location priors, the linkage
#' model) and does not choose \code{K}; for those, export the data with
#' \code{write_population(mode = "structure")} and run STRUCTURE.
#'
#' @section Modes:
#' \describe{
#'  \item{EM}{Maximum likelihood by expectation-maximization, as in FRAPPE
#'   (Tang et al. 2005).  Each iteration splits every allele copy among the
#'   clusters in proportion to \eqn{q_{ik} p_{kla}}, then re-estimates
#'   \eqn{q} and \eqn{p} from those expected counts.  The EM finds a local
#'   maximum, so it is run from \code{nstart} random starting points and the
#'   run with the highest log-likelihood is kept.}
#'  \item{Gibbs}{The Bayesian sampler used by STRUCTURE.  Each iteration
#'   assigns every allele copy to a cluster at random, then draws each
#'   individual's \eqn{q} from a Dirichlet(\eqn{\alpha + m_{ik}}) and each
#'   cluster's allele frequencies from a Dirichlet(\eqn{\lambda + n_{kla}}),
#'   where \eqn{m} and \eqn{n} count the copies assigned.  \eqn{\alpha} is
#'   updated by a Metropolis step (uniform prior on 0-10) unless
#'   \code{update_alpha = FALSE}.  Estimates are posterior means over the
#'   \code{iter} iterations kept after \code{burnin}.}
#' }
#'
#' @section Labels:
#' Cluster numbers are arbitrary: two runs can find the same clusters in a
#' different order ("label switching").  To make results easier to compare,
#' clusters are numbered by decreasing mean membership, so \code{Cluster_1}
#' is the cluster holding the most ancestry overall.
#'
#' @param x A \code{data.frame} with at least one \code{locus} column.
#' @param K The number of ancestral clusters (default = 2).
#' @param mode Either \code{"EM"} (default) or \code{"Gibbs"}; see
#'  \emph{Modes}.
#' @param stratum An optional column of \code{x} to carry into the result
#'  (for example "Population"), so that individuals can be sorted or
#'  plotted by where they were sampled.  If \code{x} is grouped with
#'  \code{dplyr::group_by()} and \code{stratum} is not given, the grouping
#'  column is used.
#' @param nstart For \code{"EM"}, the number of random starting points
#'  (default = 10).
#' @param max_iter For \code{"EM"}, the most iterations per start
#'  (default = 1000).
#' @param tol For \code{"EM"}, iteration stops when the log-likelihood
#'  improves by less than this (default = 1e-6).
#' @param burnin For \code{"Gibbs"}, iterations discarded before estimates
#'  are taken (default = 1000).
#' @param iter For \code{"Gibbs"}, iterations kept after the burn-in
#'  (default = 2000).
#' @param alpha For \code{"Gibbs"}, the Dirichlet parameter of the
#'  ancestry proportions, or its starting value when \code{update_alpha} is
#'  \code{TRUE} (default = 1).  Small values favour individuals with
#'  ancestry from one cluster.
#' @param lambda For \code{"Gibbs"}, the Dirichlet parameter of the
#'  allele frequencies (default = 1).
#' @param update_alpha For \code{"Gibbs"}, estimate \eqn{\alpha} from the
#'  data (default = TRUE).
#' @return A \code{data.frame} with one row per individual, in the order of
#'  \code{x}: the \code{stratum} column when one is given (named
#'  \code{Stratum}), then \code{Cluster_1} ... \code{Cluster_K}, the
#'  estimated ancestry proportions, which sum to 1.  An individual with no
#'  genotypes has \code{NA} proportions.  Attributes:
#'  \describe{
#'   \item{loglik}{The log-likelihood of the estimates (for \code{"Gibbs"},
#'    at the posterior means).}
#'   \item{frequencies}{A \code{data.frame} of the cluster allele
#'    frequencies, with columns \code{Cluster}, \code{Locus},
#'    \code{Allele} and \code{Frequency}.}
#'   \item{mode, K}{The arguments used.}
#'   \item{iterations}{For \code{"EM"}, the iterations taken by the best
#'    start.}
#'   \item{starts}{For \code{"EM"}, the final log-likelihood of every start;
#'    starts that disagree show the EM stopping at different local maxima.}
#'   \item{sd}{For \code{"Gibbs"}, a matrix of the posterior standard
#'    deviations of the proportions.}
#'   \item{alpha}{For \code{"Gibbs"}, the posterior mean of \eqn{\alpha}.}
#'   \item{lnPD}{For \code{"Gibbs"}, the estimate of \eqn{\ln P(D|K)} of
#'    Pritchard et al. (2000), the mean of the log-likelihood over the kept
#'    iterations minus half its variance.  Used to compare values of \code{K}; it is an
#'    approximation, as in STRUCTURE.}
#'   \item{trace}{For \code{"Gibbs"}, the log-likelihood at every
#'    iteration, burn-in included, for checking convergence.}
#'  }
#' @references Pritchard JK, Stephens M, Donnelly P (2000) Inference of
#'  population structure using multilocus genotype data.  Genetics 155:
#'  945-959.
#'
#'  Tang H, Peng J, Wang P, Risch NJ (2005) Estimation of individual
#'  admixture: analytical and study design considerations.  Genetic
#'  Epidemiology 28: 289-301.
#' @seealso \code{\link{write_population}} to export data for STRUCTURE;
#'  \code{\link{assignment_test}}
#' @export
#' @author Rodney J. Dyer \email{rjdyer@@vcu.edu}
#' @examples
#' data( arapat )
#' fit <- genetic_admixture( arapat, K = 3, stratum = "Species" )
#' head( fit )
#' attr( fit, "loglik" )
#'
#' # Mean ancestry of each species
#' aggregate( . ~ Stratum, data = fit, FUN = mean )
#'
#' \donttest{
#' # The Bayesian sampler STRUCTURE uses, with lnP(D|K) for choosing K
#' gibbs <- genetic_admixture( arapat,
#'                             K = 3,
#'                             mode = "Gibbs",
#'                             burnin = 500,
#'                             iter = 1000 )
#' attr( gibbs, "lnPD" )
#' }
genetic_admixture <- function( x,
                               K = 2,
                               mode = c( "EM", "Gibbs" ),
                               stratum = NULL,
                               nstart = 10,
                               max_iter = 1000,
                               tol = 1e-6,
                               burnin = 1000,
                               iter = 2000,
                               alpha = 1,
                               lambda = 1,
                               update_alpha = TRUE ) {
  mode <- match.arg( mode )
  stratum <- .detect_stratum( x,
                              stratum,
                              default = NULL,
                              explicit = !missing( stratum ) )
  x <- .plain_df( x )
  if( !is.numeric( K ) || length( K ) != 1 || K < 1 || K != round( K ) )
    stop( "K must be a single positive whole number." )
  if( !is.null( stratum ) && !( stratum %in% names( x ) ) )
    stop( "Stratum column '", stratum, "' is not in the data." )

  d <- .admixture_counts( x )
  if( mode == "EM" )
    fit <- .admixture_em( d, K, nstart, max_iter, tol )
  else
    fit <- .admixture_gibbs( d, K, burnin, iter, alpha, lambda, update_alpha )

  # Number clusters by decreasing mean membership
  ord <- order( colMeans( fit$Q, na.rm = TRUE ), decreasing = TRUE )
  Q <- fit$Q[, ord, drop = FALSE]
  P <- fit$P[ord, , drop = FALSE]
  colnames( Q ) <- paste( "Cluster", seq_len( K ), sep = "_" )
  Q[d$empty, ] <- NA

  ret <- as.data.frame( Q )
  if( !is.null( stratum ) )
    ret <- data.frame( Stratum = x[[stratum]], ret )

  attr( ret, "loglik" ) <- .admixture_loglik( d, fit$Q, fit$P )
  attr( ret, "frequencies" ) <- data.frame(
    Cluster = rep( seq_len( K ), times = ncol( P ) ),
    Locus = rep( d$locus, each = K ),
    Allele = rep( d$allele, each = K ),
    Frequency = as.vector( P ),
    stringsAsFactors = FALSE )
  attr( ret, "mode" ) <- mode
  attr( ret, "K" ) <- K
  if( mode == "EM" ) {
    attr( ret, "iterations" ) <- fit$iterations
    attr( ret, "starts" ) <- fit$starts
  } else {
    sd <- fit$sd[, ord, drop = FALSE]
    colnames( sd ) <- colnames( Q )
    sd[d$empty, ] <- NA
    attr( ret, "sd" ) <- sd
    attr( ret, "alpha" ) <- fit$alpha
    attr( ret, "lnPD" ) <- fit$lnPD
    attr( ret, "trace" ) <- fit$trace
  }
  ret
}


# Allele-copy counts: an N x A matrix over every allele of every locus,
# with the locus each column belongs to.  Missing genotypes count zero.
.admixture_counts <- function( x ) {
  loci <- column_class( x, "locus" )
  if( !length( loci ) )
    stop( "The data have no locus columns." )
  blocks <- list()
  locus <- allele <- character( 0 )
  for( loc in loci ) {
    a <- alleles( x[[loc]] )
    if( is.null( dim( a ) ) )
      a <- matrix( a, ncol = 1 )
    a[is.na( x[[loc]] ), ] <- NA
    lv <- sort( unique( as.vector( a[!is.na( a ) & a != ""] ) ) )
    if( !length( lv ) )
      next
    m <- matrix( 0, nrow = nrow( x ), ncol = length( lv ) )
    for( j in seq_len( ncol( a ) ) ) {
      idx <- match( a[, j], lv )
      ok <- !is.na( idx )
      m[cbind( which( ok ), idx[ok] )] <- m[cbind( which( ok ), idx[ok] )] + 1
    }
    blocks[[loc]] <- m
    locus <- c( locus, rep( loc, length( lv ) ) )
    allele <- c( allele, lv )
  }
  if( !length( blocks ) )
    stop( "The data have no genotypes." )
  n <- do.call( cbind, blocks )
  list( n = n,
        locus = locus,
        allele = allele,
        block = match( locus, unique( locus ) ),
        empty = rowSums( n ) == 0 )
}


# Normalize the allele frequencies of each cluster within each locus
.admixture_normalize <- function( P, block ) {
  tot <- t( rowsum( t( P ), block ) )
  P / tot[, block, drop = FALSE]
}


.admixture_loglik <- function( d, Q, P ) {
  M <- Q %*% P
  use <- d$n > 0
  sum( d$n[use] * log( M[use] ) )
}


.admixture_random_start <- function( d, K ) {
  N <- nrow( d$n )
  Q <- matrix( stats::rexp( N * K ), N, K )
  Q <- Q / rowSums( Q )
  P <- matrix( stats::rexp( K * ncol( d$n ) ), K, ncol( d$n ) )
  list( Q = Q, P = .admixture_normalize( P, d$block ) )
}


.admixture_em <- function( d, K, nstart, max_iter, tol ) {
  n <- d$n
  copies <- pmax( rowSums( n ), 1 )
  use <- n > 0
  best <- NULL
  starts <- numeric( nstart )
  for( s in seq_len( nstart ) ) {
    st <- .admixture_random_start( d, K )
    Q <- st$Q
    P <- st$P
    ll_old <- -Inf
    for( it in seq_len( max_iter ) ) {
      # E step: the share of each allele copy from each cluster is
      # q_ik p_kla / M_ia, so its expected counts are, for Q,
      # q_ik * sum_a W_ia p_kla and, for P, p_kla * sum_i q_ik W_ia
      M <- Q %*% P
      W <- ifelse( use, n / M, 0 )
      Qn <- Q * ( W %*% t( P ) ) / copies
      Pn <- P * ( t( Q ) %*% W )
      Q <- Qn
      P <- .admixture_normalize( Pn + 1e-12, d$block )
      ll <- .admixture_loglik( d, Q, P )
      if( abs( ll - ll_old ) < tol )
        break
      ll_old <- ll
    }
    starts[s] <- ll
    if( is.null( best ) || ll > best$loglik )
      best <- list( Q = Q, P = P, loglik = ll, iterations = it )
  }
  best$starts <- starts
  best
}


.rdirichlet_rows <- function( a ) {
  g <- matrix( stats::rgamma( length( a ), shape = a ), nrow( a ), ncol( a ) )
  g <- pmax( g, .Machine$double.xmin )
  g / rowSums( g )
}


.admixture_gibbs <- function( d, K, burnin, iter, alpha, lambda,
                              update_alpha ) {
  n <- d$n
  N <- nrow( n )
  A <- ncol( n )
  # One entry per allele copy: its individual and allele column
  cells <- which( n > 0, arr.ind = TRUE )
  reps <- n[cells]
  ind <- rep( cells[, 1], reps )
  col <- rep( cells[, 2], reps )
  ncopy <- length( ind )

  st <- .admixture_random_start( d, K )
  Q <- st$Q
  P <- st$P
  total <- burnin + iter
  trace <- numeric( total )
  Qsum <- Qsq <- matrix( 0, N, K )
  Psum <- matrix( 0, K, A )
  asum <- 0

  for( t in seq_len( total ) ) {
    # Assign every copy to a cluster with probability q_ik p_kla
    pr <- Q[ind, , drop = FALSE] * t( P[, col, drop = FALSE] )
    cum <- pr
    if( K > 1 )
      for( k in 2:K )
        cum[, k] <- cum[, k - 1] + pr[, k]
    u <- stats::runif( ncopy ) * cum[, K]
    z <- 1 + rowSums( u > cum[, -K, drop = FALSE] )

    # Draw Q and P from their Dirichlet full conditionals
    m <- matrix( tabulate( ind + N * ( z - 1 ), N * K ), N, K )
    Q <- .rdirichlet_rows( m + alpha )
    nk <- matrix( tabulate( z + K * ( col - 1 ), K * A ), K, A )
    g <- matrix( stats::rgamma( K * A, shape = nk + lambda ), K, A )
    g <- pmax( g, .Machine$double.xmin )
    P <- .admixture_normalize( g, d$block )
    Q[d$empty, ] <- 1 / K

    # Metropolis update of alpha, uniform prior on (0, 10)
    if( update_alpha && K > 1 ) {
      prop <- alpha + stats::rnorm( 1, sd = 0.025 )
      if( prop > 0 && prop < 10 ) {
        lq <- log( Q[!d$empty, , drop = FALSE] )
        ld <- function( a )
          sum( !d$empty ) * ( lgamma( K * a ) - K * lgamma( a ) ) +
            ( a - 1 ) * sum( lq )
        if( log( stats::runif( 1 ) ) < ld( prop ) - ld( alpha ) )
          alpha <- prop
      }
    }

    trace[t] <- .admixture_loglik( d, Q, P )
    if( t > burnin ) {
      Qsum <- Qsum + Q
      Qsq <- Qsq + Q^2
      Psum <- Psum + P
      asum <- asum + alpha
    }
  }
  Qm <- Qsum / iter
  kept <- trace[( burnin + 1 ):total]
  list( Q = Qm,
        P = Psum / iter,
        sd = sqrt( pmax( Qsq / iter - Qm^2, 0 ) ),
        alpha = if( K > 1 ) asum / iter else NA_real_,
        lnPD = mean( kept ) - stats::var( kept ) / 2,
        trace = trace )
}
