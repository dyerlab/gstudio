#' Test for Hardy-Weinberg Equilibrium
#'
#' Tests observed genotype counts against Hardy-Weinberg expectations.  Two
#'  methods are available and \emph{you} choose which one to use:
#'  \describe{
#'    \item{\code{"chisq"}}{(default) A chi-square goodness-of-fit test, in the
#'      style of \code{\link[stats]{chisq.test}}.  When any expected genotype
#'      count is below five, a continuity correction of 0.5 is applied and the
#'      method says so.}
#'    \item{\code{"exact"}}{An exact test conditional on the observed allele
#'      counts.  For loci with two alleles the p-value is computed exactly
#'      (Wigginton et al. 2005).  For loci with three or more alleles it is
#'      estimated from \code{B} random permutations of the observed alleles
#'      (Guo & Thompson 1992), so call \code{set.seed()} first if you need the
#'      result to be reproducible.}
#'  }
#'
#' @section Which method should I use?:
#'  The chi-square test is an approximation that only holds when every
#'  expected genotype count is reasonably large (a common rule is five or
#'  more).  Rare alleles produce genotypes with tiny expected counts, and a
#'  single observed copy of such a genotype can push the chi-square statistic
#'  to an enormous value and the p-value to essentially zero, even though the
#'  locus is in equilibrium.  When any expected count is below five,
#'  \code{hwe.test()} warns you, names the affected loci, and suggests
#'  re-running with \code{method = "exact"}.  The exact test is valid at any
#'  sample size and with any allele frequencies; the chi-square test is faster
#'  and is fine for large samples of common alleles.
#'
#' @param x A \code{locus} vector, or a \code{data.frame} with one or more
#'  \code{locus} columns.
#' @param stratum Optional name of a column of \code{x} holding strata; each
#'  locus is then tested within each stratum.  If not given, it is taken from
#'  \code{dplyr::group_by()} when \code{x} is grouped.
#' @param loci The loci to test (default \code{NULL} uses all).
#' @param method Either \code{"chisq"} (default) or \code{"exact"}.  See
#'  \emph{Which method should I use?} below.
#' @param B Number of random permutations used by \code{method = "exact"} for
#'  loci with three or more alleles (default 10000).  Ignored otherwise.
#' @param suppress_warnings Silence the small-sample warnings (fewer than 50
#'  genotypes, or expected counts below 5), e.g. when testing simulated data.
#' @return For a single test (one locus, no stratum), an object of class
#'  \code{"htest"} that prints like \code{chisq.test()} and works with
#'  \code{broom::tidy()}, with components \code{statistic} (\code{X-squared};
#'  absent for the exact test), \code{parameter} (\code{df}; absent for the
#'  exact test), \code{p.value}, \code{method}, \code{data.name}, and the
#'  genotype \code{observed} and \code{expected} counts.  For several tests, a
#'  \code{data.frame} with one row per test: \code{Stratum} (if given),
#'  \code{Locus}, \code{statistic}, \code{df}, \code{p.value} and
#'  \code{method} (\code{statistic} and \code{df} are \code{NA} for exact
#'  tests).
#' @references
#'  Guo SW, Thompson EA (1992) Performing the exact test of Hardy-Weinberg
#'  proportion for multiple alleles. \emph{Biometrics} 48: 361-372.
#'
#'  Wigginton JE, Cutler DJ, Abecasis GR (2005) A note on exact tests of
#'  Hardy-Weinberg equilibrium. \emph{American Journal of Human Genetics}
#'  76: 887-893.
#' @seealso \code{\link{genotype_frequencies}}
#' @export
#' @author Rodney J. Dyer \email{rjdyer@@vcu.edu}
#' @examples
#'  data(arapat)
#'  hwe.test( arapat$LTRS )
#'  sonora <- arapat[ arapat$Species=="Mainland",]
#'  hwe.test( sonora )
#'  hwe.test( arapat, stratum="Species", loci="LTRS", suppress_warnings=TRUE )
#'
#'  # A locus in equilibrium that carries one rare allele: the chi-square
#'  # test warns that its approximation is unreliable here ...
#'  x <- locus( c( rep("A:A", 81), rep("A:B", 18), "B:B", "A:C" ),
#'              type = "separated" )
#'  hwe.test( x )
#'  # ... so re-run it with the exact test, as the warning suggests
#'  set.seed(1)
#'  hwe.test( x, method = "exact", B = 2000 )
hwe.test <- function( x, stratum=NULL, loci=NULL, method=c("chisq", "exact"),
                      B=10000, suppress_warnings=FALSE ){

  dname <- deparse1(substitute(x))
  method <- match.arg( method )
  if( method == "exact" && ( !is.numeric(B) || length(B) != 1 || B < 1 ) )
    stop("B must be a single positive number of permutations.")

  if( is(x,"locus") ) {
    x <- data.frame( Locus=x )
    names(x) <- dname
  }
  if( !is(x,"data.frame") )
    stop("hwe.test() takes a locus vector or a data.frame with locus columns.")

  stratum <- .detect_stratum(x, stratum, default = NULL, explicit = !missing(stratum))
  x <- .plain_df(x)

  all_loci <- column_class( x, "locus" )
  if( length(all_loci) < 1 )
    stop("hwe.test() needs a data.frame with at least one locus column.")
  if( is.null(loci) )
    loci <- all_loci
  if( !all(loci %in% all_loci) )
    stop("You are asking for loci not present in the data passed to hwe.test().")

  # A single test: return the htest itself
  if( is.null(stratum) && length(loci) == 1 ) {
    res <- .hwe_one( x[[loci]], method=method, B=B )
    res$data.name <- if( identical(loci, dname) ) dname else paste0(dname, "$", loci)
    if( !suppress_warnings )
      .hwe_warn( res$data.name, res$n < 50, res$small_expected, method, dname )
    res$n <- res$small_expected <- NULL
    return( res )
  }

  if( !is.null(stratum) ) {
    if( !(stratum %in% names(x)) )
      stop("Requested stratum is NOT in the data you passed to hwe.test().")
    pops <- partition( x, stratum=stratum )
  } else {
    pops <- list( x )
  }

  rows <- list()
  labels <- few <- small <- c()
  for( pop in seq_along(pops) ) {
    for( locus in loci ) {
      label <- if( is.null(stratum) ) locus else paste(locus, "in", names(pops)[pop])
      r <- .hwe_one( pops[[pop]][[locus]], method=method, B=B )
      labels <- c( labels, label )
      few <- c( few, r$n < 50 )
      small <- c( small, r$small_expected )
      row <- data.frame( Locus=locus,
                         statistic=if( is.null(r$statistic) ) NA_real_ else unname(r$statistic),
                         df=if( is.null(r$parameter) ) NA_real_ else unname(r$parameter),
                         p.value=r$p.value,
                         method=r$method, stringsAsFactors=FALSE )
      if( !is.null(stratum) )
        row <- cbind( Stratum=names(pops)[pop], row, stringsAsFactors=FALSE )
      rows[[length(rows) + 1]] <- row
    }
  }
  if( !suppress_warnings )
    .hwe_warn( labels, few, small, method, dname )

  ret <- do.call( rbind, rows )
  rownames(ret) <- NULL
  return( ret )
}


# One warning per call, naming the tests that are affected and, for the
# chi-square test with small expectations, telling the user how to re-run it.
.hwe_warn <- function( labels, few, small, method, dname ) {
  msgs <- c()
  if( any(few) )
    msgs <- c( msgs, paste0( "Fewer than 50 genotypes for: ",
                             paste( labels[few], collapse=", " ), "." ) )
  if( method == "chisq" && any(small) ) {
    msgs <- c( msgs, paste0(
      "Expected genotype counts below 5 for: ", paste( labels[small], collapse=", " ), ".\n",
      "  The chi-square approximation is unreliable here: rare alleles can give\n",
      "  spuriously tiny p-values for loci that are in equilibrium.\n",
      "  >>> Re-run with the exact test:  hwe.test(", dname, ", method = \"exact\")" ) )
  }
  if( length(msgs) )
    warning( paste( msgs, collapse="\n" ), call.=FALSE )
  invisible( NULL )
}


# HWE test of one locus vector, returned as an htest with two extra
# components (n, small_expected) used for warnings and removed by the caller.
.hwe_one <- function( x, method="chisq", B=10000 ) {
  data <- genotype_frequencies( x, suppress_warnings=TRUE )
  ell <- length( unique( unlist( strsplit( data$Genotype, ":", fixed=TRUE ) ) ) )
  small_expected <- any( data$Expected < 5 )

  res <- if( method == "exact" ) .hwe_exact( data, ell, B ) else .hwe_chisq( data, ell, small_expected )
  res$observed <- stats::setNames( data$Observed, data$Genotype )
  res$expected <- stats::setNames( data$Expected, data$Genotype )
  res$n <- sum( data$Observed )
  res$small_expected <- small_expected
  class(res) <- "htest"
  return( res )
}


# Chi-square goodness of fit, with a Yates-style correction when any
# expected count is below 5.
.hwe_chisq <- function( data, ell, small_expected ) {
  correction <- if( small_expected ) 0.5 else 0

  # Shrink each deviation by 0.5 but never below zero.  Without the clamp,
  # cells with tiny expectations (rare-allele homozygotes) would contribute
  # ~0.25/E and swamp the statistic.
  dev <- pmax( abs(data$Observed - data$Expected) - correction, 0 )
  chi <- sum( dev^2 / data$Expected )
  df <- ell * (ell - 1) / 2

  list( statistic = c( "X-squared" = chi ),
        parameter = c( df = df ),
        p.value   = stats::pchisq( chi, df=df, lower.tail=FALSE ),
        method    = paste0( "Chi-square test for Hardy-Weinberg equilibrium",
                            if( correction > 0 ) " with continuity correction" else "" ) )
}


# Exact test conditional on allele counts: closed form for two alleles,
# Monte Carlo permutation of alleles for three or more.
.hwe_exact <- function( data, ell, B ) {
  base <- "Exact test for Hardy-Weinberg equilibrium"
  if( ell < 2 )
    return( list( p.value=1, method=paste0( base, " (monomorphic locus)" ) ) )

  geno <- strsplit( data$Genotype, ":", fixed=TRUE )
  a1 <- rep( vapply( geno, `[`, "", 1 ), data$Observed )
  a2 <- rep( vapply( geno, `[`, "", 2 ), data$Observed )

  if( ell == 2 ) {
    p <- .hwe_exact_biallelic( n_het = sum( a1 != a2 ),
                               n_rare = min( table( c(a1, a2) ) ),
                               n = length(a1) )
    return( list( p.value=p, method=base ) )
  }

  # Three or more alleles: permute the 2n allele copies, pair them into
  # genotypes and compare the (log) probability of each permuted table with
  # that of the observed one.  Terms constant given allele counts cancel.
  K <- ell
  codes <- match( c(a1, a2), sort( unique( c(a1, a2) ) ) )
  n <- length(a1)
  logp <- function( g1, g2 ) {
    lo <- pmin(g1, g2); hi <- pmax(g1, g2)
    sum( lo != hi ) * log(2) - sum( lfactorial( tabulate( (lo - 1) * K + hi, K * K ) ) )
  }
  obs <- logp( codes[1:n], codes[(n + 1):(2 * n)] )
  B <- as.integer(B)
  perm <- vapply( seq_len(B), function(i) {
    s <- sample( codes )
    logp( s[1:n], s[(n + 1):(2 * n)] )
  }, numeric(1) )
  p <- ( sum( perm <= obs + 1e-7 ) + 1 ) / ( B + 1 )
  list( p.value=p, method=paste0( base, " (Monte Carlo p-value, ", B, " permutations)" ) )
}


# Wigginton et al. (2005) exact HWE p-value for a biallelic locus: sum the
# probabilities of all heterozygote counts no more likely than the observed.
.hwe_exact_biallelic <- function( n_het, n_rare, n ) {
  n_common <- 2 * n - n_rare
  h <- seq( n_rare %% 2, n_rare, by=2 )
  logP <- lfactorial(n) + lfactorial(n_rare) + lfactorial(n_common) - lfactorial(2 * n) +
          h * log(2) - lfactorial( (n_rare - h) / 2 ) - lfactorial(h) - lfactorial( (n_common - h) / 2 )
  P <- exp( logP )
  min( 1, sum( P[ P <= P[ h == n_het ] * (1 + 1e-7) ] ) )
}
