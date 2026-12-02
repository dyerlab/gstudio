#' Test for Hardy-Weinberg Equilibrium
#'
#' Tests observed genotype counts at diploid loci against Hardy-Weinberg
#'  expectations.  Two methods are available:
#'  \describe{
#'    \item{\code{"exact"}}{(default) An exact test conditional on the observed
#'      allele counts.  For loci with two alleles the p-value is computed exactly
#'      (Wigginton et al. 2005).  For loci with three or more alleles it is
#'      estimated from \code{B} random permutations of the observed alleles
#'      (Guo & Thompson 1992), so call \code{set.seed()} first if you need the
#'      result to be reproducible.}
#'    \item{\code{"chisq"}}{A chi-square goodness-of-fit test, in the style of
#'      \code{\link[stats]{chisq.test}}.  When any expected genotype count is
#'      below five, a continuity correction of 0.5 is applied and the method
#'      says so.}
#'  }
#'
#'  Only diploid data can be tested: \code{hwe.test()} stops if a locus holds
#'  haploid or polyploid genotypes.  Tests for other ploidies are not yet
#'  implemented.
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
#'  sample size and with any allele frequencies, which is why it is the
#'  default; the chi-square test is faster and is fine for large samples of
#'  common alleles.
#'
#' @param x A \code{locus} vector, or a \code{data.frame} with one or more
#'  \code{locus} columns.
#' @param stratum Optional name of a column of \code{x} holding strata; each
#'  locus is then tested within each stratum.  If not given, it is taken from
#'  \code{dplyr::group_by()} when \code{x} is grouped.
#' @param loci The loci to test (default \code{NULL} uses all).
#' @param method Either \code{"exact"} (default) or \code{"chisq"}.  See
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
#'
#'  A locus with no genotypes (or a stratum with none at a locus) cannot be
#'  tested.  That test returns \code{NA} for \code{statistic}, \code{df} and
#'  \code{p.value}, the remaining tests still run, and a warning names every
#'  empty test (even with \code{suppress_warnings = TRUE}).  A locus with a
#'  single allele (in that stratum) has nothing to test and also returns
#'  \code{NA}, without a warning; its \code{method} says it is monomorphic.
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
#'  set.seed(1)
#'  hwe.test( sonora, B = 2000 )
#'  hwe.test( arapat, stratum="Species", loci="LTRS", suppress_warnings=TRUE )
#'
#'  # A locus in equilibrium that carries one rare allele.  The exact test
#'  # (the default) handles it ...
#'  x <- locus( c( rep("A:A", 81), rep("A:B", 18), "B:B", "A:C" ),
#'              type = "separated" )
#'  set.seed(1)
#'  hwe.test( x, B = 2000 )
#'  # ... while the chi-square test warns that its approximation is unreliable
#'  hwe.test( x, method = "chisq" )
hwe.test <- function( x, stratum=NULL, loci=NULL, method=c("exact", "chisq"),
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

  # Diploid data only (missing genotypes are ignored)
  not_diploid <- loci[ !vapply( loci, function(l) {
    g <- as.character( x[[l]] )
    g <- g[ !is.na(g) & g != "" ]
    all( nchar(g) - nchar( gsub(":", "", g, fixed=TRUE) ) == 1 )
  }, logical(1) ) ]
  if( length(not_diploid) )
    stop( "hwe.test() only tests diploid loci, and these hold haploid or polyploid genotypes: ",
          paste( not_diploid, collapse=", " ),
          ".  Tests for other ploidies are not yet implemented.", call.=FALSE )

  # A single test: return the htest itself
  if( is.null(stratum) && length(loci) == 1 ) {
    res <- .hwe_one( x[[loci]], method=method, B=B )
    res$data.name <- if( identical(loci, dname) ) dname else paste0(dname, "$", loci)
    .hwe_warn( res$data.name, res$tested & res$n < 50 & !suppress_warnings,
               res$small_expected & !suppress_warnings, method, dname, res$n == 0 )
    res$n <- res$small_expected <- res$tested <- NULL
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
  labels <- few <- small <- empty <- c()
  for( pop in seq_along(pops) ) {
    for( locus in loci ) {
      label <- if( is.null(stratum) ) locus else paste(locus, "in", names(pops)[pop])
      r <- .hwe_one( pops[[pop]][[locus]], method=method, B=B )
      labels <- c( labels, label )
      few <- c( few, r$tested & r$n < 50 )
      small <- c( small, r$small_expected )
      empty <- c( empty, r$n == 0 )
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
  .hwe_warn( labels, few & !suppress_warnings, small & !suppress_warnings,
             method, dname, empty )

  ret <- do.call( rbind, rows )
  rownames(ret) <- NULL
  return( ret )
}


# One warning per call, naming the tests that are affected and, for the
# chi-square test with small expectations, telling the user how to re-run it.
.hwe_warn <- function( labels, few, small, method, dname, empty=rep(FALSE, length(labels)) ) {
  msgs <- c()
  if( any(empty) )
    msgs <- c( msgs, paste0( "No genotypes for: ", paste( labels[empty], collapse=", " ),
                             ".  Not tested (NA)." ) )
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


# HWE test of one locus vector, returned as an htest with three extra
# components (n, small_expected, tested) used for warnings and removed by the caller.
.hwe_one <- function( x, method="exact", B=10000 ) {
  data <- genotype_frequencies( x, suppress_warnings=TRUE )

  ell <- length( unique( unlist( strsplit( data$Genotype, ":", fixed=TRUE ) ) ) )

  # Nothing to test (no genotypes, or a single allele): NA
  if( ell < 2 ) {
    chisq <- method == "chisq"
    res <- list( statistic = if( chisq ) c( "X-squared" = NA_real_ ),
                 parameter = if( chisq ) c( df = NA_real_ ),
                 p.value   = NA_real_,
                 method    = paste0( if( chisq ) "Chi-square test" else "Exact test",
                                     " for Hardy-Weinberg equilibrium (",
                                     if( nrow(data) == 0 ) "no genotypes" else "monomorphic locus",
                                     "; not tested)" ),
                 observed  = stats::setNames( data$Observed, data$Genotype ),
                 expected  = stats::setNames( data$Expected, data$Genotype ),
                 n = sum( data$Observed ), small_expected = FALSE, tested = FALSE )
    class(res) <- "htest"
    return( res )
  }
  small_expected <- any( data$Expected < 5 )

  res <- if( method == "exact" ) .hwe_exact( data, ell, B ) else .hwe_chisq( data, ell, small_expected )
  res$observed <- stats::setNames( data$Observed, data$Genotype )
  res$expected <- stats::setNames( data$Expected, data$Genotype )
  res$n <- sum( data$Observed )
  res$small_expected <- small_expected
  res$tested <- TRUE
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
