#' Produce the next generation but allow for some level of selfing.
#'
#' Each row of \code{data} is the mother of one mating, so the caller sets
#'  family sizes by how the table of mothers is built (a row listed twice
#'  is the mother of two matings).  Each mating is selfed with probability
#'  \code{s}; the others are with a father taken from \code{fathers}, row
#'  for row, or, when \code{fathers} is not given, from a random
#'  permutation of the rows of \code{data} that pairs no row with itself,
#'  so a mating is selfed only with probability \code{s}.  Every
#'  mating produces \code{N} offspring, each receiving one random allele
#'  from each parent at every locus (independent segregation).  The result
#'  is the same as calling \code{mate()} on the mating pairs, but all loci
#'  and offspring are drawn at once, so it is fast enough for
#'  forward-time simulation with \code{simulate_pop()}.
#' @param data A \code{data.frame} containing individuals with objects of
#'  type \code{locus}
#' @param N The number of offspring produced by each mating (default 1).
#' @param s The probability that a mating is selfed (default 0).  Selfing
#'  is decided mating by mating, and the table of mothers is used as given
#'  whatever the value of \code{s}.
#' @param fathers An optional \code{data.frame} of fathers with the same
#'  number of rows and the same locus columns as \code{data}; row \emph{i}
#'  fathers the mating of mother \emph{i}.  When \code{NULL} (the default),
#'  fathers are a random permutation of the mothers in which no row is its
#'  own father, so every row is a father as often as it is a mother.  (A row
#'  listed twice is two individuals here; to keep an individual listed more
#'  than once from fathering its own offspring, pass \code{fathers}.)
#' @return A \code{data.frame} of offspring.  Non-locus columns are copied
#'  from each offspring's mother; \code{ID}, if present, is renumbered
#'  \code{1:n}, a \code{Sex} column is drawn at random from its values, and
#'  an \code{OffID} column numbers the offspring within each mating.  An
#'  offspring is missing at a locus when either parent is.
#' @author Rodney J. Dyer \email{rjdyer@@vcu.edu}
#' @export
#' @examples
#' data(arapat)
#' next_gen <- mixed_mating(arapat[1:10, ], N = 1, s = 0.2)
#' nrow(next_gen)
mixed_mating <- function( data, N = 1, s = 0, fathers = NULL ) {
  if( !is.numeric( s ) || length( s ) != 1 || is.na( s ) || s < 0 || s > 1 )
    stop( "s must be bound on [0,1] at this time." )
  if( !is( data, "data.frame" ) )
    stop( "You must pass a data.frame object to use this function." )
  locus_names <- column_class( data, "locus" )
  if( !length( locus_names ) )
    stop( "Please pass at least one locus object to this function..." )
  if( !is.numeric( N ) || length( N ) != 1 || is.na( N ) || N < 1 )
    stop( "N must be a single number of offspring >= 1." )

  K <- nrow( data )
  N <- as.integer( N )

  if( !is.null( fathers ) ) {
    if( !is( fathers, "data.frame" ) || nrow( fathers ) != K )
      stop( "fathers must be a data.frame with one row per row of data." )
    if( !all( locus_names %in% column_class( fathers, "locus" ) ) )
      stop( "fathers must have the same locus columns as data." )
  }

  # mating pairs (mothers and fathers as row indices); the table of mothers
  # is used as given, and selfing is decided per mating
  moms <- seq_len( K )
  dads <- if( is.null( fathers ) ) .mate_permutation( seq_len( K ) ) else seq_len( K )
  selfed <- if( s > 0 ) stats::runif( K ) < s else rep( FALSE, K )
  sire <- if( is.null( fathers ) ) data else fathers

  # one row per offspring
  moms  <- rep( moms, each = N )
  dads  <- rep( dads, each = N )
  selfed <- rep( selfed, each = N )
  n_off <- length( moms )

  ret <- data[moms, setdiff( names( data ), locus_names ), drop = FALSE]
  rownames( ret ) <- NULL
  if( "ID" %in% names( ret ) )
    ret$ID <- seq_len( n_off )
  if( "Sex" %in% names( ret ) )
    ret$Sex <- sample( unique( ret$Sex ), size = n_off, replace = TRUE )
  if( "OffID" %in% names( ret ) )
    ret$OffID <- rep( seq_len( N ), times = n_off / N )

  for( loc in locus_names ) {
    geno <- as.character( unclass( data[[loc]] ) )
    geno[is.na( geno )] <- ""
    gsire <- as.character( unclass( sire[[loc]] ) )
    gsire[is.na( gsire )] <- ""
    gdad <- ifelse( selfed, geno[moms], gsire[dads] )
    ret[[loc]] <- .offspring_genotypes( geno[moms], gdad )
  }

  ret[, names( data ), drop = FALSE]
}


# Internal: one offspring genotype per element from maternal and paternal
# genotype strings ("A:B", haploid "A", or "" for missing).  Each parent
# transmits one of its two alleles at random; alleles are sorted as
# locus() sorts them.
.offspring_genotypes <- function( mom, dad ) {
  n       <- length( mom )
  gamete  <- function( g ) {
    first  <- sub( ":.*$", "", g )
    second <- sub( "^[^:]*:", "", g )
    ifelse( stats::runif( n ) < 0.5, first, second )
  }
  a <- gamete( mom )
  b <- gamete( dad )
  swap <- !is.na( a ) & !is.na( b ) & a > b
  lo   <- ifelse( swap, b, a )
  hi   <- ifelse( swap, a, b )
  off  <- paste( lo, hi, sep = ":" )
  off[mom == "" | dad == ""] <- ""
  class( off ) <- "locus"
  off
}
