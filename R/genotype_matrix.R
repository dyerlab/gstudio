#' Diploid genotypes as integer allele matrices
#'
#' A compact form of a \code{data.frame} of diploid, codominant \code{locus}
#'  columns, used by \code{simulate_pop( engine = "matrix" )}.  Each
#'  individual's two alleles at every locus are stored as integer indices
#'  into a per-locus vector of allele labels, so mating, migration and
#'  mutation become index operations and a census takes a few kilobytes.
#'
#' The conversion keeps the stratum column, an \code{ID} column if there is
#'  one (renumbered from 1 within each stratum on the way back), and the locus columns; other
#'  columns are dropped.  Every genotype must be diploid and non-missing.
#'  \code{as.data.frame()} rebuilds the \code{locus} columns with the alleles
#'  of each genotype sorted as \code{locus()} sorts them, and \code{to_mv()}
#'  returns the same matrix as \code{to_mv()} on that \code{data.frame}, so a
#'  Population Graph can be built from a \code{genotype_matrix} directly,
#'  \code{popgraph( to_mv( x ), x$strata )}, without the conversion.
#'
#' @param x A \code{data.frame} with \code{locus} columns and a stratum
#'  column, or (for the methods) a \code{genotype_matrix}.
#' @param stratum Name of the stratum column (default \code{"Population"}).
#' @param ... Ignored.
#' @return \code{as_genotype_matrix()}: an object of class
#'  \code{genotype_matrix}, a list with
#'  \describe{
#'    \item{\code{a1}, \code{a2}}{integer matrices, one row per individual and
#'      one column per locus, holding the index of each allele in
#'      \code{alleles};}
#'    \item{\code{alleles}}{a list with one character vector of allele labels
#'      per locus;}
#'    \item{\code{strata}}{character vector, the stratum of each individual;}
#'    \item{\code{stratum}}{the name of the stratum column;}
#'    \item{\code{columns}}{the names of the kept columns, in their original
#'      order.}
#'  }
#' @aliases genotype_matrix
#' @seealso \code{\link{simulate_pop}}
#' @export
#' @examples
#' f <- data.frame( Population = rep( c( "A", "B" ), each = 4 ),
#'                  Locus = rep( c( "L1", "L1", "L2", "L2" ), times = 2 ),
#'                  Allele = rep( c( "01", "02" ), times = 4 ),
#'                  Frequency = 0.5 )
#' pop <- make_populations( f, N = 10 )
#' gm <- as_genotype_matrix( pop )
#' gm
#' head( as.data.frame( gm ) )
#' all.equal( to_mv( gm ), to_mv( pop ) )
as_genotype_matrix <- function( x, stratum = "Population" ) {
  if( inherits( x, "genotype_matrix" ) )
    return( x )
  if( !is( x, "data.frame" ) )
    stop( "x must be a data.frame with locus columns." )
  if( !( stratum %in% names( x ) ) )
    stop( sprintf( "The stratum column '%s' is not in x.", stratum ) )
  loci <- column_class( x, "locus" )
  if( !length( loci ) )
    stop( "x has no locus columns." )

  n  <- nrow( x )
  a1 <- a2 <- matrix( 0L, n, length( loci ), dimnames = list( NULL, loci ) )
  alleles <- vector( "list", length( loci ) )
  names( alleles ) <- loci
  for( j in seq_along( loci ) ) {
    g <- as.character( unclass( x[[loci[j]]] ) )
    if( anyNA( g ) || any( g == "" ) )
      stop( sprintf( "Locus %s has missing genotypes; genotype_matrix needs complete data.",
                     loci[j] ) )
    if( !all( grepl( ":", g, fixed = TRUE ) ) )
      stop( sprintf( "Locus %s is not diploid; genotype_matrix holds diploid loci only.",
                     loci[j] ) )
    first  <- sub( ":.*$", "", g )
    second <- sub( "^[^:]*:", "", g )
    if( any( grepl( ":", second, fixed = TRUE ) ) )
      stop( sprintf( "Locus %s has more than two alleles per genotype.", loci[j] ) )
    lab <- sort( unique( c( first, second ) ) )
    alleles[[j]] <- lab
    a1[, j] <- match( first, lab )
    a2[, j] <- match( second, lab )
  }

  keep <- names( x )[names( x ) %in% c( stratum, "ID", loci )]
  ret <- list( a1 = a1,
               a2 = a2,
               alleles = alleles,
               strata = as.character( x[[stratum]] ),
               stratum = stratum,
               columns = keep )
  class( ret ) <- "genotype_matrix"
  ret
}


#' @rdname as_genotype_matrix
#' @param row.names,optional Ignored (for the \code{as.data.frame} generic).
#' @export
as.data.frame.genotype_matrix <- function( x, row.names = NULL, optional = FALSE, ... ) {
  n <- nrow( x$a1 )
  ret <- vector( "list", length( x$columns ) )
  names( ret ) <- x$columns
  for( col in x$columns ) {
    if( col == x$stratum )
      ret[[col]] <- x$strata
    else if( col == "ID" )
      ret[[col]] <- stats::ave( seq_len( n ), x$strata, FUN = seq_along )
    else
      ret[[col]] <- unclass( .gm_locus( x, col ) )
  }
  ret <- as.data.frame( ret[x$columns], stringsAsFactors = FALSE, optional = TRUE )
  for( col in setdiff( x$columns, c( x$stratum, "ID" ) ) )
    class( ret[[col]] ) <- "locus"
  ret
}


#' @rdname as_genotype_matrix
#' @param ploidy,alleles,leave.as.na Ignored; a \code{genotype_matrix} is
#'  diploid and complete.
#' @param drop.allele Drop the last allele column of each locus, as in
#'  \code{to_mv()}.
#' @export
to_mv.genotype_matrix <- function( x, ploidy = 2, alleles = NA, drop.allele = FALSE,
                                   leave.as.na = FALSE, ... ) {
  out <- vector( "list", ncol( x$a1 ) )
  for( j in seq_len( ncol( x$a1 ) ) ) {
    lab     <- x$alleles[[j]]
    present <- sort( unique( lab[c( x$a1[, j], x$a2[, j] )] ) )
    idx     <- match( present, lab )
    m <- vapply( idx,
                 function( k ) ( ( x$a1[, j] == k ) + ( x$a2[, j] == k ) ) / 2,
                 numeric( nrow( x$a1 ) ) )
    m <- matrix( m, nrow = nrow( x$a1 ) )
    colnames( m ) <- present
    if( drop.allele && ncol( m ) > 1 )
      m <- m[, seq_len( ncol( m ) - 1 ), drop = ncol( m ) == 2]
    out[[j]] <- m
  }
  do.call( cbind, out )
}


#' @rdname as_genotype_matrix
#' @export
print.genotype_matrix <- function( x, ... ) {
  n_alleles <- vapply( seq_len( ncol( x$a1 ) ),
                       function( j ) length( unique( c( x$a1[, j], x$a2[, j] ) ) ),
                       integer( 1 ) )
  cat( sprintf( "genotype_matrix: %d diploid individuals in %d strata ('%s'), %d loci (%d-%d alleles)\n",
                nrow( x$a1 ), length( unique( x$strata ) ), x$stratum, ncol( x$a1 ),
                min( n_alleles ), max( n_alleles ) ) )
  invisible( x )
}


# The locus column for one locus of a genotype_matrix: alleles of each
# genotype ordered as locus() orders them (the larger label second)
.gm_locus <- function( x, locus ) {
  lab <- x$alleles[[locus]]
  a <- lab[x$a1[, locus]]
  b <- lab[x$a2[, locus]]
  swap <- a > b
  ret <- paste( ifelse( swap, b, a ), ifelse( swap, a, b ), sep = ":" )
  class( ret ) <- "locus"
  ret
}
