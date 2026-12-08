#' Compression and extension of Population Graph edges in physical space
#'
#' @description
#' A Population Graph is estimated in genetic space: each edge's length is its
#'  conditional genetic distance (cGD).  Drawing the same topology at the sites'
#'  physical locations changes those lengths, and \code{edge_contortion()}
#'  measures how much each edge is distorted, relative to the graph as a whole.
#'
#'  The \strong{contortion} of the edge between nodes \eqn{i} and \eqn{j} is
#'  \deqn{c_{ij} = \log\left( \frac{e_{ij} / \bar{e}}{d_{ij} / \bar{d}} \right),}
#'  where \eqn{e_{ij}} is the edge's cGD, \eqn{d_{ij}} its physical (or other
#'  non-genetic) distance, and \eqn{\bar{e}} and \eqn{\bar{d}} their means over
#'  the graph's edges.  It is the log of the edge's genetic distance per unit of
#'  physical distance, relative to the graph-wide ratio, so it does not depend
#'  on the number of edges or the units of either distance, and equal values of
#'  opposite sign are equally strong.
#'  \describe{
#'    \item{\code{c > 0}, compressed}{The nodes are physically closer than their
#'      genetic distance implies: placed in space, the edge is compressed.
#'      Straight-line distance understates their separation, suggesting an
#'      intermediate barrier.}
#'    \item{\code{c < 0}, extended}{The nodes are physically farther apart than
#'      their genetic distance implies: the edge is extended, suggesting a
#'      corridor or a recent connection.}
#'  }
#'
#' @details
#' \strong{Confidence.}  With the genotypes the graph was built from (\code{x})
#'  and \code{nboot > 0}, individuals are resampled with replacement within
#'  each stratum, as in \code{\link{permute_popgraph}}, the graph is rebuilt,
#'  and every observed edge's contortion is recomputed, giving a percentile
#'  interval.  In a replicate where an edge is absent its cGD is the
#'  shortest-path distance between its nodes in the replicate graph; the
#'  graph-wide mean is recomputed in every replicate.  An edge is labelled
#'  \code{"Compressed"} when the whole interval lies above zero,
#'  \code{"Extended"} when it lies below zero, and \code{"Neither"} when it
#'  spans zero.  The interval reflects the sampling of individuals, not
#'  evolutionary (drift) variance: a label says that the edge's departure from
#'  the graph-wide ratio is estimated with confidence, not that gene flow along
#'  it is significantly reduced or enhanced.  Without a bootstrap no label is
#'  given.
#'
#' Edges whose physical distance is missing, zero or negative have contortion
#'  \code{NA} and are left out of the means.
#'
#' @param graph A \code{popgraph} object with cGD edge weights.
#' @param latitude The name of the node attribute holding latitude
#'   (default \code{"Latitude"}).
#' @param longitude The name of the node attribute holding longitude
#'   (default \code{"Longitude"}).
#' @param P Optional physical (or ecological, resistance) distance matrix among
#'   the nodes.  With row and column names it is matched to the node names;
#'   otherwise it must be in node order.  By default, the great-circle distance
#'   in km between the nodes' coordinates (\code{\link{strata_distance}}).
#' @param x Optional \code{data.frame} of the genotypes the graph was built
#'   from, with \code{\link{locus}} columns and the stratum column, for the
#'   bootstrap.
#' @param stratum The stratum column of \code{x} (default \code{"Population"}).
#'   Its strata must be the graph's nodes.
#' @param nboot Number of bootstrap replicates (default \code{0}: no interval
#'   and no label).
#' @param conf Confidence level of the interval (default \code{0.95}).
#' @return A copy of \code{graph} with the edge attribute \code{contortion}
#'   and, with a bootstrap, \code{contortion_low}, \code{contortion_high} and
#'   \code{stretch} (\code{"Compressed"}, \code{"Extended"} or
#'   \code{"Neither"}).
#' @seealso \code{\link{permute_popgraph}} for bootstrap edge support,
#'   \code{\link{to_sf}} to map the edges with these attributes.
#' @export
#' @author Rodney J. Dyer \email{rjdyer@@vcu.edu}
#' @examples
#' data(arapat)
#' graph <- population_graph(arapat, stratum = "Population", decorate = TRUE)
#' graph <- edge_contortion(graph)
#' summary(igraph::E(graph)$contortion)
#' \donttest{
#' set.seed(1)
#' graph <- edge_contortion(graph, x = arapat, nboot = 99)
#' table(igraph::E(graph)$stretch)
#' }
edge_contortion <- function( graph, latitude = "Latitude", longitude = "Longitude",
                             P = NULL, x = NULL, stratum = "Population",
                             nboot = 0, conf = 0.95 ) {

  if( !is( graph, "popgraph" ) )
    stop( "This function only works with Population Graph objects" )

  atr <- igraph::vertex_attr_names( graph )
  if( !( all( c( longitude, latitude ) %in% atr ) ) )
    stop( "You must specify latitude & longitude as node attributes." )

  nodes <- igraph::V( graph )$name
  if( is.null( nodes ) )
    nodes <- as.character( seq_len( igraph::vcount( graph ) ) )
  K <- length( nodes )

  if( is.null( P ) ) {
    coords <- data.frame( Stratum = nodes,
                          Longitude = igraph::vertex_attr( graph, longitude ),
                          Latitude = igraph::vertex_attr( graph, latitude ) )
    P <- as.matrix( strata_distance( coords, mode = "Circle" ) )
    P <- P[nodes, nodes, drop = FALSE]
  } else {
    P <- as.matrix( P )
    if( any( dim( P ) != c( K, K ) ) )
      stop( "Your physical and genetic distance matrices are not the same size." )
    if( !is.null( rownames( P ) ) && !is.null( colnames( P ) ) &&
        all( nodes %in% rownames( P ) ) && all( nodes %in% colnames( P ) ) )
      P <- P[nodes, nodes, drop = FALSE]
  }

  if( igraph::ecount( graph ) == 0 ) {
    igraph::E( graph )$contortion <- numeric( 0 )
    return( graph )
  }

  ends <- igraph::ends( graph, igraph::E( graph ), names = FALSE )
  d <- P[ends]
  d[ !is.finite( d ) | d <= 0 ] <- NA
  e <- igraph::E( graph )$weight
  if( is.null( e ) )
    stop( "The graph needs cGD edge weights ('weight')." )

  ctr <- .contortion( e, d )
  igraph::E( graph )$contortion <- ctr

  if( nboot > 0 ) {
    if( is.null( x ) )
      stop( "The bootstrap needs the genotypes the graph was built from ('x')." )
    if( !is.data.frame( x ) || !( stratum %in% names( x ) ) )
      stop( "'x' must be a data.frame with the stratum column '", stratum, "'." )
    if( !is.numeric( conf ) || length( conf ) != 1 || conf <= 0 || conf >= 1 )
      stop( "'conf' must be a single number between 0 and 1." )
    x <- x[ !is.na( x[[stratum]] ), , drop = FALSE ]
    groups <- factor( as.character( x[[stratum]] ) )
    if( !setequal( levels( groups ), nodes ) )
      stop( "The strata of 'x' must be the nodes of the graph." )
    n_per <- table( groups )
    if( any( n_per < 4 ) ) {
      small <- n_per[ n_per < 4 ]
      stop( "The bootstrap needs at least 4 individuals in every stratum; too few in: ",
            paste0( names( small ), " (n = ", as.integer( small ), ")", collapse = ", " ),
            ".", call. = FALSE )
    }
    mv <- to_mv( x )
    strata_idx <- split( seq_along( groups ), groups )
    from <- nodes[ ends[, 1] ]
    to <- nodes[ ends[, 2] ]

    boot <- matrix( NA_real_, length( ctr ), nboot )
    for( b in seq_len( nboot ) ) {
      idx <- unlist( lapply( strata_idx, function( ii )
        ii[ sample.int( length( ii ), replace = TRUE ) ] ), use.names = FALSE )
      gr <- tryCatch( suppressWarnings( popgraph( mv[idx, , drop = FALSE], groups[idx] ) ),
                      error = function( err ) NULL )
      if( is.null( gr ) || igraph::ecount( gr ) == 0 )
        next
      D <- igraph::distances( gr, weights = igraph::E( gr )$weight )
      eb <- D[ cbind( from, to ) ]
      eb[ !is.finite( eb ) ] <- NA
      boot[, b] <- .contortion( eb, d )
    }

    alpha <- ( 1 - conf ) / 2
    n_ok <- rowSums( is.finite( boot ) )
    lo <- hi <- rep( NA_real_, length( ctr ) )
    use <- n_ok >= max( 10, nboot / 2 )
    if( any( use ) ) {
      q <- apply( boot[use, , drop = FALSE], 1, stats::quantile,
                  probs = c( alpha, 1 - alpha ), na.rm = TRUE, names = FALSE )
      lo[use] <- q[1, ]
      hi[use] <- q[2, ]
    }
    stretch <- ifelse( lo > 0, "Compressed",
                       ifelse( hi < 0, "Extended", "Neither" ) )
    igraph::E( graph )$contortion_low <- lo
    igraph::E( graph )$contortion_high <- hi
    igraph::E( graph )$stretch <- stretch
  }

  return( graph )
}


# Log ratio of each edge's genetic to physical distance, relative to the
# graph-wide ratio; edges without a usable pair of distances are NA and left
# out of the means.
.contortion <- function( e, d ) {
  ok <- is.finite( e ) & e > 0 & !is.na( d )
  out <- rep( NA_real_, length( e ) )
  if( any( ok ) )
    out[ok] <- log( ( e[ok] / mean( e[ok] ) ) / ( d[ok] / mean( d[ok] ) ) )
  out
}
