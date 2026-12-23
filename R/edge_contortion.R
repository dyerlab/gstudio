#' Compression and extension of Population Graph edges in physical space
#'
#' @description
#' A Population Graph is estimated in genetic space: each edge's length is its
#'  conditional genetic distance (cGD).  Drawing the same topology at the sites'
#'  physical locations changes those lengths, and \code{edge_contortion()}
#'  measures how much each edge is distorted.  The comparison is made in one of
#'  two ways (\code{mode}):
#'  \describe{
#'    \item{\code{"spatial"}}{(default) \strong{Against isolation by graph
#'      distance.}  Each edge is compared with the cGD expected for two sites
#'      that far apart, relative to the graph's edges as a whole:
#'      \deqn{c_{ij} = r_{ij} - \bar{r}, \quad
#'        r_{ij} = \log\left( \frac{e_{ij}}{\hat{a} + \hat{b} d_{ij}} \right),}
#'      where \eqn{e_{ij}} is the edge's cGD, \eqn{d_{ij}} its physical (or
#'      other non-genetic) distance, and \eqn{\hat{a} + \hat{b} d} the graph's
#'      isolation-by-graph-distance fit: the least-squares line of all-pairs
#'      cGD (shortest-path distance) on \eqn{d} over every connected pair of
#'      nodes, as in \code{\link{ibgd}}.  This is the projection view: the
#'      graph's layout, which represents genetic covariance, is pinned to the
#'      sites' coordinates, and each edge is stretched or compacted relative
#'      to what the graph-wide relationship between genetic and physical
#'      distance predicts.  The centring on \eqn{\bar{r}}, the mean over the
#'      edges, is needed because the fit is to path distances: an edge is the
#'      shortest path between its two sites, so edges lie below the line, and
#'      without it nearly every edge would appear extended.  It identifies nodes connected by long-distance
#'      dispersal, and connections that route around an intervening barrier
#'      (a pollinator going around a mountain range rather than over it).}
#'    \item{\code{"graph"}}{\strong{Relative to the graph's typical edge.}
#'      \deqn{c_{ij} = \log\left( \frac{e_{ij} / \bar{e}}{d_{ij} / \bar{d}} \right),}
#'      with \eqn{\bar{e}} and \eqn{\bar{d}} the means over the graph's edges:
#'      the log of the edge's genetic distance per unit of physical distance,
#'      relative to the graph-wide ratio.  Because an edge's cGD reflects the
#'      conditional dependence of its two sites rather than accumulated
#'      distance, edge cGD often does not grow with edge length, and this
#'      ratio then largely separates short edges (positive) from long ones
#'      (negative).  That makes it the statistic for questions in graph space,
#'      such as whether genetic covariance differs between short and long
#'      edges, rather than for locating barriers.}
#'  }
#'  In both modes 0 is the graph's typical edge, the value does not depend on
#'  the units of either distance, equal values of opposite sign are equally strong, and
#'  \describe{
#'    \item{\code{c > 0}, compressed}{The edge's genetic distance is larger than
#'      its physical length implies: placed in space, the edge is compressed.
#'      Straight-line distance understates the sites' separation, suggesting
#'      an intermediate barrier.}
#'    \item{\code{c < 0}, extended}{The edge's genetic distance is smaller than
#'      its physical length implies: the edge is extended, suggesting
#'      long-distance dispersal, a corridor or a recent connection.}
#'  }
#'
#' @details
#' \strong{Confidence.}  With the genotypes the graph was built from (\code{x})
#'  and \code{nboot > 0}, individuals are resampled with replacement within
#'  each stratum, as in \code{\link{permute_popgraph}}, the graph is rebuilt,
#'  and every observed edge's contortion is recomputed, giving a percentile
#'  interval.  In a replicate where an edge is absent its cGD is the
#'  shortest-path distance between its nodes in the replicate graph; the
#'  reference (the isolation-by-graph-distance fit, or the graph-wide means)
#'  is re-estimated in every replicate.  An edge is labelled
#'  \code{"Compressed"} when the whole interval lies above zero,
#'  \code{"Extended"} when it lies below zero, and \code{"Neither"} when it
#'  spans zero.  The interval reflects the sampling of individuals, not
#'  evolutionary (drift) variance: a label says that the edge's departure from
#'  the reference is estimated with confidence, not that gene flow along
#'  it is significantly reduced or enhanced.  Without a bootstrap no label is
#'  given.
#'
#' Edges whose physical distance is missing, zero or negative have contortion
#'  \code{NA} and are left out of the reference.  In \code{"spatial"} mode an
#'  edge whose expected cGD is not positive (a negative intercept and a short
#'  edge) is also \code{NA}; the fit needs at least three connected pairs.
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
#' @param mode \code{"spatial"} (default) or \code{"graph"}; see Description.
#'   Case is ignored.
#' @param x Optional \code{data.frame} of the genotypes the graph was built
#'   from, with \code{\link{locus}} columns and the stratum column, for the
#'   bootstrap.
#' @param stratum The stratum column of \code{x} (default \code{"Population"}).
#'   Its strata must be the graph's nodes.
#' @param nboot Number of bootstrap replicates (default \code{0}: no interval
#'   and no label).
#' @param conf Confidence level of the interval (default \code{0.95}).
#' @return A copy of \code{graph} with the edge attribute \code{contortion},
#'   the graph attribute \code{contortion_mode} and, in \code{"spatial"} mode,
#'   \code{contortion_ibgd} (the fit's \code{intercept} and \code{slope}),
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
#' graph <- edge_contortion(graph)                  # against IBGD
#' summary(igraph::E(graph)$contortion)
#' g2 <- edge_contortion(graph, mode = "graph")     # relative to the typical edge
#' cor(igraph::E(g2)$contortion, igraph::E(graph)$contortion)
#' \donttest{
#' set.seed(1)
#' graph <- edge_contortion(graph, x = arapat, nboot = 99)
#' table(igraph::E(graph)$stretch)
#' }
edge_contortion <- function( graph, latitude = "Latitude", longitude = "Longitude",
                             P = NULL, mode = c( "spatial", "graph" ), x = NULL, stratum = "Population",
                             nboot = 0, conf = 0.95 ) {

  if( !is( graph, "popgraph" ) )
    stop( "This function only works with Population Graph objects" )
  mode <- match.arg( tolower( mode[1] ), c( "spatial", "graph" ) )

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

  graph <- igraph::set_graph_attr( graph, "contortion_mode", mode )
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

  C <- igraph::distances( graph, v = nodes, to = nodes,
                          weights = igraph::E( graph )$weight )
  ref <- .contortion_ref( C, P, mode )
  if( mode == "spatial" ) {
    if( anyNA( ref ) )
      stop( "Too few connected pairs with a physical distance to fit isolation by graph distance." )
    graph <- igraph::set_graph_attr( graph, "contortion_ibgd", ref )
  }
  ctr <- .contortion( e, d, mode, ref )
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
      if( !all( nodes %in% igraph::V( gr )$name ) )
        next
      D <- igraph::distances( gr, v = nodes, to = nodes,
                              weights = igraph::E( gr )$weight )
      eb <- D[ cbind( from, to ) ]
      eb[ !is.finite( eb ) ] <- NA
      rb <- .contortion_ref( D, P, mode )
      if( mode == "spatial" && anyNA( rb ) )
        next
      boot[, b] <- .contortion( eb, d, mode, rb )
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


# The reference each edge is compared with.  "spatial": intercept and slope of
# the isolation-by-graph-distance fit, all-pairs cGD (C) on physical distance
# (P) over connected pairs with a usable distance, as in ibgd().  "graph": NULL
# (the graph-wide means are taken over the edges in .contortion()).
.contortion_ref <- function( C, P, mode ) {
  if( mode == "graph" )
    return( NULL )
  ok <- upper.tri( C ) & is.finite( C ) & is.finite( P ) & P > 0
  if( sum( ok ) < 3 || stats::var( P[ok] ) == 0 )
    return( c( intercept = NA_real_, slope = NA_real_ ) )
  cf <- stats::coef( stats::lm.fit( cbind( 1, P[ok] ), C[ok] ) )
  c( intercept = unname( cf[1] ), slope = unname( cf[2] ) )
}

# Log ratio of each edge's genetic distance to its reference: the IBGD
# expectation at its physical distance ("spatial"), or its physical distance
# scaled by the graph-wide ratio ("graph").  Edges without a usable pair of
# distances are NA and left out of the means.
.contortion <- function( e, d, mode = "graph", ref = NULL ) {
  ok <- is.finite( e ) & e > 0 & !is.na( d )
  out <- rep( NA_real_, length( e ) )
  if( !any( ok ) )
    return( out )
  if( mode == "spatial" ) {
    expected <- ref[["intercept"]] + ref[["slope"]] * d[ok]
    r <- ifelse( expected > 0, log( e[ok] / expected ), NA_real_ )
    out[ok] <- r - mean( r, na.rm = TRUE )
  } else {
    out[ok] <- log( ( e[ok] / mean( e[ok] ) ) / ( d[ok] / mean( d[ok] ) ) )
  }
  out
}
