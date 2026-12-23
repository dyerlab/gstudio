#' 
#' 
#' Population Graph nodes or edges as simple features
#'
#' Converts a Population Graph with node coordinates into an \code{sf} object
#'  for mapping (ggplot2's \code{geom_sf()}, leaflet) or export to GIS formats
#'  (\code{sf::st_write()}).
#'
#' Nodes become \code{POINT} features carrying every vertex attribute (the
#'  stratum name as \code{name}).  Edges become \code{LINESTRING} features
#'  from the \code{from} node to the \code{to} node, carrying every edge
#'  attribute (\code{weight} and, for example, bootstrap support from
#'  \code{\link{permute_popgraph}} or contortion from
#'  \code{\link{edge_contortion}} once added to the graph).  Edges keep the
#'  graph's edge order.  An edge with an endpoint lacking coordinates gets an
#'  empty geometry.
#'
#' Paths (\code{what = "paths"}) become one \code{LINESTRING} per pair of
#'  connected nodes, running through every node on the weighted shortest path
#'  between them, with columns
#'  \describe{
#'    \item{\code{from}, \code{to}}{The end nodes (each unordered pair once, in
#'      node order).}
#'    \item{\code{steps}}{The number of edges on the path (1 for an edge).}
#'    \item{\code{path}}{The nodes on the path, separated by \code{" > "}.}
#'    \item{\code{cGD}}{The path's conditional genetic distance: the sum of its
#'      edge weights, as in \code{to_matrix(x, mode = "shortest path")}.}
#'    \item{\code{distance}}{The straight-line distance between the end nodes:
#'      great-circle km for a geographic \code{CRS}, otherwise in the units of
#'      the coordinates.}
#'    \item{\code{contortion}}{The log ratio of \code{cGD} to the cGD expected
#'      at that distance under the graph's isolation by graph distance (the
#'      least-squares line of \code{cGD} on \code{distance} over these pairs,
#'      as in \code{\link{ibgd}}), centred on its mean over the pairs: positive
#'      when the pair is genetically farther apart than its separation implies
#'      (compressed), negative when closer (extended).  The fit is the
#'      \code{ibgd} attribute of the result.  This is the path counterpart of
#'      \code{edge_contortion(mode = "spatial")}, without a bootstrap.}
#'  }
#'  Where two paths tie for shortest, one is returned.  Pairs in different
#'  components have no path and are left out.  A path through a node lacking
#'  coordinates gets an empty geometry and \code{NA} distance and contortion.
#'
#' @param x A population graph
#' @param what \code{"nodes"} (default), \code{"edges"} or \code{"paths"}
#'   (shortest paths between all connected pairs of nodes).
#' @param Longitude The name of the column with the longitude (or equivalent) coordinates
#' @param Latitude The name of the column with the latitude (or equivalent) coordinate.
#' @param CRS The coordinate reference system (see https://epsg.io for values).
#' @returns An \code{sf} data frame: for nodes, \code{name} and the other vertex
#'   attributes; for edges, \code{from}, \code{to} and the edge attributes;
#'   for paths, the columns described in Details.
#' @export
#' @importFrom sf st_as_sf st_cast
#' @importFrom igraph as_data_frame
#' @author Rodney J. Dyer <rjdyer@@vcu.edu>
#' @examples
#' \donttest{
#' library(igraph)
#' data(lopho)
#' data(baja)
#' graph <- decorate_graph(lopho, baja )
#' nodes <- to_sf( graph, what="nodes")
#' edges <- to_sf( graph, what="edges")
#' paths <- to_sf( graph, what="paths")
#' head( sf::st_drop_geometry( paths ) )
#' # e.g. ggplot2::ggplot( paths ) + ggplot2::geom_sf( ggplot2::aes( colour = contortion ) )
#' }

to_sf <- function( x, what = c( "nodes", "edges", "paths" )[1], Longitude = "Longitude",
                   Latitude = "Latitude", CRS = 4326 ) {

  if( length( what ) != 1 || !( what %in% c( "nodes", "edges", "paths" ) ) ) {
    stop( "'what' must be \"nodes\", \"edges\" or \"paths\"." )
  }

  nodes <- igraph::as_data_frame( x, what = "vertices" )

  if( !( Latitude %in% names( nodes ) ) ) {
    stop( "You must specify a latitude coordinate.  We are trying to make a map here, right?" )
  }
  if( !( Longitude %in% names( nodes ) ) ) {
    stop( "You must specify a longitude coordinate.  We are trying to make a map here, right?" )
  }

  if( what == "nodes" ) {
    return( sf::st_as_sf( nodes,
                          coords = c( Longitude, Latitude ),
                          crs = CRS ) )
  }

  if( is.null( nodes$name ) )
    nodes$name <- as.character( seq_len( nrow( nodes ) ) )
  if( what == "paths" )
    return( .sf_paths( x, nodes, Longitude, Latitude, CRS ) )

  edges <- igraph::as_data_frame( x, what = "edges" )
  i <- match( as.character( edges$from ), as.character( nodes$name ) )
  j <- match( as.character( edges$to ), as.character( nodes$name ) )
  lon <- as.numeric( nodes[[Longitude]] )
  lat <- as.numeric( nodes[[Latitude]] )

  lines <- lapply( seq_len( nrow( edges ) ), function( e ) {
    xy <- rbind( c( lon[i[e]], lat[i[e]] ), c( lon[j[e]], lat[j[e]] ) )
    if( anyNA( xy ) )
      return( sf::st_linestring() )
    sf::st_linestring( xy )
  } )

  sf::st_sf( edges,
             geometry = sf::st_sfc( lines, crs = CRS ) )
}


# Shortest paths between all connected pairs of nodes as LINESTRINGs through
# the nodes on each path, with the path's cGD, the straight-line distance
# between its ends, and its contortion against the graph's IBGD line.
.sf_paths <- function( x, nodes, Longitude, Latitude, CRS ) {
  w <- igraph::E( x )$weight
  if( igraph::ecount( x ) > 0 && is.null( w ) )
    stop( "The graph needs cGD edge weights ('weight') for shortest paths." )
  K <- igraph::vcount( x )
  lon <- as.numeric( nodes[[Longitude]] )
  lat <- as.numeric( nodes[[Latitude]] )
  name <- as.character( nodes$name )

  rows <- list()
  if( K > 1 ) {
    for( i in seq_len( K - 1 ) ) {
      js <- ( i + 1 ):K
      sp <- suppressWarnings( igraph::shortest_paths( x, from = i, to = js,
                                                      weights = w,
                                                      output = "vpath" )$vpath )
      for( k in seq_along( js ) ) {
        v <- as.integer( sp[[k]] )
        if( length( v ) < 2 )
          next
        rows[[ length( rows ) + 1 ]] <- v
      }
    }
  }

  ends_w <- function( v ) {
    ids <- igraph::get_edge_ids( x, as.vector( rbind( v[-length( v )], v[-1] ) ) )
    sum( w[ids] )
  }
  from <- vapply( rows, function( v ) name[ v[1] ], "" )
  to <- vapply( rows, function( v ) name[ v[ length( v ) ] ], "" )
  steps <- vapply( rows, function( v ) length( v ) - 1L, 0L )
  path <- vapply( rows, function( v ) paste( name[v], collapse = " > " ), "" )
  cgd <- vapply( rows, ends_w, 0 )

  i1 <- vapply( rows, function( v ) v[1], 0L )
  i2 <- vapply( rows, function( v ) v[ length( v ) ], 0L )
  geographic <- isTRUE( sf::st_is_longlat( sf::st_crs( CRS ) ) )
  if( geographic ) {
    xy <- data.frame( Stratum = name, Longitude = lon, Latitude = lat )
    ok_xy <- stats::complete.cases( xy )
    D <- matrix( NA_real_, K, K )
    if( sum( ok_xy ) > 1 )
      D[ok_xy, ok_xy] <- as.matrix( strata_distance( xy[ok_xy, ], mode = "Circle" ) )
  } else {
    D <- as.matrix( stats::dist( cbind( lon, lat ) ) )
  }
  distance <- if( length( rows ) ) D[ cbind( i1, i2 ) ] else numeric( 0 )

  ok <- is.finite( cgd ) & cgd > 0 & is.finite( distance ) & distance > 0
  contortion <- rep( NA_real_, length( rows ) )
  fit <- c( intercept = NA_real_, slope = NA_real_ )
  if( sum( ok ) >= 3 && stats::var( distance[ok] ) > 0 ) {
    cf <- stats::coef( stats::lm.fit( cbind( 1, distance[ok] ), cgd[ok] ) )
    fit <- c( intercept = unname( cf[1] ), slope = unname( cf[2] ) )
    expected <- fit[["intercept"]] + fit[["slope"]] * distance[ok]
    r <- ifelse( expected > 0, log( cgd[ok] / expected ), NA_real_ )
    contortion[ok] <- r - mean( r, na.rm = TRUE )
  }

  lines <- lapply( rows, function( v ) {
    xy <- cbind( lon[v], lat[v] )
    if( anyNA( xy ) )
      return( sf::st_linestring() )
    sf::st_linestring( xy )
  } )

  out <- sf::st_sf( data.frame( from = from, to = to, steps = steps, path = path,
                                cGD = cgd, distance = distance,
                                contortion = contortion,
                                stringsAsFactors = FALSE ),
                    geometry = sf::st_sfc( lines, crs = CRS ) )
  attr( out, "ibgd" ) <- fit
  out
}
