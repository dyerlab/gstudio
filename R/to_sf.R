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
#' @param x A population graph
#' @param what An indication of either \code{node} or \code{edge} objects to be returned
#'   for plotting on a leaflet object.
#' @param Longitude The name of the column with the longitude (or equivalent) coordinates
#' @param Latitude The name of the column with the latitude (or equivalent) coordinate.
#' @param CRS The coordinate reference system (see https://epsg.io for values).
#' @returns An \code{sf} data frame: for nodes, \code{name} and the other vertex
#'   attributes; for edges, \code{from}, \code{to} and the edge attributes.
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
#' }

to_sf <- function( x, what = c( "nodes", "edges" )[1], Longitude = "Longitude",
                   Latitude = "Latitude", CRS = 4326 ) {

  if( !( what %in% c( "nodes", "edges" ) ) ) {
    stop( "'what' must be \"nodes\" or \"edges\"." )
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

  edges <- igraph::as_data_frame( x, what = "edges" )
  if( is.null( nodes$name ) )
    nodes$name <- as.character( seq_len( nrow( nodes ) ) )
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
