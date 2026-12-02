#' Converts popgraph to geojson for import into ArcGIS Online
#' 
#' This is a convenience function to convert a population graph
#'   object into GeoJSON format for inclusion into ArcGIS Online.
#'   Nodes become \code{Point} features (with the stratum name as the
#'   \code{name} property) and edges become \code{LineString} features
#'   (with \code{from}, \code{to} and any edge attributes as properties).
#' @param graph A popgraph object.
#' @param file The file for saving the GeoJSON
#' @return A textual version of the popgraph
#' @export
#' @author Rodney J. Dyer <rjdyer@@vcu.edu>
#' @examples
#' data(lopho)
#' data(baja)
#' graph <- decorate_graph(lopho, baja)
#' json <- to_geojson(graph)
#' cat(substr(json, 1, 100))
to_geojson <- function( graph, file ) {
  if( !inherits( graph, "popgraph" ) )
    stop( "This function requires a population graph to work." )

  df <- to_df( graph, mode = "nodes" )
  # GeoJSON convention: a "name" property
  names( df )[names( df ) == "Stratum"] <- "name"
  if( !( "Latitude" %in% names( df ) && "Longitude" %in% names( df ) ) ) {
    stop( "You must have 'Latitude' and 'Longitude' in the graph for this to work..." )
  }

  # NODES
  properties <- setdiff( names( df ), c( "Longitude", "Latitude" ) )
  nodes <- vapply( seq_len( nrow( df ) ), function( i ) {
    .geojson_feature( 
      geometry = paste( '     "type": "Point",\n',
                        '     "coordinates": ',
                        .geojson_coord( df$Longitude[i], df$Latitude[i] ),
                        sep = "" ),
      properties = df[i, properties, drop = FALSE] )
  }, character( 1 ) )

  # EDGES
  dfe <- to_df( graph, mode = "edges" )
  from_idx <- match( dfe$from, df$name )
  to_idx <- match( dfe$to, df$name )
  edges <- vapply( seq_len( nrow( dfe ) ), function( i ) {
    .geojson_feature( 
      geometry = paste( '     "type": "LineString",\n',
                        '     "coordinates": [',
                        .geojson_coord( df$Longitude[from_idx[i]],
                                        df$Latitude[from_idx[i]] ),
                        ", ",
                        .geojson_coord( df$Longitude[to_idx[i]],
                                        df$Latitude[to_idx[i]] ),
                        "]",
                        sep = "" ),
      properties = dfe[i, , drop = FALSE] )
  }, character( 1 ) )

  ret <- paste( '{\n "type": "FeatureCollection",\n "features": [\n',
                paste( c( nodes, edges ), collapse = ",\n" ),
                '\n ]\n}',
                sep = "" )

  if( !missing( file ) )
    writeLines( ret, con = file )

  return( ret )
}


# Encode a single value as a JSON scalar (strings escaped, NA -> null).
.geojson_value <- function( x ) {
  if( is.factor( x ) )
    x <- as.character( x )
  as.character( jsonlite::toJSON( x, 
                                  auto_unbox = TRUE,
                                  digits = NA,
                                  na = "null" ) )
}


# A [longitude, latitude] position.
.geojson_coord <- function( lon, lat ) {
  paste( "[", .geojson_value( lon ), ", ", .geojson_value( lat ), "]",
         sep = "" )
}


# One Feature object from a geometry body and a one-row data.frame of
# properties (never empty: nodes carry "name", edges "from" / "to").
.geojson_feature <- function( geometry, properties ) {
  props <- vapply( names( properties ), function( label ) {
    paste( "     ", .geojson_value( label ), ": ",
           .geojson_value( properties[[label]][1] ),
           sep = "" )
  }, character( 1 ) )

  paste( '  {\n',
         '    "type": "Feature",\n',
         '    "geometry": {\n',
         geometry, "\n",
         '    },\n',
         '    "properties": {\n',
         paste( props, collapse = ",\n" ),
         '\n    }\n',
         '  }',
         sep = "" )
}
