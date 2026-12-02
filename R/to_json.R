#' Converts to json representation
#' 
#' This is a nice function that takes a graph structure
#'  and converts it to a json format for use on the web.
#' @param graph An object of type \code{igraph}
#' @param file A file to write the output to (default missing)
#' @return A textual json representation of the graph, with
#'  \code{nodes} (every vertex attribute, plus \code{group = "All"} when
#'  the graph has none) and \code{links} (zero-based \code{source} and
#'  \code{target} indices and the edge \code{weight}, 1 when the graph
#'  is unweighted).  When \code{file} is given the text is also written
#'  there and returned invisibly.
#' @author Rodney J. Dyer <rjdyer@@vcu.edu>
#' @export
#' @examples
#' data(lopho)
#' json <- to_json(lopho)
#' cat(substr(json, 1, 100))
to_json <- function( graph, file ) {

  if( !inherits( graph, "popgraph" ) )
    stop( "This function requires a popgraph object to function" )

  # do the nodes
  node.attr.names <- vertex_attr_names( graph )
  if( !( "name" %in% node.attr.names ) )
    stop( "Vertices are indexed by the property 'name' and your graph does not have one..." )
  nodes <- as.data.frame( igraph::vertex_attr( graph ),
                          stringsAsFactors = FALSE,
                          check.names = FALSE )
  if( !( "group" %in% names( nodes ) ) )
    nodes$group <- rep( "All", nrow( nodes ) )

  # make the edges
  ends <- igraph::ends( graph, igraph::E( graph ), names = FALSE )
  weight <- igraph::E( graph )$weight
  if( is.null( weight ) )
    weight <- rep( 1, nrow( ends ) )
  links <- data.frame( source = ends[, 1] - 1,
                       target = ends[, 2] - 1,
                       weight = weight )

  ret <- paste( '{\n "nodes":', .json_rows( nodes ),
                ',\n "links":', .json_rows( links ),
                '\n}',
                sep = "" )

  if( !missing( file ) ) {
    writeLines( ret, con = file )
    return( invisible( ret ) )
  }

  return( ret )
}


# A data.frame as a JSON array of row objects (missing values as null).
.json_rows <- function( df ) {
  if( nrow( df ) == 0 )
    return( "[]" )
  as.character( jsonlite::toJSON( df,
                                  dataframe = "rows",
                                  factor = "string",
                                  digits = NA,
                                  na = "null" ) )
}
