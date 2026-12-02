test_that("to_geojson input validation", {
  expect_error(to_geojson("not_a_graph"))
  
  g <- igraph::make_graph(~ A - B)
  class(g) <- c("popgraph", "igraph")
  expect_error(to_geojson(g)) # Missing Latitude and Longitude
})

test_that("to_geojson produces valid GeoJSON FeatureCollection", {
  data(lopho)
  data(baja)
  graph <- decorate_graph(lopho, baja)

  json_str <- to_geojson(graph)
  expect_true(is.character(json_str))

  parsed <- jsonlite::fromJSON(json_str)
  expect_equal(parsed$type, "FeatureCollection")
  expect_true(nrow(parsed$features) > 0)
  expect_true("Point" %in% parsed$features$geometry$type)
  expect_true("LineString" %in% parsed$features$geometry$type)

  # Test writing to file
  tmp <- tempfile(fileext = ".geojson")
  on.exit(unlink(tmp))
  to_geojson(graph, file = tmp)
  expect_true(file.exists(tmp))
  expect_true(file.info(tmp)$size > 0)
})

test_that( "to_geojson output is valid JSON with node and edge features", {
  data( lopho )
  data( baja )
  graph <- decorate_graph( lopho, baja )

  json_str <- to_geojson( graph )
  expect_true( jsonlite::validate( json_str ) )

  parsed <- jsonlite::fromJSON( json_str, simplifyVector = FALSE )
  types <- vapply( parsed$features,
                   function( f ) f$geometry$type,
                   character( 1 ) )
  expect_equal( sum( types == "Point" ), igraph::vcount( graph ) )
  expect_equal( sum( types == "LineString" ), igraph::ecount( graph ) )

  # nodes carry the stratum as "name" and numeric coordinates
  node <- parsed$features[[1]]
  expect_equal( node$properties$name, igraph::V( graph )$name[1] )
  expect_length( node$geometry$coordinates, 2 )
  expect_true( is.numeric( node$geometry$coordinates[[1]] ) )

  # edges keep the lowercase from / to as properties, plus the weight
  edge <- parsed$features[[which( types == "LineString" )[1]]]
  expect_true( all( c( "from", "to", "weight" ) %in%
                      names( edge$properties ) ) )
  expect_length( edge$geometry$coordinates, 2 )
  expect_true( is.numeric( edge$properties$weight ) )

  # edge end points match the node coordinates
  nodes <- parsed$features[types == "Point"]
  names( nodes ) <- vapply( nodes,
                            function( f ) f$properties$name,
                            character( 1 ) )
  expect_equal( edge$geometry$coordinates[[1]],
                nodes[[edge$properties$from]]$geometry$coordinates )
  expect_equal( edge$geometry$coordinates[[2]],
                nodes[[edge$properties$to]]$geometry$coordinates )
})

test_that( "to_geojson handles a graph with no edges", {
  data( lopho )
  data( baja )
  graph <- decorate_graph( lopho, baja )
  empty <- igraph::delete_edges( graph, igraph::E( graph ) )
  class( empty ) <- class( graph )

  json_str <- to_geojson( empty )
  expect_true( jsonlite::validate( json_str ) )

  parsed <- jsonlite::fromJSON( json_str, simplifyVector = FALSE )
  types <- vapply( parsed$features,
                   function( f ) f$geometry$type,
                   character( 1 ) )
  expect_true( all( types == "Point" ) )
  expect_length( types, igraph::vcount( graph ) )
})

test_that( "to_geojson escapes strings and writes missing values as null", {
  g <- igraph::make_graph( ~ A - B )
  igraph::V( g )$Latitude <- c( 30, 31 )
  igraph::V( g )$Longitude <- c( -110, -111 )
  igraph::V( g )$note <- c( 'say "hi"\\there', NA )
  igraph::V( g )$size <- c( 1.5, NA )
  class( g ) <- c( "popgraph", "igraph" )

  json_str <- to_geojson( g )
  expect_true( jsonlite::validate( json_str ) )

  parsed <- jsonlite::fromJSON( json_str, simplifyVector = FALSE )
  expect_equal( parsed$features[[1]]$properties$note, 'say "hi"\\there' )
  expect_null( parsed$features[[2]]$properties$note )
  expect_null( parsed$features[[2]]$properties$size )
  expect_equal( parsed$features[[1]]$properties$size, 1.5 )

  # factors are written as their labels
  expect_equal( .geojson_value( factor( "Baja" ) ), '"Baja"' )
})

test_that( "to_geojson file output matches the returned text", {
  data( lopho )
  data( baja )
  graph <- decorate_graph( lopho, baja )
  tmp <- withr::local_tempfile( fileext = ".geojson" )

  json_str <- to_geojson( graph, file = tmp )
  expect_equal( paste( readLines( tmp ), collapse = "\n" ), json_str )
  expect_true( jsonlite::validate( paste( readLines( tmp ),
                                          collapse = "\n" ) ) )
})
