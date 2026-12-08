test_that("to_sf input validation", {
  g <- igraph::make_graph(~ A - B)
  expect_error(to_sf(g, what = "invalid"))
  expect_error(to_sf(g, what = "nodes")) # Missing coordinates
})

test_that("to_sf produces sf POINT and LINESTRING geometries", {
  data(lopho)
  data(baja)
  graph <- decorate_graph(lopho, baja)

  nodes_sf <- to_sf(graph, what = "nodes")
  expect_s3_class(nodes_sf, "sf")
  expect_true(all(sf::st_geometry_type(nodes_sf) == "POINT"))
  expect_equal(sf::st_crs(nodes_sf)$epsg, 4326)

  edges_sf <- to_sf(graph, what = "edges")
  expect_s3_class(edges_sf, "sf")
  expect_true(all(sf::st_geometry_type(edges_sf) == "LINESTRING"))
  expect_equal(sf::st_crs(edges_sf)$epsg, 4326)
})

test_that( "to_sf() edges keep graph order, endpoints and every edge attribute", {
  data(lopho)
  data(baja)
  graph <- decorate_graph( lopho, baja )
  igraph::E( graph )$support <- seq_len( igraph::ecount( graph ) ) / 100
  igraph::E( graph )$stretch <- rep( c( "Compressed", "Extended" ),
                                     length.out = igraph::ecount( graph ) )
  e <- to_sf( graph, what = "edges" )
  el <- igraph::as_edgelist( graph )

  expect_equal( nrow( e ), igraph::ecount( graph ) )
  expect_equal( e$from, el[, 1] )
  expect_equal( e$to, el[, 2] )
  expect_equal( e$weight, igraph::E( graph )$weight )
  expect_equal( e$support, igraph::E( graph )$support )
  expect_equal( e$stretch, igraph::E( graph )$stretch )

  # each line runs from the 'from' node to the 'to' node
  xy <- sf::st_coordinates( e )
  v <- igraph::V( graph )
  first <- xy[ !duplicated( xy[, "L1"] ), c( "X", "Y" ) ]
  last  <- xy[ !duplicated( xy[, "L1"], fromLast = TRUE ), c( "X", "Y" ) ]
  expect_equal( unname( first[, "X"] ), v$Longitude[ match( el[, 1], v$name ) ] )
  expect_equal( unname( last[, "Y"] ),  v$Latitude[ match( el[, 2], v$name ) ] )
})

test_that( "to_sf() gives an empty line for an endpoint without coordinates", {
  data(lopho)
  data(baja)
  graph <- decorate_graph( lopho, baja )
  igraph::V( graph )$Longitude[1] <- NA
  e <- to_sf( graph, what = "edges" )
  hit <- igraph::as_edgelist( graph )[, 1] == igraph::V( graph )$name[1] |
         igraph::as_edgelist( graph )[, 2] == igraph::V( graph )$name[1]
  expect_true( all( sf::st_is_empty( e )[hit] ) )
  expect_false( any( sf::st_is_empty( e )[!hit] ) )
})

test_that( "to_sf() needs a longitude", {
  expect_error( to_sf( geo_popgraph(), Longitude = "Bogus" ), "longitude" )
})
