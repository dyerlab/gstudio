test_that("edge_contortion input validation and attributes", {
  expect_error(edge_contortion(igraph::make_graph(~ A - B))) # missing P
  
  data(lopho)
  data(baja)
  graph <- decorate_graph(lopho, baja)
  
  expect_error(edge_contortion("not_popgraph", P = matrix(0, 5, 5)))
  
  # Mismatched dimensions
  expect_error(edge_contortion(graph, P = matrix(0, 5, 5)))

  # Proper physical distance matrix
  coords <- cbind(igraph::V(graph)$Longitude, igraph::V(graph)$Latitude)
  P <- as.matrix(dist(coords))
  rownames(P) <- colnames(P) <- igraph::V(graph)$name

  g_contort <- edge_contortion(graph, P = P)
  expect_s3_class(g_contort, "popgraph")
  expect_true("contortion" %in% igraph::edge_attr_names(g_contort))
  expect_true("stretch" %in% igraph::edge_attr_names(g_contort))
  expect_true(all(igraph::E(g_contort)$stretch %in% c("Compressed", "Extended")))
})


test_that( "edge_contortion() needs coordinates on the nodes", {
  data( lopho )
  P <- matrix( 1, igraph::vcount( lopho ), igraph::vcount( lopho ) )
  expect_error( edge_contortion( lopho, P = P ), "latitude & longitude" )
})

test_that( "edge_contortion() matches the element-wise contortion", {
  g <- geo_popgraph()
  coords <- cbind( igraph::V( g )$Longitude, igraph::V( g )$Latitude )
  P <- as.matrix( dist( coords ) )
  out <- edge_contortion( g, P = P )

  G <- as.matrix( igraph::as_adjacency_matrix( g, attr = "weight" ) )
  G <- G / sum( G )
  P[G == 0] <- 0
  C <- G - P / sum( P )
  ends <- igraph::ends( g, igraph::E( g ), names = FALSE )
  expect_equal( igraph::E( out )$contortion, C[ends] )
  expect_equal( igraph::E( out )$stretch,
                ifelse( C[ends] > 0, "Compressed", "Extended" ) )
})

test_that( "edge_contortion() handles a graph with no edges", {
  g <- edgeless( geo_popgraph() )
  igraph::E( g )$weight <- numeric( 0 )
  coords <- cbind( igraph::V( g )$Longitude, igraph::V( g )$Latitude )
  out <- edge_contortion( g, P = as.matrix( dist( coords ) ) )
  expect_equal( igraph::ecount( out ), 0 )
})
