test_that( ".gravity_check() validates and names graphs", {
  g <- chain_graph()
  expect_error( .gravity_check( matrix( 1 ) ), "igraph object" )
  expect_error( .gravity_check( igraph::as_directed( g ) ), "undirected" )
  expect_error( .gravity_check( igraph::delete_edge_attr( g, "weight" ) ),
                "weight" )
  un <- .gravity_check( igraph::delete_vertex_attr( g, "name" ) )
  expect_equal( igraph::V( un )$name, as.character( 1:8 ) )
})


test_that( ".gravity_x() matches values to nodes", {
  nodes <- c( "a", "b", "c" )
  expect_null( .gravity_x( NULL, nodes ) )
  expect_equal( .gravity_x( c( c = 3, a = 1, b = 2 ), nodes ), c( 1, 2, 3 ) )
  expect_error( .gravity_x( c( a = 1 ), nodes ), "named for every node" )
  expect_error( .gravity_x( 1:2, nodes ), "one value per node" )
  expect_equal( .gravity_x( 3:1, nodes ), c( 3, 2, 1 ) )
})


test_that( "gravity_edges() accepts a user weight matrix", {
  g <- chain_graph()
  W <- neighbourhood_weights( g )
  ed <- gravity_edges( g, weights = unname( W ) )
  expect_equal( ed, gravity_edges( g ) )
  expect_error( gravity_edges( g, weights = matrix( "a", 8, 8 ) ),
                "square numeric" )
  expect_error( gravity_edges( g, weights = matrix( 0, 3, 3 ) ),
                "one row and column per node" )
})


test_that( "source_sink_scores() with x reports the decomposition", {
  g <- chain_graph()
  x <- setNames( seq_len( 8 ), paste0( "P", 1:8 ) )
  s <- source_sink_scores( g, x = x )
  dec <- attr( s, "dbar_decomposition" )
  expect_equal( names( dec ), c( "sum_delta", "reproduced", "residual" ) )
  expect_equal( unname( dec[["residual"]] ),
                unname( dec[["sum_delta"]] - dec[["reproduced"]] ) )
  expect_equal( sum( s$n ), 0 )
})


test_that( "neighbourhood_weights() rejects a bad gamma", {
  expect_error( neighbourhood_weights( chain_graph(), gamma = -1 ),
                "single positive number" )
})


test_that( "source_sink_test() input checks and adjacency null", {
  g <- chain_graph()
  x <- setNames( seq_len( 8 ), paste0( "P", 1:8 ) )
  expect_error( source_sink_test( g, x, interior = TRUE, edge_margin = 3 ),
                "fewer than 4" )
  expect_error( source_sink_test( g, x, null = "adjacency", nperm = 5 ),
                "needs an 'adjacency'" )
  A <- igraph::as_adjacency_matrix( g, sparse = FALSE )
  A <- A[rev( rownames( A ) ), rev( rownames( A ) )]
  set.seed( 11 )
  t1 <- source_sink_test( g, x, null = "adjacency", adjacency = A,
                          nperm = 19 )
  expect_true( t1$p.value > 0 && t1$p.value <= 1 )
  expect_equal( .merge_ties( c( NA, 1 ) ), c( NA, 1 ) )
})


test_that( "msr_null() validates input and handles degenerate eigenvalues", {
  expect_error( msr_null( 1:3, diag( 4 ) ), "n x n" )
  expect_error( msr_null( 1:2, diag( 2 ) ), "at least 3" )
  W <- matrix( c( 0, 1, 0, 0,
                  2, 0, 1, 0,
                  0, 1, 0, 1,
                  0, 0, 1, 0 ), 4, byrow = TRUE )
  set.seed( 12 )
  out <- msr_null( c( 3, 1, 4, 1 ), W, nrepet = 3 )
  expect_equal( dim( out ), c( 4, 3 ) )
  # two disconnected pairs: more than one null eigenvalue
  W2 <- matrix( 0, 4, 4 )
  W2[1, 2] <- W2[2, 1] <- W2[3, 4] <- W2[4, 3] <- 1
  out2 <- msr_null( c( 1, 2, 3, 5 ), W2, nrepet = 4 )
  expect_equal( dim( out2 ), c( 4, 4 ) )
  expect_equal( colMeans( out2 ), rep( mean( c( 1, 2, 3, 5 ) ), 4 ),
                tolerance = 1e-8 )
})


test_that( "gravity_field() needs graphs", {
  expect_error( gravity_field( list( 1, 2 ) ), "graph or a list of graphs" )
})


test_that( "graph_asymmetries() bandwidth vectors and kernel underflow", {
  g <- chain_graph()
  expect_error( graph_asymmetries( g, bandwidth = c( 1, 2 ) ),
                "one per vertex" )
  ga <- graph_asymmetries( g, bandwidth = rep( 1, 8 ) )
  expect_equal( igraph::E( ga )$delta,
                igraph::E( graph_asymmetries( g, bandwidth = 1 ) )$delta )
  tiny <- graph_asymmetries( g, bandwidth = 1e-3 )
  expect_true( all( is.finite( igraph::E( tiny )$delta ) ) )
})


test_that( "asymmetric_weights() copes with degree-one nodes", {
  g <- igraph::graph_from_literal( A - B, B - C, C - D, B - D )
  igraph::E( g )$weight <- c( 1, 2, 1.5, 2.5 )
  aw <- asymmetric_weights( g, perplexity = 2 )
  expect_equal( nrow( aw ), 4 )
  expect_true( all( is.finite( aw$pij ) ) )
})
