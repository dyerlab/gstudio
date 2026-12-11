# Cape beetles at the sites with at least 4 of them (the bootstrap minimum).
cape_sites <- function() {
  data( arapat, envir = environment() )
  x <- arapat[ arapat$Species == "Cape", ]
  n <- table( as.character( x$Population ) )
  droplevels( x[ as.character( x$Population ) %in% names( n )[ n >= 4 ], ] )
}

test_that( "edge_contortion() input validation", {
  data( lopho )
  data( baja )
  graph <- decorate_graph( lopho, baja )

  expect_error( edge_contortion( "not_popgraph", P = matrix( 0, 5, 5 ) ) )
  expect_error( edge_contortion( graph, P = matrix( 0, 5, 5 ) ), "same size" )
  expect_error( edge_contortion( graph, nboot = 9 ), "genotypes" )
})

test_that( "edge_contortion() needs coordinates on the nodes", {
  data( lopho )
  P <- matrix( 1, igraph::vcount( lopho ), igraph::vcount( lopho ) )
  expect_error( edge_contortion( lopho, P = P ), "latitude & longitude" )
})

test_that( "contortion is the log ratio of cGD to distance, relative to the graph", {
  g <- geo_popgraph()
  igraph::E( g )$weight <- c( 1, 2, 4, 3 )
  coords <- cbind( igraph::V( g )$Longitude, igraph::V( g )$Latitude )
  P <- as.matrix( dist( coords ) )
  out <- edge_contortion( g, P = P, mode = "graph" )

  ends <- igraph::ends( g, igraph::E( g ), names = FALSE )
  e <- igraph::E( g )$weight
  d <- P[ends]
  expect_equal( igraph::E( out )$contortion,
                log( ( e / mean( e ) ) / ( d / mean( d ) ) ) )
  expect_equal( igraph::graph_attr( out, "contortion_mode" ), "graph" )
  expect_null( igraph::graph_attr( out, "contortion_ibgd" ) )
  # no label without a bootstrap
  expect_null( igraph::E( out )$stretch )
  # invariant to the units of either distance
  expect_equal( igraph::E( edge_contortion( g, P = 1000 * P, mode = "Graph" ) )$contortion,
                igraph::E( out )$contortion )
})

test_that( "spatial contortion is the log ratio of cGD to its IBGD expectation", {
  g <- geo_popgraph()
  igraph::E( g )$weight <- c( 1, 2, 4, 3 )
  coords <- cbind( igraph::V( g )$Longitude, igraph::V( g )$Latitude )
  P <- as.matrix( dist( coords ) )
  out <- edge_contortion( g, P = P )
  expect_equal( igraph::graph_attr( out, "contortion_mode" ), "spatial" )

  C <- igraph::distances( g, weights = igraph::E( g )$weight )
  ut <- upper.tri( C )
  cf <- unname( coef( lm( C[ut] ~ P[ut] ) ) )
  expect_equal( unname( igraph::graph_attr( out, "contortion_ibgd" ) ), cf )

  ends <- igraph::ends( g, igraph::E( g ), names = FALSE )
  e <- igraph::E( g )$weight
  expected <- cf[1] + cf[2] * P[ends]
  r <- ifelse( expected > 0, log( e / expected ), NA_real_ )
  ctr <- r - mean( r, na.rm = TRUE )
  expect_equal( igraph::E( out )$contortion, ctr )
  # invariant to the units of the physical distance
  expect_equal( igraph::E( edge_contortion( g, P = 1000 * P ) )$contortion, ctr )
  expect_error( edge_contortion( g, P = P, mode = "nope" ) )
})

test_that( "spatial contortion is zero when cGD follows IBGD exactly", {
  g <- geo_popgraph()
  coords <- cbind( igraph::V( g )$Longitude, igraph::V( g )$Latitude )
  P <- as.matrix( dist( coords ) )
  # a complete graph whose edge cGD is a line in distance
  K <- igraph::make_full_graph( igraph::vcount( g ) )
  igraph::V( K )$name <- igraph::V( g )$name
  igraph::V( K )$Longitude <- igraph::V( g )$Longitude
  igraph::V( K )$Latitude <- igraph::V( g )$Latitude
  ends <- igraph::ends( K, igraph::E( K ), names = FALSE )
  igraph::E( K )$weight <- 0.5 + 2 * P[ends]
  class( K ) <- class( g )
  out <- edge_contortion( K, P = P )
  expect_equal( igraph::E( out )$contortion, rep( 0, igraph::ecount( K ) ) )
})

test_that( "the default distance is great-circle km among the nodes", {
  g <- geo_popgraph()
  v <- igraph::V( g )
  P <- as.matrix( strata_distance( data.frame( Stratum = v$name,
                                               Longitude = v$Longitude,
                                               Latitude = v$Latitude ),
                                   mode = "Circle" ) )
  expect_equal( igraph::E( edge_contortion( g ) )$contortion,
                igraph::E( edge_contortion( g, P = P[v$name, v$name] ) )$contortion )
})

test_that( "a named P is matched to the nodes", {
  g <- geo_popgraph()
  coords <- cbind( igraph::V( g )$Longitude, igraph::V( g )$Latitude )
  P <- as.matrix( dist( coords ) )
  rownames( P ) <- colnames( P ) <- igraph::V( g )$name
  rev_P <- P[4:1, 4:1]
  expect_equal( igraph::E( edge_contortion( g, P = rev_P ) )$contortion,
                igraph::E( edge_contortion( g, P = P ) )$contortion )
})

test_that( "an edge of zero physical length has NA contortion", {
  g <- geo_popgraph()
  coords <- cbind( igraph::V( g )$Longitude, igraph::V( g )$Latitude )
  P <- as.matrix( dist( coords ) )
  P[1, 2] <- P[2, 1] <- 0
  out <- edge_contortion( g, P = P )
  ends <- igraph::ends( g, igraph::E( g ), names = FALSE )
  zero <- ( ends[, 1] == 1 & ends[, 2] == 2 ) | ( ends[, 1] == 2 & ends[, 2] == 1 )
  expect_true( is.na( igraph::E( out )$contortion[zero] ) )
  expect_true( all( is.finite( igraph::E( out )$contortion[!zero] ) ) )
})

test_that( "the bootstrap adds an interval and a label consistent with it", {
  skip_on_cran()
  x <- cape_sites()
  graph <- population_graph( x, stratum = "Population", decorate = TRUE )
  skip_if( igraph::ecount( graph ) < 2 )
  set.seed( 3 )
  out <- edge_contortion( graph, x = x, nboot = 49 )
  E <- igraph::E( out )
  expect_true( all( c( "contortion_low", "contortion_high", "stretch" ) %in%
                      igraph::edge_attr_names( out ) ) )
  ok <- !is.na( E$contortion_low )
  expect_true( any( ok ) )
  expect_true( all( E$contortion_low[ok] <= E$contortion_high[ok] ) )
  expect_true( all( E$stretch[ok] %in% c( "Compressed", "Extended", "Neither" ) ) )
  expect_equal( E$stretch[ok] == "Compressed", E$contortion_low[ok] > 0 )
  expect_equal( E$stretch[ok] == "Extended", E$contortion_high[ok] < 0 )
  # the point estimate is unchanged by the bootstrap
  expect_equal( E$contortion, igraph::E( edge_contortion( graph ) )$contortion )
  # and the graph mode bootstraps the same way
  set.seed( 3 )
  og <- edge_contortion( graph, x = x, nboot = 19, mode = "graph" )
  Eg <- igraph::E( og )
  okg <- !is.na( Eg$contortion_low )
  expect_equal( Eg$stretch[okg] == "Compressed", Eg$contortion_low[okg] > 0 )
})

test_that( "the bootstrap checks its genotypes", {
  data( arapat )
  x <- cape_sites()
  graph <- population_graph( x, stratum = "Population", decorate = TRUE )
  expect_error( edge_contortion( graph, x = arapat, nboot = 5 ), "nodes of the graph" )
  expect_error( edge_contortion( graph, x = x, nboot = 5, conf = 2 ), "conf" )
})

test_that( "edge_contortion() handles a graph with no edges", {
  g <- edgeless( geo_popgraph() )
  igraph::E( g )$weight <- numeric( 0 )
  coords <- cbind( igraph::V( g )$Longitude, igraph::V( g )$Latitude )
  out <- edge_contortion( g, P = as.matrix( dist( coords ) ) )
  expect_equal( igraph::ecount( out ), 0 )
})
