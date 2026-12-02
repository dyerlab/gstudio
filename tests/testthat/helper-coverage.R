# Small two-locus, three-population data set shared by the input-checking
# and branch-coverage tests.
small_pops <- function() {
  data.frame(
    Population = rep( c( "P1", "P2", "P3" ), each = 4 ),
    L1 = locus( c( "1:1", "1:2", "2:2", "1:2",
                   "1:1", "1:1", "1:2", "1:1",
                   "2:2", "2:3", "3:3", "2:2" ), type = "separated" ),
    L2 = locus( c( "1:2", "1:1", "1:2", "2:2",
                   "2:2", "2:2", "1:2", "2:2",
                   "1:1", "1:2", "1:1", "1:1" ), type = "separated" ),
    stringsAsFactors = FALSE
  )
}


# A four-node popgraph decorated with coordinates and a node attribute.
geo_popgraph <- function( weights = TRUE ) {
  a <- matrix( 0, 4, 4 )
  a[1, 2] <- a[1, 3] <- a[2, 3] <- a[3, 4] <- 2
  a <- a + t( a )
  rownames( a ) <- colnames( a ) <- c( "Olympia", "StLouis", "Ames",
                                       "Richmond" )
  g <- as.popgraph( a )
  igraph::V( g )$Latitude <- c( 47.15, 38.81, 43.08, 37.74 )
  igraph::V( g )$Longitude <- c( -122.89, -89.98, -93.47, -77.16 )
  igraph::V( g )$size <- c( 1, 2, 3, 4 )
  if( !weights )
    g <- igraph::delete_edge_attr( g, "weight" )
  g
}


# A weighted, undirected chain of K named nodes with two chords.
chain_graph <- function( K = 8, seed = 1 ) {
  set.seed( seed )
  nm <- paste0( "P", seq_len( K ) )
  A <- matrix( 0, K, K, dimnames = list( nm, nm ) )
  for( i in seq_len( K - 1 ) )
    A[i, i + 1] <- A[i + 1, i] <- stats::runif( 1, 0.5, 2 )
  A[2, 5] <- A[5, 2] <- 2.5
  A[4, 7] <- A[7, 4] <- 2.2
  igraph::graph_from_adjacency_matrix( A, mode = "undirected",
                                       weighted = TRUE )
}


# Eight Peninsula populations of arapat with their mean latitudes.
null_design_data <- function() {
  data( arapat, package = "gstudio", envir = environment() )
  d <- droplevels( arapat[arapat$Species == "Peninsula", ] )
  keep <- names( which( table( d$Population ) >= 8 ) )
  d <- droplevels( d[d$Population %in% keep, ] )
  d <- droplevels( d[d$Population %in% levels( d$Population )[1:8], ] )
  list( d = d, lat = tapply( d$Latitude, d$Population, mean ) )
}


# The same popgraph with every edge removed (class kept).
edgeless <- function( graph ) {
  e <- igraph::delete_edges( graph, igraph::E( graph ) )
  class( e ) <- class( graph )
  e
}
