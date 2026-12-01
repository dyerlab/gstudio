test_that( "asymmetry_network() tolerates and reports failed rewiring", {
  g <- chain_graph()
  real <- randomize_graph
  n <- 0
  local_mocked_bindings( randomize_graph = function( ... ) {
    n <<- n + 1
    if( n == 1 ) stop( "boom" )
    real( ... )
  } )
  set.seed( 14 )
  r <- asymmetry_network( g, nperm = 5, return_null = TRUE )
  expect_length( r$null_distribution, 4 )

  local_mocked_bindings( randomize_graph = function( ... ) stop( "boom" ) )
  expect_error( asymmetry_network( g, nperm = 2, rewire = "full" ),
                "try rewire = \"degree\"" )
})
