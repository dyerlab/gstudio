test_that( "locus_subsample_null() checks its input", {
  df <- small_pops()
  expect_error( locus_subsample_null( df$L1 ), "data.frame" )
  expect_error( locus_subsample_null( df, stratum = "Bogus" ),
                "stratum column" )
  expect_error( locus_subsample_null( df[, "Population", drop = FALSE] ),
                "no locus columns" )
})


test_that( "locus_subsample_null() summarises graphs on locus subsets", {
  z <- null_design_data()
  set.seed( 21 )
  out <- suppressWarnings( locus_subsample_null( z$d, k = c( 2, 3, 99 ),
                                                 nsub = 2 ) )
  expect_equal( nrow( out ), 4 )
  expect_equal( out$k, c( 2, 2, 3, 3 ) )
  expect_equal( out$subset, c( 1, 2, 1, 2 ) )
  expect_true( all( c( "n_poly_global", "n_poly_pop", "He", "n_edges",
                       "mean_abs_delta", "ok" ) %in% names( out ) ) )
  expect_true( all( out$n_poly_global <= out$k ) )
  expect_true( all( out$He >= 0 & out$He <= 1 ) )
  expect_true( all( out$ok %in% c( 0, 1 ) ) )
})


test_that( "locus_subsample_null() records failed graphs as NA", {
  z <- null_design_data()
  local_mocked_bindings( popgraph = function( ... ) stop( "boom" ) )
  set.seed( 22 )
  out <- locus_subsample_null( z$d, k = 2, nsub = 1 )
  expect_equal( out$ok, 0 )
  expect_true( is.na( out$n_edges ) )
})
