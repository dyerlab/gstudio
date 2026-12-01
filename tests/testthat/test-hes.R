test_that( "Hes() on single loci, with and without small-N correction", {
  loc <- locus( c( "A:B", "A:A", "B:B", "A:B" ), type = "separated" )
  expect_equal( Hes( loc ), 0.5 )
  expect_equal( Hes( loc, small.N = TRUE ), 0.5 * 8 / 7 )
})


test_that( "Hes() checks its input", {
  df <- small_pops()
  expect_error( Hes( df, stratum = "Bogus" ), "stratum" )
  expect_error( Hes( data.frame( Population = 1 ) ), "no loci" )
  expect_error( Hes( 1:3 ), "only available" )
})
