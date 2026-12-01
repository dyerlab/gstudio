test_that( "Hos() checks its input", {
  df <- small_pops()
  expect_error( Hos( df, stratum = "Bogus" ), "stratum" )
  expect_error( Hos( data.frame( Population = 1 ) ), "no loci" )
  expect_error( Hos( 1:3 ), "non-locus" )
})


test_that( "Hos() warns about haploid entries", {
  loc <- c( locus( c( "A", "B" ) ), locus( "A" ) )
  expect_warning( h <- Hos( loc ), "ploidy" )
  expect_equal( unname( h ), 1 )
})
