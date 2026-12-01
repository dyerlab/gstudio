
test_that("text output", {
  A <- locus( c("1","1"))
  B <- locus( c("1","2"))
  C <- locus( c("2","2"))
  loc1 <- c( A, A, B, B, B, B, C, C)
  loc2 <- c( A, B, B, C, A, B, A, C)

  pop <- data.frame( Population=c( rep("A",4),rep("B",4) ), loc1, loc2)
  
  expect_that( to_genepop(), throws_error() )
  
  gp <- to_genepop(pop, stratum="Population")
  expect_that( gp, is_a("character"))
  expect_that( nchar(gp), equals(135) )
  
})



test_that( "to_genepop() and to_structure() check their input", {
  df <- small_pops()
  for( fn in list( to_genepop, to_structure ) ) {
    expect_error( fn( df$L1 ), "data frames" )
    expect_error( fn( data.frame( Population = 1 ) ), "no loci" )
    expect_error( fn( df, stratum = "Bogus" ), "correct stratum" )
  }
})


test_that( "to_genepop() pads multi-digit alleles", {
  df <- data.frame( Population = c( "A", "B" ),
                    L = locus( c( "1:12", "12:12" ), type = "separated" ) )
  txt <- strsplit( to_genepop( df ), "\n" )[[1]]
  expect_equal( txt[4], "A, 0112" )
})
