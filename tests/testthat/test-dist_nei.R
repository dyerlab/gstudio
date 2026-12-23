

test_that("test",{

  AA <- locus( c("A","A") )
  AB <- locus( c("A","B") )
  BB <- locus( c("B","B") )
  AC <- locus( c("A","C") )
  AD <- locus( c("A","D") )
  BC <- locus( c("B","C") )
  BD <- locus( c("B","D") )
  CC <- locus( c("C","C") )
  CD <- locus( c("C","D") )
  DD <- locus( c("D","D") )
  loc1 <- c(AA,AB,AC,AD,BB,BC,BD,CC,CD,DD)
  loc2 <- c(AA,AA,AC,AA,CC,CC,AC,CC,AA,AC)
  df <- data.frame( Population=c(rep("Pop-A",5),rep("Pop-B",5)), TPI=loc1, PGM=loc2 )
  
  d <- dist_nei( df )
  
  expect_that( d, is_a("matrix"))
  expect_that( nrow(d), equals(2) )
  expect_that( ncol(d), equals(2) )
  expect_that( sum(diag(d)), equals(0))
  
  expect_true( d[1,2]==d[2,1] )
  # by hand: Jxy = 0.60, Jx = 0.8222, Jy = 0.7556 (Nei 1978)
  expect_equal( d[1,2], 0.2728023526, tolerance = 1e-9 )
  
  

})

test_that( "dist_nei() checks its input", {
  expect_error( dist_nei( 1:3 ), "data.frame" )
  expect_error( dist_nei( small_pops(), stratum = "Bogus" ), "stratum column" )
})

test_that( "dist_nei() counts gene copies per locus and compares pairs over shared loci", {
  AA <- locus( c( "A", "A" ) ); AB <- locus( c( "A", "B" ) )
  BB <- locus( c( "B", "B" ) ); miss <- locus( "" )
  df <- data.frame( Population = rep( c( "P1", "P2", "P3" ), each = 3 ),
                    L1 = c( AA, AB, AA, AB, BB, BB, miss, miss, miss ),
                    L2 = c( AA, AA, AB, AB, BB, AB, AA, AB, AB ) )
  d <- dist_nei( df )
  # P3 is compared with the others at L2 only
  expect_equal( d["P1", "P3"], dist_nei( df[, c( "Population", "L2" )] )["P1", "P3"] )
  # P1-P2 uses both loci, with n = 6 gene copies each
  p1 <- list( c( 5, 1 ) / 6, c( 5, 1 ) / 6 ); p2 <- list( c( 1, 5 ) / 6, c( 2, 4 ) / 6 )
  jxy <- sum( mapply( function( a, b ) sum( a * b ), p1, p2 ) )
  jx  <- sum( sapply( p1, function( a ) ( 6 * sum( a^2 ) - 1 ) / 5 ) )
  jy  <- sum( sapply( p2, function( a ) ( 6 * sum( a^2 ) - 1 ) / 5 ) )
  expect_equal( d["P1", "P2"], -log( jxy / sqrt( jx * jy ) ) )
  # a stratum missing at a locus no longer gives NaN
  expect_true( all( is.finite( d ) ) )
})

test_that( "dist_nei() gives Inf for strata sharing no alleles and NA without shared loci", {
  AA <- locus( c( "A", "A" ) ); BB <- locus( c( "B", "B" ) ); miss <- locus( "" )
  df <- data.frame( Population = c( "a", "a", "b", "b" ), L = c( AA, AA, BB, BB ) )
  expect_equal( dist_nei( df )["a", "b"], Inf )
  df2 <- data.frame( Population = c( "a", "a", "b", "b" ),
                     L1 = c( AA, AA, miss, miss ), L2 = c( miss, miss, BB, BB ) )
  expect_true( is.na( dist_nei( df2 )["a", "b"] ) )
})
