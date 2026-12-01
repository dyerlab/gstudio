


test_that("locus",{
  AA <- locus( c("A","A") )
  AB <- locus( c("A","B") )
  BB <- locus( c("B","B") )
  loci <- c(AA, AB, BB)
  
  m <- to_mv( loci )
  expect_that( m, is_a("matrix"))
  expect_that( dim(m), is_equivalent_to(c(3,2)))
  expect_that( m[1,], is_equivalent_to( c(1,0) ))

})


test_that( "data.frame", {
  AA <- locus( c("A","A") )
  AB <- locus( c("A","B") )
  BB <- locus( c("B","B") )
  loci <- c(AA, AB, BB)
  df <- data.frame( ID=1:3, POP=c("A","B","C"), Locus1=loci, Locus2=rev(loci) )
  
  # no loci error
  expect_that( to_mv( df[,1:2 ] ), throws_error() )
  

  m <- to_mv( df[,3:4] )
  expect_that( m, is_a("matrix"))
  expect_true( is.numeric(m) )
  expect_that( ncol(m), equals(4))
  expect_that( m[1,], is_equivalent_to( c(1,0,0,1)))
   
  m <- to_mv( df[,3:4], drop.allele=TRUE)
  expect_that( m, is_a("matrix"))
  expect_true( is.numeric(m))
  expect_that( ncol(m), equals(2) )
  expect_that( m[1,], is_equivalent_to( c(1,0)))
  
  
})


#test_that("locus is na",{
#  AA <- locus( c("A","A") )
#  AB <- locus( )
#  BB <- locus( c("B","B") )
#  loci <- c(AA, AB, BB)
#  print(loci)
#  m <- to_mv( loci,leave.as.na=TRUE )
  #expect_that( m, is_a("matrix"))
  #expect_that( dim(m), is_equivalent_to(c(3,2)))
  #expect_true( all(is.na(m[2,])))
#})


test_that( "to_mv() default method and leave.as.na", {
  expect_equal( to_mv( c( "1", "2" ) ), c( 1, 2 ) )
  loci <- c( locus( c( "A", "B" ) ), locus() )
  m <- to_mv( loci, leave.as.na = TRUE )
  expect_equal( unname( m[1, ] ), c( 0.5, 0.5 ) )
  expect_true( all( is.na( m[2, ] ) ) )
})


test_that( "to_mv_freq() checks its input", {
  expect_error( to_mv_freq( 1:3 ), "data.frame" )
  expect_error( to_mv_freq( small_pops(), stratum = "Bogus" ), "stratum" )
})
