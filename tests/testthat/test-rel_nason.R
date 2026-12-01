
test_that("Inbreeding",{
  AA <- locus( c("A","A") )
  AB <- locus( c("A","B") )
  BB <- locus( c("B","B") )
  AC <- locus( c("A","C") )
  BC <- locus( c("B","C") )
  CC <- locus( c("C","C") )
  x <- c(AA,AA,AB,BB,CC,AB,AC,BB,BC,CC)
  
  expect_that( f <- rel_nason( x,allele="X" ), throws_error() )
  
  f <- rel_nason( x,allele="A" )
  expect_true( is(f,"matrix"))
  expect_that( dim(f), is_equivalent_to( c(10,10)))
  expect_equal( f[1,10], -17/18, tolerance = 1e-6 )

  f1 <- rel_nason( x )
  x[2] <- NA
  expect_message(f2<-rel_nason(x))
})

test_that( "rel_nason() checks input and scales to relatedness", {
  expect_error( rel_nason( 1:3 ), "locus class" )
  loci <- locus( c( "A:A", "A:B", "B:B", "A:B" ), type = "separated" )
  f <- rel_nason( loci, allele = "A" )
  r <- rel_nason( loci, allele = "A", as.relatedness = TRUE )
  expect_equal( r, 2 * f )
})
