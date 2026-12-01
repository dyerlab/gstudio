
test_that("relatedness",{
  AA <- locus( c("A","A") )
  AB <- locus( c("A","B") )
  BB <- locus( c("B","B") )
  AC <- locus( c("A","C") )
  BC <- locus( c("B","C") )
  CC <- locus( c("C","C") )
  x <- c(AA,AA,AB,BB,CC,AB,AC,BB,BC,CC)
  
  expect_that( f <- rel_queller( x,allele="X" ), throws_error() )
  
  f <- rel_queller( x )
  expect_true( is(f,"matrix"))
  expect_that( dim(f), is_equivalent_to( c(10,10)) )
  expect_true( is.na(f[1,1]) ) 
  expect_that( f[1,2], is_equivalent_to( 1 ) )

  f1 <- rel_nason( x )
  x[2] <- NA
  expect_message(f2<-rel_nason(x))
})

test_that( "relatedness estimators check their input", {
  expect_error( rel_queller( 1:3 ), "locus or a data.frame" )
  expect_error( rel_queller( data.frame( x = 1 ) ), "some loci" )
  expect_error( rel_lynch( data.frame( x = 1 ) ), "some loci" )
  expect_error( rel_ritland( data.frame( x = 1 ) ), "no loci" )
})
