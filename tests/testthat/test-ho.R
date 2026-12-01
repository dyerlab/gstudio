
test_that("Inbreeding",{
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
  loci <- c(AA,AB,AC,AD,BB,BC,BD,CC,CD,DD)

  h <- Ho(loci)
  
  expect_that( h, is_equivalent_to(0.6) )
  

   
})

test_that( "Ho() on data.frames and bad input", {
  df <- data.frame( L1 = locus( c( "A:B", "A:A", "B:B", "A:B" ),
                                type = "separated" ),
                    L2 = locus( c( "A:A", "A:A", "A:B", "A:B" ),
                                type = "separated" ) )
  h <- Ho( df )
  expect_equal( h$Locus, c( "L1", "L2", "Multilocus" ) )
  expect_equal( h$Ho, c( 0.5, 0.5, 0.5 ) )
  expect_equal( nrow( Ho( df[, "L1", drop = FALSE] ) ), 1 )
  expect_error( Ho( data.frame( x = 1 ) ), "no loci" )
  expect_error( Ho( 1:3 ), "non-locus" )
})
