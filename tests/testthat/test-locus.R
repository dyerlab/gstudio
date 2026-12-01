
test_that("creating new ones", {

  AB <- locus( c("A","B") )
  loci <- c(AB,AB,AB)
  locNULL <- locus()
  expect_that( AB, is_a("locus") )
  expect_that( nchar(locNULL), equals(0) )

  expect_that(loci, is_a("locus"))
  expect_that(length(loci), equals(3))
  expect_that( loci[1], equals(AB))
})



test_that("passing NA", {
  loc1 <- locus( NA )
  expect_true( is.na(loc1))
  
  loc2 <- locus( "NA:NA", type="separated")
  expect_true( is.na(loc2))

})



test_that("List context",{
  AB <- locus( c("A","B") )
  loci <- c(AB,AB,AB)
  
  lst <- as.list( loci )
  expect_that( lst, is_a("list") )
  expect_that( length(lst), equals(3) )
})



test_that("SNP Creation", {
  loc.snp0 <- locus( 0, type="snp" )
  loc.snp1 <- locus( 1, type="snp" ) 
  loc.snp2 <- locus( 2, type="snp" )
  loc.snp3 <- locus( 3, type="snp" )
  
  expect_that( loc.snp0, is_a("locus") )
  expect_that( loc.snp1, is_a("locus") )
  expect_that( loc.snp2, is_a("locus") )
  expect_that( loc.snp3, is_a("locus") )
  
  loci <- locus( c(0,1,2), type="snp")
  expect_that( loci, is_a("locus") )
  expect_that( loci[1], equals( locus(c("A","A"))))
  expect_that( loci[2], equals( locus(c("A","B"))))
  expect_that( loci[3], equals( locus(c("B","B"))))
}
)


test_that( "Separated", {
  x <- c( "A:B", "A:C", "B:C" )
  loc <- locus( x, type="separated" )
  expect_that( loc, is_a("locus"))
  expect_that( length(loc), equals(3) )
  expect_that( loc[1], equals( locus( c("A","B"))))  
})




test_that( "Columns", {
  twocol <- matrix( c(1,2,1,1,2,2), ncol=2, byrow=T)
  loc <- locus( twocol, type="column" )
  expect_that( loc, is_a("locus"))
  expect_that( length(loc), equals(3) )
})




test_that("testing",{
  zyme <- c( "AA","AB","BB")
  loc <- NULL
  loc <- locus( zyme, type="zyme")
  expect_that( loc, is_a("locus"))
  expect_that( length(loc), equals(3) )  
})



test_that( "Operations", {
  AA <- locus( c("A","A") )
  AB <- locus( c("A","B") )
  BB <- locus( c("B","B") )
  AC <- locus( c("A","C") )
  BC <- locus( c("B","C") )
  
  
  expect_equal( AA, AA )
  
  expect_false( AA==BB )
  expect_true( AA!=AC )
  expect_false( AA!=AA)

  # addition operator
  off <- AA+BB
  expect_that( off, is_a("locus") )
  expect_that( ploidy(off), equals(2) )
  expect_true( is_heterozygote(off) )
  expect_true( as.character(off)=="A:B" ) 
  
  off <- AA-AA
  expect_that( off, is_a("locus"))
  expect_true( as.character(off)=="A" ) 
  
  off <- AB-AB
  expect_that( off, is_a("locus") )
  expect_true( as.character(off)=="A:B")
  
  off <- BB-AB
  expect_true( as.character(off)=="B")
    
})

test_that( "Vectorized arithmetic", {
  AA <- locus( c("A","A") )
  BB <- locus( c("B","B") )

  # recycling a length-one operand on either side
  expect_equal( as.character( c(AA,AA) + BB ), c("A:B","A:B") )
  expect_equal( as.character( BB + c(AA,AA) ), c("A:B","A:B") )
  expect_equal( as.character( c(AA,BB) + c(BB,AA) ), c("A:B","A:B") )
  expect_equal( as.character( c(AA,AA) - AA ), c("A","A") )

  # mismatched lengths are an error, not silently truncated or NA-padded
  expect_error( c(AA,BB,AA) + c(AA,BB), "different lengths" )
  expect_error( c(AA,BB,AA) - c(AA,BB), "different lengths" )

  # a missing genotype gives NA for that offspring only
  expect_warning( off <- c(AA, locus()) + c(BB, BB), "1 missing" )
  expect_equal( is.na(off), c(FALSE, TRUE) )
  expect_equal( as.character(off[1]), "A:B" )
})


test_that( "print and summary of locus vectors", {
  loci <- c( locus( c( "A", "B" ) ), locus(), locus( c( "A", "A" ) ) )
  out <- capture.output( ret <- print( loci ) )
  expect_equal( ret, c( "A:B", NA, "A:A" ) )
  expect_true( length( out ) > 0 )

  s <- summary( loci )
  expect_equal( unname( s[c( "A:A ", "A:B " )] ), c( 1, 1 ) )
  expect_equal( sum( s ), 3 )
})


test_that( "AFLP locus construction", {
  expect_equal( as.character( locus( "1", type = "aflp" ) ), "1" )
  expect_equal( as.character( locus( "2", type = "aflp" ) ), "" )
  expect_length( locus( c( "0", "1", "1" ), type = "aflp" ), 3 )
})


test_that( "addition of single loci validates its inputs", {
  AB <- locus( c( "A", "B" ) )
  expect_error( AB + locus(), "missing" )
  expect_error( AB + locus( c( "A", "B", "C", "D" ) ), "ploidy" )
  expect_error( locus( "A" ) + locus( "B" ), "less than diploid" )
  expect_error( locus( c( "A", "B", "C" ) ) + locus( c( "A", "B", "C" ) ),
                "odd ploidy" )
})


test_that( "subtraction of single loci handles bad inputs", {
  AB <- locus( c( "A", "B" ) )
  expect_warning( r <- AB - locus(), "missing" )
  expect_equal( r, AB )
  expect_warning( r <- AB - locus( c( "A", "B", "C", "D" ) ), "ploidy" )
  expect_equal( r, AB )
  expect_error( locus( "A" ) - locus( "B" ), "less than diploid" )
  expect_error( locus( c( "A", "B", "C" ) ) - locus( c( "A", "B", "C" ) ),
                "odd ploidy" )
})


test_that( "as.locus() and is.locus()", {
  loc <- as.locus( list( "A", "B" ) )
  expect_s3_class( loc, "locus" )
  expect_equal( loc, locus( c( "A", "B" ) ) )
  expect_true( is.locus( loc ) )
  expect_false( is.locus( "A:B" ) )
  expect_equal( as.locus( c( "B", "A" ) ), locus( c( "A", "B" ) ) )
})
