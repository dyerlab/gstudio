
test_that("catching errors", {
  AA <- locus( c("A","A") )
  AB <- locus( c("A","B") )
  BB <- locus( c("B","B") )
  loci <- c(AA,AB,AA,AA,AA,AA,AA,AA,AA,AA,AA)
  
  expect_that( permute_ci(), throws_error() )
  expect_that( permute_ci(x="bob", FUN=He), throws_error() )
  expect_that( permute_ci(loci, stratum=1:3, FUN=He), throws_error() )
  expect_that( permute_ci(c(loci,NA), FUN=Fis, nperm=0), gives_warning() )
  
  f.null <- permute_ci( loci, FUN=Fis, nperm=9)
  expect_that( f.null, is_a("numeric"))
  expect_that( length(f.null), equals(9))
  
  
})
  

test_that( "permute_ci() permutes strata or whole genotypes", {
  df <- small_pops()
  gst <- function( x, s ) Gst( x, stratum = s )$Gst
  set.seed( 25 )
  r <- permute_ci( df$L1, stratum = df$Population, FUN = gst, nperm = 5 )
  expect_length( r, 5 )
  he <- function( x ) He( x )
  r2 <- permute_ci( df$L1, allele_perm = FALSE, FUN = he, nperm = 4 )
  expect_equal( unname( r2 ), rep( unname( He( df$L1 ) ), 4 ) )
})
