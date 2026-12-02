
test_that("testing",{
  loci <- c( locus( c(1,1) ),
             locus( c(2,2) ),
             locus( c(2,2) ),
             locus( c(1,2) ),
             locus( c(1,1) ),
             locus( c(2,2) ),
             locus( c(1,2) ),
             locus( c(2,1) ),
             locus( c(2,1) ),
             locus( c(2,2) ),
             locus( c(2,3) ))
  
  expect_that( genotype_frequencies(), throws_error() )
  expect_that( genotype_frequencies("bob"), throws_error() )
  expect_that( genotype_frequencies(loci), gives_warning())
  ret <- genotype_frequencies( loci,suppress_warnings = TRUE )
  expect_that( ret, is_a("data.frame"))
  expect_that( dim(ret), is_equivalent_to(c(6,3)))
  expect_that( names(ret), is_equivalent_to(c("Genotype","Observed","Expected")))
  expect_true( all(ret$Genotype == c("1:1","1:2","2:2","2:3","1:3","3:3")) )
  expect_true( all(ret$Observed == c(2,4,4,1,0,0)))
  expect_true( (sum(ret[,2]) - sum(ret[,3])) < 1e-10)
})

test_that( "genotype_frequencies() on a data.frame stacks loci", {
  df <- small_pops()
  gf <- genotype_frequencies( df, suppress_warnings = TRUE )
  expect_equal( sort( unique( gf$Locus ) ), c( "L1", "L2" ) )
  expect_equal( sum( gf$Observed[gf$Locus == "L1"] ), 12 )
  expect_equal( sum( gf$Expected[gf$Locus == "L2"] ), 12 )
})

test_that("genotype_frequencies() of a locus with no genotypes is an empty table", {
  g <- genotype_frequencies(locus(rep("", 3)))
  expect_equal(nrow(g), 0)
  expect_named(g, c("Genotype", "Observed", "Expected"))
})
