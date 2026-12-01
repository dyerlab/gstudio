
test_that("testing",{
  freqs <- c(0.55, 0.30, 0.15, 0.34, 0.34, 0.32)
  loci <- c(rep("PGM",3),rep("TPI",3))
  alleles <- c(LETTERS[1:3],LETTERS[8:10])
  f <- data.frame(Locus=loci, Allele=alleles, Frequency=freqs)
  adults <- make_population(f,N=1000)
  
  expect_that( adults, is_a("data.frame"))
  expect_that( column_class(adults,"locus"), is_equivalent_to(c("PGM","TPI")))
  expect_that( dim(adults), is_equivalent_to( c(1000,3)))
  expect_that( names(adults), is_equivalent_to( c("ID","PGM","TPI")))
  
  obs_freqs <- frequencies(adults)
  ssfreqs <- sum( (obs_freqs$Frequency - freqs)^2 )
  expect_true( ssfreqs<0.01)
})


test_that("make_population selects frequency columns by name, not position", {
  f <- data.frame(Allele = c("A", "B", "A", "B"),
                  Locus = rep(c("L1", "L2"), each = 2),
                  Frequency = c(0.5, 0.5, 0.2, 0.8))
  set.seed(1)
  pop <- make_population(f, N = 10)
  expect_equal(names(pop), c("ID", "L1", "L2"))
  expect_true(all(unlist(lapply(c("L1", "L2"), function(l) alleles(pop[[l]]))) %in% c("A", "B")))

  fp <- expand.grid(Allele = c("01", "02"), Locus = c("Loc1", "Loc2"),
                    Population = c("A", "B"), stringsAsFactors = FALSE)
  fp$Frequency <- 0.5
  expect_equal(nrow(make_populations(fp, N = 5)), 10L)
})


test_that( "make_population() handles stratified and single-locus input", {
  f <- data.frame( Stratum = rep( c( "S1", "S2" ), each = 2 ),
                   Locus = "L1",
                   Allele = rep( c( "A", "B" ), 2 ),
                   Frequency = c( 0.5, 0.5, 0.9, 0.1 ) )
  set.seed( 3 )
  pop <- make_population( f, N = 8 )
  expect_equal( names( pop ), c( "Population", "ID", "L1" ) )
  expect_equal( nrow( pop ), 16 )
  expect_true( is.factor( pop$Population ) )
  expect_equal( levels( pop$Population ), c( "S1", "S2" ) )

  one <- make_population( f[f$Stratum == "S1", c( "Allele", "Frequency" )],
                          N = 5 )
  expect_equal( names( one ), c( "ID", "Locus" ) )
  expect_s3_class( one$Locus, "locus" )

  expect_error( make_population( data.frame( x = 1 ) ), "Unrecognized" )
})
