
test_that("checking",{
  
  freqs <- data.frame( Stratum=rep(c("A","B","C"),each=2), Locus="Locus1")
  freqs$Allele <- rep( c("A","B"), times=3)
  freqs$Frequency <- c( 0.1, 0.9, 0.4,0.6, 0.7, 0.3)
  loci <- c( locus(c("A","A")), locus(c("A","B")), locus(c("B","B")) )
  individuals <- data.frame( ID=1:3, Locus1=loci)
  
  
  A <- multilocus_assignment(individuals[1,],freqs)
  expect_true( is(A,"data.frame"), "Not a data.frame" )
  expect_that( dim(A), is_equivalent_to(c(3,4)), "data.frame wrong size")
  expect_that( A[1,2], is_equivalent_to(0.49), "bad frequency")
  

  A <-   multilocus_assignment(individuals[2,],freqs, F=1)
  expect_true( is(A,"data.frame"), "Not a data.frame" )
  expect_that( dim(A), is_equivalent_to(c(0,4)), "data.frame wrong size")
  

})

test_that( "multilocus_assignment() checks its input", {
  df <- small_pops()
  fr <- frequencies( df, stratum = "Population" )
  expect_error( multilocus_assignment( data.frame( x = 1 ), fr ),
                "locus columns" )
  expect_warning( multilocus_assignment( df[1:2, ], fr ),
                  "Only the first" )
  expect_error( multilocus_assignment( df[1, ], fr[, -1] ), "frequencies()" )
  expect_error( multilocus_assignment( df[1, c( "Population", "L1" )], fr ),
                "out of sync" )
})


test_that( "a missing genotype contributes nothing to the assignment", {
  df <- small_pops()
  fr <- frequencies( df, stratum = "Population" )
  ind <- df[2, ]
  ind$L1 <- locus()
  expect_warning( a <- multilocus_assignment( ind, fr ), "missing genotypes" )
  fr2 <- fr[fr$Locus == "L2", ]
  b <- multilocus_assignment( ind[, c( "Population", "L2" )], fr2 )
  expect_equal( a$Probability[order( a$Stratum )],
                b$Probability[order( b$Stratum )] )

  ind2 <- df[2, ]
  ind2$L2 <- locus()
  expect_warning( c2 <- multilocus_assignment( ind2, fr ), "missing" )
  d2 <- multilocus_assignment( ind2[, c( "Population", "L1" )],
                               fr[fr$Locus == "L1", ] )
  expect_equal( c2$Probability[order( c2$Stratum )],
                d2$Probability[order( d2$Stratum )] )
})


test_that( "multilocus_assignment() with inbreeding, exclusion and verbose output", {
  df <- small_pops()
  fr <- frequencies( df, stratum = "Population" )
  ind <- df[1, ]                     # 1:1 at L1 -- absent from P3
  fr_ex <- fr[!( fr$Stratum == "P3" & fr$Locus == "L1" & fr$Allele == "1" ), ]
  expect_message( r <- multilocus_assignment( ind, fr_ex, F = 0.2,
                                              verbose = TRUE ),
                  "Excluded from P3" )
  expect_equal( r$Probability[r$Stratum == "P3"], 0 )
  p1 <- fr$Frequency[fr$Stratum == "P1" & fr$Locus == "L1" & fr$Allele == "1"]
  q1 <- fr$Frequency[fr$Stratum == "P1" & fr$Locus == "L2" & fr$Allele == "1"]
  q2 <- fr$Frequency[fr$Stratum == "P1" & fr$Locus == "L2" & fr$Allele == "2"]
  expected <- ( p1^2 * 0.8 + p1 * 0.2 ) * ( 2 * q1 * q2 * 0.8 )
  expect_equal( r$Probability[r$Stratum == "P1"], expected )
})


test_that( "multilocus_assignment() reports log-likelihoods and posteriors", {
  freqs <- data.frame( Stratum = rep( c( "A", "B", "C" ), each = 2 ),
                       Locus = "Locus1",
                       Allele = rep( c( "A", "B" ), times = 3 ),
                       Frequency = c( 0.1, 0.9, 0.4, 0.6, 0.7, 0.3 ) )
  ind <- data.frame( Locus1 = locus( c( "A", "A" ) ) )
  r <- multilocus_assignment( ind, freqs )
  expect_equal( r$Stratum, c( "C", "B", "A" ) )
  expect_equal( r$Probability, c( 0.49, 0.16, 0.01 ) )
  expect_equal( r$LogLik, log( r$Probability ) )
  expect_equal( r$Posterior, r$Probability / sum( r$Probability ) )
})


test_that( "min_freq keeps strata that lack an allele", {
  df <- small_pops()
  fr <- frequencies( df, stratum = "Population" )
  ind <- df[1, ]                     # 1:1 at L1 -- absent from P3
  expect_false( "P3" %in% multilocus_assignment( ind, fr )$Stratum )
  r <- multilocus_assignment( ind, fr, min_freq = 0.01 )
  expect_true( "P3" %in% r$Stratum )
  q <- fr$Frequency[fr$Stratum == "P3" & fr$Locus == "L2"]
  names( q ) <- fr$Allele[fr$Stratum == "P3" & fr$Locus == "L2"]
  expect_equal( r$Probability[r$Stratum == "P3"],
                unname( 0.01^2 * 2 * q["1"] * q["2"] ) )
  expect_error( multilocus_assignment( ind, fr, min_freq = 1 ), "min_freq" )
  expect_error( multilocus_assignment( ind, fr, F = 2 ), "F must" )
})


test_that( "posteriors stay accurate when probabilities underflow", {
  df <- small_pops()
  wide <- df[, c( "Population", rep( c( "L1", "L2" ), 1500 ) )]
  names( wide ) <- c( "Population", paste0( "L", seq_len( 3000 ) ) )
  fr <- frequencies( wide, stratum = "Population" )
  r <- multilocus_assignment( wide[2, ], fr, min_freq = 0.01 )
  expect_true( all( r$Probability == 0 ) )
  expect_true( all( is.finite( r$LogLik ) ) )
  expect_equal( sum( r$Posterior ), 1 )
  expect_equal( r$Stratum[1], "P1" )
})


test_that( "a one-locus data.frame with several rows uses the first row", {
  freqs <- data.frame( Stratum = rep( c( "A", "B" ), each = 2 ),
                       Locus = "L1",
                       Allele = rep( c( "1", "2" ), times = 2 ),
                       Frequency = c( 0.2, 0.8, 0.6, 0.4 ) )
  two <- data.frame( L1 = locus( c( "1:1", "2:2" ), type = "separated" ) )
  expect_warning( r <- multilocus_assignment( two, freqs ), "Only the first" )
  expect_equal( r$Stratum[1], "B" )
})
