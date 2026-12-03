reference_pop <- function() {
  data.frame(
    Population = rep( c( "R1", "R2" ), each = 5 ),
    L1 = locus( c( "1:2", "1:1", "2:3", "1:3", "2:2",
                   "1:2", "2:2", "2:3", "3:3", "2:3" ), type = "separated" ),
    L2 = locus( c( "1:1", "1:2", "1:2", "2:2", "1:1",
                   "2:2", "1:2", "2:2", "2:2", "1:2" ), type = "separated" ) )
}


test_that( "the random match probability is the product rule", {
  fr <- frequencies( reference_pop() )
  ev <- data.frame( L1 = locus( "1:2", type = "separated" ),
                    L2 = locus( "1:1", type = "separated" ) )
  res <- match_probability( ev, fr )
  expect_equal( names( res ), c( "Locus", "Genotype", "Probability" ) )
  p <- function( l, a ) fr$Frequency[fr$Locus == l & fr$Allele == a]
  expect_equal( res$Probability[1], 2 * p( "L1", "1" ) * p( "L1", "2" ) )
  expect_equal( res$Probability[2], p( "L2", "1" )^2 )
  expect_equal( res$Locus, c( "L1", "L2", "Multilocus" ) )
  expect_equal( res$Genotype, c( "1:2", "1:1", NA ) )
  expect_equal( res$Probability[3], prod( res$Probability[1:2] ) )
  one <- frequencies( reference_pop(), stratum = "Population" )
  one <- one[one$Stratum == "R1", ]
  m <- multilocus_assignment( ev, one )
  r1 <- match_probability( ev, one )
  expect_equal( r1$Probability[r1$Locus == "Multilocus"], m$Probability )
})


test_that( "theta gives the Balding-Nichols match probabilities", {
  fr <- frequencies( reference_pop() )
  ev <- data.frame( L1 = locus( "1:2", type = "separated" ),
                    L2 = locus( "1:1", type = "separated" ) )
  th <- 0.03
  res <- match_probability( ev, fr, theta = th )
  p <- function( l, a ) fr$Frequency[fr$Locus == l & fr$Allele == a]
  d <- ( 1 + th ) * ( 1 + 2 * th )
  het <- 2 * ( th + ( 1 - th ) * p( "L1", "1" ) ) * ( th + ( 1 - th ) * p( "L1", "2" ) ) / d
  hom <- ( 2 * th + ( 1 - th ) * p( "L2", "1" ) ) * ( 3 * th + ( 1 - th ) * p( "L2", "1" ) ) / d
  expect_equal( res$Probability[1:2], c( het, hom ) )
  expect_gt( res$Probability[3], match_probability( ev, fr )$Probability[3] )
})


test_that( "relatives use the IBD coefficients", {
  fr <- frequencies( reference_pop() )
  ev <- data.frame( L1 = locus( "1:2", type = "separated" ),
                    L2 = locus( "1:1", type = "separated" ) )
  p <- function( l, a ) fr$Frequency[fr$Locus == l & fr$Allele == a]
  pi <- p( "L1", "1" )
  pj <- p( "L1", "2" )
  q <- p( "L2", "1" )
  sib <- match_probability( ev, fr, relationship = "full-sib" )$Probability
  expect_equal( sib[1:2], c( ( 1 + pi + pj + 2 * pi * pj ) / 4, ( 1 + q )^2 / 4 ) )
  pc <- match_probability( ev, fr, relationship = "parent-child" )$Probability
  expect_equal( pc[1:2], c( ( pi + pj ) / 2, q ) )
  hs <- match_probability( ev, fr, relationship = "half-sib" )$Probability
  expect_equal( hs[2], q / 2 + q^2 / 2 )
  fc <- match_probability( ev, fr, relationship = "first-cousin" )$Probability
  expect_equal( fc[2], q / 4 + 3 * q^2 / 4 )
  expect_error( match_probability( ev, fr, theta = 0.01, relationship = "full-sib" ),
                "only used for relationship" )
})


test_that( "strata, missing loci and unseen alleles", {
  fr <- frequencies( reference_pop(), stratum = "Population" )
  ev <- data.frame( L1 = locus( "3:3", type = "separated" ),
                    L2 = locus() )
  res <- match_probability( ev, fr )
  expect_equal( names( res ), c( "Stratum", "Locus", "Genotype", "Probability" ) )
  expect_equal( res$Locus, c( "L1", "Multilocus", "L1", "Multilocus" ) )
  expect_equal( res$Stratum, c( "R1", "R1", "R2", "R2" ) )
  ev2 <- data.frame( L1 = locus( "4:4", type = "separated" ) )
  expect_warning( r <- match_probability( ev2, fr[fr$Locus == "L1", ] ),
                  "not in the reference" )
  expect_equal( r$Probability[1], 0 )
  r <- match_probability( ev2, fr[fr$Locus == "L1", ], min_freq = 0.05 )
  expect_equal( r$Probability[1], 0.05^2 )
})


test_that( "match_probability() checks its input", {
  fr <- frequencies( reference_pop() )
  ev <- data.frame( L1 = locus( "1:2", type = "separated" ) )
  expect_error( match_probability( data.frame( x = 1 ), fr ), "locus columns" )
  two <- data.frame( L1 = locus( c( "1:2", "1:1" ), type = "separated" ) )
  expect_warning( match_probability( two, fr ), "Only the first" )
  expect_error( match_probability( ev, fr[, -1] ), "frequencies()" )
  expect_error( match_probability( ev, fr, theta = 1 ), "theta" )
  ev3 <- data.frame( L9 = locus( "1:2", type = "separated" ) )
  expect_error( match_probability( ev3, fr ), "no frequencies for locus L9" )
  expect_error( match_probability( data.frame( L1 = locus() ), fr ), "no genotypes" )
  expect_error( match_probability( ev, fr, relationship = "cousin" ) )
})
