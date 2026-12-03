test_that( "exclusion_test() returns one row per individual", {
  df <- small_pops()
  set.seed( 1 )
  res <- exclusion_test( df, nsim = 99 )
  expect_equal( names( res ), c( "Stratum", "LogLik", "p.value" ) )
  expect_equal( nrow( res ), nrow( df ) )
  expect_true( all( res$p.value > 0 & res$p.value <= 1 ) )
  expect_true( all( ( res$p.value * 100 ) %% 1 < 1e-8 ) )
})


test_that( "LogLik is the genotype's log-likelihood in its own stratum", {
  df <- small_pops()
  set.seed( 1 )
  res <- exclusion_test( df, nsim = 9, leave_one_out = FALSE )
  fr <- frequencies( df, stratum = "Population" )
  for( i in c( 2, 7, 12 ) ) {
    m <- multilocus_assignment( df[i, ], fr, min_freq = 0.01, verbose = TRUE )
    expect_equal( res$LogLik[i], m$LogLik[m$Stratum == df$Population[i]] )
  }
})


test_that( "a genotype from another population is flagged", {
  set.seed( 42 )
  n <- 40
  geno <- function( al ) {
    paste( sample( al, n, replace = TRUE ), sample( al, n, replace = TRUE ), sep = ":" )
  }
  df <- data.frame( Population = rep( c( "A", "B" ), each = n ),
                    L1 = locus( c( geno( 1:3 ), geno( 4:6 ) ), type = "separated" ),
                    L2 = locus( c( geno( 1:3 ), geno( 4:6 ) ), type = "separated" ) )
  df$Population[1] <- "B"            # an A genotype sampled in B
  res <- exclusion_test( df, nsim = 999 )
  expect_lt( res$p.value[1], 0.01 )
  expect_gt( stats::median( res$p.value[-1] ), 0.1 )
})


test_that( "the null uses only the loci an individual is genotyped at", {
  df <- small_pops()
  df$L2[5] <- locus()
  set.seed( 3 )
  a <- exclusion_test( df, nsim = 199 )
  set.seed( 3 )
  b <- exclusion_test( df[, c( "Population", "L1" )], nsim = 199 )
  expect_equal( a$LogLik[5], b$LogLik[5] )
  expect_false( is.na( a$p.value[5] ) )
})


test_that( "exclusion_test() handles F, empty individuals and bad input", {
  df <- small_pops()
  set.seed( 2 )
  expect_silent( res <- exclusion_test( df, nsim = 49, F = 0.5 ) )
  expect_true( all( is.finite( res$LogLik ) ) )
  df$L1[1] <- locus()
  df$L2[1] <- locus()
  res <- exclusion_test( df, nsim = 49 )
  expect_true( is.na( res$p.value[1] ) )
  expect_error( exclusion_test( df, nsim = 0 ), "nsim" )
  expect_error( exclusion_test( df, stratum = "Site" ), "cannot find column" )
  one <- data.frame( Population = c( "A", "B", "B" ),
                     L1 = locus( c( "1:1", "1:2", "2:2" ), type = "separated" ) )
  expect_true( is.na( exclusion_test( one, nsim = 9 )$p.value[1] ) )
})
