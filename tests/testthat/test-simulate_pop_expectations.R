## simulate_pop() against population-genetic expectations: drift in isolated
## demes (Wright 1931) and F_ST in the finite island model, the checks that
## found the extra drift under migration fixed in 1.17.0.  Statistical and a
## few seconds each, so not run on CRAN; seeds are fixed.

# K demes of N diploids at L biallelic loci, all at p = 0.5
.ex_start <- function( K, N, L ) {
  f <- expand.grid( Allele = c( "01", "02" ),
                    Locus = sprintf( "L%02d", seq_len( L ) ),
                    Population = sprintf( "Pop%02d", seq_len( K ) ),
                    stringsAsFactors = FALSE )
  f$Frequency <- 0.5
  make_populations( f[, c( "Population", "Locus", "Allele", "Frequency" )],
                    N = N )
}

# Hs (mean over demes of 1 - sum p^2) and Ht (1 - sum pbar^2), averaged over
# loci, from the whole population
.ex_hs_ht <- function( pop ) {
  fr <- frequencies( pop, stratum = "Population" )
  h  <- aggregate( Frequency ~ Stratum + Locus, fr,
                   function( p ) 1 - sum( p^2 ) )
  pb <- aggregate( Frequency ~ Locus + Allele, fr, mean )
  ht <- aggregate( Frequency ~ Locus, pb, function( p ) 1 - sum( p^2 ) )
  c( hs = mean( h$Frequency ), ht = mean( ht$Frequency ) )
}

# Exact expectation of F_ST = (Ht - Hs) / Ht in the finite island model with
# migration then binomial sampling of 2 Ne genes, from the moment recursion
# for S = E[p_i p_k] at p0 = 1/2 (Takahata 1983 is its large-N limit)
.ex_fst_island <- function( K, Ne, m, ngen ) {
  M <- matrix( m / ( K - 1 ), K, K )
  diag( M ) <- 1 - m
  u <- 0.5
  S <- matrix( u^2, K, K )
  for( t in seq_len( ngen ) ) {
    S <- M %*% S %*% t( M )
    d <- diag( S )
    diag( S ) <- d + ( u - d ) / ( 2 * Ne )
  }
  hs <- 2 * ( u - mean( diag( S ) ) )
  ht <- 2 * ( u - mean( S ) )
  ( ht - hs ) / ht
}

# Ne implied by the decay of Hs in isolated demes:
# log( H_t / H_0 ) = t log( 1 - 1 / ( 2 Ne ) )
.ex_drift_ne <- function( mating, K = 20, N = 20, L = 10, ngen = 40,
                          step = 10 ) {
  pop <- .ex_start( K, N, L )
  H <- .ex_hs_ht( pop )[["hs"]]
  gen <- 0
  for( g in seq( step, ngen, by = step ) ) {
    pop <- simulate_pop( pop, ngen = step, mating = mating, verbose = FALSE )
    H   <- c( H, .ex_hs_ht( pop )[["hs"]] )
    gen <- c( gen, g )
  }
  b <- stats::coef( stats::lm( log( H / H[1] ) ~ 0 + gen ) )[[1]]
  1 / ( 2 * ( 1 - exp( b ) ) )
}

# Mean F_ST over n censuses, gap generations apart, after burn generations
.ex_island_fst <- function( mating, K = 10, N = 20, L = 20, Nm = 1,
                            burn = 100, n = 8, gap = 10 ) {
  pop <- .ex_start( K, N, L )
  evt <- migration_matrix( sprintf( "Pop%02d", seq_len( K ) ),
                           model = "island",
                           m = Nm / N ) |>
    migration_event()
  pop <- simulate_pop( pop, ngen = burn, migration = evt, mating = mating,
                       verbose = FALSE )
  f <- numeric( n )
  for( j in seq_len( n ) ) {
    pop  <- simulate_pop( pop, ngen = gap, migration = evt, mating = mating,
                          verbose = FALSE )
    x    <- .ex_hs_ht( pop )
    f[j] <- ( x[["ht"]] - x[["hs"]] ) / x[["ht"]]
  }
  list( fst = mean( f ), ngen = burn + n * gap )
}


test_that( "drift in isolated demes: Ne is about N (wright_fisher) and 2N - 1 (equal_family)", {
  skip_on_cran()
  set.seed( 1931 )
  # 20 demes of N = 20; expected Ne = N + 1/2 = 20.5 without selfing, and
  # 2N - 1 = 39 with equal family sizes
  ne_wf <- .ex_drift_ne( "wright_fisher" )
  ne_ef <- .ex_drift_ne( "equal_family" )
  expect_gt( ne_wf, 16 )
  expect_lt( ne_wf, 26 )
  expect_gt( ne_ef, 30 )
  expect_lt( ne_ef, 55 )
})


test_that( "finite island model: F_ST is near its expectation under both rules", {
  skip_on_cran()
  # 10 demes of 20 at Nm = 1.  Moving whole individuals in random numbers,
  # and (equal_family) family sizes that are unequal when migration changes a
  # deme's size, add some drift to the gametic model, so simulated F_ST runs
  # about 1.15 - 1.45 times the exact value; the extra resampling removed in
  # 1.17.0 gave 1.6 - 1.8 (wright_fisher) and 2.1 - 2.5 (equal_family).
  set.seed( 1983 )
  wf <- .ex_island_fst( "wright_fisher" )
  ratio_wf <- wf$fst / .ex_fst_island( 10, 20.5, 0.05, wf$ngen )
  ef <- .ex_island_fst( "equal_family" )
  ratio_ef <- ef$fst / .ex_fst_island( 10, 39, 0.05, ef$ngen )
  expect_gt( ratio_wf, 0.9 )
  expect_lt( ratio_wf, 1.5 )
  expect_gt( ratio_ef, 0.9 )
  expect_lt( ratio_ef, 1.8 )
  # less drift under equal family sizes
  expect_lt( ef$fst, wf$fst )
})


test_that( "the realized migration rate is the nominal m", {
  skip_on_cran()
  set.seed( 2009 )
  # fraction of offspring whose mother was an immigrant (mixed_mating() copies
  # the mother's non-locus columns, so Origin is the mother's birth deme)
  K <- 20
  start <- .ex_start( K, 50, 2 )
  start$Population <- as.character( start$Population )
  for( mating in c( "wright_fisher", "equal_family" ) ) {
    evt <- migration_matrix( sprintf( "Pop%02d", seq_len( K ) ),
                             model = "island",
                             m = 0.08 ) |>
      migration_event()
    f <- replicate( 20, {
      x <- start
      x$Origin <- x$Population
      y <- simulate_pop( x, ngen = 1, migration = evt, mating = mating,
                         verbose = FALSE )
      mean( y$Population != y$Origin )
    })
    expect_equal( mean( f ), 0.08, tolerance = 0.15, label = mating )
  }
})


test_that( "matrix engine and parental migration meet the same expectations", {
  skip_on_cran()
  set.seed( 2026 )
  # drift in isolated demes on the matrix engine
  ne_wf <- mean( replicate( 3, {
    pop <- as_genotype_matrix( .ex_start( 20, 20, 10 ) )
    H <- .ex_hs_ht( as.data.frame( pop ) )[["hs"]]
    for( g in 1:4 ) {
      pop <- simulate_pop( pop, ngen = 10, mating = "wright_fisher", engine = "matrix",
                           verbose = FALSE )
      H <- c( H, .ex_hs_ht( as.data.frame( pop ) )[["hs"]] )
    }
    b <- stats::coef( stats::lm( log( H / H[1] ) ~ 0 + c( 0, 10, 20, 30, 40 ) ) )[[1]]
    1 / ( 2 * ( 1 - exp( b ) ) )
  } ) )
  expect_gt( ne_wf, 16 )
  expect_lt( ne_wf, 26 )

  # finite island: parental migration under Wright-Fisher mating removes the
  # excess from moving whole adults in random numbers
  K <- 10
  N <- 20
  evt <- migration_event( migration_matrix( sprintf( "Pop%02d", seq_len( K ) ),
                                            model = "island", m = 1 / N ) )
  fst <- replicate( 4, {
    pop <- simulate_pop( .ex_start( K, N, 20 ), ngen = 100, mating = "wright_fisher",
                         migration = evt, engine = "matrix", migration_model = "parental",
                         verbose = FALSE )
    f <- numeric( 8 )
    for( j in 1:8 ) {
      pop <- simulate_pop( pop, ngen = 10, mating = "wright_fisher", migration = evt,
                           engine = "matrix", migration_model = "parental", verbose = FALSE )
      x <- .ex_hs_ht( pop )
      f[j] <- ( x[["ht"]] - x[["hs"]] ) / x[["ht"]]
    }
    mean( f )
  } )
  ratio <- mean( fst ) / .ex_fst_island( K, N + 0.5, 1 / N, 180 )
  expect_gt( ratio, 0.85 )
  expect_lt( ratio, 1.2 )
})
