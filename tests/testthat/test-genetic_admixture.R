# Two clusters with nearly private alleles; the first 20 individuals
# are pure cluster A, the next 20 pure B and the last 20 half and half.
admix_sim <- function( L = 20, seed = 1 ) {
  set.seed( seed )
  pa <- c( 0.45, 0.45, 0.05, 0.05 )
  pb <- rev( pa )
  q <- c( rep( 1, 20 ), rep( 0, 20 ), rep( 0.5, 20 ) )
  df <- data.frame( Group = rep( c( "A", "B", "AB" ), each = 20 ) )
  for( l in seq_len( L ) ) {
    g <- vapply( q, function( qi ) {
      a <- vapply( 1:2, function( j ) {
        p <- if( stats::runif( 1 ) < qi ) pa else pb
        sample( 4, 1, prob = p )
      }, integer( 1 ) )
      paste( sort( a ), collapse = ":" )
    }, character( 1 ) )
    df[[paste0( "L", l )]] <- locus( g, type = "separated" )
  }
  list( data = df, q = q )
}


test_that( "EM recovers known ancestry proportions", {
  s <- admix_sim()
  res <- genetic_admixture( s$data, K = 2, stratum = "Group" )
  expect_equal( names( res ), c( "Stratum", "Cluster_1", "Cluster_2" ) )
  expect_equal( nrow( res ), 60 )
  expect_equal( rowSums( res[, 2:3] ), rep( 1, 60 ) )
  # Labels are arbitrary: match the cluster that tracks q
  q1 <- res$Cluster_1
  if( cor( q1, s$q ) < 0 )
    q1 <- 1 - q1
  expect_lt( sqrt( mean( ( q1 - s$q )^2 ) ), 0.1 )
  expect_equal( attr( res, "mode" ), "EM" )
  expect_length( attr( res, "starts" ), 10 )
  expect_equal( attr( res, "loglik" ), max( attr( res, "starts" ) ) )
})


test_that( "Gibbs recovers known ancestry proportions", {
  s <- admix_sim()
  res <- genetic_admixture( s$data,
                            K = 2,
                            mode = "Gibbs",
                            burnin = 200,
                            iter = 400 )
  q1 <- res$Cluster_1
  if( cor( q1, s$q ) < 0 )
    q1 <- 1 - q1
  expect_lt( sqrt( mean( ( q1 - s$q )^2 ) ), 0.1 )
  expect_equal( dim( attr( res, "sd" ) ), c( 60L, 2L ) )
  expect_length( attr( res, "trace" ), 600 )
  expect_true( is.finite( attr( res, "lnPD" ) ) )
  expect_true( attr( res, "alpha" ) > 0 )
})


test_that( "cluster frequencies sum to one within each locus", {
  s <- admix_sim( L = 5 )
  for( m in c( "EM", "Gibbs" ) ) {
    res <- genetic_admixture( s$data,
                              K = 3,
                              mode = m,
                              burnin = 50,
                              iter = 50 )
    f <- attr( res, "frequencies" )
    expect_equal( names( f ), c( "Cluster", "Locus", "Allele", "Frequency" ) )
    tot <- tapply( f$Frequency, paste( f$Cluster, f$Locus ), sum )
    expect_equal( as.vector( tot ), rep( 1, 15 ) )
  }
})


test_that( "clusters are numbered by decreasing mean membership", {
  s <- admix_sim( L = 5 )
  res <- genetic_admixture( s$data, K = 3 )
  m <- colMeans( res )
  expect_equal( order( m, decreasing = TRUE ), 1:3 )
})


test_that( "K = 1 gives everyone full membership", {
  s <- admix_sim( L = 3 )
  res <- genetic_admixture( s$data, K = 1 )
  expect_equal( res$Cluster_1, rep( 1, 60 ) )
  g <- genetic_admixture( s$data, K = 1, mode = "Gibbs",
                          burnin = 10, iter = 10 )
  expect_true( is.na( attr( g, "alpha" ) ) )
})


test_that( "missing genotypes are skipped and empty individuals are NA", {
  s <- admix_sim( L = 3 )
  df <- s$data
  for( l in c( "L1", "L2", "L3" ) )
    df[[l]][1] <- NA
  df$L1[2] <- NA
  res <- genetic_admixture( df, K = 2 )
  expect_true( all( is.na( res[1, ] ) ) )
  expect_false( any( is.na( res[-1, ] ) ) )
})


test_that( "stratum comes from group_by() and bad input is refused", {
  s <- admix_sim( L = 3 )
  res <- genetic_admixture( dplyr::group_by( s$data, Group ), K = 2 )
  expect_equal( res$Stratum, s$data$Group )
  expect_error( genetic_admixture( s$data, K = 0 ), "K must be" )
  expect_error( genetic_admixture( s$data, K = 1.5 ), "K must be" )
  expect_error( genetic_admixture( s$data, stratum = "Nope" ), "not in" )
  expect_error( genetic_admixture( data.frame( x = 1:3 ) ), "no locus" )
})
