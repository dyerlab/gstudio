test_that( "assignment_test() matches multilocus_assignment() without leaving out", {
  df <- small_pops()
  fr <- frequencies( df, stratum = "Population" )
  res <- assignment_test( df, leave_one_out = FALSE, min_freq = 0.01 )
  expect_equal( names( res ), c( "Stratum", "Assigned", "Posterior" ) )
  expect_equal( nrow( res ), nrow( df ) )
  expect_equal( res$Stratum, df$Population )
  for( i in seq_len( nrow( df ) ) ) {
    m <- multilocus_assignment( df[i, ], fr, min_freq = 0.01 )
    expect_equal( res$Assigned[i], m$Stratum[1] )
    expect_equal( res$Posterior[i], m$Posterior[1] )
  }
})


test_that( "leave_one_out removes the individual from its own stratum", {
  df <- small_pops()
  res <- assignment_test( df )
  for( i in c( 1, 6, 11 ) ) {
    fr <- frequencies( df[-i, ], stratum = "Population" )
    m <- multilocus_assignment( df[i, ], fr, min_freq = 0.01 )
    expect_equal( res$Assigned[i], m$Stratum[1] )
    expect_equal( res$Posterior[i], m$Posterior[1] )
  }
})


test_that( "leaving one out lowers accuracy on small samples", {
  data( arapat, envir = environment() )
  mainland <- droplevels( arapat[arapat$Species == "Mainland", ] )
  loo <- assignment_test( mainland )
  naive <- assignment_test( mainland, leave_one_out = FALSE )
  expect_lt( mean( loo$Stratum == loo$Assigned ),
             mean( naive$Stratum == naive$Assigned ) )
})


test_that( "assignment_test() uses the grouping and checks its input", {
  df <- small_pops()
  grouped <- dplyr::group_by( dplyr::rename( df, Site = Population ), Site )
  expect_equal( assignment_test( grouped ), assignment_test( df ) )
  expect_error( assignment_test( df, stratum = "Site" ), "cannot find column .Site." )
  expect_error( assignment_test( 1:3 ), "must be a data.frame" )
  expect_error( assignment_test( df[, "Population", drop = FALSE] ), "no locus columns" )
  bad <- df
  bad$Population[1] <- NA
  expect_error( assignment_test( bad ), "missing values" )
  expect_error( assignment_test( df, min_freq = -1 ), "min_freq" )
  hap <- data.frame( Population = c( "A", "B" ),
                     L1 = locus( c( "1", "2" ), type = "separated" ) )
  expect_error( assignment_test( hap ), "not diploid" )
})


test_that( "an individual with no genotypes is not assigned", {
  df <- small_pops()
  df$L1[3] <- locus()
  df$L2[3] <- locus()
  res <- assignment_test( df )
  expect_true( is.na( res$Assigned[3] ) )
  expect_true( is.na( res$Posterior[3] ) )
  expect_false( anyNA( res$Assigned[-3] ) )
})


test_that( "with min_freq = 0 an individual excluded everywhere is not assigned", {
  df <- data.frame( Population = c( "A", "A", "B", "B" ),
                    L1 = locus( c( "1:1", "1:1", "2:2", "3:3" ), type = "separated" ) )
  res <- assignment_test( df, min_freq = 0 )
  expect_true( is.na( res$Assigned[4] ) )
})
