
test_that( "testing",{
  AA <- locus( c("A","A") )
  AB <- locus( c("A","B") )
  loci <- c(AA,AB) 
  momID <- c("A","B") 
  df <- data.frame( ID=factor(momID), TPI=loci )
  
  expect_that( mixed_mating(), throws_error())
  
  o <- mixed_mating(df, s=0)
  expect_that( o , is_a("data.frame") )
  expect_that( names(o), is_equivalent_to( c("ID","TPI")))
  expect_that( nrow(o), equals(2) )
  
  o <- mixed_mating(df[1,], s=1, N=10)
  expect_that( nrow(o), equals(10) )
  expect_that( names(o), is_equivalent_to( c("ID","TPI")))
  
  expect_true( sum( is_heterozygote(o$TPI))==0 )
  
})

test_that( "offspring are Mendelian and missing genotypes propagate", {
  set.seed( 1 )
  df <- data.frame( ID = 1:3,
                    L1 = c( locus( c( "12", "12" ) ),
                            locus( c( "9", "9" ) ),
                            locus() ) )
  o <- mixed_mating( df[1, ], N = 20, s = 1 )
  expect_true( all( as.character( o$L1 ) == "12:12" ) )

  # mother 12:12 x father 9:9 always gives the heterozygote, sorted as locus()
  pair <- .offspring_genotypes( rep( "12:12", 50 ), rep( "9:9", 50 ) )
  expect_s3_class( pair, "locus" )
  expect_true( all( as.character( pair ) == as.character( locus( c( "9", "12" ) ) ) ) )

  # either parent missing gives a missing offspring
  miss <- .offspring_genotypes( c( "", "A:B" ), c( "A:A", "" ) )
  expect_true( all( is.na( miss ) ) )
})

test_that( "segregation is 1:2:1 and ID / OffID are set", {
  set.seed( 2 )
  df <- data.frame( ID = 1, OffID = 0, L1 = locus( c( "A", "B" ) ) )
  o  <- mixed_mating( df, N = 4000, s = 1 )
  expect_equal( o$ID, seq_len( 4000 ) )
  expect_equal( o$OffID, seq_len( 4000 ) )
  tab <- table( as.character( o$L1 ) ) / 4000
  expect_equal( as.numeric( tab[c( "A:A", "A:B", "B:B" )] ),
                c( 0.25, 0.5, 0.25 ),
                tolerance = 0.03 )
})

test_that( "with s = 0 every adult is a mother once", {
  set.seed( 3 )
  df <- data.frame( Population = "P", ID = 1:10, Mom = 1:10 )
  df$L1 <- rep( locus( c( "A", "B" ) ), 10 )
  o  <- mixed_mating( df, N = 2 )
  expect_equal( nrow( o ), 20 )
  expect_equal( as.vector( table( o$Mom ) ), rep( 2L, 10 ) )
  expect_equal( names( o ), names( df ) )
})


test_that( "mixed_mating() checks input and resamples Sex", {
  df <- data.frame( Sex = c( "F", "M", "F", "M" ),
                    TPI = locus( c( "A:A", "A:B", "B:B", "A:B" ),
                                 type = "separated" ) )
  expect_error( mixed_mating( df, s = 2 ), "\\[0,1\\]" )
  expect_error( mixed_mating( as.matrix( df ) ), "data.frame" )
  expect_error( mixed_mating( data.frame( x = 1 ) ), "locus object" )
  expect_error( mixed_mating( df, N = 0 ), "N must be" )
  set.seed( 7 )
  o <- mixed_mating( df, N = 3 )
  expect_equal( nrow( o ), 12 )
  expect_true( all( o$Sex %in% c( "F", "M" ) ) )
})


test_that( "with s > 0 the table of mothers is still used as given", {
  set.seed( 4 )
  df <- data.frame( Population = "P", Mom = 1:10 )
  df$L1 <- rep( locus( c( "A", "B" ) ), 10 )
  o <- mixed_mating( df, N = 1, s = 0.5 )
  expect_equal( sort( o$Mom ), 1:10 )
  o <- mixed_mating( df[c( 1, 1, 2 ), ], N = 1, s = 0.5 )
  expect_equal( as.vector( table( o$Mom ) ), c( 2L, 1L ) )
})


test_that( "fathers pair with mothers row for row, and s = 1 ignores them", {
  set.seed( 5 )
  moms <- data.frame( ID = 1:50, L1 = rep( locus( c( "A", "A" ) ), 50 ) )
  dads <- data.frame( ID = 1:50, L1 = rep( locus( c( "B", "B" ) ), 50 ) )
  o <- mixed_mating( moms, fathers = dads )
  expect_true( all( as.character( o$L1 ) == "A:B" ) )
  o <- mixed_mating( moms, s = 1, fathers = dads )
  expect_true( all( as.character( o$L1 ) == "A:A" ) )
  expect_error( mixed_mating( moms, fathers = dads[1:3, ] ), "one row per row" )
  expect_error( mixed_mating( moms, fathers = data.frame( ID = 1:50 ) ),
                "same locus columns" )
})


test_that( "without fathers, no row is its own father when s = 0", {
  set.seed( 6 )
  all <- sprintf( "a%02d", 1:40 )
  df <- data.frame( ID = 1:40, L1 = locus( cbind( all, all ), type = "column" ) )
  for( i in 1:5 )
    expect_true( all( is_heterozygote( mixed_mating( df )$L1 ) ) )
})
