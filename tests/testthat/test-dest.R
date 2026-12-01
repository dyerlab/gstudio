 
test_that("checking",{
   
  loci.fixed <- c( locus( c(1,1) ),
                   locus( c(1,1) ),
                   locus( c(1,1) ),
                   locus( c(1,1) ),
                   locus( c(1,1) ),
                   locus( c(1,1) ),
                   locus( c(1,1) ),
                   locus( c(1,1) ) )
  
  
  pops <- factor( rep( c("A","B"), each=4 ) )
  
  # Monomorphic locus: D is undefined
  est <- Dest( loci.fixed, pops )
  expect_true( is.na(est$Dest) )
  
  
  loci.fixed <- c( locus( c(1,1) ),
                   locus( c(1,1) ),
                   locus( c(1,1) ),
                   locus( c(1,1) ),
                   locus( c(2,2) ),
                   locus( c(2,2) ),
                   locus( c(2,2) ),
                   locus( c(2,2) ) )
  
  est <- Dest( loci.fixed, pops, size.correct=FALSE )
  # Fixed for alternate alleles: complete differentiation, D = 1
  expect_that( est$Dest, equals(1) )
  
  loci <- c( locus( c(1,1) ),
             locus( c(1,2) ),
             locus( c(1,2) ),
             locus( c(1,1) ),
             locus( c(2,2) ),
             locus( c(2,1) ),
             locus( c(2,1) ),
             locus( c(2,2) ) )
  
  est <- Dest( loci, pops,  size.correct=FALSE )
  expect_that( est$Dest, equals( (0.5-0.375) / (1-0.375) * 2 ) )
  
  loci2 <- c( locus( c(1,1) ),
             locus( c(2,2) ),
             locus( c(1,2) ),
             locus( c(1,1) ),
             locus( c(1,2) ),
             locus( c(2,1) ),
             locus( c(2,1) ),
             locus( c(2,2) ) )
  
  est <- Dest( loci2,pops,  size.correct=FALSE )
  expect_that( est$Dest, equals( (0.5-0.46875) / (1-0.46875) * 2 ) )
  
  df <- data.frame(Population=pops, TPI=loci, PGM=loci2 )
  est <- Dest( df )
  expect_that( est, is_a("data.frame") )
  expect_that( dim(est)[1], equals(3))
  expect_that( dim(est)[2], equals(5))
  expect_that( names(est), is_equivalent_to( c("Locus","Dest","Hs","Ht","P")))
  expect_that( est$Locus, is_equivalent_to( c("TPI","PGM","Multilocus")))
  # When nperm = 0, P should be NA rather than recycling Dest
  expect_true( all( is.na(est$P) ) )
})

test_that( "Dest(), Gst() and Gst_prime() check their input", {
  df <- small_pops()
  expect_error( Dest( df, stratum = "Bogus" ), "stratum" )
  expect_error( Dest( 1:3, stratum = 1:3 ), "locus" )
  expect_error( Dest( df$L1, stratum = 1:3 ), "same size" )

  expect_error( Gst( 1:3, stratum = 1:3 ), "locus" )
  expect_error( Gst( df$L1, stratum = 1:3 ), "same length" )

  expect_error( Gst_prime( 1:3, stratum = 1:3 ), "locus" )
  expect_error( Gst_prime( df$L1 ), "specify strata" )
  expect_error( Gst_prime( df$L1, stratum = 1:3 ), "same size" )

  expect_error( .structure_table( "gst", "Gst", data.frame( Population = 1 ),
                                  "Population", 0, TRUE ),
                "some loci" )
  expect_error( .structure_table( "gst", "Gst", df, "Bogus", 0, TRUE ),
                "stratum" )
})


test_that( "single-locus Dest() and Gst() report permutation p-values", {
  df <- small_pops()
  set.seed( 4 )
  d <- Dest( df$L1, stratum = df$Population, nperm = 19 )
  g <- Gst( df$L1, stratum = df$Population, nperm = 19 )
  expect_true( "P" %in% names( d ) )
  expect_true( "P" %in% names( g ) )
  expect_true( d$P > 0 && d$P <= 1 )
  expect_true( g$P > 0 && g$P <= 1 )
})
