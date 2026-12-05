# genotype_matrix: the integer form of diploid locus data used by
# simulate_pop( engine = "matrix" )

.gm_pop <- function( K = 3, N = 8, L = 4, alleles = c( "01", "02" ) ) {
  f <- expand.grid( Allele = alleles,
                    Locus = sprintf( "L%02d", seq_len( L ) ),
                    Population = sprintf( "Pop%02d", seq_len( K ) ),
                    stringsAsFactors = FALSE )
  f$Frequency <- 1 / length( alleles )
  make_populations( f[, c( "Population", "Locus", "Allele", "Frequency" )], N = N )
}


test_that( "round trip to a data.frame is exact for biallelic and multiallelic loci", {
  set.seed( 11 )
  for( al in list( c( "01", "02" ), c( "102", "104", "110", "98" ) ) ) {
    pop <- .gm_pop( alleles = al )
    gm <- as_genotype_matrix( pop )
    expect_s3_class( gm, "genotype_matrix" )
    expect_identical( as.data.frame( gm ), pop[, names( as.data.frame( gm ) )] )
    expect_identical( as_genotype_matrix( gm ), gm )
  }
})


test_that( "to_mv() equals to_mv() on the data.frame, with and without drop.allele", {
  set.seed( 12 )
  pop <- .gm_pop( alleles = c( "A", "B", "C" ) )
  pop$L02 <- locus( rep( "A:B", nrow( pop ) ), type = "separated" )       # a locus with two alleles
  pop$L03 <- locus( rep( "C:C", nrow( pop ) ), type = "separated" )       # a fixed locus
  gm <- as_genotype_matrix( pop )
  expect_identical( to_mv( gm ), to_mv( pop ) )
  expect_identical( to_mv( gm, drop.allele = TRUE ), to_mv( pop, drop.allele = TRUE ) )
})


test_that( "a Population Graph from the matrix is the graph from the data.frame", {
  set.seed( 13 )
  pop <- .gm_pop( K = 6, N = 15, L = 8 )
  gm <- as_genotype_matrix( pop )
  g1 <- popgraph( to_mv( pop ), groups = pop$Population )
  g2 <- popgraph( to_mv( gm ), groups = gm$strata )
  expect_identical( igraph::as_edgelist( g1 ), igraph::as_edgelist( g2 ) )
  expect_identical( igraph::E( g1 )$weight, igraph::E( g2 )$weight )
})


test_that( "other columns are dropped and ID is renumbered within strata", {
  pop <- .gm_pop()
  pop$Extra <- "x"
  pop$Population <- factor( pop$Population )
  x <- as.data.frame( as_genotype_matrix( pop ) )
  expect_false( "Extra" %in% names( x ) )
  expect_identical( x$ID, as.integer( stats::ave( seq_len( nrow( pop ) ), pop$Population,
                                                  FUN = seq_along ) ) )
  expect_type( x$Population, "character" )
})


test_that( "alleles of each genotype are ordered as locus() orders them", {
  pop <- data.frame( Population = c( "A", "A", "A" ),
                     L1 = locus( c( "02:01", "9:10", "01:01" ), type = "separated" ) )
  x <- as.data.frame( as_genotype_matrix( pop ) )
  expected <- c( unclass( locus( c( "02", "01" ) ) ), unclass( locus( c( "9", "10" ) ) ),
                 "01:01" )
  expect_identical( as.character( unclass( x$L1 ) ), expected )
  expect_identical( expected[1:2], c( "01:02", "10:9" ) )
})


test_that( "incomplete, haploid or locus-free data are refused", {
  pop <- .gm_pop()
  bad <- pop
  bad$L01[1] <- NA
  expect_error( as_genotype_matrix( bad ), "missing genotypes" )
  hap <- data.frame( Population = c( "A", "B" ), L1 = locus( c( "01", "02" ), type = "separated" ) )
  expect_error( as_genotype_matrix( hap ), "not diploid" )
  expect_error( as_genotype_matrix( pop[, c( "Population", "ID" )] ), "no locus columns" )
  expect_error( as_genotype_matrix( pop, stratum = "Site" ), "stratum column" )
  expect_error( as_genotype_matrix( 1:3 ), "data.frame" )
})


test_that( "print summarises the matrix", {
  expect_output( print( as_genotype_matrix( .gm_pop() ) ),
                 "24 diploid individuals in 3 strata" )
})
