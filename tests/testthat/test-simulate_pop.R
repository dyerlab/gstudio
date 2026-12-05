
# Helper: build a simple multi-pop test data.frame
.make_sim_pop <- function() {
  f1 <- data.frame(
    Population = "A",
    Locus = rep("Loc1", 2),
    Allele = c("01", "02"),
    Frequency = c(0.5, 0.5)
  )
  f2 <- data.frame(
    Population = "B",
    Locus = rep("Loc1", 2),
    Allele = c("01", "02"),
    Frequency = c(0.5, 0.5)
  )
  freqs <- rbind(f1, f2)
  freqs$Population <- factor(freqs$Population, ordered = TRUE)
  make_populations(freqs, N = 20, F = 0)
}


test_that("single pop, no migration: runs and returns correct N", {
  set.seed(1)
  f1 <- data.frame(
    Population = "A",
    Locus = rep("Loc1", 2),
    Allele = c("01", "02"),
    Frequency = c(0.5, 0.5)
  )
  f1$Population <- factor(f1$Population, ordered = TRUE)
  pop <- make_populations(f1, N = 15, F = 0)
  result <- simulate_pop(pop, mating = "wright_fisher", ngen = 5, verbose = FALSE)
  expect_equal(nrow(result), 15)
  expect_true("Loc1" %in% names(result))
})

test_that("multi-pop with island migration: pops persist, N maintained", {
  set.seed(2)
  pop <- .make_sim_pop()
  mat <- migration_matrix(c("A", "B"), model = "island", m = 0.05)
  evt <- migration_event(mat, start = 1)
  result <- simulate_pop(pop, mating = "wright_fisher", ngen = 5, migration = evt, verbose = FALSE)
  expect_equal(nrow(result), 40)
  expect_equal(sort(unique(result$Population)), c("A", "B"))
  expect_equal(sum(result$Population == "A"), 20)
  expect_equal(sum(result$Population == "B"), 20)
})

test_that("census files created at correct intervals", {
  set.seed(3)
  pop <- .make_sim_pop()
  tdir <- tempfile("census_test")
  result <- simulate_pop(pop, mating = "wright_fisher", ngen = 10, census_interval = 5,
                         census_dir = tdir, verbose = FALSE)
  # Expect gen 5, 10 snapshots
  files <- list.files(tdir, pattern = "\\.rds$")
  expect_true("gen_0005.rds" %in% files)
  expect_true("gen_0010.rds" %in% files)
  # Read back and verify
  snap <- readRDS(file.path(tdir, "gen_0005.rds"))
  expect_equal(nrow(snap), 40)
  unlink(tdir, recursive = TRUE)
})

test_that("temporal regime change: different matrices in different gens", {
  set.seed(4)
  pop <- .make_sim_pop()
  mat1 <- migration_matrix(c("A", "B"), model = "island", m = 0.01)
  mat2 <- migration_matrix(c("A", "B"), model = "island", m = 0.20)
  evt1 <- migration_event(mat1, start = 1, end = 5)
  evt2 <- migration_event(mat2, start = 6)
  result <- simulate_pop(pop, mating = "wright_fisher", ngen = 10, migration = list(evt1, evt2),
                         verbose = FALSE)
  expect_equal(nrow(result), 40)
})

test_that("selfing increases homozygosity over generations", {
  set.seed(5)
  f1 <- data.frame(
    Population = "A",
    Locus = rep("Loc1", 2),
    Allele = c("01", "02"),
    Frequency = c(0.5, 0.5)
  )
  f1$Population <- factor(f1$Population, ordered = TRUE)
  pop <- make_populations(f1, N = 100, F = 0)

  # No selfing
  set.seed(10)
  result_outcross <- simulate_pop(pop, mating = "wright_fisher", ngen = 20, selfing_rate = 0,
                                  verbose = FALSE)
  ho_outcross <- Ho(result_outcross$Loc1)

  # High selfing
  set.seed(10)
  result_selfing <- simulate_pop(pop, mating = "wright_fisher", ngen = 20, selfing_rate = 0.9,
                                 verbose = FALSE)
  ho_selfing <- Ho(result_selfing$Loc1)

  # Selfing should reduce Ho (or at least not be higher on average)
  expect_true(ho_selfing <= ho_outcross + 0.15)
})


test_that( "simulate_pop() validates input", {
  pop <- .make_sim_pop()
  expect_error( simulate_pop( as.list( pop ), 1 ), "data.frame" )
  expect_error( simulate_pop( pop, 1, stratum = "Bogus" ), "stratum" )
  expect_error( simulate_pop( pop, 0 ), "ngen" )
  expect_error( simulate_pop( pop, 1, selfing_rate = 2 ), "selfing_rate" )
})


test_that( "simulate_pop() mutates, reports progress and saves the final census", {
  set.seed( 9 )
  pop <- .make_sim_pop()
  dir <- withr::local_tempdir()
  M <- migration_matrix( c( "A", "B" ), m = 0.1 )
  ev <- migration_event( M, start = 5, end = 6 )
  expect_message(
    out <- simulate_pop( pop, mating = "wright_fisher", ngen = 2, migration = ev,
                         mutation = mutation_model( 0.5, "smm" ),
                         census_dir = dir ),
    "Generation 2/2"
  )
  expect_equal( nrow( out ), nrow( pop ) )
  expect_true( file.exists( file.path( dir, "gen_0002.rds" ) ) )
  expect_false( file.exists( file.path( dir, "gen_0001.rds" ) ) )
})


test_that( "simulate_pop() requires a mating rule", {
  pop <- .make_sim_pop()
  expect_error( simulate_pop( pop, 1, verbose = FALSE ), "Choose a mating rule" )
  expect_error( simulate_pop( pop, 1, mating = "random", verbose = FALSE ),
                "wright_fisher" )
})


test_that( "equal_family makes every adult a mother once when sizes are unchanged", {
  set.seed( 11 )
  pop <- .make_sim_pop()
  pop$Mom <- seq_len( nrow( pop ) )
  out <- simulate_pop( pop, mating = "equal_family", ngen = 1, verbose = FALSE )
  expect_equal( nrow( out ), nrow( pop ) )
  expect_equal( sort( out$Mom ), pop$Mom )
  expect_equal( as.vector( table( out$Population ) ),
                as.vector( table( pop$Population ) ) )
})


test_that( "wright_fisher draws mothers with replacement", {
  set.seed( 12 )
  pop <- .make_sim_pop()
  pop$Mom <- seq_len( nrow( pop ) )
  out <- simulate_pop( pop, mating = "wright_fisher", ngen = 1, verbose = FALSE )
  expect_equal( nrow( out ), nrow( pop ) )
  expect_true( any( duplicated( out$Mom ) ) )
})


test_that( "simulate_pop() accepts a mating function and checks its output", {
  set.seed( 13 )
  pop <- .make_sim_pop()
  clone_first <- function( adults, n ) adults[rep( 1, n ), , drop = FALSE]
  out <- simulate_pop( pop, mating = clone_first, ngen = 1, verbose = FALSE )
  expect_equal( nrow( out ), nrow( pop ) )
  too_few <- function( adults, n ) adults[1, , drop = FALSE]
  expect_error( simulate_pop( pop, mating = too_few, ngen = 1, verbose = FALSE ),
                "must return" )
})


# Each adult homozygous for its own allele, so an offspring is homozygous
# only when selfed
.unique_homozygotes <- function( pops = c( "A", "B" ), n = 30 ) {
  k   <- length( pops ) * n
  all <- sprintf( "a%03d", seq_len( k ) )
  data.frame( Population = rep( pops, each = n ),
              L1 = locus( cbind( all, all ), type = "column" ) )
}


test_that( "selfing happens only through selfing_rate under both rules", {
  set.seed( 21 )
  pop <- .unique_homozygotes()
  for( mating in c( "wright_fisher", "equal_family" ) ) {
    out <- simulate_pop( pop, ngen = 1, mating = mating, verbose = FALSE )
    expect_true( all( is_heterozygote( out$L1 ) ), label = mating )
    out <- simulate_pop( pop, ngen = 1, mating = mating, selfing_rate = 1,
                         verbose = FALSE )
    expect_false( any( is_heterozygote( out$L1 ) ), label = mating )
  }
})


test_that( "equal_family pairs no mother with herself when adults are repeated", {
  set.seed( 22 )
  # migration from A into B leaves B with more adults than its size, and A
  # with fewer, so some mothers in A have two offspring
  pop <- .unique_homozygotes( n = 10 )
  M <- matrix( c( 0.5, 0.5, 0, 1 ), 2, 2, byrow = TRUE,
               dimnames = list( c( "A", "B" ), c( "A", "B" ) ) )
  out <- simulate_pop( pop, ngen = 1, mating = "equal_family",
                       migration = migration_event( M ), verbose = FALSE )
  expect_equal( as.vector( table( out$Population ) ), c( 10L, 10L ) )
  expect_true( all( is_heterozygote( out$L1 ) ) )
})


test_that( ".mate_permutation() keeps counts and avoids self pairs", {
  set.seed( 23 )
  ids <- c( rep( 1:5, 3 ), 6, 7 )
  for( i in 1:50 ) {
    p <- .mate_permutation( ids )
    expect_equal( sort( p ), seq_along( ids ) )
    expect_false( any( ids[p] == ids ) )
  }
  # one individual on more than half the rows: some self pairs are unavoidable
  p <- .mate_permutation( c( 1, 1, 1, 2 ) )
  expect_equal( sort( p ), 1:4 )
  expect_equal( .mate_permutation( 1 ), 1L )
})


test_that( "unused levels of a factor stratum are dropped", {
  set.seed( 24 )
  pop <- .make_sim_pop()
  pop$Population <- factor( pop$Population, levels = c( "A", "B", "Empty" ) )
  out <- simulate_pop( pop, ngen = 2, mating = "wright_fisher", verbose = FALSE )
  expect_equal( sort( unique( as.character( out$Population ) ) ), c( "A", "B" ) )
  expect_equal( nrow( out ), nrow( pop ) )
})


test_that( "allow_extinction drops an emptied population, or stops", {
  pop <- .make_sim_pop()
  M <- matrix( c( 1, 0, 1, 0 ), 2, 2, byrow = TRUE,
               dimnames = list( c( "A", "B" ), c( "A", "B" ) ) )
  evt <- migration_event( M )
  set.seed( 25 )
  expect_message(
    out <- simulate_pop( pop, ngen = 3, mating = "wright_fisher",
                         migration = evt ),
    "Population 'B' went extinct in generation 1"
  )
  expect_equal( unique( as.character( out$Population ) ), "A" )
  expect_equal( nrow( out ), 20 )
  expect_error( simulate_pop( pop, ngen = 3, mating = "wright_fisher",
                              migration = evt, allow_extinction = FALSE,
                              verbose = FALSE ),
                "Population 'B' has no adults in generation 1" )
  expect_error( simulate_pop( pop, ngen = 1, mating = "wright_fisher",
                              allow_extinction = NA ),
                "allow_extinction" )
})


# ---- 1.17.0: matrix engine, parental migration, on_census ----

.sim_k <- function( K = 4, N = 12, L = 3, alleles = c( "01", "02" ) ) {
  f <- expand.grid( Allele = alleles,
                    Locus = sprintf( "L%02d", seq_len( L ) ),
                    Population = sprintf( "Pop%02d", seq_len( K ) ),
                    stringsAsFactors = FALSE )
  f$Frequency <- 1 / length( alleles )
  make_populations( f[, c( "Population", "Locus", "Allele", "Frequency" )], N = N )
}
.sim_evt <- function( K = 4, m = 0.2 ) {
  migration_event( migration_matrix( sprintf( "Pop%02d", seq_len( K ) ),
                                     model = "island", m = m ) )
}

test_that( "matrix engine returns the class it was given, sizes kept", {
  set.seed( 21 )
  pop <- .sim_k()
  r1 <- simulate_pop( pop, ngen = 5, mating = "wright_fisher", migration = .sim_evt(),
                      engine = "matrix", verbose = FALSE )
  expect_s3_class( r1, "data.frame" )
  expect_identical( names( r1 ), names( pop ) )
  expect_true( all( table( r1$Population ) == 12 ) )
  expect_s3_class( r1$L01, "locus" )
  gm <- as_genotype_matrix( pop )
  r2 <- simulate_pop( gm, ngen = 5, mating = "equal_family", migration = .sim_evt(),
                      engine = "matrix", verbose = FALSE )
  expect_s3_class( r2, "genotype_matrix" )
  r3 <- simulate_pop( gm, ngen = 2, mating = "wright_fisher", verbose = FALSE )
  expect_s3_class( r3, "genotype_matrix" )
})

test_that( "parental migration keeps every population at its size, under both engines", {
  set.seed( 22 )
  pop <- .sim_k()
  pop <- pop[!( pop$Population == "Pop04" & pop$ID > 6 ), ]         # unequal sizes
  for( engine in c( "data.frame", "matrix" ) ) for( mating in c( "wright_fisher", "equal_family" ) ) {
    r <- simulate_pop( pop, ngen = 4, mating = mating, migration = .sim_evt( m = 0.5 ),
                       engine = engine, migration_model = "parental", verbose = FALSE )
    expect_identical( as.vector( table( r$Population ) ), c( 12L, 12L, 12L, 6L ) )
    expect_identical( r$ID, as.integer( stats::ave( seq_len( nrow( r ) ), r$Population,
                                                    FUN = seq_along ) ) )
  }
})

test_that( "parental slots: parents' population is drawn with b_ij proportional to N_j m_ji", {
  set.seed( 23 )
  M <- migration_matrix( sprintf( "Pop%02d", 1:5 ), model = "stepping_stone_1d_asym",
                         m_fwd = 0.3, m_rev = 0.1 )
  sizes <- table( rep( sprintf( "Pop%02d", 1:5 ), times = c( 400, 400, 400, 400, 800 ) ) )
  s <- .parental_slots( M, sizes )
  expect_identical( tabulate( s$dest, 5 ), as.integer( sizes ) )
  B <- t( M * as.numeric( sizes ) )
  B <- B / rowSums( B )
  obs <- table( factor( s$dest, 1:5 ), factor( s$src, 1:5 ) )
  expect_equal( matrix( prop.table( obs, 1 ), 5 ), unname( B ), tolerance = 0.06 )
})

test_that( "no migration event: parental and individual are the same model", {
  pop <- .sim_k()
  set.seed( 24 )
  a <- simulate_pop( pop, ngen = 3, mating = "wright_fisher", verbose = FALSE )
  set.seed( 24 )
  b <- simulate_pop( pop, ngen = 3, mating = "wright_fisher", migration_model = "parental",
                     verbose = FALSE )
  expect_identical( a, b )
})

test_that( "the matrix engine refuses a mating function and an unnamed mismatched matrix", {
  pop <- .sim_k()
  f <- function( adults, n ) adults[sample( nrow( adults ), n, TRUE ), ]
  expect_error( simulate_pop( pop, ngen = 1, mating = f, engine = "matrix", verbose = FALSE ),
                "built-in mating rule" )
  bad <- migration_event( matrix( 0.5, 2, 2 ) )
  expect_error( simulate_pop( pop, ngen = 1, mating = "wright_fisher", migration = bad,
                              engine = "matrix", verbose = FALSE ), "one row per population" )
  expect_error( .align_migration( migration_matrix( c( "A", "B" ), m = 0.1 ), c( "A", "C" ) ),
                "does not name" )
  expect_error( simulate_pop( pop, ngen = 1, mating = "wright_fisher", on_census = 3,
                              verbose = FALSE ), "on_census" )
  expect_error( simulate_pop( 1:3, ngen = 1, mating = "wright_fisher" ), "genotype_matrix" )
})

test_that( "on_census collects at each census and the last generation; census files hold the engine form", {
  set.seed( 25 )
  pop <- .sim_k()
  dir <- withr::local_tempdir()
  r <- simulate_pop( pop, ngen = 7, mating = "wright_fisher", engine = "matrix",
                     census_interval = 3, census_dir = dir,
                     on_census = function( x, generation ) c( class( x ), generation ),
                     verbose = FALSE )
  cen <- attr( r, "census" )
  expect_identical( names( cen ), c( "3", "6", "7" ) )
  expect_identical( cen[["6"]], c( "genotype_matrix", "6" ) )
  expect_identical( sort( list.files( dir ) ), c( "gen_0003.rds", "gen_0006.rds", "gen_0007.rds" ) )
  expect_s3_class( readRDS( file.path( dir, "gen_0006.rds" ) ), "genotype_matrix" )
  r2 <- simulate_pop( pop, ngen = 2, mating = "wright_fisher",
                      on_census = function( x, generation ) nrow( x ), verbose = FALSE )
  expect_identical( attr( r2, "census" ), list( `2` = 48L ) )
})

test_that( "matrix engine: full selfing removes heterozygotes; mutation adds valid alleles", {
  set.seed( 26 )
  pop <- .sim_k( K = 2, N = 30, L = 5 )
  r <- simulate_pop( pop, ngen = 12, mating = "wright_fisher", selfing_rate = 1,
                     engine = "matrix", verbose = FALSE )
  het <- mean( vapply( column_class( r, "locus" ), function( l ) mean( is_heterozygote( r[[l]] ) ), 0 ) )
  expect_lt( het, 0.02 )
  for( mm in list( mutation_model( 0.05, "smm" ), mutation_model( 0.05, "iam" ),
                   mutation_model( 0.05, "kam", k = 4 ) ) ) {
    r <- simulate_pop( pop, ngen = 3, mating = "equal_family", mutation = mm,
                       engine = "matrix", verbose = FALSE )
    al <- unique( unlist( lapply( column_class( r, "locus" ), function( l ) alleles( r[[l]] ) ) ) )
    expect_gt( length( al ), 2 )
    expect_true( all( grepl( "^[0-9]+$", al ) ) )
  }
  # non-numeric labels: IAM gives new labels, SMM warns and skips
  pop2 <- data.frame( Population = rep( c( "A", "B" ), each = 10 ),
                      L1 = locus( rep( c( "a:b", "a:a" ), 10 ), type = "separated" ) )
  r <- simulate_pop( pop2, ngen = 2, mating = "wright_fisher",
                     mutation = mutation_model( 0.3, "iam" ), engine = "matrix", verbose = FALSE )
  expect_true( any( grepl( "^iam_", alleles( r$L1 ) ) ) )
  expect_warning( simulate_pop( pop2, ngen = 1, mating = "wright_fisher",
                                mutation = mutation_model( 0.3, "smm" ), engine = "matrix",
                                verbose = FALSE ), "SMM" )
  expect_identical( .gm_mutate( as_genotype_matrix( pop2 ), NULL ), as_genotype_matrix( pop2 ) )
  expect_error( .gm_mutate( as_genotype_matrix( pop2 ), list( rate = 0.1 ) ), "mutation_model" )
})

test_that( "matrix engine: extinction drops the population or stops", {
  pop <- .sim_k( K = 2, N = 5 )
  m <- matrix( c( 0, 1, 0, 1 ), 2, 2, byrow = TRUE, dimnames = list( c( "Pop01", "Pop02" ),
                                                                       c( "Pop01", "Pop02" ) ) )
  evt <- migration_event( m )
  set.seed( 27 )
  expect_message( r <- simulate_pop( pop, ngen = 2, mating = "wright_fisher", migration = evt,
                                     engine = "matrix", verbose = TRUE ), "went extinct" )
  expect_identical( unique( r$Population ), "Pop02" )
  expect_error( simulate_pop( pop, ngen = 1, mating = "wright_fisher", migration = evt,
                              engine = "matrix", allow_extinction = FALSE, verbose = FALSE ),
                "no adults" )
  m2 <- matrix( c( 0, 1, 1, 0 ), 2, 2, dimnames = dimnames( m ) )
  evt2 <- migration_event( m2 )
  expect_true( is.data.frame( simulate_pop( pop, ngen = 1, mating = "wright_fisher",
                                            migration = evt2, engine = "matrix",
                                            verbose = FALSE ) ) )
})

test_that( "data.frame engine, parental model: a mating function and selfing work", {
  set.seed( 28 )
  pop <- .sim_k()
  f <- function( adults, n ) {
    i <- sample( nrow( adults ), n, TRUE )
    mixed_mating( adults[i, ], N = 1, fathers = adults[sample( nrow( adults ), n, TRUE ), ] )
  }
  r <- simulate_pop( pop, ngen = 3, mating = f, migration = .sim_evt(),
                     migration_model = "parental", verbose = FALSE )
  expect_true( all( table( r$Population ) == 12 ) )
  bad <- function( adults, n ) adults[1, ]
  expect_error( simulate_pop( pop, ngen = 1, mating = bad, migration = .sim_evt(),
                              migration_model = "parental", verbose = FALSE ),
                "must return a data.frame" )
})

test_that( "on_census and stop_when leave the simulation's random stream unchanged", {
  pop <- .sim_k()
  set.seed( 31 )
  a <- simulate_pop( pop, ngen = 6, mating = "wright_fisher", migration = .sim_evt(),
                     engine = "matrix", migration_model = "parental", verbose = FALSE )
  set.seed( 31 )
  b <- simulate_pop( pop, ngen = 6, mating = "wright_fisher", migration = .sim_evt(),
                     engine = "matrix", migration_model = "parental", census_interval = 2,
                     on_census = function( x, generation ) runif( 5 ),
                     stop_when = function( x, generation ) runif( 1 ) > 2,
                     verbose = FALSE )
  expect_identical( a, b[names( a )] )
  expect_null( attr( b, "stopped_at" ) )
})

test_that( "stop_when ends the run at a census generation", {
  set.seed( 32 )
  r <- simulate_pop( .sim_k(), ngen = 20, mating = "wright_fisher", engine = "matrix",
                     census_interval = 3,
                     on_census = function( x, generation ) generation,
                     stop_when = function( x, generation ) generation >= 7,
                     verbose = FALSE )
  expect_identical( attr( r, "stopped_at" ), 9L )
  expect_identical( names( attr( r, "census" ) ), c( "3", "6", "9" ) )
  expect_error( simulate_pop( .sim_k(), ngen = 1, mating = "wright_fisher", stop_when = 1,
                              verbose = FALSE ), "stop_when" )
  # with no random state yet, a callback's draws are not left behind
  if( exists( ".Random.seed", envir = globalenv() ) ) {
    old <- get( ".Random.seed", envir = globalenv() )
    on.exit( assign( ".Random.seed", old, envir = globalenv() ) )
    rm( ".Random.seed", envir = globalenv() )
  }
  .keep_seed( runif( 1 ) )
  expect_false( exists( ".Random.seed", envir = globalenv(), inherits = FALSE ) )
})

test_that( "population_graph() and to_genepop() take a genotype_matrix", {
  set.seed( 33 )
  pop <- .sim_k( K = 5, N = 15, L = 6 )
  gm <- as_genotype_matrix( pop )
  g1 <- population_graph( pop )
  g2 <- population_graph( gm )
  expect_identical( igraph::as_edgelist( g1 ), igraph::as_edgelist( g2 ) )
  expect_s3_class( population_graph( gm, numLoci = 4 ), "popgraph" )
  expect_identical( to_genepop( gm ), to_genepop( as.data.frame( gm ) ) )
})
