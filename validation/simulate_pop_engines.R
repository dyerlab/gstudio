## Validation of simulate_pop() 1.17.0 engines and migration models
##
## Runs every combination of engine ("data.frame", "matrix"), migration model
## ("individual", "parental") and mating rule ("wright_fisher",
## "equal_family") against three expectations, with replicates:
##   1. drift in isolated demes: Ne implied by the decay of Hs
##      (about N + 1/2 for wright_fisher, 2N - 1 for equal_family);
##   2. F_ST in the finite island model against the exact moment recursion;
##   3. the realized migration rate (fraction of offspring whose mother, or
##      whose parents' population, is not the offspring's population).
## and times one generation at the scale of the Genetic Gravity simulations
## (25 demes of 100 diploids, 20 loci) with and without building a
## Population Graph.  Writes validation/simulate_pop_engines.csv and .md.
##
## Run from the package root:  Rscript validation/simulate_pop_engines.R

suppressMessages( pkgload::load_all( ".", quiet = TRUE ) )
set.seed( 20261204 )
REPS <- as.integer( Sys.getenv( "GS_VALIDATION_REPS", "10" ) )

.start <- function( K, N, L ) {
  f <- expand.grid( Allele = c( "01", "02" ),
                    Locus = sprintf( "L%02d", seq_len( L ) ),
                    Population = sprintf( "Pop%02d", seq_len( K ) ),
                    stringsAsFactors = FALSE )
  f$Frequency <- 0.5
  make_populations( f[, c( "Population", "Locus", "Allele", "Frequency" )], N = N )
}

# Hs and Ht averaged over loci, straight from a genotype_matrix
.hs_ht <- function( gm ) {
  dm <- to_mv( gm )
  dm <- dm[, seq( 1, ncol( dm ), by = 2 ), drop = FALSE]     # one allele per biallelic locus
  p  <- rowsum( dm, gm$strata ) / as.vector( table( gm$strata ) )
  pb <- colMeans( p )
  c( hs = mean( 1 - p^2 - ( 1 - p )^2 ), ht = mean( 1 - pb^2 - ( 1 - pb )^2 ) )
}

.fst_island <- function( K, Ne, m, ngen ) {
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

.sim <- function( pop, ngen, arm, migration = NULL )
  simulate_pop( pop, ngen = ngen, mating = arm$mating, migration = migration,
                engine = arm$engine, migration_model = arm$model, verbose = FALSE )

# 1. drift: isolated demes (the migration model does not apply)
drift_ne <- function( arm, K = 20, N = 20, L = 10, ngen = 40, step = 10 ) {
  pop <- as_genotype_matrix( .start( K, N, L ) )
  H <- .hs_ht( pop )[["hs"]]
  gen <- 0
  for( g in seq( step, ngen, by = step ) ) {
    pop <- .sim( pop, step, arm )
    H <- c( H, .hs_ht( pop )[["hs"]] )
    gen <- c( gen, g )
  }
  b <- stats::coef( stats::lm( log( H / H[1] ) ~ 0 + gen ) )[[1]]
  1 / ( 2 * ( 1 - exp( b ) ) )
}

# 2. island F_ST at Nm = 1: mean over 8 censuses after a burn-in of 100
island_fst <- function( arm, K = 10, N = 20, L = 20, Nm = 1, burn = 100, n = 8, gap = 10 ) {
  evt <- migration_event( migration_matrix( sprintf( "Pop%02d", seq_len( K ) ),
                                            model = "island", m = Nm / N ) )
  pop <- .sim( as_genotype_matrix( .start( K, N, L ) ), burn, arm, evt )
  f <- numeric( n )
  for( j in seq_len( n ) ) {
    pop <- .sim( pop, gap, arm, evt )
    x <- .hs_ht( pop )
    f[j] <- ( x[["ht"]] - x[["hs"]] ) / x[["ht"]]
  }
  ne <- if( arm$mating == "wright_fisher" ) N + 0.5 else 2 * N - 1
  mean( f ) / .fst_island( K, ne, Nm / N, burn + n * gap )
}

# 3. realized m over one generation, 20 demes of 50, nominal m = 0.08.  The
# data.frame engine copies the mother's columns to her offspring, so an
# Origin column marks the mother's birth deme; the matrix engine keeps no
# extra columns, so each deme starts fixed for its own allele at a marker
# locus and the realized m is the share of foreign alleles after one
# generation (half the mother's and half the father's contribution).
realized_m <- function( arm, K = 20, N = 50, m = 0.08 ) {
  evt <- migration_event( migration_matrix( sprintf( "Pop%02d", seq_len( K ) ),
                                            model = "island", m = m ) )
  pop <- .start( K, N, 1 )
  own <- sprintf( "%03d", seq_len( K ) )
  pop$Marker <- locus( paste( own, own, sep = ":" )[as.integer( factor( pop$Population ) )],
                       type = "separated" )
  y <- .sim( pop, 1, arm, evt )
  home <- sprintf( "%03d", as.integer( factor( y$Population ) ) )
  a <- do.call( rbind, strsplit( as.character( unclass( y$Marker ) ), ":" ) )
  mean( c( a[, 1] != home, a[, 2] != home ) )
}

arms <- expand.grid( engine = c( "data.frame", "matrix" ),
                     model = c( "individual", "parental" ),
                     mating = c( "wright_fisher", "equal_family" ),
                     stringsAsFactors = FALSE )
rows <- list()
for( a in seq_len( nrow( arms ) ) ) {
  arm <- as.list( arms[a, ] )
  t0 <- proc.time()[[3]]
  ne <- if( arm$model == "individual" ) replicate( REPS, drift_ne( arm ) ) else NA
  fr <- replicate( REPS, island_fst( arm ) )
  rm <- replicate( REPS * 2, realized_m( arm ) )
  rows[[a]] <- data.frame( arms[a, ],
                           ne_mean = mean( ne ), ne_se = sd( ne ) / sqrt( length( ne ) ),
                           fst_ratio = mean( fr ), fst_ratio_se = sd( fr ) / sqrt( REPS ),
                           m_realized = mean( rm ), m_se = sd( rm ) / sqrt( length( rm ) ),
                           seconds = proc.time()[[3]] - t0 )
  message( sprintf( "%-10s %-10s %-13s Ne %5.1f  Fst ratio %.3f  m %.4f  (%.0f s)",
                    arm$engine, arm$model, arm$mating, mean( ne ), mean( fr ), mean( rm ),
                    rows[[a]]$seconds ) )
}
res <- do.call( rbind, rows )

# timing at the Genetic Gravity scale: 25 demes of 100, 20 biallelic loci,
# 1-D asymmetric stepping stone
K <- 25
pop <- .start( K, 100, 20 )
evt <- migration_event( migration_matrix( sprintf( "Pop%02d", seq_len( K ) ),
                                          model = "stepping_stone_1d_asym",
                                          m_fwd = 0.04, m_rev = 0.01 ) )
gm <- as_genotype_matrix( pop )
timing <- list()
for( engine in c( "data.frame", "matrix" ) ) for( model in c( "individual", "parental" ) ) {
  x <- if( engine == "matrix" ) gm else pop
  ng <- if( engine == "matrix" ) 500 else 50
  tt <- system.time( simulate_pop( x, ngen = ng, mating = "wright_fisher", migration = evt,
                                   engine = engine, migration_model = model,
                                   verbose = FALSE ) )[[3]]
  timing[[length( timing ) + 1]] <- data.frame( engine = engine, model = model,
                                                sec_per_generation = tt / ng )
}
timing <- do.call( rbind, timing )
pg_df <- system.time( for( i in 1:5 ) popgraph( to_mv( pop ), groups = pop$Population ) )[[3]] / 5
pg_gm <- system.time( for( i in 1:5 ) popgraph( to_mv( gm ), groups = gm$strata ) )[[3]] / 5
.rds_kb <- function( x ) {
  tf <- tempfile( fileext = ".rds" )
  saveRDS( x, tf )
  on.exit( unlink( tf ) )
  file.size( tf ) / 1024
}
census_kb <- c( data.frame = .rds_kb( pop ), matrix = .rds_kb( gm ) )

write.csv( res, "validation/simulate_pop_engines.csv", row.names = FALSE )
fmt <- function( x, d ) formatC( x, format = "f", digits = d )
md <- c( "# simulate_pop() engine validation",
         "",
         sprintf( "gstudio %s, %s, %d replicates per arm (realized m: %d).  Written by `validation/simulate_pop_engines.R`.",
                  as.character( utils::packageDescription( "gstudio", lib.loc = NULL )$Version ),
                  format( Sys.Date() ), REPS, 2 * REPS ),
         "",
         "Expected: Ne about 20.5 (wright_fisher) and 39 (equal_family) for N = 20; F_ST ratio (simulated / exact island recursion, 10 demes of 20, Nm = 1) near 1; realized m = 0.08.  Drift in isolated demes does not involve the migration model.",
         "",
         "| engine | migration | mating | Ne (SE) | F_ST ratio (SE) | realized m (SE) |",
         "|---|---|---|---|---|---|",
         sprintf( "| %s | %s | %s | %s | %s (%s) | %s (%s) |", res$engine, res$model, res$mating,
                  ifelse( is.na( res$ne_mean ), "",
                          paste0( fmt( res$ne_mean, 1 ), " (", fmt( res$ne_se, 1 ), ")" ) ),
                  fmt( res$fst_ratio, 3 ), fmt( res$fst_ratio_se, 3 ),
                  fmt( res$m_realized, 4 ), fmt( res$m_se, 4 ) ),
         "",
         "## Speed, 25 demes of 100 diploids, 20 loci, wright_fisher",
         "",
         "| engine | migration | seconds per generation |",
         "|---|---|---|",
         sprintf( "| %s | %s | %s |", timing$engine, timing$model, fmt( timing$sec_per_generation, 4 ) ),
         "",
         sprintf( "Population Graph of one census: %s s from the data.frame (`to_mv()` on locus columns), %s s from the genotype_matrix.  One census as an .rds file: %s KB (data.frame), %s KB (genotype_matrix).",
                  fmt( pg_df, 3 ), fmt( pg_gm, 3 ), fmt( census_kb[1], 0 ), fmt( census_kb[2], 0 ) ) )
writeLines( md, "validation/simulate_pop_engines.md" )
cat( md, sep = "\n" )
