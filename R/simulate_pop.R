#' Forward-time stochastic population simulation
#'
#' Runs a multi-generation forward-time simulation with optional mutation,
#' selfing, migration (with temporal regime changes), and census snapshots.
#' Each generation cycle: migrate, mate, mutate, census.  Every population
#' keeps the size it has in \code{pop}: it receives exactly that many
#' offspring, produced by the rule given in \code{mating} (from its own adults
#' after migration under the individual migration model, or from the adults
#' of each offspring's source population under the parental model).  There is no default rule,
#' because the choice sets the rate of genetic drift.  Under both built-in
#' rules an offspring is selfed only through \code{selfing_rate}: an
#' outcrossed offspring's father is never its mother.
#'
#' \strong{Migration models.}  With \code{migration_model = "individual"}
#' (the default) adults move between populations before mating, as
#' \code{migrate()} moves them: each population's emigrants are a
#' multinomial draw over its row of the migration matrix, so the number of
#' adults present when mating varies from generation to generation, and each
#' population then produces its \emph{N} offspring from whoever is there.
#' With \code{migration_model = "parental"} no adult moves; instead each
#' offspring of population \emph{i} draws the population its parents come
#' from, \emph{j} with probability \eqn{b_{ij} \propto N_j m_{ji}} (the
#' share of \emph{i}'s adults that came from \emph{j} under the individual
#' model, on average), and both parents are taken from \emph{j} by the
#' \code{mating} rule.  The migration matrix keeps its meaning (row = source,
#' forward rates) under both models.  Under the parental model the number of
#' adults available to each population never varies, every population keeps
#' exactly its size, and the fraction of offspring with immigrant parents is
#' the nominal rate, so migration and drift do not interact through
#' fluctuating deme sizes.  Because both parents come from the source
#' population, this is the same as offspring (or zygotes) dispersing after
#' mating: the backward-migration form of the Wright--Fisher island and
#' stepping-stone models, in which each gene of population \emph{i} has a
#' parent in \emph{j} with probability \eqn{b_{ij}}.
#'
#' \strong{Engines.}  \code{engine = "data.frame"} works on \code{locus}
#' columns and allows any ploidy, missing data and a custom \code{mating}
#' function.  \code{engine = "matrix"} converts the population to a
#' \code{\link{genotype_matrix}} (integer allele indices) and runs the same
#' model with index operations, many times faster; it needs diploid loci
#' without missing genotypes and a built-in \code{mating} rule.  The two
#' engines draw random numbers differently, so the same seed gives different
#' (equally distributed) runs.  Columns other than the stratum, \code{ID} and
#' the loci are dropped by the matrix engine.
#'
#' @param pop A \code{data.frame} with at least one \code{locus} column and
#'   a stratum column (the initial generation), or a
#'   \code{\link{genotype_matrix}}.  Unused levels of a factor stratum are
#'   dropped.
#' @param ngen Number of generations to simulate.
#' @param mating How the \emph{N} offspring of a population are produced from
#'   its adults; required.  One of
#'   \describe{
#'     \item{\code{"wright_fisher"}}{The mother of each offspring is drawn
#'       with replacement from the adults, and its father with replacement
#'       from the other adults.  Family sizes vary as in the Wright--Fisher
#'       model, and the effective size of an isolated population is about
#'       \emph{N} (\emph{N} + 1/2 without selfing).}
#'     \item{\code{"equal_family"}}{Every adult is the mother of the same
#'       number of offspring (to within one, when the number of adults after
#'       migration differs from \emph{N}) and, through a random permutation
#'       of the mothers that pairs no mother with herself, the father of the
#'       same number.  With no variance in family size the effective size of
#'       an isolated population is about 2\emph{N} - 1.  With migration,
#'       family sizes are equal only within each group of adults that
#'       produces offspring together (a population's adults after migration,
#'       or a source population's adults under the parental model), and
#'       those groups rarely produce exactly one offspring per adult, so some
#'       adults have an extra family.  \eqn{F_{ST}} at migration--drift
#'       equilibrium then runs above the island-model expectation computed
#'       with 2\emph{N} - 1 (about 30\% above for 10 populations of 20 at
#'       \emph{Nm} = 1, under either migration model), and about 10\% above
#'       even when every family is exactly equal.  Use
#'       \code{"wright_fisher"} when the simulation must match the
#'       Wright--Fisher island or stepping-stone expectations.}
#'     \item{a function}{\code{function(adults, n)} that returns a
#'       \code{data.frame} of \code{n} offspring from the \code{data.frame}
#'       of \code{adults} in one population, for any other scheme (for
#'       example one built with \code{mixed_mating()} and its
#'       \code{fathers} argument).  \code{selfing_rate} is not applied.
#'       Not available with \code{engine = "matrix"}.}
#'   }
#' @param mutation A \code{mutation_model} object or \code{NULL} (no mutation).
#' @param selfing_rate Probability that a mating is selfed, on \code{[0,1]},
#'   for the two built-in \code{mating} rules.
#' @param migration A single \code{migration_event}, a list of them, or
#'   \code{NULL} (no migration).
#' @param census_interval Take a census every this many generations, or
#'   \code{NULL} for none.
#' @param census_dir Directory in which to save \code{.rds} census files
#'   (\code{gen_0000.rds}), created if it does not exist.  A census holds the
#'   population in the engine's form: a \code{data.frame}, or a
#'   \code{genotype_matrix} (a few kilobytes) with \code{engine = "matrix"}.
#' @param allow_extinction What happens when migration leaves a population
#'   with no adults (individual migration model only).  When \code{TRUE} (the
#'   default) the population goes extinct: it is dropped for the rest of the
#'   run and receives no further migrants (its share of each migration matrix
#'   row goes to the remaining populations), with a message when
#'   \code{verbose}.  When \code{FALSE} the simulation stops with an error
#'   naming the population and generation.
#' @param stratum Name of the population column (default \code{"Population"});
#'   taken from \code{pop} when it is a \code{genotype_matrix}.
#' @param verbose Print progress messages (default \code{TRUE}).
#' @param engine \code{"data.frame"} (default) or \code{"matrix"}; see
#'   Details.
#' @param migration_model \code{"individual"} (default) or \code{"parental"};
#'   see Details.
#' @param on_census An optional \code{function(x, generation)} called at
#'   every census (and at the last generation if it is not a census
#'   generation) with the population in the engine's form.  Its return values
#'   are kept, named by generation, in the \code{"census"} attribute of the
#'   result, so summaries can be computed during the run instead of saving
#'   every census.  It runs with the random number state saved and restored,
#'   so whatever it does (permutation tests, say) leaves the simulation's
#'   random stream, and hence the run, unchanged.
#' @param stop_when An optional \code{function(x, generation)} called at every
#'   census generation, after \code{on_census}; when it returns \code{TRUE}
#'   the run ends there.  It also runs with the random number state preserved.
#'   A census is taken only if \code{census_interval} is set.
#' @return The final generation, in the class of \code{pop}
#'   (\code{data.frame} or \code{genotype_matrix}), with attribute
#'   \code{"census"} when \code{on_census} is given and attribute
#'   \code{"stopped_at"} (the generation) when \code{stop_when} ended the run.
#' @export
#' @author Rodney J. Dyer \email{rjdyer@@vcu.edu}
#' @seealso \code{\link{genotype_matrix}}, \code{\link{migration_matrix}},
#'   \code{\link{migration_event}}
#' @examples
#' \donttest{
#' f <- data.frame(
#'   Population = rep(c("A","B"), each = 4),
#'   Locus = rep(c("L1","L1"), each = 4),
#'   Allele = rep(c("01","02"), times = 4),
#'   Frequency = rep(c(0.5, 0.5), times = 4)
#' )
#' pop <- make_populations(f, N = 20)
#' result <- simulate_pop(pop, ngen = 10, mating = "wright_fisher",
#'                        verbose = FALSE)
#'
#' # the same model on the matrix engine, with parental migration and a
#' # summary computed at each census instead of saving it
#' evt <- migration_event( migration_matrix( c( "A", "B" ), m = 0.05 ) )
#' result <- simulate_pop( pop, ngen = 50, mating = "wright_fisher",
#'                         migration = evt, engine = "matrix",
#'                         migration_model = "parental",
#'                         census_interval = 10,
#'                         on_census = function( x, generation ) {
#'                           ncol( to_mv( x ) )
#'                         },
#'                         verbose = FALSE )
#' attr( result, "census" )
#' }
simulate_pop <- function( pop, ngen, mating, mutation = NULL, selfing_rate = 0,
                          migration = NULL, census_interval = NULL,
                          census_dir = NULL, allow_extinction = TRUE,
                          stratum = "Population", verbose = TRUE,
                          engine = c( "data.frame", "matrix" ),
                          migration_model = c( "individual", "parental" ),
                          on_census = NULL, stop_when = NULL ) {

  # --- input validation ---
  engine <- match.arg( engine )
  migration_model <- match.arg( migration_model )
  input_gm <- inherits( pop, "genotype_matrix" )
  if( input_gm )
    stratum <- pop$stratum
  else {
    if( !inherits( pop, "data.frame" ) )
      stop( "pop must be a data.frame or a genotype_matrix." )
    if( !( stratum %in% names( pop ) ) )
      stop( paste0( "Cannot find stratum column '", stratum, "' in pop." ) )
  }
  if( ngen < 1 )
    stop( "ngen must be >= 1." )
  if( selfing_rate < 0 || selfing_rate > 1 )
    stop( "selfing_rate must be on [0,1]." )
  if( missing( mating ) )
    stop( "Choose a mating rule: mating = \"wright_fisher\", \"equal_family\", ",
          "or a function(adults, n); see ?simulate_pop." )
  if( !is.function( mating ) ) {
    if( !is.character( mating ) || length( mating ) != 1L ||
        !( mating %in% c( "wright_fisher", "equal_family" ) ) )
      stop( "mating must be \"wright_fisher\", \"equal_family\" or a function(adults, n)." )
  }
  else if( engine == "matrix" )
    stop( "engine = \"matrix\" needs a built-in mating rule (\"wright_fisher\" or ",
          "\"equal_family\"); use engine = \"data.frame\" for a mating function." )
  if( !is.logical( allow_extinction ) || length( allow_extinction ) != 1L ||
      is.na( allow_extinction ) )
    stop( "allow_extinction must be TRUE or FALSE." )
  if( !is.null( on_census ) && !is.function( on_census ) )
    stop( "on_census must be a function(x, generation) or NULL." )
  if( !is.null( stop_when ) && !is.function( stop_when ) )
    stop( "stop_when must be a function(x, generation) or NULL." )

  # A population with no individuals is not a population to simulate
  if( !input_gm && is.factor( pop[[stratum]] ) )
    pop[[stratum]] <- droplevels( pop[[stratum]] )

  # the engine's form of the population
  if( engine == "matrix" && !input_gm )
    pop <- as_genotype_matrix( pop, stratum = stratum )
  if( engine == "data.frame" && input_gm )
    pop <- as.data.frame( pop )

  # Wrap a single migration_event in a list
  if( inherits( migration, "migration_event" ) )
    migration <- list( migration )

  # Record target N per population so we maintain constant size
  pop_sizes <- table( if( engine == "matrix" ) pop$strata else pop[[stratum]] )

  census_out <- list()
  take_census <- function( pop, gen ) {
    if( !is.null( census_dir ) )
      .save_census( pop, gen, census_dir )
    if( !is.null( on_census ) )
      census_out[[as.character( gen )]] <<- .keep_seed( on_census( pop, gen ) )
  }
  stopped_at <- NULL

  # --- main loop ---
  for( gen in seq_len( ngen ) ) {

    mig_mat <- .get_migration_matrix( gen, migration )

    # 1-2. Migrate and mate
    step <- if( engine == "matrix" )
      .generation_gm( pop, mig_mat, pop_sizes, mating, selfing_rate,
                      migration_model, allow_extinction, gen, verbose )
    else if( migration_model == "parental" && !is.null( mig_mat ) )
      .generation_df_parental( pop, mig_mat, pop_sizes, mating, selfing_rate, stratum )
    else
      .generation_df( pop, mig_mat, pop_sizes, mating, selfing_rate, stratum,
                      allow_extinction, gen, verbose )
    pop <- step$pop
    pop_sizes <- step$pop_sizes

    # 3. Mutate
    if( !is.null( mutation ) ) {
      pop <- if( engine == "matrix" ) .gm_mutate( pop, mutation )
             else mutate_loci( pop, mutation )
    }

    # 4. Census — after all events so gen N label matches gen N state
    if( !is.null( census_interval ) && gen %% census_interval == 0 ) {
      take_census( pop, gen )
      if( !is.null( stop_when ) && isTRUE( .keep_seed( stop_when( pop, gen ) ) ) ) {
        stopped_at <- gen
        break
      }
    }

    if( verbose && gen %% max( 1, ngen %/% 10 ) == 0 )
      message( paste0( "Generation ", gen, "/", ngen ) )
  }

  # The final generation is always a census if not already captured
  if( is.null( stopped_at ) && ( !is.null( census_dir ) || !is.null( on_census ) ) &&
      ( is.null( census_interval ) || ngen %% census_interval != 0 ) )
    take_census( pop, ngen )

  if( engine == "matrix" && !input_gm )
    pop <- as.data.frame( pop )
  if( engine == "data.frame" && input_gm )
    pop <- as_genotype_matrix( pop, stratum = stratum )
  if( !is.null( on_census ) )
    attr( pop, "census" ) <- census_out
  if( !is.null( stopped_at ) )
    attr( pop, "stopped_at" ) <- stopped_at
  return( pop )
}


# ---------- one generation, data.frame engine ----------

# Individual migration: adults move with migrate(), then each population
# produces its offspring from the adults present
.generation_df <- function( pop, mig_mat, pop_sizes, mating, selfing_rate, stratum,
                            allow_extinction, gen, verbose ) {
  if( !is.null( mig_mat ) )
    pop <- migrate( pop, stratum = stratum, m = mig_mat )

  pops <- partition( pop, stratum )
  offspring_list <- list()
  for( pname in names( pop_sizes ) ) {
    target_n <- as.integer( pop_sizes[pname] )
    pop_i <- pops[[pname]]
    n_i <- if( is.null( pop_i ) ) 0L else nrow( pop_i )
    if( n_i == 0L ) {
      if( !allow_extinction )
        stop( sprintf( "Population '%s' has no adults in generation %d.", pname, gen ) )
      if( verbose )
        message( sprintf( "Population '%s' went extinct in generation %d.", pname, gen ) )
      pop_sizes <- pop_sizes[names( pop_sizes ) != pname]
      next
    }
    off <- .offspring_df( pop_i, target_n, mating, selfing_rate, pname )
    off[[stratum]] <- pname
    offspring_list[[pname]] <- off
  }
  if( !length( offspring_list ) )
    stop( sprintf( "Every population went extinct in generation %d.", gen ) )
  pop <- do.call( rbind, offspring_list )
  rownames( pop ) <- NULL
  list( pop = pop, pop_sizes = pop_sizes )
}

# Parental migration: no adult moves; each offspring draws its parents'
# population, and each source population produces the offspring it was drawn for
.generation_df_parental <- function( pop, mig_mat, pop_sizes, mating, selfing_rate,
                                     stratum ) {
  pnames <- names( pop_sizes )
  pops <- partition( pop, stratum )
  slots <- .parental_slots( mig_mat, pop_sizes )
  offspring_list <- list()
  for( s in seq_along( pnames ) ) {
    k <- which( slots$src == s )
    if( !length( k ) )
      next
    off <- .offspring_df( pops[[pnames[s]]], length( k ), mating, selfing_rate, pnames[s] )
    off[[stratum]] <- pnames[slots$dest[k]]
    offspring_list[[s]] <- off
  }
  pop <- do.call( rbind, offspring_list )
  pop <- pop[order( match( pop[[stratum]], pnames ) ), , drop = FALSE]
  rownames( pop ) <- NULL
  if( "ID" %in% names( pop ) )
    pop$ID <- stats::ave( seq_len( nrow( pop ) ), pop[[stratum]], FUN = seq_along )
  list( pop = pop, pop_sizes = pop_sizes )
}

# n offspring from a data.frame of adults by the mating rule
.offspring_df <- function( adults, n, mating, selfing_rate, pname ) {
  if( is.function( mating ) ) {
    off <- mating( adults, n )
    if( !inherits( off, "data.frame" ) || nrow( off ) != n )
      stop( sprintf( "The mating function must return a data.frame of %d offspring for '%s'.",
                     n, pname ) )
    return( off )
  }
  p <- .draw_parents( nrow( adults ), n, mating )
  mixed_mating( adults[p$moms, , drop = FALSE], N = 1, s = selfing_rate,
                fathers = adults[p$dads, , drop = FALSE] )
}


# ---------- one generation, matrix engine ----------

.generation_gm <- function( x, mig_mat, pop_sizes, mating, selfing_rate, migration_model,
                            allow_extinction, gen, verbose ) {
  pnames <- names( pop_sizes )
  deme <- match( x$strata, pnames )

  # units: adults (row indices) that produce n offspring for destinations dest
  units <- list()
  if( migration_model == "parental" && !is.null( mig_mat ) ) {
    slots <- .parental_slots( mig_mat, pop_sizes )
    for( s in seq_along( pnames ) ) {
      k <- which( slots$src == s )
      if( length( k ) )
        units[[length( units ) + 1L]] <- list( adults = which( deme == s ), dest = slots$dest[k] )
    }
  }
  else {
    if( !is.null( mig_mat ) ) {
      M <- .align_migration( mig_mat, pnames )
      new_deme <- deme
      for( i in seq_along( pnames ) ) {
        members <- which( deme == i )
        n_i <- length( members )
        if( !n_i )
          next
        cnt <- as.integer( stats::rmultinom( 1L, n_i, M[i, ] ) )
        new_deme[members[sample.int( n_i )]] <- rep( seq_along( pnames ), cnt )
      }
      deme <- new_deme
    }
    for( d in seq_along( pnames ) ) {
      adults <- which( deme == d )
      if( !length( adults ) ) {
        if( !allow_extinction )
          stop( sprintf( "Population '%s' has no adults in generation %d.", pnames[d], gen ) )
        if( verbose )
          message( sprintf( "Population '%s' went extinct in generation %d.", pnames[d], gen ) )
        next
      }
      units[[length( units ) + 1L]] <- list( adults = adults,
                                             dest = rep( d, as.integer( pop_sizes[d] ) ) )
    }
    if( !length( units ) )
      stop( sprintf( "Every population went extinct in generation %d.", gen ) )
  }

  # parents of every offspring
  mom <- dad <- dest <- vector( "list", length( units ) )
  for( u in seq_along( units ) ) {
    a <- units[[u]]$adults
    p <- .draw_parents( length( a ), length( units[[u]]$dest ), mating )
    mom[[u]] <- a[p$moms]
    dad[[u]] <- a[p$dads]
    dest[[u]] <- units[[u]]$dest
  }
  mom <- unlist( mom )
  dad <- unlist( dad )
  dest <- unlist( dest )
  if( selfing_rate > 0 ) {
    selfed <- stats::runif( length( mom ) ) < selfing_rate
    dad[selfed] <- mom[selfed]
  }
  o <- order( dest )
  mom <- mom[o]
  dad <- dad[o]
  dest <- dest[o]

  # Mendelian segregation: one random allele from each parent at each locus
  n <- length( mom )
  L <- ncol( x$a1 )
  g1 <- x$a1[mom, , drop = FALSE]
  pick <- matrix( stats::runif( n * L ) < 0.5, n, L )
  g1[pick] <- x$a2[mom, , drop = FALSE][pick]
  g2 <- x$a1[dad, , drop = FALSE]
  pick <- matrix( stats::runif( n * L ) < 0.5, n, L )
  g2[pick] <- x$a2[dad, , drop = FALSE][pick]

  x$a1 <- g1
  x$a2 <- g2
  x$strata <- pnames[dest]
  kept <- sort( unique( dest ) )
  list( pop = x, pop_sizes = pop_sizes[kept] )
}

# Mutation on a genotype_matrix: each allele copy mutates with probability
# mutation$rate, to the allele mutate_loci() would give it
.gm_mutate <- function( x, mutation ) {
  if( is.null( mutation ) || mutation$rate == 0 )
    return( x )
  if( !inherits( mutation, "mutation_model" ) )
    stop( "mutation must be a mutation_model object." )
  n <- nrow( x$a1 )
  for( j in seq_len( ncol( x$a1 ) ) ) {
    n_mut <- stats::rbinom( 1L, 2L * n, mutation$rate )
    if( !n_mut )
      next
    lab <- x$alleles[[j]]
    present <- lab[unique( c( x$a1[, j], x$a2[, j] ) )]
    all_numeric <- suppressWarnings( as.numeric( present ) )
    all_numeric <- all_numeric[!is.na( all_numeric )]
    novel_count <- 0L
    for( pos in sample.int( 2L * n, n_mut ) ) {
      copy <- if( pos <= n ) "a1" else "a2"
      i <- if( pos <= n ) pos else pos - n
      new_al <- .mutate_allele( lab[x[[copy]][i, j]], mutation, all_numeric, novel_count )
      if( is.null( new_al ) )
        next
      k <- match( new_al, lab )
      if( is.na( k ) ) {
        lab <- c( lab, new_al )
        k <- length( lab )
      }
      x[[copy]][i, j] <- k
      nval <- suppressWarnings( as.numeric( new_al ) )
      if( !is.na( nval ) )
        all_numeric <- c( all_numeric, nval )
      else
        novel_count <- novel_count + 1L
    }
    x$alleles[[j]] <- lab
  }
  x
}


# ---------- internal helpers ----------

# Evaluate expr with the global random number state saved and restored, so a
# callback cannot change the simulation's random stream
.keep_seed <- function( expr ) {
  genv <- globalenv()
  had <- exists( ".Random.seed", envir = genv, inherits = FALSE )
  if( had )
    seed <- get( ".Random.seed", envir = genv, inherits = FALSE )
  on.exit( {
    if( had )
      assign( ".Random.seed", seed, envir = genv )
    else if( exists( ".Random.seed", envir = genv, inherits = FALSE ) )
      rm( ".Random.seed", envir = genv )
  } )
  expr
}

#' Look up the active migration matrix for a given generation
#' @param gen Current generation number.
#' @param events List of migration_event objects (or NULL).
#' @return A migration matrix or NULL.
#' @keywords internal
.get_migration_matrix <- function( gen, events ) {
  if( is.null( events ) )
    return( NULL )
  for( evt in events ) {
    in_range <- gen >= evt$start
    if( !is.null( evt$end ) )
      in_range <- in_range && gen <= evt$end
    if( in_range )
      return( evt$matrix )
  }
  return( NULL )
}


#' Save a census snapshot as an .rds file
#' @param pop The population (data.frame or genotype_matrix).
#' @param gen Generation number.
#' @param census_dir Directory to write to.
#' @keywords internal
#' @noRd
.save_census <- function( pop, gen, census_dir ) {
  if( !dir.exists( census_dir ) )
    dir.create( census_dir, recursive = TRUE )
  fname <- file.path( census_dir, sprintf( "gen_%04d.rds", gen ) )
  saveRDS( pop, file = fname )
}


# The migration matrix restricted to and ordered by the populations present,
# as migrate() aligns it
.align_migration <- function( m, pnames ) {
  if( !is.null( rownames( m ) ) ) {
    if( !all( pnames %in% rownames( m ) ) )
      stop( "The migration matrix does not name every population." )
    return( m[pnames, pnames, drop = FALSE] )
  }
  if( nrow( m ) != length( pnames ) )
    stop( "An unnamed migration matrix must have one row per population." )
  m
}

# Parental migration: for every offspring slot (destination population, in
# order), the population its parents come from.  b[i, j] is proportional to
# N_j m[j, i], the share of population i's adults that come from j under
# individual migration, on average.
.parental_slots <- function( mig_mat, pop_sizes ) {
  pnames <- names( pop_sizes )
  M <- .align_migration( mig_mat, pnames )
  B <- t( M * as.numeric( pop_sizes ) )
  B <- B / rowSums( B )
  dest <- rep( seq_along( pnames ), as.integer( pop_sizes ) )
  src <- integer( length( dest ) )
  for( d in seq_along( pnames ) ) {
    k <- which( dest == d )
    src[k] <- sample.int( length( pnames ), length( k ), replace = TRUE, prob = B[d, ] )
  }
  list( dest = dest, src = src )
}

# Mothers and fathers (row indices 1..n_adults) of n_off offspring by a
# built-in mating rule
.draw_parents <- function( n_adults, n_off, mating ) {
  if( mating == "wright_fisher" ) {
    moms <- sample.int( n_adults, n_off, replace = TRUE )
    dads <- .other_parent( moms, n_adults )
  }
  else {
    moms <- c( rep( seq_len( n_adults ), n_off %/% n_adults ),
               sample.int( n_adults, n_off %% n_adults ) )
    dads <- moms[.mate_permutation( moms )]
  }
  list( moms = moms, dads = dads )
}

# Father of each offspring, drawn with replacement from the adults other than
# its mother (all adults are 1..n; a lone adult can only self)
.other_parent <- function( moms, n ) {
  if( n < 2L ) return( moms )
  dads <- sample.int( n - 1L, length( moms ), replace = TRUE )
  dads + ( dads >= moms )
}

# A random permutation p of seq_along(ids) with ids[p] != ids wherever that is
# possible: each row's mate is another individual.  A random shuffle, then
# each row paired with itself swaps mates with a random row for which the swap
# pairs neither with itself.  Pairs that cannot be broken (one individual
# holding more than half of the rows) are left selfed.
.mate_permutation <- function( ids ) {
  n <- length( ids )
  p <- sample.int( n )
  if( n < 2L ) return( p )
  for( i in which( ids[p] == ids ) ) {
    if( ids[p[i]] != ids[i] ) next
    ok <- which( ids[p] != ids[i] & ids[p[i]] != ids )
    if( !length( ok ) ) next
    j <- ok[sample.int( length( ok ), 1L )]
    p[c( i, j )] <- p[c( j, i )]
  }
  p
}
