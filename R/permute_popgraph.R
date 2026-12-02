#' Bootstraps individuals to see stability of graph topology.
#'
#' This function uses a permutation test to look at edge stability.  What we 
#'  do is resample individuals and re-estimate the topology several times. This
#'  provides an estimate of edge stability.  Every stratum needs at least 4
#'  individuals (the size below which \code{popgraph} warns); smaller strata
#'  stop with an error naming them, so drop or merge them first.
#' @param data The raw multivariate data as submitted to \code{popgraph}
#' @param groups The grouping of the data into nodes as submitted to \code{popgraph}
#' @param nboot The number of times to bootstrap the individuals per group (default 999)
#' @param ... Other arguments to be passed to \code{popgraph}
#' @return A weighted graph where edge weights represent the proportion of times the
#'  edge was found in the bootstrapped data sets.
#' @export
#' @examples
#' data(arapat)
#' mv <- to_mv(arapat)
#' \donttest{
#'   boot_g <- permute_popgraph(mv, arapat$Population, nboot = 5)
#' } 
permute_popgraph <- function( data, groups, nboot = 999, ... ){
  if( !is(data,"matrix"))
    stop("Cannot use non-matrix data to make a graph, let alone bootstrap it...")
  if( nrow(data) != length(groups))
    stop("You need to have data of the same size to use this function.")
  if( !is(groups,"factor"))
    groups <- factor(groups)
  groups <- droplevels(groups)

  # Resampling a stratum of fewer than 4 individuals with replacement often
  # gives copies of one or two genotypes and no estimate of within-stratum
  # variance (popgraph() warns below this size), so refuse to bootstrap it.
  n_per <- table(groups)
  if( any( n_per < 4 ) ) {
    small <- n_per[ n_per < 4 ]
    stop( "permute_popgraph() needs at least 4 individuals in every stratum to ",
          "bootstrap the graph; too few in: ",
          paste0( names(small), " (n = ", as.integer(small), ")", collapse = ", " ),
          ". Drop or merge these strata first.", call. = FALSE )
  }

  strata <- levels(groups)
  K <- length(strata)
  A <- matrix(0,K,K)
  rownames(A) <- colnames(A) <- strata

  # Resample individuals WITH replacement, independently within each stratum
  # (a plain, per-stratum sample() rather than sampling::strata(method =
  # "srswr")). The old sampling::strata() call required its input sorted by
  # the stratification column and returned ID_unit as an index into that
  # SORTED order; those indices were then used to subset `data`/`df`
  # (unsorted) while pairing the result with the ORIGINAL, unsorted `groups`
  # vector -- a silent row-alignment bug whenever `data`/`groups` weren't
  # already stratum-sorted. Indexing within split(seq_along(groups), groups)
  # keeps the resampled rows and their group labels correctly paired by
  # construction, for any input order.
  strata_idx <- split(seq_along(groups), groups)

  # Resampling with replacement duplicates individuals, which in small strata
  # can make the within-group covariance rank-deficient. popgraph() handles
  # this by dropping the degenerate dimensions and warning; that is expected
  # bootstrap behavior, so muffle those per-replicate warnings and report a
  # single tally instead of up to nboot identical warnings.
  n_reduced <- 0L
  rank_warning <- function(w) {
    msg <- conditionMessage(w)
    if( grepl("collinear", msg, fixed = TRUE) ||
        grepl("constancy within groups", msg, fixed = TRUE) ) {
      n_reduced <<- n_reduced + 1L
      invokeRestart("muffleWarning")
    }
  }

  for( rep in 1:nboot){
    idx <- unlist(lapply(strata_idx, function(ii) ii[sample.int(length(ii), replace = TRUE)]),
                  use.names = FALSE)
    graph <- withCallingHandlers( popgraph(data[idx, , drop = FALSE], groups[idx]),
                                  warning = rank_warning )
    B <- to_matrix(graph,mode = "adjacency")
    B[ B!=0 ] <- 1
    A <- A+B
    message(".", appendLF = FALSE)
    if( !(rep %% 50))
      message(" [", rep, "/", nboot, "]")
  }
  if( n_reduced > 0 )
    message( n_reduced, " rank-reduction adjustment(s) made across bootstrap ",
             "replicates (duplicated individuals in small strata).")
  A <- A/nboot
  orig <- popgraph( data, groups )
  origA <- to_matrix(orig,mode = "adjacency")
  A <- A * origA
  
  graph <- decorate_graph(orig, A )
  return(graph)
}