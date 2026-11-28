#' Wright--Fisher allele frequencies under a migration matrix
#'
#' The generator behind \code{\link{popgraph_null}}, for simulating directly
#' from a chosen migration model.  Every stratum starts at the same allele
#' frequencies \code{p0}; each generation applies migration
#' (\eqn{P \leftarrow M P}, with \eqn{M} the row-stochastic \code{migration}
#' matrix) and then multinomial drift of \eqn{2N_e} gene copies in each
#' stratum.  Loci are independent.  \code{\link{wf_genotypes}} draws
#' Hardy--Weinberg genotypes from the result.
#'
#' Unlike the individual-based \code{\link{simulate_pop}}, the state is a set of
#' allele frequencies, so long runs over many strata are fast.  It is used, for
#' example, to check that \code{popgraph_null()}'s null distributions match
#' those of an individual-based simulation of the same migration model.
#'
#' @param p0 Starting allele frequencies: a list with one numeric vector per
#'   locus (names give the loci; the names of each vector give its alleles,
#'   numbered \code{"01"}, \code{"02"}, ... if absent).  Each vector is
#'   rescaled to sum to one.
#' @param migration A square, row-stochastic migration matrix (rows: the
#'   receiving stratum's sources); its row names (or \code{"Pop01"}, ...) name
#'   the strata.
#' @param Ne Effective size of each stratum: one value, or one per stratum in
#'   row order (default 100).
#' @param ngen Number of generations.
#' @return A list with one matrix per locus (strata by alleles) of allele
#'   frequencies, of class \code{wf_frequencies}.
#' @seealso \code{\link{wf_genotypes}}, \code{\link{popgraph_null}}
#' @author Rodney J. Dyer \email{rjdyer@@vcu.edu}
#' @examples
#' K <- 10; pops <- sprintf("Pop%02d", 1:K)
#' M <- matrix(0, K, K, dimnames = list(pops, pops))
#' i <- 1:(K - 1); M[cbind(i, i + 1)] <- M[cbind(i + 1, i)] <- 0.05
#' diag(M) <- 1 - rowSums(M)
#' p0 <- setNames(lapply(runif(10, 0.2, 0.8), function(q) c(A = q, B = 1 - q)), paste0("L", 1:10))
#' P <- wf_frequencies(p0, M, Ne = 50, ngen = 200)
#' x <- wf_genotypes(P, n = 20)
#' head(x)
#' graph <- population_graph(x)
#' @export
wf_frequencies <- function(p0, migration, Ne = 100, ngen) {
  M <- as.matrix(migration)
  if (!is.numeric(M) || nrow(M) != ncol(M) || nrow(M) < 2L) stop("'migration' must be a square matrix with at least two strata")
  if (anyNA(M) || any(M < 0) || max(abs(rowSums(M) - 1)) > 1e-8) stop("'migration' must be row-stochastic (non-negative rows summing to one)")
  K <- nrow(M)
  strata <- if (is.null(rownames(M))) sprintf("Pop%02d", seq_len(K)) else rownames(M)
  if (!is.numeric(Ne) || anyNA(Ne) || any(Ne <= 0) || !(length(Ne) %in% c(1L, K)))
    stop(sprintf("'Ne' must be positive, of length 1 or %d", K))
  Ne <- pmax(1, round(Ne))
  if (missing(ngen) || length(ngen) != 1L || is.na(ngen) || ngen < 0) stop("'ngen' must be a single non-negative number")
  p0 <- .wf_check_p0(p0)
  P <- .pgn_wf(p0, M, Ne, as.integer(round(ngen)))
  P <- Map(function(Pl, p) { dimnames(Pl) <- list(strata, names(p)); Pl }, P, p0)
  names(P) <- names(p0)
  class(P) <- "wf_frequencies"
  P
}

#' Hardy--Weinberg genotypes from stratum allele frequencies
#'
#' Draws diploid genotypes, two alleles independently from each stratum's
#' frequencies at every locus, as \code{\link{popgraph_null}} does for its
#' null data sets.
#'
#' @param P Allele frequencies: the result of \code{\link{wf_frequencies}}, or
#'   a list with one strata-by-alleles matrix per locus (row names are strata,
#'   column names alleles).
#' @param n Individuals to draw from each stratum: one value, or one per
#'   stratum in \code{strata} (named by stratum, or in that order).
#' @param strata Strata to sample (default all, in row order).
#' @param stratum Name of the stratum column of the result (default
#'   \code{"Population"}).
#' @return A \code{data.frame} with a stratum column and one \code{locus}
#'   column per locus, ready for \code{\link{population_graph}}.
#' @seealso \code{\link{wf_frequencies}}
#' @author Rodney J. Dyer \email{rjdyer@@vcu.edu}
#' @examples
#' P <- list(L1 = rbind(A = c(`1` = 0.9, `2` = 0.1), B = c(0.2, 0.8)))
#' wf_genotypes(P, n = 3)
#' @export
wf_genotypes <- function(P, n, strata = NULL, stratum = "Population") {
  if (!is.list(P) || !length(P)) stop("'P' must be a list of strata-by-alleles frequency matrices")
  P <- unclass(P)
  if (is.null(names(P))) names(P) <- sprintf("Locus%02d", seq_along(P))
  all_strata <- rownames(P[[1]])
  if (is.null(all_strata)) stop("the frequency matrices need row names (the strata)")
  if (is.null(strata)) strata <- all_strata
  if (!all(strata %in% all_strata)) stop("'strata' must be rows of the frequency matrices")
  if (length(n) == 1L) n <- rep(n, length(strata))
  if (!is.null(names(n))) {
    if (!all(strata %in% names(n))) stop("'n' must be named by every stratum sampled")
    n <- n[strata]
  } else if (length(n) != length(strata)) stop("'n' must have length 1 or one value per stratum")
  if (anyNA(n) || any(n < 1)) stop("'n' must be at least 1")
  n_i <- stats::setNames(as.integer(round(n)), strata)
  P <- lapply(P, function(Pl) {
    if (is.null(colnames(Pl))) colnames(Pl) <- formatC(seq_len(ncol(Pl)), width = 2, flag = "0")
    Pl[strata, , drop = FALSE]
  })
  N <- sum(n_i)
  out <- data.frame(rep(strata, n_i), stringsAsFactors = FALSE)
  names(out) <- stratum
  for (l in names(P)) {
    Pl <- P[[l]]; al <- colnames(Pl); g <- matrix(NA_character_, N, 2L); row0 <- 0L
    for (i in seq_len(nrow(Pl))) {
      ni <- n_i[[i]]; r <- row0 + seq_len(ni)
      g[r, ] <- matrix(al[sample.int(ncol(Pl), 2L * ni, TRUE, Pl[i, ])], ni, 2L)
      row0 <- row0 + ni
    }
    out[[l]] <- locus(g, type = "column")
  }
  out
}

# p0: list of allele-frequency vectors (named loci and alleles), rescaled to sum to one
.wf_check_p0 <- function(p0) {
  if (is.numeric(p0) && !is.list(p0)) p0 <- list(p0)
  if (!is.list(p0) || !length(p0)) stop("'p0' must be a list of allele-frequency vectors, one per locus")
  if (is.null(names(p0))) names(p0) <- sprintf("Locus%02d", seq_along(p0))
  lapply(p0, function(p) {
    if (!is.numeric(p) || length(p) < 1L || anyNA(p) || any(p < 0) || sum(p) <= 0)
      stop("each element of 'p0' must be non-negative allele frequencies")
    if (is.null(names(p))) names(p) <- formatC(seq_along(p), width = 2, flag = "0")
    p / sum(p)
  })
}
