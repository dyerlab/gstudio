#' Per-stratum effective sizes for a design-matched null
#'
#' Chooses one effective size per stratum so that the symmetric null of
#' \code{\link{popgraph_null}} reproduces the observed differences in
#' within-stratum diversity (\eqn{H_S}) through drift alone.  A gradient in
#' diversity, such as a decline away from a refugium, is itself a common
#' signature of range expansion; a null with equal \code{Ne} cannot produce it,
#' so a directional result could reflect the diversity gradient rather than
#' directional gene flow.  Passing the result to \code{popgraph_null(Ne = )}
#' asks whether the observed statistics arise under symmetric migration once
#' the diversity differences are reproduced.
#'
#' The simulation is that of \code{\link{popgraph_null}}: the observed strata,
#' individuals per stratum, loci and alleles, Wright--Fisher drift from the
#' pooled allele frequencies and symmetric migration through the
#' Sinkhorn-balanced kernel on \code{kernel_distance} (by default
#' \eqn{|x_i - x_j|}).  For every candidate profile the migration rate \eqn{m}
#' is re-tuned by bisection to the observed \eqn{G_{ST}}, and \code{replicates}
#' simulated samples give the mean simulated \eqn{H_S} of every stratum.
#' Because higher migration evens out neighbouring strata, the simulated
#' profile is always flatter than the effective sizes imply.
#'
#' \describe{
#'   \item{\code{profile = "gradient"}}{(recommended) \eqn{N_{e,i} =
#'     \bar{N}_e\, e^{b z_i} / \overline{e^{b z}}}, with \eqn{z} the
#'     standardized \code{axis}, so the mean effective size is \code{mean_Ne}.
#'     \eqn{b} takes the sign of the observed slope of \eqn{H_S} on
#'     \code{axis} and runs over \code{grid} in absolute value; the chosen
#'     \eqn{b} is the first at which the simulated slope reaches the observed
#'     slope, or the grid point just before it, whichever is closer.  (At large
#'     \eqn{|b|} the strata with the smallest \eqn{N_e} lose their
#'     polymorphism and the simulated slope flattens again, so later crossings
#'     are spurious.)  If the slope is never reached, the closest point is
#'     used.}
#'   \item{\code{profile = "site"}}{Each stratum's \eqn{N_e} is fitted to its
#'     own relative \eqn{H_S} (\eqn{H_{S,i} / \bar{H}_S}) by damped
#'     multiplicative updates, \eqn{\log N_{e,i} \leftarrow \log N_{e,i} +
#'     \beta \log(\text{observed}/\text{simulated})}, rescaled to mean
#'     \code{mean_Ne} and kept within \code{bounds}.  The iterate with the
#'     smallest root-mean-square error in relative \eqn{H_S} is returned.
#'     Strongly damped updates are needed: with \eqn{\beta} much above 1 the
#'     effective sizes of most strata collapse to the lower bound.}
#' }
#'
#' Relative, not absolute, \eqn{H_S} is matched: \code{mean_Ne} and
#' \code{ngen} set the overall level of diversity, and should be those passed
#' to \code{popgraph_null()}.
#'
#' @param x A \code{data.frame} of genotypes with \code{locus} columns and a
#'   stratum column, as for \code{\link{popgraph_null}}.
#' @param stratum Name of the stratum column (default \code{"Population"}).
#' @param axis Numeric vector named by every stratum: the hypothesized axis
#'   along which diversity changes (for \code{profile = "gradient"}) and, by
#'   default, the kernel distance.
#' @param profile \code{"gradient"} (default) or \code{"site"}.
#' @param mean_Ne Mean effective size (default 100).
#' @param ngen Generations simulated before sampling (default
#'   \code{4 * mean_Ne}).
#' @param kernel_distance Optional stratum-by-stratum distances for the
#'   migration kernel, as for \code{\link{popgraph_null}}.
#' @param phi Optional target \eqn{G_{ST}} (default: that of the observed sample).
#' @param replicates Simulated samples used to estimate the simulated
#'   \eqn{H_S} profile of each candidate (default 40).
#' @param pilot Replicates per step of the bisection on \eqn{m} (default 8).
#' @param grid For \code{"gradient"}: absolute values of \eqn{b} tried, in
#'   increasing order (default \code{seq(0, 2, by = 0.25)}).
#' @param iterations For \code{"site"}: number of updates (default 10).
#' @param damping For \code{"site"}: \eqn{\beta} (default 1).
#' @param bounds For \code{"site"}: smallest and largest \eqn{N_e} (default
#'   \code{c(10, 1000)}).
#' @param verbose Print progress (default \code{FALSE}).
#' @return An object of class \code{tune_Ne}, which \code{popgraph_null(Ne = )}
#'   accepts directly: \code{Ne} (named by stratum), \code{profile}, \code{b}
#'   (\code{"gradient"} only), \code{m} (the migration rate tuned with these
#'   sizes), \code{fit} (\code{cor_hs}, the Pearson correlation of observed and
#'   simulated \eqn{H_S}; \code{rmse_rel}; \code{slope_null} and
#'   \code{slope_obs}, the slopes of \eqn{H_S} on \code{axis}; \code{gst}, the
#'   simulated \eqn{G_{ST}}), \code{strata} (per stratum: \code{axis},
#'   \code{n}, \code{Ne}, \code{hs_observed}, \code{hs_null}), \code{history}
#'   (one row per candidate or iterate), \code{gst_target}, \code{mean_Ne},
#'   \code{ngen}, and for \code{"site"} \code{iteration}, the iterate returned.
#' @seealso \code{\link{popgraph_null}}
#' @author Rodney J. Dyer \email{rjdyer@@vcu.edu}
#' @examples
#' \donttest{
#' data(arapat)
#' d <- droplevels(arapat[arapat$Species == "Peninsula", ])
#' d <- droplevels(d[d$Population %in% names(which(table(d$Population) >= 8)), ])
#' lat <- tapply(d$Latitude, d$Population, mean)
#' ne <- tune_Ne(d, axis = -lat, ngen = 100, replicates = 10, grid = c(0, 0.5, 1))
#' ne
#' nl <- popgraph_null(d, axis = -lat, Ne = ne, ngen = 100, nsim = 19)
#' nl$strata
#' }
#' @export
tune_Ne <- function(x, stratum = "Population", axis, profile = c("gradient", "site"),
                    mean_Ne = 100, ngen = 4L * mean_Ne, kernel_distance = NULL, phi = NULL,
                    replicates = 40L, pilot = 8L, grid = seq(0, 2, by = 0.25),
                    iterations = 10L, damping = 1, bounds = c(10, 1000), verbose = FALSE) {
  profile <- match.arg(profile)
  if (!is.numeric(mean_Ne) || length(mean_Ne) != 1L || !is.finite(mean_Ne) || mean_Ne <= 0)
    stop("'mean_Ne' must be a single positive number")
  ngen <- as.integer(round(ngen))
  if (length(ngen) != 1L || is.na(ngen) || ngen < 0L) stop("'ngen' must be a single non-negative number")
  if (any(grid < 0) || is.unsorted(grid)) stop("'grid' must be non-negative and increasing")
  if (length(bounds) != 2L || bounds[1] <= 0 || bounds[1] >= bounds[2]) stop("'bounds' must be c(lower, upper), 0 < lower < upper")
  des <- .pgn_design(x, stratum, axis, kernel_distance, explicit = !missing(stratum))
  target <- if (is.null(phi)) des$obs_gst[["gst"]] else phi
  strata <- des$strata; ax <- des$axis
  hs_t <- des$hs_site_obs[strata]
  slope_obs <- unname(stats::coef(stats::lm(hs_t ~ ax))[2])

  # one simulated sample: per-stratum Hs and Gst
  sim <- function(M, Ne) {
    fr <- .pgn_sample_freqs(.pgn_wf(des$p0, M, Ne, ngen), des$n_l)
    fr <- lapply(fr, function(f) { rownames(f$p) <- strata; names(f$n) <- strata; f })
    list(gst = .pgn_gst(fr, des$n_i)[["gst"]], hs = .pgn_site_hs(fr))
  }
  # m by bisection, as in popgraph_null()
  tune_m <- function(Ne) {
    sim_gst <- function(m) mean(replicate(pilot, sim(.pgn_mix(des$B, m), Ne)$gst), na.rm = TRUE)
    lo <- log(1e-4); hi <- log(0.95)
    for (it in seq_len(12)) { mid <- (lo + hi) / 2; g <- sim_gst(exp(mid))
      if (is.na(g) || g > target) lo <- mid else hi <- mid }
    exp((lo + hi) / 2)
  }
  evaluate <- function(Ne, m) {
    M <- .pgn_mix(des$B, m)
    s <- replicate(replicates, sim(M, Ne), simplify = FALSE)
    hs <- Reduce(`+`, lapply(s, `[[`, "hs")) / replicates
    hs <- hs[strata]
    list(hs = hs, fit = c(cor_hs = stats::cor(hs, hs_t),
                          rmse_rel = sqrt(mean((hs / mean(hs) - hs_t / mean(hs_t))^2)),
                          slope_null = unname(stats::coef(stats::lm(hs ~ ax))[2]), slope_obs = slope_obs,
                          gst = mean(vapply(s, `[[`, 1, "gst"), na.rm = TRUE)))
  }

  if (profile == "gradient") {
    z <- (ax - mean(ax)) / stats::sd(ax); sg <- if (slope_obs < 0) -1 else 1
    mk <- function(b) stats::setNames(pmax(1, round(mean_Ne * exp(b * z) / mean(exp(b * z)))), strata)
    runs <- lapply(sg * grid, function(b) {
      Ne <- mk(b); m <- tune_m(Ne); ev <- evaluate(Ne, m)
      if (verbose) message(sprintf("b = %.2f: m = %.4g, Hs slope %.3g (observed %.3g)", b, m, ev$fit[["slope_null"]], slope_obs))
      list(b = b, Ne = Ne, m = m, ev = ev)
    })
    history <- do.call(rbind, lapply(runs, function(r) data.frame(b = r$b, m = r$m, t(r$ev$fit),
                                                                Ne_min = min(r$Ne), Ne_max = max(r$Ne))))
    j <- which(sg * history$slope_null >= sg * slope_obs)[1]
    i <- if (is.na(j)) which.min(abs(history$slope_null - slope_obs)) else if (j == 1L) 1L else
      c(j - 1L, j)[which.min(abs(history$slope_null[c(j - 1L, j)] - slope_obs))]
    best <- runs[[i]]; extra <- list(b = best$b)
  } else {
    rel_t <- hs_t / mean(hs_t)
    Ne <- stats::setNames(rep(mean_Ne, length(strata)), strata)
    rows <- list(); best <- NULL
    for (it in seq_len(iterations)) {
      m <- tune_m(Ne); ev <- evaluate(Ne, m)
      rows[[it]] <- data.frame(iteration = it, m = m, t(ev$fit), Ne_min = min(Ne), Ne_max = max(Ne))
      if (verbose) message(sprintf("iteration %d: m = %.4g, rmse (relative Hs) %.4f", it, m, ev$fit[["rmse_rel"]]))
      if (is.null(best) || ev$fit[["rmse_rel"]] < best$ev$fit[["rmse_rel"]]) best <- list(Ne = Ne, m = m, ev = ev, iteration = it)
      rel <- ev$hs / mean(ev$hs)
      Ne <- Ne * exp(damping * log(rel_t / rel))
      for (k in 1:5) { Ne <- pmin(pmax(Ne, bounds[1]), bounds[2]); Ne <- Ne * mean_Ne / mean(Ne) }
      Ne <- round(pmin(pmax(Ne, bounds[1]), bounds[2]))
    }
    history <- do.call(rbind, rows); extra <- list(iteration = best$iteration)
  }
  out <- c(list(Ne = best$Ne, profile = profile), extra,
           list(m = best$m, fit = best$ev$fit,
                strata = data.frame(Stratum = strata, axis = unname(ax), n = as.integer(des$n_i[strata]),
                                    Ne = unname(best$Ne), hs_observed = unname(hs_t), hs_null = unname(best$ev$hs),
                                    row.names = NULL, stringsAsFactors = FALSE),
                history = history, gst_target = target, mean_Ne = mean_Ne, ngen = ngen))
  class(out) <- "tune_Ne"
  out
}

#' @rdname tune_Ne
#' @param ... Ignored.
#' @export
print.tune_Ne <- function(x, ...) {
  cat(sprintf("Per-stratum effective sizes (%s profile) for a symmetric null: %d strata, mean Ne %g, %d generations\n",
              x$profile, length(x$Ne), x$mean_Ne, x$ngen))
  if (x$profile == "gradient") cat(sprintf("  b = %g (Ne %g-%g)\n", x$b, min(x$Ne), max(x$Ne)))
  else cat(sprintf("  iteration %d of %d (Ne %g-%g)\n", x$iteration, nrow(x$history), min(x$Ne), max(x$Ne)))
  f <- x$fit
  cat(sprintf("  m = %.4g; simulated Gst %.3f (target %.3f)\n", x$m, f[["gst"]], x$gst_target))
  cat(sprintf("  Hs, observed vs simulated: r = %.2f; slope on axis %.3g (observed %.3g); rmse of relative Hs %.3f\n\n",
              f[["cor_hs"]], f[["slope_null"]], f[["slope_obs"]], f[["rmse_rel"]]))
  print(x$strata, digits = 3, row.names = FALSE)
  invisible(x)
}

# Design of a symmetric null (as in popgraph_null()): strata, individuals, pooled
# frequencies, observed missingness, the balanced kernel and observed Gst / Hs
.pgn_design <- function(x, stratum, axis, kernel_distance = NULL, explicit = TRUE) {
  if (!is.data.frame(x)) stop("'x' must be a data.frame")
  stratum <- .detect_stratum(x, stratum, default = "Population", explicit = explicit)
  x <- .plain_df(x)
  if (!(stratum %in% names(x))) stop(sprintf("cannot find the stratum column '%s'", stratum))
  loci <- column_class(x, "locus")
  if (!length(loci)) stop("'x' has no locus columns")
  grp <- factor(as.character(x[[stratum]])); strata <- levels(grp); K <- length(strata)
  if (K < 4) stop("at least four strata are needed")
  if (missing(axis) || is.null(names(axis)) || !all(strata %in% names(axis)))
    stop("'axis' must be a numeric vector named by every stratum")
  axis <- axis[strata]
  mv <- lapply(loci, function(l) { m <- to_mv(x[[l]]); m[rowSums(m) == 0, ] <- NA; m })
  names(mv) <- loci
  mv <- mv[vapply(mv, function(m) ncol(m) > 1, TRUE)]
  n_i <- c(table(grp))
  p0 <- lapply(mv, function(m) { p <- colMeans(m, na.rm = TRUE); p / sum(p) })
  fr_obs <- lapply(mv, function(m) .pgn_freqs(m, grp))
  n_l <- lapply(mv, function(m) c(table(factor(grp[stats::complete.cases(m)], levels = strata))))
  D <- if (is.null(kernel_distance)) abs(outer(axis, axis, "-")) else as.matrix(kernel_distance)[strata, strata]
  dimnames(D) <- list(strata, strata)
  nn <- apply(D + diag(Inf, K), 1, min); s <- max(nn[is.finite(nn) & nn > 0])
  list(strata = strata, axis = axis, n_i = n_i, p0 = p0, n_l = n_l, scale = s,
       B = .pgn_balance(exp(-D / s)), obs_gst = .pgn_gst(fr_obs, n_i), hs_site_obs = .pgn_site_hs(fr_obs))
}
