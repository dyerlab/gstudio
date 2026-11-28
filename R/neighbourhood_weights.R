#' @rdname genetic_gravity
#' @export
neighbourhood_weights <- function(graph, gamma = 0.5, bandwidth = NULL, perplexity = NULL) {
  graph <- .gravity_check(graph)
  if (!is.null(bandwidth) && !is.null(perplexity)) stop("give 'bandwidth' or 'perplexity', not both")
  if (!is.null(bandwidth) || !is.null(perplexity)) {
    nodes <- igraph::V(graph)$name
    W <- matrix(0, length(nodes), length(nodes), dimnames = list(nodes, nodes))
    if (!is.null(bandwidth)) {
      ga <- graph_asymmetries(graph, bandwidth = bandwidth)
      el <- igraph::as_edgelist(ga, names = TRUE)
      W[el] <- igraph::E(ga)$w_away                              # w_{v|u} at [u, v]
      W[el[, 2:1, drop = FALSE]] <- igraph::E(ga)$w_to           # w_{u|v} at [v, u]
    } else {
      aw <- asymmetric_weights(graph, perplexity = perplexity)
      W[cbind(aw$from, aw$to)] <- aw$pij; W[cbind(aw$to, aw$from)] <- aw$pji   # pij = w_{j|i}
    }
    diag(W) <- NA
    return(W)
  }
  if (!is.numeric(gamma) || length(gamma) != 1 || is.na(gamma) || gamma <= 0)
    stop("'gamma' must be a single positive number (Inf for the flat kernel)")
  nodes <- igraph::V(graph)$name
  A <- igraph::as_adjacency_matrix(graph, attr = "weight", sparse = FALSE)[nodes, nodes, drop = FALSE]
  adj <- A > 0
  W <- matrix(0, length(nodes), length(nodes), dimnames = list(nodes, nodes))
  k <- rowSums(adj); s <- rowSums(A)
  for (i in which(k > 0)) {
    nb <- which(adj[i, ])
    if (is.infinite(gamma)) { W[i, nb] <- 1 / k[i]; next }
    e <- A[i, nb]; b <- gamma * s[i] / k[i]
    z <- e^2 / (2 * b^2); v <- exp(-(z - min(z)))          # log-sum-exp: minimum exponent subtracted
    W[i, nb] <- v / sum(v)
  }
  diag(W) <- NA
  W
}
