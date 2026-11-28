#' @rdname genetic_gravity
#' @export
gravity_edges <- function(graph, gamma = 0.5, x = NULL, weights = NULL) {
  graph <- .gravity_check(graph)
  nodes <- igraph::V(graph)$name
  W <- if (is.null(weights)) neighbourhood_weights(graph, gamma) else .gravity_weights(weights, nodes)
  el <- igraph::as_edgelist(graph, names = TRUE)
  wt <- igraph::E(graph)$weight
  xv <- .gravity_x(x, nodes)
  if (!is.null(xv)) {
    xi <- setNames(xv, nodes)
    flip <- xi[el[, 1]] > xi[el[, 2]]
    el[flip, ] <- el[flip, 2:1]
  }
  k <- setNames(igraph::degree(graph), nodes)
  w_from <- W[el[, c(2, 1), drop = FALSE]]                    # from's weight in to's neighbourhood
  w_to   <- W[el]                                             # to's weight in from's neighbourhood
  data.frame(from = el[, 1], to = el[, 2], weight = wt, w_from = w_from, w_to = w_to,
             Delta = w_from - w_to, Delta0 = 1 / k[el[, 2]] - 1 / k[el[, 1]],
             row.names = NULL, stringsAsFactors = FALSE)
}

# A user-supplied weight matrix W[i, j] = w_{j|i}, checked and put in vertex order
.gravity_weights <- function(W, nodes) {
  W <- as.matrix(W)
  if (!is.numeric(W) || nrow(W) != ncol(W)) stop("'weights' must be a square numeric matrix")
  if (is.null(rownames(W)) || is.null(colnames(W))) {
    if (nrow(W) != length(nodes)) stop("'weights' must have one row and column per node")
    dimnames(W) <- list(nodes, nodes)
  } else if (!all(nodes %in% rownames(W)) || !all(nodes %in% colnames(W)))
    stop("the dimnames of 'weights' must include every node")
  W[nodes, nodes, drop = FALSE]
}
