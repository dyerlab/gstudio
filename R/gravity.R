#' Genetic gravity: neighbourhood weights, source-sink scores and edge asymmetries
#'
#' @description
#' Core quantities of the genetic-gravity framework for a weighted Population
#' Graph, in one sign convention: \strong{higher = more of a source}.
#'
#' \itemize{
#'   \item \code{neighbourhood_weights()} returns the matrix of neighbourhood
#'     weights \eqn{W_{ij} = w_{j|i}}, population \eqn{j}'s weight in \eqn{i}'s
#'     neighbourhood (a Gaussian kernel over \eqn{i}'s retained neighbours,
#'     normalised to sum to one).
#'   \item \code{gravity_edges()} returns one row per edge with both
#'     neighbourhood weights, the gravity asymmetry
#'     \eqn{\Delta_{i \to j} = w_{i|j} - w_{j|i}} (positive when \eqn{i} is the
#'     source) and the degree-only term
#'     \eqn{\Delta^0_{i \to j} = 1/k_j - 1/k_i}.
#'   \item \code{source_sink_scores()} returns, for every population, its gravity
#'     \eqn{g_i = \sum_{j} w_{i|j}}, the source-sink balance \eqn{g_i - 1}, and
#'     the source-sink score \eqn{S}, the least-squares solution of
#'     \eqn{\Delta_{i \to j} \approx S_i - S_j} over all edges, centred within
#'     each connected component.
#' }
#'
#' @details
#' \strong{Bandwidth.} Node \eqn{i}'s kernel bandwidth is
#' \eqn{b_i = \gamma\, s_i / k_i}, a multiple of the mean retained edge weight
#' (strength over degree).  Two settings answer different questions:
#' \code{gamma = 0.5} (the default here), the \emph{degree-neutral} bandwidth, at
#' which source-sink scores carry essentially no degree signature under symmetric
#' migration and which is recommended for \strong{inferring direction}; and
#' \code{gamma = 1}, the local mean, which keeps the contribution of degree
#' (hubs read as sources, leaves as sinks) and is suited to \strong{describing
#' connectivity}.  \code{gamma = Inf} gives the flat kernel (\eqn{w_{j|i} = 1/k_i}),
#' at which every quantity is set by degree alone.  Because \eqn{b_i} scales with
#' the edge weights, rescaling every edge weight by a constant leaves all
#' quantities unchanged.
#'
#' \strong{Other weightings.}  For sensitivity analyses,
#' \code{neighbourhood_weights()} also gives two alternatives to the local
#' kernel: one fixed \code{bandwidth} for every node (a scalar, or one value
#' per node; as \code{graph_asymmetries(bandwidth = )}), or a per-node
#' bandwidth chosen so the kernel has a given \code{perplexity} (as
#' \code{\link{asymmetric_weights}}).  \code{gamma} is ignored for either.
#' Any such matrix can be passed as \code{weights} to \code{gravity_edges()},
#' \code{source_sink_scores()} and \code{\link{source_sink_test}} in place of
#' the kernel at \code{gamma}.
#'
#' \strong{Degree diagnostics.} \code{source_sink_scores()} attaches the share of
#' the variance in \eqn{\Delta} explained by the degree-only term
#' (\code{degree_share}, the \eqn{R^2} of \eqn{\Delta} on \eqn{\Delta^0}), the
#' correlation of \eqn{S} with the degree-only score \eqn{S^0 = -1/k} (centred
#' within components) and with degree, and the share of \eqn{\sum \Delta^2}
#' reproduced by \eqn{S_i - S_j} (\code{gradient_share}).  Report the degree share
#' with any directional analysis.
#'
#' \strong{Relation to \code{graph_asymmetries()}.} For an edge stored as
#' \eqn{(u, v)}, \code{graph_asymmetries()} returns \code{w_away} \eqn{= w_{v|u}},
#' \code{w_to} \eqn{= w_{u|v}} and \code{delta = w_away - w_to}
#' \eqn{= -\Delta_{u \to v}}.  The functions here report \eqn{\Delta} itself.
#'
#' @param graph An undirected \code{popgraph}/\code{igraph} with a numeric
#'   \code{weight} edge attribute (conditional genetic distance).
#' @param gamma Bandwidth multiplier (default \code{0.5}, degree-neutral);
#'   \code{1} is the local mean and \code{Inf} the flat (degree-only) kernel.
#' @param bandwidth For \code{neighbourhood_weights()}: optional fixed kernel
#'   bandwidth, one value for every node or one per node (named by node, or in
#'   vertex order), in place of \eqn{\gamma s_i / k_i}.
#' @param perplexity For \code{neighbourhood_weights()}: optional target
#'   perplexity of every node's kernel (see \code{\link{asymmetric_weights}}),
#'   in place of \eqn{\gamma s_i / k_i}.
#' @param weights Optional \eqn{K \times K} weight matrix, \code{W[i, j]}
#'   \eqn{= w_{j|i}}, with the nodes as dimnames (as returned by
#'   \code{neighbourhood_weights()}); when given, \code{gamma} is not used.
#' @param x Optional numeric covariate, one value per node (named by node, or in
#'   vertex order), such as position along a hypothesized axis of flow.  When
#'   given, \code{gravity_edges()} orients each edge from the lower to the higher
#'   value of \code{x}, and \code{source_sink_scores()} returns each node's
#'   orientation imbalance \code{n} and the decomposition of
#'   \eqn{|E|\bar{\Delta}} (see Value).
#'
#' @return
#' \code{neighbourhood_weights()}: a \eqn{K \times K} numeric matrix,
#' \code{W[i, j]} \eqn{= w_{j|i}}, zero for non-adjacent pairs, \code{NA} on the
#' diagonal; rows of connected nodes sum to one.
#'
#' \code{gravity_edges()}: a \code{data.frame} with columns \code{from},
#' \code{to}, \code{weight}, \code{w_from} (\eqn{w_{from|to}}, the weight
#' \code{from} holds in \code{to}'s neighbourhood), \code{w_to}
#' (\eqn{w_{to|from}}), \code{Delta} (\eqn{\Delta_{from \to to}}) and
#' \code{Delta0}.
#'
#' \code{source_sink_scores()}: a \code{data.frame} with columns \code{Stratum},
#' \code{S}, \code{gravity}, \code{balance} (\eqn{g_i - 1}), \code{degree},
#' \code{component}, \code{S0}, and \code{n} (orientation imbalance: edges on
#' which the node is upstream minus edges on which it is downstream; \code{NA}
#' without \code{x}).  Attributes: \code{degree_share}, \code{cor_S_S0},
#' \code{cor_S_degree}, \code{gradient_share}, \code{gamma}; with \code{x},
#' also \code{dbar_decomposition}, a named vector splitting the axis-oriented sum
#' \eqn{|E|\bar{\Delta} = \sum \Delta_{i \to j}} into the part reproduced by
#' \eqn{S} (\eqn{\sum_i S_i n_i}) and the non-directional residual.
#'
#' @references
#' Dyer RJ, Nason JD (2004) Population Graphs: the graph theoretic shape of
#' genetic structure. \emph{Molecular Ecology} \strong{13}: 1713--1727.
#'
#' @seealso \code{\link{graph_asymmetries}}, \code{\link{source_sink_test}},
#'   \code{\link{gravity_field}}, \code{\link{plot.gravity_field}}
#' @author Rodney J. Dyer \email{rjdyer@@vcu.edu}
#'
#' @examples
#' library(igraph)
#' A <- matrix(0, 5, 5, dimnames = list(LETTERS[1:5], LETTERS[1:5]))
#' A["A", "B"] <- A["B", "A"] <- 1.0
#' A["B", "C"] <- A["C", "B"] <- 1.5
#' A["C", "D"] <- A["D", "C"] <- 0.8
#' A["D", "E"] <- A["E", "D"] <- 2.0
#' A["B", "D"] <- A["D", "B"] <- 2.5
#' g <- graph_from_adjacency_matrix(A, mode = "undirected", weighted = TRUE)
#'
#' neighbourhood_weights(g)
#' gravity_edges(g, x = 1:5)
#' s <- source_sink_scores(g)
#' s
#' attr(s, "degree_share")
#' @name genetic_gravity
NULL
