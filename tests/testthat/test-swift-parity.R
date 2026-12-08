# Cross-implementation parity: these assertions are mirrored, with the SAME
# input graphs and the SAME RNG seeds, by the Swift port in
# DyerLabFoundation/Tests/GraphTests/AsymmetryResamplingTests.swift. The Swift
# side uses an RMersenneTwister that reproduces R's set.seed()/sample()
# bit-for-bit, so the two produce identical numbers for identical (graph, seed).
#
#   randomize_graph()      <-> RandomizeGraph(graph:mode:seed:)
#
# asymmetry_bandwidth() and asymmetry_network() were removed in 1.17.0 (their
# within-graph nulls are anti-conservative); their Swift counterparts no longer
# have an R reference here.
#
# If you change any of these algorithms, or an expected value below, update the
# Swift fixture (Tests/GraphTests/Fixtures/generate_downstream_fixtures.R) and
# the paired Swift test in the same commit.

suppressPackageStartupMessages(library(igraph))

# A fixed 6-node weighted graph (no data(), no RNG to build it).
small_graph <- function() {
  A <- matrix(0, 6, 6, dimnames = list(LETTERS[1:6], LETTERS[1:6]))
  A["A","B"] <- A["A","D"] <- A["B","C"] <- A["B","D"] <-
    A["C","D"] <- A["C","E"] <- A["C","F"] <- A["E","F"] <- 1
  A <- A + t(A)
  g <- as.popgraph(A)
  igraph::E(g)$weight <- 1
  g
}

edgelist_chr <- function(g) {
  el <- igraph::as_edgelist(g, names = TRUE)
  paste(el[, 1], el[, 2], sep = "-")
}

# ---------------------------------------------------------------------------
# randomize_graph() — exact edge list for a fixed (graph, seed)
# ---------------------------------------------------------------------------

test_that("randomize_graph('degree') is stable for seed 11 (Swift parity)", {
  set.seed(11)
  gr <- randomize_graph(small_graph(), mode = "degree")
  expect_equal(igraph::V(gr)$name, c("A", "B", "C", "D", "E", "F"))
  expect_equal(edgelist_chr(gr),
               c("C-E", "A-E", "D-F", "A-B", "C-D", "B-C", "C-F", "B-D"))
})

test_that("randomize_graph('full') is stable for seed 13 (Swift parity)", {
  set.seed(13)
  gr <- randomize_graph(small_graph(), mode = "full")
  expect_equal(igraph::ecount(gr), 8L)
  expect_equal(igraph::vcount(gr), 6L)
  expect_equal(edgelist_chr(gr),
               c("1-3", "1-5", "1-6", "2-3", "2-5", "3-6", "4-6", "5-6"))
})
