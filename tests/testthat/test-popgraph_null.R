test_that("the balanced kernel is symmetric and doubly stochastic", {
  x <- c(0, 1, 1.5, 5, 9, 30)
  B <- gstudio:::.pgn_balance(exp(-abs(outer(x, x, "-")) / 4))
  expect_equal(rowSums(B), rep(1, 6), tolerance = 1e-8)
  expect_equal(colSums(B), rep(1, 6), tolerance = 1e-8)
  expect_lt(max(abs(B - t(B))), 1e-8)
  expect_true(all(diag(B) == 0))
  M <- gstudio:::.pgn_mix(B, 0.1)
  expect_equal(unname(diag(M)), rep(0.9, 6))
  expect_equal(rowSums(M), rep(1, 6), tolerance = 1e-8)
})

test_that("Wright-Fisher drift keeps frequencies valid and is neutral in expectation", {
  set.seed(1)
  M <- diag(4); p0 <- list(L1 = c(0.3, 0.7), L2 = c(0.2, 0.5, 0.3))
  P <- gstudio:::.pgn_wf(p0, M, Ne = 50, ngen = 0)
  expect_equal(P$L1[1, ], c(0.3, 0.7))
  P <- replicate(400, gstudio:::.pgn_wf(p0, M, Ne = 50, ngen = 5)$L2[1, ])
  expect_equal(rowMeans(P), c(0.2, 0.5, 0.3), tolerance = 0.03)
  expect_true(all(abs(colSums(P) - 1) < 1e-12))
})

test_that("sampled genotypes are coded as to_mv() dosages", {
  set.seed(2)
  P <- list(L1 = matrix(c(1, 0, 0.5, 0.5), 2, byrow = TRUE))
  X <- gstudio:::.pgn_genotypes(P, c(A = 3, B = 4))
  expect_equal(dim(X$mv), c(7, 2))
  expect_true(all(rowSums(X$mv) == 1))
  expect_true(all(X$mv[1:3, 1] == 1))
  expect_equal(levels(X$groups), c("A", "B"))
})

test_that("popgraph_null() returns a calibration for a design", {
  data(arapat)
  d <- droplevels(arapat[arapat$Species == "Peninsula", ])
  d <- droplevels(d[d$Population %in% names(which(table(d$Population) >= 9)), ])
  lat <- tapply(d$Latitude, d$Population, mean)
  set.seed(3)
  nl <- suppressWarnings(popgraph_null(d, axis = -lat, nsim = 5, ngen = 50, pilot = 2))
  expect_s3_class(nl, "popgraph_null")
  expect_equal(nrow(nl$null), 5)
  expect_true(all(c("dR2", "slope_ratio", "r_S", "degree_share", "n_comp", "gst", "hs") %in% names(nl$null)))
  expect_gte(nl$cutoff[["all"]], 0)
  expect_true(nl$p.value[["dR2"]] > 0 && nl$p.value[["dR2"]] <= 1)
  expect_equal(nl$design$K, nlevels(factor(d$Population)))
  expect_output(print(nl), "Design-matched symmetric null")
  expect_error(popgraph_null(d, axis = c(a = 1)), "named by every stratum")
})

test_that("simulated genotypes carry the observed missing pattern", {
  set.seed(5)
  P <- list(L1 = matrix(0.5, 2, 2), L2 = matrix(c(0.2, 0.8), 2, 2, byrow = TRUE))
  miss <- list(L1 = c(TRUE, FALSE, FALSE, FALSE, TRUE), L2 = rep(FALSE, 5))
  X <- gstudio:::.pgn_genotypes(P, c(A = 2, B = 3), miss)
  expect_true(all(is.na(X$by_locus$L1[c(1, 5), ])))
  expect_true(all(X$mv[c(1, 5), 1:2] == 0))
  expect_false(anyNA(X$mv))
  fr <- gstudio:::.pgn_freqs(X$by_locus$L1, X$groups)
  expect_equal(unname(fr$n), c(1, 2))
  sf <- gstudio:::.pgn_sample_freqs(P, list(c(A = 0, B = 3), c(A = 2, B = 3)))
  expect_true(all(is.na(sf[[1]]$p[1, ])))
})

test_that("popgraph_null() builds null graphs at the observed graph's alpha", {
  data(arapat)
  d <- droplevels(arapat[arapat$Species == "Peninsula", ])
  d <- droplevels(d[d$Population %in% names(which(table(d$Population) >= 9)), ])
  lat <- tapply(d$Latitude, d$Population, mean)
  g <- suppressWarnings(population_graph(d, alpha = 0.01))
  seen <- NULL
  local_mocked_bindings(popgraph = function(x, groups, alpha = 0.05, tol = 1e-4) {
    seen <<- c(seen, alpha); igraph::make_ring(1)
  })
  set.seed(6)
  suppressWarnings(popgraph_null(d, axis = -lat, graph = g, nsim = 2, ngen = 10, pilot = 1))
  expect_equal(unique(seen), 0.01)
})

test_that("popgraph_null() accepts one Ne per stratum", {
  strata <- c("A", "B", "C", "D")
  expect_equal(gstudio:::.pgn_check_Ne(50, strata), c(A = 50, B = 50, C = 50, D = 50))
  expect_equal(gstudio:::.pgn_check_Ne(c(D = 4, B = 2, A = 1, C = 3), strata), c(A = 1, B = 2, C = 3, D = 4))
  expect_equal(gstudio:::.pgn_check_Ne(c(10.4, 20.6, 0.2, 5), strata), c(A = 10, B = 21, C = 1, D = 5))
  expect_error(gstudio:::.pgn_check_Ne(c(1, 2), strata), "length 1 or 4")
  expect_error(gstudio:::.pgn_check_Ne(c(A = 1, B = 2, C = 3, E = 4), strata), "named by every stratum")
  expect_error(gstudio:::.pgn_check_Ne(c(1, -2, 3, 4), strata), "positive")

  # drift is stronger in a small stratum
  set.seed(7)
  p0 <- list(L1 = c(0.5, 0.5))
  P <- replicate(200, gstudio:::.pgn_wf(p0, diag(2), Ne = c(5, 500), ngen = 20)$L1[, 1])
  expect_gt(var(P[1, ]), 10 * var(P[2, ]))

  data(arapat)
  d <- droplevels(arapat[arapat$Species == "Peninsula", ])
  d <- droplevels(d[d$Population %in% names(which(table(d$Population) >= 9)), ])
  lat <- tapply(d$Latitude, d$Population, mean)
  ne <- setNames(seq(40, 160, length.out = length(lat)), names(lat))
  set.seed(8)
  nl <- suppressWarnings(popgraph_null(d, axis = -lat, Ne = rev(ne), nsim = 4, ngen = 30, pilot = 2))
  expect_equal(nl$strata$Stratum, levels(factor(d$Population)))
  expect_equal(nl$strata$Ne, unname(round(ne[nl$strata$Stratum])))
  expect_equal(nl$tuning[["Ne"]], mean(round(ne)))
  expect_true(all(c("cor_S_S0", "var_degree", "max_mean_degree") %in% names(nl$null)))
  expect_named(nl$structure, c("degree_share", "cor_S_S0", "var_degree", "max_mean_degree"))
  expect_true(all(nl$structure >= 0 & nl$structure <= 1, na.rm = TRUE))
  expect_true(all(is.finite(nl$strata$hs_observed)))
  expect_output(print(nl), "Ne = 40-160")
  expect_output(print(nl), "Graph structure")
})

test_that("a vector of equal Ne reproduces the scalar Ne", {
  data(arapat)
  d <- droplevels(arapat[arapat$Species == "Peninsula", ])
  d <- droplevels(d[d$Population %in% names(which(table(d$Population) >= 9)), ])
  lat <- tapply(d$Latitude, d$Population, mean)
  set.seed(9); a <- suppressWarnings(popgraph_null(d, axis = -lat, Ne = 60, nsim = 3, ngen = 20, pilot = 1))
  set.seed(9); b <- suppressWarnings(popgraph_null(d, axis = -lat, Ne = rep(60, length(lat)), nsim = 3, ngen = 20, pilot = 1))
  expect_equal(a$null, b$null)
  expect_equal(a$tuning, b$tuning)
})


test_that( "popgraph_null() validates its input", {
  z <- null_design_data()
  ax <- -z$lat
  expect_error( popgraph_null( as.list( z$d ), axis = ax ), "data.frame" )
  expect_error( popgraph_null( z$d, stratum = "Bogus", axis = ax ),
                "stratum column" )
  expect_error( popgraph_null( z$d[, c( "Population", "Latitude" )],
                               axis = ax ),
                "no locus columns" )
  d3 <- droplevels( z$d[z$d$Population %in% names( ax )[1:3], ] )
  expect_error( popgraph_null( d3, axis = ax ), "four strata" )
  expect_error( popgraph_null( z$d, axis = ax, ngen = NA ), "ngen" )
  g <- chain_graph()
  expect_error( popgraph_null( z$d, axis = ax, graph = g ),
                "nodes of 'graph'" )
})


test_that( "popgraph_null() with a supplied migration matrix, verbose tuning and forks", {
  z <- null_design_data()
  ax <- -z$lat
  strata <- names( ax )
  K <- length( strata )
  M <- migration_matrix( strata, model = "stepping_stone_1d_asym",
                         m_fwd = 0.05, m_rev = 0.01 )
  set.seed( 15 )
  expect_warning( nl <- popgraph_null( z$d, axis = ax, migration = M,
                                       nsim = 2, ngen = 10 ),
                  "not symmetric" )
  expect_true( is.na( nl$tuning[["m"]] ) )

  set.seed( 16 )
  expect_message( suppressWarnings(
    popgraph_null( z$d, axis = ax, nsim = 2, ngen = 10, pilot = 1,
                   verbose = TRUE ) ),
    "tuning m" )

  skip_on_os( "windows" )
  set.seed( 17 )
  island <- migration_matrix( strata, m = 0.1 )
  nf <- suppressWarnings( popgraph_null( z$d, axis = ax, migration = island,
                                         nsim = 2, ngen = 5, cores = 2 ) )
  expect_equal( nrow( nf$null ), 2 )

  nf$structure <- NULL
  expect_output( print( nf ), "Source-sink gradient" )
})
