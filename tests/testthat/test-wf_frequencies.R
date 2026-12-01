test_that("wf_frequencies keeps frequencies valid and names strata and alleles", {
  K <- 6; pops <- sprintf("P%d", 1:K)
  M <- matrix(0, K, K, dimnames = list(pops, pops)); i <- 1:(K - 1)
  M[cbind(i, i + 1)] <- M[cbind(i + 1, i)] <- 0.05; diag(M) <- 1 - rowSums(M)
  set.seed(1)
  P <- wf_frequencies(list(L1 = c(a = 0.5, b = 0.5), L2 = c(0.2, 0.3, 0.5)), M, Ne = 30, ngen = 50)
  expect_s3_class(P, "wf_frequencies")
  expect_equal(names(P), c("L1", "L2"))
  expect_equal(dim(P$L2), c(K, 3L))
  expect_equal(rownames(P$L1), pops); expect_equal(colnames(P$L1), c("a", "b")); expect_equal(colnames(P$L2), c("01", "02", "03"))
  expect_equal(unname(rowSums(P$L2)), rep(1, K))
  expect_identical(wf_frequencies(list(c(0.5, 0.5)), M, ngen = 0)[[1]][, 1], setNames(rep(0.5, K), pops))
  expect_error(wf_frequencies(list(c(1, 1)), M * 2, ngen = 1), "row-stochastic")
  expect_error(wf_frequencies(list(c(1, 1)), M, Ne = 1:2, ngen = 1), "Ne")
})

test_that("wf_frequencies matches the popgraph_null generator", {
  K <- 5; M <- diag(0.9, K) + 0.1 / K; M <- M / rowSums(M)
  p0 <- list(L1 = c(`01` = 0.3, `02` = 0.7))
  set.seed(9); a <- wf_frequencies(p0, M, Ne = 20, ngen = 30)
  set.seed(9); b <- gstudio:::.pgn_wf(p0, M, 20, 30L)
  expect_equal(unname(a$L1), unname(b$L1))
})

test_that("wf_genotypes draws the requested design", {
  P <- list(L1 = rbind(A = c(x = 1, y = 0), B = c(0, 1), C = c(0.5, 0.5)))
  set.seed(2)
  g <- wf_genotypes(P, n = c(B = 2, A = 3), strata = c("A", "B"))
  expect_equal(table(g$Population)[["A"]], 3L)
  expect_s3_class(g$L1, "locus")
  expect_true(all(as.character(g$L1[g$Population == "A"]) == "x:x"))
  expect_true(all(as.character(g$L1[g$Population == "B"]) == "y:y"))
  expect_error(wf_genotypes(P, n = 1, strata = "Z"), "strata")
  x <- wf_genotypes(P, n = 4, stratum = "Site")
  expect_true("Site" %in% names(x))
})


test_that( "wf_frequencies() and wf_genotypes() validate input", {
  M <- migration_matrix( c( "A", "B" ), m = 0.1 )
  expect_error( wf_frequencies( list( c( 0.5, 0.5 ) ), matrix( 1 ), ngen = 1 ),
                "square matrix" )
  expect_error( wf_frequencies( list( c( 0.5, 0.5 ) ), M ), "ngen" )
  expect_error( wf_frequencies( list(), M, ngen = 1 ), "list of allele" )
  expect_error( wf_frequencies( list( c( -1, 2 ) ), M, ngen = 1 ),
                "non-negative" )

  set.seed( 10 )
  P <- wf_frequencies( c( 0.3, 0.7 ), M, ngen = 1 )
  expect_equal( names( P ), "Locus01" )
  expect_equal( colnames( P$Locus01 ), c( "01", "02" ) )

  expect_error( wf_genotypes( list() , n = 2 ), "list of strata" )
  expect_error( wf_genotypes( list( matrix( 0.5, 2, 2 ) ), n = 2 ),
                "row names" )
  expect_error( wf_genotypes( P, n = c( X = 2, Y = 2 ) ), "named by every" )
  expect_error( wf_genotypes( P, n = c( 1, 2, 3 ) ), "length 1" )
  expect_error( wf_genotypes( P, n = 0 ), "at least 1" )

  bare <- list( matrix( c( 0.5, 0.5, 0.2, 0.8 ), 2, byrow = TRUE,
                        dimnames = list( c( "A", "B" ), NULL ) ) )
  g <- wf_genotypes( bare, n = c( A = 3, B = 2 ) )
  expect_equal( names( g ), c( "Population", "Locus01" ) )
  expect_equal( nrow( g ), 5 )
  expect_true( all( alleles( g$Locus01, all = FALSE ) %in% c( "01", "02" ) ) )
})
