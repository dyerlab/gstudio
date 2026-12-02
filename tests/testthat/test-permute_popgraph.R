test_that("permute_popgraph input validation and edge bootstrapping", {
  expect_error(permute_popgraph("not_matrix", factor(1)))
  expect_error(permute_popgraph(matrix(1:4, 2, 2), factor(1))) # mismatched size

  data(arapat)
  mv <- to_mv(arapat)
  groups <- arapat$Population

  # Fast run with nboot = 5
  set.seed(1)
  suppressMessages(
    boot_g <- permute_popgraph(mv, groups, nboot = 5)
  )
  expect_true(inherits(boot_g, "popgraph") || inherits(boot_g, "igraph"))
  expect_true(igraph::ecount(boot_g) > 0)
})


test_that( "permute_popgraph() accepts character groups and reports progress", {
  s <- simulate_small_graph()
  set.seed( 20 )
  expect_message( A <- permute_popgraph( s$data, as.character( s$groups ),
                                         nboot = 50 ),
                  "\\[50/50\\]" )
  expect_s3_class( A, "popgraph" )
})


test_that( "permute_popgraph() muffles per-replicate rank warnings and tallies them", {
  data(arapat)
  mv <- to_mv(arapat)
  set.seed( 7 )
  expect_no_warning(
    expect_message( permute_popgraph( mv, arapat$Population, nboot = 10 ),
                    "rank-reduction adjustment" )
  )
})


test_that( "permute_popgraph() stops on strata with fewer than 4 individuals", {
  data(arapat)
  mv <- to_mv(arapat)
  groups <- as.character( arapat$Population )
  small <- names( which( table( groups ) > 4 ) )[1:2]
  keep <- c( which( groups == small[1] )[1], which( groups == small[2] )[1:3],
             which( !( groups %in% small ) ) )
  expect_error( permute_popgraph( mv[keep, ], groups[keep], nboot = 2 ),
                paste0( "too few in: ", small[1], " \\(n = 1\\), ",
                        small[2], " \\(n = 3\\)" ) )
})


test_that( "permute_popgraph() ignores unused levels of groups", {
  s <- simulate_small_graph()
  groups <- factor( s$groups, levels = c( levels( factor( s$groups ) ), "Empty" ) )
  set.seed( 2 )
  expect_s3_class( suppressMessages( permute_popgraph( s$data, groups, nboot = 2 ) ),
                   "popgraph" )
})
