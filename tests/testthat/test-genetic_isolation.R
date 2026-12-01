test_that("IBD is a Mantel test of genetic on spatial distance among strata", {
  data(arapat)
  set.seed(1)
  r <- genetic_isolation(arapat, nperm = 49)
  expect_s3_class(r, "htest")
  expect_equal(names(r$statistic), "r")

  G <- genetic_distance(arapat, mode = "Nei")
  D <- strata_distance(strata_coordinates(arapat), mode = "Circle")[rownames(G), colnames(G)]
  ok <- upper.tri(G)
  expect_equal(unname(r$statistic), cor(G[ok], D[ok]))
  expect_equal(unname(r$parameter["pairs"]), sum(ok))
  expect_true(r$p.value > 0 && r$p.value <= 1)

  # grouping supplies the stratum
  set.seed(1)
  rg <- genetic_isolation(dplyr::group_by(arapat, Species), nperm = 49)
  set.seed(1)
  rs <- genetic_isolation(arapat, stratum = "Species", nperm = 49)
  expect_equal(rg$statistic, rs$statistic)

  # a user-supplied spatial matrix wins
  rd <- genetic_isolation(arapat, spatial = D, nperm = 9)
  expect_equal(rd$statistic, r$statistic)
  expect_error(genetic_isolation(arapat, spatial = unname(D)), "names")
})

test_that("IBGD and dcGD match ibgd() on the Population Graph", {
  data(gravity)
  pops <- unique(gravity$Population)
  deme <- setNames(as.integer(sub("Pop", "", pops)), pops)
  g <- population_graph(gravity)
  gx <- deme[igraph::V(g)$name]

  set.seed(2); a <- genetic_isolation(gravity, mode = "IBGD", axis = deme, nperm = 29)
  set.seed(2); b <- ibgd(g, x = gx, nperm = 29)
  expect_s3_class(a, c("ibgd", "htest"))
  expect_equal(a$statistic, b$statistic)
  expect_equal(a$p.value, b$p.value)

  p <- genetic_isolation(gravity, mode = "dcGD", axis = deme)
  expect_equal(p$statistic, ibgd(g, x = gx, mode = "dcGD")$statistic)

  # an explicit distance + forward matrix gives the same dcGD
  D  <- abs(outer(deme, deme, "-"))
  Fw <- outer(deme, deme, function(i, j) j > i)
  expect_equal(genetic_isolation(gravity, mode = "dcGD", spatial = D, forward = Fw)$statistic,
               p$statistic)

  # axis as a column name
  gravity$Deme <- deme[gravity$Population]
  expect_equal(genetic_isolation(gravity, mode = "dcGD", axis = "Deme")$statistic, p$statistic)
})

test_that("genetic_isolation errors", {
  data(arapat); data(gravity)
  expect_error(genetic_isolation(arapat, mode = "bob"), "mode")
  expect_error(genetic_isolation(arapat, mode = "dcGD"), "direction")
  expect_error(genetic_isolation(gravity), "Longitude")
  expect_error(genetic_isolation(arapat, stratum = "bob"), "stratum")
  expect_error(genetic_isolation(arapat, axis = c(a = 1)), "named")
  expect_error(genetic_isolation(data.frame(x = 1)), "locus")
})


test_that( "genetic_isolation() rejects bad axes and individual distances", {
  data( gravity )
  expect_error( genetic_isolation( gravity, mode = "IBGD", axis = "Bogus" ),
                "numeric column" )
  pops <- unique( gravity$Population )
  D <- abs( outer( seq_along( pops ), seq_along( pops ), "-" ) )
  dimnames( D ) <- list( pops, pops )
  expect_error( genetic_isolation( gravity, genetic = "AMOVA", spatial = D ),
                "not a distance among strata" )
})


test_that( "genetic_isolation() derives 'forward' from the axis when spatial is given", {
  data( gravity )
  pops <- unique( gravity$Population )
  deme <- setNames( as.integer( sub( "Pop", "", pops ) ), pops )
  D <- abs( outer( deme, deme, "-" ) )
  a <- genetic_isolation( gravity, mode = "dcGD", axis = deme, spatial = D )
  b <- genetic_isolation( gravity, mode = "dcGD", spatial = D,
                          forward = outer( deme, deme, function( i, j ) j > i ) )
  expect_equal( a$statistic, b$statistic )
})


test_that( "print.ibgd() reports a symmetric description when dR2 <= 0", {
  x <- structure( list( statistic = c( "delta R2" = -0.01 ),
                        estimate = c( "slope ratio" = 1.2 ),
                        method = "test", data.name = "x", mode = "dcgd" ),
                  class = c( "ibgd", "htest" ) )
  expect_output( print( x ), "Symmetric description sufficient" )
})
