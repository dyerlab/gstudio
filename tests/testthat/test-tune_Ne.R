mk_null_data <- function() {
  data(arapat, package = "gstudio", envir = environment())
  d <- droplevels(arapat[arapat$Species == "Peninsula", ])
  d <- droplevels(d[d$Population %in% names(which(table(d$Population) >= 8)), ])
  d <- droplevels(d[d$Population %in% levels(d$Population)[1:8], ])
  list(d = d, lat = tapply(d$Latitude, d$Population, mean))
}

test_that("tune_Ne gradient returns a usable profile", {
  z <- mk_null_data(); set.seed(1)
  ne <- tune_Ne(z$d, axis = -z$lat, ngen = 40, replicates = 4, pilot = 2, grid = c(0, 0.5, 1))
  expect_s3_class(ne, "tune_Ne")
  expect_equal(sort(names(ne$Ne)), sort(levels(z$d$Population)))
  expect_equal(mean(ne$Ne), 100, tolerance = 0.05)
  expect_true(ne$b %in% (sign(ne$fit[["slope_obs"]]) * c(0, 0.5, 1)))
  expect_equal(nrow(ne$history), 3L)
  expect_true(all(c("Stratum", "Ne", "hs_observed", "hs_null") %in% names(ne$strata)))
  expect_output(print(ne), "gradient profile")
  set.seed(2)
  nl <- popgraph_null(z$d, axis = -z$lat, Ne = ne, ngen = 40, nsim = 3, pilot = 2)
  expect_equal(nl$strata$Ne, unname(ne$Ne[nl$strata$Stratum]))
})

test_that("tune_Ne site profile respects bounds and mean", {
  z <- mk_null_data(); set.seed(3)
  ne <- tune_Ne(z$d, axis = -z$lat, profile = "site", ngen = 40, replicates = 4, pilot = 2,
                iterations = 3, bounds = c(20, 400))
  expect_true(all(ne$Ne >= 20 & ne$Ne <= 400))
  expect_true(ne$iteration %in% 1:3)
  expect_equal(nrow(ne$history), 3L)
})

test_that("tune_Ne checks its arguments", {
  z <- mk_null_data()
  expect_error(tune_Ne(z$d, axis = -z$lat, mean_Ne = -1), "mean_Ne")
  expect_error(tune_Ne(z$d, axis = -z$lat, grid = c(1, 0)), "grid")
  expect_error(tune_Ne(z$d, axis = c(a = 1)), "axis")
})


test_that( "tune_Ne() validates ngen, bounds and the design", {
  z <- mk_null_data()
  ax <- -z$lat
  expect_error( tune_Ne( z$d, axis = ax, ngen = NA ), "ngen" )
  expect_error( tune_Ne( z$d, axis = ax, bounds = c( 10, 5 ) ), "bounds" )
  expect_error( tune_Ne( as.list( z$d ), axis = ax ), "data.frame" )
  expect_error( tune_Ne( z$d, stratum = "Bogus", axis = ax ), "stratum" )
  expect_error( tune_Ne( z$d[, c( "Population", "Latitude" )], axis = ax ),
                "no locus" )
  d3 <- droplevels( z$d[z$d$Population %in% names( ax )[1:3], ] )
  expect_error( tune_Ne( d3, axis = ax ), "four strata" )
})


test_that( "tune_Ne() verbose output and site-profile printing", {
  z <- mk_null_data()
  set.seed( 18 )
  expect_message( ne <- tune_Ne( z$d, axis = -z$lat, ngen = 20,
                                 replicates = 2, pilot = 1, grid = 0,
                                 verbose = TRUE ),
                  "b = -?0" )
  set.seed( 19 )
  expect_message( ns <- tune_Ne( z$d, axis = -z$lat, profile = "site",
                                 ngen = 20, replicates = 2, pilot = 1,
                                 iterations = 1, verbose = TRUE ),
                  "iteration 1" )
  expect_output( print( ns ), "iteration 1 of 1" )
})
