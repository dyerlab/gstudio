test_that("spiderplot_data input validation and coordinate mapping", {
  expect_error(spiderplot_data("not_df", data.frame()))
  expect_error(spiderplot_data(data.frame(a = 1), data.frame(b = 2)))

  pat <- data.frame(MomID = 1, OffID = 101, DadID = 2, Fij = 1.0)
  df <- data.frame(
    ID = c(1, 2, 101),
    OffID = c(0, 0, 101),
    Longitude = c(-110, -111, -110.5),
    Latitude = c(25, 26, 25.5)
  )

  sp <- spiderplot_data(pat, df)
  expect_s3_class(sp, "data.frame")
  expect_equal(sp$X, -110)
  expect_equal(sp$Xend, -111)
  expect_equal(sp$Y, 25)
  expect_equal(sp$Yend, 26)
})


test_that( "spiderplot_data() needs ID and coordinate columns", {
  pat <- data.frame( MomID = 1, OffID = 1, DadID = 2, Fij = 1 )
  expect_error( spiderplot_data( pat, data.frame( x = 1 ) ),
                "ID and spatial coordinate" )
})

test_that( "spiderplot_data() handles empty and unmatched paternity rows", {
  df <- data.frame( ID = c( 1, 2, 101, 102 ),
                    OffID = c( 0, 0, 101, 102 ),
                    Longitude = c( -110, -111, -110.5, -110.6 ),
                    Latitude = c( 25, 26, 25.5, 25.6 ) )

  empty <- data.frame( MomID = numeric( 0 ), OffID = numeric( 0 ),
                       DadID = numeric( 0 ), Fij = numeric( 0 ) )
  sp <- spiderplot_data( empty, df )
  expect_equal( nrow( sp ), 0 )
  expect_true( all( c( "X", "Y", "Xend", "Yend" ) %in% names( sp ) ) )

  # two offspring, one with no assigned father
  pat <- data.frame( MomID = c( 1, 1 ), OffID = c( 101, 102 ),
                     DadID = c( 2, NA ), Fij = c( 1, NA ) )
  sp <- spiderplot_data( pat, df )
  expect_equal( sp$X, c( -110, -110 ) )
  expect_equal( sp$Xend, c( -111, NA ) )
  expect_equal( sp$Yend, c( 26, NA ) )
})

test_that( "spiderplot_data() needs every named column in df", {
  pat <- data.frame( MomID = 1, OffID = 101, DadID = 2, Fij = 1 )
  df <- data.frame( ID = 1, OffID = 0, Longitude = -110 )
  expect_error( spiderplot_data( pat, df ), "spatial coordinate" )
})
