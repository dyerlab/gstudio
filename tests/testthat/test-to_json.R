
test_that("tests", {
  a <- matrix( 0,nrow=4,ncol=4)
  a[1,2] <- a[1,3] <- a[2,3] <- a[1,4] <-1
  a <- a + t(a)
  graph <- as.popgraph(a)
  
  json <- to_json(graph)  
  expect_that( json, is_a("character"))
  expect_that( to_json(FALSE), throws_error() )
  
})

test_that( "to_json() supports unweighted graphs", {
  g <- geo_popgraph( weights = FALSE )
  json <- to_json( g )
  expect_match( json, "\"weight\":1" )
  expect_error( to_json( igraph::delete_vertex_attr( g, "name" ) ),
                "property 'name'" )
})

test_that( "to_json() output is valid JSON with nodes and links", {
  g <- geo_popgraph()
  json <- to_json( g )
  expect_true( jsonlite::validate( json ) )

  parsed <- jsonlite::fromJSON( json )
  expect_equal( parsed$nodes$name, igraph::V( g )$name )
  expect_equal( parsed$nodes$group, rep( "All", 4 ) )
  expect_equal( nrow( parsed$links ), igraph::ecount( g ) )

  # zero-based indices pointing at the edge ends, with weights
  ends <- igraph::ends( g, igraph::E( g ), names = FALSE )
  expect_equal( parsed$links$source, ends[, 1] - 1 )
  expect_equal( parsed$links$target, ends[, 2] - 1 )
  expect_equal( parsed$links$weight, igraph::E( g )$weight )
})

test_that( "to_json() handles a graph with no edges", {
  json <- to_json( edgeless( geo_popgraph() ) )
  expect_true( jsonlite::validate( json ) )
  parsed <- jsonlite::fromJSON( json )
  expect_length( parsed$links, 0 )
  expect_equal( nrow( parsed$nodes ), 4 )
})

test_that( "to_json() escapes strings and writes missing values as null", {
  g <- geo_popgraph()
  igraph::V( g )$note <- c( 'say "hi"', "back\\slash", "it's", NA )
  igraph::V( g )$size[2] <- NA
  json <- to_json( g )
  expect_true( jsonlite::validate( json ) )

  parsed <- jsonlite::fromJSON( json, simplifyVector = FALSE )
  expect_equal( parsed$nodes[[1]]$note, 'say "hi"' )
  expect_equal( parsed$nodes[[2]]$note, "back\\slash" )
  expect_null( parsed$nodes[[4]]$note )
  expect_null( parsed$nodes[[2]]$size )
})

test_that( "to_json() writes to a file and returns the text invisibly", {
  f <- withr::local_tempfile( fileext = ".json" )
  g <- geo_popgraph()
  expect_invisible( out <- to_json( g, f ) )
  expect_equal( out, to_json( g ) )
  expect_equal( paste( readLines( f ), collapse = "\n" ), out )
})
