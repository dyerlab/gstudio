
test_that("tests", {
  a <- matrix( 0,nrow=4,ncol=4)
  a[1,2] <- a[1,3] <- a[2,3] <- a[1,4] <-1
  a <- a + t(a)
  graph <- as.popgraph(a)
  
  json <- to_json(graph)  
  expect_that( json, is_a("character"))
  expect_that( to_json(FALSE), throws_error() )
  
})

test_that( "to_json() supports JS output and unweighted graphs", {
  g <- geo_popgraph( weights = FALSE )
  js <- to_json( g, forJS = TRUE )
  expect_match( js, "^var myjson = " )
  expect_match( js, "\"weight\":1" )
  expect_error( to_json( igraph::delete_vertex_attr( g, "name" ) ),
                "property 'name'" )
})
