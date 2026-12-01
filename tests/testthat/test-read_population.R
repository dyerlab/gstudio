
test_that("error checking", {
  path <- system.file("extdata","data_2_column.csv",package="gstudio")
  # normal data.frame w/o genetic dta
  expect_that( data <- read.population(path), throws_error() )
  # bad locus.columns
  expect_that( (data <- read.population(path, locus.columns="BOB")), throws_error() )
  # wrong value for locus.columns
  expect_that( (data <- read.population(path, locus.columns=2:40)), throws_error() )  
})


test_that("two column file", {
  
  path <- system.file("extdata","data_2_column.csv",package="gstudio")

  # self-correcting locus.column
  data <- read_population( path, type="column", locus.columns=4:7)
  expect_that( data, is_a("data.frame"))
  expect_that( length(column_class(data,"locus")), equals(2) )
  
  # propertly specified locus.column
  data <- read_population( path, type="column", locus.columns=seq(4,7,by=2))
  expect_that( data, is_a("data.frame") )
  expect_that( length(column_class(data,"locus")), equals(2) )
})


test_that("reading aflp data file",{
  path <- system.file("extdata","data_aflp.csv",package="gstudio")
  data <- read_population(path, type="aflp", locus.columns=4:7)
  expect_that( data, is_a("data.frame") )
  expect_that( length( column_class(data,"locus")), equals(4) )
})


test_that("reading separated data file",{
  path <- system.file("extdata","data_separated.csv",package="gstudio")
  data <- read_population(path, type="separated", locus.columns=4:5, delim=":" )
  expect_that( data, is_a("data.frame") )
  expect_that( length( column_class(data,"locus")), equals(2) )
})


test_that("reading snp data file",{
  path <- system.file("extdata","data_snp.csv",package="gstudio")
  data <- read_population(path,type="snp",locus.columns=4:7 )
  expect_that( data, is_a("data.frame") )
  expect_that( length( column_class(data,"locus")), equals(4) )
})


test_that("reading zyme data file",{
  path <- system.file("extdata","data_zymelike.csv",package="gstudio")

  data <- read_population(path, type="zyme",locus.columns=4:7 )
  expect_that( data, is_a("data.frame") )
  expect_that( length( column_class(data,"locus")), equals(4) )
})


test_that("reading structure data file", {
  
  path <- system.file("extdata","data_structure.str", package="gstudio")
  data <- read_population(path, type="structure")
  expect_that( data, is_a("data.frame") )
  expect_that( length(column_class(data,"locus")), equals(15) )
  
})

test_that("reading genepop data file", {
  AA <- locus(c("1", "1"))
  AB <- locus(c("1", "2"))
  BB <- locus(c("2", "2"))
  pop <- data.frame(
    Population = c(rep("A", 4), rep("B", 4)),
    loc1 = c(AA, AA, BB, BB, BB, BB, AB, AB),
    loc2 = c(AA, AB, BB, AB, AA, AB, AA, BB)
  )
  gp_txt <- to_genepop(pop)
  tmp <- tempfile(fileext = ".gen")
  on.exit(unlink(tmp))
  writeLines(gp_txt, tmp)

  gp_in <- read_population(tmp, type = "genepop")
  expect_s3_class(gp_in, "data.frame")
  expect_equal(column_class(gp_in, "locus"), c("loc1", "loc2"))
  expect_equal(nrow(gp_in), 8)
})

test_that("from012 stub returns NULL", {
  expect_null(from012("out.012"))
})




test_that("reading from a URL", {
  path <- system.file("extdata","data_2_column.csv",package="gstudio")
  url <- paste0("file://", normalizePath(path))
  data <- read_population(url, type="column", locus.columns=4:7)
  expect_s3_class(data, "data.frame")
  expect_equal(length(column_class(data,"locus")), 2)
  expect_equal(data, read_population(path, type="column", locus.columns=4:7))

  expect_error(read_population("file:///no/such/file.csv", type="column", locus.columns=4:7),
               "Could not download")
})


test_that( "read_population() validates paths, types and columns", {
  path <- system.file( "extdata", "data_2_column.csv", package = "gstudio" )
  expect_error( read_population( "no/such/file.csv", type = "column",
                                 locus.columns = 4:7 ),
                "does not exist" )
  expect_error( read_population( tempdir(), type = "column",
                                 locus.columns = 4:7 ),
                "directory path" )
  expect_error( read_population( path, type = "bogus",
                                 locus.columns = 4:7 ),
                "Unrecognized 'type'" )
  expect_error( read_population( path, type = "column",
                                 locus.columns = NULL ),
                "which columns" )
})


test_that( "read_population() handles one-column files and leading loci", {
  tmp <- withr::local_tempfile( fileext = ".csv" )
  writeLines( c( "L1", "A:B", "A:A" ), tmp )
  expect_warning( d <- read_population( tmp, type = "separated",
                                        locus.columns = 1 ),
                  "only 1 column" )
  expect_equal( names( d ), c( "ID", "L1" ) )
  expect_equal( as.character( d$L1 ), c( "A:B", "A:A" ) )

  writeLines( c( "Pop,L1", "X,A:B", "Y,A:A" ), tmp )
  h <- read_population( tmp, type = "haploid", locus.columns = 2 )
  expect_equal( names( h ), c( "Pop", "L1" ) )
  expect_equal( h$Pop, c( "X", "Y" ) )
})


test_that( "read_population() reads genepop files with one locus per line", {
  path <- system.file( "extdata", "genepop.txt", package = "gstudio" )
  gp <- read_population( path, type = "genepop" )
  expect_equal( length( column_class( gp, "locus" ) ), 13 )
  expect_equal( names( gp )[1:3], c( "Population", "ID", "Locus_A" ) )
  expect_equal( as.character( gp$Locus_A[1] ), "178:182" )
})


test_that( "read_population() genepop error handling", {
  tmp <- withr::local_tempfile( fileext = ".gen" )
  writeLines( c( "title", "L1" ), tmp )
  expect_error( read_population( tmp, type = "genepop" ), "no data" )
  writeLines( c( "title", "L1, L2", "ind1, 0101 0202" ), tmp )
  expect_error( read_population( tmp, type = "genepop" ), "'Pop'" )

  writeLines( c( "title", "L1, L2", "Pop", "ind1, 000000 101102",
                 "ind2, 101101" ), tmp )
  expect_message( gp <- read_population( tmp, type = "genepop" ),
                  "right number of loci" )
  expect_equal( nrow( gp ), 1 )
  expect_true( is.na( gp$L1[1] ) )
  expect_equal( as.character( gp$L2[1] ), "101:102" )
})


test_that( "read_population() reads CDPOP files", {
  tmp <- withr::local_tempfile( fileext = ".csv" )
  writeLines( c( "ID,L0A0,L0A1,L0A2,L1A0,L1A1",
                 "a,1,1,0,2,0",
                 "b,0,2,0,1,1" ), tmp )
  cd <- read_population( tmp, type = "cdpop" )
  expect_equal( names( cd ), c( "ID", "Locus-0", "Locus-1" ) )
  expect_equal( as.character( cd[["Locus-0"]] ), c( "0:1", "1:1" ) )
  expect_equal( as.character( cd[["Locus-1"]] ), c( "0:0", "0:1" ) )
})


test_that( "read_population() structure error handling", {
  tmp <- withr::local_tempfile( fileext = ".str" )
  writeLines( "only one line", tmp )
  expect_error( read_population( tmp, type = "structure" ), "valid path" )
  writeLines( c( "a b c", "1 1 2" ), tmp )
  expect_error( read_population( tmp, type = "structure" ),
                "more than 1 row" )
})


test_that( "CDPOP loci 1 and 10 are not confused", {
  tmp <- withr::local_tempfile( fileext = ".csv" )
  cols <- paste0( "L", rep( 0:10, each = 2 ), "A", 0:1 )
  row <- rep( c( 2, 0 ), 11 )
  row[c( 3, 4 )] <- c( 1, 1 )      # L1: alleles 0 and 1
  row[c( 21, 22 )] <- c( 0, 2 )    # L10: allele 1 twice
  writeLines( c( paste( c( "ID", cols ), collapse = "," ),
                 paste( c( "a", row ), collapse = "," ) ), tmp )
  cd <- read_population( tmp, type = "cdpop" )
  expect_equal( length( column_class( cd, "locus" ) ), 11 )
  expect_equal( as.character( cd[["Locus-1"]] ), "0:1" )
  expect_equal( as.character( cd[["Locus-10"]] ), "1:1" )
})

test_that( "big column imports (> 499 loci) report progress and close the bracket", {
  withr::local_seed( 42 )
  n_loci <- 1000
  geno <- matrix( sample( c("A:A","A:B","B:B"), 5 * n_loci, replace = TRUE ),
                  nrow = 5 )
  df <- data.frame( ID = 1:5, geno, stringsAsFactors = FALSE )
  f <- withr::local_tempfile( fileext = ".csv" )
  write.csv( df, f, row.names = FALSE )
  msgs <- testthat::capture_messages(
    data <- read_population( f, type = "separated", locus.columns = 2:( n_loci + 1 ) )
  )
  out <- paste( msgs, collapse = "" )
  expect_match( out, "Big Column Import \\[ 0 500 1000 \\]" )
  expect_equal( length( column_class( data, "locus" ) ), n_loci )
})
