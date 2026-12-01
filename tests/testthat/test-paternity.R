
test_that("testing",{
  freqs <- c(0.55, 0.30, 0.15, 0.34, 0.34, 0.32)
  loci <- c(rep("TPI",3), rep("PGM",3))
  alleles <- c(LETTERS[1:3],LETTERS[8:10])
  f <- data.frame(Locus=loci, Allele=alleles, Frequency=freqs)
  adults <- make_population(f,N=20)
  offs <- mate( adults[1,], adults[2,], N=10)
  offs$OffID <- offs$ID
  offs$MomID <- 1
  
  
  expect_that( adults, is_a("data.frame"))
  expect_that( offs, is_a("data.frame"))
  
  expect_that( paternity(), throws_error())
  expect_that( paternity( offs), throws_error() )
  expect_that( paternity( offs, adults[1,]), throws_error() )
  
  names(offs)[1] <- "Bob"
  expect_that( paternity( offs, adults[1,], adults), throws_error() )
  names(offs)[1] <- "ID"
  
  p <- paternity( offs, adults[1,], adults )
  expect_that( p, is_a("data.frame"))
  expect_true( dim(p)[1]>0 )
  expect_that( names(p), is_equivalent_to(c("MomID","OffID","DadID","Fij")))
  expect_that( sum(p$Fij, na.rm=TRUE), equals(10) )
  
  p1 <- paternity( offs, adults[1,], adults, strict=TRUE )
  expect_true( nrow(p)>nrow(p1))

  # Candidate father with all missing genotypes is not assigned paternity
  adults_na <- adults
  adults_na$TPI[3] <- locus()
  adults_na$PGM[3] <- locus()
  p_na <- paternity( offs[1, , drop = FALSE], adults[1, ], adults_na )
  expect_false( adults_na$ID[3] %in% p_na$DadID )
})

test_that( "paternity() checks mothers and matching loci", {
  df <- data.frame( ID = 1:2, OffID = 0,
                    TPI = locus( c( "A:A", "A:B" ), type = "separated" ) )
  expect_error( paternity( df, df, df ), "single family" )
  mom <- df[1, ]
  names( mom )[3] <- "PGM"
  expect_error( paternity( df, mom, df ), "mother and offspring" )
  expect_error( paternity( df, df[1, ], mom ), "potential dads" )
})
