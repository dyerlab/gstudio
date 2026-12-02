
# Helper: build a small test population
.make_test_pop <- function() {
  f1 <- data.frame(
    Population = "A",
    Locus = rep(c("Loc1", "Loc2"), each = 3),
    Allele = rep(c("01", "02", "03"), times = 2),
    Frequency = rep(c(0.5, 0.3, 0.2), times = 2)
  )
  f1$Population <- factor(f1$Population, ordered = TRUE)
  make_populations(f1, N = 30, F = 0)
}


test_that("mutation_model validates rate bounds", {
  expect_error(mutation_model(rate = -0.1, model = "iam"))
  expect_error(mutation_model(rate = 1.5, model = "iam"))
})

test_that("mutation_model requires k for KAM", {
  expect_error(mutation_model(rate = 0.01, model = "kam"))
  expect_error(mutation_model(rate = 0.01, model = "kam", k = 1))
  mm <- mutation_model(rate = 0.01, model = "kam", k = 5)
  expect_s3_class(mm, "mutation_model")
})

test_that("mutate_loci returns unchanged data when rate=0", {
  pop <- .make_test_pop()
  mm <- mutation_model(rate = 0, model = "iam")
  result <- mutate_loci(pop, mm)
  expect_identical(result, pop)
})

test_that("mutate_loci returns unchanged data when mutation=NULL", {
  pop <- .make_test_pop()
  result <- mutate_loci(pop, NULL)
  expect_identical(result, pop)
})

test_that("IAM creates novel alleles", {
  set.seed(42)
  pop <- .make_test_pop()
  original_alleles <- unique(as.character(alleles(pop$Loc1, all = FALSE)))
  mm <- mutation_model(rate = 1.0, model = "iam")
  result <- mutate_loci(pop, mm)
  new_alleles <- unique(as.character(alleles(result$Loc1, all = FALSE)))
  # With rate=1, every allele mutates -> new alleles must exist
  novel <- setdiff(new_alleles, original_alleles)
  expect_true(length(novel) > 0)
})

test_that("IAM non-numeric: successive generations do not accumulate star suffixes", {
  # The bug: A -> A* -> A** -> A*** is wrong — each mutation should produce
  # a truly novel allele name, not append to the prior one
  set.seed(7)
  loc_vec <- c(locus(c("A", "B")), locus(c("A", "B")), locus(c("A", "B")),
               locus(c("A", "B")), locus(c("A", "B")))
  pop <- data.frame(Population = rep("X", 5), Loc1 = loc_vec,
                    stringsAsFactors = FALSE)
  mm <- mutation_model(rate = 1.0, model = "iam")
  # Run 5 generations of 100% mutation
  for (g in seq_len(5))
    pop <- mutate_loci(pop, mm)
  all_als <- as.character(alleles(pop$Loc1, all = FALSE))
  # No allele name should contain more than one "iam_" prefix or grow with "*"
  expect_false(any(grepl("\\*", all_als)),
               label = "no star-suffix accumulation after repeated IAM mutations")
})

test_that("SMM shifts numeric alleles by exactly 1", {
  set.seed(123)
  # Create a population with known alleles
  loc_vec <- c(locus(c("05", "05")), locus(c("05", "05")),
               locus(c("05", "05")), locus(c("05", "05")))
  pop <- data.frame(Population = rep("A", 4), Loc1 = loc_vec,
                    stringsAsFactors = FALSE)
  mm <- mutation_model(rate = 1.0, model = "smm")
  result <- mutate_loci(pop, mm)
  # All alleles should be 04 or 06
  new_als <- as.numeric(alleles(result$Loc1, all = FALSE))
  expect_true(all(new_als %in% c(4, 6)))
})

test_that("KAM only produces alleles within 1:k", {
  set.seed(99)
  loc_vec <- c(locus(c("01", "02")), locus(c("02", "03")),
               locus(c("01", "03")), locus(c("03", "03")))
  pop <- data.frame(Population = rep("A", 4), Loc1 = loc_vec,
                    stringsAsFactors = FALSE)
  mm <- mutation_model(rate = 1.0, model = "kam", k = 5)
  result <- mutate_loci(pop, mm)
  new_als <- as.numeric(alleles(result$Loc1, all = FALSE))
  expect_true(all(new_als >= 1 & new_als <= 5))
})

test_that("Missing genotypes are skipped", {
  loc_vec <- c(locus(c("01", "02")), locus(), locus(c("01", "01")))
  pop <- data.frame(Population = rep("A", 3), Loc1 = loc_vec,
                    stringsAsFactors = FALSE)
  mm <- mutation_model(rate = 1.0, model = "iam")
  result <- mutate_loci(pop, mm)
  expect_true(is.na(result$Loc1[2]))
})


test_that( "mutate_loci() rejects bare lists and skips non-numeric alleles", {
  df <- data.frame( L = locus( c( "A:B", "B:B" ), type = "separated" ) )
  expect_error( mutate_loci( df, list( rate = 0.5 ) ), "mutation_model" )

  set.seed( 8 )
  expect_warning( r <- mutate_loci( df, mutation_model( 1, "smm" ) ),
                  "SMM model requires numeric" )
  expect_equal( r, df )
  expect_warning( r <- mutate_loci( df, mutation_model( 1, "kam", k = 3 ) ),
                  "KAM model requires numeric" )
  expect_equal( r, df )

  bogus <- structure( list( rate = 1, model = "bogus", k = NULL ),
                      class = "mutation_model" )
  expect_equal( mutate_loci( df, bogus ), df )
})

test_that("KAM with k = 2 always changes the allele", {
  # possible states are setdiff(1:2, current), a single value; sample() on a
  # single number n draws from 1:n, so half the mutations used to be no-ops
  set.seed(3)
  pop <- data.frame(Population = rep("A", 50),
                    Loc1 = rep(locus(c("01", "01")), 50))
  result <- mutate_loci(pop, mutation_model(rate = 1.0, model = "kam", k = 2))
  expect_setequal(alleles(result$Loc1, all = FALSE), "02")
})
