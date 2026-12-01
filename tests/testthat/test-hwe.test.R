test_that("hwe.test input validation", {
  expect_error( hwe.test("not_data_frame") )
  expect_error( hwe.test(data.frame(x = 1:5)) )
})

test_that("hwe.test on equilibrium data returns an htest", {
  AA <- locus(c("A", "A"))
  AB <- locus(c("A", "B"))
  BB <- locus(c("B", "B"))

  # Perfect HWE: p = 0.5, q = 0.5, N = 100
  loc <- c(rep(AA, 25), rep(AB, 50), rep(BB, 25))
  df <- data.frame(TPI = loc)

  res <- hwe.test(df, suppress_warnings = TRUE)
  expect_s3_class(res, "htest")
  expect_equal(unname(res$parameter), 1)
  expect_equal(names(res$statistic), "X-squared")
  expect_true(res$statistic < 0.01)
  expect_true(res$p.value > 0.95)
  expect_equal(res$data.name, "df$TPI")
  expect_equal(sum(res$observed), 100)

  res2 <- hwe.test(loc, suppress_warnings = TRUE)
  expect_s3_class(res2, "htest")
  expect_equal(res2$data.name, "loc")
  expect_equal(res2$statistic, res$statistic)
})

test_that("hwe.test with several loci or strata returns a table", {
  data(arapat)
  res <- suppressWarnings( hwe.test(arapat) )
  expect_s3_class(res, "data.frame")
  expect_named(res, c("Locus", "statistic", "df", "p.value", "method"))
  expect_equal(res$Locus, column_class(arapat, "locus"))
  expect_equal(res$statistic[res$Locus == "LTRS"],
               unname(hwe.test(arapat$LTRS, suppress_warnings = TRUE)$statistic))

  rs <- hwe.test(arapat, stratum = "Species", loci = c("LTRS", "WNT"), suppress_warnings = TRUE)
  expect_named(rs, c("Stratum", "Locus", "statistic", "df", "p.value", "method"))
  expect_equal(nrow(rs), 6)
  gr <- hwe.test(dplyr::group_by(arapat, Species), loci = c("LTRS", "WNT"), suppress_warnings = TRUE)
  expect_equal(gr, rs)
})

test_that("hwe.test small-sample warnings and continuity correction", {
  AA <- locus(c("A", "A"))
  AB <- locus(c("A", "B"))
  loc <- c(rep(AA, 5), rep(AB, 5))
  df <- data.frame(L = loc)

  expect_warning(hwe.test(df))
  r <- hwe.test(df, suppress_warnings = TRUE)
  expect_match(r$method, "continuity correction")
})

test_that("hwe.test is not inflated by a rare allele at equilibrium", {
  # p(A)=0.9, p(B)=0.1 in exact HWE counts, plus a single rare C allele
  loc <- locus(c(rep("A:A", 81), rep("A:B", 18), "B:B", "A:C"), type = "separated")
  r <- hwe.test(loc, suppress_warnings = TRUE)
  expect_match(r$method, "continuity correction")
  expect_true(r$statistic < 1)
  expect_true(r$p.value > 0.5)
})

test_that("hwe.test chi-square warning tells the user to re-run with method = 'exact'", {
  loc <- locus(c(rep("A:A", 81), rep("A:B", 18), "B:B", "A:C"), type = "separated")
  expect_warning(hwe.test(loc), "method = \"exact\"")
  expect_warning(hwe.test(loc), "hwe.test\\(loc")
  expect_no_warning(hwe.test(loc, suppress_warnings = TRUE))
  # The exact test does not nag about small expectations (only n < 50 does)
  set.seed(1)
  expect_no_warning(hwe.test(loc, method = "exact", B = 500))

  # Several loci: one warning naming every affected locus
  data(arapat)
  w <- tryCatch(hwe.test(arapat), warning = conditionMessage)
  expect_match(w, "WNT")
  expect_match(w, "method = \"exact\"")
  expect_false(grepl("LTRS,", w))
})

test_that("hwe.test exact test (biallelic) matches known values", {
  mk <- function(aa, ab, bb) locus(rep(c("A:A", "A:B", "B:B"), c(aa, ab, bb)), type = "separated")
  r <- hwe.test(mk(81, 18, 1), method = "exact", suppress_warnings = TRUE)
  expect_s3_class(r, "htest")
  expect_null(r$statistic)
  expect_null(r$parameter)
  expect_equal(r$p.value, 1)
  expect_match(r$method, "^Exact test")
  expect_true(hwe.test(mk(10, 0, 10), method = "exact", suppress_warnings = TRUE)$p.value < 1e-4)

  # The closed form agrees with the Monte Carlo path on the same data
  p_exact <- hwe.test(mk(97, 2, 1), method = "exact")$p.value
  d <- genotype_frequencies(mk(97, 2, 1), suppress_warnings = TRUE)
  set.seed(1)
  p_mc <- gstudio:::.hwe_exact(d, ell = 3, B = 20000)$p.value
  expect_equal(p_mc, p_exact, tolerance = 0.005)
})

test_that("hwe.test exact test (multiallelic) and table output", {
  loc <- locus(c(rep("A:A", 81), rep("A:B", 18), "B:B", "A:C"), type = "separated")
  set.seed(1)
  r <- hwe.test(loc, method = "exact", B = 1000)
  expect_match(r$method, "Monte Carlo p-value, 1000 permutations")
  expect_true(r$p.value > 0.5)

  # A rare homozygote really is a departure, but less extreme than chi-square says
  y <- locus(c(rep("A:A", 80), rep("A:B", 19), "B:B", "C:C"), type = "separated")
  set.seed(1)
  pe <- hwe.test(y, method = "exact", B = 2000)$p.value
  pc <- hwe.test(y, suppress_warnings = TRUE)$p.value
  expect_true(pe > pc)

  data(arapat)
  set.seed(1)
  tb <- hwe.test(arapat, stratum = "Species", loci = c("LTRS", "WNT"),
                 method = "exact", B = 200, suppress_warnings = TRUE)
  expect_named(tb, c("Stratum", "Locus", "statistic", "df", "p.value", "method"))
  expect_true(all(is.na(tb$statistic)))
  expect_true(all(tb$p.value > 0 & tb$p.value <= 1))

  expect_equal(hwe.test(locus(rep("A:A", 60), type = "separated"), method = "exact")$p.value, 1)
  expect_error(hwe.test(loc, method = "fisher"))
  expect_error(hwe.test(loc, method = "exact", B = 0))
})


test_that( "hwe.test() rejects unknown loci and strata", {
  df <- small_pops()
  expect_error( hwe.test( df, loci = "Bogus" ), "not present" )
  expect_error( hwe.test( df, stratum = "Bogus" ), "stratum is NOT" )
})
