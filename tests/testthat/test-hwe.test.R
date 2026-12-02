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

  res <- hwe.test(df, method = "chisq", suppress_warnings = TRUE)
  expect_s3_class(res, "htest")
  expect_equal(unname(res$parameter), 1)
  expect_equal(names(res$statistic), "X-squared")
  expect_true(res$statistic < 0.01)
  expect_true(res$p.value > 0.95)
  expect_equal(res$data.name, "df$TPI")
  expect_equal(sum(res$observed), 100)

  res2 <- hwe.test(loc, method = "chisq", suppress_warnings = TRUE)
  expect_s3_class(res2, "htest")
  expect_equal(res2$data.name, "loc")
  expect_equal(res2$statistic, res$statistic)
})

test_that("hwe.test with several loci or strata returns a table", {
  data(arapat)
  res <- suppressWarnings( hwe.test(arapat, method = "chisq") )
  expect_s3_class(res, "data.frame")
  expect_named(res, c("Locus", "statistic", "df", "p.value", "method"))
  expect_equal(res$Locus, column_class(arapat, "locus"))
  expect_equal(res$statistic[res$Locus == "LTRS"],
               unname(hwe.test(arapat$LTRS, method = "chisq", suppress_warnings = TRUE)$statistic))

  set.seed(1)
  rs <- hwe.test(arapat, stratum = "Species", loci = c("LTRS", "WNT"), suppress_warnings = TRUE)
  expect_named(rs, c("Stratum", "Locus", "statistic", "df", "p.value", "method"))
  expect_equal(nrow(rs), 6)
  set.seed(1)
  gr <- hwe.test(dplyr::group_by(arapat, Species), loci = c("LTRS", "WNT"), suppress_warnings = TRUE)
  expect_equal(gr, rs)
})

test_that("hwe.test small-sample warnings and continuity correction", {
  AA <- locus(c("A", "A"))
  AB <- locus(c("A", "B"))
  loc <- c(rep(AA, 5), rep(AB, 5))
  df <- data.frame(L = loc)

  expect_warning(hwe.test(df))
  r <- hwe.test(df, method = "chisq", suppress_warnings = TRUE)
  expect_match(r$method, "continuity correction")
})

test_that("hwe.test is not inflated by a rare allele at equilibrium", {
  # p(A)=0.9, p(B)=0.1 in exact HWE counts, plus a single rare C allele
  loc <- locus(c(rep("A:A", 81), rep("A:B", 18), "B:B", "A:C"), type = "separated")
  r <- hwe.test(loc, method = "chisq", suppress_warnings = TRUE)
  expect_match(r$method, "continuity correction")
  expect_true(r$statistic < 1)
  expect_true(r$p.value > 0.5)
})

test_that("hwe.test chi-square warning tells the user to re-run with method = 'exact'", {
  loc <- locus(c(rep("A:A", 81), rep("A:B", 18), "B:B", "A:C"), type = "separated")
  expect_warning(hwe.test(loc, method = "chisq"), "method = \"exact\"")
  expect_warning(hwe.test(loc, method = "chisq"), "hwe.test\\(loc")
  expect_no_warning(hwe.test(loc, method = "chisq", suppress_warnings = TRUE))
  # The exact test (the default) does not nag about small expectations (only n < 50 does)
  set.seed(1)
  expect_no_warning(hwe.test(loc, B = 500))

  # Several loci: one warning naming every affected locus
  data(arapat)
  w <- tryCatch(hwe.test(arapat, method = "chisq"), warning = conditionMessage)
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
  pc <- hwe.test(y, method = "chisq", suppress_warnings = TRUE)$p.value
  expect_true(pe > pc)

  data(arapat)
  set.seed(1)
  tb <- hwe.test(arapat, stratum = "Species", loci = c("LTRS", "WNT"),
                 method = "exact", B = 200, suppress_warnings = TRUE)
  expect_named(tb, c("Stratum", "Locus", "statistic", "df", "p.value", "method"))
  expect_true(all(is.na(tb$statistic)))
  expect_true(all(tb$p.value > 0 & tb$p.value <= 1))

  expect_error(hwe.test(loc, method = "fisher"))
  expect_error(hwe.test(loc, method = "exact", B = 0))
})


test_that( "hwe.test() rejects unknown loci and strata", {
  df <- small_pops()
  expect_error( hwe.test( df, loci = "Bogus" ), "not present" )
  expect_error( hwe.test( df, stratum = "Bogus" ), "stratum is NOT" )
})

test_that("hwe.test() returns NA and warns for a stratum or locus with no genotypes", {
  df <- data.frame(Population = rep(c("P1", "P2"), each = 4),
                   L1 = locus(c("A:A","A:B","B:B","A:B","A:A","A:B","A:A","B:B"), type = "separated"),
                   L2 = locus(c("A:A","A:B","B:B","A:B","","","",""), type = "separated"))
  for (m in c("chisq", "exact")) {
    expect_warning(r <- hwe.test(df, stratum = "Population", method = m, suppress_warnings = TRUE),
                   "No genotypes for: L2 in P2")
    expect_equal(nrow(r), 4)
    empty <- r$Locus == "L2" & r$Stratum == "P2"
    expect_true(all(is.na(r[empty, c("statistic", "df", "p.value")])))
    expect_match(r$method[empty], "no genotypes; not tested")
    expect_false(any(is.na(r$p.value[!empty])))
  }
  # a single empty locus gives an htest with NA, and warns
  expect_warning(h <- hwe.test(locus(rep("", 5))), "No genotypes")
  expect_s3_class(h, "htest")
  expect_true(is.na(h$p.value))
  # the small-sample warning does not also name the empty test
  w <- tryCatch(hwe.test(df, stratum = "Population"), warning = conditionMessage)
  expect_false(grepl("Fewer than 50 genotypes for:[^\n]*L2 in P2", w))
})

test_that("hwe.test() defaults to the exact test", {
  loc <- locus(rep(c("A:A", "A:B", "B:B"), c(25, 50, 25)), type = "separated")
  expect_equal(hwe.test(loc), hwe.test(loc, method = "exact"))
  expect_match(hwe.test(loc)$method, "^Exact test")
})

test_that("hwe.test() returns NA, without a warning, for a monomorphic locus", {
  mono <- locus(rep("A:A", 60), type = "separated")
  for (m in c("exact", "chisq")) {
    expect_no_warning(r <- hwe.test(mono, method = m))
    expect_true(is.na(r$p.value))
    expect_match(r$method, "monomorphic locus; not tested")
  }
  expect_true(is.na(hwe.test(mono, method = "chisq")$statistic))
  # a small monomorphic stratum is not named in the small-sample warning
  df <- data.frame(Population = rep(c("P1", "P2"), c(10, 60)),
                   L1 = locus(c(rep("A:A", 10), rep(c("A:A", "A:B", "B:B"), c(15, 30, 15))),
                              type = "separated"))
  expect_no_warning(r <- hwe.test(df, stratum = "Population"))
  expect_true(is.na(r$p.value[r$Stratum == "P1"]))
  expect_false(is.na(r$p.value[r$Stratum == "P2"]))
})

test_that("hwe.test() stops for haploid or polyploid loci", {
  expect_error(hwe.test(locus(c("A", "B", "A"))), "only tests diploid loci")
  df <- data.frame(L1 = locus(c("A:B", "A:A", "B:B"), type = "separated"),
                   L4 = locus(c("A:A:B:B", "A:A:A:B", ""), type = "separated"))
  expect_error(hwe.test(df), "polyploid genotypes: L4\\.  Tests for other ploidies are not yet implemented")
  # missing genotypes do not count as a ploidy
  expect_no_error(hwe.test(df, loci = "L1", suppress_warnings = TRUE))
})
