#' Estimation of genetic structure and differentiation statistics
#' 
#' This function is the primary front-end for estimating common genetic structure
#'  and differentiation statistics across loci and strata.
#' @param x An object of type \code{data.frame} with at least a single column
#'  of type \code{\link{locus}}.
#' @param stratum The stratum to use as groupings (default='Population').
#' @param mode Which statistic to estimate. Current options include:
#' \describe{
#'  \item{Fst}{Wright's Fst parameter based upon variance in allele frequencies}
#'  \item{Gst}{Nei's Gst parameter}
#'  \item{Gst_prime}{Hedrick's (2005) standardized Gst': Gst divided by its
#'   maximum given Hs (see \emph{Within-population heterozygosity limits Gst})}
#'  \item{Dest}{Jost's (2008) D_est, a measure of allelic differentiation}
#'  \item{PhiST}{Phi_ST from an analysis of molecular variance (AMOVA; Excoffier
#'   et al. 1992) of the squared AMOVA distances among individuals (Smouse &
#'   Peakall 1999), the same distances as \code{genetic_distance(mode = "AMOVA")}}
#'  \item{PhiFT}{TwoGener Phi_FT (Smouse et al. 2001): differentiation of the
#'   pollen pools sampled by different mothers.  \code{x} holds mothers and their
#'   offspring; the maternal contribution is removed from each offspring with
#'   \code{\link{minus_mom}} and the paternal gametes are partitioned among maternal
#'   families as for PhiST.  The stratum is the maternal family (default \code{"ID"}
#'   for this mode) and mothers have \code{offspring} equal to "0"; see
#'   \code{data(cornus_florida)} for the layout.  An offspring with its mother's
#'   heterozygous genotype (an ambiguous paternal allele) is represented by its
#'   expected allele vector; a gamete incompatible with its mother is set to
#'   missing at that locus.  A mother not genotyped at a locus has her genotype
#'   reconstructed from her offspring by maximum likelihood, used only when it is
#'   at least 20 times as likely as the next best genotype; otherwise her offspring
#'   are set to missing at that locus.  Each reconstruction is reported in a
#'   message and in the \code{"maternal_inference"} attribute of the result.}
#' }
#' @param nperm The number of permutations used to test the hypothesis that
#'  the parameter = 0 (default=0).
#' @param size.correct A flag indicating that the estimate should be corrected
#'  based upon sample sizes (default=TRUE).
#' @param offspring For \code{mode = "PhiFT"} only: the column of offspring numbers,
#'  "0" for mothers (default "OffID").
#' @param pairwise A flag indicating that the analysis should be done among all pairs of 
#'  strata (default=FALSE).
#' @param locus An optional parameter specifying the locus or loci to be used
#'  in the analysis. If this is not specified, then all loci are used.
#' @param multilocus For \code{mode = "Gst_prime"} and \code{mode = "Dest"} only:
#'  how the \code{Multilocus} row is computed.  \code{"average"} (the default)
#'  applies the estimator to the across-locus means of Hs and Ht, as \pkg{mmod}
#'  and \pkg{hierfstat} do; \code{"harmonic"} takes the harmonic mean of the
#'  per-locus estimates (Jost 2008).  See the section
#'  \emph{Multilocus estimates} below.  Ignored by the other modes.
#' @return An object of type \code{data.frame} with columns \code{Locus}, the
#'  estimate (named for the mode: \code{Gst}, \code{Gst_prime}, \code{Dest} or
#'  \code{Fst}), \code{Hs}, \code{Ht} and, when \code{nperm > 0}, \code{p.value},
#'  in that order for every mode.  There is one row per locus and, when more than one locus is analysed, a
#'  \code{Multilocus} row whose \code{Hs} and \code{Ht} are arithmetic means across
#'  loci.  The multilocus estimate is 1 - mean(Hs)/mean(Ht) for \code{Gst} and
#'  \code{Fst} (Culley et al. 2002), and for \code{Gst_prime} and \code{Dest}
#'  depends on \code{multilocus} (see \emph{Multilocus estimates}).  For the
#'  \code{Gst}, \code{Gst_prime} and \code{Dest} modes the reported \code{Hs} and
#'  \code{Ht} are the values the estimate was built from (size-corrected when
#'  \code{size.correct = TRUE}).  Monomorphic loci have no estimate (\code{NA}).
#'  With \code{nperm > 0},
#'  \code{p.value} holds add-one permutation p-values; strata are permuted across
#'  individuals (the same permutation for every locus) so the \code{Multilocus} row
#'  is tested too.
#'
#'  \code{PhiST} and \code{PhiFT} have their own layout: \code{Locus}, the
#'  estimate, \code{sigma2_among}, \code{sigma2_within} and (when \code{nperm > 0})
#'  \code{p.value}, where
#'  Phi = sigma2_among / (sigma2_among + sigma2_within).  \code{PhiFT} also has
#'  \code{Nep} = 1 / (2 PhiFT), the effective number of pollen donors (\code{NA}
#'  when PhiFT <= 0), before \code{p.value}.  Individuals with a missing stratum
#'  are dropped, each locus uses the individuals genotyped at it, and the
#'  \code{Multilocus} row sums the variance components across loci (with complete
#'  data, the same as an AMOVA of the distances summed across loci).  As usual for
#'  AMOVA, sigma2_among and so Phi can be negative when there is no structure;
#'  negative values are kept, including in the \code{Multilocus} sums.
#'  \code{size.correct} does not apply to these two modes.
#'
#'  If \code{pairwise=TRUE}, it returns a symmetric matrix of the multilocus
#'  estimate (or the single-locus estimate when only one locus is used) between
#'  every pair of strata.  For \code{PhiST} and \code{PhiFT} the distances (and,
#'  for \code{PhiFT}, the gametes and allele frequencies) come from the whole
#'  sample, so each pair is a sub-analysis of the global one.
#' @section Within-population heterozygosity limits Gst:
#'  What sets the scale of Gst is the within-stratum heterozygosity Hs, not the
#'  number of alleles.  Gst can never exceed roughly 1 - Hs; for k strata the
#'  ceiling is (k - 1)(1 - Hs) / (k - 1 + Hs) (Hedrick 2005).  When strata are
#'  highly heterozygous, Gst stays small even if they share no alleles at all.
#'  Loci with many alleles usually have high Hs, so allele count is a
#'  reasonable stand-in, but a locus with modest Hs whose strata are nearly
#'  fixed for different alleles is also at its ceiling.  Gst_prime rescales Gst
#'  by the ceiling, and Dest measures allelic differentiation directly.  When
#'  Hs is low the ceiling hardly matters and Gst and Gst_prime are similar.
#'  For the three \code{arapat} lineages (\code{stratum = "Species"}), ZMP
#'  (Hs 0.17) has Gst 0.155 and Gst_prime 0.204; MP20 (Hs 0.63) has Gst 0.282
#'  but Gst_prime 0.992; and ATPS (Hs 0.30, only 4-6 alleles per lineage) has
#'  Gst 0.604, already at its ceiling, and Gst_prime 0.990.
#'
#' @section Choosing an estimator:
#'  Choose the estimator by the question, not by the locus.  Gst and Fst
#'  describe the balance of drift and migration and are the ones tied to
#'  population-genetic models such as Ne m (Whitlock 2011).  Dest and
#'  Gst_prime describe how different the allele pools are, and suit the
#'  question "how distinct are these groups?".  Mixing them (Gst_prime for some
#'  loci, Gst for others) puts values on different scales and makes the
#'  multilocus summary meaningless.  Meirmans & Hedrick (2011) recommend
#'  computing both kinds on every locus and reporting them side by side.
#'
#' @section Gst, Gst_prime and Dest (estimators and assumptions):
#'  All three statistics are built from the same two quantities, computed
#'  separately for every locus.
#'
#'  \describe{
#'   \item{Within-stratum diversity, Hs}{The unweighted mean over strata of the
#'    expected heterozygosity 1 - sum(p^2), where p are the allele frequencies in
#'    each stratum.  Every stratum counts equally, whatever its sample size.}
#'   \item{Total diversity, Ht}{1 - sum(pbar^2), where pbar is the
#'    \emph{unweighted} mean of the stratum allele frequencies (Nei 1973, 1987).
#'    This treats the strata, not the individuals, as the units of the total
#'    population, so a heavily sampled stratum does not pull Ht toward its own
#'    frequencies.  Versions of gstudio before 1.15.5 pooled all individuals
#'    (a sample-size-weighted Ht).  The two agree when strata have equal sample
#'    sizes and can differ noticeably when they do not.}
#'   \item{Sample sizes and missing data}{Only individuals genotyped at a locus
#'    (and with a non-missing stratum) are used for that locus.  The number of
#'    strata k and the harmonic mean stratum size nh are counted per locus from
#'    those individuals.  A stratum with no genotypes at a locus is left out of
#'    that locus entirely (it does not count towards k), and a locus genotyped in
#'    fewer than two strata has no estimate.}
#'   \item{Sample-size correction}{With \code{size.correct = TRUE},
#'    Hs_est = 2nh / (2nh - 1) Hs and Ht_est = Ht + Hs_est / (2knh) (Nei & Chesser
#'    1983, in the form given by Jost 2008, eqs. 12-13).  This form uses expected,
#'    not observed, heterozygosity, so it assumes Hardy-Weinberg proportions
#'    within strata, and it counts 2nh gene copies per stratum, so it assumes
#'    diploid data.}
#'   \item{Estimators}{Gst = 1 - Hs/Ht (Nei 1973);
#'    Gst_prime = Gst (k - 1 + Hs) / ((k - 1)(1 - Hs)) (Hedrick 2005);
#'    Dest = [(Ht - Hs) / (1 - Hs)] [k / (k - 1)] (Jost 2008).  A monomorphic
#'    locus (Ht = 0) has no estimate.}
#'  }
#'
#' @section Multilocus estimates:
#'  The \code{Multilocus} row reports the arithmetic means of the per-locus Hs and
#'  Ht.  Monomorphic loci contribute Hs = Ht = 0 to these means, as they do in
#'  \pkg{mmod} and \pkg{hierfstat}.
#'
#'  \describe{
#'   \item{\code{Gst} (and \code{Fst})}{Always the ratio of averages,
#'    1 - mean(Hs) / mean(Ht) (Culley et al. 2002).  Gst is a ratio of
#'    heterozygosities, and averaging the numerator and denominator separately
#'    weights each locus by its diversity.  Averaging the per-locus ratios would
#'    give every locus equal weight, however little variation it has.}
#'   \item{\code{Gst_prime} and \code{Dest}, \code{multilocus = "average"} (default)}{The
#'    estimator applied to mean(Hs) and mean(Ht), with k the number of strata in
#'    the data.  This is \pkg{mmod}'s \code{D_Jost()$global.het} (and
#'    \code{diff_stats()$global["D_het"]}), and the same summary
#'    \pkg{hierfstat}'s \code{basic.stats()} uses for its overall \code{Dest}
#'    (built from its own Hs and Ht, below).  As for \code{Gst}, averaging Hs and
#'    Ht weights each locus by its diversity, so nearly monomorphic loci, whose
#'    per-locus estimates are the noisiest, count for little.  Every polymorphic
#'    locus is kept, including those with negative estimates, and the multilocus
#'    \code{Gst}, \code{Gst_prime} and \code{Dest} all come from the same Hs and Ht.}
#'   \item{\code{Gst_prime} and \code{Dest}, \code{multilocus = "harmonic"}}{The
#'    harmonic mean of the per-locus estimates, as Jost (2008) suggested for D.
#'    This is the other summary \pkg{mmod} reports (\code{D_Jost()$global.harm_mean},
#'    \code{diff_stats()$global["D_mean"]}).  Every locus counts equally, however
#'    little variation it has.  Loci with no estimate are left out.
#'    \strong{Negative} per-locus estimates are also left out, because the
#'    harmonic mean is undefined for negative values.  A negative estimate is
#'    sampling noise around zero differentiation, so dropping it biases the
#'    multilocus value upward when several loci show little or no structure.
#'    \pkg{mmod} returns \code{NA} in that case instead.  A locus with an
#'    estimate of exactly zero makes the harmonic mean zero.  The harmonic mean is
#'    pulled towards the smallest per-locus values, so it is often smaller than
#'    the \code{"average"} estimate.}
#'  }
#'
#' @section Agreement with other software:
#'  With \code{size.correct = TRUE} on diploid data, the per-locus Hs, Ht,
#'  \code{Gst} and \code{Dest}, and the multilocus \code{Gst} and \code{Dest}
#'  (\code{multilocus = "average"} always; \code{"harmonic"} when no per-locus
#'  estimate is negative),
#'  agree with \pkg{mmod}'s \code{diff_stats()}, \code{D_Jost()} and
#'  \code{Gst_Nei()} to rounding error, including loci with missing data (both
#'  count k and nh per locus and use the total number of strata for the
#'  averaged multilocus value).  The places where gstudio diverges, and why:
#'
#'  \describe{
#'   \item{Gst_prime vs. \pkg{mmod}'s \code{Gst_Hedrick()}}{\pkg{mmod} computes
#'    the G''st of Meirmans & Hedrick (2011),
#'    k (Ht - Hs) / ((k Ht - Hs)(1 - Hs)).  gstudio computes Hedrick's (2005)
#'    G'st, the statistic this mode is named for.  The two are different
#'    estimators and differ slightly, mostly when there are few strata.
#'    \pkg{mmod}'s global value is built from averaged Hs and Ht.}
#'   \item{\pkg{hierfstat}'s \code{basic.stats()}}{\pkg{hierfstat} uses Nei's
#'    (1987) estimators, which subtract an observed-heterozygosity term:
#'    Hs = nh/(nh - 1) [1 - mean(p^2) - Ho/(2nh)].  Where there is a heterozygote
#'    deficit (Fis > 0), as with inbreeding, selfing or a Wahlund effect within
#'    strata, \pkg{hierfstat}'s Hs is larger and its Gst-type statistics
#'    (\code{Fst}, \code{Dest}) are smaller.  Under Hardy-Weinberg proportions
#'    both approaches estimate the same quantities.  gstudio uses the
#'    expected-heterozygosity form so that Hs and Ht (and so Gst, G'st and D)
#'    depend only on allele frequencies and can be recomputed cheaply for the
#'    permutation tests.  \pkg{hierfstat}'s \code{Fstp} is Nei's Gst with a
#'    corrected Ht, not Hedrick's G'st.}
#'   \item{\code{mode = "Fst"}}{This mode uses the internal \code{Hes()} and
#'    \code{Ht()} functions, which do include the Nei (1987) observed-heterozygosity
#'    term.  Its Hs and Ht therefore differ from the \code{Gst} mode's, and it is
#'    closer in spirit to \pkg{hierfstat}.  It does not match \pkg{hierfstat}
#'    exactly, because \code{Ht()} drops strata with fewer than three genotyped
#'    individuals.}
#'  }
#'
#' @references
#'  Culley TM, Wallace LE, Gengler-Nowak KM, Crawford DJ (2002) A comparison of
#'  two methods of calculating GST, a genetic measure of population
#'  differentiation. \emph{American Journal of Botany} \strong{89}: 460-465.
#'
#'  Hedrick PW (2005) A standardized genetic differentiation measure.
#'  \emph{Evolution} \strong{59}: 1633-1638.
#'
#'  Jost L (2008) GST and its relatives do not measure differentiation.
#'  \emph{Molecular Ecology} \strong{17}: 4015-4026.
#'
#'  Meirmans PG, Hedrick PW (2011) Assessing population structure: FST and
#'  related measures. \emph{Molecular Ecology Resources} \strong{11}: 5-18.
#'
#'  Nei M (1973) Analysis of gene diversity in subdivided populations.
#'  \emph{Proceedings of the National Academy of Sciences USA} \strong{70}:
#'  3321-3323.
#'
#'  Nei M (1987) \emph{Molecular Evolutionary Genetics}. Columbia University
#'  Press, New York.
#'
#'  Nei M, Chesser RK (1983) Estimation of fixation indices and gene diversities.
#'  \emph{Annals of Human Genetics} \strong{47}: 253-259.
#'
#'  Whitlock MC (2011) G'ST and D do not replace FST.  \emph{Molecular Ecology}
#'  \strong{20}: 1083-1091.
#' @export
#' @examples
#'  AA <- locus( c("A","A") )
#'  AB <- locus( c("A","B") )
#'  BB <- locus( c("B","B") )
#'  locus <- c(AA,AA,AA,AA,BB,BB,BB,AB,AB,AA)
#'  locus2 <- c(AB,BB,AA,BB,BB,AB,AB,AA,AA,BB)
#'  Population <- c(rep("Pop-A",5),rep("Pop-B",5))
#'  df <- data.frame( Population, TPI=locus, PGM=locus2 )
#'  genetic_structure( df, mode="Gst")
#'  genetic_structure( df, mode="Fst")
#'  genetic_structure( df, mode="Dest")
#'  # Dest as the harmonic mean of the per-locus estimates (Jost 2008)
#'  genetic_structure( df, mode="Dest", multilocus="harmonic")
#'  genetic_structure( df, mode="PhiST", nperm=99)
#'  data(cornus_florida)
#'  genetic_structure( cornus_florida, mode="PhiFT" )
#'  genetic_structure( df, mode="Gst_prime", pairwise=TRUE)
genetic_structure <- function( x, stratum="Population", mode=c("Gst", "Gst_prime", "Dest", "Fst", "PhiST", "PhiFT")[1], nperm=0, size.correct=TRUE, pairwise=FALSE, locus, offspring="OffID", multilocus=c("average","harmonic") ) {
  
  if( !inherits(x,"data.frame") )
      stop("You need to pass a data frame to the function genetic_structure()...")
  
  is_ft <- tolower(mode[1]) %in% c("phift", "phi_ft")
  explicit <- !missing(stratum)
  if( is_ft && !explicit )
    stratum <- "ID"
  stratum <- .detect_stratum(x, stratum, default = if( is_ft ) "ID" else "Population", explicit = explicit)
  x <- .plain_df(x)
    
  if( !(stratum %in% names(x) ) ) 
    stop("You must specify which stratum to use for the estimation of genetic structure.")

  mode_clean <- tolower(mode)
  multilocus <- .structure_multilocus_arg( multilocus )
  if( !(mode_clean %in% c("fst", "gst", "gst_prime", "dest", "gst'", "phist", "phi_st", "phift", "phi_ft")) )
    stop(paste("The structure mode", mode, "is not recognized"))
  
  # subsets of loci
  if( !missing( locus ) ){
    
    if( all( locus %in% column_class(x,"locus")) ) 
      x <- x[, c(stratum, if( is_ft ) offspring, locus) ]
    else
      stop(paste("At least one of the loci you requested", paste(locus,collapse=", "), "is not in the data.frame you passed"))
  }
  
  is_st <- mode_clean %in% c( "phist", "phi_st" )
  if( pairwise && is_st )
    return( PhiST( x, stratum = stratum, pairwise = TRUE ) )
  if( pairwise && is_ft )
    return( PhiFT( x, stratum = stratum, offspring = offspring, pairwise = TRUE ) )

  # do this in a pair-wise fashion
  if( pairwise ) {
    pops <- levels( factor( x[[stratum]] ))
    K <- length(pops)
    ret <- matrix(0,nrow=K,ncol=K)
    rownames(ret) <- colnames(ret) <- pops
    diag(ret) <- NA
    for( i in 1:K){
      for( j in i:K){
        if( i!=j ){
          y <- rbind(x[x[[stratum]]==pops[i],], x[x[[stratum]]==pops[j],])
          r <- genetic_structure( y, stratum, mode_clean, nperm=0, size.correct, offspring=offspring, multilocus=multilocus )
          ret[i,j] <- ret[j,i] <-  r[nrow(r),2]
        } 
      }
    }
    
    return( ret )
  }
  
  else {
    ret <- data.frame()
    
    if( mode_clean == "gst") 
      ret <- Gst( x, stratum=stratum, nperm=nperm, size.correct=size.correct )
    
    else if( mode_clean %in% c("gst_prime", "gst'") ) 
      ret <- Gst_prime( x, stratum=stratum, nperm=nperm, size.correct=size.correct, multilocus=multilocus )
    
    else if( mode_clean == "dest" ) 
      ret <- Dest( x, stratum=stratum, nperm=nperm, size.correct=size.correct, multilocus=multilocus )
    
    else if( mode_clean == "fst" ) 
      ret <- Fst( x, stratum, nperm )

    else if( mode_clean %in% c( "phist", "phi_st" ) )
      ret <- PhiST( x, stratum = stratum, nperm = nperm )

    else if( mode_clean %in% c( "phift", "phi_ft" ) )
      ret <- PhiFT( x, stratum = stratum, offspring = offspring, nperm = nperm )

    names(ret)[names(ret) == "P"] <- "p.value"

    # p-values come only from permutation: without it there is no p.value column
    if( nperm > 0 ) {
      if( !("p.value" %in% names(ret)) )
        ret$p.value <- NA_real_
    } else
      ret$p.value <- NULL
  }
  

  
  return( ret )
}



