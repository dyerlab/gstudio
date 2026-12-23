#' Estimate genetic distances among individuals or strata
#' 
#' This is the primary front-end function for estimating genetic distances among
#'  either individuals or strata.
#' @param x A \code{data.frame} object with \code{\link{locus}} columns, or a single \code{locus} vector.
#' @param stratum The strata by which genetic distances are estimated (default="Population").
#'    Optional for individual-based distance metrics like AMOVA, Bray and Bruvo.
#' @param mode The genetic distance metric to use (case is ignored, so \code{"dcGD"} and \code{"dcgd"} are the same):
#'    \describe{
#'      \item{amova}{Inter-individual squared Euclidean distance (Peakall et al. 1995, Smouse & Peakall 1999)}
#'      \item{bray}{Inter-individual Bray-Curtis / shared allele distance (Bowcock et al. 1994)}
#'      \item{bruvo}{Inter-individual stepwise-mutation distance for microsatellites
#'        (Bruvo et al. 2004), for any ploidy.  Alleles must be numeric sizes; they
#'        are divided by \code{repeat_length} (default \code{1}; a single number or
#'        a vector named by locus) to give repeat counts.  Alleles \eqn{x} repeats
#'        apart are \eqn{1 - 2^{-x}} apart; a locus scores the best pairing of the
#'        two genotypes' alleles, and loci are averaged over those typed in both
#'        individuals (with the same ploidy).  Ranges from 0 to 1.}
#'      \item{dps}{Stratum-level shared allele distance (1 - Ps)}
#'      \item{cavalli}{Cavalli-Sforza & Edwards (1967) chord distance}
#'      \item{cgd}{Conditional Genetic Distance via Population Graphs (Dyer & Nason 2004)}
#'      \item{dcgd}{Directional Conditional Genetic Distance (dcGD): each
#'        Population Graph edge's cGD split into two directed shares in proportion to
#'        the genetic-gravity neighbourhood weights (see \code{\link{dcgd}} and
#'        \code{vignette("genetic_gravity")}), returned as all-pairs directed
#'        shortest-path distances.  The matrix is \strong{asymmetric}: \code{[i, j]}
#'        is the distance from \code{i} to \code{j}, shorter in the direction of
#'        gene flow.  The bandwidth is set with \code{gamma} (default \code{0.5}).}
#'      \item{euclidean}{Euclidean allele frequency distance}
#'      \item{jaccard}{Jaccard set dissimilarity}
#'      \item{nei}{Nei's unbiased genetic distance (1978)}
#'      \item{ss}{Partitioned Sum of Squares distance from AMOVA}
#'    }
#' @param ... Options for the chosen metric: \code{gamma}, the bandwidth
#'    multiplier for \code{mode = "dcGD"}, and \code{repeat_length} for
#'    \code{mode = "bruvo"}; other modes take none, and unused arguments are
#'    reported.
#' @return A pairwise distance matrix (asymmetric for \code{mode = "dcGD"}).
#'    Stratum-level matrices have the stratum names as row and column names,
#'    in order of first appearance in \code{x}, the same order as
#'    \code{\link{strata_coordinates}} and \code{\link{strata_distance}}.
#'    Individual-level matrices (\code{amova}, \code{bray}, \code{bruvo})
#'    keep the row order of \code{x}.
#' @seealso \code{\link{dcgd}} to compute dcGD from an existing Population Graph.
#' @export
#' @author Rodney J. Dyer \email{rjdyer@@vcu.edu}
#' @examples
#' AA <- locus( c("A","A") )
#' AB <- locus( c("A","B") )
#' BB <- locus( c("B","B") )
#' loci <- c(AA,AB,AB,BB,BB,AA,AB,BB,AA,BB) 
#' df <- data.frame( Population=c(rep("Pop-A",5), rep("Pop-B",5)), TPI=loci)
#' genetic_distance(df, mode="amova")
#' genetic_distance(df, mode="dps")
#' genetic_distance(df, mode="cavalli")
#' genetic_distance(df, mode="nei")
#' data(cornus_florida)
#' D <- genetic_distance(cornus_florida[1:5, ], mode = "bruvo", repeat_length = 2)
#' round(D, 3)
#' \donttest{
#' data(gravity)
#' P <- genetic_distance(gravity, mode = "dcGD")
#' P[1:4, 1:4]   # rows: from, columns: to
#' }
genetic_distance <- function( x, stratum="Population", mode, ... ){

  if( missing(mode)) 
    stop("You need to indicate which genetic distance you would like to use.")
  
  mode <- tolower(mode)

  if( is(x,"locus") ) {
    x <- data.frame(Locus=x,Stratum=stratum)
    stratum <- "Stratum"
  }
  
  if( !is(x,"data.frame") )
    stop("You must either pass a 'locus' vector or a 'data.frame' with 'locus' objects in it to this function.")

  stratum <- .detect_stratum(x, stratum, default = "Population", explicit = !missing(stratum))
  x <- .plain_df(x)

  ret <- NULL
  if( !(mode %in% c("dcgd", "bruvo")) )
    chkDots(...)

  if( mode == "amova" )
    ret <- dist_amova(x)
  
  else if( mode == "bray"){
    x[[stratum]] <- seq_along(x[,1])
    ret <- dist_bray(x=x,stratum=stratum)
  }
  
  else if( mode == "bruvo")
    ret <- dist_bruvo(x, ...)
  
  else if( mode == "euclidean") 
    ret <- dist_euclidean(x,stratum=stratum)
  
  else if( mode == "cgd") 
    ret <- dist_cgd(x,stratum=stratum)
  
  else if( mode == "dcgd")
    ret <- dist_dcgd(x, stratum=stratum, ...)
  
  else if( mode == "nei")
    ret <- dist_nei(x,stratum=stratum)
  
  else if( mode == "dps")
    ret <- dist_bray(x,stratum=stratum)
  
  else if( mode == "jaccard" )
    ret <- dist_jaccard(x,stratum=stratum)
  
  else if( mode %in% c("cavalli", "chord") )
    ret <- dist_cavalli(x, stratum=stratum)
  
  else if( mode == "ss" )
    ret <- dist_ss(x, stratum=stratum)
  
  else
    stop("Unrecognized genetic distance metric being requested.")

  # Rows and columns follow the data: individuals in row order, strata in
  #   order of first appearance (as strata_coordinates() and
  #   strata_distance() return them), not sorted as text.
  if( mode != "amova" && mode != "bruvo" && !is.null( rownames( ret ) ) ) {
    ord <- unique( as.character( x[[stratum]] ) )
    if( setequal( ord, rownames( ret ) ) )
      ret <- ret[ord, ord, drop = FALSE]
  }


  return(ret)
}




