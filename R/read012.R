#' Imports from 012 files (not yet implemented)
#'
#' Placeholder for an importer of data stored in 012 format (as written by
#'  \code{vcftools --012}).  It is not yet implemented and returns \code{NULL}.
#' @param fileName The name of the base file with the 012 encoding, typically
#'  something like 'out.012'.  The importer will expect two more files in the
#'  same location: one ending in \code{.indiv} with the names of the
#'  individuals, and one ending in \code{.pos} with the contig and position
#'  of each marker.
#' @return \code{NULL} until the importer is implemented.
#' @keywords internal
#' @author Rodney J. Dyer \email{rjdyer@@vcu.edu}
from012 <- function( fileName ) {
  return( NULL )
}