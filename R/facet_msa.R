##' The MSA would be plot in a field that you set.

##' @title segment MSA
##' @param field a numeric vector of the field size.
##' @return ggplot layers
##' @examples
##' library(ggplot2)
##' f <- system.file("extdata/sample.fasta", package="ggmsa")
##' # 2 fields
##' ggmsa(f, end = 120, font = NULL, color="Chemistry_AA") + 
##'   facet_msa(field = 60)
##' # 3 fields
##' ggmsa(f, end = 120, font = NULL,  color="Chemistry_AA") + 
##'   facet_msa(field = 40)
##' @export
##' @author Lang Zhou
facet_msa <- function(field) {
    structure(list(field = field),
              class = "facet_msa"
              )
}

facet_data <- function(msaData, field, origin = min(msaData$position)) {

    if (length(field) != 1L || !is.numeric(field) || is.na(field) || field < 1) {
        stop("`field` must be a single positive number.", call. = FALSE)
    }

    if(origin > 1){
        pos_reset <- msaData$position - origin
        pos_reset[pos_reset == 0] <- 1
    }else {
        pos_reset <- msaData$position
    }
    msaData$facet <- pos_reset %/% field


    msaData[(pos_reset %% field) == 0, "facet"] <- 
        msaData[(pos_reset %% field) == 0, "facet"] - 1

    return(msaData)

}







