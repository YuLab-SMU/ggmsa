##' Multiple sequence alignment layer for ggplot2.
##'  It plot sequence conservation bar.

##' @title geom_msaBar

##' @return A list
##' @examples
##' #plot multiple sequence alignment and conservation bar.
##' f <- system.file("extdata/sample.fasta", package="ggmsa")
##' ggmsa(f, 221, 280, font = NULL, seq_name = TRUE) + geom_msaBar()
##' @export
##' @author Lang Zhou
geom_msaBar <- function() {
    structure(list(),
              class = "msaBar")
}

##' @importFrom ggplot2 geom_col
ly_bar <- function(tidy){
    data <- bar_data(tidy)
    mapping <- aes(x = position, y = Freq, fill = Freq)
    ly_bar <- geom_col(data = data,
                       mapping = mapping,
                       width = 1,
                       show.legend = FALSE)
    return(ly_bar)
}


##' get bar data

##' @title bar_data
##' @param tidy  Multiple aligned sequence files or 
##' object for representing nucleotide sequences
##' @return A data frame
##' @noRd
##' @author Lang Zhou
bar_data <- function(tidy){
    character_position <- unique(tidy$position)
    if (length(character_position) == 0L) {
        return(NULL)
    }
    posf <- factor(tidy$position, levels = character_position)
    ## one table for every column: rows in first-appearance position order,
    ## columns in alphabetical character order (which.max ties -> first column)
    tab <- table(posf, tidy$character)
    nc <- ncol(tab)
    if (nc == 0L) {
        Var1 <- rep(NA_character_, length(character_position))
        Freq <- rep(0L, length(character_position))
    } else {
        best <- max.col(tab, ties.method = "first")
        Freq <- as.integer(tab[cbind(seq_along(character_position), best)])
        Var1 <- colnames(tab)[best]
        Var1[Freq == 0L] <- NA_character_
    }
    conservation_score <- data.frame(Var1 = Var1,
                                     Freq = Freq,
                                     position = character_position,
                                     stringsAsFactors = FALSE)
    rownames(conservation_score) <- as.character(character_position)
    return(conservation_score)
}
