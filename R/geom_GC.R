##' Multiple sequence alignment layer for ggplot2. It plot points of GC content.

##' @title geom_GC
##' @param show.legend logical. Should this layer be included in the legends?
##' @return a ggplot layer
##' @examples
##' #plot GC content
##' f <- system.file("extdata/LeaderRepeat_All.fa", package="ggmsa")
##' ggmsa(f, font = NULL, color="Chemistry_NT") + geom_GC()
##' @export
##' @author Lang Zhou
geom_GC <- function(show.legend = FALSE) {
    structure(list(show.legend = show.legend),
              class = "GCcontent")
}


geom_GC1 <- function(tidyData, show.legend = FALSE, GC_pos = getOption("GC_pos", 0)){
    tidy <- tidyData
    #tidy <- tidy_msa(msa = msa, start = start, end = end)

    GC <- content_GC(tidy)
    GC <-GC[GC$character == "GC",]
    GC$gc_x <- max(tidy$position) + GC_pos
    ly_GC <- geom_point(data = GC,
                        mapping = aes(x = gc_x,
                                      y = ypos,
                                      size = fre),
                        color = "#51a6e9",
                        na.rm = TRUE,
                        show.legend = show.legend)
    return(ly_GC)
}
##' get GC content

##' @title content_GC
##' @param data  Multiple aligned sequence files or objects
##'  for representing nucleotide sequences
##' @return A data frame
##' @noRd
##' @author Lang Zhou
content_GC<- function(data){
    tidy <- data
    if (!is.factor(tidy$name)) tidy$name <- factor(tidy$name, levels = unique(tidy$name))
    tidy$ypos <- as.numeric(tidy$name)
    seq_num <- unique(tidy$ypos)
    lchar_num <- lapply(seq_num, function(j){
        clo <- tidy[tidy$ypos == j, ]
        y <- prop.table(table(clo$character))
        y["GC"] <- sum(y[names(y) %in% c("G", "C")])
        num <-setNames(rep(0,5), c("A", "T", "G", "C", "GC"))
        common <- intersect(names(num), names(y))
        num[common] <- y[common]
        return(num)
    })

    char_num <- do.call(rbind,lchar_num)
    char_num <- as.data.frame(char_num)
    char_num["ypos"] =  seq_num
    char_num2 <- tidyr::pivot_longer(char_num,
                                     cols = c("A", "T", "C", "G", "GC"),
                                     names_to = "character",
                                     values_to = "fre")
    return(char_num2)
}



