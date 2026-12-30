##' Theme for ggmsa.
##'
##' @title theme_msa
##' @importFrom ggplot2 theme_minimal
##' @importFrom ggplot2 labs
##' @export
##' @author Lang Zhou
theme_msa <- function(){
  list(
    xlab(NULL),
    ylab(NULL),
    labs(fill = "Fills"),
    coord_fixed(),
    scale_x_continuous(expand = c(0,0)),
    theme_minimal() +
        theme(
            strip.text = element_blank(),
            panel.spacing.y = unit(.4, "in"),
            panel.grid = element_blank())
  )
}


##' @importFrom grDevices colorRampPalette
##' @importFrom RColorBrewer brewer.pal
##' @importFrom ggplot2 coord_cartesian
##' @importFrom ggplot2 scale_x_continuous
##' @importFrom ggplot2 scale_y_continuous
##' @importFrom ggplot2 scale_fill_gradientn
bar_theme <- function(tidy){
    data <- bar_data(tidy)
    color_palettes <- colorRampPalette(brewer.pal(n = 9, 
                                                  name = "Blues")[c(4:7)])
    list(
        xlab(NULL),
        ylab("consensus"),
        scale_x_continuous(breaks = data[[3]], 
                           labels = data[[1]],
                           expand = c(0,0)),
        scale_y_continuous(breaks = NULL),
        scale_fill_gradientn(colours = color_palettes(100)),
        theme_minimal() +
            theme(strip.text = element_blank(),
                  panel.grid.minor.x = element_blank(), 
                  panel.grid.major.x = element_blank())
        )
}

facet_scale <- function(facetData, field) {
    facet0_pos <- facetData[facetData$facet == 0, "position"]
    msa_start <- min(facet0_pos)
    facet0_end <- msa_start + field - 1

    ## x labels of facet 0 bounded strictly within [msa_start, facet0_end]
    facet0_xl_scale <- pretty(c(msa_start, facet0_end))
    facet0_xl_scale[1] <- msa_start
    facet0_xl_scale <- unique(round(facet0_xl_scale[facet0_xl_scale >= msa_start &
                                              facet0_xl_scale <= facet0_end]))

    max_f <- max(facetData$facet)
    if (max_f > 0) {
        offsets <- rep(seq_len(max_f) * field, each = length(facet0_xl_scale))
        xl_scale <- c(facet0_xl_scale,
                      rep.int(facet0_xl_scale, max_f) + offsets)
    } else {
        xl_scale <- facet0_xl_scale
    }

    max_pos <- max(facetData$position)
    xl_scale <- xl_scale[xl_scale <= max_pos]
    return(xl_scale)
}
