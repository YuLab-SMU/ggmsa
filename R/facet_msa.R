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

    if (!is.numeric(field) || length(field) != 1L || !is.finite(field) || field < 1) {
        stop("`field` must be a single positive number.", call. = FALSE)
    }

    ## Sequence logo layers store the first alignment position in `position`
    ## across all glyphs while encoding each glyph's true column in `group`
    ## ("P<pos>-Char<ch>"). Recover the true column so logos facet cleanly.
    pos <- if ("logo_x" %in% names(msaData) && "group" %in% names(msaData)) {
        parsed <- suppressWarnings(
            as.numeric(sub("^P([0-9.+-]+)-Char.*$", "\\1", msaData$group))
        )
        if (anyNA(parsed)) round(msaData$logo_x) else parsed
    } else {
        msaData$position
    }

    msaData$facet <- (pos - origin) %/% field
    return(msaData)
}

##' FacetWrap wrapper for uniform-width MSA rows compatible with CoordFixed (#72)
##'
##' Every panel in `facet_msa(field)` spans the exact same continuous width
##' `field` and shares the same y-range, so a single fixed aspect ratio
##' (`diff(y.range) / diff(x.range) * ratio`) is well-defined across all rows.
##' @noRd
facet_msa_wrap <- function() {
    fw <- facet_wrap(. ~ facet, ncol = 1, scales = "free_x")
    ggproto(NULL, fw,
        draw_panels = function(self, panels, layout, x_scales = NULL, y_scales = NULL,
                               ranges, coord, data = NULL, theme, params) {
            coord_use <- if (!coord$is_free()) {
                orig_coord <- coord
                ggproto(NULL, orig_coord, is_free = function(self) TRUE)
            } else {
                coord
            }
            ggproto_parent(FacetWrap, self)$draw_panels(
                panels = panels, layout = layout,
                x_scales = x_scales, y_scales = y_scales,
                ranges = ranges, coord = coord_use,
                data = data, theme = theme, params = params
            )
        }
    )
}
