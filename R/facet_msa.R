##' The MSA would be plot in a field that you set.

##' @title segment MSA
##' @param field a single positive whole number of alignment columns per panel.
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
    validate_field(field)
    structure(list(field = field), class = "facet_msa")
}

validate_field <- function(field) {
    if (!is.numeric(field) || length(field) != 1L || !is.finite(field) ||
            field < 1 || field != floor(field)) {
        stop("`field` must be a single positive number of columns (a whole number).",
             call. = FALSE)
    }
}

facet_data <- function(msaData, field, origin = min(msaData$position)) {
    validate_field(field)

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

## Split a horizontal interval at tile edges. A boundary shared by two
## blocks belongs to both paths, but never creates a zero-length path.
msa_intervals <- function(left, right, origin, last, field) {
    edge <- origin - 0.5
    left <- pmax(left, edge)
    right <- pmin(right, last + 0.5)
    first <- floor((left - edge) / field)
    n <- ceiling((right - edge) / field) - first
    n[right <= left] <- 0L
    i <- rep.int(seq_along(n), n)
    facet <- sequence(n, from = first)
    start <- edge + facet * field
    data.frame(i = i, facet = facet, left = pmax(left[i], start),
               right = pmin(right[i], start + field))
}

facet_msa_layer <- function(ly, field, origin, last) {
    d <- ly$data
    if (!is.data.frame(d)) return(ly)
    gc_margin <- FALSE
    arc <- !is.null(ly$msa_helix)
    if (arc) {
        parts <- msa_intervals(d$x0 - d$r, d$x0 + d$r, origin, last, field)
        d <- d[parts$i, , drop = FALSE]
        d$facet <- parts$facet
        ## ggforce measures angles clockwise from the positive y axis.
        ## Keep the original centre and radius so adjacent pieces meet.
        angle <- function(x) asin(pmax(-1, pmin(1, (x - d$x0) / d$r)))
        if (ly$msa_helix == "above") {
            d$arc_start <- 2 * pi + angle(parts$left)
            d$arc_end <- 2 * pi + angle(parts$right)
        } else {
            d$arc_start <- pi - angle(parts$right)
            d$arc_end <- pi - angle(parts$left)
        }
    } else if ("seed_box" %in% names(d)) {
        parts <- msa_intervals(min(d$x), max(d$x), origin, last, field)
        d <- d[rep(seq_len(4), nrow(parts)), , drop = FALSE]
        d$x <- as.vector(rbind(parts$left, parts$left, parts$right, parts$right))
        d$facet <- rep(parts$facet, each = 4)
    } else if ("star_x" %in% names(d)) {
        d$facet <- (d$star_x - origin) %/% field
    } else if ("gc_x" %in% names(d)) {
        ## GC is a per-sequence summary. Use trailing padding where available.
        d$facet <- (last - origin) %/% field
        end <- origin + (d$facet + 1) * field - 1
        gc_margin <- all(end == last)
        d$gc_x <- if (gc_margin) Inf else pmin(end, pmax(last + 1, d$gc_x))
    } else if ("position" %in% names(d) || "logo_x" %in% names(d)) {
        d <- facet_data(d, field, origin)
    } else {
        return(ly)
    }
    ## Layers are environments shared with the original plot.
    out <- structure(list2env(as.list.environment(ly, all.names = TRUE),
                              parent = parent.env(ly)), class = class(ly))
    out$data <- d
    if (gc_margin) {
        ## With no empty column, put the dots just outside the panel.
        ## Only this grob may draw in the margin, leaving tile clipping intact.
        out$geom <- ggproto(NULL, ly$geom, draw_panel = function(data, panel_params, coord, ...) {
            points <- ggplot2::GeomPoint$draw_panel(data, panel_params, coord, ...)
            grid::grobTree(points, vp = grid::viewport(
                x = grid::unit(0.5, "npc") + grid::unit(4, "mm"), clip = "off"))
        })
    }
    if (arc) {
        out$mapping$start <- quote(arc_start)
        out$mapping$end <- quote(arc_end)
    }
    out
}
