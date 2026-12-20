##' plot sequence logo for MSA based 'ggolot2'

##' @title seqlogo
##' @param msa Multiple sequence alignment file or object for representing 
##' either nucleotide sequences or peptide sequences.
##' @param start Start position to plot.
##' @param end End position to plot.
##' @param font font families, possible values are 'helvetical', 'mono', and 
##' 'DroidSansMono', 'TimesNewRoman', 'AlleleMono'.  Defaults is 'DroidSansMono'. 
##' If font=NULL, only the background tiles is drawn.
##' @param color A Color scheme. One of 'Clustal', 'Chemistry_AA', 
##' 'Shapely_AA', 'Zappo_AA', 'Taylor_AA', 'LETTER', 'CN6','Chemistry_NT', 
##' 'Shapely_NT', 'Zappo_NT', 'Taylor_NT'. Defaults is 'Chemistry_AA'.
##' @param custom_color A data frame with two cloumn called "names" and 
##' "color".Customize the color scheme.
##' @param adaptive A logical value indicating whether the overall height of
##' seqlogo corresponds to the number of sequences. If FALSE, seqlogo
##' overall height = 4, fixed. Ignored when \code{height} is supplied.
##' @param height A single positive number giving the overall logo height.
##' When \code{NULL} (default), the height follows \code{adaptive}.
##' @param top  A logical value. If TRUE, seqlogo is aligned to the top of MSA.
##' @return ggplot object
##' @examples
##' #plot sequence motif independently
##' nt_sequence <- system.file("extdata", "LeaderRepeat_All.fa", 
##'                            package = "ggmsa")
##' seqlogo(nt_sequence, color = "Chemistry_NT")
##' seqlogo(nt_sequence, color = "Chemistry_NT", height = 6)
##' @export
##' @author Lang Zhou
seqlogo <- function(msa, 
                    start = NULL, 
                    end = NULL, 
                    font = "DroidSansMono", 
                    color = "Chemistry_AA", 
                    adaptive = FALSE, 
                    height = NULL,
                    top = FALSE, 
                    custom_color = NULL) {
  
    data <- tidy_msa(msa, start = start, end = end)
    ggplot() + geom_logo(data, 
                         font = font, 
                         color = color, 
                         adaptive = adaptive,
                         height = height,
                         top = top, 
                         custom_color = custom_color) +
        theme_minimal() + xlab(NULL) + ylab(NULL) +
        theme(legend.position = 'none') + 
        theme(panel.grid = element_blank(), axis.text.y = element_blank()) +
        coord_fixed()
}

##' Multiple sequence alignment layer for ggplot2. It plot sequence motifs.

##' @title geom_seqlogo
##' @param font font families, possible values are 'helvetical', 'mono', 
##' and 'DroidSansMono', 'TimesNewRoman', 'AlleleMono'. Defaults is 'DroidSansMono'.
##' @param color A Color scheme. One of 'Clustal', 'Chemistry_AA', 
##' 'Shapely_AA', 'Zappo_AA', 'Taylor_AA', 'LETTER', 'CN6', 'Chemistry_NT', 
##' 'Shapely_NT', 'Zappo_NT', 'Taylor_NT'. Defaults is 'Chemistry_AA'.
##' @param custom_color A data frame with two cloumn called "names" and 
##' "color".Customize the color scheme.
##' @param adaptive A logical value indicating whether the overall height
##' of seqlogo corresponds to the number of sequences. If FALSE,
##' seqlogo overall height = 4, fixed. Ignored when \code{height} is supplied.
##' @param height A single positive number giving the overall logo height.
##' When \code{NULL} (default), the height follows \code{adaptive}.
##' @param top A logical value. If TRUE, seqlogo is aligned to the top of MSA.
##' @param show.legend logical. Should this layer be included in the legends?
##' @param ... additional parameter
##' @return A list
##' @examples
##' #plot multiple sequence alignment and sequence motifs
##' f <- system.file("extdata/LeaderRepeat_All.fa", package="ggmsa")
##' ggmsa(f,font = NULL,color = "Chemistry_NT") + geom_seqlogo()
##' ggmsa(f,font = NULL,color = "Chemistry_NT") + geom_seqlogo(height = 6)
##' @export
##' @author Lang Zhou
geom_seqlogo <- function(font = "DroidSansMono", color = "Chemistry_AA", 
                         adaptive = TRUE, height = NULL,
                         top = TRUE, custom_color = NULL,
                         show.legend = FALSE, ...) {
    structure(list(font = font,
                   color = color,
                   adaptive = adaptive,
                   height = height,
                   top = top,
                   custom_color = custom_color,
                   show.legend = show.legend),
              class = "seqlogo")
}


geom_logo <- function(data, font = "DroidSansMono", color = "Chemistry_AA",
                      adaptive = FALSE, height = NULL,
                      top = TRUE, custom_color = NULL,
                      show.legend = FALSE, ...) {
    mapping  <- aes(x = logo_x,
                    y = logo_y,
                    group = group,
                    fill = I(color))
    logo_data <- seqlogo_data(data, font = font, color = color,
                              adaptive = adaptive, height = height,
                              top = top,
                              custom_color = custom_color)

    ly_logo <- geom_polygon(mapping = mapping, data = logo_data,
                            inherit.aes = FALSE, show.legend = show.legend)
    return(ly_logo)
}

seqlogo_data <- function(data, font = "DroidSansMono", 
                         color = "Chemistry_AA", adaptive = FALSE,
                         height = NULL, top = TRUE, custom_color = NULL){
    tidy <- data

    if (!is.null(height) &&
        (!is.numeric(height) || length(height) != 1L ||
         !is.finite(height) || height <= 0)) {
        stop("`height` must be a single positive number.", call. = FALSE)
    }

    if (color == "Clustal") {
        tidy <- color_Clustal(tidy)
    } else{
        tidy <- color_scheme(tidy, color, custom_color)
    }

    if (!is.null(height)) {
        total_height <- height
    } else if (adaptive) {
        seq_number  <-  as.character(unique(tidy[[1]]))
        total_height <- length(seq_number) / 6
    } else {
        total_height <- 4
    }

    logo_width <- getOption("logo_width", 0.9)
    ## assign the start postion to the first label
    col_num <- as.numeric(levels(factor(tidy$position)))
    pos_groups <- split(seq_len(nrow(tidy)),
                        factor(tidy$position, levels = as.character(col_num)))

    ## One spec row per (position, character) in the original stacking order:
    ## positions ascending, characters by ascending height, ties by table order.
    spec_parts <- lapply(seq_along(col_num), function(k) {
        j <- col_num[k]
        clo <- tidy[pos_groups[[k]], ]
        tb <- table(clo$character)
        fre <- tb / sum(tb)
        ywidth <- sort(total_height * fre)
        chars <- names(ywidth)
        nc <- length(chars)
        cc <- unique(clo[c("character", "color")])
        list(j = rep(j, nc),
             char = chars,
             w = as.numeric(ywidth),
             ymotif = vapply(seq_along(ywidth),
                             function(i) sum(ywidth[0:(i - 1)]), numeric(1)),
             nseq = rep(nrow(clo), nc),
             color = cc$color[match(chars, as.character(cc$character))])
    })
    spec_cols <- c("j", "char", "w", "ymotif", "nseq", "color")
    spec_list <- lapply(spec_cols, function(nm)
        unlist(lapply(spec_parts, `[[`, nm), use.names = FALSE))
    names(spec_list) <- spec_cols
    spec <- structure(spec_list, class = "data.frame",
                      row.names = .set_row_names(length(spec_list$j)))

    ## Precompute each glyph once; the per-vertex arithmetic below is the
    ## same sequence of operations as the original per-character version.
    font_f <- font_fam[[font]]
    glyphs <- lapply(unique(spec$char), function(ch) {
        dd <- font_f[[ch]]
        lx <- dd$x * logo_width/diff(range(dd$x))
        lx <- lx - min(lx) - logo_width/2
        list(lx = lx, oy = dd$y, diffy = diff(range(dd$y)),
             min_oy = min(dd$y), ord = dd$order, n = nrow(dd))
    })
    names(glyphs) <- unique(spec$char)

    pool_lx <- unlist(lapply(glyphs, `[[`, "lx"), use.names = FALSE)
    pool_oy <- unlist(lapply(glyphs, `[[`, "oy"), use.names = FALSE)
    pool_ord <- unlist(lapply(glyphs, `[[`, "ord"), use.names = FALSE)
    pool_diffy <- unname(vapply(glyphs, `[[`, numeric(1), "diffy"))
    pool_min_oy <- unname(vapply(glyphs, `[[`, numeric(1), "min_oy"))
    ns <- unname(vapply(glyphs, `[[`, integer(1), "n"))
    starts <- unname(c(0L, cumsum(ns)))

    ci <- match(spec$char, names(glyphs))
    nv <- ns[ci]
    pool_idx <- rep(starts[ci], times = nv) + sequence(nv)
    w <- rep(spec$w, times = nv)
    half <- rep(spec$w / 2, times = nv)
    diffy <- rep(pool_diffy[ci], times = nv)
    min_oy <- rep(pool_min_oy[ci], times = nv)

    logo_x <- pool_lx[pool_idx] + rep(spec$j, times = nv)
    logo_y <- (pool_oy[pool_idx] * w) / diffy
    logo_y <- logo_y - (min_oy * w) / diffy
    logo_y <- logo_y - half
    logo_y <- logo_y + rep(spec$ymotif, times = nv)
    logo_y <- logo_y + half
    if (top) {
        logo_y <- logo_y + rep(spec$nseq, times = nv) + .5
    }

    char <- rep(spec$char, times = nv)
    group <- rep(paste0("P", spec$j, "-Char", spec$char), times = nv)
    moti_da <- structure(
        list(logo_x = logo_x,
             logo_y = logo_y,
             order = pool_ord[pool_idx],
             char = char,
             group = group,
             color = rep(spec$color, times = nv)),
        class = "data.frame", row.names = .set_row_names(length(logo_x))
    )
    moti_da$name <- as.character(tidy[1,1])
    other_cn <- names(moti_da)[!names(moti_da) == 'name']
    moti_da <- moti_da[c("name", other_cn)]
    add_col <- tidy[,!names(tidy) %in% names(moti_da)]
    cbind(add_col[1,], moti_da, row.names = NULL)
}

















