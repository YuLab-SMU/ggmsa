color_visibility <- function(y){
    ## Conservation is computed from the alignment rows only; in a consensus
    ## view the synthetic "Consensus" row is not a sequence.
    y_seq <- y[as.character(y$name) != "Consensus", , drop = FALSE]
    if (nrow(y_seq) == 0) {
        return(y)
    }
    conser_data <- bar_data(y_seq)
    n_seq <- length(unique(y_seq$name))
    conser_data$visibility <- round(conser_data$Freq / n_seq, 2) * 100

    ## Match by position: the row order of y (name-major) is not the row
    ## order of the per-position conservation table.
    vis <- conser_data$visibility[match(as.character(y$position),
                                        as.character(conser_data$position))]
    ## Only rows with a colour and a conservation value are recoloured.
    ok <- !is.na(y$color) & !is.na(vis)
    if (any(ok)) {
        idx <- pmax(1L, pmin(100L, as.integer(round(vis[ok]))))
        cols <- as.character(y$color[ok])
        keys <- unique(cols)
        ## The ramp depends only on the original colour: build it once per
        ## colour instead of once per row.
        ramps <- lapply(keys, function(k) rev(colorRampPalette(colors = c(k, "#ffffff"))(100)))
        out <- character(length(cols))
        grp <- match(cols, keys)
        for (j in seq_along(keys)) {
            sel <- grp == j
            out[sel] <- ramps[[j]][idx[sel]]
        }
        y$color[ok] <- out
    }
    return(y)
}
