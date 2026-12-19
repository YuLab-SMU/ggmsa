##'  plot Sequence Bundles for MSA based 'ggolot2'
##'
##'
##' @title ggSeqBundle
##' @importFrom ggfun geom_xspline
##' @param msa Multiple sequence alignment file(FASTA) or object for 
##' representing either nucleotide sequences or peptide sequences.Also receives
##'  multiple MSA files.
##'  eg:msa = c("Gram-negative_AKL.fasta", "Gram-positive_AKL.fasta").
##' @param line_width The width of bundles at each site, default is 0.3.
##' @param line_thickness The thickness of bundles at each site, default is 0.3.
##' @param line_high The high of bundles at each site, default is 0.
##' @param spline_shape A numeric vector of values between -1 and 1, which 
##' control the shape of the spline relative to the control points.
##' @param size A numeric vector of values between 0 and 1, 
##' which control the size of each lines.
##' @param alpha A numeric vector of values between 0 and 1, 
##' which control the alpha of each lines.
##' @param bundle_color The colors of each sequence bundles.
##' eg: bundle_color = c("#2ba0f5","#424242").
##' @param lev_molecule Reassigning the Y-axis and displaying 
##' letter-coded amino acids/nucleotides arranged by physiochemical 
##' properties or others.eg:amino acids hydrophobicity 
##' lev_molecule = c("-","A", "V", "L", "I", "P", "F", "W", "M", 
##'    "G", "S","T", "C", "Y", "N", "Q", "D", "E", "K","R", "H").
##' @return ggplot object
##' @export
##' @examples
##' aln <- system.file("extdata", "Gram-negative_AKL.fasta", package = "ggmsa")
##' ggSeqBundle(aln)
##' @author Lang Zhou
ggSeqBundle <- function(msa,
                        line_width = 0.3,
                        line_thickness = 0.3,
                        line_high = 0,
                        spline_shape = 0.3,
                        size = 0.5,
                        alpha = 0.2,
                        bundle_color = c("#2ba0f5","#424242"),
                        lev_molecule = c("-", "A", "V", "L", "I", "P", 
                                         "F", "W", "M", "G", "S","T", 
                                         "C", "Y", "N", "Q", "D", "E", 
                                         "K", "R", "H")
                        ) {
    if(length(msa) > length(bundle_color)) {
      stop("Each MSA group should be assigned a bundle color!!")
    }

    df <- lapply(seq_along(msa), function(i){
        df_aa <- tidy_msa(msa[[i]])
        df_aa$name <- as.character(df_aa$name)
        df_aa$group <- i
        df_aa
    })%>% do.call("rbind",.)

    dd <- adjustMSA(df_msa = df,
                    lev_molecule = lev_molecule,
                    line_width = line_width,
                    line_thickness = line_thickness,
                    line_high = line_high,
                    bundle_color = bundle_color
                    )

    mapping <- aes(x = position_adj, y = y_adj, 
                   group=name, color = I(bundle_color))
    ggplot(data = dd, mapping = mapping) +
        geom_xspline(shape = spline_shape, linewidth = size, alpha = alpha) +
            theme_bundles(df = df, lev_molecule = lev_molecule)

}



adjustMSA <- function(df_msa, lev_molecule, line_width, 
                      line_thickness, bundle_color, line_high) {
    n <- nrow(df_msa)
    idx <- rep(seq_len(n), each = 2L)
    data_scale <- df_msa[idx, , drop = FALSE]
    data_scale$position_adj <- rep(df_msa$position, each = 2L) +
        rep(c(-line_width, line_width), times = n)
    data_scale$y <- as.numeric(factor(data_scale$character, levels = lev_molecule))
    ## characters outside lev_molecule have y = NA; they cannot be spline control points
    data_scale <- data_scale[!is.na(data_scale$y), , drop = FALSE]

    data_adj <- lapply(unique(data_scale$group), function(g) {
        data_group <- data_scale[data_scale$group == g, , drop = FALSE]
        name_code <- as.numeric(factor(data_group$name))
        thickness <- line_thickness / max(name_code)
        name_order <- if (is.factor(data_group$name)) {
            as.integer(data_group$name)
        } else {
            match(data_group$name, sort(unique(data_group$name)))
        }
        # factor() re-levels to the names present in each (position, y) group
        thick_lev <- stats::ave(name_order, data_group$position, data_group$y,
                                FUN = function(v) match(v, sort(unique(v)))) - 1
        y_adj <- data_group$y - 0.4 + line_high +
            thickness * thick_lev + line_thickness * (g - 1)
        pos_rank <- match(data_group$position, unique(data_group$position))
        y_rank <- stats::ave(data_group$y, data_group$position,
                             FUN = function(v) match(v, unique(v)))
        o <- order(pos_rank, y_rank)
        dd_adj <- data_group[o, , drop = FALSE]
        dd_adj$y_adj <- y_adj[o]
        dd_adj$bundle_color <- bundle_color[[g]]
        dd_adj
    })
    do.call(rbind, data_adj)
}

##' @importFrom ggplot2 element_line
theme_bundles <- function(df, lev_molecule){
    break_y <- factor(lev_molecule, levels = lev_molecule) %>% as.numeric
    minor_y <- c(break_y + 0.5, break_y - 0.5) %>% unique
    break_x <- max(df$position) %>% seq_len
    minor_x <- c(break_x + 0.5, break_x - 0.5) %>% unique

    list(
        ylab(NULL),
        xlab("Position number"),
        scale_x_continuous(breaks = break_x, 
                           labels = break_x, 
                           minor_breaks = minor_x),
        scale_y_continuous(breaks = break_y, 
                           labels = lev_molecule, 
                           minor_breaks = minor_y),
        theme(panel.grid.minor.y = element_line(color = "#e8e0e0", linewidth = 0.4),
              axis.line.x = element_line(color = "gray60", linewidth = 0.8),
              panel.grid.major = element_blank(),
              axis.ticks.y = element_blank(),
              panel.background = element_blank())
  )
}





