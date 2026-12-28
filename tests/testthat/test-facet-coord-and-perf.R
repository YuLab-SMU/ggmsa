library(ggplot2)
library(ggmsa)

f_prot <- system.file("extdata", "sample.fasta", package = "ggmsa")
f_nt   <- system.file("extdata", "seedSample.fa", package = "ggmsa")

panel_x_ranges <- function(p) {
    b <- suppressWarnings(ggplot_build(p))
    lapply(b$layout$panel_params, function(pp) pp$x.range)
}

panel_y_ranges <- function(p) {
    b <- suppressWarnings(ggplot_build(p))
    lapply(b$layout$panel_params, function(pp) pp$y.range)
}

panel_null_heights <- function(gt) {
    p_idx <- grep("^panel-", gt$layout$name)
    p_rows <- sort(unique(gt$layout$t[p_idx]))
    as.numeric(gt$heights[p_rows])
}

test_that("facet_msa partitions start > 1 alignments into exact field-sized blocks (#72)", {
    p <- ggmsa(f_prot, start = 13, end = 304, font = NULL, color = "Chemistry_AA") +
        facet_msa(field = 100)

    md <- ggmsa:::tile_granularity(p$ggmsa_data)
    n_seq <- length(unique(md$name))
    cols_per_facet <- as.integer(table(md$facet)) / n_seq

    ## 292 columns (13..304) split by 100 -> 100 (13..112), 100 (113..212), 92 (213..304)
    expect_equal(cols_per_facet, c(100, 100, 92))
    expect_equal(range(md$position[md$facet == 0]), c(13, 112))
    expect_equal(range(md$position[md$facet == 1]), c(113, 212))
    expect_equal(range(md$position[md$facet == 2]), c(213, 304))

    xr <- panel_x_ranges(p)
    expect_equal(xr[[1]], c(12.5, 112.5))
    expect_equal(xr[[2]], c(112.5, 212.5))
    expect_equal(xr[[3]], c(212.5, 312.5))
    expect_equal(vapply(xr, diff, numeric(1)), c(100, 100, 100))

    gt <- suppressWarnings(ggplotGrob(p))
    expect_true(isTRUE(gt$respect))
    yr <- panel_y_ranges(p)
    expected_aspect <- diff(yr[[1]]) / 100
    expect_equal(panel_null_heights(gt), rep(expected_aspect, 3), tolerance = 1e-12)
})

test_that("exact-multiple ranges do not leak a +0.5 column boundary on the last facet (#72)", {
    p <- ggmsa(f_prot, start = 1, end = 120, font = NULL, color = "Chemistry_AA") +
        facet_msa(field = 60)

    xr <- panel_x_ranges(p)
    expect_length(xr, 2)
    expect_equal(xr[[1]], c(0.5, 60.5))
    expect_equal(xr[[2]], c(60.5, 120.5))
    expect_equal(vapply(xr, diff, numeric(1)), c(60, 60))
})

test_that("coord_fixed() composes identically before and after facet_msa() (#72)", {
    p_default <- ggmsa(f_prot, start = 13, end = 212, font = NULL) +
        facet_msa(100)
    p_after <- ggmsa(f_prot, start = 13, end = 212, font = NULL) +
        facet_msa(100) + coord_fixed()
    p_r_before <- ggmsa(f_prot, start = 1, end = 120, font = NULL) +
        coord_fixed(ratio = 1.8) + facet_msa(60)
    p_r_after <- ggmsa(f_prot, start = 1, end = 120, font = NULL) +
        facet_msa(60) + coord_fixed(ratio = 1.8)

    gt_def <- suppressWarnings(ggplotGrob(p_default))
    gt_aft <- suppressWarnings(ggplotGrob(p_after))
    expect_true(isTRUE(gt_def$respect))
    expect_true(isTRUE(gt_aft$respect))
    expect_equal(panel_null_heights(gt_def), panel_null_heights(gt_aft), tolerance = 1e-12)

    gt_rb <- suppressWarnings(ggplotGrob(p_r_before))
    gt_ra <- suppressWarnings(ggplotGrob(p_r_after))
    expect_true(isTRUE(gt_rb$respect))
    expect_true(isTRUE(gt_ra$respect))
    yr <- panel_y_ranges(p_r_before)
    expect_equal(panel_null_heights(gt_rb), rep(diff(yr[[1]]) / 60 * 1.8, 2), tolerance = 1e-12)
    expect_equal(panel_null_heights(gt_rb), panel_null_heights(gt_ra), tolerance = 1e-12)

    ## Opt-out via coord_cartesian() unlocks panel aspect ratio
    p_free <- ggmsa(f_prot, start = 1, end = 120, font = NULL) +
        facet_msa(60) + coord_cartesian()
    gt_free <- suppressWarnings(ggplotGrob(p_free))
    expect_false(isTRUE(gt_free$respect))

    ## Explicit theme(aspect.ratio = ...) takes precedence over coord_fixed()
    p_thm <- ggmsa(f_prot, start = 1, end = 120, font = NULL) +
        facet_msa(60) + theme(aspect.ratio = 0.25)
    gt_thm <- suppressWarnings(ggplotGrob(p_thm))
    expect_true(isTRUE(gt_thm$respect))
    expect_equal(panel_null_heights(gt_thm), c(0.25, 0.25), tolerance = 1e-12)
})

test_that("physical residue tiles are exact 1:1 squares when rendered with geom_msaBar (#72)", {
    p <- ggmsa(f_prot, start = 13, end = 304, char_width = 0.5,
               font = "DroidSansMono", color = "Chemistry_AA", border = NA) +
        facet_msa(100) + coord_fixed() + geom_msaBar()

    ## Bar panel hides raw 0/1/2 strip labels
    expect_s3_class(p[[2]]$theme$strip.text, "element_blank")

    ## Measure actual physical viewport sizes in mm on a PDF graphics device
    tf <- tempfile(fileext = ".pdf")
    grDevices::pdf(tf, width = 10, height = 6)
    on.exit({
        grDevices::dev.off()
        unlink(tf)
    }, add = TRUE)

    grid::grid.newpage()
    gt_pw <- suppressWarnings(patchwork::patchworkGrob(p))
    grid::grid.draw(gt_pw)
    grid::grid.force()

    vp <- grid::grid.ls(viewports = TRUE, grobs = FALSE, print = FALSE)
    ## First 3 panel-1-* viewports belong to the alignment subplot
    idx <- head(which(grepl("^panel-1-[123]\\.", vp$name)), 3)
    expect_length(idx, 3)

    b <- suppressWarnings(ggplot_build(p[[1]]))
    x_span <- diff(b$layout$panel_params[[1]]$x.range)
    y_span <- diff(b$layout$panel_params[[1]]$y.range)

    ratios <- vapply(idx, function(k) {
        grid::downViewport(grid::vpPath(sub("^ROOT::", "", vp$vpPath[k]), vp$name[k]))
        w_mm <- grid::convertWidth(grid::unit(1, "npc"), "mm", valueOnly = TRUE)
        h_mm <- grid::convertHeight(grid::unit(1, "npc"), "mm", valueOnly = TRUE)
        grid::upViewport(0)
        (h_mm / y_span) / (w_mm / x_span)
    }, numeric(1))

    expect_equal(ratios, c(1, 1, 1), tolerance = 1e-4)
})

test_that("geom_msaBar + facet_msa + overlay layers compose cleanly in any order", {
    p1 <- ggmsa(f_prot, start = 161, end = 250, font = NULL) +
        geom_msaBar() + facet_msa(45) + geom_seqlogo()
    p2 <- ggmsa(f_prot, start = 161, end = 250, font = NULL) +
        geom_msaBar() + geom_seqlogo() + facet_msa(45)
    p3 <- ggmsa(f_prot, start = 161, end = 250, font = NULL) +
        facet_msa(45) + geom_seqlogo() + geom_msaBar()

    for (p in list(p1, p2, p3)) {
        aln_idx <- ggmsa:::msa_panel(p)
        expect_equal(aln_idx, 1L)
        expect_null(p[[2]]$ggmsa_data)

        gt_aln <- suppressWarnings(ggplotGrob(p[[1]]))
        expect_true(isTRUE(gt_aln$respect))

        ## seqlogo layer is split across both facets (0 and 1), not stuck in facet 0
        logo_ly <- Filter(function(ly) is.data.frame(ly$data) && "logo_x" %in% names(ly$data),
                          p[[1]]$layers)[[1]]
        expect_equal(sort(unique(logo_ly$data$facet)), c(0, 1))
        expect_s3_class(suppressWarnings(patchwork::patchworkGrob(p)), "gtable")
    }

    ## geom_seed and geom_GC also auto-facet when added after facet_msa()
    p_seed <- ggmsa(f_nt, font = NULL, color = "Chemistry_NT") +
        facet_msa(11) + geom_seed(seed = "GAGGUAG", star = TRUE)
    p_gc <- ggmsa(f_nt, font = NULL, color = "Chemistry_NT") +
        facet_msa(11) + geom_GC()
    expect_true(isTRUE(suppressWarnings(ggplotGrob(p_seed))$respect))
    expect_true(isTRUE(suppressWarnings(ggplotGrob(p_gc))$respect))
})

test_that("facet_msa validates field argument strictly", {
    p <- ggmsa(f_nt, font = NULL, color = "Chemistry_NT")
    expect_error(p + facet_msa(0), "positive number")
    expect_error(p + facet_msa(-10), "positive number")
    expect_error(p + facet_msa(NA_real_), "positive number")
    expect_error(p + facet_msa(Inf), "positive number")
    expect_error(p + facet_msa(c(10, 20)), "positive number")
})

test_that("vectorized tidy_msa, msa_data, and tile_granularity preserve exact output", {
    ## 1. tidy_msa sub-window slicing equals full parse followed by range filter
    full_prot <- tidy_msa(f_prot)
    sub_prot <- tidy_msa(f_prot, start = 13, end = 112)
    expected_sub <- full_prot[full_prot$position >= 13 & full_prot$position <= 112, ]
    rownames(expected_sub) <- NULL
    rownames(sub_prot) <- NULL
    expect_equal(sub_prot, expected_sub)

    ## Fractional bounds & Biostrings XStringSet input
    rna_set <- Biostrings::readRNAStringSet(f_nt)
    expect_equal(tidy_msa(rna_set, start = 2.2, end = 11.8),
                 tidy_msa(f_nt, start = 3, end = 11))

    ## 2. Vectorized msa_data polygon geometry & attributes
    td_small <- tidy_msa(f_prot, start = 1, end = 25)
    seq1 <- as.character(unique(td_small$name))[1]
    for (fnt in c("helvetical", "DroidSansMono", "AlleleMono")) {
        md <- ggmsa:::msa_data(td_small, font = fnt, color = "Clustal",
                               by_conservation = TRUE)
        expect_true(all(c("label", "x", "yy", "order", "name", "position",
                          "character", "color", "font_color", "group", "y") %in% names(md)))
        expect_null(names(md$color))
        collapsed <- ggmsa:::tile_granularity(md)
        expect_equal(nrow(collapsed), nrow(td_small))
        ord_c <- order(as.character(collapsed$name), collapsed$position)
        ord_t <- order(as.character(td_small$name), td_small$position)
        expect_equal(as.character(collapsed$character)[ord_c], td_small$character[ord_t])
        expect_equal(collapsed$position[ord_c], td_small$position[ord_t])
    }

    ## Consensus view with dots and without dots + ggtreeExtra new_position scaling
    md_dot <- ggmsa:::msa_data(td_small, font = "helvetical",
                               consensus_views = TRUE, use_dot = TRUE)
    expect_true("." %in% as.character(md_dot$character))
    md_nodot <- ggmsa:::msa_data(td_small, font = "helvetical",
                                 consensus_views = TRUE, use_dot = FALSE, ref = seq1)
    expect_true("#aaacaf" %in% md_nodot$font_color)

    td_tree <- td_small
    td_tree$new_position <- td_tree$position * 0.3 + 5
    md_tree <- ggmsa:::msa_data(td_tree, font = "helvetical")
    expect_equal(nrow(ggmsa:::tile_granularity(md_tree)), nrow(td_tree))

    ## 3. tile_granularity matches duplicated.data.frame on shuffled vertex rows
    set.seed(123)
    md_nt <- ggmsa:::msa_data(tidy_msa(f_nt), font = "DroidSansMono", color = "Chemistry_NT")
    shuf <- md_nt[sample(nrow(md_nt)), ]
    ref_dedup <- shuf[!duplicated(shuf[c("name", "position")]), , drop = FALSE]
    expect_identical(ggmsa:::tile_granularity(shuf), ref_dedup)
    expect_identical(ggmsa:::tile_granularity(shuf[0, , drop = FALSE]), shuf[0, , drop = FALSE])
    expect_identical(ggmsa:::tile_granularity(shuf[1, , drop = FALSE]), shuf[1, , drop = FALSE])

    ## 4. Base ggmsa plot layers & scales are not mutated in place by `+ facet_msa()`
    f_sample <- system.file("extdata/sample.fasta", package = "ggmsa")
    p_base <- ggmsa(f_sample, end = 60, font = NULL, color = "Chemistry_AA")
    p_fac <- p_base + facet_msa(field = 30)
    expect_false("facet" %in% names(p_base$layers[[1]]$data))
    expect_true("facet" %in% names(p_fac$layers[[1]]$data))
})
