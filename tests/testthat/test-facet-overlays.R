library(ggplot2)

review_rna <- c(let7a = "UGAGGUAGUAGGUUGUAUAGUU",
                let7b = "UGAGGUAGUAGGUUGUGUGGUU")

expect_blocks <- function(p, origin, field, n) {
    b <- ggplot_build(p)
    ranges <- lapply(b$layout$panel_params, function(pp) pp$x.range)
    expect_equal(vapply(ranges, diff, numeric(1)), rep(field, n))
    expect_equal(vapply(ranges, min, numeric(1)),
                 origin - 0.5 + (seq_len(n) - 1) * field)
    expect_true(isTRUE(ggplotGrob(p)$respect))
    b
}

test_that("seed stars and boxes split at tile edges in either order", {
    p <- ggmsa(review_rna, start = 2, font = NULL, color = "Chemistry_NT")
    for (star in c(TRUE, FALSE)) {
        seed <- geom_seed("GAGGUAG", star = star)
        original <- p + seed
        for (q in list(original + facet_msa(4), p + facet_msa(4) + seed)) {
            expect_blocks(q, 2, 4, 6)
            d <- Filter(function(l) inherits(l$geom, if (star) "Geomasterisk" else "GeomPolygon"),
                        q$layers)[[1]]$data
            if (star) {
                expect_equal(d$star_x, 2:8)
                expect_equal(d$facet, c(rep(0, 4), rep(1, 3)))
            } else {
                expect_equal(d$x, c(1.5, 1.5, 5.5, 5.5, 5.5, 5.5, 8.5, 8.5))
                expect_equal(d$facet, rep(0:1, each = 4))
            }
        }
        expect_false("facet" %in% names(original$layers[[2]]$data))
    }
})

test_that("GC summaries are only drawn in the last block", {
    p <- ggmsa(review_rna, font = NULL, color = "Chemistry_NT")
    for (q in list(p + geom_GC() + facet_msa(11), p + facet_msa(11) + geom_GC())) {
        b <- expect_blocks(q, 1, 11, 2)
        points <- Filter(function(d) "size" %in% names(d), b$data)[[1]]
        expect_equal(as.integer(points$PANEL), c(2L, 2L))
    }
    gc <- (p + facet_msa(12) + geom_GC())$layers[[3]]$data
    expect_equal(gc$gc_x, c(24, 24))
    expect_equal(gc$fre, c(8, 10) / 22)
    expect_blocks(p + facet_msa(11) + geom_seed("GAGGUAG", TRUE), 1, 11, 2)
})

test_that("helix segments meet at the shared boundary in both layer orders", {
    p <- ggmsa(review_rna, font = NULL, color = "Chemistry_NT")
    pair <- data.frame(i = 2L, j = 20L, length = 1L, value = 1)
    helix <- geom_helix(R4RNA::as.helix(pair))
    for (q in list(p + helix + facet_msa(11), p + facet_msa(11) + helix)) {
        b <- expect_blocks(q, 1, 11, 2)
        arc <- Filter(function(d) "index" %in% names(d), b$data)[[1]]
        parts <- split(arc, arc$PANEL)
        expect_equal(range(parts[[1]]$x), c(2, 11.5))
        expect_equal(range(parts[[2]]$x), c(11.5, 20))
        expect_equal(tail(parts[[1]]$y, 1), parts[[2]]$y[1])
    }
})

test_that("a patchwork-wide coordinate replacement survives faceting", {
    p <- ggmsa(review_rna, font = NULL, color = "Chemistry_NT")
    stack <- p + geom_msaBar()
    for (q in list((stack & coord_cartesian()) + facet_msa(11),
                   p + coord_cartesian() + geom_msaBar() + facet_msa(11),
                   (stack + facet_msa(11)) & coord_cartesian(),
                   (p + facet_msa(11) + geom_msaBar()) & coord_cartesian())) {
        expect_true(q[[1]]$coordinates$is_free())
        expect_false(isTRUE(ggplotGrob(q[[1]])$respect))
    }
    expect_false((stack + facet_msa(11))[[1]]$coordinates$is_free())
})

test_that("whole fields retain integer ticks on gapped DNA windows", {
    p <- ggmsa(c(a = "ACG-N", b = "ATGCR"), color = "Chemistry_NT")
    expect_error(p + facet_msa(2.5), "whole number")
    expect_error(facet_msa(2.5), "whole number")
    for (field in c(1, 2, 3L, 7)) {
        b <- expect_blocks(p + facet_msa(field), 1, field, ceiling(5 / field))
        ticks <- unlist(lapply(b$layout$panel_params, function(pp) pp$x$breaks))
        expect_true(all(ticks == floor(ticks), na.rm = TRUE))
    }
})

test_that("stop codons retain tiles and source cells without drawing outlines", {
    for (seqs in list(c(a = "M*", b = "AX"), c(a = "**", b = "**"))) {
        p <- ggmsa(seqs)
        b <- expect_blocks(p + facet_msa(1), 1, 1, 2)
        expect_equal(nrow(b$data[[1]]), 4L)
        expect_equal(msa2tidy(p$ggmsa_data)$character, tidy_msa(seqs)$character)
        expect_false("*" %in% p$layers[[2]]$data$character)
        expect_equal(nrow(p$layers[[1]]$data), nrow(ggmsa(seqs, font = NULL)$layers[[1]]$data))
    }
})

test_that("upper and lower arcs preserve radius across multiple panels", {
    p <- ggmsa(review_rna, font = NULL, color = "Chemistry_NT")
    pair <- data.frame(x0 = 11, r = 9, col = "black")
    layers <- layer_helix(list(known = pair, predicted = pair), seq_numbers = 2)
    b <- expect_blocks(p + layers + facet_msa(6), 1, 6, 4)
    for (i in 2:3) {
        arc <- b$data[[i]]
        centre <- if (i == 2) 0 else 2.5
        expect_equal((arc$x - 11)^2 + (arc$y - centre)^2, rep(81, nrow(arc)))
        expect_equal(as.numeric(unique(arc$PANEL)), 1:4)
        expect_equal(range(arc$x), c(2, 20))
    }
})

test_that("a seed outside the displayed slice adds no phantom panel", {
    p <- ggmsa(review_rna, start = 10, font = NULL, color = "Chemistry_NT")
    for (star in c(TRUE, FALSE)) {
        q <- p + facet_msa(5) + geom_seed("GAGGUAG", star)
        expect_blocks(q, 10, 5, 3)
        expect_length(q$layers, length(p$layers) + 1L)
    }
})
