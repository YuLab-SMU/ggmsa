test_that("font colour is chosen by contrast against the background", {
    expect_equal(
        .font_color_for_background(c("#000000", "#FFFFFF", "#FF5005",
                                     "#003380", NA_character_, "")),
        c("#FFFFFF", "#000000", "#000000", "#FFFFFF", "#333333", "#333333")
    )
    expect_equal(.relative_luminance("#000000"), 0)
    expect_equal(.relative_luminance("#FFFFFF"), 1, tolerance = 1e-6)
})

test_that("msa_data() adds contrast-aware font_color for glyph plots", {
    msa <- system.file("extdata", "sample.fasta", package = "ggmsa")
    d <- msa_data(tidy_msa(msa, 300, 330), font = "DroidSansMono",
                  color = "LETTER")
    expect_true("font_color" %in% names(d))
    expect_true(all(d$font_color %in% c("#000000", "#FFFFFF")))

    d2 <- msa_data(tidy_msa(msa, 300, 330), color = "LETTER", font = NULL)
    expect_false("font_color" %in% names(d2))
})

test_that("glyph layer uses computed font_color", {
    msa <- system.file("extdata", "sample.fasta", package = "ggmsa")
    p <- ggmsa(msa, 300, 330, color = "LETTER", font = "DroidSansMono")
    built <- ggplot2::ggplot_build(p)
    glyph <- built$data[[2]]
    expect_setequal(unique(as.character(glyph$fill)),
                    c("#000000", "#FFFFFF"))
})

test_that("consensus view keeps faded matching residues", {
    msa <- system.file("extdata", "sample.fasta", package = "ggmsa")
    d <- msa_data(tidy_msa(msa, 300, 330), font = "DroidSansMono",
                  color = "LETTER", consensus_views = TRUE,
                  disagreement = TRUE, use_dot = FALSE)
    expect_true("#aaacaf" %in% unique(d$font_color))
})
