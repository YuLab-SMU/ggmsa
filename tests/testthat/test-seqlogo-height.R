test_that("seqlogo_data() honours an explicit height", {
    msa <- system.file("extdata", "sample.fasta", package = "ggmsa")
    d <- tidy_msa(msa, 1, 10)

    s4 <- seqlogo_data(d, adaptive = FALSE, top = FALSE, height = 4)
    s8 <- seqlogo_data(d, adaptive = FALSE, top = FALSE, height = 8)
    expect_equal(max(s4$logo_y), 4)
    expect_equal(max(s8$logo_y), 8)

    default4 <- seqlogo_data(d, adaptive = FALSE, top = FALSE)
    adaptive <- seqlogo_data(d, adaptive = TRUE, top = FALSE)
    expect_equal(max(default4$logo_y), 4)
    expect_equal(max(adaptive$logo_y), length(unique(d$name)) / 6)
})

test_that("height is passed through the public seqlogo layers", {
    msa <- system.file("extdata", "sample.fasta", package = "ggmsa")

    p <- ggmsa(msa, 1, 10, font = NULL) +
        geom_seqlogo(adaptive = FALSE, top = FALSE, height = 6)
    built <- ggplot2::ggplot_build(p)
    logo_layer <- which(vapply(built$data, nrow, integer(1)) > 100)[1]
    expect_equal(max(built$data[[logo_layer]]$y), 6)

    s <- seqlogo(msa, 1, 10, adaptive = FALSE, top = FALSE, height = 6)
    s_built <- ggplot2::ggplot_build(s)
    expect_equal(max(s_built$data[[1]]$y), 6)
})

test_that("seqlogo height must be a single positive number", {
    msa <- system.file("extdata", "sample.fasta", package = "ggmsa")
    expect_error(seqlogo(msa, 1, 10, height = 0),
                 "`height` must be a single positive number")
    expect_error(seqlogo(msa, 1, 10, height = c(4, 5)),
                 "`height` must be a single positive number")
    expect_error(seqlogo(msa, 1, 10, height = "6"),
                 "`height` must be a single positive number")
    expect_error(seqlogo(msa, 1, 10, height = NA_real_),
                 "`height` must be a single positive number")
})
