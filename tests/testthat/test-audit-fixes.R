library(ggmsa)
library(ggplot2)

msa_file <- system.file("extdata", "sample.fasta", package = "ggmsa")

test_that("tidy_msa validates input length and range", {
    expect_error(tidy_msa(c(a = "ACGT", b = "ACG")), "same length")
    expect_error(tidy_msa(character(0)), "No sequences")
    expect_error(tidy_msa(msa_file, 400, 100), "less than or equal")
})

test_that("geom_msa rejects unknown fonts", {
    expect_error(ggmsa(msa_file, 300, 320, font = "Foo"), "Unknown font")
})

test_that("Clustal legend labels list characters, not vector syntax", {
    skip_if_not(exists("get_guide_data", where = asNamespace("ggplot2")))
    p <- ggmsa(msa_file, 300, 320, color = "Clustal",
               font = NULL, show.legend = TRUE)
    gd <- get_guide_data(p, "fill")
    expect_false(any(grepl("c\\(", gd$.label)))
})

test_that("by_conservation aligns colors by position and works with consensus", {
    s <- Biostrings::DNAStringSet(c(a = "AAAA", b = "AACC"))
    names(s) <- c("a", "b")
    m <- ggmsa:::msa_data(tidy_msa(s), font = NULL,
                          color = "Chemistry_NT", by_conservation = TRUE)
    ca <- m$color[m$name == "a"]
    cb <- m$color[m$name == "b"]
    expect_identical(unname(ca[1]), unname(ca[2]))
    expect_identical(unname(cb[1]), unname(ca[1]))
    expect_false(identical(unname(ca[3]), unname(ca[1])))

    p <- ggmsa(msa_file, 300, 320,
               consensus_views = TRUE, by_conservation = TRUE)
    expect_no_error(ggplot_build(p))
})

test_that("seqdiff rejects sequences that are not two equal-length rows", {
    f <- tempfile(fileext = ".fa")
    Biostrings::writeXStringSet(
        Biostrings::DNAStringSet(c(a = "ACGT", b = "ACG")), f)
    expect_error(seqdiff(f), "equal length")
    Biostrings::writeXStringSet(Biostrings::DNAStringSet(c(a = "ACGT")), f)
    expect_error(seqdiff(f), "2 aligned sequences")
})

test_that("helix colors follow length/value rather than row order", {
    h <- data.frame(i = c(1, 2, 3), j = c(11, 22, 33),
                    length = c(2, 5, 10), value = c(1, 100, 1000))
    a <- ggmsa:::colorBy_length(h)
    b <- ggmsa:::colorBy_length(h[c(3, 1, 2), ])
    expect_gt(length(unique(a$col)), 1L)
    expect_identical(unname(a$col[c(3, 1, 2)]), unname(b$col))

    av <- ggmsa:::colorBy_value(h)
    bv <- ggmsa:::colorBy_value(h[c(3, 1, 2), ])
    expect_gt(length(unique(av$col)), 1L)
    expect_identical(unname(av$col[c(3, 1, 2)]), unname(bv$col))
})

test_that("geom_seed does not pass the star scale through global options", {
    old <- options(char_scale_2 = NULL)
    on.exit(options(old), add = TRUE)
    f2 <- system.file("extdata", "seedSample.fa", package = "ggmsa")
    p1 <- ggmsa(f2, font = "DroidSansMono", color = "Chemistry_NT") +
        geom_seed(seed = "GAGGUAG", star = TRUE)
    p2 <- ggmsa(msa_file, 300, 320, font = "DroidSansMono") +
        geom_seed(seed = "GAGGUAG", star = TRUE)
    expect_null(getOption("char_scale_2"))
    expect_no_error(ggplotGrob(p1))
    expect_no_error(ggplotGrob(p2))
})

test_that("dms and facet_msa report precondition errors clearly", {
    expect_error(
        ggplot_build(ggplot() + geom_msa(tidy_msa(msa_file, 300, 310), dms = TRUE)),
        "bind_avg")
    expect_error(ggmsa(msa_file, 300, 320) + facet_msa(field = 0), "field")
})

test_that("ggmsa layers need a ggmsa plot", {
    expect_error(ggplot() + geom_GC(), "No alignment data found")
})

test_that("tidy_color with ref compares each position against the reference", {
    y <- tidy_msa(c(a = "ACGT", b = "AAGT", c = "ACGT"))
    y <- ggmsa:::color_scheme(y, "Chemistry_NT")
    cons <- ggmsa:::get_consensus(y, ref = "a")
    tc <- ggmsa:::tidy_color(y, cons, disagreement = TRUE, ref = "a")
    expect_false("a" %in% as.character(tc$name))
    b2 <- tc[tc$name == "b" & tc$position == 2, "color"]
    c2 <- tc[tc$name == "c" & tc$position == 2, "color"]
    expect_false(is.na(b2))
    expect_true(is.na(c2))
    expect_true(all(is.na(tc$color[tc$position == 1])))
})

test_that("msa_data() adapts tree label data before the font = NULL return", {
    d <- data.frame(label = c("a", "a", "b", "b"), y = c(1, 1, 2, 2),
                    position = c(1, 2, 1, 2), character = c("A", "C", "A", "C"),
                    stringsAsFactors = FALSE)
    m <- msa_data(d, font = NULL, color = "Chemistry_NT")
    expect_true("name" %in% names(m))
    expect_true(is.factor(m$name))
    expect_identical(levels(m$name), c("a", "b"))
    expect_identical(as.numeric(m$name), c(1, 1, 2, 2))
})
