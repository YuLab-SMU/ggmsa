test_that("ancestral sequence functions work with current ggtree", {
    skip_if_not_installed("ape")
    skip_if_not_installed("ggtree")
    tree <- ape::read.tree(text = "(((t1:1,t2:1)n1:1,t3:1)n2:1,t4:1);")
    p <- ggtree::ggtree(tree)
    seqs <- c(t1 = "ACGTAC", t2 = "ACGTAT", t3 = "ACGTAG", t4 = "ACGTAA")
    p$data$mol_seq <- NA_character_
    p$data$mol_seq[p$data$isTip] <-
        seqs[match(p$data$label[p$data$isTip], names(seqs))]
    p$data$mol_seq[p$data$node == 5] <- "ACGTAA"

    adjusted <- adjust_ally(p, node = "all", seq_colname = "mol_seq")
    extracted <- extract_seq(adjusted, seq_colname = "mol_seq")
    expect_equal(nrow(extracted), 5 * 6)

    obj <- treeMSA_plot(p, NULL, ancestral_node = "all",
                        seq_colname = "mol_seq", font = NULL)
    expect_s3_class(ggplot2::ggplot_build(obj), "ggplot_built")

    adjusted_sub <- adjust_ally(p, node = 5, sub = TRUE, seq_colname = "mol_seq")
    expect_true("y" %in% names(adjusted_sub$data))
})

test_that("merge_seq()/reset_pos() helpers work on tidy alignments", {
    prev <- tidy_msa(c(a = "ACGT", b = "ACGT"))
    sub <- tidy_msa(c(c = "TTTT", d = "TTTT"))
    merged <- suppressWarnings(merge_seq(prev, gap = 3, subsequent_seq = sub))
    reset <- reset_pos(merged)
    expect_true(is.numeric(reset$position))
    expect_true(all(c("pos_previous", "position") %in% names(reset)))
    expect_equal(sort(unique(reset$position)), 1:11)

    inter <- data.frame(Res.no.1 = 1, Res.no..2 = 1)
    hdata <- tidy_hdata(gap = 3, inter = inter,
                        previous_seq = prev, subsequent_seq = sub)
    simplified <- simplify_hdata(hdata, reset)
    expect_equal(simplified$i[1], 1)
    expect_equal(simplified$j[1], 8)
})

test_that("msa_source_data() retrieves alignment data from ggmsa plots", {
    msa <- system.file("extdata", "sample.fasta", package = "ggmsa")
    p <- ggmsa(msa, start = 1, end = 10, font = NULL)
    d <- msa_source_data(p)
    expect_true(is.data.frame(d))
    expect_true(all(c("name", "position", "character") %in% names(d)))

    pb <- p + geom_msaBar()
    expect_equal(nrow(msa_source_data(pb)), nrow(d))
})
