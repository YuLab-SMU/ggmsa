library(ggmsa)

## Pre-optimisation algorithm, kept verbatim as the reference contract.
ref_color_visibility <- function(y) {
    y_seq <- y[as.character(y$name) != "Consensus", , drop = FALSE]
    if (nrow(y_seq) == 0) return(y)
    conser_data <- bar_data(y_seq)
    n_seq <- length(unique(y_seq$name))
    conser_data$visibility <- round(conser_data$Freq / n_seq, 2) * 100
    vis <- conser_data$visibility[match(as.character(y$position),
                                        as.character(conser_data$position))]
    for (i in seq_len(nrow(y))) {
        if (is.na(y$color[i]) || is.na(vis[i])) next
        color_ramp <- colorRampPalette(colors = c(y$color[i], "#ffffff"))
        idx <- max(1L, min(100L, as.integer(round(vis[i]))))
        y$color[i] <- rev(color_ramp(100))[idx]
    }
    y
}

norm_df <- function(d) {
    d <- as.data.frame(d, stringsAsFactors = FALSE)
    for (nm in names(d)) if (is.factor(d[[nm]])) d[[nm]] <- as.character(d[[nm]])
    d
}

norm_df_no_font <- function(d) {
    d$font_color <- NULL
    norm_df(d)
}

msa_file <- system.file("extdata", "sample.fasta", package = "ggmsa")

test_that("color_visibility matches the original per-row algorithm", {
    y <- color_scheme(tidy_msa(msa_file, 300, 330), "Chemistry_AA")
    expect_identical(norm_df(color_visibility(y)), norm_df(ref_color_visibility(y)))

    set.seed(11)
    aln <- setNames(
        replicate(6, paste(sample(c("A", "C", "G", "T", "-"), 120, TRUE),
                           collapse = ""), simplify = TRUE),
        paste0("seq", seq_len(6))
    )
    y2 <- color_scheme(tidy_msa(aln), "Chemistry_NT")
    expect_identical(norm_df(color_visibility(y2)), norm_df(ref_color_visibility(y2)))
})

test_that("color_visibility keeps NA colors and skips Consensus rows", {
    aln <- c(a = "ACGT-", b = "ACGTG", c = "ACCTA")
    yy <- tidy_msa(aln)
    yy$color <- rep(c("#ff0000", "#00ff00", NA_character_), length.out = nrow(yy))
    cons <- yy[1, ]
    cons$name <- "Consensus"
    cons$color <- NA_character_
    yy2 <- rbind(yy, cons)

    out <- color_visibility(yy2)
    expect_identical(norm_df(out), norm_df(ref_color_visibility(yy2)))
    na_rows <- is.na(yy2$color)
    expect_identical(out$color[na_rows], rep(NA_character_, sum(na_rows)))
})

test_that("by_conservation output is identical to the stored golden", {
    gp <- "/tmp/ggmsa-perf2-golden.rds"
    skip_if_not(file.exists(gp), "golden RDS not present")
    g <- readRDS(gp)
    y <- tidy_msa(msa_file, 300, 330)
    m1 <- msa_data(y, font = "helvetical", color = "Chemistry_AA",
                   by_conservation = TRUE)
    m2 <- msa_data(y, font = "helvetical", color = "Chemistry_AA",
                   consensus_views = TRUE, by_conservation = TRUE)
    expect_identical(norm_df_no_font(m1), norm_df_no_font(g$m_bycons))
    expect_identical(norm_df_no_font(m2), norm_df_no_font(g$m_cons_bycons))
})

test_that("color ramps are built once per colour, not once per row", {
    y <- color_scheme(tidy_msa(msa_file, 300, 330), "Chemistry_AA")
    imp <- parent.env(asNamespace("ggmsa"))
    if (bindingIsLocked("colorRampPalette", imp)) {
        skip("cannot replace colorRampPalette in a locked namespace")
    }
    orig <- get("colorRampPalette", envir = imp)
    n <- 0L
    counting <- function(...) {
        n <<- n + 1L
        orig(...)
    }
    assign("colorRampPalette", counting, envir = imp)
    tryCatch(
        invisible(color_visibility(y)),
        finally = assign("colorRampPalette", orig, envir = imp)
    )
    expect_lte(n, length(unique(as.character(y$color))))
    expect_lt(n, nrow(y))
})
