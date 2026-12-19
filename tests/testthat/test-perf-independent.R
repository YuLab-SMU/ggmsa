library(ggmsa)
library(ggplot2)

## Byte-for-byte equivalence guards for the vectorized hot paths.
## The reference functions below are the original implementations, kept here
## so the assertions are self-contained (no /tmp fixture required).
simplot_data_ref <- function(file, query, window = 200, step = 20,
                             group = FALSE, id, sep) {
    aln <- Biostrings::readDNAStringSet(file)
    nn <- names(aln)
    if (group) {
        g <- vapply(strsplit(nn, sep), function(x) x[id], character(1))
    }
    idx <- which(nn != query)
    w <- Biostrings::width(aln[query])
    start <- seq(1, w, by = step)
    end <- start + window - 1
    start <- start[end <= w]
    end <- end[end <= w]
    res <- do.call(rbind, lapply(idx, function(i) {
        x <- toCharacter(aln[i]) == toCharacter(aln[query])
        pos <- round((start + end)/2)
        sim <- vapply(seq_along(start), function(j) {
            mean(x[start[j]:end[j]])
        }, numeric(1))
        y <- data.frame(sequence = nn[i], position = pos, similarity = sim)
        if (group) y$group <- g[i]
        y
    }))
    if (group) {
        res <- stats::aggregate(similarity ~ position + group, data = res,
                                FUN = function(x) c(msim = mean(x), sd = sd(x)))
        res$msim <- res$similarity[, "msim"]
        res$sd <- res$similarity[, "sd"]
        res$similarity <- NULL
    }
    res
}

adjustMSA_ref <- function(df_msa, lev_molecule, line_width, line_thickness,
                          bundle_color, line_high) {
    data_scale <- do.call(rbind, lapply(seq_len(nrow(df_msa)), function(i) {
        d <- df_msa[i, ]
        d[2, ] <- d[1, ]
        d[1, "position_adj"] <- d[1, "position"] - line_width
        d[2, "position_adj"] <- d[2, "position"] + line_width
        d
    }))
    data_scale$y <- as.numeric(factor(data_scale$character, levels = lev_molecule))
    do.call(rbind, lapply(unique(data_scale$group), function(g) {
        data_group <- data_scale[data_scale$group == g, ]
        thickness <- line_thickness / max(as.numeric(factor(data_group$name)))
        dd_adj <- do.call(rbind, lapply(unique(data_group$position), function(i) {
            df_pos <- data_group[data_group$position == i, ]
            do.call(rbind, lapply(unique(df_pos$y), function(j) {
                df_y <- df_pos[df_pos$y == j, ]
                thick_lev <- as.numeric(factor(df_y$name)) - 1
                df_y$y_adj <- df_y$y - 0.4 + line_high +
                    thickness * thick_lev + line_thickness * (g - 1)
                df_y
            }))
        }))
        dd_adj$bundle_color <- bundle_color[[g]]
        dd_adj
    }))
}

expect_data_identical <- function(got, ref, info = "") {
    got <- as.data.frame(got)
    ref <- as.data.frame(ref)
    expect_identical(names(got), names(ref), info = info)
    expect_identical(rownames(got), rownames(ref), info = info)
    for (cn in names(ref)) {
        g <- got[[cn]]; r <- ref[[cn]]
        if (is.factor(g)) g <- as.character(g)
        if (is.factor(r)) r <- as.character(r)
        expect_identical(g, r, info = paste(info, "column", cn))
    }
}

sim_file <- system.file("extdata/GVariation/sample_alignment.fa", package = "ggmsa")
lev_molecule <- c("-", "A", "V", "L", "I", "P", "F", "W", "M", "G", "S", "T",
                  "C", "Y", "N", "Q", "D", "E", "K", "R", "H")

make_adjust_input <- function() {
    aln <- c(g1_a = "ACGTACGTAC", g1_b = "ACGTATGTAC",
             g2_a = "ACGTACGTAC", g2_b = "ACGTACCTAC")
    d <- tidy_msa(aln)
    d$group <- ifelse(grepl("^g1", as.character(d$name)), 1L, 2L)
    d
}

test_that("simplot() $data matches the original implementation", {
    expect_data_identical(
        simplot(sim_file, "CF_YL21")$data,
        simplot_data_ref(sim_file, "CF_YL21")
    )
})

test_that("simplot(group = TRUE) $data matches the original implementation", {
    expect_data_identical(
        simplot(sim_file, "CF_YL21", group = TRUE, id = 1, sep = "_")$data,
        simplot_data_ref(sim_file, "CF_YL21", group = TRUE, id = 1, sep = "_")
    )
})

test_that("adjustMSA() matches the original implementation", {
    d <- make_adjust_input()
    expect_data_identical(
        adjustMSA(d, lev_molecule, 0.3, 0.3, c("#2ba0f5", "#424242"), 0),
        adjustMSA_ref(d, lev_molecule, 0.3, 0.3, c("#2ba0f5", "#424242"), 0)
    )
})

test_that("adjustMSA() keeps per-(position, y) name coding on varied alignments", {
    set.seed(7)
    ns <- 6L; np <- 8L
    chars <- sample(lev_molecule[-1], ns * np, replace = TRUE)
    seqs <- sapply(seq_len(ns), function(s) {
        paste(chars[((s - 1) * np + 1):(s * np)], collapse = "")
    })
    names(seqs) <- paste0("s", seq_len(ns))
    d <- tidy_msa(seqs)
    seqidx <- match(as.character(d$name), names(seqs))
    d$group <- as.integer((seqidx - 1) %% 2 + 1)
    expect_data_identical(
        adjustMSA(d, lev_molecule, 0.3, 0.3, c("#2ba0f5", "#424242"), 0),
        adjustMSA_ref(d, lev_molecule, 0.3, 0.3, c("#2ba0f5", "#424242"), 0)
    )
})

test_that("hot-path outputs match the recorded golden RDS when available", {
    golden_path <- "/tmp/ggmsa-perf2-golden.rds"
    skip_if_not(file.exists(golden_path), "golden RDS not present")
    gold <- readRDS(golden_path)
    expect_data_identical(
        simplot(sim_file, "CF_YL21")$data, gold$simplot_data, "simplot_data"
    )
    expect_data_identical(
        simplot(sim_file, "CF_YL21", group = TRUE, id = 1, sep = "_")$data,
        gold$simplot_group_data, "simplot_group_data"
    )
    d <- make_adjust_input()
    expect_data_identical(
        adjustMSA(d, lev_molecule, 0.3, 0.3, c("#2ba0f5", "#424242"), 0),
        gold$adjust, "adjust"
    )
})

test_that("adjustMSA() drops out-of-alphabet cells so ggSeqBundle renders", {
    akl <- system.file("extdata", "Gram-negative_AKL.fasta", package = "ggmsa")
    dd <- tidy_msa(akl)
    dd$name <- as.character(dd$name)
    dd$group <- 1L
    out <- adjustMSA(dd, lev_molecule, 0.3, 0.3, c("#2ba0f5", "#424242"), 0)
    expect_false(anyNA(out$y))
    expect_false(anyNA(out$y_adj))

    ## a spline group containing NA control points makes geom_xspline fail at draw time
    g <- ggSeqBundle(akl)
    grDevices::pdf(tempfile(fileext = ".pdf"))
    expect_error(print(g), NA)
    grDevices::dev.off()
})
