## Equivalence tests for the vectorized bar_data / get_consensus / tidy_color.
## The reference implementations below are the pre-optimization code, kept verbatim
## so any semantic drift (column order, row order, tie/gap handling, ref path) fails.

ref_bar_data <- function(tidy) {
    character_position <- unique(tidy$position)
    groups <- split(tidy$character,
                    factor(tidy$position, levels = character_position))
    score <- do.call("rbind", lapply(groups, function(chars) {
        character_frequency <- table(chars)
        if (length(character_frequency) == 0L) {
            return(data.frame(Var1 = NA_character_, Freq = 0L,
                              stringsAsFactors = FALSE))
        }
        best <- which.max(character_frequency)
        data.frame(Var1 = names(character_frequency)[best],
                   Freq = as.integer(character_frequency[best]),
                   stringsAsFactors = FALSE)
    }))
    score["position"] <- character_position
    score
}

ref_get_consensus <- function(tidy, ignore_gaps = FALSE, ref = NULL) {
    if (!is.null(ref)) {
        if (ignore_gaps) {
            warning("The argument 'ignore_gaps' is \n                    invalid when 'ref' is specified!")
        }
        if ('label' %in% names(tidy)) {
            ref <- match.arg(ref, levels(factor(tidy$label)))
            return(tidy[tidy$label == ref, ])
        }
        ref <- match.arg(ref, levels(tidy$name))
        return(tidy[tidy$name == ref, ])
    }
    positions <- unique(tidy$position)
    groups <- split(tidy$character,
                    factor(tidy$position, levels = positions))
    cons <- do.call("rbind", lapply(seq_along(positions), function(k) {
        chars <- groups[[k]]
        if (ignore_gaps) chars <- chars[!chars %in% "-"]
        fre <- table(chars)
        if (length(fre) == 0L) {
            character <- "X"
        } else {
            top <- fre[fre == max(fre)]
            character <- if (length(top) == 1L) names(top) else "X"
        }
        data.frame(position = positions[k], character = character,
                   stringsAsFactors = FALSE)
    }))
    cons$name <- "Consensus"
    cons$character <- as.character(cons$character)
    cons
}

ref_tidy_color <- function(y, consensus, disagreement, ref) {
    positions <- unique(y$position)
    row_groups <- split(seq_len(nrow(y)),
                        factor(y$position, levels = positions))
    cons_char <- as.character(
        consensus$character[match(positions, consensus$position)])
    do.call("rbind", lapply(seq_along(positions), function(k) {
        msa_cloumn <- y[row_groups[[k]], ]
        if (!is.null(ref)) {
            if ('label' %in% names(msa_cloumn)) {
                msa_cloumn <- msa_cloumn[!(msa_cloumn$label == ref), ]
            } else {
                msa_cloumn <- msa_cloumn[!(msa_cloumn$name == ref), ]
            }
        }
        cc <- cons_char[k]
        logic <- msa_cloumn$character == cc
        if (!is.na(cc) && cc == "X") msa_cloumn$color <- NA
        if (disagreement) {
            msa_cloumn[logic, "color"] <- NA
        } else {
            msa_cloumn[!logic, "color"] <- NA
        }
        msa_cloumn
    }))
}

test_that("bar_data matches the reference on real and synthetic alignments", {
    f <- system.file("extdata/sample.fasta", package = "ggmsa")
    y <- tidy_msa(f, 300, 330)
    expect_identical(bar_data(y), ref_bar_data(y))
    expect_identical(names(bar_data(y)), c("Var1", "Freq", "position"))
    expect_identical(rownames(bar_data(y)), as.character(unique(y$position)))

    set.seed(11)
    aln <- setNames(replicate(10, paste(sample(c("A", "C", "G", "T", "-"),
                                               300, replace = TRUE), collapse = ""),
                              simplify = TRUE), paste0("s", 1:10))
    y2 <- tidy_msa(aln)
    expect_identical(bar_data(y2), ref_bar_data(y2))
})

test_that("get_consensus matches the reference incl. ignore_gaps and ties", {
    f <- system.file("extdata/sample.fasta", package = "ggmsa")
    y <- tidy_msa(f, 300, 330)
    expect_identical(get_consensus(y), ref_get_consensus(y))
    expect_identical(get_consensus(y, TRUE), ref_get_consensus(y, TRUE))

    ## every column tied -> consensus is X; bar_data picks alphabetically first
    yt <- tidy_msa(c(s1 = "ACAC", s2 = "CACA"))
    expect_true(all(get_consensus(yt)$character == "X"))
    expect_identical(bar_data(yt)$Var1, rep("A", 4))
    expect_identical(get_consensus(yt), ref_get_consensus(yt))

    ## all-gap column -> X; ignored gaps fall back to the remaining character
    yg <- tidy_msa(c(s1 = "A-CG", s2 = "A-CG", s3 = "A-CG"))
    expect_identical(get_consensus(yg), ref_get_consensus(yg))
    expect_identical(get_consensus(yg, TRUE), ref_get_consensus(yg, TRUE))
    expect_identical(get_consensus(yg)$character[2], "-")
    expect_identical(get_consensus(yg, TRUE)$character[2], "X")
})

test_that("get_consensus ref path is unchanged (name and label)", {
    y <- tidy_msa(c(a = "ACGT", b = "AAGT", c = "ACGT"))
    y <- color_scheme(y, "Chemistry_NT")
    r <- levels(y$name)[1]
    expect_identical(get_consensus(y, ref = r), ref_get_consensus(y, ref = r))
    expect_warning(get_consensus(y, TRUE, ref = r), "invalid")
    y$label <- as.character(y$name)
    expect_identical(get_consensus(y, ref = r), ref_get_consensus(y, ref = r))
})

test_that("tidy_color matches the reference incl. ref, X column and ties", {
    f <- system.file("extdata/sample.fasta", package = "ggmsa")
    y <- tidy_msa(f, 300, 330)
    yc <- color_scheme(y, "Chemistry_AA")
    cons <- get_consensus(y)
    expect_identical(tidy_color(yc, cons, TRUE, NULL),
                     ref_tidy_color(yc, cons, TRUE, NULL))
    expect_identical(tidy_color(yc, cons, FALSE, NULL),
                     ref_tidy_color(yc, cons, FALSE, NULL))

    r <- levels(y$name)[1]
    cref <- get_consensus(y, ref = r)
    expect_identical(tidy_color(yc, cref, TRUE, r),
                     ref_tidy_color(yc, cref, TRUE, r))
    expect_false(r %in% as.character(tidy_color(yc, cref, TRUE, r)$name))

    ## all-gap column -> consensus X under ignore_gaps -> every color there is NA
    yg <- tidy_msa(c(s1 = "A-CG", s2 = "A-CG", s3 = "A-CG"))
    ygc <- color_scheme(yg, "Chemistry_NT")
    cons_x <- get_consensus(yg, TRUE)
    for (dis in c(TRUE, FALSE)) {
        got <- tidy_color(ygc, cons_x, dis, NULL)
        want <- ref_tidy_color(ygc, cons_x, dis, NULL)
        expect_identical(got, want)
        expect_true(all(is.na(got$color[got$position == 2])))
    }
    ## label-based ref exclusion (ggtreeExtra path)
    yl <- yc; yl$label <- as.character(yl$name)
    expect_identical(tidy_color(yl, cref, TRUE, r),
                     ref_tidy_color(yl, cref, TRUE, r))
})

test_that("outputs match the recorded golden RDS when present", {
    golden <- "/tmp/ggmsa-perf2-golden.rds"
    skip_if_not(file.exists(golden), "golden RDS not available")
    g <- readRDS(golden)
    y <- tidy_msa(system.file("extdata/sample.fasta", package = "ggmsa"), 300, 330)
    r <- levels(y$name)[1]
    yc <- color_scheme(y, "Chemistry_AA")
    norm <- function(x) {
        x <- as.data.frame(x, stringsAsFactors = FALSE)
        for (nm in names(x)) if (is.factor(x[[nm]])) x[[nm]] <- as.character(x[[nm]])
        attr(x, "row.names") <- .set_row_names(nrow(x))
        x
    }
    expect_identical(norm(bar_data(y)), norm(g$bar))
    expect_identical(norm(get_consensus(y)), norm(g$cons))
    expect_identical(norm(get_consensus(y, TRUE)), norm(g$cons_nogap))
    expect_identical(norm(get_consensus(y, ref = r)), norm(g$cons_ref))
    expect_identical(norm(tidy_color(yc, g$cons, TRUE, NULL)), norm(g$tidy_color_dis))
    expect_identical(norm(tidy_color(yc, g$cons, FALSE, NULL)), norm(g$tidy_color_agr))
    expect_identical(norm(tidy_color(yc, g$cons_ref, TRUE, r)), norm(g$tidy_color_ref))
})
