library(ggmsa)
library(ggplot2)

## Byte-for-byte equivalence guard for the vectorized seqlogo_data().
## The reference below is the original per-position/per-character implementation;
## it is kept here so the assertion is self-contained (no /tmp fixture needed).
seqlogo_data_ref <- function(data, font = "DroidSansMono",
                             color = "Chemistry_AA", adaptive = FALSE,
                             top = TRUE, custom_color = NULL) {
    tidy <- data

    if (color == "Clustal") {
        tidy <- color_Clustal(tidy)
    } else {
        tidy <- color_scheme(tidy, color, custom_color)
    }

    if (adaptive) {
        seq_number <- as.character(unique(tidy[[1]]))
        total_heigh <- length(seq_number) / 6
    } else {
        total_heigh <- 4
    }

    logo_width <- getOption("logo_width", 0.9)
    col_num <- as.numeric(levels(factor(tidy$position)))
    pos_groups <- split(seq_len(nrow(tidy)),
                        factor(tidy$position, levels = as.character(col_num)))
    moti_da <- lapply(seq_along(col_num), function(k) {
        j <- col_num[k]
        clo <- tidy[pos_groups[[k]], ]
        fre <- prop.table(table(clo$character))
        ywidth <- sort(total_heigh * fre)
        column_char_color <- data.frame(unique(clo[c("character", "color")]))
        font_f <- font_fam[[font]]
        motif_char <- font_f[names(ywidth)]
        ds_ <- lapply(seq_along(motif_char), function(i) {
            ds_ <- motif_char[[i]]
            names(ds_)[names(ds_) == "x"] <- "logo_x"
            names(ds_)[names(ds_) == "y"] <- "logo_y"
            ds_$char <- names(motif_char[i])
            ds_$logo_x <- ds_$logo_x * logo_width / diff(range(ds_$logo_x))
            ds_$logo_y <- ds_$logo_y * ywidth[[i]] / diff(range(ds_$logo_y))
            ymotif <- sum(ywidth[0:(i - 1)])
            ds_$logo_x <- ds_$logo_x - min(ds_$logo_x) - logo_width / 2 + j
            ds_$logo_y <- ds_$logo_y - min(ds_$logo_y) - ywidth[[i]] / 2 +
                ymotif + ywidth[[i]] / 2
            if (top) {
                ds_$logo_y <- ds_$logo_y + nrow(clo) + .5
            }
            ds_$group <- paste0("P", j, '-', "Char", names(motif_char[i]))
            ds_$color <- column_char_color[
                column_char_color$character == unique(ds_$char), "color"]
            ds_
        })
        do.call(rbind, ds_)
    })
    moti_da <- do.call(rbind, moti_da)
    moti_da$name <- as.character(tidy[1, 1])
    other_cn <- names(moti_da)[!names(moti_da) == 'name']
    moti_da <- moti_da[c("name", other_cn)]
    add_col <- tidy[, !names(tidy) %in% names(moti_da)]
    cbind(add_col[1, ], moti_da, row.names = NULL)
}

expect_logo_identical <- function(got, ref, info = "") {
    expect_identical(names(got), names(ref), info = info)
    expect_identical(nrow(got), nrow(ref), info = info)
    expect_identical(rownames(got), rownames(ref), info = info)
    expect_identical(
        vapply(got, function(x) paste(class(x), collapse = "/"), ""),
        vapply(ref, function(x) paste(class(x), collapse = "/"), ""),
        info = info
    )
    for (cn in names(ref)) {
        g <- got[[cn]]; r <- ref[[cn]]
        if (is.factor(g)) g <- as.character(g)
        if (is.factor(r)) r <- as.character(r)
        expect_identical(g, r, info = paste(info, "column", cn))
    }
}

msa_file <- system.file("extdata", "sample.fasta", package = "ggmsa")
seed_file <- system.file("extdata", "seedSample.fa", package = "ggmsa")
y_sample <- tidy_msa(msa_file, 300, 330)
y_dot <- tidy_msa(c(a = "AC.GT-", b = "AC.GT-", c = "AC.GT-"))

cases <- list(
    logo         = list(y_sample, "DroidSansMono", "Chemistry_AA", FALSE, TRUE),
    logo_adaptive= list(y_sample, "DroidSansMono", "Chemistry_NT", TRUE,  TRUE),
    logo_dot     = list(y_dot,     "helvetical",    "Chemistry_NT", FALSE, FALSE),
    logo_clustal = list(y_sample, "DroidSansMono", "Clustal",      FALSE, TRUE)
)

run_case <- function(a) {
    seqlogo_data(a[[1]], font = a[[2]], color = a[[3]],
                 adaptive = a[[4]], top = a[[5]])
}

test_that("seqlogo_data matches the original implementation (logo)", {
    expect_logo_identical(run_case(cases$logo), seqlogo_data_ref(
        cases$logo[[1]], font = cases$logo[[2]], color = cases$logo[[3]],
        adaptive = cases$logo[[4]], top = cases$logo[[5]]))
})

test_that("seqlogo_data matches the original implementation (adaptive)", {
    a <- cases$logo_adaptive
    expect_logo_identical(run_case(a), seqlogo_data_ref(
        a[[1]], font = a[[2]], color = a[[3]], adaptive = a[[4]], top = a[[5]]))
})

test_that("seqlogo_data matches the original implementation (dot / top=FALSE)", {
    a <- cases$logo_dot
    expect_logo_identical(run_case(a), seqlogo_data_ref(
        a[[1]], font = a[[2]], color = a[[3]], adaptive = a[[4]], top = a[[5]]))
})

test_that("seqlogo_data matches the original implementation (Clustal)", {
    a <- cases$logo_clustal
    expect_logo_identical(run_case(a), seqlogo_data_ref(
        a[[1]], font = a[[2]], color = a[[3]], adaptive = a[[4]], top = a[[5]]))
})

test_that("seqlogo_data matches the recorded golden RDS when available", {
    golden_path <- "/tmp/ggmsa-perf2-golden.rds"
    skip_if_not(file.exists(golden_path), "golden RDS not present")
    gold <- readRDS(golden_path)
    for (nm in names(cases)) {
        expect_logo_identical(run_case(cases[[nm]]), gold[[nm]], info = nm)
    }
})
