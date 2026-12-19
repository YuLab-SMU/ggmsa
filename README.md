<!-- README.md is generated from README.Rmd. Please edit that file -->

# ggmsa: Visualizing Multiple Sequence Alignments and Associated Data <img src="man/figures/logo.png" height="140" align="right" />

[![](https://img.shields.io/badge/devel%20version-1.13.1-blue.svg)](https://github.com/YuLab-SMU/ggmsa)
[![](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![License:
Artistic-2.0](https://img.shields.io/badge/license-Artistic--2.0-blue.svg)](https://cran.r-project.org/web/licenses/Artistic-2.0)
<!-- badges: start -->
<!-- [![CRAN_Release_Badge](https://www.r-pkg.org/badges/version-ago/ggmsa)](https://cran.r-project.org/package=ggmsa)-->
<!-- [![CRAN_Download_Badge](https://cranlogs.r-pkg.org/badges/grand-total/ggmsa?color=green)](https://cran.r-project.org/package=ggmsa)-->
<!-- badges: end -->

`ggmsa` is a visual exploration tool for multiple sequence alignments
and associated data. It supports DNA, RNA, and protein alignments using
`ggplot2`, with color schemes, consensus views, position highlighting,
and annotation layers. Alignments can be combined with phylogenetic
trees via `ggtree` and with other `ggplot2` panels. Additional features
include sequence logos, sequence bundles, RNA secondary structure
diagrams, similarity plots, recombination detection, genome alignments,
deep mutational scanning plots, and tools for ancestral sequences.

## Features

- Publication-quality MSA plots for DNA, RNA, and protein sequences
  using `ggplot2`
- Color schemes, glyph fonts, consensus views, position highlighting,
  and annotation layers
- Alignments combined with phylogenetic trees via `ggtree` and with
  other `ggplot2` panels
- Sequence logos, RNA secondary structure arcs, and sequence bundles
- Similarity plots (`simplot()`), recombination detection (`seqdiff()`),
  genome MAF plots (`ggmaf()`), deep mutational scanning plots, and
  ancestral-sequence tools

## :hammer: Installation

The released version from `Bioconductor`

``` r
if (!requireNamespace("BiocManager", quietly=TRUE))
    install.packages("BiocManager")
## BiocManager::install("BiocUpgrade") ## you may need this
BiocManager::install("ggmsa")
```

Alternatively, you can grab the development version from github using
devtools:

``` r
if (!requireNamespace("devtools", quietly=TRUE))
    install.packages("devtools")
devtools::install_github("YuLab-SMU/ggmsa")
```

## :bulb: Quick start

A basic MSA plot with a sequence logo and a conservation bar:

``` r
library(ggmsa)
protein_sequences <- system.file("extdata", "sample.fasta", package = "ggmsa")
ggmsa(protein_sequences, start = 221, end = 280, char_width = 0.5, seq_name = TRUE) + geom_seqlogo() + geom_msaBar()
```

![](man/figures/REAMED-unnamed-chunk-6-1.png)<!-- -->

## :link: With a phylogenetic tree

The alignment order can be matched to tree tips with `treeMSA_plot()`:

``` r
library(ape)
library(ggtree)

tree <- ape::read.tree(text = "(((t1:1,t2:1)n1:1,t3:1)n2:1,t4:1);")
tidymsa <- tidy_msa(c(t1 = "ACGTAC", t2 = "ACGTAT",
                      t3 = "ACGTAG", t4 = "ACGTAA"))
treeMSA_plot(ggtree(tree), tidymsa,
             font = "DroidSansMono", color = "Chemistry_AA")
```

See the [book
chapter](https://yulab-smu.top/treedata-book-2ed/15_ggmsa.html#sec-ggmsa-tree)
for complete tree-and-alignment examples.

## :books: Documentation

Start with the core workflow, then use the vignette for the remaining
modules:

- [Book chapter: Visualizing Multiple Sequence Alignments with
  ggmsa](https://yulab-smu.top/treedata-book-2ed/15_ggmsa.html)
- [Package
  vignette](https://yulab-smu.github.io/ggmsa/articles/ggmsa.html)
- [Package website](http://yulab-smu.top/ggmsa/)
- [Annotations](https://yulab-smu.github.io/ggmsa/articles/guides/Annotations.html)
- [Color Schemes and Font
  Families](https://yulab-smu.github.io/ggmsa/articles/guides/Color_schemes_And_Font_Families.html)
- [Theme](https://yulab-smu.github.io/ggmsa/articles/guides/MSA_theme.html)
- [Other
  Modules](https://yulab-smu.github.io/ggmsa/articles/guides/Other_Modules.html)
- [View
  Modes](https://yulab-smu.github.io/ggmsa/articles/guides/View_modes.html)

## :pencil: Citation

If you use `ggmsa` in a publication, please cite:

Zhou L, Feng T, Xu S, Gao F, Lam TT, Wang Q, Wu T, Huang H, Zhan L, Li
L, Guan Y, Dai Z, Yu G. **ggmsa: a visual exploration tool for multiple
sequence alignment and associated data.** *Briefings in Bioinformatics*
2022;23(4): bbac222.
[doi:10.1093/bib/bbac222](https://doi.org/10.1093/bib/bbac222)

## :runner: Author

- [Guangchuang Yu](https://guangchuangyu.github.io) Professor, PI
- [Lang Zhou](https://github.com/nyzhoulang) Master’s Student
- [Shuangbin Xu](https://github.com/xiangpin) PhD Student

**YuLab** <https://yulab-smu.top/>

**Department of Bioinformatics, School of Basic Medical Sciences,
Southern Medical University**

## :sparkling_heart: Contributing

We welcome any contributions! By participating in this project you agree
to abide by the terms outlined in the [Contributor Code of
Conduct](https://github.com/YuLab-SMU/ggmsa/blob/master/CONDUCT.md).
