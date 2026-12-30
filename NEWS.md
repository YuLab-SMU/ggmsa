# ggmsa 1.21.1.003

+ `facet_msa()` preserves fixed aspect ratios and pads the last block to the requested whole number of columns (#72). Seed, GC, helix, logo and conservation layers follow the alignment blocks.
+ Unsupported glyphs retain their background tiles. Alignment slicing and glyph assembly now avoid repeated work.

# ggmsa 1.21.1.002

+ Glyph foreground colour is now chosen automatically from the background colour using the WCAG contrast ratio; dark cells receive light glyphs (2026-12-20, Sun)
+ `seqlogo()` and `geom_seqlogo()` gained a `height` argument for explicit logo height; it overrides `adaptive` and keeps the previous behaviour when `NULL` (2026-12-20, Sun)
+ `adjust_ally()` no longer calls the removed ggtree 4.x internal `getSubtree`; it now finds descendant nodes from `tree$data` and uses the node number as the label when an internal node has no label. `reset_pos()` initialises `position` numerically for tibble compatibility (2026-12-20, Sun)
+ `vignettes/ggmsa.qmd` was rewritten and converted from Rmd to Quarto; it links to the book chapter for core features and documents the remaining modules in detail (2026-12-20, Sun)
+ `DESCRIPTION` title/description and README were updated and the README was reorganised around features, quick start, tree integration, documentation and citation (2026-12-20, Sun)
+ Regression tests cover the ancillary tree/gap helpers (2026-12-20, Sun)
+ `msa_data()` now converts tree data (a `label` column) to `name` and sets the sequence factor before the `font = NULL` early return, so `geom_facet(geom = geom_msa, ..., font = NULL)` and `treeMSA_plot()` work with tree data instead of failing or dropping rows (2026-12-19, Sat)
+ `seqlogo_data()` precomputes glyph templates per character and builds all logo vertices with vectorised arithmetic (10x500 2.31s -> 0.33s, 10x2000 8.76s -> 2.2s, 10x5000 19.4s -> 4.4s) (2026-12-19, Sat)
+ `seqlogo_data()` precomputes glyph templates per character and builds all logo vertices with vectorised arithmetic (10x500 2.31s -> 0.33s, 10x2000 8.76s -> 2.2s, 10x5000 19.4s -> 4.4s) (2026-12-19, Sat)
+ `color_visibility()` (`by_conservation = TRUE`) caches one colour ramp per unique colour instead of rebuilding a 100-step ramp for every cell (30x5000: ~203s -> ~0.24s) (2026-12-19, Sat)
+ `bar_data()`, `get_consensus()` and `tidy_color()` compute per-position frequencies with one `table()` and reorder/colour by `match()`/`order()` instead of split+loop (30x5000: 1.5-2.4s -> 0.11-0.17s) (2026-12-19, Sat)
+ `simplot()` reuses the query character vector and uses cumulative sums for window similarity; `adjustMSA()` doubles rows and computes positions/offsets vectorised (100x36: ~3.2s -> ~0.03s), and no longer emits extra bogus NA rows for characters outside `lev_molecule` (2026-12-19, Sat)
+ `msa_data()` expands glyphs per character group with vectorised arithmetic instead of a per-cell `lapply`; `bar_data()`, `get_consensus()`, `tidy_color()` and `seqlogo_data()` now group rows by position once with `split()`. Measured: glyph expansion of 4104 cells 5.3s -> ~1.2s (10k cells 23s -> ~2.3s, 20k cells 78s -> ~4.2s), and the column helpers at 5000 positions 4.5-13.7s -> ~1.5-3.7s (2026-12-19, Sat)
+ `tidy_color()` with `ref` now compares each position against the reference character; the old code compared against a 1x1 tibble and produced wrong colours when `consensus_views = TRUE` + `ref` was used (2026-12-19, Sat)
+ `by_conservation = TRUE` now works with `consensus_views = TRUE` and applies each position's conservation to its own cells; the per-position table is matched by `position` rather than by column order (2026-12-19, Sat)
+ `tidy_msa()` gives clear errors for empty input, unaligned sequences of unequal length and `start > end`; `geom_msa()` validates `font` and the `dms = TRUE` precondition (`bind_avg` column); `facet_msa()` validates `field` (2026-12-19, Sat)
+ `geom_seed(star = TRUE)` passes the asterisk scale to its layer as `char_scale_2` instead of storing it in a global option, so multiple plots no longer change each other's star sizes at render time (2026-12-19, Sat)
+ `gghelix()` / `geom_helix()` with `color_by = "length"` or `"value"` now colours by the `length` / `value` columns instead of row order; `geom_msa()` no longer garbles Clustal legend labels when `font = NULL` (2026-12-19, Sat)
+ `seqdiff()` rejects single or unequal-length sequences; `nucleotide_difference_count()` uses the `position` column explicitly; removed unused `tidyr::gather` and `ggplot2::aes_()` imports; updated documentation and tests (2026-12-19, Sat)

# ggmsa 1.20.0

+ Bioconductor RELEASE_3_24 (2026-11-25, Wed)

# ggmsa 1.19.2

+ `AlleleMono` glyphs updated to Allele Mono 1.100: thinner horizontal strokes, overshoot on round letters, tapered diagonal vertices and optical centring in the cell. The character set and the `glyph_polygon` format are unchanged (2026-10-30, Fri)
+ `seqlogo()`, `geom_seqlogo()`, `geom_seed()` and `geom_GC()` no longer error when ggmsa is loaded but not attached, e.g. when called as `ggmsa::seqlogo()` from another package. Options set before `library(ggmsa)` are now kept. issues#78 (2026-10-24, Sat)
+ added a monospaced font `AlleleMono` (`font = "AlleleMono"`), designed for reading DNA, RNA and protein sequences: easily confused letters such as C/G, H/M/N/W, D/Q and O/0 are drawn apart. The glyph polygons are generated from the Allele Mono font (SIL Open Font License 1.1, https://github.com/aistanbulresearch/allele-mono) (2026-10-21, Wed)
+ Fixed `custom_color`: the color column was fetched with partial `$` name matching, so a data frame carrying an extra column (e.g. `column`) silently dropped the `color` column; candidate names are now matched explicitly and an unsupported column raises a clear error. `consensus_views = TRUE` also forgot to pass `custom_color` to the color scheme, so custom colors were silently ignored. issues#21 issues#54 issues#69 (2026-09-21, Mon)
+ Fixed the missing fill legend: `geom_msa()` mapped `fill = ~I(color)`, which prevented `scale_fill_manual` from training any level, so `show.legend = TRUE` produced nothing. It now maps `fill = ~color`; tile colors are unchanged. issues#68 (2026-09-21, Mon)
+ `position_highlight` no longer crops the alignment data. Highlighted columns are drawn as a separate `geom_tile` layer instead of being squeezed into the main layers, so `facet_msa()`, `geom_seqlogo()`, `geom_seed()`, `geom_GC()` and `geom_msaBar()` added afterwards still see the full alignment. issues#75 issues#76 (2026-09-21, Mon)
+ `facet_msa()` now iterates over all layers and facets each one with a shared origin, rather than assuming the alignment always lives in `layers[[1]]` and `layers[[2]]`. issues#75 issues#76 (2026-09-21, Mon)
+ Background tiles and highlight boxes are deduplicated per alignment cell, so each cell is drawn once instead of once per glyph vertex. A 3600-cell alignment drops from 392277 to 7260 `<path>` objects in SVG output, which is what made Illustrator crawl; rendered ink is unchanged. issues#74 (2026-09-21, Mon)
+ `geom_msaBar()` is composable again: it used to hand back an `<aplot>` object, which ggplot2 4.x has no `+` method for, so every later `+` either errored (`facet_msa()`) or silently returned `NULL` (`theme*()`, `labs()`, scales, further layers). It now returns a patchwork, and `geom_msaBar()` and `facet_msa()` work in either order — the conservation bar is split with the same `field`, so its columns stay aligned with the tiles. issues#49 issues#72 (2026-09-21, Mon)
+ Behavior changes from the above: the plot built by `geom_msaBar()` has class `patchwork` instead of `aplot`, its bar data column `pos` is renamed `position`, and `patchwork` is added to Imports (2026-09-21, Mon)

# ggmsa 1.19.1

+ `readAAMultipleAlignment` moved to the `MultipleAlignment` package in Bioc 3.24; updated tests to use `MultipleAlignment::readAAMultipleAlignment()` and added `MultipleAlignment` to Suggests (2026-06-09, Tue)
+ Fixed S3 generic/method consistency warning: all `ggplot_add.*` methods now include `...` in their signature to match the `ggplot_add` generic (2026-06-09, Tue)

# ggmsa 1.18.0

+ Bioconductor RELEASE_3_23 (2026-04-29, Wed)

# ggmsa 1.16.0

+ Bioconductor RELEASE_3_22 (2025-11-01, Sat)

# ggmsa 1.15.1

+ replace `ggalt::geom_xspline()` with `ggfun::geom_xspline()` (2017-07-12, Sat)

# ggmsa 1.3.3

+ calling `\dontrun{}` for examples on `ggmsa()`

# ggmsa 1.3.2
+ bugfix: `geom_msaBar` conservation layer incorrectly aligned issues#34(2022-5-13, Fri)

# ggmsa 1.3.1

+ A new feature--selects ancestral sequence on Tree-MSA plot `treeMSA_plot` (2022-4-14, Thu)
+ A new feature--visualization of genome alignment `ggmaf` (2022-4-14, Thu)
+ A test feature--visualization protein-protein interactive (2022-4-14, Thu)
+ updated the way smooth is invoked on simplot(2022-01-03, Mon)

# ggmsa 1.1.4
added smoothed curve on simplot.(2021-12-17, Fri)

# ggmsa 1.1.3
fixed the typo in "posHighligthed", and changed it to 
snake_case "position_highlight" from camelCase "posHighligthed" (2021-12-13, Mon)


# ggmsa 1.1.2
fixed the assignment error on line 155 'seqlogo.R'

# ggmsa 1.1.1 
fixed error: using `||` instead of `|` on 110 lines in geom_msa.R


# ggmsa 0.99.0 or 0.99.x
(Prepare for submission to `Bioconductor`, 2021-09-22 Wed)

+ 0.99.1 update DESCRIPTION and NEWS files (2021-09-28, Tue)
+ 0.99.2 add documentation for row data in extdata/inst and clean up code (2021-09-29, Wed)
+ 0.99.3 remove some  vignettes from master (build on the gh-pages branch) (2021-10-1, Fri)
+ 0.99.4 remove 'stringr' package from 'Imports' (2021-10-11, Mon)
+ 0.99.5 make the consensus_views compatible ggtreeExtra and add package description. (2021-10-21, Thu)

# ggmsa 0.0.10 

+ update default color schemes in  lower part of the SeqDiff plot (2021-08-20, Fri)

# ggmsa 0.0.9

+ import R4RNA to fix R check (2021-08-03, Tue)

# ggmsa 0.0.8

+ bugfix: fix variable names error in color_scheme. (2021-07-29, Thu)
+ The migration of sequence recombination functionality from `seqcombo` package. (2021-07-20, Tue)


# ggmsa 0.0.7

+ added `gghelix()` and `geom_helix()`.(2021-04-1, Thu)
+ added option to show the fill legend.(2021-03-23, Tue)
+ added a error message to remind that "sequences must have unique names".(2021-03-18, Thu)
+ added `ggSeqBundle()` to plot Sequence Bundles for MSAs based `ggolot2` (2021-03-18, Thu)

# ggmsa 0.0.6

+ supports linking `ggtreeExtra`. (2021-01-21, Thu)
+ bugfix: reversed sequence in 'tree + geom_facet(font)' . (2021-01-21, Thu)
+ bugfix: partitioning error when the sequence starting point greater than 1. (2021-01-21, Thu)
+ bugfix: generates continuous x-axis labels for each panel. (2021-01-21, Thu)
+ supports customize colors `custom_color`. (2020-12-28, Mon)

# ggmsa 0.0.5

+ added a new view called `by_conservation`.(2020-12-22, Tue)
+ added a new color scheme `Hydrophobicity` and a new parameter `border`.(2020-12-21, Mon)
+ rewrite the function `facet_msa()`.(2020-12-03, Thu)
+ Debug: tree + geom_facet(geom_msa()) does not work.(2020-12-03, Thu)
+ added a new function `geom_msaBar()`.(2020-12-03, Thu)
+ added a new parameter `ignore_gaps` used in consensus views.(2020-10-09, Fri)
+ debug in consensus views (2020-10-05, Mon)
+ added consensus views (2020-9-30, Wed)
+ added new colors `LETTER` and `CN6` provided by ShixiangWang.[issues#8](https://github.com/YuLab-SMU/ggmsa/issues/8)

# ggmsa 0.0.4

+ fixed warning message in **msa_data.R** (2020-4-26, Sun)
+ added ggplot_add methods for `geom_*()` (2020-4-24, Fri)
+ added a parameter `seq_name` in `ggmsa()` (2020-4-23, Thu)
+ added a new function `facet_msa()` --> break down the MSA (2020-4-17, Fri)
+ added a parameter `posHighlighted` in `ggmsa()` (2020-4-17, Fri)
+ created a new layer `geom_asterisk()` to optimized `geom_seed()` (2020-4-11, Sta)
+ added new functions `available_colors()`, `available_fonts()` and `available_msa()` (2020-3-30, Thu)
+ added a new function `geom_seed()` --> highlight the seed region in miRNA sequences (2020-3-27, Fri)
+ added a new function `ggmotif()`--> plot sequence motifs independently (2020-3-23, Tue)
+ added a Monospaced Font `DroidSansMono` (2020-3-23, Mon)

# ggmsa 0.0.3

+ release of v=0.0.3 (2020-03-16, Mon)
+ added a new function `geom_GC()` --> plot GC content in MSA (2020-02-28, Fri)
+ added a new function `geom_seqlogo()` --> plot plot sequence motifs in MSA (2020-02-14, Fri)
+ used a proportional scaling algorithm (2020-01-08, Wed)


# ggmsa 0.0.2

+ support plot sequence logo (2019-12-25, Wed)
+ added three fonts：`helvetical`, `times_new_roman`, `mono` (2019-12-21, Sta)
+ ~~added three fonts：`serif_font`, `Montserrat_font`, `roboto_font` (2019-12-17, Tue)~~
+ added internal outline polygons (2019-12-15, Sun)
+ bug fixed of `tidy_msa`
+ import `seqmagick` for parsing fasta 
+ `tidy_msa` for converting msa file/object to tidy data frame (2019-12-09, Mon)

 
# ggmsa 0.0.1

+ initial CRAN release (2019-10-17, Thu) 
+ removed from CRAN on 2021-08-17
