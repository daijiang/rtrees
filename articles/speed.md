# Speed comparisons

How long does it take to get a phylogeny for a species list? This
vignette compares rtrees 2.1.0 with rtrees 2.0.2 (the previous release,
on CRAN) and with V.PhyloMaker2 0.1.0, which grafts missing species onto
its own plant mega-tree (Jin & Qian 2022).

## Getting a phylogeny with `get_tree()`

Each species list had 500 plant species already in the mega-trees plus
50, 500, 1,000, 2,000, 3,000, 5,000 species missing from them. Missing
species were made-up species of genera in both mega-trees (90%, grafted
at genus level) or of genera absent from both but of families in both
(10%, grafted at family level), so every tool grafted every missing
species. `rtrees` used its default plant mega-tree
([`megatrees::tree_plant_otl`](https://rdrr.io/pkg/megatrees/man/tree_plant_otl.html),
74,531 tips); V.PhyloMaker2 0.1.0 used its default
(`GBOTB.extended.TPL`, 74,529 tips) with scenario `S1`, which grafts
species at the basal node of their genus or family as
`scenario = "at_basal_node"` does in `rtrees`. Each list was timed 3
times, each tool in a fresh R session.

![Time used to get a phylogeny, by the number of species missing from
the mega-tree (median of the runs; the y-axis is on a log
scale).](speed_files/figure-html/get-tree-1.png)

Time used to get a phylogeny, by the number of species missing from the
mega-tree (median of the runs; the y-axis is on a log scale).

| Tool                | Scenario           |  50 | 500 | 1000 | 2000 | 3000 | 5000 |
|:--------------------|:-------------------|----:|----:|-----:|-----:|-----:|-----:|
| rtrees 2.1.0        | at_basal_node      | 0.2 | 0.3 |  0.4 |  0.5 |  0.7 |  1.1 |
| rtrees 2.0.2        | at_basal_node      | 0.3 | 0.5 |  0.7 |  1.2 |  1.7 |  2.8 |
| V.PhyloMaker2 0.1.0 | at_basal_node      |  13 |  32 |   51 |   89 |  132 |  208 |
| rtrees 2.1.0        | random_below_basal | 0.2 | 0.3 |  0.4 |  0.6 |  0.9 |  1.3 |
| rtrees 2.0.2        | random_below_basal | 0.8 | 6.2 |   12 |   24 |   36 |   61 |

Median time (seconds) by the number of missing species. {.table
style="width:100%;"}

With scenario `at_basal_node`, rtrees 2.1.0 grafted 5,000 missing
species in 1.1 seconds, compared with 2.8 seconds for rtrees 2.0.2 and
208 seconds for V.PhyloMaker2 0.1.0. The gain is largest for
`random_below_basal`: 1.3 seconds instead of 61 seconds. For 50 missing
species, both `rtrees` versions take less than a second, while
V.PhyloMaker2 0.1.0 takes about 13 seconds.

The results of rtrees 2.1.0 are the same as those of rtrees 2.0.2 (with
the same random seed for `random_below_basal`), apart from the bug fixes
listed in its NEWS.

## Preparing a mega-tree with `add_root_info()`

A user-provided mega-tree needs to be prepared once with
[`add_root_info()`](https://daijiang.github.io/rtrees/reference/add_root_info.md),
which finds the basal node of every genus and family.

| Mega-tree      |   Tips | rtrees 2.1.0 | rtrees 2.0.2 |
|:---------------|-------:|-------------:|-------------:|
| tree_fish_12k  | 11,638 |          0.3 |          4.1 |
| tree_plant_otl | 74,531 |          0.7 |           57 |

Time (seconds) to prepare a whole mega-tree. {.table}

The tests were run on Apple M1 Pro, R version 4.6.0 (2026-04-24) on 05
December 2026. The code is in
[`data-raw/speed_test.R`](https://github.com/daijiang/rtrees/blob/master/data-raw/speed_test.R)
on GitHub.

## Reference

Jin, Y., & Qian, H. (2022). V.PhyloMaker2: An updated and enlarged R
package that can generate very large phylogenies for vascular plants.
*Plant Diversity*, 44(4), 335–339.
<https://doi.org/10.1016/j.pld.2022.05.005>
