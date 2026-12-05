# Add genus and family basal/root node information to a phylogeny

Based on the classification of tips, find where is the basal and root
node for each genus and each family. Such information can be later used
to graft new tips onto the phylogeny. This function can be used to
process a user provided tree.

## Usage

``` r
add_root_info(
  tree,
  classification,
  process_all_tips = TRUE,
  genus_list = NULL,
  family_list = NULL,
  show_warning = FALSE,
  ignore_stray_tips = TRUE
)
```

## Arguments

- tree:

  A phylogeny with class "phylo".

- classification:

  A data frame of 2 columns: genus, family. It should include all genus
  the tips of the tree belong to.

- process_all_tips:

  Whether to find basal nodes for all tips? Default is `TRUE`.

- genus_list:

  An optinoal subset list of genus to find root information.

- family_list:

  An optinoal subset list of family to find root information. This
  should be for species that do not have co-genus in the tree.

- show_warning:

  Whether to print warning information about non-monophyletic clades
  (and about stray tips left out, see `ignore_stray_tips`) or not.

- ignore_stray_tips:

  Whether to leave a few stray tips out when finding the basal node of a
  family. A tip of a family that sits deep among tips of other families
  (a homonym, a misclassified or a misplaced tip) makes the most recent
  common ancestor of the family, and thus where new species are grafted,
  far too old. If `TRUE` (the default), such tips are left out when at
  most 2 tips (or 1% of the family's tips, if more) sit outside the
  clade holding all its other tips, and leaving them out removes at
  least 20 times as many tips of other groups from that clade. A small
  but genuine early-diverging lineage of the family is never left out,
  since it does not bring tips of other families into the clade. Genera
  are not affected: their basal node is always the most recent common
  ancestor of all their species. Set to `FALSE` to use the most
  inclusive common ancestor for families too, as described in Li (2023,
  Ecography,
  [doi:10.1111/ecog.06643](https://doi.org/10.1111/ecog.06643) ); see
  [`vignette("Non-monophyletic-groups", package = "rtrees")`](https://daijiang.github.io/rtrees/articles/Non-monophyletic-groups.md).

## Value

A phylogeny with basal nodes information attached. When stray tips were
left out, a data frame of them (columns family, tip) is the attribute
`"stray_tips"` of `tree$genus_family_root`.
