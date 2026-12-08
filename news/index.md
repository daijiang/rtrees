# Changelog

## rtrees 2.1.1

### Bug fixes

- New nodes added when grafting are named `N<number>` while skipping
  names already in the tree. A user’s tree could already have such node
  labels, for example a tree derived by rtrees, saved, and later used to
  add more species; the tree then had duplicated node labels, and a
  species grafted at one of those nodes could be placed in the wrong
  clade without any warning.
- When all species are already in the mega-tree, the output tree no
  longer carries the mega-tree’s root information (`genus_family_root`),
  which did not match the smaller tree. Passing such a tree back to
  [`get_tree()`](https://daijiang.github.io/rtrees/reference/get_tree.md)
  failed with an unclear error (“label … not found in tree”).

### Speed

- [`get_tree()`](https://daijiang.github.io/rtrees/reference/get_tree.md)
  is much faster when grafting tens of thousands of species. The
  grafting loop no longer updates tibble columns one element at a time
  (each such update copied the whole column) and finds genus and family
  root information with hashed lookups instead of scanning the table.
  Grafting 50,000 species onto `tree_plant_Carruthers` takes about 2 s
  instead of 17 s. This does not change the trees produced, including
  with `random_below_basal` and a fixed seed.

## rtrees 2.1.0

CRAN release: 2026-12-08

### Breaking changes

- The graft status of species already in the mega-tree is now spelled
  “existing species in the megatree” (it was “exisiting …”). Code that
  matches on this text needs updating.
- [`get_tree()`](https://daijiang.github.io/rtrees/reference/get_tree.md)
  now processes a list of mega-trees one after another by default
  (`mc_cores = 1`). Starting parallel workers takes a few seconds, so
  set `mc_cores` higher only for many trees or long species lists, e.g.
  `mc_cores = parallelly::availableCores() - 2`.

### New features

- New
  [`check_sp_list()`](https://daijiang.github.io/rtrees/reference/check_sp_list.md)
  does a basic check of a species list before
  [`get_tree()`](https://daijiang.github.io/rtrees/reference/get_tree.md):
  for each name it predicts whether it is in the mega-tree, will be
  grafted at genus or family level, or will be skipped, and flags names
  that look unusual (no epithet, odd characters or capitalization,
  qualifiers such as `sp.` or `cf.`, duplicates). It does not correct
  misspelled names or resolve synonyms: checking and standardizing
  species names remains the user’s responsibility, as now stated in
  [`?get_tree`](https://daijiang.github.io/rtrees/reference/get_tree.md)
  and
  [`?check_sp_list`](https://daijiang.github.io/rtrees/reference/check_sp_list.md).
- Messages, warnings, and errors use ‘cli’: they are shorter, list names
  compactly, and use singular or plural as needed. They can still be
  silenced with
  [`suppressMessages()`](https://rdrr.io/r/base/message.html) and
  [`suppressWarnings()`](https://rdrr.io/r/base/warning.html).
- Errors have classes, so code can catch them: all have class
  `rtrees_error`, plus `rtrees_error_bad_input`,
  `rtrees_error_bad_tree`, `rtrees_error_unknown_taxon`,
  `rtrees_error_no_taxon`, or `rtrees_error_too_few_species` (see
  [`?get_tree`](https://daijiang.github.io/rtrees/reference/get_tree.md)).
- The progress bar is a ‘cli’ progress bar. It shows only in interactive
  sessions and only when grafting or processing a set of mega-trees
  takes more than a few seconds. `.progress = "none"` hides it, and a
  custom object with `init()`,
  [`step()`](https://rdrr.io/r/stats/step.html), and `term()` functions
  (as in the Shiny app) still works.
- Warnings about genera named in `close_genus` that are not in the
  mega-tree are given once, for all such species, instead of once per
  species.
- With a user’s tree that has no root information,
  [`get_tree()`](https://daijiang.github.io/rtrees/reference/get_tree.md)
  no longer warns every time species are grafted at family level. It
  warns only when some tips of the tree have a genus that is not in the
  classification, names those genera, and explains that a family whose
  tips include them may start earlier in the tree than where its species
  are grafted.

### Classifications

- `classifications` now gives one family per genus. In rtrees 2.0.2, 335
  plant genera were listed under two families (e.g., *Muscari* in both
  Asparagaceae and Hyacinthaceae); WCVP families are kept, with a few
  hand-checked corrections (`data-raw/family_overrides.csv`). Species of
  these genera may be grafted onto a different family than in rtrees
  2.0.2.
- [`sp_list_df()`](https://daijiang.github.io/rtrees/reference/sp_list_df.md)
  warns when a genus still has more than one family in the
  classification, and
  [`get_tree()`](https://daijiang.github.io/rtrees/reference/get_tree.md)
  grafts such a species once, preferring a family that the mega-tree
  has.

### Grafting at family level

- [`add_root_info()`](https://daijiang.github.io/rtrees/reference/add_root_info.md)
  gains `ignore_stray_tips = TRUE`: a few stray tips of a family
  (homonyms, misclassified or misplaced tips) that sit among many tips
  of other families are left out when finding the family’s basal node,
  which they made far too old. For example, in the plant mega-trees the
  Rosaceae basal node moved from 123.7 to 94.6 Ma (*Nuttallia
  rhizomata*, a Loasaceae homonym) and Aquifoliaceae from 144.4 to 17.3
  Ma (a misplaced *Ilex* tip). Small early-diverging lineages of a
  family are never left out, and genera are not affected. The tips left
  out are in the `"stray_tips"` attribute of `genus_family_root`; set
  `ignore_stray_tips = FALSE` for the former behaviour, the most
  inclusive common ancestor described in Li (2023). The plant mega-trees
  of ‘megatrees’ 1.0.4 were rebuilt this way. The vignette
  “Non-monophyletic genera and families” explains this and how to
  rebuild a mega-tree without it.

### Speed

Apart from the changes to `classifications` above and the bug fixes
below, results are identical to rtrees 2.0.2, including
`random_below_basal` with the same random seed.

- Grafting species onto a mega-tree no longer slows down as the
  mega-tree gets larger. For 3,000 species on the plant mega-tree,
  `random_below_basal` went from 29 s to 1.6 s and `at_basal_node` from
  1.5 s to 0.7 s.
- [`add_root_info()`](https://daijiang.github.io/rtrees/reference/add_root_info.md)
  finds the basal nodes of all genera and families in one pass over the
  tree: about 0.7 s instead of 60 s for all tips of the plant mega-tree.

### Bug fixes

- A species whose genus has two families in the classification could be
  grafted twice, reported as skipped although it was grafted, and shift
  the tip labels of the species grafted after it.
- Species names with non-ASCII characters (e.g., hybrid signs,
  diacritics) are matched to the mega-tree tips and marked as grafted
  correctly.
- White space around species names is removed: `"Rosa setigera "` became
  `Rosa_setigera_` and was grafted as a new species instead of matching
  `Rosa_setigera`. White space around the genus, family, `close_sp`, and
  `close_genus` columns is removed too.
- Missing species names (`NA` or `""`) are dropped with a warning
  instead of giving a misleading error.
- Fewer than two species (or fewer than two that can be placed on the
  mega-tree) give a clear error instead of an error from ‘castor’ (or
  `NULL` for an empty list).
- An empty `close_genus` (`""`) no longer warns that the genus is not in
  the phylogeny.
- `mc_cores` larger than the number of cores no longer asks for 0
  workers on a machine with a single core.
- Derived trees store `Nnode` as an integer, as
  [`ape::checkValidPhylo()`](https://rdrr.io/pkg/ape/man/checkValidPhylo.html)
  expects.
- A species missing from the mega-tree that matched a subspecies or
  variety tip (`Genus_species_subsp`) could be grafted a second time and
  reported as grafted, instead of simply taking the place of that tip.
- Subspecies tips are matched on the literal species name, so names such
  as `Allium_sp.` no longer match tips such as `Allium_spx_...`.
- `close_genus` works with a user-provided tree when the close genus
  belongs to another family than the species.
- [`get_tree()`](https://daijiang.github.io/rtrees/reference/get_tree.md)
  returns a `multiPhylo` (not `NULL`) for a list of one tree.
- With a user-provided tree, species whose families are all absent from
  the tree are skipped as documented, instead of giving an error from
  ‘tibble’.
- [`get_one_tree()`](https://daijiang.github.io/rtrees/reference/get_one_tree.md)
  works without `taxon`, which is now optional as documented.
- [`get_tree()`](https://daijiang.github.io/rtrees/reference/get_tree.md)
  restores the user’s `future` plan when it ran in parallel.
- With several mega-trees processed one after another,
  [`get_tree()`](https://daijiang.github.io/rtrees/reference/get_tree.md)
  shows the messages about grafted species once, not once per mega-tree,
  and a progress bar over the mega-trees, as it does in parallel.
- `taxa_supported` no longer prints with a `.match.hash` attribute after
  a call of
  [`get_tree()`](https://daijiang.github.io/rtrees/reference/get_tree.md).
- Intergeneric hybrids written `X_Nothogenus_epithet` (or
  `×Nothogenus_...`) belong to their nothogenus. They were all read as
  one genus “X”: in `tree_plant_otl`, 14 hybrids from different families
  formed a genus “X” placed in Orchidaceae, with a basal node near the
  angiosperm root.

### Other changes

- A mega-tree without root information (`tree$genus_family_root`) is
  treated as a user’s tree, so a single user tree no longer needs
  `tree_by_user = TRUE` (as was already the case for a list of trees).
- The `dt` argument of
  [`get_tree()`](https://daijiang.github.io/rtrees/reference/get_tree.md)
  and
  [`get_one_tree()`](https://daijiang.github.io/rtrees/reference/get_one_tree.md),
  and the `use_castor` and `sequential` arguments of
  [`bind_tip()`](https://daijiang.github.io/rtrees/reference/bind_tip.md),
  are deprecated and ignored.
  [`bind_tip()`](https://daijiang.github.io/rtrees/reference/bind_tip.md)
  no longer computes the descendants of the target node, which it did
  not use.
- [`bind_tip()`](https://daijiang.github.io/rtrees/reference/bind_tip.md)
  and
  [`bind_tip_df()`](https://daijiang.github.io/rtrees/reference/bind_tip_df.md)
  give a clear error when `where` is not a tip or node label of the
  tree.
- ‘data.table’ is no longer imported; ‘cli’ and ‘rlang’ (already needed
  by ‘dplyr’ and ‘tibble’) are.
- Tests no longer download mega-trees from GitHub on CRAN; the code for
  several mega-trees is tested with mega-trees bundled with ‘megatrees’.
- Requires ‘megatrees’ 1.0.4 or later, whose plant mega-trees have the
  corrected root information.
- Clear error messages for an unknown `taxon` without a `tree`, a
  mega-tree without branch lengths, and a `tree` that is not a
  phylogeny.
- Uses
  [`parallelly::availableCores()`](https://parallelly.futureverse.org/reference/availableCores.html)
  instead of the deprecated
  [`future::availableCores()`](https://parallelly.futureverse.org/reference/availableCores.html);
  ‘parallelly’ is now imported.
