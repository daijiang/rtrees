# Changelog

## rtrees 2.1.0

### Breaking changes

- The graft status of species already in the mega-tree is now spelled
  “existing species in the megatree” (it was “exisiting …”). Code that
  matches on this text needs updating.
- [`get_tree()`](https://daijiang.github.io/rtrees/reference/get_tree.md)
  now processes a list of mega-trees one after another by default
  (`mc_cores = 1`). Starting parallel workers takes a few seconds, so
  set `mc_cores` higher only for many trees or long species lists, e.g.
  `mc_cores = parallelly::availableCores() - 2`.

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

Apart from the bug fixes below, results are identical to rtrees 2.0.3,
including `random_below_basal` with the same random seed.

- Grafting species onto a mega-tree no longer slows down as the
  mega-tree gets larger. For 3,000 species on the plant mega-tree,
  `random_below_basal` went from 29 s to 1.6 s and `at_basal_node` from
  1.5 s to 0.7 s.
- [`add_root_info()`](https://daijiang.github.io/rtrees/reference/add_root_info.md)
  finds the basal nodes of all genera and families in one pass over the
  tree: about 0.7 s instead of 60 s for all tips of the plant mega-tree.

### Bug fixes

- A species missing from the mega-tree that matched a subspecies or
  variety tip (`Genus_species_subsp`) could be grafted a second time and
  reported as grafted, instead of simply taking the place of that tip.
- Subspecies tips are matched on the literal species name, so names such
  as `Allium_sp.` no longer match tips such as `Allium_spx_...`.
- `close_genus` works with a user-provided tree when the close genus
  belongs to another family than the species.
- [`get_tree()`](https://daijiang.github.io/rtrees/reference/get_tree.md)
  returns a `multiPhylo` (not `NULL`) for a list of one tree.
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
