# rtrees 2.1.0

## Breaking changes

* The graft status of species already in the mega-tree is now spelled
  "existing species in the megatree" (it was "exisiting ..."). Code that
  matches on this text needs updating.
* `get_tree()` now processes a list of mega-trees one after another by
  default (`mc_cores = 1`). Starting parallel workers takes a few seconds, so
  set `mc_cores` higher only for many trees or long species lists, e.g.
  `mc_cores = parallelly::availableCores() - 2`.

## Speed

Apart from the bug fixes below, results are identical to rtrees 2.0.3,
including `random_below_basal` with the same random seed.

* Grafting species onto a mega-tree no longer slows down as the mega-tree gets
  larger. For 3,000 species on the plant mega-tree, `random_below_basal` went
  from 29 s to 1.6 s and `at_basal_node` from 1.5 s to 0.7 s.
* `add_root_info()` finds the basal nodes of all genera and families in one
  pass over the tree: about 0.7 s instead of 60 s for all tips of the plant
  mega-tree.

## Bug fixes

* A species missing from the mega-tree that matched a subspecies or variety
  tip (`Genus_species_subsp`) could be grafted a second time and reported as
  grafted, instead of simply taking the place of that tip.
* Subspecies tips are matched on the literal species name, so names such as
  `Allium_sp.` no longer match tips such as `Allium_spx_...`.
* `close_genus` works with a user-provided tree when the close genus belongs
  to another family than the species.
* `get_tree()` returns a `multiPhylo` (not `NULL`) for a list of one tree.
* `get_one_tree()` works without `taxon`, which is now optional as documented.
* `get_tree()` restores the user's `future` plan when it ran in parallel.

## Other changes

* Clear error messages for an unknown `taxon` without a `tree`, a mega-tree
  without branch lengths, and a `tree` that is not a phylogeny.
* Uses `parallelly::availableCores()` instead of the deprecated
  `future::availableCores()`; 'parallelly' is now imported.
