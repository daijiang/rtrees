# Basic check of a species list before deriving a phylogeny

Reports, for each species, where
[`get_tree()`](https://daijiang.github.io/rtrees/reference/get_tree.md)
would place it on the mega-tree (already in it, grafted at genus or
family level, or skipped), and flags names that look unusual. Nothing is
changed: use it to find names to fix before calling
[`get_tree()`](https://daijiang.github.io/rtrees/reference/get_tree.md).

## Usage

``` r
check_sp_list(
  sp_list,
  tree,
  taxon = NULL,
  fish_tree = c("timetree", "all-taxon"),
  mammal_tree = c("vertlife", "phylacine"),
  bee_tree = c("maximum-likelihood", "bootstrap"),
  plant_tree = c("tree_plant_otl", "tree_plant_Carruthers", "tree_plant_n100_Carruthers")
)
```

## Arguments

- sp_list:

  A character vector or a data frame with at least three columns:
  species, genus, family. Species column holds the species for which we
  want to have a phylogeny. It can also have two optional columns:
  close_sp and close_genus. We can specify the closest species/genus of
  the species based on expert knowledge. If specified, the new species
  will be grafted to that particular location.

  It can also be a string vector if `taxon` is specified. Though it
  probably is a better idea to prepare your data frame with
  [`sp_list_df()`](https://daijiang.github.io/rtrees/reference/sp_list_df.md).
  The string vector can also have the same format as that required by
  Phylomatic (i.e., family/genus/genus_sp).

- tree:

  A mega-tree (`phylo`), or a set of mega-trees (`multiPhylo`), in which
  case the first one is used. If missing, the default mega-tree of
  `taxon` is used, as in
  [`get_tree()`](https://daijiang.github.io/rtrees/reference/get_tree.md).

- taxon:

  The taxon of species in the `sp_list`. Currently, can be `amphibian`,
  `bee`, `bird`, `butterfly`, `fish`, `mammal`, `plant`, `reptile`, or
  `shark_ray` (see
  [taxa_supported](https://daijiang.github.io/rtrees/reference/taxa_supported.md)).

- fish_tree:

  Which fish tree do you want to use? If it is "timetree" (default), it
  will be the smaller time tree with 11638 species that all have
  sequence data; if it is "all-taxon", then it will be the 100 larger
  posterior phylogenies with 31516 species.

- mammal_tree:

  Which set of mammal trees to use? If it is "vertlife" (default), then
  100 randomly selected posterior phylogenies provided by Vertlife will
  be used; if it is "phylacine", then 100 randomly selected posterior
  phylogenies provided by PHYLACINE will be used.

- bee_tree:

  Which bee tree to use? If it is "maximum-likelihood" (default), the a
  single maximum likelihood tree will be used. If it is "bootstrap",
  then a set of 100 randomly selected posterior phylogenies will be
  used. All trees are provided by the [Bee Tree of
  Life](http://beetreeoflife.org).

- plant_tree:

  Which plant tree to use? If `"tree_plant_otl"` (default), the Smith
  and Brown (2018) tree is used. If `"tree_plant_Carruthers"`, the
  single best-scoring tree from Carruthers et al. (2026) is used. If
  `"tree_plant_n100_Carruthers"`, 100 randomly selected posterior
  phylogenies from Carruthers et al. (2026) are downloaded and used
  (large file, ~135 MB, cached after first use).

## Value

A tibble with one row per element of `sp_list` and columns:

- `input`: the name as given;

- `species`, `genus`, `family`: the name as used by
  [`get_tree()`](https://daijiang.github.io/rtrees/reference/get_tree.md),
  its genus, and its family (from `sp_list` or from
  [classifications](https://daijiang.github.io/rtrees/reference/classifications.md));

- `placement`: `"in the megatree"`,
  `"in the megatree as a subspecies or variety"` (the species takes the
  place of such a tip), `"to graft at genus level"`,
  `"to graft at family level"`, `"to skip: family unknown"`,
  `"to skip: family not in the megatree"`, or `"missing name"`;

- `note`: possible problems with the name: no epithet, unusual
  characters, unusual capitalization, a qualifier such as `sp.`, `cf.`,
  or `aff.`, or a duplicated name; `NA` if none.

A summary is printed as a message.

The placement is a prediction based on the genera and families of the
mega-tree; it ignores the `close_sp` and `close_genus` columns.

## Checking species names is up to the user

rtrees matches species names exactly, after removing white space around
them, replacing spaces by underscores, and capitalizing the first
letter. It does not correct misspelled names or resolve synonyms. A name
that does not match a tip of the mega-tree, for example because of a
typo or because the mega-tree uses another name for the species, is
treated as a species missing from the mega-tree: it is grafted next to
its genus or family, or skipped. It is therefore the user's
responsibility to check and standardize the species names (e.g., against
the taxonomy used by the mega-tree) before deriving a phylogeny. This
function only does a basic check to help with that.

## Examples

``` r
check_sp_list(
  c("Serrasalmus geryi", "Careproctus_reinhardti", "Gobiomorphus_coxi",
    "Periophthalmus sp.", "Fakegenus_novus"),
  taxon = "fish"
)
#> Checked 5 names against a mega-tree of 11638 tips:
#> • 2 in the megatree
#> • 2 to graft at genus level
#> • 1 to skip: family unknown
#> ! 1 name with notes (column note).
#> ℹ Names are matched exactly; misspelled names and synonyms are not recognized
#>   (see `?rtrees::check_sp_list()`).
#> # A tibble: 5 × 6
#>   input                  species                genus     family placement note 
#>   <chr>                  <chr>                  <chr>     <chr>  <chr>     <chr>
#> 1 Serrasalmus geryi      Serrasalmus_geryi      Serrasal… Serra… in the m… NA   
#> 2 Careproctus_reinhardti Careproctus_reinhardti Careproc… Lipar… in the m… NA   
#> 3 Gobiomorphus_coxi      Gobiomorphus_coxi      Gobiomor… Eleot… to graft… NA   
#> 4 Periophthalmus sp.     Periophthalmus_sp.     Periopht… Gobii… to graft… qual…
#> 5 Fakegenus_novus        Fakegenus_novus        Fakegenus NA     to skip:… NA   
```
