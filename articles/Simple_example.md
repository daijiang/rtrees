# Simple example

This vignette shows how to get a phylogeny for a list of species with
`rtrees`. The main function is
[`rtrees::get_tree()`](https://daijiang.github.io/rtrees/reference/get_tree.md);
type
[`?rtrees::get_tree`](https://daijiang.github.io/rtrees/reference/get_tree.md)
in the R console to see all its options.

## A phylogeny from a mega-tree

To get a phylogeny for a list of species from one of the mega-trees
provided by the `megatrees` package:

``` r

# create a species list
species <- c('Meliosma laui', 'Acer cordatum', 'Fraxinus mandshurica',
            'Ormosia pinnata', 'Aglaia dasyclada', 'Sphagnum_subnitens',
            'Stephanomeria_cichoriacea', 'Taraxacum_schroeterianum',
            'Humiria_balsamifera', 'Salix_cinerea', 'Floerkea_proserpinacoides')
# get a phylogeny
sp_tree <- rtrees::get_tree(sp_list = species, taxon = 'plant')
#> 5 species added at genus level (*).
#> 1 species added at family level (**).
#> 1 species skipped, as the mega-tree has no species of its family:
#> "Sphagnum_subnitens".
#> ℹ If the family is unknown or wrong, give it in a family column of `sp_list`
#>   (see `sp_list_df()`).
```

Species names can have either a space or an underscore between genus and
epithet; spaces are replaced by underscores. Without a mega-tree given
by `tree =`, `taxon =` must be one of the supported groups:

``` r

rtrees::taxa_supported
#> [1] "amphibian" "bird"      "fish"      "mammal"    "plant"     "reptile"  
#> [7] "shark_ray" "bee"       "butterfly"
```

For plants, the default mega-tree is
[`megatrees::tree_plant_otl`](https://rdrr.io/pkg/megatrees/man/tree_plant_otl.html)
(Smith & Brown 2018); use `plant_tree = "tree_plant_Carruthers"` for the
tree of Carruthers et al. (2026), or
`plant_tree = "tree_plant_n100_Carruthers"` for 100 of its posterior
trees.

[`rtrees::get_tree()`](https://daijiang.github.io/rtrees/reference/get_tree.md)
reports how many species were grafted at genus level (onto the basal
node of their genus) and at family level (onto the basal node of their
family, when the mega-tree has no species of their genus), and which
species were skipped because the mega-tree has no species of their
family. Here, the skipped species is a moss: the mega-tree has no
species of Sphagnaceae.

With `show_grafted = TRUE`, the tip labels of grafted species end with
`*` (grafted at genus level) or `**` (at family level);
[`rtrees::rm_stars()`](https://daijiang.github.io/rtrees/reference/rm_stars.md)
removes them. Either way, the grafting status of every species is saved
with the phylogeny:

``` r

rtrees::get_graft_status(sp_tree)
#> # A tibble: 11 × 3
#>    tip_label                 species                   status                   
#>    <chr>                     <chr>                     <chr>                    
#>  1 Taraxacum_schroeterianum  Taraxacum_schroeterianum  existing species in the …
#>  2 Stephanomeria_cichoriacea Stephanomeria_cichoriacea existing species in the …
#>  3 Salix_cinerea             Salix_cinerea             existing species in the …
#>  4 Humiria_balsamifera       Humiria_balsamifera       existing species in the …
#>  5 Floerkea_proserpinacoides Floerkea_proserpinacoides grafted at family level  
#>  6 Meliosma_laui             Meliosma_laui             grafted at genus level   
#>  7 Acer_cordatum             Acer_cordatum             grafted at genus level   
#>  8 Fraxinus_mandshurica      Fraxinus_mandshurica      grafted at genus level   
#>  9 Ormosia_pinnata           Ormosia_pinnata           grafted at genus level   
#> 10 Aglaia_dasyclada          Aglaia_dasyclada          grafted at genus level   
#> 11 NA                        Sphagnum_subnitens        skipped as no co-family …
```

By default (`scenario = "at_basal_node"`), species are grafted onto the
basal node of their genus or family. With
`scenario = "random_below_basal"`, they are grafted onto a node selected
at random at or below that basal node; run it several times to get a set
of phylogenies. See
[`vignette("grafting_scenarios", package = "rtrees")`](https://daijiang.github.io/rtrees/articles/grafting_scenarios.md)
for how the two compare.

## Telling `rtrees` where to graft a species

If you know more about where a missing species belongs, give `sp_list`
as a data frame with a `close_sp` column (the species is grafted as the
sister of that species) or a `close_genus` column (the species is
grafted as a species of that genus, e.g. for a genus missing from the
mega-tree):

``` r

sp_df <- data.frame(
  species = c("Acer_rubrum", "Acer_saccharum", "Acer_novus",
              "Fraxinus_americana", "Novogenus_sp"),
  genus = c("Acer", "Acer", "Acer", "Fraxinus", "Novogenus"),
  family = c("Sapindaceae", "Sapindaceae", "Sapindaceae", "Oleaceae", "Oleaceae"),
  close_sp = c(NA, NA, "Acer_rubrum", NA, NA),
  close_genus = c(NA, NA, NA, NA, "Fraxinus")
)
sp_tree_close <- rtrees::get_tree(sp_list = sp_df, taxon = 'plant', show_grafted = TRUE)
#> 2 species added at genus level (*).
plot(sp_tree_close)
```

![](Simple_example_files/figure-html/unnamed-chunk-5-1.png)

A data frame with `species`, `genus` and `family` columns is also the
way to give the family of genera that are not in the classification of
`rtrees`
([`rtrees::classifications`](https://daijiang.github.io/rtrees/reference/classifications.md)).
[`rtrees::sp_list_df()`](https://daijiang.github.io/rtrees/reference/sp_list_df.md)
creates such a data frame from a vector of species names.

## Using your own phylogeny

If you already have a phylogeny for most of your species, use it as the
mega-tree with `tree =` and `tree_by_user = TRUE`. Here, the phylogeny
generated above stands for a phylogeny that we already have:

``` r

more_sp_to_add <- c('Ormosia_sp.', 'Fraxinus_americana')
new_species <- c(species, more_sp_to_add)
sp_tree_2 <- rtrees::get_tree(sp_list = new_species, tree = sp_tree,
                              taxon = 'plant', tree_by_user = TRUE)
#> Not all genera of the species are in `tree`; their species are grafted at
#> family level.
#> 2 species added at genus level (*).
#> 1 species skipped, as the mega-tree has no species of its family:
#> "Sphagnum_subnitens".
#> ℹ If the family is unknown or wrong, give it in a family column of `sp_list`
#>   (see `sp_list_df()`).
```

As one genus (*Sphagnum*) is not in this phylogeny, `taxon` is needed to
get the family of the species from the classification of `rtrees`; this
requires the taxonomic group to be one of those supported. If all genera
of the species list are in the phylogeny, `taxon` is not needed:

``` r

# remove Sphagnum_subnitens so that all genera are in the phylogeny
new_species_all_in <- setdiff(new_species, 'Sphagnum_subnitens')
sp_tree_3 <- rtrees::get_tree(sp_list = new_species_all_in, tree = sp_tree,
                              tree_by_user = TRUE)
#> 2 species added at genus level (*).
```

For a large phylogeny that you will use many times, prepare it once with
[`rtrees::add_root_info()`](https://daijiang.github.io/rtrees/reference/add_root_info.md)
and a classification of all its genera. It then works like the
mega-trees of `megatrees`: use it with `tree =` and leave
`tree_by_user = FALSE`.

## A set of posterior mega-trees

[`rtrees::get_tree()`](https://daijiang.github.io/rtrees/reference/get_tree.md)
works the same way with a set of mega-trees (class `multiPhylo`), such
as the 100 posterior trees used by default for birds, amphibians,
mammals, reptiles, and sharks and rays. The result is a `multiPhylo`
with one phylogeny per mega-tree. The posterior trees are downloaded
from GitHub the first time they are used (this requires the `piggyback`
package) and cached for later use.

``` r

bird_species <- c('Brachypteryx_major', 'Asthenes_perijana', 'Ciridops_anna',
                  'Leiothlypis_ruficapilla', 'Reinwardtoena_reinwardti',
                  'Garrulax_caerulatus', 'Buteo_rufofuscus', 'Sylvia_mystacea',
                  'Telophorus_viridis', 'Trachyphonus_darnaudii')
sp_tree_4 <- rtrees::get_tree(sp_list = bird_species, taxon = 'bird')
#> Downloading tree_bird_n100.rda (~18 MB) to local cache...
#> ⠙ 2 items, page 1 | 2ms
#> 3 species added at genus level (*).
#> 2 species added at family level (**).
```

``` r

sp_tree_4
#> 100 phylogenetic trees
```

By default (`mc_cores = 1`), the mega-trees are processed one after
another, which takes a few seconds for 100 trees and a short species
list. For many trees and long species lists, use several cores,
e.g. `mc_cores = parallelly::availableCores() - 2` to leave two cores
for other tasks; starting the parallel workers takes a few seconds
itself.

## References

Carruthers, T., Baker, W. J., Eiserhardt, W. L., Forest, F., Zuntini, A.
R., Miller, J. T., & Smith, S. A. (2026). A large phylogenetic tree for
euphyllophytes. *Applications in Plant Sciences*, e70092.
<https://doi.org/10.1002/aps3.70092>

Smith, S. A., & Brown, J. W. (2018). Constructing a broadly inclusive
seed plant phylogeny. *American Journal of Botany*, 105(3), 302–314.
<https://doi.org/10.1002/ajb2.1019>
