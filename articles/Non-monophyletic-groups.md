# Non-monophyletic genera and families

If a species is missing from the megatree and the genus of that species
in the megatree is non-monophyletic, where should we bind it to? I can
think about two options to deal with this. The first is to use the most
inclusive MRCA as what `rtrees` uses now. The other is to use the MRCA
of the largest cluster of the genus. In my opinion, if a species is
missing it probably means that we know little about that species; and
the safest option is to bind it to the MRCA of all congeneric species
from the megatree.

To compare these two options, I have created a branch on GitHub
(`largest_cluster`, just a prototype at this moment) to implement the
later option. I then conducted 1,000 simulations. For each simulation, I
randomly sampled 500 species from the 3,000 tips of a subset tree of
megatree
[`megatrees::tree_fish_12k`](https://rdrr.io/pkg/megatrees/man/tree_fish_12k.html).
I used a smaller subset tree (referred as megatree afterhere) instead of
the megatree itself to save computational time. For phylogenetic
diversity comparisons, these 500 species form a community assemblage.
For phylogenetic signal, I simulated values of a continuous trait of
these 500 species following a Browian motion model with sigma of 1. I
then randomly dropped 200 species out of these 500 species from the
megatree (thus we know the ‘true’ phylogeny). I then recreated the
phylogeny of these 500 species by grafting the 200 species back to the
megatree using the two approches to deal with non-monophyletic genera
mentioned above. I then compared the phylogenetic diversity values
(Faith’s PD, Mean Pairwise Distance MPD, and Mean Nearest Taxon Distance
MNTD) based on different scenarios against with the values calculated
based on the ‘true’ phylogeny. Phylogenetic signals were estimated using
the `phytools::phylosig()` function with the method of ‘K’ and ‘lambda’.
The simulation codes can be found
[here](https://github.com/daijiang/rtrees_ms/blob/main/Rcode/monophyletic_simulation.R).

From the results, we can see that these two approaches give similar
results (both have slopes of ~1 when regressed with ‘true’ values). As
for phylogenetic diversity, what we care is the relative values
comparing with other communities in most cases. Therefore, the slopes,
instead of the absolute differences between estimated values and ‘true’
values (histograms in Fig. 1 A-C), are the most important thing. These
results suggested that the current approach (inclusive) to graft species
to non-monophyletic group works well and there is no significant benefit
gained with the largest cluster approach.

Therefore, I decided to not implement the second option in the main
branch to make it simpler for users.

![Effects of different approches to graft species to non-monophyletic
genera on phylogenetic diversity. Black dashed lines represent 1-to-1
relationships (intercept = 0, slope = 1). These results suggested that
the current approach (inclusive) to graft species to non-monophyletic
group works well and there is no significant benefit gained with the
largest cluster approach.](monophyletic.png)

Effects of different approches to graft species to non-monophyletic
genera on phylogenetic diversity. Black dashed lines represent 1-to-1
relationships (intercept = 0, slope = 1). These results suggested that
the current approach (inclusive) to graft species to non-monophyletic
group works well and there is no significant benefit gained with the
largest cluster approach.

## Non-monophyletic families

Li (2023, *Ecography*, <https://doi.org/10.1111/ecog.06643>) describes
the rule above, the most inclusive MRCA, for both genera and families.
Since `rtrees` 2.1.0, families have one exception. A family’s basal node
is where species without any congeneric species in the megatree are
grafted, so it can be pushed far too deep by a few tips sitting among
many tips of other families. Such tips are errors in the classification
or in the megatree, not biology: a homonym, a misclassified genus, or a
tip misplaced in the source tree. For example, in
[`megatrees::tree_plant_otl`](https://rdrr.io/pkg/megatrees/man/tree_plant_otl.html)
the single tip *Nuttallia rhizomata*, a Loasaceae species whose genus
name is also a Rosaceae genus, made the most inclusive MRCA of Rosaceae
the 123.7 Ma node shared with Loasaceae and many other families; without
it, the Rosaceae basal node is at 94.6 Ma. In
[`megatrees::tree_plant_Carruthers`](https://rdrr.io/pkg/megatrees/man/tree_plant_Carruthers.html),
one misplaced tip, *Ilex metabaptista*, moved the Aquifoliaceae basal
node from 17.3 to 144.4 Ma.

[`add_root_info()`](https://daijiang.github.io/rtrees/reference/add_root_info.md)
therefore leaves out such stray tips by default
(`ignore_stray_tips = TRUE`) when finding the basal node of a family. A
tip is left out only when at most 2 tips (or 1% of the family’s tips, if
more) sit outside the clade holding all other tips of the family, and
leaving them out removes at least 20 times as many tips of other groups
from that clade. A small but genuine early-diverging lineage of a family
is never left out, as it does not bring tips of other families into the
clade. Genera are not affected: their basal node is always the most
inclusive MRCA of all their species.

The plant megatrees of `megatrees` 1.0.4 or later were prepared this
way; their stray tips are listed in
`attr(tree$genus_family_root, "stray_tips")`. To use the most inclusive
MRCA for families instead, as in Li (2023), rebuild the root information
of the megatree and pass it to
[`get_tree()`](https://daijiang.github.io/rtrees/reference/get_tree.md):

``` r

tree <- megatrees::tree_plant_otl
tree$genus_family_root <- NULL
tree <- add_root_info(tree,
  classification = subset(rtrees::classifications, taxon == "plant"),
  ignore_stray_tips = FALSE
)
get_tree(sp_list, tree = tree, taxon = "plant")
```
