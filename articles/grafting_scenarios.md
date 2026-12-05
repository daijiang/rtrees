# Grafting scenarios

This vignette shows that the default grafting scenario, `at_basal_node`,
is good enough for most uses, and why a third scenario,
`at_or_above_basal` (equivalent to scenario “S3” of V.PhyloMaker), was
removed from `rtrees` in version 1.0.1. The results are also described
in Li (2023).

To evaluate the effects of where grafted species are placed
(`at_basal_node`, `at_or_above_basal` and `random_below_basal`) on
downstream phylogenetic analyses (specifically, community phylogenetic
diversity and phylogenetic signal of traits), I conducted 1,000
simulations. For each simulation, I randomly sampled 150 species from
the 3,000 tips of a subset tree of megatree
[`megatrees::tree_fish_12k`](https://rdrr.io/pkg/megatrees/man/tree_fish_12k.html).
I used a smaller subset tree (called the megatree hereafter) instead of
the megatree itself to save computational time. For phylogenetic
diversity comparisons, these 150 species form a community assemblage.
For phylogenetic signal, I simulated values of a continuous trait of
these 150 species following a Brownian motion model with sigma of 1. I
then randomly dropped 50 species out of these 150 species from the
megatree (thus we know the ‘true’ phylogeny). I then recreated the
phylogeny of these 150 species by grafting the 50 species back to the
megatree using the different grafting scenarios. For
`random_below_basal`, I generated 200 phylogenies and calculated the
average phylogenetic diversity and phylogenetic signal value to compare
with the other scenarios. I then compared the phylogenetic diversity
values (Faith’s PD, Mean Pairwise Distance MPD, and Mean Nearest Taxon
Distance MNTD) based on different scenarios with the values calculated
based on the ‘true’ phylogeny. Phylogenetic signals were estimated using
the `phytools::phylosig()` function with the method of ‘K’ and ‘lambda’.
The code of the simulations is [on
GitHub](https://github.com/daijiang/rtrees_ms/blob/main/Rcode/grafting_scenarios_simulations.R).

![Effects of different grafting scenarios on results of community
phylogenetic diversity (A-C) and phylogenetic signal of traits (D-E).
Black dashed lines in the larger regression plots represent 1-to-1
relationships (intercept = 0, slope = 1). Nested histograms present the
distributions of differences between estimated values based on the
phylogenies derived with different grafting scenarios and the true
phylogeny.](pd_ps_scenarios.png)

Effects of different grafting scenarios on results of community
phylogenetic diversity (A-C) and phylogenetic signal of traits (D-E).
Black dashed lines in the larger regression plots represent 1-to-1
relationships (intercept = 0, slope = 1). Nested histograms present the
distributions of differences between estimated values based on the
phylogenies derived with different grafting scenarios and the true
phylogeny.

## Reference

Li, D. (2023). rtrees: An R package to assemble phylogenetic trees from
megatrees. *Ecography*, 2023, e06643.
<https://doi.org/10.1111/ecog.06643>
