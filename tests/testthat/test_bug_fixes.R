# Small user-provided trees used across multiple tests below.
# rosaceae_tree: ultrametric, 5 tips, 2 genera (Rosa, Rubus)
rosaceae_tree = ape::read.tree(text = paste0(
  "(((Rosa_setigera:3.4,Rosa_arkansana:3.4):2.0,",
  "Rosa_acicularis:5.4):5.0,",
  "(Rubus_odoratus:4.0,Rubus_parviflorus:4.0):6.4);"
))
rosaceae_tree$node.label = paste0("N", seq_len(ape::Nnode(rosaceae_tree)))

# tiny_tree: 3 tips across 2 families; Sabiaceae has only 1 member
tiny_tree = ape::read.tree(text = paste0(
  "((Rosa_setigera:3.4,Rosa_arkansana:3.4):5.0,",
  "Meliosma_oldenburgii:8.4);"
))
tiny_tree$node.label = paste0("N", seq_len(ape::Nnode(tiny_tree)))

# -----------------------------------------------------------------------
# Bug 2 (lines 186, 206, 208): close_sp for a genus not yet in the tree
#   Before: isTRUE() missing at line 186 caused logical(0) crash; root_time
#   stored branch.length instead of node age; idx_row not updated after
#   tibble::add_row() so n_spp stayed at 1 for subsequent congenerics.
# -----------------------------------------------------------------------

test_that("close_sp for new genus (at_basal_node) does not crash and produces valid tree", {
  sp = tibble::tibble(
    species     = c("Rosa_setigera", "Rosa_arkansana", "Rosa_acicularis",
                    "Rubus_odoratus", "Rubus_parviflorus", "Novus_sp1"),
    genus       = c("Rosa", "Rosa", "Rosa", "Rubus", "Rubus", "Novus"),
    family      = rep("Rosaceae", 6),
    close_sp    = c(NA, NA, NA, NA, NA, "Rosa_acicularis"),
    close_genus = rep(NA_character_, 6)
  )
  tt = suppressMessages(suppressWarnings(
    get_tree(sp, tree = rosaceae_tree, taxon = "plant",
             scenario = "at_basal_node", tree_by_user = TRUE)
  ))
  expect_s3_class(tt, "phylo")
  expect_equal(ape::Ntip(tt), nrow(sp))
  expect_false(any(tt$edge.length < -1e-8))
  expect_false(any(is.nan(tt$edge.length) | is.na(tt$edge.length)))
})

test_that("close_sp for new genus + random_below_basal (3 congenerics) produces valid tree", {
  # Novus_sp1 introduced via close_sp; Novus_sp2 and Novus_sp3 are then
  # grafted normally and exercise the root_time lookup on line 232.
  sp = tibble::tibble(
    species     = c("Rosa_setigera", "Rosa_arkansana", "Rosa_acicularis",
                    "Rubus_odoratus", "Rubus_parviflorus",
                    "Novus_sp1", "Novus_sp2", "Novus_sp3"),
    genus       = c("Rosa", "Rosa", "Rosa", "Rubus", "Rubus",
                    "Novus", "Novus", "Novus"),
    family      = rep("Rosaceae", 8),
    close_sp    = c(NA, NA, NA, NA, NA, "Rosa_acicularis", NA, NA),
    close_genus = rep(NA_character_, 8)
  )
  set.seed(1)
  tt = suppressMessages(suppressWarnings(
    get_tree(sp, tree = rosaceae_tree, taxon = "plant",
             scenario = "random_below_basal", tree_by_user = TRUE)
  ))
  expect_s3_class(tt, "phylo")
  expect_equal(ape::Ntip(tt), nrow(sp))
  expect_false(any(tt$edge.length < -1e-8))
  expect_false(any(is.nan(tt$edge.length) | is.na(tt$edge.length)))
  expect_true(ape::is.ultrametric(tt, tol = 1e-4))
})

# -----------------------------------------------------------------------
# Bug 3 (lines 260-261): when a family has exactly 1 tip and a new genus is
#   grafted there, root_node and root_time were set equal to basal_node and
#   basal_time. On random_below_basal for a 3rd congeneric, the difference
#   root_time - basal_time was 0, giving sum(bls) == 0 and division by zero.
# -----------------------------------------------------------------------

test_that("family with 1 member + new genus + random_below_basal does not divide by zero", {
  sp = tibble::tibble(
    species = c("Rosa_setigera", "Rosa_arkansana",
                "Meliosma_oldenburgii",
                "Sabia_sp1", "Sabia_sp2", "Sabia_sp3"),
    genus   = c("Rosa", "Rosa", "Meliosma", "Sabia", "Sabia", "Sabia"),
    family  = c("Rosaceae", "Rosaceae", "Sabiaceae",
                "Sabiaceae", "Sabiaceae", "Sabiaceae")
  )
  set.seed(2)
  tt = suppressMessages(suppressWarnings(
    get_tree(sp, tree = tiny_tree, taxon = "plant",
             scenario = "random_below_basal", tree_by_user = TRUE)
  ))
  expect_s3_class(tt, "phylo")
  expect_equal(ape::Ntip(tt), nrow(sp))
  expect_false(any(tt$edge.length < -1e-8))
  expect_false(any(is.nan(tt$edge.length) | is.na(tt$edge.length)))
  expect_true(ape::is.ultrametric(tt, tol = 1e-4))
})

test_that("family with 1 member + new genus + at_basal_node still works", {
  sp = tibble::tibble(
    species = c("Rosa_setigera", "Rosa_arkansana",
                "Meliosma_oldenburgii",
                "Sabia_sp1", "Sabia_sp2"),
    genus   = c("Rosa", "Rosa", "Meliosma", "Sabia", "Sabia"),
    family  = c("Rosaceae", "Rosaceae", "Sabiaceae", "Sabiaceae", "Sabiaceae")
  )
  tt = suppressMessages(suppressWarnings(
    get_tree(sp, tree = tiny_tree, taxon = "plant",
             scenario = "at_basal_node", tree_by_user = TRUE)
  ))
  expect_s3_class(tt, "phylo")
  expect_equal(ape::Ntip(tt), nrow(sp))
  expect_false(any(tt$edge.length < -1e-8))
})

# -----------------------------------------------------------------------
# Bug 5 (line 360): the ultrametric correction `branch.length - ages_diff`
#   could produce negative branch lengths when a tip is farther from the
#   root than the median. The fix wraps the correction in pmax(0, ...).
# -----------------------------------------------------------------------

test_that("ultrametric correction never produces negative branch lengths", {
  sp = tibble::tibble(
    species = c("Carya_alba", "Carya_cordiformis", "Meliosma_laui",
                "Acer_cordatum", "Fraxinus_mandshurica", "Ormosia_pinnata"),
    genus   = c("Carya", "Carya", "Meliosma", "Acer", "Fraxinus", "Ormosia"),
    family  = c("Juglandaceae", "Juglandaceae", "Sabiaceae",
                "Sapindaceae", "Oleaceae", "Fabaceae")
  )
  tt = suppressMessages(get_tree(sp, taxon = "plant", scenario = "at_basal_node"))
  expect_false(any(tt$edge.length < -1e-8))

  set.seed(42)
  tt_rbb = suppressMessages(get_tree(sp, taxon = "plant", scenario = "random_below_basal"))
  expect_false(any(tt_rbb$edge.length < -1e-8))
  expect_true(ape::is.ultrametric(tt_rbb, tol = 1e-4))
})

test_that("random_below_basal output is ultrametric when megatree is ultrametric", {
  set.seed(7)
  tt = suppressMessages(
    get_tree(test_plant_list, taxon = "plant", scenario = "random_below_basal")
  )
  expect_s3_class(tt, "phylo")
  expect_false(any(tt$edge.length < -1e-8))
  expect_true(ape::is.ultrametric(tt, tol = 1e-4))
})

# -----------------------------------------------------------------------
# graft_status: returned tibble must have correct columns and cover all
# species regardless of grafting outcome.
# -----------------------------------------------------------------------

test_that("get_graft_status returns correct structure", {
  tt = suppressMessages(
    get_tree(test_plant_list, taxon = "plant", scenario = "at_basal_node")
  )
  gs = get_graft_status(tt)
  expect_s3_class(gs, "data.frame")
  expect_true(all(c("tip_label", "species", "status") %in% names(gs)))
  # all requested species must appear in graft_status
  expect_true(all(test_plant_list$species %in% gs$species))
  # status values must be from the known set
  valid_status = c("grafted at genus level", "grafted at family level",
                   "existing species in the megatree",
                   "skipped as no co-family in the megatree")
  expect_true(all(gs$status %in% valid_status))
})

# -----------------------------------------------------------------------
# Bug: a genus listed under two families in the classification database
#   `sp_list_df()` left-joins by genus, so such a genus returned two rows per
#   species. get_one_tree() then grafted the species once per row, which
#   produced duplicated tips when both families were in the mega-tree,
#   reported the species as having no co-family species while it had in fact
#   been grafted, and made the trailing-* join return more rows than tips,
#   silently shifting the labels of every grafted tip after the first
#   duplicate onto the wrong branch.
# -----------------------------------------------------------------------

test_that("classifications has exactly one family per genus in every taxon", {
  expect_false(any(duplicated(rtrees::classifications[, c("taxon", "genus")])))
})

test_that("sp_list_df returns one row per species", {
  sp = c("Muscari_armeniacum", "Phacelia_purshii", "Salsola_tragus",
         "Viburnum_rafinesqueanum", "Prosartes_hookeri", "Thesium_alpinum",
         "Senegalia_greggii", "Buchnera_americana")
  out = sp_list_df(sp, taxon = "plant")
  expect_equal(nrow(out), length(sp))
  expect_false(any(duplicated(out$species)))
})

# Novus has no congener in the tree, so it is grafted at family level, and both
# of its candidate families are represented. Before the fix it was grafted once
# per family and came out with two tips. Muscari/Asparagaceae+Hyacinthaceae was
# the real-world instance; this is the same shape on a tree we control.
dup_family_sp = tibble::tibble(
  species = c("Rosa_setigera", "Rosa_arkansana", "Rosa_acicularis",
              "Rubus_odoratus", "Rubus_parviflorus", "Novus_sp1", "Novus_sp1"),
  genus   = c("Rosa", "Rosa", "Rosa", "Rubus", "Rubus", "Novus", "Novus"),
  family  = c(rep("Rosaceae", 3), rep("Rubaceae", 2), "Rosaceae", "Rubaceae")
)

test_that("a species with two candidate families is grafted exactly once", {
  tt = suppressMessages(suppressWarnings(
    get_tree(dup_family_sp, tree = rosaceae_tree, taxon = "plant",
             show_grafted = TRUE, tree_by_user = TRUE)
  ))
  labs = rm_stars(tt)$tip.label
  expect_false(any(duplicated(labs)))
  expect_equal(sum(labs == "Novus_sp1"), 1)
  expect_setequal(labs, unique(dup_family_sp$species))
  expect_equal(ape::Ntip(tt), length(unique(dup_family_sp$species)))
})

test_that("graft_status agrees with the tip labels and covers every species", {
  tt = suppressMessages(suppressWarnings(
    get_tree(dup_family_sp, tree = rosaceae_tree, taxon = "plant",
             show_grafted = TRUE, tree_by_user = TRUE)
  ))
  gs = tt$graft_status
  expect_setequal(gs$species, unique(dup_family_sp$species))
  expect_false(any(duplicated(gs$species)))
  # every tip the tree marks as grafted is recorded as grafted, and vice versa
  expect_equal(sum(grepl("\\*$", tt$tip.label)),
               sum(gs$status != "existing species in the megatree"))
  expect_equal(gs$status[gs$species == "Novus_sp1"], "grafted at family level")
})

test_that("a grafted tip keeps its own label instead of a neighbour's", {
  # the trailing-* step used a join that could return more rows than tips,
  # which shifted every later grafted label onto the wrong branch
  sp = dplyr::bind_rows(
    dup_family_sp,
    tibble::tibble(species = "Rosa_novum", genus = "Rosa", family = "Rosaceae")
  )
  tt = suppressMessages(suppressWarnings(
    get_tree(sp, tree = rosaceae_tree, taxon = "plant",
             show_grafted = TRUE, tree_by_user = TRUE)
  ))
  labs = rm_stars(tt)$tip.label
  expect_setequal(labs, unique(sp$species))
  # the grafted species sits with its own congeners, not with the species that
  # happens to precede it in the grafting order
  i = match("Rosa_novum", labs)
  par = tt$edge[match(i, tt$edge[, 2]), 1]
  sis = setdiff(labs[intersect(tt$edge[tt$edge[, 1] == par, 2], seq_along(labs))],
                "Rosa_novum")
  expect_true(any(grepl("^Rosa_", sis)))
})

# -----------------------------------------------------------------------
# Bug: `%fin%` (fastmatch) compares the string encoding flag, base match()
#   does not. A species name holding a non-ASCII character therefore failed
#   to match a byte-identical tip label that was not flagged UTF-8, so the
#   trailing * was never appended and graft_status reported the species as
#   already present in the mega-tree.
# -----------------------------------------------------------------------

test_that("species names with non-ASCII characters are marked as grafted", {
  hybrid = "Rosa_×_hybrida" # UTF-8 flagged, as read from an .rds
  sp = tibble::tibble(
    species = c("Rosa_setigera", "Rosa_arkansana", "Rubus_odoratus", hybrid),
    genus   = c("Rosa", "Rosa", "Rubus", "Rosa"),
    family  = rep("Rosaceae", 4)
  )
  tt = suppressMessages(suppressWarnings(
    get_tree(sp, tree = rosaceae_tree, taxon = "plant",
             show_grafted = TRUE, tree_by_user = TRUE)
  ))
  expect_true(paste0(hybrid, "*") %in% tt$tip.label)
  gs = tt$graft_status
  expect_equal(gs$status[gs$species == hybrid], "grafted at genus level")
})

# -----------------------------------------------------------------------
# A species missing from the tree takes the place of one of its subspecies
# tips (genus_sp_subsp). The rename was made in place on tree$tip.label,
# whose cached fastmatch hash could then go stale (depending on whether R
# copied the vector): the renamed tip was ignored, the species was grafted a
# second time and reported as grafted.
# The prefix was also matched as a regex, so "Allium_sp." matched
# "Allium_spx_...".
# -----------------------------------------------------------------------

test_that("a species takes the place of its subspecies tip instead of being grafted", {
  tr = ape::read.tree(text = paste0(
    "(((Rosa_setigera:3.4,Rosa_arkansana_sub1:3.4):5.0,Rosa_acicularis:8.4):2.0,",
    "(Rubus_odoratus:4.0,Rubus_parviflorus:4.0):6.4);"))
  tt = suppressMessages(suppressWarnings(
    get_tree(c("Rosa_setigera", "Rosa_arkansana"), tree = tr, tree_by_user = TRUE)
  ))
  gs = tt$graft_status
  expect_equal(gs$status[gs$species == "Rosa_arkansana"],
               "existing species in the megatree")
  # it is the former subspecies tip, so the original topology is kept
  expect_equal(ape::cophenetic.phylo(tt)["Rosa_setigera", "Rosa_arkansana"], 6.8)
})

test_that("subspecies matching uses a literal prefix, not a regex", {
  tr = ape::read.tree(text = paste0(
    "((Allium_spx_y:1,Allium_cepa:1):1,Acer_rubrum:2);"))
  tt = suppressMessages(suppressWarnings(
    get_tree(c("Allium_sp.", "Acer_rubrum"), tree = tr, tree_by_user = TRUE)
  ))
  gs = tt$graft_status
  expect_equal(gs$status[gs$species == "Allium_sp."], "grafted at genus level")
})

# -----------------------------------------------------------------------
# close_genus on a user-provided tree: root information was computed only
# for the species' own genera, so the close genus had none and the graft
# failed with "wrong arguments for subsetting an environment".
# -----------------------------------------------------------------------

test_that("close_genus works with a user-provided tree", {
  sp = tibble::tibble(
    species = c("Rosa_setigera", "Rubus_odoratus", "Rubus_parviflorus", "Novus_sp1"),
    genus = c("Rosa", "Rubus", "Rubus", "Novus"),
    # the close genus is in another family than the one given for the species
    family = c("Rosaceae", "Rosaceae", "Rosaceae", "Novaceae"),
    close_genus = c(NA, NA, NA, "Rubus")
  )
  tt = suppressMessages(suppressWarnings(
    get_tree(sp, tree = rosaceae_tree, tree_by_user = TRUE)
  ))
  expect_setequal(tt$tip.label, sp$species)
  # grafted at the basal node of Rubus: equidistant from both Rubus species
  d = ape::cophenetic.phylo(tt)
  expect_equal(d["Novus_sp1", "Rubus_odoratus"], d["Novus_sp1", "Rubus_parviflorus"])
  expect_lt(d["Novus_sp1", "Rubus_odoratus"], d["Novus_sp1", "Rosa_setigera"])
})

# -----------------------------------------------------------------------
# Input handling in get_tree() / get_one_tree()
# -----------------------------------------------------------------------

test_that("a multiPhylo of length 1 returns a multiPhylo, not NULL", {
  mp = c(rosaceae_tree)
  class(mp) = "multiPhylo"
  out = suppressMessages(suppressWarnings(
    get_tree(c("Rosa_setigera", "Rosa_novus"), tree = mp, tree_by_user = TRUE)
  ))
  expect_s3_class(out, "multiPhylo")
  expect_length(out, 1)
})

test_that("several trees in sequence show the grafting messages once", {
  mp = c(rosaceae_tree, rosaceae_tree, rosaceae_tree)
  class(mp) = "multiPhylo"
  msgs = character(0)
  out = withCallingHandlers(
    suppressWarnings(get_tree(c("Rosa_setigera", "Rosa_novus"), tree = mp,
                              tree_by_user = TRUE, .progress = "none")),
    message = function(m) {
      msgs <<- c(msgs, conditionMessage(m))
      invokeRestart("muffleMessage")
    })
  expect_length(out, 3)
  expect_equal(sum(grepl("added at genus level", msgs)), 1)
})

test_that("get_one_tree() works without `taxon`", {
  tt = suppressMessages(suppressWarnings(
    get_one_tree(c("Rosa_setigera", "Rosa_novus"), tree = rosaceae_tree,
                 tree_by_user = TRUE)
  ))
  expect_setequal(tt$tip.label, c("Rosa_setigera", "Rosa_novus"))
})

test_that("informative errors for bad inputs", {
  expect_error(get_tree("Rosa_setigera", taxon = "insect"), "No default mega-tree")
  no_bl = ape::read.tree(text = "((Rosa_a,Rosa_b),Rubus_c);")
  expect_error(get_tree("Rosa_z", tree = no_bl, tree_by_user = TRUE), "branch lengths")
  expect_error(get_tree("Rosa_z", tree = list(1, 2)), "must be a phylogeny")
})

test_that("get_tree() restores the user's future plan", {
  skip_on_cran()
  old = future::plan(future::sequential)
  on.exit(future::plan(old), add = TRUE)
  mp = c(rosaceae_tree, rosaceae_tree)
  class(mp) = "multiPhylo"
  invisible(suppressMessages(suppressWarnings(
    get_tree(c("Rosa_setigera", "Rosa_novus"), tree = mp, tree_by_user = TRUE,
             mc_cores = 2)
  )))
  expect_true(inherits(future::plan(), "sequential"))
})

# -----------------------------------------------------------------------
# add_root_info(): one-pass MRCA must agree with castor for every group
# -----------------------------------------------------------------------

test_that("add_root_info() basal nodes agree with castor MRCA", {
  tr = megatrees::tree_bee
  tr$genus_family_root = NULL
  cls = unique(rtrees::classifications[rtrees::classifications$taxon == "bee",
                                       c("genus", "family")])
  out = suppressWarnings(add_root_info(tr, classification = cls))
  gfr = out$genus_family_root
  genus = sub("_.*$", "", out$tip.label)
  labels = c(out$tip.label, out$node.label)
  for (g in sample(unique(genus[duplicated(genus)]), 30)) {
    m = castor::get_mrca_of_set(out, out$tip.label[genus == g])
    expect_equal(gfr$basal_node[which(gfr$genus == g)], labels[m])
  }
})

# -----------------------------------------------------------------------
# Intergeneric hybrids written "X_Nothogenus_epithet" were all parsed as a
# genus called "X" (in tree_plant_otl: 14 tips from Apiaceae, Rosaceae,
# Poaceae, orchids... with a basal node near the angiosperm root).
# -----------------------------------------------------------------------

test_that("hybrid signs are not parsed as a genus", {
  sp = sp_list_df(c("X_Crataemespilus_gillotii", "×Agropogon_lutosus",
                    "Helichrysum_X_selago", "Xylopia_aethiopica"))
  expect_equal(sp$genus, c("Crataemespilus", "Agropogon", "Helichrysum", "Xylopia"))
})

# -----------------------------------------------------------------------
# add_root_info(): a stray tip of a family (homonym, misclassified or
# misplaced tip) sitting among many tips of another family made the
# family's basal node far too old.
# -----------------------------------------------------------------------

# ultrametric caterpillar tree as a Newick string (no trailing ;) and its height
caterpillar = function(labs) {
  s = sprintf("(%s:1,%s:1)", labs[1], labs[2])
  for (k in seq_along(labs)[-(1:2)]) s = sprintf("(%s:1,%s:%d)", s, labs[k], k - 1)
  list(newick = s, height = length(labs) - 1)
}

test_that("stray tips are left out of a family's basal node, early lineages are not", {
  a_main = caterpillar(paste0("Agen_sp", 1:8))
  a_crown = sprintf("((Aearly_sp1:1,Aearly_sp2:1):%d,%s:1)", a_main$height, a_main$newick)
  b = caterpillar(c(paste0("Bgen_sp", 1:24), "Astray_sp1"))
  tr = ape::read.tree(text = sprintf("(%s:%d,%s:1);", a_crown, b$height + 1 - (a_main$height + 1), b$newick))
  cls = data.frame(genus = c("Agen", "Aearly", "Astray", "Bgen"),
                   family = c("Afam", "Afam", "Afam", "Bfam"))

  gfr = add_root_info(tr, cls)$genus_family_root
  a_mrca = ape::getMRCA(tr, c("Aearly_sp1", "Agen_sp1"))
  labels = c(tr$tip.label, add_root_info(tr, cls)$node.label)
  # basal node of Afam: crown of the A clade, early-diverging Aearly included
  expect_equal(gfr$basal_node[which(gfr$family == "Afam" & is.na(gfr$genus))], labels[a_mrca])
  expect_equal(attr(gfr, "stray_tips")$tip, "Astray_sp1")
  expect_message(add_root_info(tr, cls, show_warning = TRUE), "Stray tips left out")

  # switched off: the root, as before
  gfr0 = add_root_info(tr, cls, ignore_stray_tips = FALSE)$genus_family_root
  expect_equal(gfr0$basal_node[which(gfr0$family == "Afam" & is.na(gfr0$genus))],
               labels[ape::Ntip(tr) + 1])
  expect_null(attr(gfr0, "stray_tips"))
  # genera are never affected
  attr(gfr, "stray_tips") = NULL
  expect_equal(gfr[!is.na(gfr$genus), ], gfr0[!is.na(gfr0$genus), ])
})

# -----------------------------------------------------------------------
# Input cleaning and checks (rtrees 2.1.0)
# -----------------------------------------------------------------------

test_that("white space around species names is removed", {
  sp = sp_list_df(c(" Rosa setigera ", "Rosa  arkansana\t"))
  expect_equal(sp$species, c("Rosa_setigera", "Rosa_arkansana"))
  sp = sp_list_df(data.frame(species = "Rosa setigera ", genus = " Rosa", family = "Rosaceae "))
  expect_equal(sp$species, "Rosa_setigera")
  expect_equal(sp$genus, "Rosa")
  expect_equal(sp$family, "Rosaceae")
  # an existing species with a trailing space is matched, not grafted
  tt = suppressMessages(suppressWarnings(
    get_tree(c("Rosa setigera ", "Rosa_arkansana"), tree = rosaceae_tree, tree_by_user = TRUE)))
  expect_setequal(tt$tip.label, c("Rosa_setigera", "Rosa_arkansana"))
  expect_true(all(tt$graft_status$status == "existing species in the megatree"))
})

test_that("missing species names are dropped with a warning", {
  expect_warning(sp <- sp_list_df(c("Rosa_setigera", NA, "", "Rosa_arkansana")),
                 "2 species name")
  expect_equal(sp$species, c("Rosa_setigera", "Rosa_arkansana"))
  expect_warning(
    tt <- suppressMessages(get_tree(c("Rosa_setigera", NA, "Rosa_novus"),
                                    tree = rosaceae_tree, tree_by_user = TRUE)),
    "missing")
  expect_setequal(tt$tip.label, c("Rosa_setigera", "Rosa_novus"))
})

test_that("fewer than two species give a clear error", {
  expect_error(get_tree(character(0), tree = rosaceae_tree, tree_by_user = TRUE),
               "At least two species")
  expect_error(get_tree("Rosa_novus", tree = rosaceae_tree, tree_by_user = TRUE),
               "At least two species")
  # two species, but one has no co-family species in the tree: the skipped
  # species is reported before the error
  sp = data.frame(species = c("Rosa_novus", "Pinus_novus"), genus = c("Rosa", "Pinus"),
                  family = c("Rosaceae", "Pinaceae"))
  expect_message(
    expect_error(suppressWarnings(
      get_tree(sp, tree = rosaceae_tree, tree_by_user = TRUE)), "Fewer than two"),
    "Pinus_novus")
})

test_that("an empty close_genus does not warn", {
  sp = data.frame(species = c("Rosa_novus", "Rubus_novus"), genus = c("Rosa", "Rubus"),
                  family = "Rosaceae", close_genus = c("", NA))
  expect_no_warning(suppressMessages(
    get_tree(sp, tree = rosaceae_tree, tree_by_user = TRUE)))
})

test_that("a user tree is recognised without tree_by_user = TRUE", {
  tt = suppressMessages(suppressWarnings(
    get_tree(c("Rosa_setigera", "Rosa_novus"), tree = rosaceae_tree)))
  expect_setequal(tt$tip.label, c("Rosa_setigera", "Rosa_novus"))
})

test_that("deprecated arguments warn", {
  expect_warning(suppressMessages(
    get_tree(c("Rosa_setigera", "Rosa_novus"), tree = rosaceae_tree,
             tree_by_user = TRUE, dt = FALSE)), "deprecated")
  expect_warning(bind_tip(rosaceae_tree, where = "Rosa_setigera", tip_label = "X_y",
                          sequential = FALSE), "deprecated")
})

test_that("bind_tip() errors on an unknown location", {
  expect_error(bind_tip(rosaceae_tree, where = "Nope", tip_label = "X_y"),
               "not a tip or node label")
  expect_error(bind_tip_df(rosaceae_tree, where = "Nope", tip_label = "X_y"),
               "not a tip or node label")
})

test_that("derived trees are valid phylo objects", {
  set.seed(1)
  tt = suppressMessages(suppressWarnings(
    get_tree(c("Rosa_setigera", "Rosa_novus", "Rubus_novus"), tree = rosaceae_tree,
             tree_by_user = TRUE, scenario = "random_below_basal")))
  expect_type(tt$Nnode, "integer")
  out = capture.output(ape::checkValidPhylo(tt))
  expect_false(any(grepl("MODERATE|FATAL", out)))
})

test_that("user tree: species whose families are all absent are skipped, not an error", {
  # add_root_info() got a 0-row table and failed in `1:nrow()` (rtrees <= 2.1.0 dev)
  tt <- ape::read.tree(text = "((Rosa_canina:1,Rubus_odoratus:1):1,Geum_rivale:2);")
  expect_message(
    out <- suppressWarnings(get_tree(c("Rosa_canina", "Rubus_novus", "Abies_alba"),
                                     tree = tt, taxon = "plant")),
    "1 species skipped"
  )
  expect_setequal(out$tip.label, c("Rosa_canina", "Rubus_novus"))
})

test_that("user tree: warn only about tips whose family is unknown", {
  tt <- ape::read.tree(text = "((Fakegenus_a:2,(Rosa_canina:1,Rubus_odoratus:1):1):1,(Geum_rivale:1,Othergenus_b:1,Othergenus_c:1):2);")
  sp <- c("Rosa_canina", "Rubus_odoratus", "Prunus_x")
  expect_warning(
    suppressMessages(get_tree(sp, tree = tt, taxon = "plant")),
    "3 tips of `tree` \\(2 genera\\) have a genus"
  )
  # all tips have a known family: a message, no warning
  tt2 <- ape::drop.tip(tt, c("Fakegenus_a", "Othergenus_b", "Othergenus_c"))
  expect_no_warning(
    expect_message(get_tree(sp, tree = tt2, taxon = "plant"), "Not all genera")
  )
})

test_that("new node labels do not clash with node labels of a user tree", {
  # Nnode = 2, but a node is already labelled "N4": the second new node used to
  # be named "N4" too, and D_x (family F1) was then grafted inside genus B
  tr <- ape::read.tree(text = "((A_a:1,B_a:1)N4:1,C_a:2)N9;")
  sp <- tibble::tibble(species = c("A_a", "B_a", "C_a", "A_b", "B_b", "D_x"),
                       genus   = c("A", "B", "C", "A", "B", "D"),
                       family  = c("F1", "F1", "F2", "F1", "F1", "F1"))
  out <- suppressWarnings(suppressMessages(get_tree(sp, tree = tr)))
  expect_false(anyDuplicated(out$node.label) > 0)
  # D_x sits on the basal node of family F1 (the old N4), as sister to genera A and B
  node_f1 <- ape::getMRCA(out, c("A_a", "B_a"))
  d_parent <- out$edge[out$edge[, 2] == match("D_x", out$tip.label), 1]
  expect_equal(d_parent, node_f1)
  expect_equal(out$node.label[node_f1 - ape::Ntip(out)], "N4")
})

test_that("an output tree with all species already in the mega-tree can be reused", {
  # it used to keep the mega-tree's genus_family_root, so get_tree() treated it
  # as a mega-tree with root information and failed with "label ... not found"
  tr <- megatrees::tree_fish_12k
  first <- suppressMessages(get_tree(tr$tip.label[1:50], tree = tr, taxon = "fish"))
  expect_null(first$genus_family_root)
  g <- table(genus_of(first$tip.label))
  more <- c(first$tip.label, paste0(names(g)[1:3], "_novus"))
  second <- suppressWarnings(suppressMessages(get_tree(more, tree = first, taxon = "fish")))
  expect_setequal(second$tip.label, more)
  expect_false(anyDuplicated(second$node.label) > 0)
})
