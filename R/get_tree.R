#' Derive phylogenies from one or more mega-trees
#'
#' For a list of species, generate a phylogeny from a mega-tree, or one
#' phylogeny per mega-tree from a set of mega-trees (e.g., posterior trees). If a
#' species is not in the mega-tree, it is grafted onto the mega-tree following one
#' of two scenarios (see `scenario`).
#'
#' @section Species names:
#' Species names are matched exactly to the tips of the mega-tree, after removing
#' white space around them, replacing spaces by underscores, and capitalizing the
#' first letter. rtrees does not correct misspelled names or resolve synonyms: a
#' name that does not match a tip (e.g., a typo, or another name for a species in the
#' mega-tree) is grafted as a new species of its genus or family, or skipped. It is
#' the user's responsibility to check and standardize species names before deriving
#' a phylogeny; [check_sp_list()] does a basic check and shows where each species
#' would be placed.
#'
#' @section Errors:
#' Errors raised by rtrees have the class `"rtrees_error"` and one of
#' `"rtrees_error_bad_input"`, `"rtrees_error_bad_tree"`, `"rtrees_error_unknown_taxon"`,
#' `"rtrees_error_no_taxon"` (the family of some species is needed but unknown), or
#' `"rtrees_error_too_few_species"`, so that code can handle them with
#' [tryCatch()] without matching the message.
#'
#' @param sp_list A character vector or a data frame with at least three columns: species, genus, family. Species column
#' holds the species for which we want to have a phylogeny. It can also have two optional columns:
#' close_sp and close_genus. We can specify the closest species/genus of the species based on
#' expert knowledge. If specified, the new species will be grafted to that particular location.
#'
#' It can also be a string vector if `taxon` is specified. Though it probably is a better idea
#' to prepare your data frame with [sp_list_df()]. The string vector can also have the same format
#' as that required by Phylomatic (i.e., family/genus/genus_sp).
#' @param tree A mega-tree with class `phylo` or a list of mega-trees with class `multiPhylo`.
#'  Optional if `taxon` is specified, in which case, a default
#' mega-phylogeny (or a set of 100 randomly selected posterior phylogenies) will be used
#' (see their own documentations from the `megatrees` package).
#'
#' - For amphibian, the mega-trees are loaded via [megatrees::get_tree_amphibian_n100()].
#' - For bee, the mega-tree is [megatrees::tree_bee], with the bootstrap option loaded via [megatrees::get_tree_bee_n100()].
#' - For butterfly, the mega-tree is [megatrees::tree_butterfly].
#' - For bird, the mega-trees are loaded via [megatrees::get_tree_bird_n100()].
#' - For fish, the mega-tree is [megatrees::tree_fish_12k], with the all-taxon option loaded via [megatrees::get_tree_fish_32k_n50()].
#' - For mammal, the default mega-trees are loaded via [megatrees::get_tree_mammal_n100_vertlife()], with [megatrees::get_tree_mammal_n100_phylacine()] as the other option.
#' - For plant, the default mega-tree is [megatrees::tree_plant_otl] (Smith and Brown 2018);
#'   [megatrees::tree_plant_Carruthers] (Carruthers et al. 2026) is also available; 100 posterior trees are loaded via
#'   [megatrees::get_tree_plant_n100_Carruthers()].
#' - For reptile, the mega-trees are loaded via [megatrees::get_tree_reptile_n100()].
#' - For shark, ray, and chimaeras, the mega-trees are loaded via [megatrees::get_tree_shark_ray_n100()].
#'
#' @param taxon The taxon of species in the `sp_list`. Currently, can be `amphibian`, `bee`, `bird`, `butterfly`, `fish`, `mammal`, `plant`, `reptile`, or `shark_ray` (see [taxa_supported]).
#' @param scenario How to insert a species into the mega-tree?
#' - In both scenarios, if there is only 1 species in the genus or family, a new node will be inserted to
#' the middle point of this only species' branch length and the new species will be attached to this new
#' node.
#' - If `scenario = "at_basal_node"`, a species is attached to the basal node of the same genus or the same family
#' if the mega-tree does not have any species of this genus.
#' - If `scenario = "random_below_basal"`, a species is attached to a randomly selected node that is at or below the
#' basal node of the same genus of the same family if the mega-tree does not have any species in this genus.
#' The probability of node been selected is proportional to its branch length.
#' Because of the random sampling involved, you may want to run several times to get a collection of
#' derived phylogenies.
#' @param show_grafted Whether to indicate which species was grafted onto the mega-tree.
#' If `TRUE`, a `*` will be appended to the species name on the tip if it was grafted within
#' the same genus; `**` will be appended if it was grafted within the same family.
#' @param tree_by_user Is the mega-tree provided by user? Default is `FALSE` but it is set to `TRUE`
#' automatically when `tree` has no genus and family root information (`tree$genus_family_root`, see
#' [add_root_info()]), as is the case for a mega-tree that does not come from the `megatrees` package.
#' @param mc_cores Number of cores for parallel processing when `tree` is a list of trees. The default, 1, processes the trees one after another; starting parallel workers takes a few seconds, so use more cores only for many trees or long species lists (e.g., `mc_cores = parallelly::availableCores() - 2`). The `future` plan in place before the call is restored when it returns.
#' @param .progress Progress bar: `"text"` (default) shows a progress bar (from 'cli') in interactive
#'   sessions when grafting many species or processing a set of mega-trees takes more than a few seconds;
#'   `"none"` shows none. It can also be an object with functions `init(n)`, `step()`, and `term()`, as used
#'   by the rtrees Shiny app.
#' @param fish_tree Which fish tree do you want to use? If it is "timetree" (default), it will be the smaller time tree with 11638 species
#' that all have sequence data; if it is "all-taxon", then it will be the 100 larger posterior phylogenies with 31516 species.
#' @param mammal_tree Which set of mammal trees to use? If it is "vertlife" (default), then 100 randomly selected posterior phylogenies provided
#' by Vertlife will be used; if it is "phylacine", then 100 randomly selected posterior phylogenies provided by PHYLACINE will be used.
#' @param bee_tree Which bee tree to use? If it is "maximum-likelihood" (default), the a single maximum likelihood tree will be used. If it is "bootstrap", then a set of 100 randomly selected posterior phylogenies will be used. All trees are provided by the [Bee Tree of Life](http://beetreeoflife.org).
#' @param plant_tree Which plant tree to use? If `"tree_plant_otl"` (default), the Smith and Brown (2018) tree
#'   is used. If `"tree_plant_Carruthers"`, the single best-scoring tree from Carruthers et al. (2026) is used.
#'   If `"tree_plant_n100_Carruthers"`, 100 randomly selected posterior phylogenies from Carruthers et al. (2026)
#'   are downloaded and used (large file, ~135 MB, cached after first use).
#' @param dt Deprecated and ignored.
#' @return A phylogeny for the species required, with class `phylo`;
#' or a list of phylogenies with class `multiPhylo` depends on the input `tree`. Within each phylogeny, the grafted status of all species was saved as a data frame named as "graft_status".
#' @seealso [check_sp_list()] to check a species list first.
#' @export
#' @examples
#' test_sp <- c(
#'   "Serrasalmus_geryi", "Careproctus_reinhardti", "Gobiomorphus_coxii",
#'   "Periophthalmus_barbarus", "Prognichthys_glaphyrae", "Barathronus_bicolor",
#'   "Knipowitschia_croatica", "Rhamphochromis_lucius", "Neolissochilus_tweediei",
#'   "Haplochromis_nyanzae", "Astronesthes_micropogon", "Sanopus_reticulatus"
#' )
#' test_tree <- get_tree(
#'   sp_list = test_sp,
#'   taxon = "fish",
#'   show_grafted = TRUE
#' )
get_tree <- function(sp_list, tree, taxon = NULL,
                     scenario = c("at_basal_node", "random_below_basal"),
                     show_grafted = FALSE,
                     tree_by_user = FALSE,
                     mc_cores = 1, .progress = "text",
                     fish_tree = c("timetree", "all-taxon"),
                     mammal_tree = c("vertlife", "phylacine"),
                     bee_tree = c("maximum-likelihood", "bootstrap"),
                     plant_tree = c("tree_plant_otl", "tree_plant_Carruthers", "tree_plant_n100_Carruthers"),
                     dt = TRUE) {
  scenario <- match.arg(scenario)
  if (!missing(dt)) cli::cli_warn("{.arg dt} is deprecated and ignored.")

  if (missing(tree)) { # pick the default mega-tree(s) of the taxon
    tree <- default_megatree(taxon,
      plant_tree = match.arg(plant_tree), fish_tree = match.arg(fish_tree),
      mammal_tree = match.arg(mammal_tree), bee_tree = match.arg(bee_tree)
    )
  }

  if (inherits(tree, "phylo")) { # one phylo
    return(get_one_tree(
      sp_list = sp_list, tree = tree, taxon = taxon,
      scenario = scenario, show_grafted = show_grafted,
      tree_by_user = tree_by_user, .progress = .progress
    ))
  }

  if ((inherits(tree, "multiPhylo") | inherits(tree, "list")) &&
    length(tree) >= 1 &&
    all(vapply(tree, inherits, logical(1), what = "phylo")) # a list of phylo
  ) {
    if (is.null(tree[[1]]$genus_family_root)) tree_by_user <- TRUE

    if (mc_cores > 1) {
      n_cores <- parallelly::availableCores()
      if (mc_cores > n_cores) {
        mc_new <- max(1L, n_cores - 1L)
        cli::cli_inform("{.arg mc_cores} ({mc_cores}) is larger than the {n_cores} available core{?s}; using {mc_new}.")
        mc_cores <- mc_new
      }
    }

    if (mc_cores > 1 && length(tree) > 1) {
      # restore the user's own future plan when done
      old_plan <- future::plan(future::multisession, workers = mc_cores)
      on.exit(future::plan(old_plan), add = TRUE)
      # run it once just to get the messages, not ideal but I did not find another way
      # to only show the message once yet.
      out0 <- rtrees::get_one_tree(sp_list,
        tree = tree[[1]], taxon = taxon,
        scenario = scenario, show_grafted = show_grafted,
        tree_by_user = tree_by_user,
        .progress = "none"
      )

      out <- furrr::future_map(tree[-1], function(i) {
        suppressMessages(rtrees::get_one_tree(sp_list,
          tree = i, taxon = taxon,
          scenario = scenario, show_grafted = show_grafted,
          tree_by_user = tree_by_user,
          .progress = "none"
        ))
        # .progress = "none" # hide progress bar
      }, .progress = identical(.progress, "text") && interactive(),
      .options = furrr::furrr_options(seed = TRUE))

      # put the first generated phylogeny back and in order
      out <- c(list(out0), out)
      names(out) <- names(tree)
    } else {
      # messages of the first tree only, as in parallel, then one progress
      # bar over the other trees
      one_tree <- function(tr, .progress) {
        get_one_tree(sp_list,
          tree = tr, taxon = taxon,
          scenario = scenario, show_grafted = show_grafted,
          tree_by_user = tree_by_user, .progress = .progress
        )
      }
      out <- vector("list", length(tree))
      out[[1]] <- one_tree(tree[[1]], .progress)
      if (length(tree) > 1) {
        progress <- create_progress_bar(.progress, label = "Mega-trees")
        on.exit(progress$term(), add = TRUE)
        progress$init(length(tree) - 1)
        for (i in seq_along(tree)[-1]) {
          out[[i]] <- suppressMessages(one_tree(tree[[i]], "none"))
          progress$step()
        }
      }
      names(out) <- names(tree)
    }

    class(out) <- "multiPhylo"
    return(out)
  }

  rtrees_abort("{.arg tree} must be a phylogeny ({.cls phylo}) or a list of phylogenies ({.cls multiPhylo}).", "bad_tree")
}

# The default mega-tree(s) of a taxon, from the 'megatrees' package. Sets of
# 50 or 100 trees are downloaded on first use.
default_megatree <- function(taxon, plant_tree = "tree_plant_otl",
                             fish_tree = "timetree", mammal_tree = "vertlife",
                             bee_tree = "maximum-likelihood",
                             call = rlang::caller_env()) {
  if (is.null(taxon)) {
    rtrees_abort("Please give a mega-tree with {.arg tree} or a taxon group with {.arg taxon}.",
                 "bad_input", call = call)
  }
  if (!taxon %in% rtrees::taxa_supported) {
    supported <- rtrees::taxa_supported
    rtrees_abort(c(
      "No default mega-tree for taxon {.val {taxon}}.",
      "i" = "Supported taxa: {.val {supported}}.",
      "i" = "Otherwise, give your own mega-tree with {.arg tree}."
    ), "unknown_taxon", call = call)
  }
  switch(taxon,
    plant = switch(plant_tree,
      tree_plant_otl = megatrees::tree_plant_otl,
      tree_plant_Carruthers = megatrees::tree_plant_Carruthers,
      tree_plant_n100_Carruthers = megatrees::get_tree_plant_n100_Carruthers()
    ),
    bird = megatrees::get_tree_bird_n100(),
    butterfly = {
      cli::cli_warn(c(
        "The classification of butterflies in rtrees is not complete.",
        "i" = "Give the family of your species (a {.field family} column in {.arg sp_list}) for better results."
      ))
      megatrees::tree_butterfly
    },
    amphibian = megatrees::get_tree_amphibian_n100(),
    reptile = megatrees::get_tree_reptile_n100(),
    shark_ray = megatrees::get_tree_shark_ray_n100(),
    mammal = switch(mammal_tree,
      vertlife = megatrees::get_tree_mammal_n100_vertlife(),
      phylacine = megatrees::get_tree_mammal_n100_phylacine()
    ),
    fish = switch(fish_tree,
      timetree = megatrees::tree_fish_12k,
      "all-taxon" = megatrees::get_tree_fish_32k_n50()
    ),
    bee = switch(bee_tree,
      "maximum-likelihood" = megatrees::tree_bee,
      bootstrap = megatrees::get_tree_bee_n100()
    )
  )
}
