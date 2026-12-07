#' Faster match of vectors
#'
#' See \code{fastmatch::\link[fastmatch:fmatch]{\%fin\%}} for details.
#'
#' @name %fin%
#' @rdname fmatch
#' @keywords internal
#' @importFrom fastmatch %fin%
NULL


#' Capitalize the first letter of a word.
#' @param x A word.
#' @return The same word with the first letter capitalized.
#' @noRd
cap_first_letter <- function(x) {
  sub("^([a-z])", "\\U\\1", x, perl = TRUE)
}

# Drop rows without a species name (NA or empty), with a warning.
drop_missing_sp <- function(x) {
  miss <- is.na(x$species) | x$species == ""
  if (any(miss)) {
    warning(sum(miss), " species name(s) missing (NA or empty) and dropped.",
            call. = FALSE)
    x <- x[!miss, ]
  }
  x
}

# Species names as "Genus_epithet": surrounding white space removed, inner
# white space replaced by "_", first letter capitalized.
clean_sp_names <- function(x) {
  cap_first_letter(gsub("\\s+", "_", trimws(x)))
}

# Genus of species names / tip labels "Genus_species...". Intergeneric
# hybrids written with a leading hybrid sign ("X_Crataemespilus_grandiflora",
# "\u00d7Crataemespilus_grandiflora") belong to the nothogenus, not to a
# genus called "X".
genus_of <- function(x) {
  x <- sub("^([Xx]_|\u00d7_?)", "", x)
  gsub("^([-A-Za-z]*)_.*$", "\\1", x)
}

# Return a character vector without attributes. fastmatch's `%fin%` caches a
# hash table as an attribute of its table argument; that attribute survives
# in-place modification (and copies), after which `%fin%` gives wrong answers.
drop_attr <- function(x) {
  attributes(x) <- NULL
  x
}

if (getRversion() >= "2.15.1") {
  utils::globalVariables(c(
    ".", "isTip", "is_tip", "node", "tree_bee", "tree_butterfly",
    "tree_fish", "tree_plant_otl", "classifications",
    "tree_bird_ericson", "tree_mammal", "taxon",
    "family", "genus", "species", "grp", "parent",
    "root_node", "basal_node", "taxa_supported"
  ))
}

#' Taxonomic groups supported
#'
#' @description Supported taxonomic groups with mega-trees provided in the \pkg{megatrees} package.
#'
"taxa_supported"

#' Convert a vector of species names to a data frame
#'
#' @param sp_list A string vector or a data frame with at least one column named "species".
#' @param taxon The taxon group of this species list. If not specified, only species and
#' genus will be returned.
#' @return A data frame with columns: species, genus, and family (if `taxon` is specified).
#' @export
#' @examples
#' sp_list_df(
#'   sp_list = c("Serrasalmus_geryi", "Careproctus_reinhardti", "Gobiomorphus_coxii"),
#'   taxon = "fish"
#' )
sp_list_df <- function(sp_list, taxon) {
  if (!is.vector(sp_list, mode = "character") &
    !inherits(sp_list, "data.frame")) {
    stop("`sp_list` must either be a string vector or a data frame")
  }

  if (is.vector(sp_list, mode = "character")) { # vector
    # phylomatic format
    if (length(sp_list) && all(grepl(pattern = "[/]", x = sp_list))) { # phylomatic format
      sp_list_sep <- strsplit(sp_list, split = "/")
      sp_list <- tibble::tibble(
        species = clean_sp_names(vapply(sp_list_sep, function(x) x[3], character(1))),
        genus = cap_first_letter(trimws(vapply(sp_list_sep, function(x) x[2], character(1)))),
        family = cap_first_letter(trimws(vapply(sp_list_sep, function(x) x[1], character(1))))
      )
      return(drop_missing_sp(sp_list))
    }

    sp_list <- unique(clean_sp_names(sp_list))
    out <- drop_missing_sp(tibble::tibble(
      species = sp_list,
      genus = genus_of(sp_list)
    ))
    if (missing(taxon)) {
      return(out)
    }
  } else { # data frame
    if (!"species" %in% names(sp_list)) {
      stop("`sp_list` must has at least one column named species.")
    }
    sp_list$species <- clean_sp_names(as.character(sp_list$species)) # just in case
    sp_list <- drop_missing_sp(sp_list)
    if ("family" %in% names(sp_list)) {
      sp_list$family <- trimws(as.character(sp_list$family))
    }
    if ("genus" %in% names(sp_list)) {
      sp_list$genus <- cap_first_letter(trimws(as.character(sp_list$genus)))
      if (missing(taxon)) {
        return(sp_list)
      }
    } else { # no genus column
      sp_list$genus <- genus_of(sp_list$species)
      if ("family" %in% names(sp_list) | missing(taxon)) { # already have family, nothing to do
        return(sp_list)
      }
    }
    out <- sp_list
  }

  if (!taxon %in% rtrees::taxa_supported) {
    stop(
      "Sorry but only the following taxon groups are supported: ",
      paste(rtrees::taxa_supported, collapse = ", "),
      "\n You need to prepare the species list data frame by yourself,",
      "\n which should have at least three columns: species, genus, family"
    )
  }
  # utils::data("classifications", envir = environment())
  clsf <- rtrees::classifications[rtrees::classifications$taxon == taxon, ]
  if (any(!out$genus %fin% clsf$genus)) {
    warning("The following genus are not in our classification database: ",
      paste(setdiff(out$genus, clsf$genus), collapse = ", "),
      call. = FALSE
    )
    # not necessary to be a problem, if tree has same genus species,
    # then no family info needed
  }
  if (mean(out$genus %fin% clsf$genus) < 0.8) {
    warning("Are you sure that you specified the right taxon group?", call. = FALSE)
  }
  out <- dplyr::left_join(out, clsf, by = "genus")
  out$taxon <- NULL
  out <- unique(out)
  # a genus with two family names in the classification database would return
  # two rows for the same species, which downstream grafts that species twice
  if (anyDuplicated(out$species)) {
    dup_sp <- unique(out$species[duplicated(out$species)])
    warning(length(dup_sp), " species have more than one candidate family ",
      "because their genus is listed under multiple families in the ",
      "classification database: ",
      paste(utils::head(dup_sp, 10), collapse = ", "),
      if (length(dup_sp) > 10) ", ...",
      "\n Keep one family per species before deriving a phylogeny.",
      call. = FALSE
    )
  }
  out
}

#' Add genus and family basal/root node information to a phylogeny
#'
#' Based on the classification of tips, find where is the basal and root node for
#' each genus and each family. Such information can be later used to graft new
#' tips onto the phylogeny. This function can be used to process a user provided
#' tree.
#'
#' @param tree A phylogeny with class "phylo".
#' @param classification A data frame of 2 columns: genus, family. It should include
#' all genus the tips of the tree belong to.
#' @param process_all_tips Whether to find basal nodes for all tips? Default is `TRUE`.
#' @param genus_list An optional subset list of genus to find root information.
#' @param family_list An optional subset list of family to find root information.
#' This should be for species that do not have co-genus in the tree.
#' @param show_warning Whether to print warning information about non-monophyletic clades
#' (and about stray tips left out, see `ignore_stray_tips`) or not.
#' @param ignore_stray_tips Whether to leave a few stray tips out when finding the basal
#' node of a family. A tip of a family that sits deep among tips of other families
#' (a homonym, a misclassified or a misplaced tip) makes the most recent common
#' ancestor of the family, and thus where new species are grafted, far too old. If
#' `TRUE` (the default), such tips are left out when at most 2 tips (or 1% of the
#' family's tips, if more) sit outside the clade holding all its other tips, and
#' leaving them out removes at least 20 times as many tips of other groups from that
#' clade. A small but genuine early-diverging lineage of the family is never left out,
#' since it does not bring tips of other families into the clade. Genera are not
#' affected: their basal node is always the most recent common ancestor of all their
#' species. Set to `FALSE` to use the most inclusive common ancestor for families
#' too, as described in Li (2023, Ecography, \doi{10.1111/ecog.06643}); see
#' `vignette("Non-monophyletic-groups", package = "rtrees")`.
#' @return A phylogeny with basal nodes information attached. When stray tips were
#' left out, a data frame of them (columns family, tip) is the attribute `"stray_tips"`
#' of `tree$genus_family_root`.
#' @export
#'
add_root_info <- function(tree, classification, process_all_tips = TRUE,
                          genus_list = NULL, family_list = NULL,
                          show_warning = FALSE, ignore_stray_tips = TRUE) {
  if (is.null(tree$node.label)) {
    tree$node.label <- paste0("N", 1:ape::Nnode(tree))
  }
  tree <- ape::makeLabel(tree, tips = FALSE, node = TRUE)
  if (any(ww <- grepl("^[0-9]*$", tree$node.label))) {
    tree$node.label[ww] <- paste0("N", tree$node.label[ww])
  }
  if (any(duplicated(tree$node.label))) {
    tree$node.label <- make.unique(tree$node.label, sep = "_")
  }
  tips <- tibble::tibble(
    species = tree$tip.label,
    genus = genus_of(tree$tip.label)
  )

  if (process_all_tips) {
    if (!is.null(genus_list)) {
      stop("When `process_all_tips = TRUE`, `genus_list` must be NULL.")
    }
    if (any(!tips$genus %fin% classification$genus) & show_warning) {
      warning("Some genus are not in the classification.")
    }
    # add family information
    tips <- dplyr::left_join(tips, classification, by = "genus")
  } else { # only need for a subset of genus/family
    if (!is.null(family_list)) { # both genus and family
      # add family information
      family_list <- family_list[!is.na(family_list)]
      # classification will be filtered to the taxon in `get_one_tree()`
      # need family infor for genus in the phylogeny !!
      tips <- dplyr::left_join(tips, classification, by = "genus")
      if (all(is.na(tips$family))) {
        stop("No tips in the user provided tree can get family information from classification,
             please use `add_root_info()` to prepare the tree first.")
      }
      if (any(!family_list %fin% tips$family) & show_warning) {
        warning("Some family_list are not in the tree; these species will be ignored.")
      }
      tips_family <- tips[tips$family %fin% family_list, ]
      # if(any(!genus_list %fin% tips$genus) & show_warning)
      #   warning("Some genus_list are not in the tree.")
      ## these genus' family will be in the family_list
      tips_genus <- tips[tips$genus %fin% genus_list, ]
      tips <- unique(dplyr::bind_rows(tips_genus, tips_family))
    } else { # only genus
      if (is.null(genus_list)) {
        stop("When `process_all_tips = FALSE`, `genus_list` must be specified.")
      }
      if (any(!genus_list %fin% tips$genus) & show_warning) {
        warning("Some genus_list are not in the tree.")
      }
      tips <- tips[tips$genus %fin% genus_list, ] # no family column
    }
  }

  if ("family" %fin% names(tips)) {
    family_summ <- dplyr::mutate(
      dplyr::summarise(dplyr::group_by(tips, family),
        n_genus = dplyr::n_distinct(genus),
        n_spp = dplyr::n_distinct(species)
      ),
      genus = NA_character_
    )
    family_summ <- family_summ[!is.na(family_summ$family), ]
    genus_summ <- dplyr::left_join(
      dplyr::summarise(dplyr::group_by(tips, genus),
        n_genus = dplyr::n_distinct(genus),
        n_spp = dplyr::n_distinct(species)
      ),
      classification,
      by = "genus"
    )
    gf_summ <- dplyr::bind_rows(family_summ, genus_summ)
  } else {
    gf_summ <- dplyr::summarise(dplyr::group_by(tips, genus),
      n_genus = dplyr::n_distinct(genus),
      n_spp = dplyr::n_distinct(species)
    )
    gf_summ <- dplyr::mutate(gf_summ, family = NA)
  }

  gf_summ$grp <- 1:nrow(gf_summ)

  # MRCA of every genus / family in one pass over the tree (C++), instead of
  # one whole-tree traversal per group.
  n_tip <- ape::Ntip(tree)
  all_labels <- c(tree$tip.label, tree$node.label)
  tip_num <- match(tips$species, tree$tip.label)
  is_fam <- is.na(gf_summ$genus)
  target <- ifelse(is_fam, gf_summ$family, gf_summ$genus)
  by_genus <- split(tip_num, factor(tips$genus, exclude = NA))
  by_family <- if ("family" %in% names(tips)) {
    split(tip_num, factor(tips$family, exclude = NA))
  } else {
    list()
  }
  groups <- lapply(seq_len(nrow(gf_summ)), function(i) {
    g <- if (is_fam[i]) by_family[[target[i]]] else by_genus[[target[i]]]
    unique(g[!is.na(g)])
  })
  n_in_group <- lengths(groups)
  if (any(n_in_group == 0L)) {
    stop("No tips found in the tree for: ",
         paste(utils::head(target[n_in_group == 0L], 10), collapse = ", "))
  }
  mr <- mrca_groups_cpp(tree$edge, n_tip, tree$Nnode, groups)
  stray_tips <- NULL
  if (ignore_stray_tips && any(is_fam)) {
    fam_i <- which(is_fam)
    mr_fam <- mrca_groups_cpp(tree$edge, n_tip, tree$Nnode, groups[fam_i],
                              peel_stray = TRUE)
    mr$mrca[fam_i] <- mr_fam$mrca
    mr$n_tips_below[fam_i] <- mr_fam$n_tips_below
    n_stray <- lengths(mr_fam$stray)
    n_in_group[fam_i] <- n_in_group[fam_i] - n_stray
    if (any(n_stray > 0)) {
      stray_tips <- data.frame(
        family = rep(target[fam_i], n_stray),
        tip = tree$tip.label[unlist(mr_fam$stray)],
        stringsAsFactors = FALSE
      )
      if (show_warning) {
        for (f in unique(stray_tips$family)) {
          message("Stray tips left out of the basal node of family ", f, ": ",
                  paste(stray_tips$tip[stray_tips$family == f], collapse = ", "))
        }
      }
    }
  }
  # parent node of every node; the root is its own parent
  parent_of <- integer(n_tip + tree$Nnode)
  parent_of[tree$edge[, 2]] <- tree$edge[, 1]
  parent_of[n_tip + 1L] <- n_tip + 1L

  single <- n_in_group == 1L
  # a single species: its parent is both the basal and the root node
  basal_num <- ifelse(single, parent_of[mr$mrca], mr$mrca)
  root_num <- ifelse(single, basal_num, parent_of[basal_num])

  if (show_warning) {
    non_mono <- which(!single & mr$n_tips_below != n_in_group)
    for (i in non_mono) {
      message("Caution: Species in ", if (is_fam[i]) "family" else "genus", " ",
              target[i], " do not form a monophyletic clade.")
    }
  }

  gf_summ2 <- tibble::tibble(
    basal_node = all_labels[basal_num],
    root_node = all_labels[root_num],
    only_sp = ifelse(single, tree$tip.label[mr$mrca], NA_character_)
  )
  gf_summ2$grp <- seq_len(nrow(gf_summ))

  node_heights <- ape::branching.times(tree)

  gf_summ3 <- dplyr::left_join(gf_summ, dplyr::ungroup(gf_summ2), by = "grp")
  gf_summ3 <- dplyr::mutate(gf_summ3,
    root_time = node_heights[root_node],
    basal_time = node_heights[basal_node]
  )
  gf_summ3 <- gf_summ3[, c(
    "family", "genus", "basal_node", "basal_time",
    "root_node", "root_time", "n_genus", "n_spp", "only_sp"
  )]

  if (!is.null(stray_tips)) attr(gf_summ3, "stray_tips") <- stray_tips
  tree$genus_family_root <- gf_summ3

  tree
}

#' Remove trailing *
#'
#' @param tree A phylogeny generated by `get_tree(..., show_grafted = TRUE)` with trailing stars in tip labels.
#' @return A phylogeny after removing trailing stars.
#' @export
#'
rm_stars <- function(tree) {
  if (!inherits(tree, "phylo")) {
    stop("tree must have class of 'phylo'.")
  }
  tree$tip.label <- gsub("[*]*$", "", tree$tip.label)
  tree
}

# copied from plyr
progress_text <- function(style = 3, ...) {
  n <- 0
  txt <- NULL

  list(
    init = function(x) {
      txt <<- utils::txtProgressBar(max = x, style = style, ...)
      utils::setTxtProgressBar(txt, 0)
    },
    step = function() {
      n <<- n + 1
      utils::setTxtProgressBar(txt, n)
    },
    term = function() close(txt)
  )
}

progress_none <- function() {
  list(
    init = function(x) NULL,
    step = function() NULL,
    term = function() NULL
  )
}

create_progress_bar <- function(name = "text", ...) {
  if (!is.character(name)) {
    return(name)
  }
  name <- paste("progress", name, sep = "_")

  if (!exists(name, mode = "function")) {
    warning("Cannot find progress bar ", name, call. = FALSE)
    progress_none()
  } else {
    match.fun(name)(...)
  }
}


# Fast conversion from phylo to the 5-column list used by gt_new() and
# bind_tip_core_cpp().  Avoids all tidytree/dplyr overhead of as_tibble.
phylo_to_vecs <- function(tree) {
  n_tips  <- ape::Ntip(tree)
  n_nodes <- ape::Nnode(tree)
  n_total <- n_tips + n_nodes

  # parent[i] = parent node number of node i (root is self-referential)
  par_vec <- integer(n_total)
  par_vec[tree$edge[, 2L]] <- tree$edge[, 1L]
  par_vec[n_tips + 1L] <- n_tips + 1L  # root (ape convention: always Ntip+1)

  bl_vec <- numeric(n_total)
  bl_vec[tree$edge[, 2L]] <- tree$edge.length

  node_labels <- if (!is.null(tree$node.label)) {
    tree$node.label
  } else {
    paste0("N", seq_len(n_nodes))
  }
  label_vec  <- c(tree$tip.label, node_labels)
  is_tip_vec <- c(rep(TRUE, n_tips), rep(FALSE, n_nodes))

  list(parent       = par_vec,
       node         = seq_len(n_total),
       branch.length = bl_vec,
       label        = label_vec,
       is_tip       = is_tip_vec)
}

# Build a phylo from the node-ordered columns returned by gt_export(); the same
# result as tidytree::as.phylo() on the equivalent tbl_tree, without the
# tbl_tree validation and dplyr overhead.
vecs_to_phylo <- function(x) {
  i <- which(x$parent != x$node)
  edge <- cbind(parent = x$parent[i], node = x$node[i])
  phylo <- list(
    edge = edge,
    edge.length = x$branch.length[i],
    tip.label = as.character(x$label[x$is_tip])
  )
  node.label <- as.character(x$label[!x$is_tip])
  if (!all(is.na(node.label))) {
    phylo$node.label <- node.label
  }
  phylo$Nnode <- sum(!x$is_tip)
  class(phylo) <- "phylo"
  phylo
}

## original contributed by Bradley Jones and modified by Guangchuang Yu
## copied from tidytree, modified to make it slightly faster
as_tree <- function(x) {
  x <- x[order(x$node), ] # tip.label must be in node-number order (ape convention)
  edge <- x[, c("parent", "node")]
  i <- which(edge[, 1] != 0 & edge[, 1] != edge[, 2])
  edge <- edge[i, ]
  if (is.null(x[["branch.length"]])) {
    edge.length <- NULL
  } else {
    edge.length <- x$branch.length[i]
  }
  tip.label <- as.character(x$label[x$is_tip])

  phylo <- list(
    edge = as.matrix(edge),
    edge.length = edge.length,
    tip.label = tip.label
  )

  node.label <- as.character(x$label[!x$is_tip])

  if (!all(is.na(node.label))) {
    phylo$node.label <- node.label
  }
  phylo$Nnode <- sum(!x[, "is_tip"])
  class(phylo) <- "phylo"
  return(phylo)
}

as_tree_isTip <- function(x) {
  # x = as.data.frame(x)
  i <- which(x$parent != 0 & x$parent != x$node)
  edge <- x[i, c("parent", "node")]
  if (is.null(x[["branch.length"]])) {
    edge.length <- NULL
  } else {
    edge.length <- x$branch.length[i]
  }
  tip.label <- x$label[x$isTip]

  phylo <- list(
    edge = edge,
    edge.length = edge.length,
    tip.label = tip.label
  )

  node.label <- x$label[!x$isTip]

  if (!all(is.na(node.label))) {
    phylo$node.label <- node.label
  }
  phylo$Nnode <- sum(!x[, "isTip"])
  class(phylo) <- "phylo"
  return(phylo)
}

#' Extract grafting status information as a data frame
#'
#' @param tree A phylogeny generated by `get_tree(...)`, or a `multiPhylo` of such phylogenies.
#' @return A tibble with three columns: tip_label, species, and status. For a
#' `multiPhylo`, the tables of all phylogenies are stacked and an extra leading
#' column, `tree`, gives the name (or index) of each phylogeny. If no grafting
#' information is available, an empty tibble with these columns is returned.
#' @export
#'
get_graft_status <- function(tree) {
  if (inherits(tree, "multiPhylo") || (is.list(tree) && !inherits(tree, "phylo"))) {
    ids <- names(tree)
    if (is.null(ids)) ids <- seq_along(tree)
    out <- lapply(seq_along(tree), function(i) {
      gs <- tree[[i]]$graft_status
      if (is.null(gs) || nrow(gs) == 0) return(NULL)
      tibble::add_column(tibble::as_tibble(gs), tree = ids[i], .before = 1)
    })
    out <- dplyr::bind_rows(out)
    if (nrow(out) == 0) {
      out <- tibble::tibble(tree = character(), tip_label = character(),
                            species = character(), status = character())
    }
    return(out)
  }
  gs <- tree$graft_status
  if (is.null(gs)) {
    gs <- tibble::tibble(tip_label = character(), species = character(), status = character())
  }
  tibble::as_tibble(gs)
}
