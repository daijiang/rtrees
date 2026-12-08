#' Derive a phylogeny from a mega-tree
#' 
#' For a list of species, generate a phylogeny from one mega-tree. If a species is
#' not in the mega-tree, it is grafted onto the mega-tree following one of two
#' scenarios (see `scenario`). [get_tree()] calls this function for each mega-tree.
#'
#' @inheritParams get_tree
#' @return A phylogeny for the species required, with class `phylo`.
#' @importFrom stats setNames
#' @export
#' 
get_one_tree = function(sp_list, tree, taxon = NULL, 
                        scenario = c("at_basal_node", "random_below_basal"), 
                        show_grafted = FALSE,
                        tree_by_user = FALSE,
                        .progress = "text", dt = TRUE) {
  if(!missing(dt))
    cli::cli_warn("{.arg dt} is deprecated and ignored.")
  if(!inherits(tree, "phylo"))
    rtrees_abort("{.arg tree} must be a phylogeny of class {.cls phylo}.", "bad_tree")
  if(is.null(tree$edge.length))
    rtrees_abort("{.arg tree} must have branch lengths.", "bad_tree")
  # a tree without root information can only be a user's own tree
  if(!tree_by_user && is.null(tree$genus_family_root)) tree_by_user = TRUE
  if(tree_by_user & all(!grepl("_", tree$tip.label)))
    rtrees_abort("The tip labels of {.arg tree} must be species names such as {.val Genus_epithet}.", "bad_tree")
  if(tree_by_user) tree = rm_stars(tree)
  # `%fin%` (fastmatch) compares the encoding flag as well as the bytes, unlike
  # base match(), so a species name with a non-ASCII character (hybrid signs
  # such as Amelanchier_x_spicata, diacritics) fails to match a byte-identical
  # tip label that is not flagged UTF-8. Normalise every label once here.
  # `%fin%` also caches a hash table as an attribute of its table argument; a
  # copy of a vector modified in place keeps that stale hash, so always start
  # from a fresh, attribute-free vector.
  tree$tip.label = drop_attr(enc2utf8(tree$tip.label))
  tree_genus = unique(genus_of(tree$tip.label))
  
  sp_list = sp_list_df(unique(sp_list)) # remove duplication and prep genus, family
  sp_list$species = enc2utf8(sp_list$species)
  if(length(unique(sp_list$species)) < 2)
    rtrees_abort("At least two species are needed to derive a phylogeny.", "too_few_species")

  all_genus_in_tree = all(unique(sp_list$genus) %fin% tree_genus)
  # if TRUE, no taxon is required
  if(!all_genus_in_tree){
    if((!"family" %fin% names(sp_list))){ # no family info
      if(is.null(taxon))
        rtrees_abort(c(
          "Some genera of the species are not in {.arg tree}, so their family is needed.",
          "i" = "Specify {.arg taxon}, or give a {.field family} column in {.arg sp_list}."
        ), "no_taxon")
      sp_list = sp_list_df(sp_list$species, taxon) # add family information
    }
  }
  
  # add new classification data to classification data frame
  if(!is.null(taxon)){
    if(!taxon %in% rtrees::taxa_supported & !all_genus_in_tree){
      new_cls = unique(dplyr::select(sp_list, genus, family))
      new_cls$taxon = taxon
      classifications <- dplyr::bind_rows(rtrees::classifications, new_cls)
    }
  } 
  
  sp_out_tree = sp_list[!sp_list$species %fin% tree$tip.label, ]
  
  # some tree tips has genus_sp_subsp: a species missing from the tree takes
  # the place of one of its subspecies/varieties if there is any
  subsp_in_tree = grep("^.*_.*_.*$", x = tree$tip.label, value = TRUE)
  if(length(subsp_in_tree) && nrow(sp_out_tree)){
    subsp_lower = tolower(subsp_in_tree)
    renamed = FALSE
    for(i in seq_len(nrow(sp_out_tree))){
      # fixed-string prefix match: a regex would let names such as
      # "Allium_sp." match "Allium_spx_..."
      name_in_tree = subsp_in_tree[startsWith(subsp_lower,
                                              tolower(paste0(sp_out_tree$species[i], "_")))]
      if(length(name_in_tree)) {
        matched_name = sample(name_in_tree, 1)
        renamed = TRUE
        # rename the tree tip
        tree$tip.label[tree$tip.label == matched_name] = sp_out_tree$species[i]
        if(!is.null(tree$genus_family_root)) {
          tree$genus_family_root$only_sp[tree$genus_family_root$only_sp %in%
                                           matched_name] = sp_out_tree$species[i]
        }
      }
    }
    if(renamed){
      # renaming in place leaves the cached `%fin%` hash of tip.label stale
      tree$tip.label = drop_attr(tree$tip.label)
      sp_out_tree = dplyr::distinct(sp_list[!sp_list$species %fin% tree$tip.label, ])
    }
  }
  
  close_sp_specified = close_genus_specified = FALSE
  if("close_sp" %fin% names(sp_out_tree)) {
    close_sp_specified = TRUE
    # in case of white spaces in names
    sp_out_tree$close_sp = clean_sp_names(as.character(sp_out_tree$close_sp))
  }
  if("close_genus" %fin% names(sp_out_tree)) {
    close_genus_specified = TRUE
    sp_out_tree$close_genus = cap_first_letter(trimws(as.character(sp_out_tree$close_genus)))
  }
  
  if(nrow(sp_out_tree) == 0){
    cli::cli_inform("All species are already in the mega-tree.")
    tree_sub = ape::drop.tip(tree, setdiff(tree$tip.label, sp_list$species))
    # the root information of the mega-tree does not apply to the subtree
    tree_sub$genus_family_root = NULL
    tree_sub$graft_status = tibble::tibble(
      tip_label = tree_sub$tip.label,
      species = tree_sub$tip.label,
      status = rep("existing species in the megatree", length(tree_sub$tip.label))
    )
    return(tree_sub)
  }
  
  if(tree_by_user){
    if(!is.null(tree$genus_family_root)) 
      cli::cli_warn("{.arg tree} has root information ({.field genus_family_root}) from {.fn add_root_info}; is it really a user-provided tree?")
    # genera named in `close_genus` need root information too
    close_genera = if("close_genus" %fin% names(sp_out_tree)) {
      cg = unique(as.character(sp_out_tree$close_genus))
      cg[!is.na(cg) & cg != "" & cg %fin% tree_genus]
    } else character(0)
    if(all_genus_in_tree){
      tree = add_root_info(tree, process_all_tips = FALSE,
                           genus_list = unique(c(sp_out_tree$genus, close_genera)),
                           show_warning = FALSE)
    } else { # some genus not in the tree
      cli::cli_inform("Not all genera of the species are in {.arg tree}; their species are grafted at family level.")
      genus_not_in_tree = dplyr::filter(sp_out_tree, !genus %fin% tree_genus)

      # the families of the tips come from this classification
      cls_tips = if(is.null(taxon) &
                    inherits(sp_list, "data.frame") &
                    all(c("genus", "family") %fin% names(sp_list))){
        unique(sp_list[, c("genus", "family")])
      } else {
        if((!taxon %in% rtrees::taxa_supported) & !all_genus_in_tree){
          unique(classifications[classifications$taxon == taxon, ])
        } else {
          unique(rtrees::classifications[rtrees::classifications$taxon == taxon, ])
        }
      }

      # tips whose family is unknown are left out when finding where a family
      # starts, which matters only if they belong to it and branch off early
      if(is.null(tree$genus_family_root)){
        genus_known = cls_tips$genus[!is.na(cls_tips$family) & cls_tips$family != ""]
        tip_genus = genus_of(tree$tip.label)
        genus_unknown = unique(tip_genus[!tip_genus %in% genus_known])
        n_tips = sum(!tip_genus %in% genus_known)
        if(n_tips > 0){
          cli::cli_warn(c(
            "{n_tips} tip{?s} of {.arg tree} ({length(genus_unknown)} gen{?us/era}) {cli::qty(n_tips)}ha{?s/ve} a genus that is not in the classification, so {?its/their} family is unknown: {.val {genus_unknown}}.",
            "i" = "The start of a family in {.arg tree} is found from the tips whose family is known. If some of these tips belong to a family and branch off early in it, species grafted to that family are placed after the family's real start.",
            "i" = "To avoid this, prepare {.arg tree} with {.fn add_root_info} and a classification (genus, family) of all its tips."
          ))
        }
      }

      # add root information for species not in the tree
      tree = add_root_info(
        tree,
        classification = cls_tips,
        process_all_tips = FALSE,
        genus_list = {
          gl = unique(c(setdiff(sp_out_tree$genus, genus_not_in_tree$genus), close_genera))
          if(length(gl)) gl else NULL
        },
        family_list = if(nrow(genus_not_in_tree) > 0) unique(genus_not_in_tree$family) else NULL,
        show_warning = FALSE)
    }
  }
  
  scenario = match.arg(scenario)

  # A genus can carry more than one family name across classification sources
  # (e.g. Muscari in both Asparagaceae and Hyacinthaceae), in which case
  # `sp_list_df()` returns more than one row per species. Left unchecked, such a
  # species is grafted once per row: it may end up with duplicated tips, be
  # reported as having no co-family species while it was in fact grafted, and
  # shift the tip labels of later grafted species. Keep one row per species,
  # preferring a family that the mega-tree actually knows about.
  if(anyDuplicated(sp_out_tree$species)){
    row_order = seq_len(nrow(sp_out_tree))
    if("family" %fin% names(sp_out_tree)){
      # stable sort: for each species, rows with a family the mega-tree knows
      # about come first, so those are the ones kept below
      row_order = row_order[order(!(sp_out_tree$family %fin% tree$genus_family_root$family))]
    }
    keep = sort(row_order[!duplicated(sp_out_tree$species[row_order])])
    sp_out_tree = sp_out_tree[keep, ] # original row order preserved
  }

  # The loop below works on plain vectors, not on tibble columns: assigning
  # one element of a tibble column copies the whole column, which made the
  # loop quadratic in the number of species grafted. Status and genus are
  # written back to `sp_out_tree` after the loop.
  n_sp <- nrow(sp_out_tree)
  sp_species = sp_out_tree$species
  sp_genus = sp_out_tree$genus
  sp_family = if("family" %fin% names(sp_out_tree)) sp_out_tree$family else rep(NA_character_, n_sp)
  if(close_sp_specified) sp_close_sp = sp_out_tree$close_sp
  if(close_genus_specified) sp_close_genus = sp_out_tree$close_genus
  graft_flag = character(n_sp)
  # TRUE if a later species in the list has the same genus (the genus as given,
  # before any `close_genus` replacement)
  genus_dup_later = duplicated(sp_genus, fromLast = TRUE)

  # Root information (`tree$genus_family_root`) as one vector per column, plus
  # hashed row lookups: `genus_rows` gives which(g_genus == x) and
  # `family_root_rows` gives which(g_family == x & is.na(g_genus)).
  g_family = tree$genus_family_root$family
  g_genus = tree$genus_family_root$genus
  g_basal_node = tree$genus_family_root$basal_node
  g_basal_time = tree$genus_family_root$basal_time
  g_root_node = tree$genus_family_root$root_node
  g_root_time = tree$genus_family_root$root_time
  g_n_genus = tree$genus_family_root$n_genus
  g_n_spp = tree$genus_family_root$n_spp
  g_only_sp = tree$genus_family_root$only_sp
  row_key = function(x) paste0("k", x) # an env name cannot be "" or NA
  # an environment mapping each key to its rows, in increasing order
  row_index = function(rows, keys){
    list2env(split(rows, row_key(keys)), envir = new.env(hash = TRUE, parent = emptyenv()))
  }
  r = which(!is.na(g_genus))
  genus_rows = row_index(r, g_genus[r])
  r = which(is.na(g_genus) & !is.na(g_family))
  family_root_rows = row_index(r, g_family[r])
  r = which(!is.na(g_family))
  family_seen = row_index(r, g_family[r])
  genus_na_in_root = anyNA(g_genus)
  rows_of = function(env, x){
    if(is.na(x)) return(integer(0))
    r = env[[row_key(x)]]
    if(is.null(r)) integer(0) else r
  }
  # same as `x %fin% g_genus` and `x %fin% g_family`
  in_root_genus = function(x) if(is.na(x)) genus_na_in_root else !is.null(genus_rows[[row_key(x)]])
  in_root_family = function(x) if(is.na(x)) anyNA(g_family) else !is.null(family_seen[[row_key(x)]])
  # append a row (a new genus) to the root information; returns its index
  root_add_row = function(family, genus, basal_node, basal_time, root_node, root_time, only_sp){
    k = length(g_genus) + 1L
    g_family[k] <<- family
    g_genus[k] <<- genus
    g_basal_node[k] <<- basal_node
    g_basal_time[k] <<- basal_time
    g_root_node[k] <<- root_node
    g_root_time[k] <<- root_time
    g_n_genus[k] <<- 1L
    g_n_spp[k] <<- 1L
    g_only_sp[k] <<- only_sp
    if(is.na(genus)){
      genus_na_in_root <<- TRUE
      if(!is.na(family)) family_root_rows[[row_key(family)]] = c(family_root_rows[[row_key(family)]], k)
    } else {
      genus_rows[[row_key(genus)]] = c(genus_rows[[row_key(genus)]], k)
    }
    if(!is.na(family)) family_seen[[row_key(family)]] = c(family_seen[[row_key(family)]], k)
    k
  }

  # The growing tree lives in C++ (see gt_new() in src/rtrees_cpp.cpp): each
  # graft is O(1) and node numbers are assigned once at the end, so the cost
  # does not grow with (number of species x size of the mega-tree).
  vecs <- phylo_to_vecs(tree)
  gt <- gt_new(vecs$parent, vecs$branch.length, enc2utf8(vecs$label), ape::Ntip(tree))
  rm(vecs)
  # O(1) node-height (branching time) lookup; new nodes added via [[ <- ]] .
  node_hts_env <- list2env(as.list(ape::branching.times(tree)), hash = TRUE, parent = emptyenv())
  n_internal_initial <- ape::Nnode(tree)
  n_nodes_added <- 0L
  # Label of a new internal node: N<number of nodes>, skipping labels already
  # in the tree. A user's tree may already have such labels (e.g., a tree
  # derived by rtrees and saved with its node labels); a duplicated label
  # would send later grafts at that node to the wrong place.
  new_node_label <- function() {
    repeat {
      n_nodes_added <<- n_nodes_added + 1L
      lab <- paste0("N", n_internal_initial + n_nodes_added)
      if (is.na(gt_row(gt, lab))) return(lab)
    }
  }

  # nodes that can receive a family-level graft under random_below_basal:
  # genus / family basal and root nodes, plus every node added below
  gt_set_eligible(gt, unique(c(tree$genus_family_root$basal_node,
                               tree$genus_family_root$root_node)))

  n_spp_to_show_progress = 200
  show_progress = n_sp > n_spp_to_show_progress
  if(show_progress){
    progress <- create_progress_bar(.progress, label = "Grafting species")
    progress$init(n_sp)
    on.exit(progress$term())
  }

  close_genus_absent = character(0) # species whose close_genus is not in the tree

  for(i in seq_len(n_sp)){
    if(show_progress)
      progress$step()

    where_loc_i = where_loc_i2 = NA

    if(close_sp_specified){
      if(!is.na(sp_close_sp[i]) &
         sp_close_sp[i] %fin% tree$tip.label){
        where_loc_i = sp_close_sp[i]
      }
    }

    if(close_genus_specified){
      if(!is.na(sp_close_genus[i]) &
         sp_close_genus[i] != "" &
         sp_close_genus[i] %fin% tree_genus){
        sp_genus[i] = sp_close_genus[i]
        where_loc_i2 = sp_close_genus[i]
      } else {
        if(!is.na(sp_close_genus[i]) && sp_close_genus[i] != "")
          close_genus_absent = c(close_genus_absent, sp_species[i])
      }
    }

    if(!all_genus_in_tree & is.na(where_loc_i) & is.na(where_loc_i2)){
      if(is.na(sp_family[i]) |
         !in_root_family(sp_family[i])){
        graft_flag[i] = "No co-family species in the mega-tree"
        next()
      }
    }

    node_label_new = NULL
    add_above_node = FALSE
    fraction = 1/2
    new_genus_entry_added = FALSE  # set TRUE when we register a new genus in family fallback

    if(in_root_genus(sp_genus[i]) |
       !is.na(where_loc_i2) | !is.na(where_loc_i)){
      graft_flag[i] = "*"
      # tree has species in the same genus
      idx_row = rows_of(genus_rows, sp_genus[i])
      if(isTRUE(g_n_spp[idx_row] == 1) | !is.na(where_loc_i)) { # but only 1 species in this genus
        if(!is.na(where_loc_i)){# a close sp specified
          where_loc = where_loc_i
          wi_info <- gt_info(gt, gt_row(gt, where_loc_i))
          new_ht = wi_info$branch.length * (1 - fraction)
          node_label_new = new_node_label()
          node_hts_env[[node_label_new]] <- new_ht
          add_above_node = TRUE
          if(!in_root_genus(sp_genus[i])){
            # this is a new genus that has not in the tree
            par_label <- wi_info$parent_label
            nh_par <- node_hts_env[[par_label]]
            if(is.null(nh_par)) nh_par <- 0.0
            idx_row = root_add_row(family = sp_family[i],
                                   genus = sp_genus[i],
                                   basal_node = node_label_new,
                                   basal_time = new_ht,
                                   root_node = par_label,
                                   root_time = nh_par,
                                   only_sp = sp_species[i])
          }
        } else {
          where_loc = g_only_sp[idx_row]
          # the new tip will be bind to this species, in the half of its branch length (default frac)
          new_ht = g_basal_time[idx_row] * (1 - fraction)
          node_label_new = new_node_label()
          node_hts_env[[node_label_new]] <- new_ht
          add_above_node = TRUE
          g_only_sp[idx_row] = NA # now will be more than 1 sp in this genus
          g_basal_node[idx_row] = node_label_new
          g_basal_time[idx_row] = unname(new_ht)
        }
      } else { # more than 1 species in the genus
        where_loc = g_basal_node[idx_row] # at_basal_node: no new node added
        if(scenario == "random_below_basal"){ # randomly select a node in the genus and attach to it, no new node added
          sub = gt_internal_offspring(gt, where_loc)
          if(length(sub$label) > 0){
            sub_labels <- sub$label
            sub_bls    <- sub$branch.length
            potential_locs = c(where_loc, sub_labels)
            bls = sub_bls
            names(bls) = sub_labels
            bls = c(g_root_time[idx_row] - g_basal_time[idx_row], bls)
            names(bls)[1] = g_basal_node[idx_row]
            prob = bls/sum(bls)
            where_loc = sample(potential_locs, 1, prob = prob)
          }
        }
      }
    } else {
      # no species in the same genus in the tree, go up to family node
      graft_flag[i] = "**"
      idx_row = rows_of(family_root_rows, sp_family[i])

      if(g_n_spp[idx_row] == 1) { # but only 1 species in this family
        where_loc = g_only_sp[idx_row]
        # the new tip will be bind to this species, in the half of its branch length (default frac)
        new_ht = g_basal_time[idx_row] * (1 - fraction)
        node_label_new = new_node_label()
        node_hts_env[[node_label_new]] <- new_ht
        add_above_node = TRUE
        root_add_row(family = sp_family[i],
                     genus = sp_genus[i],
                     basal_node = node_label_new,
                     basal_time = unname(new_ht),
                     root_node = g_basal_node[idx_row],
                     root_time = g_basal_time[idx_row],
                     only_sp = sp_species[i])
      } else { # more than 1 species; can be the same genus or different genus
        where_loc = g_basal_node[idx_row] # for scenario 1, no new node added
        if(scenario == "random_below_basal"){ # randomly select a node in the family, no new node added
          # only bind to genus/family basal node, not within genus nodes
          sub = gt_internal_offspring(gt, where_loc, eligible_only = TRUE)
          # test all internal descendants, not only the eligible ones, so that
          # the random number stream (hence results for a given seed) is
          # unchanged from earlier versions
          if(sub$n_internal > 0){
            potential_locs = c(where_loc, sub$label)
            bls = sub$branch.length
            names(bls) = sub$label
            bls = c(g_root_time[idx_row] - g_basal_time[idx_row], bls)
            names(bls)[1] = g_basal_node[idx_row]
            prob = bls/sum(bls)
            where_loc = sample(potential_locs, 1, prob = prob)
          }
        }
        # if(scenario == "at_or_above_basal"){ # insert new node and bind tip above family basal node
        #   add_above_node = TRUE
        #   if(2 * root_sub$root_time / 3 > root_sub$basal_time){
        #     fraction = (2 * root_sub$root_time / 3 - root_sub$basal_time) /
        #       (root_sub$root_time - root_sub$basal_time)
        #   }
        #   new_ht = unname(root_sub$basal_time + (root_sub$root_time - root_sub$basal_time) * (1 - fraction))
        #   # here is the node height, but in bind_tip, it is the length between a parent and a node,
        #   # thus 1 - fraction
        #   n_nodes_added <- n_nodes_added + 1L
        #   node_label_new = paste0("N", n_internal_initial + n_nodes_added)
        #   node_hts_env[[node_label_new]] <- new_ht
        #   all_eligible_nodes = c(all_eligible_nodes, node_label_new)
        #   tree$genus_family_root$basal_node[idx_row] = node_label_new # new basal node
        #   tree$genus_family_root$basal_time[idx_row] = new_ht
        #   tree$genus_family_root = tibble::add_row(tree$genus_family_root,
        #                                            family = sp_out_tree$family[i],
        #                                            genus = sp_out_tree$genus[i],
        #                                            basal_node = node_label_new,
        #                                            basal_time = new_ht,
        #                                            root_node = root_sub$root_node,
        #                                            root_time = root_sub$root_time,
        #                                            n_genus = 1,
        #                                            n_spp = 1,
        #                                            only_sp = sp_out_tree$species[i])
        # }
        # Register a new genus entry only when there are additional missing
        # species from the same new genus, so they form a polytomy clade above
        # the first attached species rather than scattering at the family basal node.
        # (This genus is not in the root information yet, so every later
        # species of the same genus is such a species.)
        if (genus_dup_later[i]) {
          root_add_row(family     = sp_family[i],
                       genus      = sp_genus[i],
                       basal_node = g_basal_node[idx_row],
                       basal_time = g_basal_time[idx_row],
                       root_node  = g_root_node[idx_row],
                       root_time  = g_root_time[idx_row],
                       only_sp    = sp_species[i])
          new_genus_entry_added = TRUE
        }
      }
      # update genus number
      g_n_genus[idx_row] = g_n_genus[idx_row] + 1
    }

    # ---- Graft ----
    if(length(where_loc) != 1 || is.na(where_loc)) {
      sp_i = sp_species[i]
      cli::cli_abort("Cannot find where to graft {.val {sp_i}}.", .internal = TRUE)
    }
    nh_val <- node_hts_env[[where_loc]]
    if(is.null(nh_val)) nh_val <- 0.0
    new_rows <- gt_graft(gt, where = where_loc,
                         tip_label = sp_species[i],
                         node_label = if (!is.null(node_label_new)) node_label_new else "",
                         frac = fraction, new_node_above = add_above_node,
                         node_height = nh_val)
    if (scenario == "random_below_basal" && new_genus_entry_added) {
      # Correct basal_time to the actual branch length of the first species after
      # random placement (may differ from the family basal time used as initial estimate).
      g_basal_time[length(g_basal_time)] <-
        gt_info(gt, new_rows[length(new_rows)])$branch.length
    }

    # update n_spp in the root information
    g_n_spp[idx_row] = g_n_spp[idx_row] + 1
  }
  sp_out_tree$status = graft_flag
  sp_out_tree$genus = sp_genus

  # ---- Post-loop: materialise the final tree (rows already in node order) ----
  tree_full = vecs_to_phylo(gt_export(gt))
  rm(gt)
  
  if(length(close_genus_absent)){
    cli::cli_warn("For {length(close_genus_absent)} species, the genus in {.field close_genus} is not in the mega-tree and was ignored: {.val {close_genus_absent}}.")
  }

  n_genus_level = sum(sp_out_tree$status == "*")
  n_family_level = sum(sp_out_tree$status == "**")
  if(n_genus_level > 0) {
    cli::cli_inform("{n_genus_level} species added at genus level (*).")
  }
  if(n_family_level > 0) {
    cli::cli_inform("{n_family_level} species added at family level (**).")
  }

  # report skipped species before the check below, so that users see why too
  # few species could be placed
  sp_no_family = sp_out_tree$species[sp_out_tree$status == "No co-family species in the mega-tree"]
  if(length(sp_no_family)){
    cli::cli_inform(c(
      "{length(sp_no_family)} species skipped, as the mega-tree has no species of {?its/their} famil{?y/ies}: {.val {sp_no_family}}.",
      "i" = "If the family is unknown or wrong, give it in a {.field family} column of {.arg sp_list} (see {.fn sp_list_df})."
    ))
  }

  if(sum(tree_full$tip.label %fin% sp_list$species) < 2)
    rtrees_abort("Fewer than two species could be placed on the mega-tree; a phylogeny needs at least two.",
                 "too_few_species")
  tree_sub = castor::get_subtree_with_tips(tree_full, sp_list$species)$subtree
  # the C++ grafting round-trip drops the UTF-8 flag from the labels it returns
  tree_sub$tip.label = enc2utf8(tree_sub$tip.label)

  # in case of non ultrametric
  if(ape::is.ultrametric(tree) & !ape::is.ultrametric(tree_sub)){
    ntips = ape::Ntip(tree_sub)
    ages_tips = castor::get_all_distances_to_root(tree_sub)[1 : ntips]
    ages_diff = round(ages_tips - stats::median(ages_tips), 3) # the most common age should be the median
    tree_sub_df = tidytree::as_tibble(tree_sub)
    stopifnot(all(!tree_sub_df$node[1:ntips] %in% tree_sub_df$parent))
    tree_sub_df$branch.length[1:ntips] = pmax(0, tree_sub_df$branch.length[1:ntips] - ages_diff)
    tree_sub = tidytree::as.phylo(tree_sub_df)
    # ultrametric
    tree_sub = castor::extend_tree_to_height(tree_sub)$tree
  }
  
  # add trailing *
  grafted = sp_out_tree[sp_out_tree$status %fin% c("*", "**"), ]
  grafted = grafted[!duplicated(grafted$species), ] # one status per species
  grafted$sp2 = paste0(grafted$species, grafted$status)
  wid = which(tree_sub$tip.label %fin% grafted$species)
  # match() rather than a join: a join can return more rows than `wid` if a
  # species appears more than once, which silently shifts every label after it
  tree_sub$tip.label[wid] = grafted$sp2[match(tree_sub$tip.label[wid], grafted$species)]
  
  graft_status = tibble::tibble(tip_label = tree_sub$tip.label)
  graft_status$species = gsub("\\*", "", graft_status$tip_label)
  graft_status$status = ifelse(grepl("\\*{2}$", graft_status$tip_label), "grafted at family level",
                      ifelse(grepl("[^*]\\*{1}$", graft_status$tip_label), "grafted at genus level",
                             "existing species in the megatree"))
  
  if(length(sp_no_family)){
    graft_status = dplyr::bind_rows(graft_status, 
                                    data.frame(species = sp_no_family, 
                                                  status = rep("skipped as no co-family in the megatree", 
                                                               length(sp_no_family)))
    )
  }
  
  if(!show_grafted){
    tree_sub = rm_stars(tree_sub)
    graft_status$tip_label = gsub("\\*", "", graft_status$tip_label)
  }
  
  tree_sub$graft_status = graft_status
  
  tree_sub = ape::ladderize(tree_sub)
  tree_sub$Nnode = as.integer(tree_sub$Nnode)

  return(tree_sub)
}
