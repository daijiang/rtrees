#' Basic check of a species list before deriving a phylogeny
#'
#' Reports, for each species, where [get_tree()] would place it on the
#' mega-tree (already in it, grafted at genus or family level, or skipped), and
#' flags names that look unusual. Nothing is changed: use it to find names to fix
#' before calling [get_tree()].
#'
#' @section Checking species names is up to the user:
#' rtrees matches species names exactly, after removing white space around them,
#' replacing spaces by underscores, and capitalizing the first letter. It does not
#' correct misspelled names or resolve synonyms. A name that does not match a tip
#' of the mega-tree, for example because of a typo or because the mega-tree uses
#' another name for the species, is treated as a species missing from the
#' mega-tree: it is grafted next to its genus or family, or skipped. It is therefore
#' the user's responsibility to check and standardize the species names (e.g.,
#' against the taxonomy used by the mega-tree) before deriving a phylogeny. This
#' function only does a basic check to help with that.
#'
#' @inheritParams get_tree
#' @param tree A mega-tree (`phylo`), or a set of mega-trees (`multiPhylo`), in which
#'   case the first one is used. If missing, the default mega-tree of `taxon` is used,
#'   as in [get_tree()].
#' @return A tibble with one row per element of `sp_list` and columns:
#' - `input`: the name as given;
#' - `species`, `genus`, `family`: the name as used by [get_tree()], its genus, and its
#'   family (from `sp_list` or from [classifications]);
#' - `placement`: `"in the megatree"`, `"in the megatree as a subspecies or variety"`
#'   (the species takes the place of such a tip), `"to graft at genus level"`,
#'   `"to graft at family level"`, `"to skip: family unknown"`,
#'   `"to skip: family not in the megatree"`, or `"missing name"`;
#' - `note`: possible problems with the name: no epithet, unusual characters,
#'   unusual capitalization, a qualifier such as `sp.`, `cf.`, or `aff.`, or a
#'   duplicated name; `NA` if none.
#'
#' A summary is printed as a message.
#'
#' The placement is a prediction based on the genera and families of the
#' mega-tree; it ignores the `close_sp` and `close_genus` columns.
#' @export
#' @examples
#' check_sp_list(
#'   c("Serrasalmus geryi", "Careproctus_reinhardti", "Gobiomorphus_coxi",
#'     "Periophthalmus sp.", "Fakegenus_novus"),
#'   taxon = "fish"
#' )
check_sp_list <- function(sp_list, tree, taxon = NULL,
                          fish_tree = c("timetree", "all-taxon"),
                          mammal_tree = c("vertlife", "phylacine"),
                          bee_tree = c("maximum-likelihood", "bootstrap"),
                          plant_tree = c("tree_plant_otl", "tree_plant_Carruthers",
                                         "tree_plant_n100_Carruthers")) {
  if (missing(tree)) {
    tree <- default_megatree(taxon,
      plant_tree = match.arg(plant_tree), fish_tree = match.arg(fish_tree),
      mammal_tree = match.arg(mammal_tree), bee_tree = match.arg(bee_tree)
    )
  }
  if (inherits(tree, "multiPhylo") ||
      (is.list(tree) && !inherits(tree, "phylo") && length(tree) > 0)) {
    tree <- tree[[1]]
  }
  if (!inherits(tree, "phylo")) {
    rtrees_abort("{.arg tree} must be a phylogeny ({.cls phylo}) or a list of phylogenies ({.cls multiPhylo}).", "bad_tree")
  }

  d <- sp_table(sp_list)
  supported <- !is.null(taxon) && taxon %in% rtrees::taxa_supported
  cls <- if (supported) {
    rtrees::classifications[rtrees::classifications$taxon == taxon, c("genus", "family")]
  } else {
    NULL
  }
  if (!"family" %in% names(d)) {
    d$family <- if (supported) cls$family[match(d$genus, cls$genus)] else NA_character_
  }

  # genera and families of the mega-tree
  tips <- gsub("[*]*$", "", enc2utf8(tree$tip.label))
  tree_genus <- unique(genus_of(tips))
  tree_family <- if (!is.null(tree$genus_family_root)) {
    tree$genus_family_root$family
  } else { # a user's tree: families of its genera, as get_tree() finds them
    cls_tree <- if (supported) cls else unique(d[!is.na(d$family), c("genus", "family")])
    cls_tree$family[match(tree_genus, cls_tree$genus)]
  }
  tree_family <- unique(tree_family[!is.na(tree_family)])

  # placement, as in get_one_tree()
  missing_name <- is.na(d$species) | d$species == ""
  in_tree <- !missing_name & d$species %in% tips
  sub_tips <- tolower(tips[grepl("_.*_", tips)])
  as_subsp <- !missing_name & !in_tree & vapply(
    tolower(paste0(d$species, "_")),
    function(prefix) any(startsWith(sub_tips, prefix)), logical(1)
  )
  family_known <- !is.na(d$family) & d$family != ""
  placement <- rep("to skip: family not in the megatree", nrow(d))
  placement[!family_known] <- "to skip: family unknown"
  placement[family_known & d$family %in% tree_family] <- "to graft at family level"
  placement[d$genus %in% tree_genus] <- "to graft at genus level"
  placement[as_subsp] <- "in the megatree as a subspecies or variety"
  placement[in_tree] <- "in the megatree"
  placement[missing_name] <- "missing name"
  d$placement <- placement
  d$note <- name_notes(d$species, missing_name)

  report_sp_check(d, ape::Ntip(tree))
  d
}

# One row per element of `sp_list`, with names cleaned as sp_list_df() does.
sp_table <- function(sp_list) {
  if (is.factor(sp_list)) sp_list <- as.character(sp_list)
  if (is.character(sp_list)) {
    if (length(sp_list) && all(grepl("/", sp_list, fixed = TRUE))) { # family/genus/species
      parts <- strsplit(sp_list, "/", fixed = TRUE)
      part <- function(k) trimws(vapply(parts, function(x) x[k], character(1)))
      return(tibble::tibble(
        input = sp_list, species = clean_sp_names(part(3)),
        genus = cap_first_letter(part(2)), family = cap_first_letter(part(1))
      ))
    }
    species <- clean_sp_names(sp_list)
    return(tibble::tibble(input = sp_list, species = species, genus = genus_of(species)))
  }
  if (!is.data.frame(sp_list)) {
    rtrees_abort("{.arg sp_list} must be a character vector or a data frame.", "bad_input",
                 call = rlang::caller_env(2))
  }
  if (!"species" %in% names(sp_list)) {
    rtrees_abort("{.arg sp_list} must have a column named {.field species}.", "bad_input",
                 call = rlang::caller_env(2))
  }
  input <- as.character(sp_list$species)
  species <- clean_sp_names(input)
  d <- tibble::tibble(input = input, species = species)
  d$genus <- if ("genus" %in% names(sp_list)) {
    cap_first_letter(trimws(as.character(sp_list$genus)))
  } else {
    genus_of(species)
  }
  if ("family" %in% names(sp_list)) d$family <- trimws(as.character(sp_list$family))
  d
}

# Basic, format-only notes on species names.
name_notes <- function(species, missing_name) {
  ok <- !missing_name
  sp <- ifelse(ok, species, "")
  bare <- sub("^([Xx]_|\u00d7_?)", "", sp) # without a hybrid sign
  genus <- sub("_.*$", "", bare)
  rest <- ifelse(grepl("_", bare), sub("^[^_]*_", "", bare), "")
  tokens <- strsplit(tolower(rest), "_", fixed = TRUE)
  qualifiers <- c("sp", "sp.", "spp", "spp.", "cf", "cf.", "aff", "aff.",
                  "nr", "nr.", "indet", "indet.")
  checks <- list(
    "no epithet" = ok & !grepl("_", bare),
    "unusual characters" = ok & grepl("[^A-Za-z_.\u00d7-]", sp),
    "unusual capitalization" = ok & (!grepl("^[A-Z][a-z-]*$", genus) | grepl("[A-Z]", rest)),
    "qualifier (sp., cf., aff., ...)" = ok & vapply(tokens, function(x) any(x %in% qualifiers), logical(1)),
    "duplicated" = ok & (duplicated(sp) | duplicated(sp, fromLast = TRUE))
  )
  notes <- vapply(seq_along(sp), function(i) {
    hit <- names(checks)[vapply(checks, `[`, logical(1), i)]
    if (length(hit)) paste(hit, collapse = "; ") else NA_character_
  }, character(1))
  notes
}

report_sp_check <- function(d, n_tips) {
  n <- nrow(d)
  levels <- c(
    "in the megatree", "in the megatree as a subspecies or variety",
    "to graft at genus level", "to graft at family level",
    "to skip: family unknown", "to skip: family not in the megatree", "missing name"
  )
  counts <- table(factor(d$placement, levels = levels))
  counts <- counts[counts > 0]
  bullets <- stats::setNames(
    sprintf("%d %s", as.integer(counts), names(counts)),
    rep("*", length(counts))
  )
  n_note <- sum(!is.na(d$note))
  # the bullets hold only counts and fixed text, so they are safe as cli
  # format strings
  msg <- c("Checked {n} name{?s} against a mega-tree of {n_tips} tips:", bullets)
  if (n_note > 0) {
    msg <- c(msg, "!" = "{n_note} name{?s} with notes (column {.field note}).")
  }
  msg <- c(msg, "i" = "Names are matched exactly; misspelled names and synonyms are not recognized (see {.help rtrees::check_sp_list}).")
  cli::cli_inform(msg)
}
