# Speed comparisons for vignettes/speed.Rmd ----
#
# Times get_tree() of the current rtrees, get_tree() of the rtrees release on
# CRAN, and V.PhyloMaker2::phylo.maker() on the same species lists, plus
# add_root_info() on a whole mega-tree. Each tool runs in its own R process.
#
# Usage, from the package root:
#   Rscript data-raw/speed_test.R lists                 # make the species lists
#   Rscript data-raw/speed_test.R rtrees     <out.rds>  # rtrees on .libPaths()
#   Rscript data-raw/speed_test.R vphylomaker2 <out.rds>
#   Rscript data-raw/speed_test.R root_info  <out.rds>
#   Rscript data-raw/speed_test.R combine <out.rds> ... # -> inst/extdata
# To time the CRAN release, install it into its own library and put that
# library first, e.g. `R_LIBS=~/cranlib Rscript data-raw/speed_test.R rtrees ...`.

args <- commandArgs(trailingOnly = TRUE)
lists_file <- "data-raw/speed_test_lists.rds"
n_missing <- c(50, 500, 1000, 2000, 3000, 5000)
n_in <- 500  # species already in the mega-trees
n_rep <- 3
quick <- nzchar(Sys.getenv("BENCH_QUICK")) # smoke test: smallest list, 1 run
if (quick) n_rep <- 1

time_it <- function(expr) {
  gc(FALSE)
  unname(system.time(expr)["elapsed"])
}

if (args[1] == "lists") {
  # Species missing from both mega-trees (rtrees' tree_plant_otl and
  # V.PhyloMaker2's GBOTB.extended.TPL), so that both tools graft all of them.
  # 90% are new species of a genus in both trees (grafted at genus level), with
  # genera drawn in proportion to their number of tips; 10% are species of
  # genera in neither tree but of a family in both (grafted at family level).
  # Each tool gets the family from its own classification.
  library(V.PhyloMaker2)
  set.seed(2026)
  otl <- megatrees::tree_plant_otl
  vpm <- tips.info.TPL
  shared <- intersect(otl$tip.label, vpm$species)
  shared_genus_tips <- shared[rtrees:::genus_of(shared) %in% vpm$genus]
  gen_fam_vpm <- unique(vpm[c("genus", "family")])
  gen_fam_vpm <- gen_fam_vpm[!duplicated(gen_fam_vpm$genus), ]
  cls <- subset(rtrees::classifications, taxon == "plant")
  fam_both <- intersect(otl$genus_family_root$family, nodes.info.1.TPL$family)
  new_genera <- cls[!cls$genus %in% c(rtrees:::genus_of(otl$tip.label), vpm$genus) &
                      cls$family %in% fam_both, c("genus", "family")]

  make_list <- function(n) {
    n_fam <- round(n / 10)
    g_gen <- rtrees:::genus_of(sample(shared_genus_tips, n - n_fam, replace = TRUE))
    g_fam <- new_genera[sample(nrow(new_genera), n_fam, replace = TRUE), ]
    missing <- data.frame(
      species = paste0(c(g_gen, g_fam$genus), "_bench", seq_len(n)),
      genus = c(g_gen, g_fam$genus)
    )
    present <- data.frame(species = sample(shared, n_in))
    present$genus <- rtrees:::genus_of(present$species)
    sp <- rbind(present, missing)
    sp_rtrees <- dplyr::left_join(sp, cls[c("genus", "family")], by = "genus")
    sp_vpm <- sp
    sp_vpm$family <- ifelse(sp$genus %in% gen_fam_vpm$genus,
                            gen_fam_vpm$family[match(sp$genus, gen_fam_vpm$genus)],
                            sp_rtrees$family)
    list(rtrees = sp_rtrees, vphylomaker2 = sp_vpm)
  }
  lists <- lapply(n_missing, make_list)
  names(lists) <- n_missing
  saveRDS(lists, lists_file)
  quit(save = "no")
}

if (args[1] == "rtrees") {
  library(rtrees)
  lists <- readRDS(lists_file)
  if (quick) lists <- lists[1]
  version <- as.character(packageVersion("rtrees"))
  invisible(get_tree(lists[[1]]$rtrees, taxon = "plant", mc_cores = 1)) # warm up
  out <- list()
  for (scenario in c("at_basal_node", "random_below_basal")) {
    for (n in names(lists)) {
      for (i in seq_len(n_rep)) {
        set.seed(i)
        tm <- time_it(tr <- get_tree(lists[[n]]$rtrees, taxon = "plant",
                                     scenario = scenario, mc_cores = 1))
        n_grafted <- sum(grepl("grafted", tr$graft_status$status))
        out[[length(out) + 1]] <- data.frame(
          tool = paste("rtrees", version), scenario = scenario,
          n_missing = as.numeric(n), rep = i, time = tm, n_grafted = n_grafted)
        message(tail(out, 1)[[1]][, c("scenario", "n_missing", "time")])
      }
    }
  }
  saveRDS(do.call(rbind, out), args[2])
  quit(save = "no")
}

if (args[1] == "vphylomaker2") {
  library(V.PhyloMaker2)
  lists <- readRDS(lists_file)
  if (quick) lists <- lists[1]
  version <- as.character(packageVersion("V.PhyloMaker2"))
  invisible(phylo.maker(lists[[1]]$vphylomaker2, scenarios = "S1"))
  out <- list()
  for (n in names(lists)) {
    for (i in seq_len(n_rep)) {
      tm <- time_it(tr <- phylo.maker(lists[[n]]$vphylomaker2, scenarios = "S1"))
      out[[length(out) + 1]] <- data.frame(
        tool = paste("V.PhyloMaker2", version), scenario = "at_basal_node",
        n_missing = as.numeric(n), rep = i, time = tm,
        n_grafted = sum(tr$species.list$status == "bind"))
      message(tail(out, 1)[[1]][, c("n_missing", "time")])
    }
  }
  saveRDS(do.call(rbind, out), args[2])
  quit(save = "no")
}

if (args[1] == "root_info") {
  # Prepare a whole mega-tree for grafting, as for a user-provided tree.
  library(rtrees)
  version <- as.character(packageVersion("rtrees"))
  out <- list()
  for (tree_name in c("tree_fish_12k", "tree_plant_otl")) {
    tree <- getExportedValue("megatrees", tree_name)
    tree$genus_family_root <- NULL
    cls_i <- subset(rtrees::classifications,
                    taxon == if (tree_name == "tree_plant_otl") "plant" else "fish")
    tm <- time_it(add_root_info(tree, classification = cls_i))
    out[[length(out) + 1]] <- data.frame(
      tool = paste("rtrees", version), tree = tree_name,
      n_tips = length(tree$tip.label), time = tm)
    message(tree_name, ": ", tm)
  }
  saveRDS(do.call(rbind, out), args[2])
  quit(save = "no")
}

if (args[1] == "combine") {
  res <- lapply(args[-1], readRDS)
  is_root <- vapply(res, function(x) "tree" %in% names(x), logical(1))
  machine <- paste0(system("sysctl -n machdep.cpu.brand_string", intern = TRUE),
                    ", ", R.version.string)
  speed <- list(get_tree = do.call(rbind, res[!is_root]),
                add_root_info = do.call(rbind, res[is_root]),
                machine = machine, date = Sys.Date())
  saveRDS(speed, "inst/extdata/rtrees_speed.rds")
}
