# Errors raised by rtrees have the class "rtrees_error" and a more specific
# class "rtrees_error_<type>", so that code (e.g. a Shiny app) can tell them
# apart without matching the wording:
#
# - bad_input:         `sp_list` or another argument is not usable
# - bad_tree:          `tree` is not a usable phylogeny
# - unknown_taxon:     `taxon` has no mega-tree or classification in rtrees
# - no_taxon:          the family of some species is needed but unknown
# - too_few_species:   fewer than two species to build a phylogeny from
#
# The message is a cli format string, interpolated in the caller's frame, so
# values (species names, ...) must be passed as `{variable}`, never pasted
# into the format string.
rtrees_abort <- function(message, type, ..., call = rlang::caller_env(),
                         .envir = parent.frame()) {
  cli::cli_abort(message,
    class = c(paste0("rtrees_error_", type), "rtrees_error"),
    ..., call = call, .envir = .envir
  )
}
