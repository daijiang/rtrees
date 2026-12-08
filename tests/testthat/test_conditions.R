test_that("errors have rtrees classes", {
  expect_error(get_tree(c("A_b", "C_d")), class = "rtrees_error_bad_input")
  expect_error(get_tree(c("A_b", "C_d"), taxon = "dinosaur"), class = "rtrees_error_unknown_taxon")
  expect_error(get_tree(c("A_b", "C_d"), tree = "not a tree"), class = "rtrees_error_bad_tree")
  expect_error(get_tree("Rosa_canina", tree = test_tree, taxon = "plant"),
               class = "rtrees_error_too_few_species")
  expect_error(suppressWarnings(suppressMessages(
    get_tree(c("Rosa_canina", "Abies_alba"), tree = test_tree, taxon = "plant")
  )), class = "rtrees_error_too_few_species")
  expect_error(get_tree(c("Rosa_canina", "Fakegenus_novus"), tree = test_tree, tree_by_user = TRUE),
               class = "rtrees_error_no_taxon")
  expect_error(sp_list_df(c("A_b", "C_d"), taxon = "dinosaur"), class = "rtrees_error_unknown_taxon")
  expect_error(bind_tip(test_tree, where = "Not_a_tip", tip_label = "X_y"), class = "rtrees_error_bad_input")
  # every rtrees error also has the parent class
  expect_error(get_tree(c("A_b", "C_d")), class = "rtrees_error")
})

test_that("progress bars", {
  p <- create_progress_bar("none")
  expect_silent({p$init(3); p$step(); p$term()})
  # no cli bar outside interactive sessions (tests, scripts, R CMD check)
  p <- create_progress_bar("text", label = "test")
  expect_silent({p$init(3); p$step(); p$term()})
  expect_warning(p <- create_progress_bar("bogus"), "Unknown progress bar")
  expect_silent({p$init(3); p$step(); p$term()})
  # a custom object is used as is, as in the Shiny app
  n <- 0
  custom <- list(init = function(x) NULL, step = function() n <<- n + 1, term = function() NULL)
  expect_identical(create_progress_bar(custom), custom)
})
