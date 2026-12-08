test_that("check_sp_list() predicts placements and flags names", {
  sp <- c("Rosa_canina", "Rosa canina ", "Rosa_novus", "Sorbus_aucuparia",
          "Quercus_alba", "Fakegenus_novus", NA, "Rubus sp.", "Geum")
  expect_message(
    d <- check_sp_list(sp, tree = test_tree, taxon = "plant"),
    "Checked 9 names"
  )
  expect_s3_class(d, "tbl_df")
  expect_equal(d$input, sp)
  expect_equal(d$placement, c(
    "in the megatree", "in the megatree", "to graft at genus level",
    "to graft at family level", "to skip: family not in the megatree",
    "to skip: family unknown", "missing name", "to graft at genus level",
    "to graft at genus level"
  ))
  expect_equal(d$family[4], "Rosaceae")
  expect_match(d$note[1], "duplicated")
  expect_match(d$note[2], "duplicated")
  expect_true(is.na(d$note[3]))
  expect_match(d$note[8], "qualifier")
  expect_match(d$note[9], "no epithet")
  expect_true(is.na(d$note[7]))
})

test_that("check_sp_list() notes unusual characters and capitalization", {
  d <- suppressMessages(check_sp_list(
    c("Rosa_Canina", "Rosa_can1na", "ROSA_canina"), tree = test_tree, taxon = "plant"
  ))
  expect_match(d$note[1], "unusual capitalization")
  expect_match(d$note[2], "unusual characters")
  expect_match(d$note[3], "unusual capitalization")
  # hybrid signs are fine
  d <- suppressMessages(check_sp_list(
    c("\u00d7Agropogon_lutosus", "X_Agropogon_lutosus"), tree = test_tree, taxon = "plant"
  ))
  expect_true(all(is.na(d$note)))
})

test_that("check_sp_list() finds subspecies tips, uses the first tree, reads data frames", {
  tr <- ape::read.tree(text = "((Rosa_canina_var_x:1,Rubus_odoratus:1):1,Geum_rivale:2);")
  d <- suppressMessages(check_sp_list(c("Rosa_canina", "Rubus_odoratus"),
                                      tree = c(tr, test_tree), taxon = "plant"))
  expect_equal(d$placement, c("in the megatree as a subspecies or variety", "in the megatree"))

  # family from the data frame, no taxon needed
  df <- tibble::tibble(species = c("Rosa_novus", "Sorbus_aucuparia", "Abies_alba"),
                       genus = c("Rosa", "Sorbus", "Abies"),
                       family = c("Rosaceae", "Rosaceae", "Pinaceae"))
  d <- suppressMessages(check_sp_list(df, tree = test_tree))
  expect_equal(d$placement, c("to graft at genus level", "to graft at family level",
                              "to skip: family not in the megatree"))

  # phylomatic format
  d <- suppressMessages(check_sp_list("rosaceae/Rosa/Rosa_novus", tree = test_tree))
  expect_equal(d$family, "Rosaceae")
  expect_equal(d$placement, "to graft at genus level")
})

test_that("check_sp_list() errors on bad input", {
  expect_error(check_sp_list(list(1), tree = test_tree), class = "rtrees_error_bad_input")
  expect_error(check_sp_list(data.frame(x = 1), tree = test_tree), class = "rtrees_error_bad_input")
  expect_error(check_sp_list("Rosa_canina", tree = "not a tree"), class = "rtrees_error_bad_tree")
  expect_error(check_sp_list("Rosa_canina", taxon = "dinosaur"), class = "rtrees_error_unknown_taxon")
  expect_error(check_sp_list("Rosa_canina"), class = "rtrees_error_bad_input")
})
