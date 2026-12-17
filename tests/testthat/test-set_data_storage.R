test_that("set_data_storage saves path in user config dir and creates directory", {
  cfg_dir <- withr::local_tempdir("cfg_empty_")
  withr::local_envvar(c(R_USER_CONFIG_DIR = cfg_dir))

  # Personal data_loc.rds should not be bundled inside the package directory
  expect_false(nzchar(system.file("data_loc.rds", package = "picMaps")))

  legacy_src <- file.path(system.file(package = "picMaps"), "inst", "data_loc.rds")
  if (!file.exists(legacy_src)) {
    expect_error(get_data_loc(), "needs to be specified")
  }

  target <- file.path(withr::local_tempdir("storage_parent_"), "nested_picmaps_data")
  expect_false(dir.exists(target))

  ret <- set_data_storage(target)
  expect_true(dir.exists(target))
  expect_equal(get_data_loc(), normalizePath(target, winslash = "/", mustWork = FALSE))
  expect_equal(ret, get_data_loc())

  cfg_rds <- file.path(tools::R_user_dir("picMaps", which = "config"), "data_loc.rds")
  expect_true(file.exists(cfg_rds))

  # Updating storage path overwrites existing config cleanly
  target2 <- file.path(withr::local_tempdir("storage_parent2_"), "updated_data")
  set_data_storage(target2)
  expect_equal(get_data_loc(), normalizePath(target2, winslash = "/", mustWork = FALSE))
})
