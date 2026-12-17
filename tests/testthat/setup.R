test_cfg_root <- tempfile("picmaps_test_cfg_")
dir.create(test_cfg_root, recursive = TRUE, showWarnings = FALSE)

withr::local_envvar(
  c(R_USER_CONFIG_DIR = test_cfg_root),
  .local_envir = testthat::teardown_env()
)
withr::defer(
  unlink(test_cfg_root, recursive = TRUE),
  testthat::teardown_env()
)
