# hal reads default settings from the environment (see "Defaults from
# .Renviron" in ?hal_configure). Clear them for the whole run so a
# developer's own .Renviron cannot change test results; tests that need a
# value set it locally.
withr::local_envvar(
  HAL_BACKEND = NA, HAL_MODEL_COPILOT = NA, HAL_MODEL_CLAUDE = NA,
  COPILOT_MODEL = NA,
  # Token variables the Copilot CLI reads (hal checks them for classic tokens).
  COPILOT_GITHUB_TOKEN = NA, GH_TOKEN = NA, GITHUB_TOKEN = NA,
  .local_envir = testthat::teardown_env()
)

# hal_do() rewrites its own call in the open RStudio editor after a
# successful run (edit-in-place). Tests must never touch the developer's
# files, so turn it off for the whole run.
withr::local_options(hal.edit_in_place = FALSE,
                     .local_envir = testthat::teardown_env())
