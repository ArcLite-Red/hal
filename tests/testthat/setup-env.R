# hal reads default settings from the environment (see "Defaults from
# .Renviron" in ?hal_configure). Clear them for the whole run so a
# developer's own .Renviron cannot change test results; tests that need a
# value set it locally.
withr::local_envvar(
  HAL_BACKEND = NA, HAL_MODEL_COPILOT = NA, HAL_MODEL_CLAUDE = NA,
  HAL_MODEL_VSCODE = NA, COPILOT_MODEL = NA,
  .local_envir = testthat::teardown_env()
)
