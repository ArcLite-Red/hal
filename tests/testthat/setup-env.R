# hal reads default settings from the environment (see "Defaults from
# .Renviron" in ?hal_configure). Clear them for the whole run so a
# developer's own .Renviron cannot change test results; tests that need a
# value set it locally.
# The once-per-session vscode deprecation warning would otherwise fire in
# whichever vscode test happens to run first. Mark it as already shown; the
# deprecation tests reset it locally (local_vscode_warning_unshown()).
local({
  dep <- hal:::.hal_deprecation_env
  dep$vscode <- TRUE
  withr::defer(dep$vscode <- NULL, envir = testthat::teardown_env())
})

withr::local_envvar(
  HAL_BACKEND = NA, HAL_MODEL_COPILOT = NA, HAL_MODEL_CLAUDE = NA,
  HAL_MODEL_VSCODE = NA, COPILOT_MODEL = NA,
  # Token variables the Copilot CLI reads (hal checks them for classic tokens).
  COPILOT_GITHUB_TOKEN = NA, GH_TOKEN = NA, GITHUB_TOKEN = NA,
  .local_envir = testthat::teardown_env()
)
