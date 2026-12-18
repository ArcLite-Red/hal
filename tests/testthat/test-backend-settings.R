# Backend and model defaults: R option > environment variable (.Renviron) >
# automatic default, with the source reported. See "Defaults from .Renviron"
# in ?hal_configure.

local_clean_settings <- function(env = parent.frame()) {
  withr::local_options(hal.backend = NULL, hal.default_model = NULL, .local_envir = env)
  withr::local_envvar(
    HAL_BACKEND = NA, HAL_MODEL_COPILOT = NA, HAL_MODEL_CLAUDE = NA,
    HAL_MODEL_VSCODE = NA, COPILOT_MODEL = NA, POSITRON_VERSION = NA,
    .local_envir = env
  )
}

test_that("backend: option wins over HAL_BACKEND, which wins over auto", {
  local_clean_settings()
  expect_identical(hal:::.hal_backend_setting(),
                   list(value = "copilot", source = "auto (default)"))

  withr::local_envvar(HAL_BACKEND = "claude")
  expect_identical(hal:::.hal_backend(), "claude")
  expect_identical(hal:::.hal_backend_setting()$source, "HAL_BACKEND environment variable")

  withr::local_options(hal.backend = "vscode")
  expect_identical(hal:::.hal_backend(), "vscode")
  expect_identical(hal:::.hal_backend_setting()$source, "hal.backend option")

  # An explicit argument still wins over everything.
  expect_identical(hal:::.hal_backend("copilot"), "copilot")
})

test_that("an invalid HAL_BACKEND errors and names where it came from", {
  local_clean_settings()
  withr::local_envvar(HAL_BACKEND = "bogus")
  expect_error(hal:::.hal_backend(), "HAL_BACKEND")
})

test_that("model: option, then HAL_MODEL_<backend>, then COPILOT_MODEL, then built-in", {
  local_clean_settings()
  expect_identical(hal:::.hal_model_setting("copilot"),
                   list(value = hal:::.hal_default_model("copilot"),
                        source = "built-in default for copilot"))

  withr::local_envvar(COPILOT_MODEL = "from-copilot-model")
  expect_identical(hal:::.hal_model_setting("copilot")$value, "from-copilot-model")

  withr::local_envvar(HAL_MODEL_COPILOT = "from-hal-model")
  expect_identical(hal:::.hal_model_setting("copilot"),
                   list(value = "from-hal-model",
                        source = "HAL_MODEL_COPILOT environment variable"))

  withr::local_options(hal.default_model = "from-option")
  expect_identical(hal:::.hal_model_setting("copilot"),
                   list(value = "from-option", source = "hal.default_model option"))
})

test_that("each backend reads only its own model variable", {
  # Regression: hal() sessions applied COPILOT_MODEL on every backend, so a
  # Copilot model id reached the claude CLI.
  local_clean_settings()
  withr::local_envvar(COPILOT_MODEL = "gpt-5.2", HAL_MODEL_COPILOT = "gpt-5.2",
                      HAL_MODEL_VSCODE = "vs-model")
  expect_identical(hal:::.hal_model_setting("claude")$value,
                   hal:::.hal_default_model("claude"))
  expect_identical(hal:::.hal_model_setting("vscode")$value, "vs-model")

  withr::local_envvar(HAL_MODEL_CLAUDE = "opus")
  expect_identical(hal:::.hal_model_setting("claude")$value, "opus")
  expect_identical(hal:::.hal_model_setting("copilot")$value, "gpt-5.2")
})

test_that("the model follows the backend chosen in HAL_BACKEND", {
  local_clean_settings()
  withr::local_envvar(HAL_BACKEND = "claude", HAL_MODEL_CLAUDE = "opus")
  expect_identical(hal:::.hal_model_setting()$value, "opus")
})

test_that("clients built without a model get the environment default", {
  # Regression: .hal_make_client() filled in the built-in default, so hal_do()
  # and hal_excel() ignored the environment variables.
  local_clean_settings()
  withr::local_envvar(HAL_MODEL_CLAUDE = "opus")
  got <- NULL
  local_mocked_bindings(HalClientClaude = list(new = function(...) { got <<- list(...); "client" }))
  hal:::.hal_make_client("claude", quiet = TRUE)
  expect_identical(got$model, "opus")
})

test_that("hal_config() reports each value and its source", {
  local_clean_settings()
  withr::local_envvar(HAL_BACKEND = "claude", HAL_MODEL_CLAUDE = "opus")
  cfg <- hal_config()
  expect_identical(cfg$backend, "claude")
  expect_identical(cfg$backend_source, "HAL_BACKEND environment variable")
  expect_identical(cfg$default_model, "opus")
  expect_identical(cfg$default_model_source, "HAL_MODEL_CLAUDE environment variable")
})

test_that("hal_status() reports the model's source when no session is active", {
  local_clean_settings()
  withr::local_envvar(HAL_BACKEND = "claude", HAL_MODEL_CLAUDE = "opus",
                      CLAUDE_CLI_PATH = "")
  local_mocked_bindings(
    .hal_get_session = function() new.env(),
    .hal_status_skills = function() NA_character_
  )
  withr::with_path("", action = "replace", {
    res <- suppressMessages(hal_status())
  })
  expect_identical(res$backend_source, "HAL_BACKEND environment variable")
  expect_identical(res$model, "opus")
  expect_identical(res$model_source, "HAL_MODEL_CLAUDE environment variable")
})
