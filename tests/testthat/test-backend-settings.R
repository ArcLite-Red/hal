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
  err <- expect_error(hal:::.hal_backend(), class = "hal_backend_error")
  expect_identical(err$source, "HAL_BACKEND environment variable")
})

test_that("HAL_BACKEND forgives case and surrounding spaces", {
  local_clean_settings()
  withr::local_envvar(HAL_BACKEND = " Claude ")
  expect_identical(hal:::.hal_backend(), "claude")
})

test_that("hal_config() still returns, naming the source, when HAL_BACKEND is invalid", {
  local_clean_settings()
  withr::local_envvar(HAL_BACKEND = "claud")
  cfg <- hal_config()
  expect_identical(cfg$backend, NA_character_)
  expect_identical(cfg$backend_source, "HAL_BACKEND environment variable")
  expect_identical(cfg$default_model, NA_character_)
})

test_that("hal_status() points an invalid HAL_BACKEND at .Renviron", {
  local_clean_settings()
  withr::local_envvar(HAL_BACKEND = "claud")
  res <- suppressMessages(hal_status())
  expect_identical(res$backend_source, "HAL_BACKEND environment variable")
  expect_match(res$next_step, ".Renviron", fixed = TRUE)
  expect_match(res$detail, "claud", fixed = TRUE)

  withr::local_options(hal.backend = "claud")
  res <- suppressMessages(hal_status())
  expect_match(res$next_step, "hal_configure", fixed = TRUE)
})

test_that("an R option beats the environment for directly built Copilot clients", {
  local_clean_settings()
  withr::local_envvar(HAL_MODEL_COPILOT = "from-env")
  expect_identical(hal:::.hal_model_override("copilot")$value, "from-env")
  withr::local_options(hal.default_model = "from-option")
  expect_identical(hal:::.hal_model_override("copilot")$value, "from-option")
  # Nothing set: NULL, so a direct HalClient keeps the server's default.
  withr::local_options(hal.default_model = NULL)
  withr::local_envvar(HAL_MODEL_COPILOT = NA)
  expect_null(hal:::.hal_model_override("copilot"))
})

test_that("an empty hal.default_model falls through to the environment everywhere", {
  # Regression: hal_do() and hal_excel() read the option themselves and
  # passed "" on as the model.
  local_clean_settings()
  withr::local_options(hal.default_model = "")
  withr::local_envvar(HAL_MODEL_CLAUDE = "opus")
  got <- NULL
  local_mocked_bindings(HalClientClaude = list(new = function(...) { got <<- list(...); "client" }))
  hal:::.hal_make_client("claude", model = NULL)
  expect_identical(got$model, "opus")

  seen <- "not called"
  local_mocked_bindings(HalChat = list(new = function(model = NULL, ...) {
    seen <<- model
    stop("stop here")
  }))
  try(suppressWarnings(suppressMessages(hal_do(mtcars, "keep rows"))), silent = TRUE)
  expect_null(seen)   # left to .hal_make_client(), which skips the empty option
})

test_that("hal_models() marks the configured default, not the built-in one", {
  local_clean_settings()
  withr::local_options(hal.backend = "claude")
  withr::local_envvar(HAL_MODEL_CLAUDE = "opus")
  df <- hal_models()
  expect_identical(df$id[df$is_default], "opus")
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

# ------------------------------------------------------------------------------
# vscode deprecation
# ------------------------------------------------------------------------------

local_vscode_warning_unshown <- function(env = parent.frame()) {
  dep <- hal:::.hal_deprecation_env
  old <- dep$vscode
  dep$vscode <- NULL
  withr::defer(dep$vscode <- old, envir = env)
}

test_that("using the vscode backend warns that it is deprecated, once per session", {
  local_vscode_warning_unshown()
  # The warning lives in the client's constructor, so every path that builds
  # a vscode client (the factory, hal_chat(), a client passed to
  # hal_models()) gets it. Constructing one starts nothing.
  expect_warning(hal:::.hal_make_client("vscode", quiet = TRUE),
                 class = "hal_deprecated_warning")
  expect_no_warning(hal:::.hal_make_client("vscode", quiet = TRUE))

  local_vscode_warning_unshown()
  td <- withr::local_tempdir()
  withr::local_envvar(.bridge_env(td))
  expect_warning(suppressMessages(hal_bridge_status()),
                 class = "hal_deprecated_warning")
})

test_that("resolving or reporting the vscode backend does not warn", {
  # hal_status() and hal_config() name the backend; only using it warns.
  local_clean_settings()
  local_vscode_warning_unshown()
  withr::local_options(hal.backend = "vscode")
  expect_no_warning(hal:::.hal_backend())
  expect_no_warning(hal_config())
  withr::local_envvar(POSITRON_VERSION = NA)   # probe stops at "not in Positron"
  expect_no_warning(suppressMessages(hal_status()))
})

test_that("other backends never get the vscode deprecation warning", {
  local_vscode_warning_unshown()
  local_mocked_bindings(HalClientClaude = list(new = function(...) "client"))
  expect_no_warning(hal:::.hal_make_client("claude", quiet = TRUE))
})

test_that("hal_status() on vscode: a responding bridge with no models is not ready", {
  # Positron 2026.12 removed Copilot Chat: the bridge answers but vscode.lm
  # has no models, so "Ready" would point the wrong way.
  local_clean_settings()
  local_vscode_warning_unshown()
  td <- withr::local_tempdir()
  withr::local_envvar(c(.bridge_env(td), POSITRON_VERSION = "2026.12"))
  withr::local_options(hal.backend = "vscode")
  .write_port_file(list(port = 1234L, token = "t"))
  models <- list()
  local_mocked_bindings(
    .hal_bridge_get_json = function(port, path, token = NULL) {
      if (path == "/version") list(version = hal:::BRIDGE_VERSION) else models
    },
    .hal_status_skills = function() NA_character_
  )
  expect_no_warning(res <- suppressMessages(hal_status()))
  expect_false(res$available)
  expect_match(res$next_step, "copilot", fixed = TRUE)

  models <- list(list(id = "gpt-x", name = "GPT X"))   # older Positron: works
  res <- suppressMessages(hal_status())
  expect_true(res$available)
  expect_null(res$next_step)
})

test_that("hal_status() on vscode reports a failed model request as itself", {
  # Regression: any /models error (busy bridge, rotated token) was reported
  # as "no models, switch to copilot".
  local_clean_settings()
  local_vscode_warning_unshown()
  td <- withr::local_tempdir()
  withr::local_envvar(c(.bridge_env(td), POSITRON_VERSION = "2026.12"))
  withr::local_options(hal.backend = "vscode")
  .write_port_file(list(port = 1234L, token = "t"))
  local_mocked_bindings(
    .hal_bridge_get_json = function(port, path, token = NULL, timeout = 10) {
      if (path == "/version") return(list(version = hal:::BRIDGE_VERSION))
      cli::cli_abort(c("hal-bridge HTTP 429",
                       "x" = "Bridge is at its concurrency limit. Wait and retry."))
    },
    .hal_status_skills = function() NA_character_
  )
  res <- suppressMessages(hal_status())
  expect_true(res$available)
  expect_match(res$detail, "concurrency limit", fixed = TRUE)
  expect_no_match(res$detail, "no models", fixed = TRUE)
})

test_that("a bridge that accepts but never replies times out instead of hanging", {
  skip_on_cran()
  port <- NULL
  srv <- NULL
  for (p in sample(41000:49000, 20)) {
    srv <- tryCatch(serverSocket(p), error = function(e) NULL)
    if (!is.null(srv)) { port <- p; break }
  }
  skip_if(is.null(srv), "no free local port")
  on.exit(close(srv), add = TRUE)
  started <- Sys.time()
  expect_error(hal:::.hal_bridge_get_json(port, "/version", timeout = 1))
  expect_lt(as.numeric(difftime(Sys.time(), started, units = "secs")), 15)
})

test_that("hal_setup()'s Copilot path verifies Copilot, not the configured backend", {
  # Regression: it called hal_available() with no backend, so a user with
  # HAL_BACKEND=vscode had a working Copilot install reported as failed.
  local_clean_settings()
  withr::local_options(hal.backend = "vscode")
  asked <- NULL
  local_mocked_bindings(hal_available = function(backend = NULL) {
    asked <<- backend
    FALSE
  })
  suppressMessages(hal:::.hal_setup_finish(quiet = TRUE))
  expect_identical(asked, "copilot")
})
