# ==============================================================================
# Backend dispatch — routes HalChat and friends to the configured transport
# ==============================================================================
#
# hal supports three backends behind a single surface:
#   vscode  — hal-bridge extension talking to vscode.lm (deprecated: Positron
#             2026.12 removed Copilot Chat, so vscode.lm has no Copilot models)
#   copilot — GitHub Copilot CLI in ACP mode (the default; HalClient)
#   claude  — Anthropic Claude Code CLI via claude -p / --resume (HalClientClaude)
#
# Users select via `hal_configure(backend = "...")`, `options(hal.backend =
# "...")`, or the HAL_BACKEND environment variable (usually set in
# .Renviron). When none is set, the default is copilot, in Positron too
# (it used to be vscode there). The model follows
# the same order: hal.default_model option, then HAL_MODEL_<BACKEND> (and
# COPILOT_MODEL for copilot), then the built-in default. hal reads these
# variables and never writes .Renviron.

#' Where the backend setting comes from
#'
#' @return `list(value, source)`; `value` is not validated here.
#' @keywords internal
#' @noRd
.hal_backend_setting <- function() {
  opt <- getOption("hal.backend", NULL)
  if (!is.null(opt) && !identical(opt, "")) {
    return(list(value = opt, source = "hal.backend option"))
  }
  # Case and surrounding spaces are forgiven in .Renviron.
  env <- tolower(trimws(Sys.getenv("HAL_BACKEND", "")))
  if (nzchar(env)) {
    return(list(value = env, source = "HAL_BACKEND environment variable"))
  }
  list(value = "copilot", source = "auto (default)")
}

# Session state for once-per-session deprecation warnings.
.hal_deprecation_env <- new.env(parent = emptyenv())

#' Warn, once per session, that the vscode backend is deprecated
#'
#' Called where the vscode backend is actually used: HalClientVSCode's
#' initialize(), .hal_vscode_models(), hal_setup(), hal_install_bridge() and
#' hal_bridge_status(). Not where it is merely resolved or probed, so
#' hal_status() and hal_config() stay quiet.
#' @keywords internal
#' @noRd
.hal_warn_vscode_deprecated <- function() {
  if (isTRUE(.hal_deprecation_env$vscode)) return(invisible(FALSE))
  .hal_deprecation_env$vscode <- TRUE
  cli::cli_warn(c(
    "The {.val vscode} backend is deprecated and will be removed in a future hal release.",
    "i" = "Positron 2026.12 removed the bundled Copilot Chat, so {.code vscode.lm} has no Copilot models.",
    "i" = "Use {.code hal_configure(backend = \"copilot\")} (GitHub Copilot CLI) or {.val claude} instead."
  ), class = c("hal_deprecated_warning", "hal_warning"))
  invisible(TRUE)
}

#' Resolve the active backend
#'
#' Honors an explicit argument, then the `hal.backend` option, then the
#' `HAL_BACKEND` environment variable. If none is set, picks `copilot`.
#'
#' @return `"vscode"`, `"copilot"`, or `"claude"`.
#' @keywords internal
#' @noRd
.hal_backend <- function(backend = NULL) {
  if (!is.null(backend) && !identical(backend, "")) {
    b <- backend
    src <- "the backend argument"
  } else {
    setting <- .hal_backend_setting()
    b <- setting$value
    src <- setting$source
  }
  if (!(is.character(b) && length(b) == 1L && b %in% c("copilot", "claude", "vscode"))) {
    cli::cli_abort(c(
      "Unknown hal backend: {.val {b}} (from {src}).",
      "i" = "Valid backends: {.val copilot}, {.val claude}, {.val vscode}."
    ), class = c("hal_backend_error", "hal_error"), source = src)
  }
  b
}

#' Where the model setting for a backend comes from
#'
#' Order: the `hal.default_model` option, then `HAL_MODEL_<BACKEND>`, then
#' (copilot only) `COPILOT_MODEL`, then the built-in default.
#' @return `list(value, source)`.
#' @keywords internal
#' @noRd
.hal_model_setting <- function(backend = NULL) {
  b <- .hal_backend(backend)
  .hal_model_override(b) %||%
    list(value = .hal_default_model(b), source = paste("built-in default for", b))
}

#' The model set by the user (option, then environment variable), or NULL
#'
#' NULL means "nothing set": callers that defer to a server default (a
#' directly built HalClient) use this instead of .hal_model_setting().
#' @keywords internal
#' @noRd
.hal_model_override <- function(backend) {
  opt <- getOption("hal.default_model", NULL)
  if (is.character(opt) && length(opt) == 1L && !is.na(opt) && nzchar(opt)) {
    return(list(value = opt, source = "hal.default_model option"))
  }
  .hal_model_env(backend)
}

#' The model set for `backend` by environment variable, or NULL
#' @keywords internal
#' @noRd
.hal_model_env <- function(backend) {
  vars <- c(paste0("HAL_MODEL_", toupper(backend)),
            if (identical(backend, "copilot")) "COPILOT_MODEL")
  for (v in vars) {
    val <- Sys.getenv(v, "")
    if (nzchar(val)) return(list(value = val, source = paste(v, "environment variable")))
  }
  NULL
}

#' Resolve the default model for a backend
#'
#' The built-in per-backend default, used when no option or environment
#' variable sets one (see .hal_model_setting()).
#' @keywords internal
#' @noRd
.hal_default_model <- function(backend = NULL) {
  b <- .hal_backend(backend)
  switch(b,
    # Sonnet on every backend. claude uses the never-stale alias; copilot/vscode
    # need a concrete id from their live model list, and those ids move as
    # GitHub/Microsoft retire older ones -- "claude-sonnet-4.6" was dropped from
    # both catalogs, so re-check these against hal_models() each release.
    # Note: vscode Sonnet burns premium quota (unlike "auto").
    copilot = "claude-sonnet-5",
    claude  = "sonnet",  # alias -> latest Sonnet; never goes stale (CLI resolves it)
    vscode  = "claude-sonnet-5"
  )
}

#' Build a transport client for the configured backend
#'
#' Factory used by `HalChat`, pipe verbs, and `hal_models()` so that the
#' session singleton and one-shot callers don't need to know which R6 class
#' to instantiate. Forwards all `...` args to the underlying client.
#'
#' @param backend Backend id, or `NULL` to read `hal.backend`.
#' @param ... Passed to `HalClient$new()` or `HalClientClaude$new()`.
#' @return An R6 client object implementing the shared public surface.
#' @keywords internal
#' @noRd
.hal_make_client <- function(backend = NULL, ...) {
  b <- .hal_backend(backend)
  args <- list(...)

  if (is.null(args$model) || identical(args$model, NA_character_)) {
    args$model <- .hal_model_setting(b)$value
  }

  switch(b,
    copilot = do.call(HalClient$new, args),
    claude  = do.call(HalClientClaude$new, args),
    vscode  = do.call(HalClientVSCode$new, args)  # warns in initialize()
  )
}
