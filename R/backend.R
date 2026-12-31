# ==============================================================================
# Backend dispatch — routes HalChat and friends to the configured transport
# ==============================================================================
#
# hal supports two backends behind a single surface:
#   copilot — GitHub Copilot CLI in ACP mode (the default; HalClient)
#   claude  — Anthropic Claude Code CLI via claude -p / --resume (HalClientClaude)
#
# Users select via `hal_configure(backend = "...")`, `options(hal.backend =
# "...")`, or the HAL_BACKEND environment variable (usually set in
# .Renviron). When none is set, the default is copilot. The model follows
# the same order: hal.default_model option, then HAL_MODEL_<BACKEND> (and
# COPILOT_MODEL for copilot), then the built-in default. hal reads these
# variables and never writes .Renviron.
#
# A third backend, vscode (the hal-bridge Positron extension), was removed:
# Positron 2026.12 stopped bundling GitHub Copilot Chat, which supplied its
# models. "vscode" is rejected with a pointer to copilot (see .hal_backend()).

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

#' Resolve the active backend
#'
#' Honors an explicit argument, then the `hal.backend` option, then the
#' `HAL_BACKEND` environment variable. If none is set, picks `copilot`.
#'
#' @return `"copilot"` or `"claude"`.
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
  if (identical(b, "vscode")) {
    cli::cli_abort(c(
      "The {.val vscode} backend was removed (from {src}).",
      "i" = "Positron no longer bundles GitHub Copilot Chat, which supplied its models.",
      "i" = "Use {.code hal_configure(backend = \"copilot\")}: it works in Positron with the same Copilot subscription."
    ), class = c("hal_backend_error", "hal_error"), source = src)
  }
  if (!(is.character(b) && length(b) == 1L && b %in% c("copilot", "claude"))) {
    cli::cli_abort(c(
      "Unknown hal backend: {.val {b}} (from {src}).",
      "i" = "Valid backends: {.val copilot}, {.val claude}."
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

#' How to change a model that `backend` rejected, naming where it was set
#'
#' Plain text (no cli markup), for the "not available" and "model error"
#' messages. The option outranks the environment variables, so when the
#' model came from it, the fix is to unset it.
#' @keywords internal
#' @noRd
.hal_model_fix_hint <- function(backend, model) {
  var <- paste0("HAL_MODEL_", toupper(backend))
  setting <- tryCatch(.hal_model_setting(backend), error = function(e) NULL)
  if (is.null(setting) || !identical(setting$value, model)) {
    return(sprintf(
      "`%s` was passed as the model for this call or session: pass another, or set a default with %s in .Renviron.",
      model, var))
  }
  src <- setting$source
  if (identical(src, "hal.default_model option")) {
    return(sprintf(
      "`%s` comes from the hal.default_model option, which applies to every backend: unset it (options(hal.default_model = NULL)) and set %s in .Renviron instead.",
      model, var))
  }
  if (grepl("environment variable$", src)) {
    return(sprintf("`%s` comes from the %s: change it in .Renviron, then restart R.",
                   model, sub(" environment variable$", "", src)))
  }
  sprintf("`%s` is hal's built-in default for %s: set %s in .Renviron to use another.",
          model, backend, var)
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
    # Sonnet on both backends. claude uses the never-stale alias; copilot
    # needs a concrete id from its live model list, and those ids move as
    # GitHub retires older ones -- "claude-sonnet-4.6" was dropped from the
    # catalog, so re-check this against hal_models() each release.
    copilot = "claude-sonnet-5",
    claude  = "sonnet"  # alias -> latest Sonnet; never goes stale (CLI resolves it)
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
    claude  = do.call(HalClientClaude$new, args)
  )
}
