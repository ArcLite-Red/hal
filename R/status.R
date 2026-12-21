# ==============================================================================
# hal_status -- One-look diagnostic for the whole stack
# ==============================================================================
#
# Consolidates what a user would otherwise piece together from
# hal_available(), hal_config(), and hal(inspect = TRUE)
# into a single traffic-light report that always ends with a concrete next
# step. This is the function to reach for when "hal doesn't work".

#' Diagnose your hal installation in one call
#'
#' Prints a traffic-light report covering everything between you and a
#' working `hal()` call: which backend is selected (and why), whether its
#' transport is reachable, what the active session looks like, and -- when
#' something is wrong -- the single next step to fix it.
#'
#' This is the first thing to run when hal misbehaves, and the thing to
#' paste into a bug report.
#'
#' On the copilot backend it also checks the token variables the Copilot CLI
#' reads first: a classic GitHub token there breaks sign-in (see "Signing in
#' to Copilot" in [hal_setup()]). Then `available` can be `TRUE` while
#' `next_step` names the variable to fix. The token itself is never shown.
#'
#' @return Invisibly, a list with elements `backend`, `backend_source`,
#'   `available`, `detail`, `session_active`, `model`, `model_source`,
#'   `skills`, and `next_step` (`NULL` when everything is ready).
#'   `backend_source` and `model_source` say where each value came from: an
#'   R option, an environment variable such as `HAL_BACKEND` (see "Defaults
#'   from .Renviron" in [hal_configure()]), the active session, or hal's
#'   automatic default. With an active session, `model` is the model it
#'   actually runs on, which on copilot can differ from the requested one if
#'   Copilot no longer offers it; `model_source` then also names the
#'   requested model and where it is set. `skills` describes hal's
#'   Posit Assistant skills in `~/.posit/assistant/skills/`: `"not installed"`,
#'   `"out of date"` (installed by an older hal), `"up to date"`, or `NA` when
#'   the backend option is invalid (the skills are not checked then) or the
#'   check itself failed. It never affects `next_step`; see
#'   [hal_install_skills()].
#'
#' @seealso [hal_setup()], [hal_available()], [hal_models()],
#'   [hal_config()]
#'
#' @family setup functions
#' @export
#' @examples
#' \dontrun{
#' hal_status()
#' }
hal_status <- function() {
  cli::cli_h1("hal status")

  # ---- Package + backend resolution -----------------------------------------
  version <- as.character(utils::packageVersion("hal"))
  backend <- tryCatch(.hal_backend(), error = function(e) NA_character_)
  backend_setting <- .hal_backend_setting()
  backend_source <- backend_setting$source

  cli::cli_alert_info("hal {version} | backend: {.val {backend}} ({backend_source})")

  if (is.na(backend)) {
    bad <- paste(format(backend_setting$value), collapse = " ")
    next_step <- if (identical(backend_source, "HAL_BACKEND environment variable")) {
      "Fix HAL_BACKEND in .Renviron (usethis::edit_r_environ()), then restart R"
    } else {
      "Set a valid backend: hal_configure(backend = \"copilot\"|\"claude\")"
    }
    detail <- sprintf("invalid backend %s from %s", bad, backend_source)
    if (identical(tolower(bad), "vscode")) {
      # A setting left over from the removed vscode backend: say why it fails.
      cli::cli_alert_danger(
        "Backend {.val vscode} (from {backend_source}) was removed: Positron no longer bundles GitHub Copilot Chat, which supplied its models. Use {.val copilot}; it works in Positron with the same subscription."
      )
    } else {
      cli::cli_alert_danger(
        "Backend {.val {bad}} from {backend_source} is not valid: use {.val copilot} or {.val claude}."
      )
    }
    cli::cli_alert_info("Next step: {.code {next_step}}")
    return(invisible(list(
      backend = NA_character_, backend_source = backend_source,
      available = FALSE, detail = detail,
      session_active = FALSE, model = NULL, model_source = NA_character_,
      skills = NA_character_,
      next_step = next_step
    )))
  }

  # ---- Transport check per backend -------------------------------------------
  probe <- switch(backend,
    claude  = .hal_status_cli("claude"),
    copilot = .hal_status_cli("copilot")
  )

  if (isTRUE(probe$ok)) {
    cli::cli_alert_success(probe$detail)
  } else {
    cli::cli_alert_danger(probe$detail)
  }

  # A classic token in a variable the Copilot CLI reads overrides its
  # sign-in and is rejected (see "Signing in to Copilot" in ?hal_setup).
  token_var <- if (identical(backend, "copilot")) .hal_copilot_token_problem()
  if (!is.null(token_var)) {
    cli::cli_alert_danger(
      "{.envvar {token_var}} holds a classic GitHub token ({.val ghp_...}), which the Copilot CLI rejects; it overrides your Copilot sign-in."
    )
  }

  # ---- Session state ----------------------------------------------------------
  session <- tryCatch(.hal_get_session(), error = function(e) NULL)
  session_active <- !is.null(session) && !is.null(session$chat)
  if (session_active) {
    model <- .hal_session_model(session)
    model_source <- "active session"
    requested <- session$model
    if (is.character(requested) && length(requested) == 1L &&
        !identical(model, requested)) {
      # Copilot runs another model than the one asked for (a retired id):
      # name the requested one and where it is set, so it can be fixed.
      setting <- tryCatch(.hal_model_setting(backend), error = function(e) NULL)
      from <- if (identical(setting$value, requested)) setting$source else "this session"
      model_source <- sprintf("active session; requested %s, from %s", requested, from)
    }
    n_turns <- tryCatch(length(session$chat$get_turns()), error = function(e) NA_integer_)
    cli::cli_alert_success(
      "Session active | model: {.val {model}} ({model_source}) | turns: {n_turns}"
    )
  } else {
    setting <- .hal_model_setting(backend)
    model <- setting$value
    model_source <- setting$source
    cli::cli_alert_info(
      "No active session (one starts on your first {.code hal()} call). Model: {.val {model}} ({model_source})"
    )
  }

  # ---- Posit Assistant skills (informational; never the next step) -----------
  skills <- .hal_status_skills()

  # ---- Verdict ----------------------------------------------------------------
  next_step <- if (!isTRUE(probe$ok)) {
    probe$next_step
  } else if (!is.null(token_var)) {
    .hal_copilot_token_fix(token_var)
  }
  if (is.null(next_step)) {
    cli::cli_alert_success("Ready. Try: {.code hal(\"Hello!\")}")
  } else {
    cli::cli_alert_info("Next step: {.code {next_step}}")
  }

  invisible(list(
    backend = backend,
    backend_source = backend_source,
    available = isTRUE(probe$ok),
    detail = probe$detail,
    session_active = session_active,
    model = model,
    model_source = model_source,
    skills = skills,
    next_step = next_step
  ))
}

#' Report hal's Posit Assistant skills and return their state label
#' @keywords internal
#' @noRd
.hal_status_skills <- function() {
  st <- tryCatch(.hal_skills_state(), error = function(e) NULL)
  if (is.null(st)) return(NA_character_)
  if (length(st$conflicts)) {
    cli::cli_alert_info(
      "Posit Assistant skills: {.val {st$conflicts}} {?is/are} not hal's, so hal leaves {?it/them} alone (in {.path {st$dest}})."
    )
  }
  if (!length(st$installed)) {
    cli::cli_alert_info(
      "Posit Assistant skills: not installed ({.code hal_install_skills()} adds them)."
    )
    return("not installed")
  }
  if (length(st$outdated)) {
    cli::cli_alert_warning(
      "Posit Assistant skills: {.val {st$outdated}} {?is/are} from an older hal (in {.path {st$dest}}). Update with {.code hal_install_skills()}."
    )
    return("out of date")
  }
  cli::cli_alert_success("Posit Assistant skills: up to date in {.path {st$dest}}.")
  "up to date"
}

# ------------------------------------------------------------------------------
# Per-backend probes: each returns list(ok, detail, next_step)
# ------------------------------------------------------------------------------

#' Probe a CLI backend (copilot or claude)
#' @keywords internal
#' @noRd
.hal_status_cli <- function(backend) {
  finder <- if (identical(backend, "claude")) find_claude_cli else find_hal_cli
  label <- if (identical(backend, "claude")) "Claude Code CLI" else "Copilot CLI"
  login_hint <- if (identical(backend, "claude")) {
    "claude  # then /login in the CLI"
  } else {
    "hal_setup()  # installs and walks through login"
  }

  info <- tryCatch(finder(), error = function(e) NULL)
  if (is.null(info)) {
    # Copilot missing but Claude Code present: switching backend is the one
    # step that gets a working hal() now, so make it the step we name.
    if (!identical(backend, "claude") && .hal_claude_installed()) {
      return(list(
        ok = FALSE,
        detail = sprintf("%s not found on PATH (Claude Code is installed).", label),
        next_step = 'hal_configure(backend = "claude")  # or hal_setup() to install Copilot'
      ))
    }
    return(list(
      ok = FALSE,
      detail = sprintf("%s not found on PATH.", label),
      next_step = login_hint
    ))
  }

  result <- tryCatch(
    processx::run(info$command, c(info$prefix_args, "--version"),
                  timeout = 10, error_on_status = FALSE),
    error = function(e) NULL
  )
  if (is.null(result) || result$status != 0L || !grepl("[0-9]", result$stdout)) {
    return(list(
      ok = FALSE,
      detail = sprintf("%s found at %s but not responding to --version.",
                       label, info$command),
      next_step = login_hint
    ))
  }

  list(
    ok = TRUE,
    detail = sprintf("%s %s at %s", label,
                     trimws(strsplit(result$stdout, "\n")[[1]][1]),
                     info$command),
    next_step = NULL
  )
}
