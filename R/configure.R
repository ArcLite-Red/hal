# ==============================================================================
# hal Configuration -- Display, governance, and session options
# ==============================================================================
#
# Ported from HAL_configure. Trimmed: no provider factory (single backend),
# no explore_groups (no btw dependency). Options use hal.* prefix.

#' Configure hal Options
#'
#' Set display, governance, and session defaults. Settings persist for the
#' duration of the R session via `options()`.
#'
#' @param use_colors Logical; enable ANSI color output (default: TRUE).
#' @param stream Logical; enable streaming typewriter output (default: TRUE).
#' @param stream_speed Character; `"instant"`, `"fast"`, `"medium"`, or
#'   `"slow"` (default: `"medium"`).
#' @param default_model Character; default model identifier, for every
#'   backend. Overrides the `HAL_MODEL_*` environment variables; see
#'   "Defaults from .Renviron". Copilot retires model ids over time; see
#'   [hal_models()] for the current list and [HalClient] (`new_session()`)
#'   for the warning hal gives when a requested model is not offered.
#' @param system_prompt Character; custom system prompt. Use `NULL` to keep
#'   the current prompt. The placeholder `{user}` is replaced with the
#'   current login name.
#' @param eval_denylist Character vector of function names blocked from
#'   `eval_r` execution. Set to `FALSE` to disable. Default: curated list.
#' @param credential_action Character; action on credential detection:
#'   `"warn"` (default), `"redact"`, or `"block"`.
#' @param eval_timeout Numeric; seconds for eval_r time limit (default: 30).
#' @param prompt_timeout Numeric; seconds before aborting a resumed prompt
#'   on the Claude backend (default: 60). Has no effect on Copilot.
#' @param prompt_timeout_cold Numeric; seconds before aborting the first
#'   (session-creating) prompt on the Claude backend (default: 180). The
#'   cold path pays for Node.js startup, AV scanning, and session
#'   provisioning on Windows and can exceed the warm timeout.
#' @param edit_in_place Logical; when TRUE, `hal_do()` (and `hal_excel()`)
#'   replaces itself in the editor with generated code. When unset, defaults
#'   to TRUE where applicable -- i.e. when called from a saved IDE source
#'   editor buffer -- and FALSE from the console. Set explicitly to force
#'   either behaviour.
#' @param do_retries Integer; max retry attempts for `hal_do()` when generated
#'   code fails to parse or execute (default: 2). Set to 0 to disable.
#' @param do_on_fail Character; what `hal_do()` does when generation fails
#'   after all retries: `"warn"` warns and passes `.data` through unchanged;
#'   `"abort"` raises an error. When unset, defaults to `"warn"` in
#'   interactive sessions and `"abort"` in non-interactive contexts
#'   (scripts, R Markdown, `targets`), where silently continuing with
#'   untransformed data is worse than failing.
#' @param verify Logical; when TRUE (default), `hal_do()` pipe mode compares
#'   input and output data frames and displays a one-line structural report,
#'   attaching the full report as `attr(result, "hal_verify")`. Report-only:
#'   never affects retries or values.
#' @param plot_vision Logical; when TRUE (default), plots drawn by `eval_r`
#'   are captured as PNG and returned to the model as images so it can see
#'   and iterate on them (claude backend). The copilot backend is always text-only regardless of
#'   this setting (its CLI's image forwarding is unverified). Notes: plots
#'   written to file devices the code opens itself (`png()`, `pdf()`) are
#'   not echoed; one image per eval (the final page); worst-case eval_r
#'   time is ~2x `eval_timeout` (eval + render).
#' @param permission_policy Character or function; how to handle tool
#'   permission requests. `"auto-allow"` (default) auto-approves;
#'   `"auto-deny"` blocks every tool call; `"ask"` asks in the console
#'   whenever the backend requests permission, and denies when the session
#'   is not interactive. Which calls request permission depends on the
#'   backend: on copilot, the calls the Copilot CLI asks about; on claude,
#'   Claude Code's own tools and hal's own tools (`eval_r` and tools you
#'   register, checked before they run: allowed under `"auto-allow"`,
#'   denied under `"auto-deny"`; a function sees them as
#'   `mcp__r-tools__<name>`), plus tools from your own Claude Code MCP
#'   servers outside a `hal()` session, where hal does not hide them unless
#'   you register tools of your own. A function receives
#'   `list(backend, tool_name, input)` on claude and
#'   returns a string containing `"allow"` or `"deny"`; on copilot it
#'   receives the raw ACP request `params` (`options`, `toolCall`; there is
#'   no `backend` field) and returns an ACP option id. A function that
#'   errors, or returns neither, denies. On claude, `eval_r` code that
#'   `eval_denylist` refuses is denied without asking and without calling a
#'   function policy. Takes effect on next session init
#'   (call `hal_reset()` to apply immediately). The workers that `hal_do()`
#'   and `hal_excel()` start read it on every call.
#' @param session_quiet Logical; suppress informational messages from the
#'   transport layer (CLI startup, handshake). Takes effect on next session
#'   init (call `hal_reset()` to apply immediately).
#' @param init_quiet Logical; when TRUE, suppress the data transmission notice
#'   shown on first session init (default: FALSE).
#' @param show_thoughts Logical; when TRUE, display the model's reasoning/thought
#'   process before the response (default: FALSE). Takes effect on next session
#'   init (call `hal_reset()` to apply immediately).
#' @param backend Character; transport backend: `"copilot"` (the default)
#'   uses the GitHub Copilot CLI in ACP mode; `"claude"` uses Anthropic's
#'   Claude Code CLI via `claude -p` with session resume. (The `"vscode"`
#'   backend was removed: Positron no longer bundles GitHub Copilot Chat,
#'   which supplied its models; use copilot, in Positron too.) Overrides the
#'   `HAL_BACKEND` environment variable; see
#'   "Defaults from .Renviron". Takes effect on next session init (call
#'   `hal_reset()` to apply immediately).
#' @param quiet Logical; suppress confirmation messages (default: FALSE).
#'
#' @return Invisibly returns a list of changes made.
#'
#' @section Defaults from .Renviron:
#' `hal_configure()` lasts for the current R session. To set a default
#' backend and model for every session, add environment variables to your
#' `.Renviron` file, which you can open with `usethis::edit_r_environ()`:
#'
#' ```
#' HAL_BACKEND=claude
#' HAL_MODEL_COPILOT=claude-sonnet-5
#' HAL_MODEL_CLAUDE=sonnet
#' ```
#'
#' * `HAL_BACKEND`: `copilot` or `claude`.
#' * `HAL_MODEL_COPILOT`, `HAL_MODEL_CLAUDE`: the default
#'   model for that backend only, so switching backends picks up the matching
#'   model. `COPILOT_MODEL` is still read for copilot when
#'   `HAL_MODEL_COPILOT` is unset.
#'
#' Set the model per backend, as above: the two CLIs name models
#' differently. Copilot uses GitHub's catalog ids (see [hal_models()] on
#' copilot, such as `claude-sonnet-5`); Claude Code uses the aliases
#' `sonnet`, `opus` and `haiku` (each the latest of its tier) or Anthropic's
#' full ids. A Copilot id sent to Claude Code fails with an error that the
#' model does not exist or is not available. `default_model` (and
#' `hal.default_model`) applies to every backend and outranks the variables
#' above, so it suits a session on one backend; unset it
#' (`options(hal.default_model = NULL)`) to let them apply.
#'
#' An R option wins over the environment variable: `backend` and
#' `default_model` here (or `options(hal.backend = ...)` and
#' `options(hal.default_model = ...)`) override them for the session. With
#' neither set, hal uses the copilot backend and its built-in default model
#' for that backend.
#' [hal_status()] and [hal_config()] show each value and where it came from.
#'
#' R reads `.Renviron` at startup, so restart R after editing it. hal reads
#' these variables but never writes `.Renviron`.
#'
#' @section What the safety settings do not stop:
#' - **Tool calls run as you, with no sandbox.** `eval_r` runs in your R
#'   session, and on the copilot and claude backends the CLI's own file and
#'   shell tools run under your user account. With the default
#'   `permission_policy = "auto-allow"`, none of them ask first (on claude,
#'   this is `--permission-mode bypassPermissions`).
#' - **Some code runs under every policy.** `hal_do()` and `hal_excel()`
#'   run the code the model writes in your session after only the denylist
#'   and the timeout; no `permission_policy` applies to it.
#' - **`eval_denylist` is a guardrail, not a sandbox.** It blocks a call only
#'   when a denied name is written as the function being called (`system()`,
#'   `base::system()`). `do.call("system", ...)`, `get("system")()` and
#'   `eval(parse(text = ...))` reach the same functions, and reading files is
#'   not blocked.
#' - **`credential_action` checks only what passes through hal.** It scans
#'   prompts sent by `hal()`, `hal_ask()`, `hal_do()`, `hal_excel()`,
#'   `HalChat$chat()` and `hal_client()$prompt()`, and `eval_r` output,
#'   against a fixed set of key formats and the values of common secret
#'   environment variables. It misses secrets in other formats, the output of
#'   tools you register (`hal_register_tool()` and the like), the images
#'   `eval_r` returns, and whatever the CLI's built-in tools read and send.
#' - **`eval_timeout` can be exceeded.** It uses [setTimeLimit()], which R
#'   checks only between interpreter steps, so a long call into compiled code
#'   can run past it.
#' - **For containment, isolate the session.** Run hal in a virtual machine,
#'   container or separate account that holds none of your credentials.
#'
#' @examples
#' hal_configure(stream = FALSE, do_retries = 1, quiet = TRUE)
#' hal_config()$stream
#' # unset again to restore the defaults
#' options(hal.stream = NULL, hal.do_retries = NULL)
#' @family configuration functions
#' @export
hal_configure <- function(
    use_colors        = NULL,
    stream            = NULL,
    stream_speed      = NULL,
    default_model     = NULL,
    system_prompt     = NULL,
    eval_denylist     = NULL,
    credential_action = NULL,
    eval_timeout      = NULL,
    prompt_timeout       = NULL,
    prompt_timeout_cold  = NULL,
    edit_in_place     = NULL,
    do_retries        = NULL,
    do_on_fail        = NULL,
    verify            = NULL,
    plot_vision       = NULL,
    permission_policy = NULL,
    session_quiet     = NULL,
    init_quiet        = NULL,
    show_thoughts     = NULL,
    backend           = NULL,
    quiet             = FALSE
) {
  changes <- list()

  if (!is.null(backend)) {
    if (!is.character(backend) || length(backend) != 1L || is.na(backend) ||
        !nzchar(backend)) {
      cli::cli_abort("{.arg backend} must be {.val copilot} or {.val claude}.",
                     class = c("hal_backend_error", "hal_error"))
    }
    # .hal_backend() validates the name, and explains that "vscode" was removed.
    .hal_backend(backend)
    options(hal.backend = backend)
    changes$backend <- paste("Set to", backend)
  }

  # Display options
  if (!is.null(use_colors)) {
    options(hal.use_colors = isTRUE(use_colors))
    changes$colors <- if (use_colors) "Enabled" else "Disabled"
  }

  if (!is.null(stream)) {
    options(hal.stream = isTRUE(stream))
    changes$streaming <- if (stream) "Enabled" else "Disabled"
  }

  if (!is.null(stream_speed)) {
    valid <- c("instant", "fast", "medium", "slow")
    if (!stream_speed %in% valid) {
      cli::cli_abort("stream_speed must be one of: {.val {valid}}")
    }
    options(hal.stream_speed = stream_speed)
    changes$speed <- paste("Set to", stream_speed)
  }

  if (!is.null(default_model)) {
    if (!is.character(default_model) || length(default_model) != 1L || !nzchar(default_model)) {
      cli::cli_abort("{.arg default_model} must be a single non-empty string.")
    }
    options(hal.default_model = default_model)
    changes$model <- paste("Set to", default_model)
  }

  # System prompt / persona
  if (!is.null(system_prompt)) {
    user <- .hal_get_current_user()
    system_prompt <- gsub("\\{user\\}", user, system_prompt)
    options(hal.system_prompt = system_prompt)
    changes$system_prompt <- "Updated"
  }

  # Governance options
  if (!is.null(eval_denylist)) {
    if (identical(eval_denylist, FALSE)) {
      options(hal.eval_denylist = FALSE)
      changes$eval_denylist <- "Disabled (full access)"
    } else {
      if (!is.character(eval_denylist)) {
        cli::cli_abort("{.arg eval_denylist} must be a character vector of function names.")
      }
      options(hal.eval_denylist = eval_denylist)
      changes$eval_denylist <- paste(length(eval_denylist), "blocked functions")
    }
  }

  if (!is.null(credential_action)) {
    valid <- c("warn", "redact", "block")
    if (!credential_action %in% valid) {
      cli::cli_abort("credential_action must be one of: {.val {valid}}")
    }
    options(hal.credential_action = credential_action)
    changes$credential_action <- paste("Set to", credential_action)
  }

  if (!is.null(eval_timeout)) {
    eval_timeout <- suppressWarnings(as.numeric(eval_timeout))
    if (is.na(eval_timeout) || eval_timeout < 0) {
      cli::cli_abort("eval_timeout must be a non-negative number.")
    }
    options(hal.eval_timeout = eval_timeout)
    changes$eval_timeout <- paste(eval_timeout, "seconds")
  }

  if (!is.null(prompt_timeout)) {
    prompt_timeout <- suppressWarnings(as.numeric(prompt_timeout))
    if (is.na(prompt_timeout) || prompt_timeout <= 0) {
      cli::cli_abort("prompt_timeout must be a positive number.")
    }
    options(hal.prompt_timeout = prompt_timeout)
    changes$prompt_timeout <- paste(prompt_timeout, "seconds")
  }

  if (!is.null(prompt_timeout_cold)) {
    prompt_timeout_cold <- suppressWarnings(as.numeric(prompt_timeout_cold))
    if (is.na(prompt_timeout_cold) || prompt_timeout_cold <= 0) {
      cli::cli_abort("prompt_timeout_cold must be a positive number.")
    }
    options(hal.prompt_timeout_cold = prompt_timeout_cold)
    changes$prompt_timeout_cold <- paste(prompt_timeout_cold, "seconds")
  }

  if (!is.null(edit_in_place)) {
    options(hal.edit_in_place = isTRUE(edit_in_place))
    changes$edit_in_place <- if (edit_in_place) "Enabled" else "Disabled"
  }

  if (!is.null(do_retries)) {
    do_retries <- suppressWarnings(as.integer(do_retries))
    if (is.na(do_retries) || do_retries < 0L) {
      cli::cli_abort("do_retries must be a non-negative integer.")
    }
    options(hal.do_retries = do_retries)
    changes$do_retries <- if (do_retries == 0L) {
      "Disabled"
    } else {
      paste(do_retries, "retries")
    }
  }

  if (!is.null(do_on_fail)) {
    valid <- c("warn", "abort")
    if (!is.character(do_on_fail) || length(do_on_fail) != 1L ||
        !do_on_fail %in% valid) {
      cli::cli_abort("{.arg do_on_fail} must be one of: {.val {valid}}")
    }
    options(hal.do_on_fail = do_on_fail)
    changes$do_on_fail <- paste("Set to", do_on_fail)
  }

  if (!is.null(verify)) {
    options(hal.verify = isTRUE(verify))
    changes$verify <- if (isTRUE(verify)) "Enabled" else "Disabled"
  }

  if (!is.null(plot_vision)) {
    options(hal.plot_vision = isTRUE(plot_vision))
    changes$plot_vision <- if (isTRUE(plot_vision)) "Enabled" else "Disabled"
  }

  if (!is.null(permission_policy)) {
    valid_str <- c("auto-allow", "auto-deny", "ask")
    if (!is.function(permission_policy) && !permission_policy %in% valid_str) {
      cli::cli_abort(
        "permission_policy must be {.val {valid_str}} or a function."
      )
    }
    options(hal.permission_policy = permission_policy)
    if (is.function(permission_policy)) {
      changes$permission_policy <- "Custom function"
    } else {
      changes$permission_policy <- paste("Set to", permission_policy)
    }
  }

  if (!is.null(session_quiet)) {
    options(hal.session_quiet = isTRUE(session_quiet))
    changes$session_quiet <- if (session_quiet) "Quiet" else "Verbose"
  }

  if (!is.null(init_quiet)) {
    options(hal.init_quiet = isTRUE(init_quiet))
    changes$init_quiet <- if (init_quiet) "Suppressed" else "Shown"
  }

  if (!is.null(show_thoughts)) {
    options(hal.show_thoughts = isTRUE(show_thoughts))
    changes$show_thoughts <- if (show_thoughts) "Enabled" else "Disabled"
  }

  if (!quiet && length(changes)) {
    cli::cli_alert_success("hal configuration updated.")
    for (nm in names(changes)) {
      cli::cli_bullets(setNames(paste0(tools::toTitleCase(nm), ": ", changes[[nm]]), "*"))
    }
    if (!is.null(default_model)) {
      cli::cli_alert_info(paste0(
        "{.arg default_model} applies to every backend, but Copilot and Claude Code ",
        "name models differently. For a default per backend, set ",
        "{.envvar HAL_MODEL_COPILOT} and {.envvar HAL_MODEL_CLAUDE} in {.file .Renviron}."
      ))
    }
  }

  invisible(changes)
}

#' Get Current hal Configuration
#'
#' Returns a named list of all active settings.
#'
#' @return A named list of configuration values. `backend` and
#'   `default_model` are the values hal will use, and `backend_source` and
#'   `default_model_source` say where each came from (an R option, an
#'   environment variable, or hal's automatic default); see "Defaults from
#'   .Renviron" in [hal_configure()]. When the backend setting is invalid,
#'   `backend`, `default_model` and `default_model_source` are `NA` and
#'   `backend_source` names the setting to fix.
#'
#' @examples
#' cfg <- hal_config()
#' cfg$backend
#' cfg$eval_timeout
#' @family configuration functions
#' @export
hal_config <- function() {
  backend_setting <- .hal_backend_setting()
  backend <- tryCatch(.hal_backend(), error = function(e) NA_character_)
  model_setting <- if (is.na(backend)) {
    list(value = NA_character_, source = NA_character_)
  } else {
    .hal_model_setting(backend)
  }
  list(
    # Display
    use_colors        = getOption("hal.use_colors", TRUE),
    stream            = getOption("hal.stream", TRUE),
    stream_speed      = getOption("hal.stream_speed", "medium"),
    # Connection
    backend           = backend,
    backend_source    = backend_setting$source,
    default_model     = model_setting$value,
    default_model_source = model_setting$source,
    # Governance
    eval_denylist     = getOption("hal.eval_denylist",
                                 .HAL_DEFAULT_EVAL_DENYLIST),
    credential_action = getOption("hal.credential_action", "warn"),
    eval_timeout      = getOption("hal.eval_timeout", 30),
    prompt_timeout       = getOption("hal.prompt_timeout", 60),
    prompt_timeout_cold  = getOption("hal.prompt_timeout_cold", 180),
    # Features
    # Unset = context-aware (TRUE in a saved IDE editor, FALSE at console);
    # report the "when applicable" default here.
    edit_in_place     = getOption("hal.edit_in_place", TRUE),
    do_retries        = getOption("hal.do_retries", 2L),
    # Unset = context-aware ("warn" interactive, "abort" non-interactive)
    do_on_fail        = getOption(
      "hal.do_on_fail", if (interactive()) "warn" else "abort"
    ),
    verify            = getOption("hal.verify", TRUE),
    plot_vision       = getOption("hal.plot_vision", TRUE),
    # Session
    permission_policy = .hal_permission_policy_setting(),
    session_quiet     = getOption("hal.session_quiet", FALSE),
    init_quiet        = getOption("hal.init_quiet", FALSE),
    show_thoughts     = getOption("hal.show_thoughts", FALSE),
    # System prompt
    system_prompt     = getOption("hal.system_prompt", NULL),
    # User
    current_user      = .hal_get_current_user()
  )
}

# ------------------------------------------------------------------------------
# Internal helpers
# ------------------------------------------------------------------------------

#' Get current user login name
#' @keywords internal
#' @noRd
.hal_get_current_user <- function() {
  user <- Sys.getenv("USER", "")
  if (!nzchar(user)) user <- Sys.getenv("USERNAME", "")
  if (!nzchar(user)) user <- Sys.getenv("LOGNAME", "")
  if (!nzchar(user)) user <- "User"
  user
}
