# ==============================================================================
# hal permission_prompt -- Bridge for user-approval flows on Claude backend
# ==============================================================================
#
# Claude Code's `--permission-prompt-tool <name>` flag tells Claude to call
# an MCP tool whenever a built-in tool needs permission. The tool receives
# `{ tool_name, input }` and must return `{ behavior: "allow"|"deny", ... }`.
#
# hal exposes that hook as `permission_prompt`, an MCP tool that proxies the
# request back to the parent R session via IPC (same pattern as eval_r). The
# parent invokes the user's `permission_policy` function with a synthesized
# Copilot-shaped `params` object so user code is portable across backends.
#
# Used when `permission_policy` is a function or "ask". The other string
# policies map directly to `--permission-mode` and never round-trip through
# this tool.

# ------------------------------------------------------------------------------
# permission_policy = "ask", shared by every backend
# ------------------------------------------------------------------------------

#' Ask the user whether a tool call may run.
#'
#' A non-interactive session denies, since nobody is there to answer.
#' `is_interactive` and `ask` are arguments so tests can drive both paths.
#'
#' @param tool_name Name or title of the tool call, shown to the user.
#' @param input The tool call's arguments (a list), previewed if present.
#' @return `list(allow = <logical>, reason = <character>)`.
#' @keywords internal
#' @noRd
.hal_ask_permission <- function(tool_name, input,
                                is_interactive = interactive(),
                                ask = readline) {
  if (!isTRUE(is_interactive)) {
    return(list(allow = FALSE, reason = "policy=ask in non-interactive session"))
  }
  tool_name <- .hal_escape_controls(as.character(tool_name))
  cli::cli_inform(c("i" = "Tool call requested: {.val {tool_name}}"))
  # Printed in full and not through cli, which would rewrap it: the user is
  # approving all of it. Control characters are shown as escapes so the
  # model cannot hide part of the call from the terminal.
  preview <- .hal_escape_controls(.hal_permission_preview(input))
  if (nzchar(preview)) message(preview)
  ans <- tolower(trimws(ask("Allow this tool call? [y/N]: ")))
  if (ans %in% c("y", "yes")) {
    return(list(allow = TRUE, reason = ""))
  }
  list(allow = FALSE, reason = "user denied at prompt")
}

#' Full preview of a tool call's input, so the user sees everything they are
#' approving: every argument, one `name: value` per line, values in full
#' (vectors joined by newlines, nested lists as JSON). Never truncated.
#' @keywords internal
#' @noRd
.hal_permission_preview <- function(input) {
  if (is.null(input)) return("")
  if (!is.list(input)) return(paste(as.character(input), collapse = "\n"))
  if (!length(input)) return("")
  value_text <- function(x) {
    if (is.null(x)) return("NULL")
    if (is.atomic(x)) return(paste(as.character(x), collapse = "\n"))
    as.character(jsonlite::toJSON(x, auto_unbox = TRUE, pretty = TRUE,
                                  null = "null"))
  }
  nms <- names(input) %||% rep("", length(input))
  nms[!nzchar(nms)] <- paste0("[[", which(!nzchar(nms)), "]]")
  paste0(nms, ": ", vapply(input, value_text, character(1)), collapse = "\n")
}

#' Show control characters as visible escapes (`\x1b`, `\x0d`, ...), keeping
#' newlines and tabs. Model-supplied text is printed to the terminal before
#' the user approves it; a carriage return or an escape sequence could
#' otherwise overwrite or hide part of the command.
#' @keywords internal
#' @noRd
.hal_escape_controls <- function(x) {
  pattern <- "[\\x{01}-\\x{08}\\x{0B}-\\x{1F}\\x{7F}-\\x{9F}]"
  m <- gregexpr(pattern, x, perl = TRUE)
  regmatches(x, m) <- lapply(regmatches(x, m), function(ch) {
    sprintf("\\x%02x", vapply(ch, utf8ToInt, integer(1)))
  })
  x
}

#' "ask" as a policy function, for the Claude permission_prompt bridge.
#' @keywords internal
#' @noRd
.hal_ask_policy <- function(params) {
  decision <- .hal_ask_permission(params$tool_name %||% "(unknown)",
                                  params$input)
  if (decision$allow) "allow" else "deny"
}

#' Choose the ACP option to answer a Copilot `session/request_permission`.
#'
#' @param policy The client's permission_policy: "auto-allow", "auto-deny",
#'   "ask", or a function that returns an option id.
#' @param params The request's `params` (`options`, `toolCall`).
#' @return An option id, or `NULL` when no offered option fits (the caller
#'   then answers with ACP's `cancelled` outcome rather than invent an id).
#' @keywords internal
#' @noRd
.hal_acp_permission_option <- function(policy, params) {
  if (is.function(policy)) return(policy(params))

  # One-time options only. An "always" option would turn a single decision
  # into a standing one the user never made: prefer the exact ACP kind
  # (allow_once / reject_once), then any matching kind without "always".
  opts <- params$options %||% list()
  kinds <- tolower(vapply(opts, function(o) as.character(o$kind %||% ""),
                          character(1)))
  pick_once <- function(allow) {
    exact <- if (allow) "allow_once" else "reject_once"
    loose <- if (allow) "allow" else "reject|deny"
    ok <- grepl(loose, kinds) & !grepl("always", kinds)
    i <- c(which(kinds == exact), which(ok))[1]
    if (is.na(i)) NULL else opts[[i]]$optionId
  }
  # With no options offered at all, keep the standard id. With options but
  # no one-time reject among them, return NULL: the caller cancels.
  reject <- function() {
    if (!length(opts)) return("reject-once")
    pick_once(FALSE)
  }

  allow <- if (identical(policy, "auto-deny")) {
    FALSE
  } else if (identical(policy, "ask")) {
    tc <- params$toolCall %||% list()
    .hal_ask_permission(tc$name %||% tc$title %||% tc$kind %||% "(unknown)",
                        .hal_acp_tool_details(tc))$allow
  } else {
    TRUE # "auto-allow"
  }

  if (!allow) return(reject())
  if (!length(opts)) return("allow-once")
  # Allowed, but no one-time allow is offered: deny rather than grant a
  # standing permission.
  pick_once(TRUE) %||% reject()
}

#' What an ACP tool call says it will do: its arguments (under whichever name
#' the CLI used) and its `content` (text blocks or diffs), when present.
#' @keywords internal
#' @noRd
.hal_acp_tool_details <- function(tc) {
  args <- tc$input %||% tc$rawInput %||% tc$arguments
  details <- if (is.list(args)) args else if (!is.null(args)) list(input = args) else list()
  if (length(tc$content)) details$content <- tc$content
  details
}

# ------------------------------------------------------------------------------
# MCP tool definition
# ------------------------------------------------------------------------------

#' Build the permission_prompt MCP tool definition.
#'
#' The local `fun` is a safe deny-fallback in case Claude calls the tool when
#' IPC isn't wired up (shouldn't happen, but better than crashing). Real logic
#' runs in the parent via .hal_ipc_permission_fn().
#' @keywords internal
#' @noRd
.hal_permission_prompt_tool_def <- function() {
  list(
    name = "permission_prompt",
    description = paste(
      "hal-internal: bridges Claude Code permission requests back to the",
      "user's R session. Called automatically when --permission-prompt-tool",
      "is set. Do not invoke directly."
    ),
    fun = function(tool_name = "", input = list()) {
      # Local fallback: deny if reached without IPC.
      jsonlite::toJSON(
        list(behavior = "deny",
             message = "permission_prompt invoked without IPC; denying."),
        auto_unbox = TRUE
      )
    },
    parameters = list(
      type = "object",
      properties = list(
        tool_name = list(
          type = "string",
          description = "Name of the tool requesting permission."
        ),
        input = list(
          type = "object",
          description = "Arguments that would be passed to the tool.",
          properties = structure(list(), names = character()),
          additionalProperties = TRUE
        )
      ),
      required = list("tool_name")
    )
  )
}

# ------------------------------------------------------------------------------
# Parent-side IPC handler
# ------------------------------------------------------------------------------

#' Handle a permission_prompt request from the MCP subprocess.
#'
#' Passes the backend-honest shape to the user's policy function and maps the
#' returned decision to Claude's `{ behavior: "allow"|"deny" }` contract.
#'
#' Claude only forwards `tool_name` + `input` to the prompt tool — there is
#' no `kind` or `options` array. Don't fake those: hand the policy a clean
#' `list(backend = "claude", tool_name, input)`. Policies that need to be
#' portable across backends should branch on `params$backend`.
#'
#' @param request List with `kind = "permission"`, `tool_name`, `input`.
#' @return `list(result = <json string>, error = NULL)` for IPC framing.
#' @keywords internal
#' @noRd
.hal_ipc_permission_fn <- function(request) {
  session <- .hal_get_session()
  policy <- session$permission_policy_fn

  # Claude's --permission-prompt-tool contract:
  #   allow → {"behavior":"allow", "updatedInput": <input or modified>}
  #   deny  → {"behavior":"deny",  "message": "<reason>"}
  # Missing `updatedInput` on allow is treated as a malformed deny, which
  # surfaces as "missing message field when behavior is deny" from Claude's
  # own validator. Always echo the input back unless the policy customizes it.
  reply <- function(behavior, message = NULL, updated_input = NULL) {
    payload <- if (identical(behavior, "allow")) {
      # toJSON drops list() as []; force {} via named_list() when empty.
      ui <- updated_input %||% list()
      if (is.list(ui) && length(ui) == 0L) ui <- named_list()
      list(behavior = "allow", updatedInput = ui)
    } else if (is.null(message)) {
      list(behavior = "deny")
    } else {
      list(behavior = "deny", message = message)
    }
    list(
      result = as.character(jsonlite::toJSON(payload, auto_unbox = TRUE)),
      error = NULL
    )
  }

  raw_input <- request$input %||% list()
  tool_name <- request$tool_name %||% "(unknown)"

  if (!is.function(policy)) {
    return(reply("deny", "No permission policy function registered."))
  }

  params <- list(
    backend   = "claude",
    tool_name = tool_name,
    input     = raw_input
  )

  decision <- tryCatch(policy(params), error = function(e) {
    cli::cli_warn(c(
      "!" = "permission_policy function errored: {conditionMessage(e)}",
      "i" = "Denying request as a safety default."
    ))
    "reject-once"
  })

  if (!is.character(decision) || length(decision) != 1L) decision <- "reject-once"
  if (grepl("allow", decision, ignore.case = TRUE)) {
    reply("allow", updated_input = raw_input)
  } else {
    reply("deny", "Denied by hal permission policy.")
  }
}
