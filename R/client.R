# Model ids already warned about this R session (see check_model()).
.hal_model_warned <- new.env(parent = emptyenv())

#' GitHub Copilot SDK Client
#'
#' @description
#' Manages the Copilot CLI subprocess in ACP (Agent Client Protocol) mode
#' and handles JSON-RPC 2.0 communication over NDJSON stdio. This is the
#' low-level transport layer -- most users should use [HalChat] instead.
#'
#' The client spawns the Copilot CLI with `--acp`, which starts it as a
#' JSON-RPC server. Authentication uses ambient Copilot credentials from
#' any editor (VS Code, Positron, JetBrains).
#'
#' @seealso [HalChat] for the high-level chat interface,
#'   [hal_available()] to check CLI availability.
#'
#' @examples
#' \dontrun{
#' # Preferred: use hal_client()
#' client <- hal_client()
#' client$handshake()
#' session <- client$new_session()
#' client$stop()
#' }
#'
#' @return An [R6][R6::R6Class] object of class `HalClient`. Methods return
#'   values as documented per method; construct with `HalClient$new()`.
#' @family client functions
#' @export
HalClient <- R6::R6Class(
  "HalClient",
  public = list(

    #' @description Create a new Copilot SDK client.
    #' @param model Model identifier (e.g., `"claude-sonnet-5"`, `"gpt-5.2"`).
    #'   Passed as `--model` to the CLI at startup. If `NULL`, falls back to the
    #'   `hal.default_model` option, then the `HAL_MODEL_COPILOT` environment
    #'   variable, then `COPILOT_MODEL`, then the server default.
    #' @param cli_path Path to the Copilot CLI binary. If `NULL`,
    #'   searches `PATH` and common install locations.
    #' @param permission_policy How to handle tool permission requests:
    #'   `"auto-allow"` (default) auto-approves all, `"auto-deny"` auto-denies,
    #'   or a function receiving the permission params and returning an option ID.
    #' @param on_text Callback function receiving each text chunk as it streams.
    #'   Signature: `function(chunk)`. Called for each `agent_message_chunk`.
    #' @param on_tool_call Callback function receiving tool call events.
    #'   Signature: `function(tool_call)`. Called on `tool_call` and
    #'   `tool_call_update` events with a `hal_tool_call` object.
    #' @param on_thought Callback function receiving thought chunks.
    #'   Signature: `function(chunk)`. Called for each `agent_thought_chunk`.
    #' @param quiet Logical; suppress informational messages during init,
    #'   handshake, and session creation (default: FALSE).
    initialize = function(model = NULL, cli_path = NULL,
                          permission_policy = "auto-allow",
                          on_text = NULL, on_tool_call = NULL,
                          on_thought = NULL, quiet = FALSE) {
      private$cli_info <- find_hal_cli(cli_path)
      private$model_id <- model %||% .hal_model_override("copilot")$value
      private$request_id <- 0L
      private$started <- FALSE
      private$initialized <- FALSE
      private$quiet <- isTRUE(quiet)
      private$permission_policy <- permission_policy
      private$registered_tools <- list()
      private$cb_on_text <- on_text
      private$cb_on_tool_call <- on_tool_call
      private$cb_on_thought <- on_thought
    },

    #' @description Start the Copilot CLI subprocess in ACP mode.
    #' @return Invisibly returns `self`.
    start = function() {
      if (private$started) {
        cli::cli_inform("Copilot client already running.")
        return(invisible(self))
      }

      info <- private$cli_info

      cli_args <- c(info$prefix_args, "--acp")
      if (!is.null(private$model_id)) {
        cli_args <- c(cli_args, "--model", private$model_id)
      }

      # Build MCP config if tools are registered
      if (length(private$registered_tools) > 0) {
        mcp <- build_mcp_config(private$registered_tools,
                                ipc_dir = private$ipc_dir,
                                backend = "copilot")
        private$mcp_config_path <- mcp$config_path
        private$mcp_script_path <- mcp$script_path
        private$mcp_tools_path <- mcp$tools_path
        cli_args <- c(cli_args,
                      "--additional-mcp-config",
                      paste0("@", mcp$config_path))
        cli::cli_inform(c(
          "i" = "MCP config: {length(private$registered_tools)} tool{?s} via --additional-mcp-config"
        ))
      }

      private$process <- processx::process$new(
        command = info$command,
        args = cli_args,
        stdin = "|",
        stdout = "|",
        stderr = "|",
        cleanup = TRUE,
        cleanup_tree = TRUE
      )

      # Poll until the process is responsive or clearly dead
      start_deadline <- Sys.time() + 5
      while (Sys.time() < start_deadline) {
        if (!private$process$is_alive()) {
          stderr_out <- private$process$read_all_error()
          cli::cli_abort(c(
            "Copilot CLI failed to start.",
            "x" = if (nzchar(stderr_out)) stderr_out else "Process exited immediately."
          ))
        }
        # Process is alive -- it's ready to accept input
        break
      }

      private$started <- TRUE
      if (!private$quiet) {
        cli::cli_inform(c(
          "v" = "Copilot ACP client started.",
          "i" = "Command: {info$command} {paste(cli_args, collapse = ' ')}"
        ))
      }

      invisible(self)
    },

    #' @description Stop the Copilot CLI subprocess.
    stop = function() {
      if (private$started && !is.null(private$process) && private$process$is_alive()) {
        private$process$kill_tree()  # a launcher (`gh copilot`) has a child
      }
      private$started <- FALSE
      private$initialized <- FALSE
      private$session_id <- NULL
      private$session_models <- list()
      private$read_buffer <- ""
      private$pending <- list()
      # Clean up temp MCP files
      for (f in c(private$mcp_tools_path, private$mcp_script_path,
                   private$mcp_config_path)) {
        if (!is.null(f) && file.exists(f)) unlink(f)
      }
      private$mcp_tools_path <- NULL
      private$mcp_script_path <- NULL
      private$mcp_config_path <- NULL
      # Clean up IPC directory
      if (!is.null(private$ipc_dir) && dir.exists(private$ipc_dir)) {
        unlink(private$ipc_dir, recursive = TRUE)
      }
      private$ipc_dir <- NULL
      private$ipc_eval_fn <- NULL
      invisible(self)
    },

    #' @description Register tools to expose via MCP server.
    #'
    #' Tools must be registered before the first `$prompt()` call (before the
    #' CLI subprocess starts). The tools are passed via `--additional-mcp-config`
    #' at startup. Registering tools after the CLI is running triggers a warning.
    #'
    #' Tools are merged into the existing set by name. Call multiple times to
    #' accumulate tools from different sources.
    #'
    #' @param tools Named list of tool definitions.
    #' @return Invisibly returns `self`.
    register_tools = function(tools) {
      if (private$started) {
        cli::cli_warn(c(
          "!" = "Tools registered after CLI started will not take effect.",
          "i" = "Register tools before the first {.fun $chat} or {.fun $prompt} call."
        ))
      }
      # Merge by name so multiple register_tools() calls accumulate
      for (nm in names(tools)) {
        private$registered_tools[[nm]] <- tools[[nm]]
      }
      invisible(self)
    },

    #' @description Perform the ACP `initialize` handshake.
    #'
    #' Sends the `initialize` request and `initialized` notification.
    #' Called automatically on first use if needed.
    #'
    #' @param timeout Timeout in seconds.
    #' @return The initialize result (agent info and capabilities).
    handshake = function(timeout = 15) {
      if (private$initialized) return(invisible(private$agent_info))
      if (!private$started) self$start()

      result <- self$request(
        method = "initialize",
        params = list(
          protocolVersion = 1,
          clientCapabilities = named_list()
        ),
        timeout = timeout
      )

      # Send initialized notification (required by protocol)
      self$notify("initialized")

      private$initialized <- TRUE
      private$agent_info <- result

      if (!private$quiet) {
        cli::cli_inform(c(
          "v" = "ACP handshake complete.",
          "i" = "Agent: {result$agentInfo$name} v{result$agentInfo$version}"
        ))
      }

      invisible(result)
    },

    #' @description Create a new ACP session.
    #'
    #' Sends `session/new` to create a session. The session holds conversation
    #' state server-side. Automatically performs the handshake if needed.
    #'
    #' Custom tools are configured via `--additional-mcp-config` at CLI startup
    #' (not via `mcpServers` in this call, which is broken per CLI issue #1040).
    #'
    #' If the client asked for a model (`--model`) that the new session does
    #' not list and does not use, it warns (class `hal_model_warning`, once
    #' per R session per model id), naming the model the session uses
    #' instead. hal does not pick a replacement; see [hal_models()].
    #'
    #' @param cwd Working directory to report to the server.
    #' @param timeout Timeout in seconds.
    #' @return The session result (session ID, available models, modes).
    new_session = function(cwd = getwd(), timeout = 15) {
      if (!private$initialized) self$handshake()

      params <- list(
        cwd = normalizePath(cwd, winslash = "/"),
        mcpServers = list()
      )

      result <- self$request(
        method = "session/new",
        params = params,
        timeout = timeout
      )

      private$session_id <- result$sessionId
      # Each session has its own model: new ones start on the CLI's model.
      if (!is.null(result$sessionId) && !is.null(result$models$currentModelId)) {
        private$session_models[[result$sessionId]] <- result$models$currentModelId
      }
      private$check_model(result)

      if (!private$quiet) {
        current_model <- result$models$currentModelId
        n_models <- length(result$models$availableModels)
        if (!is.null(current_model)) {
          cli::cli_inform(c(
            "v" = "Session created: {.val {result$sessionId}}",
            "i" = "Model: {.val {current_model}} ({n_models} available)"
          ))
        } else {
          cli::cli_inform(c(
            "v" = "Session created: {.val {result$sessionId}}"
          ))
        }
      }

      invisible(result)
    },

    #' @description Send a prompt and collect the streamed response.
    #'
    #' Sends `session/prompt` and reads `session/update` notifications until
    #' the final response arrives. Automatically creates a session if needed.
    #' The text is first checked for credentials and handled per
    #' `credential_action` (see [hal_configure()]). If the prompt fails while
    #' the CLI is still running the turn (it times out, or a callback such as
    #' `on_text` errors; any error except an ACP error response, which ends
    #' the turn itself), hal sends ACP `session/cancel` and waits up to 5
    #' seconds, then re-raises the error. Unlike `$cancel()`, it does not
    #' restart the CLI if the turn has not stopped by then: it warns instead,
    #' and keeps the session. The inactivity timeout restarts whenever hal
    #' finishes an `eval_r` request, so slow R code does not count against it.
    #'
    #' @param text The prompt text.
    #' @param timeout Timeout in seconds.
    #' @return A `hal_response` with `text`, `stop_reason`, `tool_calls`,
    #'   `thoughts`, and `events`.
    prompt = function(text, timeout = NULL) {
      # Governance: credential_action applies to whatever is sent (#15).
      text <- .hal_scan_unless_scanned(text)
      if (is.null(timeout)) timeout <- getOption("hal.prompt_timeout", 60)
      # Messages left over from a prompt that failed (timeout, error) belong
      # to that turn, not this one: drop them, as hal did before the queue.
      private$read_buffer <- ""
      private$pending <- list()
      if (is.null(private$session_id)) self$new_session()

      id <- private$next_id()
      private$current_prompt_id <- id
      private$cancelled <- FALSE

      msg <- jsonlite::toJSON(
        list(
          jsonrpc = "2.0",
          id = id,
          method = "session/prompt",
          params = list(
            sessionId = private$session_id,
            prompt = list(
              list(type = "text", text = text)
            )
          )
        ),
        auto_unbox = TRUE,
        null = "null"
      )

      private$send_ndjson(msg)
      on.exit(private$current_prompt_id <- NULL)
      tryCatch(
        private$receive_prompt_response(id = id, timeout = timeout),
        interrupt = function(cnd) {
          private$cancelled <- TRUE
          cli::cli_inform(c("!" = "Prompt interrupted."))
          # Return whatever has been collected so far, after telling the CLI
          # to stop the turn (otherwise it keeps running tools).
          partial <- private$partial_response
          tryCatch(private$cancel_turn(id), error = function(e) NULL)
          partial
        },
        error = function(e) {
          # A timeout, or an error in a callback, while the CLI is still
          # running the turn: stop it the same way as Ctrl+C, so its late
          # output does not reach the next prompt (#29). An ACP error
          # response (hal_acp_error) means the CLI already ended the turn.
          if (!inherits(e, "hal_acp_error")) {
            tryCatch(private$cancel_turn(id, restart = FALSE),
                     error = function(e2) NULL)
          }
          stop(e)
        }
      )
    },

    #' @description Send a JSON-RPC request and wait for a response.
    #' @param method JSON-RPC method name.
    #' @param params Named list of parameters.
    #' @param timeout Timeout in seconds.
    #' @return Parsed JSON response result.
    request = function(method, params = list(), timeout = 60) {
      if (!private$started) self$start()

      id <- private$next_id()

      msg <- jsonlite::toJSON(
        list(
          jsonrpc = "2.0",
          id = id,
          method = method,
          params = params
        ),
        auto_unbox = TRUE,
        null = "null"
      )

      private$send_ndjson(msg)
      private$receive_response(id = id, timeout = timeout)
    },

    #' @description Send a JSON-RPC notification (no response expected).
    #' @param method JSON-RPC method name.
    #' @param params Named list of parameters.
    notify = function(method, params = list()) {
      if (!private$started) self$start()

      msg <- jsonlite::toJSON(
        list(
          jsonrpc = "2.0",
          method = method,
          params = params
        ),
        auto_unbox = TRUE,
        null = "null"
      )

      private$send_ndjson(msg)
      invisible(self)
    },

    #' @description Switch models mid-session.
    #'
    #' Changes the active model without losing conversation context.
    #' Use [hal_models()] to see available model IDs.
    #'
    #' @param model Model identifier (e.g., `"gpt-4.1"`, `"claude-haiku-4.5"`).
    #' @param timeout Timeout in seconds.
    #' @return Invisibly returns `self`.
    switch_model = function(model, timeout = 10) {
      if (is.null(private$session_id)) self$new_session()

      self$request(
        method = "session/set_model",
        params = list(
          sessionId = private$session_id,
          modelId = model
        ),
        timeout = timeout
      )
      private$session_models[[private$session_id]] <- model

      cli::cli_inform(c("v" = "Model switched to {.val {model}}."))
      invisible(self)
    },

    #' @description Set the session mode.
    #'
    #' Switches between Agent, Plan, and Autopilot modes.
    #' - **Agent**: Default conversational mode.
    #' - **Plan**: Multi-step planning mode with structured output.
    #' - **Autopilot**: Autonomous mode that runs until task completion
    #'   without user interaction (experimental).
    #'
    #' @param mode `"agent"`, `"plan"`, or `"autopilot"`.
    #' @param timeout Timeout in seconds.
    #' @return Invisibly returns `self`.
    set_mode = function(mode = c("agent", "plan", "autopilot"), timeout = 10) {
      mode <- match.arg(mode)
      if (is.null(private$session_id)) self$new_session()

      mode_uri <- paste0(
        "https://agentclientprotocol.com/protocol/session-modes#", mode
      )

      self$request(
        method = "session/set_mode",
        params = list(
          sessionId = private$session_id,
          modeId = mode_uri
        ),
        timeout = timeout
      )

      cli::cli_inform(c("v" = "Mode set to {.val {mode}}."))
      invisible(self)
    },

    #' @description Get the current session ID.
    #' @return Character string, or `NULL` if no session is active.
    get_session_id = function() {
      private$session_id
    },

    #' @description Get the model the current session runs on: the model
    #'   Copilot reported when the session started (it may differ from the one
    #'   requested, see `new_session()`), or the one set with
    #'   `switch_model()`. Before a session starts, the requested model.
    #' @return Character string, or `NULL` if none is known.
    get_model = function() {
      sid <- private$session_id
      (if (!is.null(sid)) private$session_models[[sid]]) %||% private$model_id
    },

    #' @description Create a temporary new session, saving the current one.
    #'
    #' Used internally by disposable verbs (`hal_ask`) to get history isolation
    #' on the same CLI process. Call `restore_session()` to switch back.
    #'
    #' @return The saved (previous) session ID (invisibly).
    swap_session = function() {
      # Tagged with the CLI generation: after a restart (see cancel()) the
      # saved session no longer exists, and restore_session() drops it.
      saved <- private$session_id
      if (!is.null(saved)) attr(saved, "generation") <- private$generation
      private$session_id <- NULL
      self$new_session()
      invisible(saved)
    },

    #' @description Restore a previously saved session ID. If the CLI was
    #'   restarted since `swap_session()` (see `$cancel()`), that session no
    #'   longer exists: the ID is dropped and the next prompt starts a new
    #'   session.
    #' @param session_id The session ID returned by `swap_session()`.
    #' @return Invisibly returns `self`.
    restore_session = function(session_id) {
      gen <- attr(session_id, "generation")
      if (!is.null(gen) && !identical(gen, private$generation)) {
        session_id <- NULL  # the CLI restarted; next prompt starts a session
      }
      # Leaving the throwaway session for good: forget its model, so a
      # hal_ask() per row does not grow the map without bound.
      leaving <- private$session_id
      if (!is.null(leaving) && !identical(leaving, as.vector(session_id))) {
        private$session_models[[leaving]] <- NULL
      }
      private$session_id <- as.vector(session_id)
      invisible(self)
    },

    #' @description Cancel the current in-flight prompt.
    #'
    #' Signals the streaming loop to stop and return a partial response with
    #' `stop_reason = "interrupted"`. Safe to call from callbacks, Shiny
    #' observers, or a second thread. Does nothing if no prompt is active.
    #'
    #' For interactive use, pressing Ctrl+C (ESC in RStudio) during a prompt
    #' achieves the same effect automatically.
    #'
    #' Either way, hal also tells the Copilot CLI to stop the turn (ACP
    #' `session/cancel`) and waits up to 5 seconds for it to finish. Tool
    #' permission requests that arrive meanwhile are answered as cancelled,
    #' and `eval_r` requests are refused rather than run. If the CLI has not
    #' finished by then, or you press Ctrl+C again, hal restarts the CLI
    #' with a warning: nothing from the old turn can run, but the next
    #' prompt starts a new Copilot session, so the model does not remember
    #' the conversation so far.
    #'
    #' @return Invisibly returns `self`.
    cancel = function() {
      private$cancelled <- TRUE
      invisible(self)
    },

    #' @description Configure IPC for live eval_r execution.
    #'
    #' When set, the polling loop checks for eval_r requests from the MCP
    #' subprocess and executes them in the user's R session via `eval_fn`.
    #'
    #' @param ipc_dir Path to the IPC directory for request/response files.
    #' @param eval_fn Function taking a code string and returning
    #'   `list(result = "...", error = NULL)` or `list(result = NULL, error = "...")`.
    #' @param permission_fn Optional handler for permission requests arriving
    #'   over IPC. hal does not use it on copilot, which answers permission
    #'   requests over ACP (see `permission_policy`); kept for callers that
    #'   supply their own. Takes the parsed request object and returns the
    #'   same `list(result, error)` shape as `eval_fn`.
    #' @return Invisibly returns `self`.
    set_ipc = function(ipc_dir, eval_fn = NULL, permission_fn = NULL) {
      private$ipc_dir <- ipc_dir
      private$ipc_eval_fn <- eval_fn
      private$ipc_permission_fn <- permission_fn
      invisible(self)
    },

    #' @description Check if the client subprocess is running.
    #' @return Logical.
    is_alive = function() {
      private$started && !is.null(private$process) && private$process$is_alive()
    },

    #' @description Read any available stderr output (for debugging).
    #' @return Character string.
    read_stderr = function() {
      if (!is.null(private$process)) {
        private$process$read_error()
      } else {
        ""
      }
    }
  ),

  private = list(
    cli_info = NULL,
    model_id = NULL,
    process = NULL,
    request_id = 0L,
    started = FALSE,
    initialized = FALSE,
    quiet = FALSE,
    session_id = NULL,
    session_models = list(),
    read_buffer = "",
    pending = list(),
    generation = 0L,
    cancel_timeout = 5,
    agent_info = NULL,
    permission_policy = "auto-allow",
    registered_tools = list(),
    cancelled = FALSE,
    current_prompt_id = NULL,
    partial_response = NULL,
    cb_on_text = NULL,
    cb_on_tool_call = NULL,
    cb_on_thought = NULL,
    mcp_config_path = NULL,
    mcp_tools_path = NULL,
    mcp_script_path = NULL,
    ipc_dir = NULL,
    ipc_eval_fn = NULL,
    ipc_permission_fn = NULL,

    # Tell the user, once per R session per model id, when the model hal
    # asked for is not in the session's model list: Copilot retires ids (it
    # dropped claude-sonnet-4.6), and a stale default or HAL_MODEL_COPILOT
    # otherwise fails or falls back with no explanation. Detect and tell
    # only: hal does not pick a replacement (models differ in premium cost).
    check_model = function(result) {
      wanted <- private$model_id
      # Once per R session per model id: hal_do() workers, hal_models() and
      # hal_reset() each build a new client.
      if (!is.character(wanted) || length(wanted) != 1L || is.na(wanted) ||
          !nzchar(wanted) || isTRUE(.hal_model_warned[[wanted]])) {
        return(invisible())
      }
      ids <- vapply(result$models$availableModels %||% list(),
                    function(m) as.character(m$modelId %||% NA_character_),
                    character(1))
      current <- result$models$currentModelId
      # Listed, or in use anyway (an unlisted preview id the CLI accepted).
      if (!length(ids) || wanted %in% ids || identical(current, wanted)) {
        return(invisible())
      }
      .hal_model_warned[[wanted]] <- TRUE
      current <- current %||% "Copilot's default"
      cli::cli_warn(c(
        "!" = "Model {.val {wanted}} is not available on Copilot; this session uses {.val {current}}.",
        "i" = "Choose one from {.code hal_models()} and set it for copilot alone with {.envvar HAL_MODEL_COPILOT} in {.file .Renviron}; {.code hal_status()} shows where {.val {wanted}} came from."
      ), class = c("hal_model_warning", "hal_warning"))
      invisible()
    },

    next_id = function() {
      private$request_id <- private$request_id + 1L
      private$request_id
    },

    # NDJSON framing: one JSON object per line, terminated by \n
    send_ndjson = function(msg) {
      payload <- paste0(as.character(msg), "\n")
      private$process$write_input(payload)
    },

    # Parse buffered NDJSON lines from a chunk, returns list of parsed objects
    # and remaining buffer
    parse_ndjson_chunk = function(buffer, chunk) {
      buffer <- paste0(buffer, chunk)
      lines <- strsplit(buffer, "\n", fixed = TRUE)[[1]]

      # Last element might be incomplete (no trailing \n)
      if (!endsWith(buffer, "\n")) {
        remaining <- lines[length(lines)]
        lines <- lines[-length(lines)]
      } else {
        remaining <- ""
      }

      parsed <- list()
      for (line in lines) {
        line <- trimws(line)
        if (!nzchar(line)) next

        obj <- tryCatch(
          jsonlite::fromJSON(line, simplifyVector = FALSE),
          error = function(e) NULL
        )
        if (!is.null(obj)) {
          parsed <- c(parsed, list(obj))
        }
      }

      list(parsed = parsed, buffer = remaining)
    },

    # Read NDJSON lines until we find a response matching `id`
    # Discards any notifications (used for initialize, session/new)
    receive_response = function(id, timeout = 60) {
      deadline <- Sys.time() + timeout

      while (Sys.time() < deadline) {
        chunk <- private$read_stdout(500)
        if (nzchar(chunk) || length(private$pending)) {
          result <- private$parse_ndjson_chunk(private$read_buffer, chunk)
          private$read_buffer <- result$buffer
          private$pending <- c(private$pending, result$parsed)

          while (length(private$pending)) {
            obj <- private$pending[[1]]
            private$pending <- private$pending[-1]
            if (!is.null(obj$id) && obj$id == id) {
              if (!is.null(obj$error)) {
                cli::cli_abort(c(
                  "Copilot ACP error",
                  "x" = paste0("[", obj$error$code, "] ", obj$error$message)
                ))
              }
              return(obj$result)
            }
          }
        }

        private$check_alive()
      }

      cli::cli_abort("Copilot ACP request timed out after {timeout} seconds.")
    },

    # Read NDJSON lines for session/prompt -- collects session/update
    # notifications and extracts text chunks until the final response arrives.
    # Also handles:
    # - session/request_permission: auto-responds based on permission_policy
    # - tool_call / tool_call_update events: captured in tool_calls list
    receive_prompt_response = function(id, timeout = 60) {
      deadline <- Sys.time() + timeout
      text_parts <- character()
      thought_parts <- character()
      events <- list()
      tool_calls <- list()

      # Helper to build partial response from current state
      build_partial <- function(stop_reason = "interrupted") {
        hal_response(
          text = paste0(text_parts, collapse = ""),
          stop_reason = stop_reason,
          tool_calls = tool_calls,
          thoughts = thought_parts,
          events = events
        )
      }

      # Keep partial_response updated so interrupt handler can access it
      private$partial_response <- build_partial()

      while (Sys.time() < deadline) {
        # Check programmatic cancel
        if (private$cancelled) {
          cli::cli_inform(c("!" = "Prompt cancelled."))
          partial <- build_partial()
          tryCatch(private$cancel_turn(id), error = function(e) NULL)
          return(partial)
        }

        chunk <- private$read_stdout(500)
        if (nzchar(chunk) || length(private$pending)) {
          # Reset deadline on activity -- server-side tool calls can be slow
          deadline <- Sys.time() + timeout

          result <- private$parse_ndjson_chunk(private$read_buffer, chunk)
          private$read_buffer <- result$buffer
          private$pending <- c(private$pending, result$parsed)

          while (length(private$pending)) {
            # cancel() from a callback: stop here, and let drain_turn()
            # answer what is left (permissions as cancelled).
            if (private$cancelled) break
            # Take each message off the shared queue before handling it, so
            # an interrupt part-way through leaves the rest for drain_turn().
            obj <- private$pending[[1]]
            private$pending <- private$pending[-1]

            # Permission request -- has an id and method
            if (identical(obj$method, "session/request_permission") &&
                !is.null(obj$id)) {
              private$handle_permission_request(obj)
              # Time spent answering an "ask" prompt is not the CLI stalling.
              deadline <- Sys.time() + timeout
              next
            }

            # Session update notification (streaming)
            if (identical(obj$method, "session/update")) {
              events <- c(events, list(obj))
              update <- obj$params$update
              update_type <- update$sessionUpdate

              if (identical(update_type, "agent_message_chunk")) {
                content <- update$content
                if (identical(content$type, "text") && !is.null(content$text)) {
                  text_parts <- c(text_parts, content$text)
                  if (is.function(private$cb_on_text)) {
                    private$cb_on_text(content$text)
                  }
                }
              } else if (identical(update_type, "agent_thought_chunk")) {
                # Model reasoning / thinking
                content <- update$content
                if (identical(content$type, "text") && !is.null(content$text)) {
                  thought_parts <- c(thought_parts, content$text)
                  if (is.function(private$cb_on_thought)) {
                    private$cb_on_thought(content$text)
                  }
                }
              } else if (identical(update_type, "tool_call")) {
                # Tool call initiated (pending)
                tc <- hal_tool_call(
                  tool_call_id = update$toolCallId,
                  title = update$title,
                  kind = update$kind,
                  status = update$status %||% "pending",
                  input = update$rawInput
                )
                tool_calls <- c(tool_calls, list(tc))
                if (is.function(private$cb_on_tool_call)) {
                  private$cb_on_tool_call(tc)
                }
              } else if (identical(update_type, "tool_call_update")) {
                # Tool call completed/failed
                tc_id <- update$toolCallId
                for (i in seq_along(tool_calls)) {
                  if (identical(tool_calls[[i]]$tool_call_id, tc_id)) {
                    tool_calls[[i]]$status <- update$status %||% "updated"
                    if (!is.null(update$rawOutput)) {
                      tool_calls[[i]]$output <- update$rawOutput$content
                    }
                    if (is.function(private$cb_on_tool_call)) {
                      private$cb_on_tool_call(tool_calls[[i]])
                    }
                    break
                  }
                }
              }

              # Update partial response after processing each event
              private$partial_response <- build_partial()
              next
            }

            # Final response with matching id
            if (!is.null(obj$id) && obj$id == id) {
              if (!is.null(obj$error)) {
                # Classed: the turn is over, so prompt() does not cancel it.
                cli::cli_abort(c(
                  "Copilot ACP error",
                  "x" = paste0("[", obj$error$code, "] ", obj$error$message)
                ), class = c("hal_acp_error", "hal_error"))
              }
              resp <- hal_response(
                text = paste0(text_parts, collapse = ""),
                stop_reason = obj$result$stopReason,
                tool_calls = tool_calls,
                thoughts = thought_parts,
                events = events
              )
              private$partial_response <- NULL
              return(resp)
            }
          }
        }

        # Check for IPC eval_r requests from MCP subprocess (not once
        # cancelled: drain_turn() refuses them instead). Time spent running
        # eval_r is hal's, not the CLI stalling: restart the deadline.
        if (!private$cancelled && private$process_ipc() > 0L) {
          deadline <- Sys.time() + timeout
        }

        private$check_alive()
      }

      cli::cli_abort("Copilot ACP prompt timed out after {timeout} seconds.")
    },

    # Poll then read stdout -- processx requires poll_io() before read_output()
    read_stdout = function(poll_ms = 500) {
      private$process$poll_io(poll_ms)
      private$process$read_output()
    },

    # Answer a session/request_permission request: `selected` with the
    # option id, or ACP's `cancelled` outcome when `option_id` is NULL.
    send_permission_outcome = function(req_id, option_id) {
      outcome <- if (is.null(option_id)) {
        list(outcome = "cancelled")
      } else {
        list(outcome = "selected", optionId = option_id)
      }
      private$send_ndjson(jsonlite::toJSON(
        list(jsonrpc = "2.0", id = req_id, result = list(outcome = outcome)),
        auto_unbox = TRUE,
        null = "null"
      ))
    },

    # Handle a session/request_permission JSON-RPC request from the CLI.
    # Responds with the selected option based on permission_policy.
    handle_permission_request = function(obj) {
      req_id <- obj$id
      # Answer the CLI even if the user interrupts an "ask" prompt (Ctrl+C),
      # or an error escapes it: otherwise it keeps waiting on this request,
      # and the cancel that follows (#29) cannot finish the turn. The calling
      # handler runs, then the condition carries on unwinding.
      answer_cancelled <- function(cnd) private$send_permission_outcome(req_id, NULL)
      option_id <- withCallingHandlers(
        .hal_acp_permission_option(private$permission_policy, obj$params),
        interrupt = answer_cancelled,
        error = answer_cancelled
      )
      private$send_permission_outcome(req_id, option_id)
      option_id <- option_id %||% "cancelled"

      # Log what was decided. Name and input come from the same helpers the
      # "ask" prompt uses, so the log names the call the user approved.
      tc <- obj$params$toolCall %||% list()
      tool_name <- .hal_escape_controls(.hal_acp_tool_name(tc))
      tool_kind <- obj$params$permissionRequest$kind %||% tc$kind %||% ""
      # "other" is uninformative (default for MCP tools), skip it; so is a
      # kind the name already fell back to.
      if (tool_kind %in% c("other", tool_name)) tool_kind <- ""
      label <- if (nzchar(tool_kind)) {
        paste0(tool_name, " (", tool_kind, ")")
      } else {
        tool_name
      }

      # One line of the input for the log (the prompt shows it in full).
      details <- .hal_acp_tool_details(tc)
      display_input <- if (!is.null(details$code)) {
        as.character(details$code)[1]
      } else {
        .hal_permission_preview(details)
      }
      display_input <- .hal_escape_controls(gsub("\\s*\n\\s*", " ", display_input))
      if (nchar(display_input) > 120) {
        display_input <- paste0(substr(display_input, 1, 117), "...")
      }

      if (nzchar(display_input)) {
        cli::cli_inform(c("i" = "Permission: {label} [{option_id}]",
                          " " = "  {display_input}"))
      } else {
        cli::cli_inform(c("i" = "Permission: {label} [{option_id}]"))
      }
    },

    # Process pending IPC eval_r requests from the MCP subprocess.
    # The MCP script writes request-{id}.json files; we eval the code locally
    # and write response-{id}.json files back.
    # With `refuse = TRUE` (draining a cancelled turn), every request is
    # answered with an error and nothing runs.
    # Returns the number of requests answered, so the prompt loop can reset
    # its inactivity deadline after a long eval_r.
    process_ipc = function(refuse = FALSE) {
      if (is.null(private$ipc_dir)) return(0L)
      if (!dir.exists(private$ipc_dir)) return(0L)
      handled <- 0L

      req_files <- list.files(
        private$ipc_dir, pattern = "^request-.*\\.json$", full.names = TRUE
      )
      for (req_file in req_files) {
        req <- .hal_safe_read_json(req_file)
        if (is.null(req) || is.null(req$id)) {
          unlink(req_file)
          next
        }
        unlink(req_file)

        write_resp <- function(result) {
          resp_list <- list(id = req$id, result = result$result,
                            error = result$error)
          # Plot vision: base64 PNG rides along as an extra field; the
          # subprocess passes unknown fields through untouched.
          if (!is.null(result$image)) resp_list$image <- result$image
          resp <- as.character(jsonlite::toJSON(
            resp_list, auto_unbox = TRUE, null = "null"
          ))
          resp_file <- file.path(private$ipc_dir,
                                 paste0("response-", req$id, ".json"))
          if (!.hal_atomic_write(resp_file, resp)) {
            cli::cli_warn(c(
              "!" = "IPC response write failed for {.val {req$id}}.",
              "i" = "Likely an antivirus / EDR file lock on tempdir."
            ))
          }
        }

        kind <- req$kind %||% "eval"
        result <- if (refuse) {
          list(result = NULL,
               error = "The turn was cancelled, so this request was not run.")
        } else if (identical(kind, "permission") &&
                   is.function(private$ipc_permission_fn)) {
          tryCatch(
            private$ipc_permission_fn(req),
            error = function(e) list(
              result = NULL,
              error = paste("IPC permission error:", conditionMessage(e))
            )
          )
        } else if (identical(kind, "eval") &&
                   is.function(private$ipc_eval_fn) &&
                   !is.null(req$code)) {
          # On Ctrl+C, answer before the interrupt unwinds: otherwise the MCP
          # subprocess waits out its own timeout and the turn cannot end.
          withCallingHandlers(
            tryCatch(
              private$ipc_eval_fn(req$code),
              error = function(e) list(
                result = NULL,
                error = paste("IPC eval error:", conditionMessage(e))
              )
            ),
            interrupt = function(cnd) {
              write_resp(list(result = NULL, error = "Interrupted by the user."))
            }
          )
        } else {
          list(result = NULL,
               error = paste0("No IPC handler for kind: ", kind))
        }

        write_resp(result)
        handled <- handled + 1L
      }
      handled
    },

    # Stop an in-flight turn (Ctrl+C or cancel()): send ACP's session/cancel
    # notification and drain the turn (drain_turn()). If the CLI has not
    # ended the turn within private$cancel_timeout seconds, or the user
    # presses Ctrl+C again, restart the CLI: the old turn's output cannot
    # be told apart from a new turn's, so a turn left running would leak.
    # `restart = FALSE` (after an error or timeout, #29): on a timeout, warn
    # and keep the CLI and its conversation; a second Ctrl+C still restarts.
    cancel_turn = function(id, restart = TRUE) {
      if (is.null(private$session_id) || is.null(private$process) ||
          !private$process$is_alive()) {
        return(invisible(FALSE))
      }
      # Everything inside the tryCatch, so a second Ctrl+C at any point
      # (even while the message prints) leads to the restart below.
      forced <- FALSE
      done <- tryCatch({
        cli::cli_inform(c(
          "i" = "Stopping the turn (press Ctrl+C again to force)..."
        ))
        self$notify("session/cancel", list(sessionId = private$session_id))
        private$drain_turn(id, private$cancel_timeout)
      },
      interrupt = function(cnd) {
        forced <<- TRUE
        FALSE
      },
      error = function(e) FALSE)
      if (!isTRUE(done)) {
        if (restart || forced) {
          private$restart_process()
        } else {
          # After an error or timeout (not a deliberate stop), keep the CLI
          # and its conversation rather than restart it (#29).
          cli::cli_warn(c(
            "!" = "The Copilot CLI did not confirm that it stopped the turn.",
            "i" = "Its late output may reach your next prompt; {.code hal_reset()} restarts the CLI."
          ), class = c("hal_cancel_warning", "hal_warning"))
        }
      }
      invisible(isTRUE(done))
    },

    # Read and discard the rest of a cancelled turn until the CLI answers
    # its session/prompt (ACP stopReason "cancelled"). Messages already
    # queued are handled first. Permission requests get ACP's `cancelled`
    # outcome and IPC requests are refused, so nothing more runs. Returns
    # TRUE once the answer arrives, FALSE on timeout or if the CLI exits.
    drain_turn = function(id, timeout) {
      deadline <- Sys.time() + timeout
      while (Sys.time() < deadline && private$process$is_alive()) {
        while (length(private$pending)) {
          obj <- private$pending[[1]]
          private$pending <- private$pending[-1]
          if (identical(obj$method, "session/request_permission") &&
              !is.null(obj$id)) {
            private$send_permission_outcome(obj$id, NULL)
            next
          }
          if (is.null(obj$method) && !is.null(obj$id) && obj$id == id) {
            return(TRUE)
          }
        }
        private$process_ipc(refuse = TRUE)
        chunk <- private$read_stdout(100)
        if (!nzchar(chunk)) next
        res <- private$parse_ndjson_chunk(private$read_buffer, chunk)
        private$read_buffer <- res$buffer
        private$pending <- c(private$pending, res$parsed)
      }
      FALSE
    },

    # Kill the CLI after a turn it would not stop. The fresh CLI keeps the
    # registered tools, IPC and the startup model; it does not get the
    # session's mode, a model set with switch_model(), HalChat's system
    # prompt, or the old conversation (a rare path, accepted in #28).
    restart_process = function() {
      # State first, so an interrupt part-way through still leaves a client
      # whose next request starts a fresh CLI.
      proc <- private$process
      mcp_files <- c(private$mcp_tools_path, private$mcp_script_path,
                     private$mcp_config_path)
      private$mcp_tools_path <- NULL
      private$mcp_script_path <- NULL
      private$mcp_config_path <- NULL
      private$started <- FALSE
      private$initialized <- FALSE
      private$session_id <- NULL
      private$session_models <- list()
      private$read_buffer <- ""
      private$pending <- list()
      private$generation <- private$generation + 1L
      # The whole tree: a launcher (`gh copilot`) would otherwise leave the
      # real agent running the old turn.
      if (!is.null(proc) && proc$is_alive()) proc$kill_tree()
      for (f in mcp_files) if (file.exists(f)) unlink(f)
      # eval_r requests the old turn wrote before it died must not run on
      # the next prompt.
      private$process_ipc(refuse = TRUE)
      cli::cli_warn(c(
        "!" = "The Copilot CLI did not stop the turn, so hal restarted it.",
        "i" = "Your next prompt starts a new Copilot session: the model will not remember this conversation."
      ))
      invisible()
    },

    check_alive = function() {
      if (!private$process$is_alive()) {
        stderr_out <- private$process$read_all_error()
        cli::cli_abort(c(
          "Copilot CLI process died unexpectedly.",
          "x" = if (nzchar(stderr_out)) stderr_out else "No stderr output."
        ))
      }
    },

    # Clean up temp MCP files if the R6 object is garbage-collected
    # without an explicit $stop() call. processx handles the subprocess
    # via cleanup = TRUE, but temp files would otherwise leak.
    finalize = function() {
      for (f in c(private$mcp_tools_path, private$mcp_script_path,
                   private$mcp_config_path)) {
        if (!is.null(f) && file.exists(f)) try(unlink(f), silent = TRUE)
      }
      if (!is.null(private$ipc_dir) && dir.exists(private$ipc_dir)) {
        try(unlink(private$ipc_dir, recursive = TRUE), silent = TRUE)
      }
    }
  )
)
