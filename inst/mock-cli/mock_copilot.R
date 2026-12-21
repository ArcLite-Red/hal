# Mock Copilot CLI for offline testing
#
# Speaks NDJSON over stdio, same protocol as "copilot --acp".
# Scenario name passed as first command-line arg (default: "basic").
# No hal dependency — only jsonlite.

library(jsonlite)

args <- commandArgs(trailingOnly = TRUE)
all_args <- args  # kept whole, for flags such as --model
# Filter out --acp (injected by HalClient$start())
args <- args[args != "--acp"]
scenario <- if (length(args) >= 1) args[1] else "basic"

# -- NDJSON I/O ---------------------------------------------------------------

send <- function(obj) {
  msg <- toJSON(obj, auto_unbox = TRUE, null = "null")
  cat(msg, "\n", sep = "", file = stdout())
  flush(stdout())
}

send_result <- function(id, result) {
  send(list(jsonrpc = "2.0", id = id, result = result))
}

send_error <- function(id, code, message) {
  send(list(jsonrpc = "2.0", id = id,
            error = list(code = code, message = message)))
}

send_notification <- function(method, params) {
  send(list(jsonrpc = "2.0", method = method, params = params))
}

# -- Session state -------------------------------------------------------------

session_id <- "mock-session-001"
sessions_created <- 0L
prompt_count <- 0L
cancel_prompts <- 0L
permission_id_counter <- 1000L

# -- Prompt response generators ------------------------------------------------

respond_basic <- function(id) {
  send_notification("session/update", list(
    sessionId = session_id,
    update = list(
      sessionUpdate = "agent_message_chunk",
      content = list(type = "text", text = "Hello from ")
    )
  ))
  send_notification("session/update", list(
    sessionId = session_id,
    update = list(
      sessionUpdate = "agent_message_chunk",
      content = list(type = "text", text = "MockCopilot.")
    )
  ))
  send_result(id, list(stopReason = "end_turn"))
}

respond_echo <- function(id, prompt_text) {
  send_notification("session/update", list(
    sessionId = session_id,
    update = list(
      sessionUpdate = "agent_message_chunk",
      content = list(type = "text", text = prompt_text)
    )
  ))
  send_result(id, list(stopReason = "end_turn"))
}

respond_tool_call <- function(id) {
  send_notification("session/update", list(
    sessionId = session_id,
    update = list(
      sessionUpdate = "agent_message_chunk",
      content = list(type = "text", text = "Let me check. ")
    )
  ))
  send_notification("session/update", list(
    sessionId = session_id,
    update = list(
      sessionUpdate = "tool_call",
      toolCallId = "tc-001",
      title = "view README.md",
      kind = "read",
      status = "pending",
      rawInput = list(path = "README.md")
    )
  ))
  send_notification("session/update", list(
    sessionId = session_id,
    update = list(
      sessionUpdate = "tool_call_update",
      toolCallId = "tc-001",
      status = "completed",
      rawOutput = list(content = "# hal\nA coding agent for R.")
    )
  ))
  send_notification("session/update", list(
    sessionId = session_id,
    update = list(
      sessionUpdate = "agent_message_chunk",
      content = list(type = "text", text = "Done.")
    )
  ))
  send_result(id, list(stopReason = "end_turn"))
}

respond_thoughts <- function(id) {
  send_notification("session/update", list(
    sessionId = session_id,
    update = list(
      sessionUpdate = "agent_thought_chunk",
      content = list(type = "text", text = "Let me think...")
    )
  ))
  send_notification("session/update", list(
    sessionId = session_id,
    update = list(
      sessionUpdate = "agent_thought_chunk",
      content = list(type = "text", text = " Okay, I know.")
    )
  ))
  send_notification("session/update", list(
    sessionId = session_id,
    update = list(
      sessionUpdate = "agent_message_chunk",
      content = list(type = "text", text = "Here is my answer.")
    )
  ))
  send_result(id, list(stopReason = "end_turn"))
}

respond_permission <- function(id, con) {
  # Send permission request (this has its own id)
  permission_id_counter <<- permission_id_counter + 1L
  perm_id <- permission_id_counter

  send(list(
    jsonrpc = "2.0",
    id = perm_id,
    method = "session/request_permission",
    params = list(
      sessionId = session_id,
      options = list(
        list(optionId = "allow-once", kind = "allow",
             description = "Allow this action"),
        list(optionId = "reject-once", kind = "reject",
             description = "Reject this action")
      ),
      toolCall = list(
        title = "edit test.R",
        kind = "write"
      )
    )
  ))

  # Wait for client's permission response
  while (TRUE) {
    line <- readLines(con, n = 1, warn = FALSE)
    if (length(line) == 0) return()
    line <- trimws(line)
    if (!nzchar(line)) next
    resp <- tryCatch(fromJSON(line, simplifyVector = FALSE),
                     error = function(e) NULL)
    if (!is.null(resp) && !is.null(resp$id) && resp$id == perm_id) break
  }

  # Now send the actual prompt response
  send_notification("session/update", list(
    sessionId = session_id,
    update = list(
      sessionUpdate = "agent_message_chunk",
      content = list(type = "text", text = "Permission handled.")
    )
  ))
  send_result(id, list(stopReason = "end_turn"))
}

# -- Cancellation (ACP session/cancel) -------------------------------------------
#
# The first prompt starts a turn and waits for session/cancel; later prompts
# answer like "basic". What the mock receives is appended to HAL_MOCK_LOG
# (when set) so tests can check it.
#   cancel             answers the cancel at once with stopReason "cancelled",
#                      after one late update the client must not read as
#                      part of the next prompt
#   cancel_permission  after the cancel, sends one permission request (as if
#                      it was already in flight) and logs the outcome
#   cancel_slow        answers the cancel only after 6 seconds
#   cancel_burst       sends its first text and a permission request in one
#                      write, logs the permission outcome, then waits for
#                      the cancel
# A turn that has already logged a cancel (even from an earlier mock process,
# after hal restarted the CLI) is not cancellable again.

mock_log <- function(...) {
  path <- Sys.getenv("HAL_MOCK_LOG", "")
  if (nzchar(path)) cat(paste0(..., "\n"), file = path, append = TRUE)
}

read_msg <- function(con) {
  repeat {
    line <- readLines(con, n = 1, warn = FALSE)
    if (length(line) == 0) return(NULL)
    line <- trimws(line)
    if (!nzchar(line)) next
    msg <- tryCatch(fromJSON(line, simplifyVector = FALSE), error = function(e) NULL)
    if (!is.null(msg)) return(msg)
  }
}

already_cancelled <- function() {
  path <- Sys.getenv("HAL_MOCK_LOG", "")
  nzchar(path) && file.exists(path) && any(startsWith(readLines(path), "cancel "))
}

respond_cancellable <- function(id, con, mode) {
  working <- list(jsonrpc = "2.0", method = "session/update", params = list(
    sessionId = session_id,
    update = list(sessionUpdate = "agent_message_chunk",
                  content = list(type = "text", text = "Working"))
  ))
  if (identical(mode, "cancel_burst")) {
    permission_id_counter <<- permission_id_counter + 1L
    perm_id <- permission_id_counter
    perm <- list(jsonrpc = "2.0", id = perm_id,
                 method = "session/request_permission",
                 params = list(sessionId = session_id,
                               options = list(list(optionId = "allow-once", kind = "allow_once"),
                                              list(optionId = "reject-once", kind = "reject_once")),
                               toolCall = list(title = "edit burst.R", kind = "edit")))
    # Both messages in one write, so the client reads them in one chunk.
    cat(toJSON(working, auto_unbox = TRUE, null = "null"), "\n",
        toJSON(perm, auto_unbox = TRUE, null = "null"), "\n",
        sep = "", file = stdout())
    flush(stdout())
    # ACP: the client may send session/cancel before answering the request.
    cancelled <- FALSE
    repeat {
      msg <- read_msg(con)
      if (is.null(msg)) return()
      if (identical(msg$method, "session/cancel")) {
        mock_log("cancel ", msg$params$sessionId)
        cancelled <- TRUE
        next
      }
      if (!is.null(msg$id) && msg$id == perm_id) {
        mock_log("permission ", msg$result$outcome$outcome)
        break
      }
    }
  } else {
    send(working)
    cancelled <- FALSE
  }
  while (!cancelled) {
    msg <- read_msg(con)
    if (is.null(msg)) return()
    if (identical(msg$method, "session/cancel")) {
      mock_log("cancel ", msg$params$sessionId)
      break
    }
  }
  if (identical(mode, "cancel_permission")) {
    permission_id_counter <<- permission_id_counter + 1L
    perm_id <- permission_id_counter
    send(list(jsonrpc = "2.0", id = perm_id,
              method = "session/request_permission",
              params = list(sessionId = session_id,
                            options = list(list(optionId = "allow-once", kind = "allow_once"),
                                           list(optionId = "reject-once", kind = "reject_once")),
                            toolCall = list(title = "edit late.R", kind = "edit"))))
    repeat {
      msg <- read_msg(con)
      if (is.null(msg)) return()
      if (!is.null(msg$id) && msg$id == perm_id) {
        mock_log("permission ", msg$result$outcome$outcome)
        break
      }
    }
  }
  if (identical(mode, "cancel_slow")) Sys.sleep(6)
  send_notification("session/update", list(
    sessionId = session_id,
    update = list(sessionUpdate = "agent_message_chunk",
                  content = list(type = "text", text = "LATE"))
  ))
  send_result(id, list(stopReason = "cancelled"))
}

respond_error <- function(id) {
  send_error(id, -32000, "Mock error: something went wrong")
}

respond_multi_turn <- function(id) {
  prompt_count <<- prompt_count + 1L
  text <- paste0("Turn ", prompt_count, " response.")
  send_notification("session/update", list(
    sessionId = session_id,
    update = list(
      sessionUpdate = "agent_message_chunk",
      content = list(type = "text", text = text)
    )
  ))
  send_result(id, list(stopReason = "end_turn"))
}

# -- Main handler --------------------------------------------------------------

handle <- function(msg, con) {
  method <- msg$method
  id <- msg$id

  # initialize
  if (identical(method, "initialize")) {
    send_result(id, list(
      protocolVersion = 1,
      agentCapabilities = structure(list(), names = character()),
      agentInfo = list(name = "MockCopilot", version = "0.0.1")
    ))
    return()
  }

  # initialized notification (no response)
  if (identical(method, "initialized")) return()

  # session/new
  if (identical(method, "session/new")) {
    # Each session gets its own id, as with the real CLI: mock-session-001
    # for the first, then -002 and so on.
    sessions_created <<- sessions_created + 1L
    session_id <<- sprintf("mock-session-%03d", sessions_created)
    # accept_any_model: the session runs on whatever --model asked for, even
    # though only "mock-model" is listed (an unlisted preview id).
    current <- "mock-model"
    if (identical(scenario, "accept_any_model")) {
      i <- match("--model", all_args)
      if (!is.na(i) && i < length(all_args)) current <- all_args[i + 1L]
    }
    send_result(id, list(
      sessionId = session_id,
      models = list(
        currentModelId = current,
        availableModels = list(
          list(modelId = "mock-model", name = "Mock Model",
               description = "For testing",
               `_meta` = list(copilotUsage = 0))
        )
      ),
      modes = structure(list(), names = character())
    ))
    return()
  }

  # session/prompt
  if (identical(method, "session/prompt")) {
    prompt_text <- tryCatch(
      msg$params$prompt[[1]]$text,
      error = function(e) ""
    )

    if (scenario %in% c("cancel", "cancel_permission", "cancel_slow", "cancel_burst")) {
      cancel_prompts <<- cancel_prompts + 1L
      if (cancel_prompts == 1L && !already_cancelled()) respond_cancellable(id, con, scenario)
      else respond_basic(id)
    }
    else if (scenario == "basic")      respond_basic(id)
    else if (scenario == "echo")  respond_echo(id, prompt_text)
    else if (scenario == "tool_call") respond_tool_call(id)
    else if (scenario == "thoughts")  respond_thoughts(id)
    else if (scenario == "permission") respond_permission(id, con)
    else if (scenario == "error")  respond_error(id)
    else if (scenario == "multi_turn") respond_multi_turn(id)
    else respond_basic(id)
    return()
  }

  # session/set_model
  if (identical(method, "session/set_model")) {
    send_result(id, structure(list(), names = character()))
    return()
  }

  # session/set_mode
  if (identical(method, "session/set_mode")) {
    send_result(id, structure(list(), names = character()))
    return()
  }

  # Unknown method
  if (!is.null(id)) {
    send_error(id, -32601, paste0("Method not found: ", method))
  }
}

# -- Main loop -----------------------------------------------------------------

con <- file("stdin", open = "r")
while (TRUE) {
  line <- readLines(con, n = 1, warn = FALSE)
  if (length(line) == 0) break
  line <- trimws(line)
  if (!nzchar(line)) next
  msg <- tryCatch(fromJSON(line, simplifyVector = FALSE),
                  error = function(e) NULL)
  if (!is.null(msg)) handle(msg, con)
}
