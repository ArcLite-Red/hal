# Tests for HalClient and HalChat via mock Copilot CLI
#
# These tests exercise the full NDJSON transport layer offline.
# The mock CLI (inst/mock-cli/mock_copilot.R) handles different scenarios.

# =============================================================================
# Tier 1: Core transport (HalClient)
# =============================================================================

test_that("handshake completes with mock CLI", {
  client <- mock_client("basic")
  withr::defer(client$stop())

  result <- client$handshake()

  expect_true(client$is_alive())
  expect_equal(result$agentInfo$name, "MockCopilot")
  expect_equal(result$agentInfo$version, "0.0.1")
  expect_equal(result$protocolVersion, 1)
})

test_that("new_session returns session ID and models", {
  client <- mock_client("basic")
  withr::defer(client$stop())

  result <- client$new_session()

  expect_equal(client$get_session_id(), "mock-session-001")
  expect_equal(result$models$currentModelId, "mock-model")
  expect_true(length(result$models$availableModels) >= 1)
})

test_that("single prompt returns hal_response", {
  client <- mock_client("basic")
  withr::defer(client$stop())

  resp <- client$prompt("Hello")

  expect_s3_class(resp, "hal_response")
  expect_equal(resp$text, "Hello from MockCopilot.")
  expect_equal(resp$stop_reason, "end_turn")
  expect_true(length(resp$events) > 0)
})

test_that("echo scenario returns prompt text", {
  client <- mock_client("echo")
  withr::defer(client$stop())

  resp <- client$prompt("Test echo 123")

  expect_s3_class(resp, "hal_response")
  expect_equal(resp$text, "Test echo 123")
})

test_that("multi-turn prompts work sequentially", {
  client <- mock_client("multi_turn")
  withr::defer(client$stop())

  resp1 <- client$prompt("First")
  resp2 <- client$prompt("Second")

  expect_equal(resp1$text, "Turn 1 response.")
  expect_equal(resp2$text, "Turn 2 response.")
})

test_that("stop kills process and cleans up", {
  client <- mock_client("basic")
  client$start()

  expect_true(client$is_alive())
  client$stop()
  expect_false(client$is_alive())
})

# =============================================================================
# Tier 2: HalChat integration
# =============================================================================

test_that("HalChat$chat returns text", {
  chat <- mock_chat("basic")
  withr::defer(chat$get_client()$stop())

  result <- chat$chat("Hello")

  expect_type(result, "character")
  expect_equal(result, "Hello from MockCopilot.")
})

test_that("HalChat tracks turns", {
  chat <- mock_chat("basic")
  withr::defer(chat$get_client()$stop())

  chat$chat("First question")

  turns <- chat$get_turns()
  expect_length(turns, 2)  # user + assistant
  expect_equal(turns[[1]]$role, "user")
  expect_equal(turns[[2]]$role, "assistant")
})

test_that("HalChat system prompt is prepended on first turn", {
  client <- mock_client("echo")
  chat <- HalChat$new(client = client, system_prompt = "You are helpful.",
                      echo = "none", quiet = TRUE)
  withr::defer(client$stop())

  result <- chat$chat("Hello")

  # Echo scenario returns whatever was sent — should include system prompt
  expect_match(result, "You are helpful")
  expect_match(result, "Hello")
})

test_that("HalChat multi-turn with turn counting", {
  chat <- mock_chat("multi_turn")
  withr::defer(chat$get_client()$stop())

  chat$chat("A")
  chat$chat("B")
  chat$chat("C")

  turns <- chat$get_turns()
  expect_length(turns, 6)  # 3 user + 3 assistant

  last <- chat$last_turn()
  expect_equal(last$role, "assistant")
})

test_that("HalChat$last_response returns hal_response", {
  chat <- mock_chat("basic")
  withr::defer(chat$get_client()$stop())

  chat$chat("Hello")

  resp <- chat$last_response()
  expect_s3_class(resp, "hal_response")
  expect_equal(resp$stop_reason, "end_turn")
})

# =============================================================================
# Tier 3: Event handling
# =============================================================================

test_that("tool_call events are captured on response", {
  client <- mock_client("tool_call")
  withr::defer(client$stop())

  resp <- client$prompt("Read the README")

  expect_equal(resp$text, "Let me check. Done.")
  expect_length(resp$tool_calls, 1)

  tc <- resp$tool_calls[[1]]
  expect_s3_class(tc, "hal_tool_call")
  expect_equal(tc$tool_call_id, "tc-001")
  expect_equal(tc$title, "view README.md")
  expect_equal(tc$kind, "read")
  expect_equal(tc$status, "completed")
})

test_that("thought chunks are captured on response", {
  client <- mock_client("thoughts")
  withr::defer(client$stop())

  resp <- client$prompt("Think about this")

  expect_equal(resp$text, "Here is my answer.")
  expect_length(resp$thoughts, 2)
  expect_equal(resp$thoughts[1], "Let me think...")
  expect_equal(resp$thoughts[2], " Okay, I know.")
})

test_that("permission request auto-allow works", {
  client <- mock_client("permission", permission_policy = "auto-allow")
  withr::defer(client$stop())

  resp <- client$prompt("Edit a file")

  expect_s3_class(resp, "hal_response")
  expect_equal(resp$text, "Permission handled.")
})

test_that("permission request auto-deny works", {
  client <- mock_client("permission", permission_policy = "auto-deny")
  withr::defer(client$stop())

  resp <- client$prompt("Edit a file")

  expect_s3_class(resp, "hal_response")
  expect_equal(resp$text, "Permission handled.")
})

test_that("function permission_policy is invoked with the request params", {
  captured <- NULL
  policy <- function(params) {
    captured <<- params
    "allow-once"
  }
  client <- mock_client("permission", permission_policy = policy)
  withr::defer(client$stop())

  resp <- client$prompt("Edit a file")

  expect_s3_class(resp, "hal_response")
  expect_equal(resp$text, "Permission handled.")
  expect_false(is.null(captured))
  expect_equal(captured$toolCall$title, "edit test.R")
  expect_equal(captured$toolCall$kind, "write")
  expect_true(length(captured$options) >= 1L)
  option_ids <- vapply(captured$options, `[[`, character(1), "optionId")
  expect_true("allow-once" %in% option_ids)
  expect_true("reject-once" %in% option_ids)
})

# =============================================================================
# Tier 4: Session management and edge cases
# =============================================================================

test_that("switch_model sends request and succeeds", {
  client <- mock_client("basic")
  withr::defer(client$stop())

  # Establish session first
  client$new_session()

  # Should not error
  expect_no_error(client$switch_model("gpt-4.1"))
})

test_that("set_mode sends request and succeeds", {
  client <- mock_client("basic")
  withr::defer(client$stop())

  client$new_session()
  expect_no_error(client$set_mode("plan"))
})

test_that("error scenario raises R error", {
  client <- mock_client("error")
  withr::defer(client$stop())

  expect_error(client$prompt("trigger error"), "Mock error")
})

test_that("on_text callback fires for each chunk", {
  chunks <- character()
  client <- mock_client("basic", on_text = function(chunk) {
    chunks <<- c(chunks, chunk)
  })
  withr::defer(client$stop())

  client$prompt("Hello")

  expect_length(chunks, 2)
  expect_equal(chunks[1], "Hello from ")
  expect_equal(chunks[2], "MockCopilot.")
})

test_that("on_tool_call callback fires for tool events", {
  calls <- list()
  client <- mock_client("tool_call", on_tool_call = function(tc) {
    calls <<- c(calls, list(tc))
  })
  withr::defer(client$stop())

  client$prompt("Read it")

  # Should fire twice: once for tool_call (pending), once for tool_call_update (completed)
  expect_length(calls, 2)
  expect_equal(calls[[1]]$status, "pending")
  expect_equal(calls[[2]]$status, "completed")
})

test_that("on_thought callback fires for thought chunks", {
  thoughts <- character()
  client <- mock_client("thoughts", on_thought = function(chunk) {
    thoughts <<- c(thoughts, chunk)
  })
  withr::defer(client$stop())

  client$prompt("Think")

  expect_length(thoughts, 2)
  expect_equal(thoughts[1], "Let me think...")
})

test_that("HalChat switch_model delegates to client", {
  chat <- mock_chat("basic")
  withr::defer(chat$get_client()$stop())

  chat$chat("Hello")
  expect_no_error(chat$switch_model("gpt-4.1"))
})

test_that("time spent answering a permission prompt does not use up the timeout", {
  # Regression: the receive-loop deadline kept running while an "ask" prompt
  # waited for the user, so a slow approval ended in a timeout error.
  slow_policy <- function(params) {
    Sys.sleep(3)
    "allow-once"
  }
  client <- mock_client("permission", permission_policy = slow_policy)
  withr::defer(client$stop())
  client$new_session()
  resp <- client$prompt("Edit a file", timeout = 2)
  expect_equal(resp$text, "Permission handled.")
})

# =============================================================================
# Cancelling a turn sends ACP session/cancel and drains it (#14)
# =============================================================================

# A client whose on_text callback runs `act` when the turn's first chunk
# arrives; returns the client, its log path, and the first prompt's result.
# `timeout` is the drain limit before hal restarts the CLI.
cancel_run <- function(scenario, act, timeout = 5, setup = function(priv) NULL) {
  log <- withr::local_tempfile(.local_envir = parent.frame())
  withr::local_envvar(HAL_MOCK_LOG = log, .local_envir = parent.frame())
  client <- NULL
  client <- mock_client(scenario, on_text = function(chunk) {
    if (identical(chunk, "Working")) act(client)
  })
  withr::defer(client$stop(), envir = parent.frame())
  priv <- client$.__enclos_env__$private
  priv$cancel_timeout <- timeout
  setup(priv)
  res <- suppressMessages(client$prompt("start", timeout = 20))
  list(client = client, priv = priv, log = log, res = res)
}

expect_clean_next_turn <- function(client) {
  nxt <- suppressMessages(client$prompt("again", timeout = 20))
  expect_identical(nxt$text, "Hello from MockCopilot.")
}

test_that("cancel() sends session/cancel and the next prompt is clean", {
  run <- cancel_run("cancel", function(client) client$cancel())
  expect_identical(run$res$text, "Working")
  expect_identical(run$res$stop_reason, "interrupted")
  expect_identical(readLines(run$log), "cancel mock-session-001")
  expect_identical(run$priv$generation, 0L)   # no restart
  expect_clean_next_turn(run$client)
})

test_that("Ctrl+C sends session/cancel and the next prompt is clean", {
  # The interrupt fires inside the text callback, before that chunk reaches
  # the partial response, so only the stop reason is checked here.
  run <- cancel_run("cancel", function(client) rlang::interrupt())
  expect_identical(run$res$stop_reason, "interrupted")
  expect_identical(readLines(run$log), "cancel mock-session-001")
  expect_identical(run$priv$generation, 0L)
  expect_clean_next_turn(run$client)
})

test_that("permission requests during the drain are answered as cancelled", {
  run <- cancel_run("cancel_permission", function(client) client$cancel())
  expect_identical(readLines(run$log),
                   c("cancel mock-session-001", "permission cancelled"))
  expect_clean_next_turn(run$client)
})

test_that("messages read with the interrupted one are not lost", {
  # The text and a permission request arrive in one read; Ctrl+C lands on
  # the text, and the drain must still answer the queued request.
  run <- cancel_run("cancel_burst", function(client) rlang::interrupt())
  expect_identical(readLines(run$log),
                   c("cancel mock-session-001", "permission cancelled"))
  expect_identical(run$priv$generation, 0L)
  expect_clean_next_turn(run$client)
})

test_that("a turn the CLI does not stop in time restarts the CLI", {
  expect_warning(
    run <- cancel_run("cancel_slow", function(client) client$cancel(), timeout = 1),
    "restarted"
  )
  expect_identical(run$res$stop_reason, "interrupted")
  expect_identical(run$priv$generation, 1L)
  expect_null(run$client$get_session_id())
  # A fresh CLI answers the next prompt; nothing from the old turn leaks.
  expect_clean_next_turn(run$client)
})

test_that("a second Ctrl+C during the drain restarts the CLI at once", {
  setup <- function(priv) {
    # Stand-in for the user pressing Ctrl+C (once) while hal waits.
    pressed <- FALSE
    unlockBinding("process_ipc", priv)
    priv$process_ipc <- function(refuse = FALSE) {
      if (refuse && !pressed) {
        pressed <<- TRUE
        rlang::interrupt()
      }
      0L  # like the real one: number of requests answered
    }
  }
  started <- Sys.time()
  expect_warning(
    run <- cancel_run("cancel_slow", function(client) client$cancel(),
                      timeout = 30, setup = setup),
    "restarted"
  )
  expect_lt(as.numeric(Sys.time() - started, units = "secs"), 15)
  expect_identical(run$res$stop_reason, "interrupted")
  expect_identical(run$priv$generation, 1L)
})

test_that("hal_ask's saved session is dropped after a restart", {
  local_mocked_bindings(
    find_hal_cli = function(...) list(command = "fake", prefix_args = character())
  )
  client <- HalClient$new(quiet = TRUE)
  priv <- client$.__enclos_env__$private
  saved <- structure("old-session", generation = 0L)

  client$restore_session(saved)
  expect_identical(client$get_session_id(), "old-session")

  priv$generation <- 1L
  client$restore_session(saved)
  expect_null(client$get_session_id())
})

test_that("draining refuses IPC requests instead of running them", {
  local_mocked_bindings(
    find_hal_cli = function(...) list(command = "fake", prefix_args = character())
  )
  ipc_dir <- withr::local_tempdir()
  ran <- FALSE
  client <- HalClient$new(quiet = TRUE)
  client$set_ipc(ipc_dir, eval_fn = function(code) {
    ran <<- TRUE
    list(result = "ran", error = NULL)
  })
  writeLines(as.character(jsonlite::toJSON(
    list(id = "e1", kind = "eval", code = "file.remove('x')"), auto_unbox = TRUE
  )), file.path(ipc_dir, "request-e1.json"))

  client$.__enclos_env__$private$process_ipc(refuse = TRUE)

  expect_false(ran)
  resp <- jsonlite::fromJSON(readLines(file.path(ipc_dir, "response-e1.json")))
  expect_null(resp$result)
  expect_match(resp$error, "cancelled")
})

test_that("an eval_r interrupted by Ctrl+C still gets an answer", {
  # Otherwise the MCP subprocess waits out its own timeout and the turn
  # cannot end.
  local_mocked_bindings(
    find_hal_cli = function(...) list(command = "fake", prefix_args = character())
  )
  ipc_dir <- withr::local_tempdir()
  client <- HalClient$new(quiet = TRUE)
  client$set_ipc(ipc_dir, eval_fn = function(code) rlang::interrupt())
  writeLines(as.character(jsonlite::toJSON(
    list(id = "e2", kind = "eval", code = "Sys.sleep(60)"), auto_unbox = TRUE
  )), file.path(ipc_dir, "request-e2.json"))

  interrupted <- FALSE
  tryCatch(client$.__enclos_env__$private$process_ipc(),
           interrupt = function(cnd) interrupted <<- TRUE)

  expect_true(interrupted)
  resp <- jsonlite::fromJSON(readLines(file.path(ipc_dir, "response-e2.json")))
  expect_match(resp$error, "Interrupted")
})

test_that("cancel() stops the rest of the batch from running", {
  # The text and a permission request arrive in one read; cancel() from the
  # text callback must keep the request from being approved by policy.
  run <- cancel_run("cancel_burst", function(client) client$cancel())
  expect_identical(readLines(run$log),
                   c("cancel mock-session-001", "permission cancelled"))
  expect_identical(run$priv$generation, 0L)
})

test_that("messages left from a failed prompt do not reach the next one", {
  client <- mock_client("basic")
  withr::defer(client$stop())
  client$prompt("first", timeout = 20)
  priv <- client$.__enclos_env__$private
  priv$pending <- list(list(
    jsonrpc = "2.0", method = "session/update",
    params = list(update = list(sessionUpdate = "agent_message_chunk",
                                content = list(type = "text", text = "STALE")))
  ))
  expect_identical(client$prompt("second", timeout = 20)$text,
                   "Hello from MockCopilot.")
})

test_that("a restart kills the process tree and refuses leftover IPC requests", {
  local_mocked_bindings(
    find_hal_cli = function(...) list(command = "fake", prefix_args = character())
  )
  ipc_dir <- withr::local_tempdir()
  ran <- FALSE
  client <- HalClient$new(quiet = TRUE)
  client$set_ipc(ipc_dir, eval_fn = function(code) {
    ran <<- TRUE
    list(result = "ran", error = NULL)
  })
  writeLines(as.character(jsonlite::toJSON(
    list(id = "late", kind = "eval", code = "1"), auto_unbox = TRUE
  )), file.path(ipc_dir, "request-late.json"))

  priv <- client$.__enclos_env__$private
  killed <- character()
  priv$process <- list(is_alive = function() TRUE,
                       kill = function() killed <<- c(killed, "kill"),
                       kill_tree = function() killed <<- c(killed, "kill_tree"))
  priv$session_id <- "s1"
  priv$started <- TRUE

  expect_warning(priv$restart_process(), "restarted")
  expect_identical(killed, "kill_tree")
  expect_false(ran)
  resp <- jsonlite::fromJSON(readLines(file.path(ipc_dir, "response-late.json")))
  expect_match(resp$error, "cancelled")
})

test_that("an interrupt during the restart still leaves a fresh client", {
  local_mocked_bindings(
    find_hal_cli = function(...) list(command = "fake", prefix_args = character())
  )
  client <- HalClient$new(quiet = TRUE)
  priv <- client$.__enclos_env__$private
  priv$process <- list(is_alive = function() TRUE,
                       kill_tree = function() rlang::interrupt())
  priv$session_id <- "s1"
  priv$started <- TRUE
  priv$initialized <- TRUE

  tryCatch(priv$restart_process(), interrupt = function(cnd) NULL)

  expect_null(priv$session_id)
  expect_false(priv$started)
  expect_false(priv$initialized)
  expect_identical(priv$generation, 1L)
})

test_that("no IPC request runs normally once cancel() is called", {
  calls <- list()
  setup <- function(priv) {
    original <- priv$process_ipc
    unlockBinding("process_ipc", priv)
    priv$process_ipc <- function(refuse = FALSE) {
      calls[[length(calls) + 1L]] <<- c(cancelled = priv$cancelled, refuse = refuse)
      original(refuse = refuse)
    }
  }
  run <- cancel_run("cancel", function(client) client$cancel(), setup = setup)
  after_cancel <- Filter(function(x) x[["cancelled"]], calls)
  expect_true(length(after_cancel) > 0)
  expect_true(all(vapply(after_cancel, function(x) x[["refuse"]], logical(1))))
})

test_that("stop() kills the whole process tree", {
  local_mocked_bindings(
    find_hal_cli = function(...) list(command = "fake", prefix_args = character())
  )
  client <- HalClient$new(quiet = TRUE)
  priv <- client$.__enclos_env__$private
  killed <- character()
  priv$process <- list(is_alive = function() TRUE,
                       kill = function() killed <<- c(killed, "kill"),
                       kill_tree = function() killed <<- c(killed, "kill_tree"))
  priv$started <- TRUE
  client$stop()
  expect_identical(killed, "kill_tree")
})

# =============================================================================
# A prompt that fails while the turn is open cancels it too (#29)
# =============================================================================

# A mock client logging to its own file; the turn waits for session/cancel.
failing_run <- function(scenario = "cancel", on_text = NULL) {
  log <- withr::local_tempfile(.local_envir = parent.frame())
  withr::local_envvar(HAL_MOCK_LOG = log, .local_envir = parent.frame())
  client <- mock_client(scenario, on_text = on_text)
  withr::defer(client$stop(), envir = parent.frame())
  list(client = client, log = log, priv = client$.__enclos_env__$private)
}

test_that("a prompt timeout cancels the turn before the error reaches the caller", {
  run <- failing_run()
  expect_error(suppressMessages(run$client$prompt("start", timeout = 1)),
               "timed out")
  expect_identical(readLines(run$log), "cancel mock-session-001")
  expect_identical(run$priv$generation, 0L)   # drained, no restart
  expect_clean_next_turn(run$client)
})

test_that("an error in a callback cancels the turn and is re-thrown as is", {
  run <- failing_run(on_text = function(chunk) {
    if (identical(chunk, "Working")) {
      rlang::abort("callback broke", class = "my_callback_error")
    }
  })
  expect_error(suppressMessages(run$client$prompt("start", timeout = 20)),
               class = "my_callback_error")
  expect_identical(readLines(run$log), "cancel mock-session-001")
  expect_clean_next_turn(run$client)
})

test_that("an ACP error response closes the turn: no cancel, no wait", {
  run <- failing_run("error")
  started <- Sys.time()
  expect_error(run$client$prompt("start", timeout = 20), class = "hal_acp_error")
  # A cancel here would wait out the drain and restart the CLI.
  expect_lt(as.numeric(Sys.time() - started, units = "secs"), 4)
  expect_identical(run$priv$generation, 0L)
})

test_that("a permission request still gets an answer when an error escapes", {
  # Otherwise the CLI keeps waiting on it, and the cancel that follows the
  # error cannot finish the turn (it would time out and restart the CLI).
  local_mocked_bindings(
    find_hal_cli = function(...) list(command = "fake", prefix_args = character()),
    .hal_ask_permission = function(...) stop("prompt broke")
  )
  client <- HalClient$new(quiet = TRUE, permission_policy = "ask")
  priv <- client$.__enclos_env__$private
  sent <- character()
  unlockBinding("send_ndjson", priv)
  priv$send_ndjson <- function(msg) sent <<- c(sent, as.character(msg))

  req <- list(id = 77L, method = "session/request_permission",
              params = list(options = list(list(optionId = "allow-once", kind = "allow_once")),
                            toolCall = list(title = "edit x.R")))
  expect_error(priv$handle_permission_request(req), "prompt broke")
  expect_length(sent, 1L)
  answer <- jsonlite::fromJSON(sent, simplifyVector = FALSE)
  expect_identical(answer$id, 77L)
  expect_identical(answer$result$outcome$outcome, "cancelled")
})

test_that("after an error, a turn that will not stop warns instead of restarting", {
  # Option B (#29): an error or timeout is not a deliberate stop, so the CLI
  # and its conversation are kept; only Ctrl+C restarts.
  run <- failing_run("cancel_slow")
  run$priv$cancel_timeout <- 1
  sid <- NULL
  expect_warning(
    expect_error(suppressMessages({
      run$client$new_session()
      sid <- run$client$get_session_id()
      run$client$prompt("start", timeout = 1)
    }), "timed out"),
    class = "hal_cancel_warning"
  )
  expect_identical(run$priv$generation, 0L)
  expect_identical(run$client$get_session_id(), sid)
})

test_that("time spent running eval_r does not count toward the prompt timeout", {
  run <- failing_run()
  ipc_dir <- withr::local_tempdir()
  ran <- character()
  run$client$set_ipc(ipc_dir, eval_fn = function(code) {
    ran <<- c(ran, code)
    if (identical(code, "first")) {
      Sys.sleep(1.5)   # longer than the 1 s timeout below
      # The model asks again; this only runs if the deadline was restarted.
      writeLines(as.character(jsonlite::toJSON(
        list(id = "e2", kind = "eval", code = "second"), auto_unbox = TRUE
      )), file.path(ipc_dir, "request-e2.json"))
    }
    list(result = "ok", error = NULL)
  })
  writeLines(as.character(jsonlite::toJSON(
    list(id = "e1", kind = "eval", code = "first"), auto_unbox = TRUE
  )), file.path(ipc_dir, "request-e1.json"))

  expect_error(suppressMessages(run$client$prompt("start", timeout = 1)),
               "timed out")
  expect_identical(ran, c("first", "second"))
})

test_that("after an error, a second Ctrl+C during the wait still restarts the CLI", {
  run <- failing_run("cancel_slow")
  run$priv$cancel_timeout <- 30
  pressed <- FALSE
  unlockBinding("process_ipc", run$priv)
  run$priv$process_ipc <- function(refuse = FALSE) {
    if (refuse && !pressed) {   # stand-in for the user pressing Ctrl+C
      pressed <<- TRUE
      rlang::interrupt()
    }
    0L
  }
  expect_warning(
    expect_error(suppressMessages(run$client$prompt("start", timeout = 1)),
                 "timed out"),
    "restarted"
  )
  expect_identical(run$priv$generation, 1L)
})

# =============================================================================
# A model Copilot does not offer is reported, not silently swapped
# =============================================================================

# The warning is once per R session per model id; start each test clean.
local_model_warnings_unshown <- function(env = parent.frame()) {
  warned <- hal:::.hal_model_warned
  rm(list = ls(warned), envir = warned)
  withr::defer(rm(list = ls(warned), envir = warned), envir = env)
}

test_that("asking for a model Copilot does not list warns once, naming the one in use", {
  local_model_warnings_unshown()
  client <- mock_client("basic", model = "claude-sonnet-4.6")
  withr::defer(client$stop())
  w <- expect_warning(client$new_session(), class = "hal_model_warning")
  expect_match(conditionMessage(w), "claude-sonnet-4.6", fixed = TRUE)
  expect_match(conditionMessage(w), "mock-model", fixed = TRUE)
  expect_no_warning(client$new_session())

  # A new client (hal_do() workers, hal_models()) does not warn again.
  other <- mock_client("basic", model = "claude-sonnet-4.6")
  withr::defer(other$stop())
  expect_no_warning(other$new_session())
})

test_that("a model Copilot lists, or no model at all, does not warn", {
  local_model_warnings_unshown()
  client <- mock_client("basic", model = "mock-model")
  withr::defer(client$stop())
  expect_no_warning(client$new_session())

  withr::local_options(hal.default_model = NULL)
  withr::local_envvar(HAL_MODEL_COPILOT = NA, COPILOT_MODEL = NA)
  other <- mock_client("basic")
  withr::defer(other$stop())
  expect_no_warning(other$new_session())
})

test_that("an unlisted model the session runs on anyway does not warn", {
  local_model_warnings_unshown()
  client <- mock_client("accept_any_model", model = "preview-model")
  withr::defer(client$stop())
  res <- expect_no_warning(client$new_session())
  expect_identical(res$models$currentModelId, "preview-model")
})

test_that("an empty model id does not break session start", {
  # Regression: the once-per-session record cannot take an empty name.
  local_model_warnings_unshown()
  client <- mock_client("basic", model = "")
  withr::defer(client$stop())
  expect_no_error(client$new_session())
})

test_that("the warning points to hal_status() for where the model is set", {
  local_model_warnings_unshown()
  client <- mock_client("basic", model = "claude-sonnet-4.6")
  withr::defer(client$stop())
  w <- expect_warning(client$new_session(), class = "hal_model_warning")
  expect_match(conditionMessage(w), "hal_status()", fixed = TRUE)
  expect_match(conditionMessage(w), "HAL_MODEL_COPILOT", fixed = TRUE)
})

# =============================================================================
# The model a session actually runs on (#37)
# =============================================================================

test_that("get_model() reports the session's model, not just the requested one", {
  local_model_warnings_unshown()
  client <- mock_client("basic", model = "claude-sonnet-4.6")
  withr::defer(client$stop())
  expect_identical(client$get_model(), "claude-sonnet-4.6")   # no session yet
  suppressWarnings(client$new_session())
  expect_identical(client$get_model(), "mock-model")          # Copilot's fallback
})

test_that("get_model() follows switch_model() and each session across a swap", {
  local_model_warnings_unshown()
  client <- mock_client("basic", model = "mock-model")
  withr::defer(client$stop())
  client$new_session()
  suppressMessages(client$switch_model("gpt-4.1"))
  expect_identical(client$get_model(), "gpt-4.1")

  # hal_ask() swaps to a throwaway session (on the CLI's model) and back.
  saved <- client$swap_session()
  expect_identical(client$get_model(), "mock-model")
  client$restore_session(saved)
  expect_identical(client$get_model(), "gpt-4.1")
})

test_that("restoring a session forgets the throwaway session's model", {
  # Otherwise a hal_ask() per row grows the map without bound.
  local_model_warnings_unshown()
  client <- mock_client("basic", model = "mock-model")
  withr::defer(client$stop())
  client$new_session()
  for (i in 1:3) {
    saved <- client$swap_session()
    client$restore_session(saved)
  }
  expect_length(client$.__enclos_env__$private$session_models, 1L)
})
