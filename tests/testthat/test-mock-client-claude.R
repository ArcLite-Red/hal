# Mock CLI tests for the Claude backend.
#
# Exercises HalClientClaude end-to-end against inst/mock-cli/mock_claude.R,
# which emits the same stream-json NDJSON shape as the real `claude -p`
# subprocess. No network, no login, no cost.

test_that("mock_claude_client construction + handshake works", {
  client <- mock_claude_client("basic")
  expect_s3_class(client, "HalClientClaude")
  expect_silent(client$start())
  expect_silent(client$handshake())
})

test_that("basic scenario returns text response + end_turn", {
  client <- mock_claude_client("basic")
  resp <- client$prompt("hello")
  expect_s3_class(resp, "hal_response")
  expect_match(resp$text, "MockClaude", fixed = TRUE)
  expect_identical(resp$stop_reason, "end_turn")
})

test_that("echo scenario round-trips prompt text", {
  client <- mock_claude_client("echo")
  resp <- client$prompt("ping-pong")
  expect_identical(resp$text, "ping-pong")
})

test_that("thinking scenario captures thinking_delta chunks", {
  thoughts <- character()
  client <- mock_claude_client(
    "thinking",
    on_thought = function(chunk) thoughts <<- c(thoughts, chunk)
  )
  resp <- client$prompt("ponder")
  expect_true(length(resp$thoughts) >= 1L)
  expect_true(length(thoughts) >= 1L)
  expect_match(paste(resp$thoughts, collapse = ""), "think", ignore.case = TRUE)
  expect_match(resp$text, "Done thinking", fixed = TRUE)
})

test_that("tool_use scenario records tool_call on response", {
  calls <- list()
  client <- mock_claude_client(
    "tool_use",
    on_tool_call = function(tc) calls[[length(calls) + 1L]] <<- tc
  )
  resp <- client$prompt("use a tool")
  expect_true(length(resp$tool_calls) >= 1L)
  expect_true(length(calls) >= 1L)
  expect_identical(calls[[1]]$title, "view_file")
})

test_that("multi_turn scenario preserves session via --resume", {
  client <- mock_claude_client("multi_turn")
  r1 <- client$prompt("turn one")
  r2 <- client$prompt("turn two")
  r3 <- client$prompt("turn three")
  expect_match(r1$text, "Turn 1", fixed = TRUE)
  expect_match(r2$text, "Turn 2", fixed = TRUE)
  expect_match(r3$text, "Turn 3", fixed = TRUE)
  # session uuid must be stable across turns
  expect_true(!is.null(client$get_session_id()))
})

test_that("error scenario surfaces as cli_abort", {
  client <- mock_claude_client("error")
  expect_error(client$prompt("boom"))
})

test_that("streaming on_text callback fires chunk-by-chunk", {
  chunks <- character()
  client <- mock_claude_client(
    "basic",
    on_text = function(chunk) chunks <<- c(chunks, chunk)
  )
  resp <- client$prompt("stream me")
  expect_true(length(chunks) >= 2L)  # basic emits two chunks
  expect_identical(paste(chunks, collapse = ""), resp$text)
})

test_that("HalChat wraps the Claude mock client", {
  chat <- mock_claude_chat("echo")
  reply <- chat$chat("round trip")
  expect_identical(reply, "round trip")
  turns <- chat$get_turns()
  expect_true(length(turns) >= 2L)  # user + assistant
})

test_that("backend factory routes to HalClientClaude under hal.backend='claude'", {
  withr::with_options(list(hal.backend = "claude"), {
    b <- hal:::.hal_backend()
    expect_identical(b, "claude")
    # Factory respects backend
    m <- hal:::.hal_default_model("claude")
    expect_identical(m, "sonnet")  # alias -> latest Sonnet
  })
})

test_that("tool_roundtrip scenario threads status back to matching tool_call", {
  client <- mock_claude_client("tool_roundtrip")
  resp <- client$prompt("run tools")
  expect_length(resp$tool_calls, 2L)

  ok <- Filter(function(tc) identical(tc$tool_call_id, "tool_rt_ok"), resp$tool_calls)
  err <- Filter(function(tc) identical(tc$tool_call_id, "tool_rt_err"), resp$tool_calls)
  expect_length(ok, 1L)
  expect_length(err, 1L)
  expect_identical(ok[[1]]$status, "completed")
  expect_identical(err[[1]]$status, "failed")
  expect_identical(ok[[1]]$result, "file contents here")
  expect_identical(err[[1]]$result, "file not found")
})

test_that("rate_limit_event is captured and surfaced via hal_quota()", {
  client <- mock_claude_client("rate_limit")
  resp <- client$prompt("ping")
  expect_identical(resp$text, "OK.")

  rl <- client$get_rate_limit()
  expect_false(is.null(rl))
  expect_identical(rl$rateLimitType, "five_hour")
  expect_identical(rl$status, "allowed")
  expect_identical(as.integer(rl$resetsAt), 1800000000L)
})

test_that("hal_quota() returns NULL on Copilot backend", {
  withr::with_options(list(hal.backend = "copilot"), {
    expect_message(q <- hal_quota(), "only available on the Claude backend")
    expect_null(q)
  })
})

test_that("print.hal_quota runs without error", {
  q <- structure(
    list(
      type = "five_hour",
      status = "allowed",
      resets_at = as.POSIXct(1800000000, origin = "1970-01-01"),
      overage_status = "allowed",
      overage_disabled_reason = NA_character_,
      backend = "claude"
    ),
    class = c("hal_quota", "list")
  )
  expect_invisible(print(q))
})

test_that("permission_args maps auto-allow to bypassPermissions", {
  client <- mock_claude_client("basic", permission_policy = "auto-allow")
  args <- client$.__enclos_env__$private$permission_args()
  expect_identical(args, c("--permission-mode", "bypassPermissions"))
})

test_that("permission_args maps auto-deny to default", {
  client <- mock_claude_client("basic", permission_policy = "auto-deny")
  args <- client$.__enclos_env__$private$permission_args()
  expect_identical(args, c("--permission-mode", "default"))
})

test_that("permission_args passes through raw mode strings", {
  client <- mock_claude_client("basic", permission_policy = "acceptEdits")
  args <- client$.__enclos_env__$private$permission_args()
  expect_identical(args, c("--permission-mode", "acceptEdits"))
})

test_that("permission_args wires function policies to permission_prompt tool", {
  fn <- function(params) "allow-once"
  client <- mock_claude_client("basic", permission_policy = fn)
  args <- client$.__enclos_env__$private$permission_args()
  expect_identical(args, c(
    "--permission-prompt-tool", "mcp__r-tools__permission_prompt",
    "--permission-mode", "default"
  ))
})

test_that("a mid-stream CLI failure leaves the session resumable", {
  # Regression: the client used to mark the session created only after a
  # *successful* turn, so a timeout or crash mid-stream left it re-sending
  # --session-id with a uuid the CLI had already provisioned -- rejected on
  # every subsequent call until hal_reset().
  client <- mock_claude_client("die_after_init")
  client$new_session()
  sid <- client$get_session_id()

  expect_error(suppressMessages(capture.output(client$prompt("this dies"))))

  expect_true(client$.__enclos_env__$private$session_created)
  expect_identical(client$get_session_id(), sid)
})

test_that("session is marked created once the CLI announces it", {
  client <- mock_claude_client("basic")
  client$new_session()
  expect_false(client$.__enclos_env__$private$session_created)
  client$prompt("hello")
  expect_true(client$.__enclos_env__$private$session_created)
})

test_that("time spent servicing eval_r is credited back to the prompt deadline", {
  # Regression: the deadline only reset on CLI output, but eval_r runs
  # synchronously in the same loop -- so a slow tool call burned the prompt
  # budget and aborted turns that were progressing normally.
  ipc_dir <- file.path(tempdir(), "hal_ipc_deadline_test")
  dir.create(ipc_dir, showWarnings = FALSE, recursive = TRUE)
  on.exit(unlink(ipc_dir, recursive = TRUE), add = TRUE)

  # Two tool calls, each taking ~1.5s of user R code, arriving during the
  # turn (on its first text). Requests already there when a prompt starts
  # belong to a dead turn and are refused.
  queued <- FALSE
  client <- mock_claude_client("quiet_gap", on_text = function(chunk) {
    if (queued) return(invisible())
    queued <<- TRUE
    for (i in 1:2) {
      writeLines(
        as.character(jsonlite::toJSON(
          list(id = paste0("req", i), kind = "eval", code = "1 + 1"),
          auto_unbox = TRUE
        )),
        file.path(ipc_dir, paste0("request-", i, ".json"))
      )
    }
  })
  client$set_ipc(ipc_dir, eval_fn = function(code) {
    Sys.sleep(1.5)
    list(result = "ok", error = NULL)
  })

  # The mock goes quiet for 4s, longer than this 3s timeout. The ~3s spent
  # in eval must be credited back or the turn aborts mid-flight.
  resp <- client$prompt("go", timeout = 3)
  expect_match(resp$text, "done.", fixed = TRUE)
})

test_that("process_ipc reports how many requests it handled", {
  # The prompt loop credits this count back to the response deadline, so it
  # has to be a number even when no IPC directory is wired up.
  client <- mock_claude_client("basic")
  expect_identical(client$.__enclos_env__$private$process_ipc(), 0L)
})

test_that("uuid_v4 does not consume or depend on user RNG state", {
  set.seed(42)
  u1 <- hal:::uuid_v4()
  saved_state <- .Random.seed
  set.seed(42)
  u2 <- hal:::uuid_v4()
  # Two calls with same seed must produce DIFFERENT uuids (seed-independent)
  expect_false(identical(u1, u2))
  # And hal:::uuid_v4() must not clobber the user's RNG stream
  expect_identical(.Random.seed, saved_state)
})

# -- Prompt delivery via stdin (#4) ----------------------------------------------

test_that("prompt is sent on stdin, never as a command-line argument", {
  args_file <- withr::local_tempfile()
  withr::local_envvar(HAL_MOCK_ARGS_FILE = args_file)
  client <- mock_claude_client("echo")
  marker <- "UNIQUE-PROMPT-MARKER-4f2a"
  resp <- client$prompt(marker)
  expect_identical(resp$text, marker)
  args <- readLines(args_file, encoding = "UTF-8")
  expect_false(any(grepl(marker, args, fixed = TRUE)))
  expect_true("-p" %in% args)
})

test_that("prompts beyond the Windows command-line limit round-trip", {
  client <- mock_claude_client("echo")
  big <- paste0("start-", strrep("abcdefghij", 10000), "-end")  # ~100K chars
  resp <- client$prompt(big)
  expect_identical(nchar(resp$text), nchar(big))
  expect_identical(resp$text, big)
})

test_that("non-ASCII prompt text survives the stdin round-trip", {
  client <- mock_claude_client("echo")
  txt <- "café über naïve 日本語 \U0001F600"
  resp <- client$prompt(txt)
  expect_identical(enc2utf8(resp$text), enc2utf8(txt))
})

test_that("the stdin temp file is removed after each prompt", {
  # Windows can hold a file for a moment after the process exits, so there a
  # leftover file is allowed only if it is still pending, and it must go
  # once released. Elsewhere deletion is immediate. (Issue #16.)
  client <- mock_claude_client("echo")
  priv <- client$.__enclos_env__$private
  on_windows <- .Platform$OS.type == "windows"
  before <- list.files(tempdir(), pattern = "^hal_prompt_", full.names = TRUE)
  client$prompt("one")
  if (!on_windows) expect_length(priv$prompt_files, 0L)
  client$prompt("two")
  left <- setdiff(list.files(tempdir(), pattern = "^hal_prompt_", full.names = TRUE),
                  before)
  if (!on_windows) expect_length(left, 0L)
  expect_true(all(normalizePath(left, mustWork = FALSE) %in%
                    normalizePath(priv$prompt_files, mustWork = FALSE)))

  client$stop()
  deadline <- Sys.time() + 5   # however long Windows holds it, within reason
  while (length(priv$prompt_files) && Sys.time() < deadline) {
    Sys.sleep(0.1)
    priv$cleanup_prompt_file(wait_ms = 0)
  }
  expect_length(priv$prompt_files, 0L)
  expect_false(any(file.exists(left)))
})

test_that("only the prompt's own file is retried, and only once", {
  # Retrying every pending file on every cleanup made a file that never
  # frees (held by a timed-out CLI, say) cost about a second per prompt.
  client <- mock_claude_client("echo")
  priv <- client$.__enclos_env__$private
  priv$process <- NULL
  old <- withr::local_tempfile(pattern = "hal_prompt_old_", lines = "old")
  own <- withr::local_tempfile(pattern = "hal_prompt_own_", lines = "own")
  tries <- c(old = 0L, own = 0L)
  frees_after <- c(old = Inf, own = 3L)     # own frees on its third attempt
  local_mocked_bindings(.hal_unlink_files = function(files) {
    keep <- character()
    for (f in files) {
      k <- if (f == old) "old" else "own"
      tries[[k]] <<- tries[[k]] + 1L
      if (tries[[k]] >= frees_after[[k]]) unlink(f) else keep <- c(keep, f)
    }
    keep
  })

  priv$prompt_files <- c(old, own)
  priv$cleanup_prompt_file(retry_file = own, retry_ms = 1)
  expect_identical(tries[["own"]], 3L)       # failed twice, then deleted
  expect_identical(tries[["old"]], 1L)       # one attempt, no waiting
  expect_identical(priv$prompt_files, old)

  # A file that never frees: one try plus five retries, then left pending.
  frees_after[["own"]] <- Inf
  tries[] <- 0L
  priv$prompt_files <- c(old, own)
  priv$cleanup_prompt_file(retry_file = own, retry_ms = 1)
  expect_identical(tries[["own"]], 6L)
  expect_setequal(priv$prompt_files, c(old, own))

  # Later cleanups (next prompt's start, stop()) try each once, no retries.
  tries[] <- 0L
  priv$cleanup_prompt_file()
  expect_identical(unname(tries), c(1L, 1L))
})

test_that("the stdin temp file is removed when a prompt fails", {
  client <- mock_claude_client("error")
  priv <- client$.__enclos_env__$private
  expect_error(client$prompt("boom"))
  expect_length(priv$prompt_files, 0L)
})

test_that("an undeletable prompt file stays pending and is retried later", {
  client <- mock_claude_client("echo")
  priv <- client$.__enclos_env__$private
  # Simulate a file left behind by an earlier prompt whose CLI still held it
  stale <- tempfile("hal_prompt_", fileext = ".txt")
  writeLines("old prompt", stale)
  priv$prompt_files <- stale
  client$prompt("next")
  expect_false(file.exists(stale))
  expect_length(priv$prompt_files, 0L)
})

test_that("a failure while preparing the prompt leaves nothing pending", {
  client <- mock_claude_client("echo")
  priv <- client$.__enclos_env__$private
  before <- list.files(tempdir(), pattern = "^hal_prompt_")
  expect_error(client$prompt(123))
  expect_length(priv$prompt_files, 0L)
  after <- list.files(tempdir(), pattern = "^hal_prompt_")
  expect_length(setdiff(after, before), 0L)
})

test_that("permission_args routes ask through the permission_prompt tool", {
  # Regression: "ask" used to pass through as `--permission-mode ask`, which
  # is not a Claude Code permission mode.
  client <- mock_claude_client("basic", permission_policy = "ask")
  args <- client$.__enclos_env__$private$permission_args()
  expect_identical(args, c(
    "--permission-prompt-tool", "mcp__r-tools__permission_prompt",
    "--permission-mode", "default"
  ))
})

test_that("stop() kills the whole process tree on claude", {
  # `claude -p` runs an MCP server and tools as children (#26).
  client <- mock_claude_client("basic")
  priv <- client$.__enclos_env__$private
  killed <- character()
  priv$process <- list(is_alive = function() TRUE,
                       kill = function() killed <<- c(killed, "kill"),
                       kill_tree = function() killed <<- c(killed, "kill_tree"))
  client$stop()
  expect_identical(killed, "kill_tree")
})

test_that("get_model() on claude returns the requested alias", {
  client <- mock_claude_client("basic", model = "sonnet")
  expect_identical(client$get_model(), "sonnet")
})

test_that("cancel() kills the process tree and refuses leftover eval_r requests", {
  client <- mock_claude_client("basic")
  priv <- client$.__enclos_env__$private
  killed <- character()
  priv$process <- list(is_alive = function() TRUE,
                       kill = function() killed <<- c(killed, "kill"),
                       kill_tree = function() killed <<- c(killed, "kill_tree"))
  ipc_dir <- withr::local_tempdir()
  ran <- FALSE
  client$set_ipc(ipc_dir, eval_fn = function(code) {
    ran <<- TRUE
    list(result = "ran", error = NULL)
  })
  writeLines(as.character(jsonlite::toJSON(
    list(id = "late", kind = "eval", code = "1"), auto_unbox = TRUE
  )), file.path(ipc_dir, "request-late.json"))

  client$cancel()

  expect_identical(killed, "kill_tree")
  expect_false(ran)
  resp <- jsonlite::fromJSON(readLines(file.path(ipc_dir, "response-late.json")))
  expect_match(resp$error, "stopped")
})

test_that("Ctrl+C during a claude prompt stops the turn the same way", {
  stopped <- 0L
  client <- mock_claude_client("basic", on_text = function(chunk) rlang::interrupt())
  withr::defer(client$stop())
  priv <- client$.__enclos_env__$private
  original <- priv$stop_turn
  unlockBinding("stop_turn", priv)
  priv$stop_turn <- function() {
    stopped <<- stopped + 1L
    original()
  }
  res <- suppressMessages(client$prompt("hi", timeout = 20))
  expect_identical(res$stop_reason, "interrupted")
  expect_identical(stopped, 1L)
})

test_that("an error during a claude prompt stops the turn and is re-raised as is", {
  stopped <- 0L
  client <- mock_claude_client("basic", on_text = function(chunk) {
    rlang::abort("callback broke", class = "my_callback_error")
  })
  withr::defer(client$stop())
  priv <- client$.__enclos_env__$private
  original <- priv$stop_turn
  unlockBinding("stop_turn", priv)
  priv$stop_turn <- function() {
    stopped <<- stopped + 1L
    original()
  }
  expect_error(suppressMessages(client$prompt("hi", timeout = 20)),
               class = "my_callback_error")
  expect_identical(stopped, 1L)
})

test_that("stop() kills the tree even after claude itself has exited", {
  # Its children (MCP server, a Bash tool) can outlive it.
  client <- mock_claude_client("basic")
  priv <- client$.__enclos_env__$private
  killed <- character()
  priv$process <- list(is_alive = function() FALSE,
                       kill_tree = function() killed <<- c(killed, "kill_tree"))
  client$stop()
  expect_identical(killed, "kill_tree")
})

test_that("cancel() while idle kills nothing from the finished turn", {
  # The last turn's tree may hold something started on purpose.
  client <- mock_claude_client("basic")
  priv <- client$.__enclos_env__$private
  killed <- character()
  priv$process <- list(is_alive = function() FALSE,
                       kill_tree = function() killed <<- c(killed, "kill_tree"))
  client$cancel()
  expect_identical(killed, character())
})

test_that("if kill_tree() fails, claude itself is still killed", {
  client <- mock_claude_client("basic")
  priv <- client$.__enclos_env__$private
  killed <- character()
  priv$process <- list(is_alive = function() TRUE,
                       kill_tree = function() stop("ps not available"),
                       kill = function() killed <<- c(killed, "kill"))
  client$cancel()
  expect_identical(killed, "kill")
})

test_that("a new prompt refuses eval_r requests left by a dead turn", {
  client <- mock_claude_client("basic")
  withr::defer(client$stop())
  ipc_dir <- withr::local_tempdir()
  ran <- FALSE
  client$set_ipc(ipc_dir, eval_fn = function(code) {
    ran <<- TRUE
    list(result = "ran", error = NULL)
  })
  writeLines(as.character(jsonlite::toJSON(
    list(id = "old", kind = "eval", code = "1"), auto_unbox = TRUE
  )), file.path(ipc_dir, "request-old.json"))
  suppressMessages(client$prompt("hi", timeout = 20))
  expect_false(ran)
  resp <- jsonlite::fromJSON(readLines(file.path(ipc_dir, "response-old.json")))
  expect_match(resp$error, "stopped")
})

test_that("once cancelled, requests in the same read are refused, not run", {
  ipc_dir <- withr::local_tempdir()
  ran <- FALSE
  client <- NULL
  client <- mock_claude_client("basic", on_text = function(chunk) {
    # As after cancel() from a callback: flag set, then a request lands.
    client$.__enclos_env__$private$cancelled <- TRUE
    writeLines(as.character(jsonlite::toJSON(
      list(id = "mid", kind = "eval", code = "1"), auto_unbox = TRUE
    )), file.path(ipc_dir, "request-mid.json"))
  })
  withr::defer(client$stop())
  client$set_ipc(ipc_dir, eval_fn = function(code) {
    ran <<- TRUE
    list(result = "ran", error = NULL)
  })
  try(suppressMessages(client$prompt("hi", timeout = 20)), silent = TRUE)
  expect_false(ran)
})

test_that("a failing kill_tree() does not stop the refusal or raise an error", {
  client <- mock_claude_client("basic")
  priv <- client$.__enclos_env__$private
  priv$process <- list(is_alive = function() TRUE,
                       kill_tree = function() stop("ps not available"))
  ipc_dir <- withr::local_tempdir()
  client$set_ipc(ipc_dir, eval_fn = function(code) list(result = "ran", error = NULL))
  writeLines(as.character(jsonlite::toJSON(
    list(id = "late", kind = "eval", code = "1"), auto_unbox = TRUE
  )), file.path(ipc_dir, "request-late.json"))

  expect_no_error(client$cancel())
  resp <- jsonlite::fromJSON(readLines(file.path(ipc_dir, "response-late.json")))
  expect_match(resp$error, "stopped")
  expect_true(priv$cancelled)
})

# =============================================================================
# Newer Claude CLIs and failed turns (seen on Claude Code 2.1.322)
# =============================================================================

test_that("the answer is read from the assistant message when no pieces stream", {
  # Claude Code 2.1.322 sends no text_delta events; hal showed nothing.
  client <- mock_claude_client("assistant_only")
  withr::defer(client$stop())
  res <- client$prompt("hi", timeout = 20)
  expect_identical(res$text, "Hello from the new CLI.")
})

test_that("an older CLI's pieces and full message do not double the text", {
  client <- mock_claude_client("assistant_and_deltas")
  withr::defer(client$stop())
  res <- client$prompt("hi", timeout = 20)
  expect_identical(res$text, "Hello twice?")
})

test_that("a turn Claude ends in error raises its message instead of returning nothing", {
  # An expired login came back as an empty answer with no hint.
  client <- mock_claude_client("error_result")
  withr::defer(client$stop())
  err <- expect_error(suppressMessages(client$prompt("hi", timeout = 20)),
                      class = "hal_claude_error")
  expect_match(conditionMessage(err), "OAuth session expired", fixed = TRUE)
})

test_that("in scripts, hal() passes a Claude turn error through as itself", {
  # Not wrapped as a transport error: a script can tell an expired login
  # from a dead CLI.
  fake_session <- new.env()
  fake_session$chat <- list(chat = function(...) {
    cli::cli_abort(c("Claude Code ended the turn with an error.",
                     "x" = "Failed to authenticate: OAuth session expired"),
                   class = c("hal_claude_error", "hal_error"))
  })
  local_mocked_bindings(.hal_ensure_session = function(...) fake_session)
  err <- expect_error(hal("hello", use_env = FALSE), class = "hal_claude_error")
  expect_false(inherits(err, "hal_transport_error"))
  expect_match(conditionMessage(err), "OAuth session expired", fixed = TRUE)
})

test_that("other errors keep a short header, with the detail once, as the cause", {
  fake_session <- new.env()
  fake_session$chat <- list(chat = function(...) {
    cli::cli_abort(c("Copilot ACP error", "x" = "[-32602] Unknown model"))
  })
  local_mocked_bindings(.hal_ensure_session = function(...) fake_session)
  err <- expect_error(hal("hello", use_env = FALSE), class = "hal_transport_error")
  expect_identical(err$message, "hal: request failed: Copilot ACP error")
  msg <- conditionMessage(err)
  expect_identical(lengths(regmatches(msg, gregexpr("Unknown model", msg, fixed = TRUE))), 1L)
})

test_that("the answer falls back to the result event's text", {
  client <- mock_claude_client("result_only")
  withr::defer(client$stop())
  expect_identical(client$prompt("hi", timeout = 20)$text, "Only in the result.")
})

test_that("on the newer CLI, on_text still fires with the answer", {
  seen <- character()
  client <- mock_claude_client("assistant_only", on_text = function(x) seen <<- c(seen, x))
  withr::defer(client$stop())
  client$prompt("hi", timeout = 20)
  expect_identical(paste(seen, collapse = ""), "Hello from the new CLI.")
})

test_that("a turn mixing streamed and unstreamed messages keeps all the text", {
  client <- mock_claude_client("mixed_turn")
  withr::defer(client$stop())
  expect_identical(client$prompt("hi", timeout = 20)$text, "First. Second.")
})

test_that("thinking sent only in the full message is kept as a thought", {
  client <- mock_claude_client("assistant_thinking")
  withr::defer(client$stop())
  res <- client$prompt("hi", timeout = 20)
  expect_identical(res$text, "Done thinking.")
  expect_identical(paste(res$thoughts, collapse = ""), "Let me think.")
})

test_that("an error result with empty text names its subtype", {
  client <- mock_claude_client("error_result_empty")
  withr::defer(client$stop())
  err <- expect_error(suppressMessages(client$prompt("hi", timeout = 20)),
                      class = "hal_claude_error")
  expect_match(conditionMessage(err), "error_during_execution", fixed = TRUE)
})

test_that("hal_do() reports an error text with braces instead of crashing cli", {
  withr::local_options(hal.do_on_fail = "abort", hal.edit_in_place = FALSE)
  local_mocked_bindings(HalChat = list(new = function(...) list(
    chat = function(...) stop('API Error: 401 {"type":"error"}'),
    get_client = function() list(stop = function() invisible(NULL))
  )))
  err <- expect_error(suppressMessages(hal_do(mtcars, "keep rows")),
                      class = "hal_do_error")
  expect_match(conditionMessage(err), '{"type":"error"}', fixed = TRUE)
})

test_that(".hal_error_text() strips colour codes", {
  e <- simpleError("\033[31mred\033[39m text")
  expect_identical(hal:::.hal_error_text(e), "red text")
})

test_that("a subagent's messages are not part of hal's answer", {
  client <- mock_claude_client("subagent")
  withr::defer(client$stop())
  expect_identical(client$prompt("hi", timeout = 20)$text, "Main answer.")
})

test_that("a turn ending in error keeps the work done before it, in err$partial", {
  client <- mock_claude_client("error_after_text")
  withr::defer(client$stop())
  err <- expect_error(suppressMessages(client$prompt("hi", timeout = 20)),
                      class = "hal_claude_error")
  expect_identical(err$partial$text, "partial answer")
})

test_that("an answer only in the result still reaches on_text", {
  seen <- character()
  client <- mock_claude_client("result_only", on_text = function(x) seen <<- c(seen, x))
  withr::defer(client$stop())
  client$prompt("hi", timeout = 20)
  expect_identical(seen, "Only in the result.")
})

test_that("hal_excel() stops on a Claude turn error instead of 'no candidate'", {
  local_mocked_bindings(HalChat = list(new = function(...) list(
    chat = function(...) {
      cli::cli_abort(c("Claude Code ended the turn with an error.",
                       "x" = "OAuth session expired"),
                     class = c("hal_claude_error", "hal_error"))
    },
    get_client = function() list(stop = function() invisible(NULL))
  )))
  expect_error(
    hal:::.hal_excel_translate_one(
      list(cached = NA, letter = "C", formula = "=A2*B2", name = "c"),
      data.frame(), list(), model = NULL, tol = 1e-8, max_retries = 0L),
    class = "hal_claude_error"
  )
})

test_that("a model error says how to set a model for claude alone", {
  client <- mock_claude_client("error_model")
  withr::defer(client$stop())
  err <- expect_error(suppressMessages(client$prompt("hi", timeout = 20)),
                      class = "hal_claude_error")
  expect_match(conditionMessage(err), "HAL_MODEL_CLAUDE", fixed = TRUE)
})

test_that("other Claude errors carry no model hint", {
  client <- mock_claude_client("error_result")
  withr::defer(client$stop())
  err <- expect_error(suppressMessages(client$prompt("hi", timeout = 20)),
                      class = "hal_claude_error")
  expect_no_match(conditionMessage(err), "HAL_MODEL_CLAUDE", fixed = TRUE)
})

test_that("a model error on an alias carries no naming hint", {
  client <- mock_claude_client("error_model", model = "opus")
  withr::defer(client$stop())
  err <- expect_error(suppressMessages(client$prompt("hi", timeout = 20)),
                      class = "hal_claude_error")
  expect_no_match(conditionMessage(err), "not Copilot's names", fixed = TRUE)
})

test_that("the model error hint names the option when the model came from it", {
  withr::local_options(hal.default_model = "mock-claude-haiku")
  client <- mock_claude_client("error_model")
  withr::defer(client$stop())
  err <- expect_error(suppressMessages(client$prompt("hi", timeout = 20)),
                      class = "hal_claude_error")
  expect_match(conditionMessage(err), "options(hal.default_model = NULL)", fixed = TRUE)
})
