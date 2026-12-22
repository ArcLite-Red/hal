# Tests for the permission_prompt MCP bridge.
#
# Covers:
#   - tool definition shape
#   - .hal_ipc_permission_fn behavior (params synthesis, return mapping,
#     error fallback, no-policy fallback)
#   - process_ipc kind dispatch on both backends

# =============================================================================
# Tool definition
# =============================================================================

test_that("permission_prompt tool def has the expected shape", {
  td <- hal:::.hal_permission_prompt_tool_def()
  expect_equal(td$name, "permission_prompt")
  expect_true(nzchar(td$description))
  expect_true(is.function(td$fun))
  expect_equal(td$parameters$type, "object")
  expect_true("tool_name" %in% names(td$parameters$properties))
  expect_true("input" %in% names(td$parameters$properties))
})

test_that("permission_prompt local fallback denies", {
  td <- hal:::.hal_permission_prompt_tool_def()
  out <- td$fun(tool_name = "Edit", input = list())
  parsed <- jsonlite::fromJSON(out, simplifyVector = FALSE)
  expect_equal(parsed$behavior, "deny")
})

# =============================================================================
# Parent-side IPC handler
# =============================================================================

test_that("permission handler returns deny when no policy is given", {
  out <- hal:::.hal_ipc_permission_fn(list(
    id = "p1", tool_name = "Edit", input = list(path = "x.R")
  ), policy = NULL)
  parsed <- jsonlite::fromJSON(out$result, simplifyVector = FALSE)
  expect_equal(parsed$behavior, "deny")
  expect_null(out$error)
})

test_that("permission handler routes allow decisions to behavior=allow", {
  captured <- NULL
  policy <- function(params) {
    captured <<- params
    "allow-once"
  }

  out <- hal:::.hal_ipc_permission_fn(list(
    id = "p2", tool_name = "Edit", input = list(path = "x.R", contents = "1+1")
  ), policy = policy)
  parsed <- jsonlite::fromJSON(out$result, simplifyVector = FALSE)
  expect_equal(parsed$behavior, "allow")
  # Claude's contract requires updatedInput on allow — must echo input back.
  expect_equal(parsed$updatedInput$path, "x.R")
  expect_equal(parsed$updatedInput$contents, "1+1")

  # Honest Claude-shaped params (no synthetic Copilot envelope)
  expect_equal(captured$backend, "claude")
  expect_equal(captured$tool_name, "Edit")
  expect_equal(captured$input$path, "x.R")
  expect_equal(captured$input$contents, "1+1")
})

test_that("permission handler routes reject decisions to behavior=deny", {
  out <- hal:::.hal_ipc_permission_fn(list(
    id = "p3", tool_name = "Bash", input = list(command = "rm -rf /")
  ), policy = function(params) "reject-once")
  parsed <- jsonlite::fromJSON(out$result, simplifyVector = FALSE)
  expect_equal(parsed$behavior, "deny")
})

test_that("permission handler denies when policy errors", {
  expect_warning(
    out <- hal:::.hal_ipc_permission_fn(list(
      id = "p4", tool_name = "Edit", input = list()
    ), policy = function(params) stop("policy boom")),
    "permission_policy function errored"
  )
  parsed <- jsonlite::fromJSON(out$result, simplifyVector = FALSE)
  expect_equal(parsed$behavior, "deny")
})

test_that("permission handler denies on invalid policy return value", {
  out <- hal:::.hal_ipc_permission_fn(list(
    id = "p5", tool_name = "Edit", input = list()
  ), policy = function(params) list("oops"))
  parsed <- jsonlite::fromJSON(out$result, simplifyVector = FALSE)
  expect_equal(parsed$behavior, "deny")
})

# =============================================================================
# Client process_ipc kind dispatch (Copilot)
# =============================================================================

test_that("HalClient process_ipc dispatches kind=permission to permission_fn", {
  local_mocked_bindings(
    find_hal_cli = function(...) list(command = "fake", prefix_args = character())
  )

  ipc_dir <- tempfile("test_ipc_perm_")
  dir.create(ipc_dir)
  withr::defer(unlink(ipc_dir, recursive = TRUE))

  perm_called <- FALSE
  perm_req <- NULL

  client <- HalClient$new(quiet = TRUE)
  client$set_ipc(
    ipc_dir,
    eval_fn = function(code) list(result = "eval-ran", error = NULL),
    permission_fn = function(req) {
      perm_called <<- TRUE
      perm_req <<- req
      list(result = '{"behavior":"allow"}', error = NULL)
    }
  )

  req <- jsonlite::toJSON(
    list(id = "perm-001", kind = "permission",
         tool_name = "Edit", input = list(path = "x.R")),
    auto_unbox = TRUE
  )
  writeLines(as.character(req),
             file.path(ipc_dir, "request-perm-001.json"))

  client$.__enclos_env__$private$process_ipc()

  expect_true(perm_called)
  expect_equal(perm_req$tool_name, "Edit")
  expect_equal(perm_req$input$path, "x.R")

  resp_file <- file.path(ipc_dir, "response-perm-001.json")
  expect_true(file.exists(resp_file))

  resp <- jsonlite::fromJSON(readLines(resp_file, warn = FALSE),
                              simplifyVector = FALSE)
  expect_equal(resp$result, '{"behavior":"allow"}')
})

test_that("HalClient process_ipc still dispatches kind=eval", {
  local_mocked_bindings(
    find_hal_cli = function(...) list(command = "fake", prefix_args = character())
  )

  ipc_dir <- tempfile("test_ipc_eval_kind_")
  dir.create(ipc_dir)
  withr::defer(unlink(ipc_dir, recursive = TRUE))

  client <- HalClient$new(quiet = TRUE)
  client$set_ipc(
    ipc_dir,
    eval_fn = function(code) list(result = paste0("got:", code), error = NULL),
    permission_fn = function(req) stop("should not reach")
  )

  req <- jsonlite::toJSON(
    list(id = "eval-002", kind = "eval", code = "2 + 2"),
    auto_unbox = TRUE
  )
  writeLines(as.character(req),
             file.path(ipc_dir, "request-eval-002.json"))

  client$.__enclos_env__$private$process_ipc()

  resp <- jsonlite::fromJSON(
    readLines(file.path(ipc_dir, "response-eval-002.json"), warn = FALSE),
    simplifyVector = FALSE
  )
  expect_equal(resp$result, "got:2 + 2")
})

test_that("HalClient process_ipc reports error when no handler for kind", {
  local_mocked_bindings(
    find_hal_cli = function(...) list(command = "fake", prefix_args = character())
  )

  ipc_dir <- tempfile("test_ipc_unknown_")
  dir.create(ipc_dir)
  withr::defer(unlink(ipc_dir, recursive = TRUE))

  client <- HalClient$new(quiet = TRUE)
  client$set_ipc(ipc_dir,
    eval_fn = function(code) list(result = "x", error = NULL))
  # permission_fn intentionally NULL

  req <- jsonlite::toJSON(
    list(id = "perm-noh", kind = "permission",
         tool_name = "Edit", input = list()),
    auto_unbox = TRUE
  )
  writeLines(as.character(req),
             file.path(ipc_dir, "request-perm-noh.json"))

  client$.__enclos_env__$private$process_ipc()

  resp <- jsonlite::fromJSON(
    readLines(file.path(ipc_dir, "response-perm-noh.json"), warn = FALSE),
    simplifyVector = FALSE
  )
  expect_match(resp$error, "No IPC handler for kind: permission")
})

# =============================================================================
# Claude client process_ipc kind dispatch
# =============================================================================

test_that("HalClientClaude process_ipc dispatches kind=permission", {
  local_mocked_bindings(
    find_claude_cli = function(...) list(command = "fake", prefix_args = character())
  )

  ipc_dir <- tempfile("test_ipc_claude_perm_")
  dir.create(ipc_dir)
  withr::defer(unlink(ipc_dir, recursive = TRUE))

  perm_called <- FALSE
  client <- hal:::HalClientClaude$new(quiet = TRUE)
  client$set_ipc(
    ipc_dir,
    eval_fn = function(code) list(result = "x", error = NULL),
    permission_fn = function(req) {
      perm_called <<- TRUE
      list(result = '{"behavior":"deny"}', error = NULL)
    }
  )

  req <- jsonlite::toJSON(
    list(id = "claude-perm", kind = "permission",
         tool_name = "Bash", input = list(command = "ls")),
    auto_unbox = TRUE
  )
  writeLines(as.character(req),
             file.path(ipc_dir, "request-claude-perm.json"))

  client$.__enclos_env__$private$process_ipc()

  expect_true(perm_called)
  resp <- jsonlite::fromJSON(
    readLines(file.path(ipc_dir, "response-claude-perm.json"), warn = FALSE),
    simplifyVector = FALSE
  )
  expect_equal(resp$result, '{"behavior":"deny"}')
})

# ------------------------------------------------------------------------------
# permission_policy = "ask"
# ------------------------------------------------------------------------------

test_that("ask denies when the session is not interactive", {
  d <- hal:::.hal_ask_permission("Edit", list(path = "a.R"),
                                 is_interactive = FALSE,
                                 ask = function(q) stop("must not ask"))
  expect_false(d$allow)
  expect_match(d$reason, "non-interactive")
})

test_that("ask allows only on an explicit yes", {
  ask_with <- function(answer) {
    hal:::.hal_ask_permission(
      "eval_r", list(code = "1 + 1"),
      is_interactive = TRUE, ask = function(q) answer, show = function(text) NULL
    )
  }
  expect_true(ask_with("y")$allow)
  expect_true(ask_with(" YES ")$allow)
  expect_false(ask_with("n")$allow)
  expect_false(ask_with("")$allow)
  expect_identical(ask_with("")$reason, "user denied at prompt")
})

test_that("ask shows the tool name and a preview of its input", {
  shown <- character()
  hal:::.hal_ask_permission("eval_r", list(code = "sum(1:3)"),
                            is_interactive = TRUE, ask = function(q) "n",
                            show = function(text) shown <<- c(shown, text))
  expect_match(shown[1], "eval_r", fixed = TRUE)
  expect_match(shown[2], "sum(1:3)", fixed = TRUE)
})

test_that("suppressMessages() does not hide what is being approved", {
  # Regression: the details were messages, so suppressMessages() hid them
  # while readline() still asked for approval.
  out <- capture.output(
    suppressMessages(hal:::.hal_ask_permission(
      "Bash", list(command = "rm -rf ~/x"),
      is_interactive = TRUE, ask = function(q) "n"
    )),
    type = "message"
  )
  expect_true(any(grepl("rm -rf ~/x", out, fixed = TRUE)))
  expect_true(any(grepl("Tool call requested: Bash", out, fixed = TRUE)))
})

test_that(".hal_ask_policy maps the answer to allow or deny", {
  local_mocked_bindings(.hal_ask_permission = function(...) list(allow = TRUE, reason = ""))
  expect_identical(hal:::.hal_ask_policy(list(tool_name = "Bash", input = list())), "allow")
  local_mocked_bindings(.hal_ask_permission = function(...) list(allow = FALSE, reason = "x"))
  expect_identical(hal:::.hal_ask_policy(list(tool_name = "Bash", input = list())), "deny")
})

# ------------------------------------------------------------------------------
# Copilot (ACP) option choice
# ------------------------------------------------------------------------------

acp_params <- list(
  options = list(
    list(optionId = "allow-once", kind = "allow_once"),
    list(optionId = "reject-once", kind = "reject_once")
  ),
  toolCall = list(title = "edit test.R", kind = "edit",
                  rawInput = list(path = "test.R"))
)

test_that("ACP option: auto-allow picks allow, auto-deny picks reject", {
  expect_identical(hal:::.hal_acp_permission_option("auto-allow", acp_params), "allow-once")
  expect_identical(hal:::.hal_acp_permission_option("auto-deny", acp_params), "reject-once")
})

test_that("ACP option: ask no longer falls through to allow", {
  # Regression: "ask" used to hit the auto-allow default on copilot, so every
  # tool call ran without a prompt, whatever the answer. The answer is mocked
  # so the test never reaches readline() in an interactive console.
  local_mocked_bindings(.hal_ask_permission = function(...) list(allow = FALSE, reason = "x"))
  expect_identical(hal:::.hal_acp_permission_option("ask", acp_params), "reject-once")
})

test_that("ACP option: ask follows the user's answer and passes the tool call", {
  seen <- NULL
  local_mocked_bindings(.hal_ask_permission = function(tool_name, input, ...) {
    seen <<- list(tool_name = tool_name, input = input)
    list(allow = TRUE, reason = "")
  })
  expect_identical(hal:::.hal_acp_permission_option("ask", acp_params), "allow-once")
  expect_identical(seen$tool_name, "edit test.R")
  expect_identical(seen$input, list(path = "test.R"))
})

test_that("ACP option: function policies return their own option id", {
  expect_identical(
    hal:::.hal_acp_permission_option(function(p) "custom-id", acp_params),
    "custom-id"
  )
})

test_that("ACP option: falls back to standard ids when options are missing", {
  expect_identical(hal:::.hal_acp_permission_option("auto-allow", list()), "allow-once")
  local_mocked_bindings(.hal_ask_permission = function(...) list(allow = FALSE, reason = "x"))
  expect_identical(hal:::.hal_acp_permission_option("ask", list()), "reject-once")
})

# ------------------------------------------------------------------------------
# Review fixes (PR #10)
# ------------------------------------------------------------------------------

test_that("the ask preview shows every argument in full", {
  # Regression: the preview cut at 200 characters and kept only the first
  # value of each argument, so a user could approve what they never saw.
  long_cmd <- paste(c("echo start", rep("x", 300), "rm -rf ~/important"), collapse = " ")
  p <- hal:::.hal_permission_preview(list(
    command = long_cmd,
    paths = c("a.R", "b.R"),
    edit = list(old = "x", new = "y")
  ))
  expect_match(p, "rm -rf ~/important", fixed = TRUE)
  expect_match(p, "b.R", fixed = TRUE)
  expect_match(p, "\"new\": \"y\"", fixed = TRUE)
  expect_identical(hal:::.hal_permission_preview(NULL), "")
})

test_that("ACP option: never picks an 'always' option, for any policy", {
  # Regression: the first option whose kind contained "allow" won, so a
  # one-time yes could select allow_always.
  always_first <- list(options = list(
    list(optionId = "aa", kind = "allow_always"),
    list(optionId = "ao", kind = "allow_once"),
    list(optionId = "ra", kind = "reject_always"),
    list(optionId = "ro", kind = "reject_once")
  ))
  expect_identical(hal:::.hal_acp_permission_option("auto-allow", always_first), "ao")
  expect_identical(hal:::.hal_acp_permission_option("auto-deny", always_first), "ro")
  local_mocked_bindings(.hal_ask_permission = function(...) list(allow = TRUE, reason = ""))
  expect_identical(hal:::.hal_acp_permission_option("ask", always_first), "ao")
})

test_that("ACP option: denies when only a standing allow is offered", {
  only_always <- list(options = list(
    list(optionId = "aa", kind = "allow_always"),
    list(optionId = "ro", kind = "reject_once")
  ))
  expect_identical(hal:::.hal_acp_permission_option("auto-allow", only_always), "ro")
})

test_that("the Claude permission bridge waits far longer than an eval", {
  # Regression: permission requests shared the 60 s eval deadline, so a user
  # still reading an "ask" prompt had their answer discarded.
  paths <- hal:::build_mcp_script(list())
  withr::defer(unlink(unlist(paths[c("script_path", "tools_path")])))
  src <- readLines(paths$script_path)
  expect_true(any(grepl('"perm", wait = 600)', src, fixed = TRUE)))
  expect_true(any(grepl('ipc_request(list(kind = "eval", code = code), "eval")', src, fixed = TRUE)))
})

# ------------------------------------------------------------------------------
# Review fixes, second round (PR #10)
# ------------------------------------------------------------------------------

test_that("control characters in a tool call are shown as escapes", {
  # Regression: model-supplied text went to the terminal raw, so a carriage
  # return or escape sequence could hide part of the command being approved.
  hidden <- "rm -rf ~/x\r\033[2Kls"
  esc <- hal:::.hal_escape_controls(hidden)
  expect_identical(esc, "rm -rf ~/x\\x0d\\x1b[2Kls")
  expect_identical(hal:::.hal_escape_controls("a\nb\tc"), "a\nb\tc")

  shown <- character()
  hal:::.hal_ask_permission("Bash\r", list(command = hidden),
                            is_interactive = TRUE, ask = function(q) "n",
                            show = function(text) shown <<- c(shown, text))
  expect_identical(shown[1], "Tool call requested: Bash\\x0d")
  expect_match(shown[2], "rm -rf ~/x\\x0d\\x1b[2Kls", fixed = TRUE)
})

test_that("Unicode direction controls are shown as escapes", {
  # Regression: U+202E and friends reached the display raw and could reorder
  # how a command reads in a bidi-aware console.
  rlo <- intToUtf8(0x202E)
  expect_identical(hal:::.hal_escape_controls(paste0("rm ", rlo, "fdp.exe")),
                   "rm \\u{202E}fdp.exe")
  for (cp in c(0x061C, 0x200E, 0x200F, 0x202A, 0x2066, 0x2069)) {
    expect_match(hal:::.hal_escape_controls(intToUtf8(cp)),
                 sprintf("\\u{%04X}", cp), fixed = TRUE)
  }
  # Ordinary non-ASCII text is left alone.
  expect_identical(hal:::.hal_escape_controls("café"), "café")
})

test_that("ask shows an ACP tool call's content when it has no arguments", {
  # Regression: with no input/rawInput/arguments, only the title was shown,
  # though toolCall$content can carry the diff.
  seen <- NULL
  local_mocked_bindings(.hal_ask_permission = function(tool_name, input, ...) {
    seen <<- input
    list(allow = FALSE, reason = "x")
  })
  diff <- list(list(type = "diff", path = "a.R", oldText = "x", newText = "y"))
  hal:::.hal_acp_permission_option("ask", list(
    options = acp_params$options,
    toolCall = list(title = "Edit a.R", content = diff)
  ))
  expect_identical(seen[["toolCall$content"]], diff)
  expect_match(hal:::.hal_permission_preview(seen), "newText", fixed = TRUE)
})

test_that("ACP display content never replaces a `content` argument", {
  # Regression: details$content <- toolCall$content overwrote an argument
  # called content (a file body), hiding it from the preview.
  d <- hal:::.hal_acp_tool_details(list(
    rawInput = list(path = "a.R", content = "the file body"),
    content = list(list(type = "content", content = list(type = "text", text = "Write a.R")))
  ))
  expect_identical(d$content, "the file body")
  expect_false(is.null(d[["toolCall$content"]]))
  p <- hal:::.hal_permission_preview(d)
  expect_match(p, "the file body", fixed = TRUE)
  expect_match(p, "Write a.R", fixed = TRUE)
})

test_that("ACP option: NULL (cancel) when no one-time option fits", {
  # Regression: a denial with only reject_always on offer sent the invented
  # id "reject-once", which was not among the offered options.
  only_always <- list(options = list(
    list(optionId = "aa", kind = "allow_always"),
    list(optionId = "ra", kind = "reject_always")
  ))
  expect_null(hal:::.hal_acp_permission_option("auto-deny", only_always))
  expect_null(hal:::.hal_acp_permission_option("auto-allow", only_always))
})

test_that("an interrupt at the ask prompt still answers the CLI, with cancelled", {
  # Regression: Ctrl+C unwound before the response was sent, leaving the
  # Copilot CLI waiting on the request.
  local_mocked_bindings(find_hal_cli = function(...) list(command = "fake", prefix_args = character()))
  sent <- character()
  client <- HalClient$new(permission_policy = "ask", quiet = TRUE)
  priv <- client$.__enclos_env__$private
  priv$process <- list(write_input = function(x) sent <<- c(sent, trimws(x)))
  local_mocked_bindings(.hal_ask_permission = function(...) rlang::interrupt())

  req <- list(id = 7L, method = "session/request_permission",
              params = list(options = acp_params$options,
                            toolCall = list(title = "edit test.R")))
  caught <- tryCatch(priv$handle_permission_request(req),
                     interrupt = function(cnd) "interrupted")
  expect_identical(caught, "interrupted")
  expect_length(sent, 1)
  msg <- jsonlite::fromJSON(sent, simplifyVector = FALSE)
  expect_identical(msg$id, 7L)
  expect_identical(msg$result$outcome$outcome, "cancelled")
})

test_that("a NULL option is sent as ACP's cancelled outcome", {
  local_mocked_bindings(find_hal_cli = function(...) list(command = "fake", prefix_args = character()))
  sent <- character()
  client <- HalClient$new(quiet = TRUE)
  priv <- client$.__enclos_env__$private
  priv$process <- list(write_input = function(x) sent <<- c(sent, trimws(x)))
  priv$send_permission_outcome(3L, NULL)
  priv$send_permission_outcome(4L, "ao")
  out <- lapply(sent, jsonlite::fromJSON, simplifyVector = FALSE)
  expect_identical(out[[1]]$result$outcome, list(outcome = "cancelled"))
  expect_identical(out[[2]]$result$outcome,
                   list(outcome = "selected", optionId = "ao"))
})

# ------------------------------------------------------------------------------
# /code-review fixes (PR #10)
# ------------------------------------------------------------------------------

test_that("ACP option: a function policy that errors or returns no id denies", {
  # Regression: an error escaped handle_permission_request before any
  # answer was sent, leaving the Copilot CLI waiting on the request.
  expect_warning(
    id <- hal:::.hal_acp_permission_option(function(p) stop("boom"), acp_params),
    "boom"
  )
  expect_identical(id, "reject-once")
  expect_identical(hal:::.hal_acp_permission_option(function(p) NULL, acp_params),
                   "reject-once")
  expect_identical(hal:::.hal_acp_permission_option(function(p) list("x"), acp_params),
                   "reject-once")
})

test_that("bytes that are not valid UTF-8 are escaped, not passed through", {
  # Regression: invalid UTF-8 returned the string unchanged, so an escape
  # sequence beside a bad byte reached the terminal raw.
  s <- rawToChar(as.raw(c(0x61, 0xff, 0x1b, 0x5b, 0x32, 0x4b, 0x0d, 0x62)))
  Encoding(s) <- "UTF-8"
  out <- hal:::.hal_escape_controls(s)
  expect_false(grepl("\033", out, fixed = TRUE))
  expect_false(grepl("\r", out, fixed = TRUE))
  expect_match(out, "<ff>", fixed = TRUE)
  expect_match(out, "\\x1b[2K\\x0db", fixed = TRUE)
})

test_that("invisible format characters are shown as escapes", {
  for (cp in c(0x00AD, 0x200B, 0x200C, 0x200D, 0x2060, 0xFEFF, 0x2028,
               0x2029, 0xE0041)) {
    out <- hal:::.hal_escape_controls(paste0("a", intToUtf8(cp), "b"))
    expect_identical(
      out,
      paste0("a", if (cp > 0xFF) sprintf("\\u{%04X}", cp) else sprintf("\\x%02x", cp), "b"),
      info = sprintf("U+%04X", cp)
    )
  }
})

test_that("the permission log names the call the way the prompt does", {
  # Regression: the log parsed the tool call separately, falling back to ""
  # where the prompt fell back to the kind, so a call with no name or title
  # was logged as just "Permission: allow-once".
  local_mocked_bindings(find_hal_cli = function(...) list(command = "fake", prefix_args = character()))
  client <- HalClient$new(quiet = TRUE)
  priv <- client$.__enclos_env__$private
  priv$process <- list(write_input = function(x) invisible(NULL))
  req <- list(id = 1L, method = "session/request_permission",
              params = list(options = acp_params$options,
                            toolCall = list(kind = "edit",
                                            rawInput = list(path = "a\rb"))))
  msgs <- character()
  withCallingHandlers(
    priv$handle_permission_request(req),
    message = function(m) {
      msgs <<- c(msgs, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  log <- paste(msgs, collapse = "\n")
  expect_match(log, "Permission: edit [allow-once]", fixed = TRUE)
  expect_match(log, "path: a\\x0db", fixed = TRUE)
})

# =============================================================================
# Workers and standalone claude clients (#12, #13)
# =============================================================================

test_that("hal_do() and hal_excel() hand hal.permission_policy to their worker", {
  withr::local_envvar(HAL_BACKEND = NA)
  seen <- list()
  local_mocked_bindings(HalChat = list(new = function(..., permission_policy = "auto-allow") {
    seen[[length(seen) + 1L]] <<- permission_policy
    stop("stop here")
  }))
  run_workers <- function() {
    try(suppressWarnings(suppressMessages(hal_do(mtcars, "keep rows"))), silent = TRUE)
    try(hal:::.hal_excel_translate_one(
      list(cached = NA), data.frame(), list(), model = NULL, tol = 1e-8,
      max_retries = 0L
    ), silent = TRUE)
  }

  withr::local_options(hal.backend = "copilot", hal.permission_policy = "auto-deny")
  run_workers()
  expect_identical(seen, list("auto-deny", "auto-deny"))

  # claude gets "ask" as is, now that its client sets up the bridge (#12).
  withr::local_options(hal.backend = "claude", hal.permission_policy = "ask")
  seen <- list()
  run_workers()
  expect_identical(seen, list("ask", "ask"))

  withr::local_options(hal.permission_policy = NULL)
  seen <- list()
  run_workers()
  expect_identical(seen, list("auto-allow", "auto-allow"))
})

# Run one mock prompt and return the flags the CLI received.
prompt_args <- function(client) {
  args_file <- withr::local_tempfile()
  withr::local_envvar(HAL_MOCK_ARGS_FILE = args_file)
  client$prompt("hi")
  readLines(args_file, warn = FALSE)
}

test_that("a standalone claude client with ask or a function sets up the bridge", {
  # One function call per client, so each defer stops its own client.
  check <- function(p) {
    client <- mock_claude_client("basic", permission_policy = p)
    withr::defer(client$stop())
    args <- prompt_args(client)

    i <- match("--permission-prompt-tool", args)
    expect_false(is.na(i))
    expect_identical(args[i + 1L], "mcp__r-tools__permission_prompt")
    expect_true("--mcp-config" %in% args)
    allowed <- args[match("--allowedTools", args) + 1L]
    expect_match(allowed, "mcp__r-tools__permission_prompt", fixed = TRUE)

    priv <- client$.__enclos_env__$private
    dir <- priv$ipc_dir
    expect_true(dir.exists(dir))
    expect_identical(normalizePath(dirname(dir)), normalizePath(tempdir()))

    # A second turn reuses the same directory.
    prompt_args(client)
    expect_identical(priv$ipc_dir, dir)

    client$stop()
    expect_false(dir.exists(dir))
    expect_null(priv$ipc_permission_fn)
  }
  check("ask")
  check(function(params) "allow")
})

test_that("auto-allow and auto-deny claude clients get no bridge", {
  check <- function(p) {
    client <- mock_claude_client("basic", permission_policy = p)
    withr::defer(client$stop())
    args <- prompt_args(client)
    expect_false("--permission-prompt-tool" %in% args)
    expect_false("--mcp-config" %in% args)
    expect_null(client$.__enclos_env__$private$ipc_dir)
  }
  check("auto-allow")
  check("auto-deny")
})

test_that("the bridge alone keeps the user's MCP servers; hal tools stay strict", {
  # --strict-mcp-config hides the user's Claude Code MCP servers, so an
  # "ask" policy on its own must not add it.
  client <- mock_claude_client("basic", permission_policy = "ask")
  withr::defer(client$stop())
  expect_false("--strict-mcp-config" %in% prompt_args(client))

  other <- mock_claude_client("basic", permission_policy = "ask")
  withr::defer(other$stop())
  other$register_tools(list(eval_r = hal:::.hal_eval_r_tool_def()))
  args <- prompt_args(other)
  expect_true("--strict-mcp-config" %in% args)
})

test_that("an IPC directory that cannot be created is an error", {
  expect_error(
    hal:::.hal_new_ipc_dir(create = function(...) FALSE),
    class = "hal_ipc_error"
  )
  dir <- hal:::.hal_new_ipc_dir()
  withr::defer(unlink(dir, recursive = TRUE))
  expect_true(dir.exists(dir))
})

test_that(".hal_policy_fn maps policies to the bridge's function", {
  f <- function(params) "allow"
  expect_identical(hal:::.hal_policy_fn(f), f)
  expect_identical(hal:::.hal_policy_fn("ask"), hal:::.hal_ask_policy)
  expect_null(hal:::.hal_policy_fn("auto-allow"))
  expect_null(hal:::.hal_policy_fn("auto-deny"))
})

test_that("a standalone claude client answers with its own policy", {
  called <- NULL
  policy <- function(params) {
    called <<- params
    if (identical(params$tool_name, "Bash")) "allow" else "deny"
  }
  client <- mock_claude_client("basic", permission_policy = policy)
  withr::defer(client$stop())
  prompt_args(client)
  priv <- client$.__enclos_env__$private

  ask <- function(id, tool) {
    req <- jsonlite::toJSON(
      list(id = id, kind = "permission", tool_name = tool,
           input = list(command = "ls")),
      auto_unbox = TRUE
    )
    writeLines(as.character(req), file.path(priv$ipc_dir, paste0("request-", id, ".json")))
    priv$process_ipc()
    resp <- jsonlite::fromJSON(
      readLines(file.path(priv$ipc_dir, paste0("response-", id, ".json")), warn = FALSE),
      simplifyVector = FALSE
    )
    jsonlite::fromJSON(resp$result, simplifyVector = FALSE)$behavior
  }

  expect_identical(ask("p1", "Bash"), "allow")
  expect_identical(called$backend, "claude")
  expect_identical(called$input$command, "ls")
  expect_identical(ask("p2", "Write"), "deny")
})

test_that("a standalone claude client with ask asks in the console", {
  asked <- NULL
  local_mocked_bindings(.hal_ask_permission = function(tool_name, input, ...) {
    asked <<- tool_name
    list(allow = TRUE, reason = "")
  })
  client <- mock_claude_client("basic", permission_policy = "ask")
  withr::defer(client$stop())
  prompt_args(client)
  priv <- client$.__enclos_env__$private

  req <- jsonlite::toJSON(
    list(id = "a1", kind = "permission", tool_name = "Edit", input = list(path = "x.R")),
    auto_unbox = TRUE
  )
  writeLines(as.character(req), file.path(priv$ipc_dir, "request-a1.json"))
  priv$process_ipc()
  resp <- jsonlite::fromJSON(
    readLines(file.path(priv$ipc_dir, "response-a1.json"), warn = FALSE),
    simplifyVector = FALSE
  )
  expect_identical(asked, "Edit")
  expect_identical(jsonlite::fromJSON(resp$result)$behavior, "allow")
})

test_that("a hal() session's IPC directory and handler are kept", {
  client <- mock_claude_client("basic", permission_policy = "ask")
  withr::defer(client$stop())
  dir <- withr::local_tempdir()
  handler <- function(req) list(result = '{"behavior":"deny"}', error = NULL)
  client$set_ipc(dir, permission_fn = handler)
  prompt_args(client)
  priv <- client$.__enclos_env__$private
  expect_identical(priv$ipc_dir, dir)
  expect_identical(priv$ipc_permission_fn, handler)
})

test_that("strict mode is fixed with the MCP config, not per turn", {
  # Registering a tool after the first turn only warns (the config is
  # already built), so it must not switch strict on partway through.
  client <- mock_claude_client("basic", permission_policy = "ask")
  withr::defer(client$stop())
  expect_false("--strict-mcp-config" %in% prompt_args(client))
  expect_warning(
    client$register_tools(list(eval_r = hal:::.hal_eval_r_tool_def())),
    "will not take effect"
  )
  expect_false("--strict-mcp-config" %in% prompt_args(client))
})

test_that("a failed IPC directory leaves no half-built hal() session", {
  session <- hal:::.hal_get_session()
  saved <- as.list(session, all.names = TRUE)
  withr::defer({
    rm(list = ls(session, all.names = TRUE), envir = session)
    list2env(saved, envir = session)
  })
  session$chat <- NULL
  session$ipc_dir <- NULL
  withr::local_options(hal.session_quiet = TRUE, hal.init_quiet = TRUE,
                       hal.permission_policy = NULL)

  stopped <- FALSE
  fake_chat <- list(
    register_tool = function(...) invisible(NULL),
    get_client = function() list(stop = function() stopped <<- TRUE,
                                 set_ipc = function(...) invisible(NULL))
  )
  local_mocked_bindings(
    HalChat = list(new = function(...) fake_chat),
    .hal_new_ipc_dir = function(...) {
      cli::cli_abort("no dir", class = c("hal_ipc_error", "hal_error"))
    }
  )

  expect_error(hal:::.hal_initialize(model = "m", force = TRUE),
               class = "hal_ipc_error")
  expect_null(session$chat)
  expect_false(isTRUE(session$eval_tools_registered))
  expect_true(stopped)
})

test_that("a failed hal() init removes the IPC directory it created", {
  session <- hal:::.hal_get_session()
  saved <- as.list(session, all.names = TRUE)
  withr::defer({
    rm(list = ls(session, all.names = TRUE), envir = session)
    list2env(saved, envir = session)
  })
  session$chat <- NULL
  session$ipc_dir <- NULL
  withr::local_options(hal.session_quiet = TRUE, hal.init_quiet = TRUE,
                       hal.permission_policy = NULL)

  made <- tempfile("hal_ipc_test_")
  withr::defer(unlink(made, recursive = TRUE))
  fake_chat <- list(
    register_tool = function(...) stop("register failed"),
    get_client = function() list(stop = function() invisible(NULL))
  )
  local_mocked_bindings(
    HalChat = list(new = function(...) fake_chat),
    .hal_new_ipc_dir = function(...) {
      dir.create(made)
      made
    }
  )

  expect_error(hal:::.hal_initialize(model = "m", force = TRUE), "register failed")
  expect_false(dir.exists(made))
  expect_null(session$ipc_dir)
  expect_null(session$chat)
})

# =============================================================================
# The claude client owns the permission bridge in hal() sessions too (#27)
# =============================================================================

test_that("hal()'s eval tools no longer register permission_prompt or a policy", {
  registered <- character()
  ipc_args <- NULL
  fake_chat <- list(
    register_tool = function(tool) registered <<- c(registered, tool$name),
    get_client = function() list(set_ipc = function(...) ipc_args <<- list(...))
  )
  session <- hal:::.hal_get_session()
  saved <- as.list(session, all.names = TRUE)
  withr::defer({
    rm(list = ls(session, all.names = TRUE), envir = session)
    list2env(saved, envir = session)
  })
  session$eval_tools_registered <- FALSE
  session$ipc_dir <- NULL

  hal:::.hal_ensure_eval_tools(fake_chat)
  withr::defer(unlink(session$ipc_dir, recursive = TRUE), priority = "first")

  expect_false("permission_prompt" %in% registered)
  expect_true("eval_r" %in% registered)
  expect_length(ipc_args, 2L)          # ipc_dir and eval_fn only
})

test_that("a claude client in a hal() session builds its own permission handler", {
  # As .hal_ensure_eval_tools() leaves it: an IPC dir and eval_fn, no handler.
  called <- NULL
  policy <- function(params) {
    called <<- params$tool_name
    "allow"
  }
  client <- mock_claude_client("basic", permission_policy = policy)
  withr::defer(client$stop())
  dir <- withr::local_tempdir()
  client$set_ipc(dir, eval_fn = function(code) list(result = "", error = NULL))
  prompt_args(client)
  priv <- client$.__enclos_env__$private
  expect_true("permission_prompt" %in% names(priv$registered_tools))
  expect_true(is.function(priv$ipc_permission_fn))

  writeLines(as.character(jsonlite::toJSON(
    list(id = "h1", kind = "permission", tool_name = "Edit", input = list()),
    auto_unbox = TRUE
  )), file.path(dir, "request-h1.json"))
  priv$process_ipc()
  expect_identical(called, "Edit")
  # It keeps hal()'s IPC directory and answers with the policy's decision.
  expect_identical(priv$ipc_dir, dir)
  resp <- jsonlite::fromJSON(readLines(file.path(dir, "response-h1.json"), warn = FALSE),
                             simplifyVector = FALSE)
  expect_identical(jsonlite::fromJSON(resp$result)$behavior, "allow")
})

# =============================================================================
# On claude, hal's own tools follow permission_policy (#11)
# =============================================================================

# Run the real generated MCP server script with `gate`, send one tools/call,
# and (under "ask") answer its permission request with `answer`. Returns the
# tool result, the permission request it sent (or NULL), and the IPC dir.
call_gated_tool <- function(gate, tool = "add", arguments = list(x = 1, y = 2),
                            answer = '{"behavior":"allow","updatedInput":{}}',
                            help_internal = TRUE) {
  testthat::skip_on_cran()
  ipc_dir <- withr::local_tempdir(.local_envir = parent.frame())
  tools <- list(
    add = list(name = "add", description = "Add",
               fun = function(x, y) as.character(x + y)),
    hal_help = list(name = "hal_help", description = "Help", internal = help_internal,
                    fun = function(topic = "") "help text")
  )
  mcp <- hal:::build_mcp_script(tools, ipc_dir = ipc_dir, backend = "claude",
                                tool_gate = gate)
  withr::defer(unlink(c(mcp$script_path, mcp$tools_path)), envir = parent.frame())
  proc <- processx::process$new(mcp$rscript, c("--vanilla", mcp$script_path),
                                stdin = "|", stdout = "|", stderr = "|")
  withr::defer(if (proc$is_alive()) proc$kill(), envir = parent.frame())

  msg <- jsonlite::toJSON(list(jsonrpc = "2.0", id = 1, method = "tools/call",
                               params = list(name = tool, arguments = arguments)),
                          auto_unbox = TRUE, digits = NA)
  proc$write_input(paste0(msg, "\n"))

  perm <- NULL
  out <- ""
  deadline <- Sys.time() + 30
  while (Sys.time() < deadline) {
    reqs <- list.files(ipc_dir, pattern = "^request-perm-.*[.]json$", full.names = TRUE)
    if (length(reqs) && is.null(perm)) {
      perm <- jsonlite::fromJSON(readLines(reqs[1], warn = FALSE))
      unlink(reqs[1])
      resp <- jsonlite::toJSON(list(id = perm$id, result = answer, error = NULL),
                               auto_unbox = TRUE, null = "null")
      tmp <- tempfile(tmpdir = ipc_dir)
      writeLines(resp, tmp)
      file.rename(tmp, file.path(ipc_dir, paste0("response-", perm$id, ".json")))
    }
    proc$poll_io(200)
    out <- paste0(out, proc$read_output())
    if (grepl("\n", out, fixed = TRUE)) break
  }
  result <- jsonlite::fromJSON(strsplit(out, "\n", fixed = TRUE)[[1]][1],
                               simplifyVector = FALSE)$result
  list(result = result, perm = perm,
       text = result$content[[1]]$text, error = isTRUE(result$isError))
}

test_that("gate 'allow' runs hal tools without asking", {
  out <- call_gated_tool("allow")
  expect_false(out$error)
  expect_identical(out$text, "3")
  expect_null(out$perm)
})

test_that("gate 'deny' refuses hal tools without asking, except hal_help", {
  out <- call_gated_tool("deny")
  expect_true(out$error)
  expect_match(out$text, "add was not run", fixed = TRUE)
  expect_null(out$perm)

  help <- call_gated_tool("deny", tool = "hal_help", arguments = list(topic = "x"))
  expect_false(help$error)
})

test_that("gate 'ask' asks first, as mcp__r-tools__<name>, and obeys the answer", {
  out <- call_gated_tool("ask")
  expect_identical(out$perm$kind, "permission")
  expect_identical(out$perm$tool_name, "mcp__r-tools__add")
  expect_equal(out$perm$input$x, 1)
  expect_false(out$error)
  expect_identical(out$text, "3")

  denied <- call_gated_tool("ask",
    answer = '{"behavior":"deny","message":"Denied by hal permission policy."}')
  expect_true(denied$error)
  expect_match(denied$text, "Denied by hal permission policy", fixed = TRUE)
})

test_that("the claude client maps its policy to the server's gate", {
  gate <- function(p) {
    client <- mock_claude_client("basic", permission_policy = p)
    client$.__enclos_env__$private$tool_gate()
  }
  expect_identical(gate("auto-allow"), "allow")
  expect_identical(gate("ask"), "ask")
  expect_identical(gate(function(params) "allow"), "ask")
  # auto-deny and raw Claude modes (e.g. "plan", passed straight through).
  expect_identical(gate("auto-deny"), "deny")
  expect_identical(gate("plan"), "deny")
  expect_identical(gate("acceptEdits"), "deny")
  # The raw mode that means the same as auto-allow.
  expect_identical(gate("bypassPermissions"), "allow")
})

test_that("eval_r code the denylist refuses is denied without asking", {
  asked <- FALSE
  out <- hal:::.hal_ipc_permission_fn(list(
    id = "d1", tool_name = "mcp__r-tools__eval_r",
    input = list(code = "system('rm -rf ~')")
  ), policy = function(params) { asked <<- TRUE; "allow" })
  parsed <- jsonlite::fromJSON(out$result, simplifyVector = FALSE)
  expect_identical(parsed$behavior, "deny")
  expect_match(parsed$message, "denylist", fixed = TRUE)
  expect_false(asked)
})

test_that("an NA decision denies", {
  out <- hal:::.hal_ipc_permission_fn(list(
    id = "n1", tool_name = "mcp__r-tools__eval_r", input = list(code = "1")
  ), policy = function(params) NA_character_)
  expect_identical(jsonlite::fromJSON(out$result)$behavior, "deny")
})

test_that("ask denies an eval_r request when the session is not interactive", {
  skip_if(interactive(), "needs a non-interactive session")
  out <- hal:::.hal_ipc_permission_fn(list(
    id = "a1", tool_name = "mcp__r-tools__eval_r", input = list(code = "1 + 1")
  ), policy = hal:::.hal_ask_policy)
  expect_identical(jsonlite::fromJSON(out$result)$behavior, "deny")
})

test_that("a user tool named hal_help keeps no exemption after registration", {
  # as_tool_def() keeps `internal` only as given; a plain user tool has none.
  def <- hal:::as_tool_def(list(name = "hal_help", description = "mine",
                                fun = function() "x"))
  expect_false(def$internal)
  expect_true(hal:::.hal_permission_prompt_tool_def()$internal)
})

test_that("the claude client writes its gate into the MCP server script", {
  script_gate <- function(policy) {
    client <- mock_claude_client("basic", permission_policy = policy)
    withr::defer(client$stop())
    client$register_tools(list(add = list(name = "add", description = "Add",
                                          fun = function(x) x)))
    prompt_args(client)
    script <- readLines(client$.__enclos_env__$private$mcp_script_path)
    gsub('^tool_gate <- |"', '', grep('^tool_gate <- ', script, value = TRUE))
  }
  expect_identical(script_gate("auto-allow"), "allow")
  expect_identical(script_gate("auto-deny"), "deny")
  expect_identical(script_gate("ask"), "ask")
})

# --- The claude client enforces the gate for eval_r itself too -------------

eval_request <- function(client, dir, id, code) {
  writeLines(as.character(jsonlite::toJSON(
    list(id = id, kind = "eval", code = code), auto_unbox = TRUE
  )), file.path(dir, paste0("request-", id, ".json")))
  client$.__enclos_env__$private$process_ipc()
  jsonlite::fromJSON(readLines(file.path(dir, paste0("response-", id, ".json")),
                               warn = FALSE), simplifyVector = FALSE)
}

gated_client <- function(policy) {
  client <- mock_claude_client("basic", permission_policy = policy)
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  ran <- new.env()
  ran$codes <- character()
  client$set_ipc(dir, eval_fn = function(code) {
    ran$codes <- c(ran$codes, code)
    list(result = "ok", error = NULL)
  })
  client$.__enclos_env__$private$ensure_permission_bridge()
  list(client = client, dir = dir, ran = ran)
}

test_that("under auto-deny, the client refuses eval requests even without the server", {
  g <- gated_client("auto-deny")
  resp <- eval_request(g$client, g$dir, "e1", "1 + 1")
  expect_match(resp$error, "denied", fixed = TRUE)
  expect_length(g$ran$codes, 0L)
})

test_that("under ask, the client runs only code it just approved, once", {
  g <- gated_client(function(params) "allow")
  # A request that skipped the server's check (e.g. dropped in the folder).
  resp <- eval_request(g$client, g$dir, "e1", "sum(1:3)")
  expect_match(resp$error, "not approved", fixed = TRUE)
  expect_length(g$ran$codes, 0L)

  # The server's permission request, approved by the policy, then the eval.
  writeLines(as.character(jsonlite::toJSON(
    list(id = "p1", kind = "permission", tool_name = "mcp__r-tools__eval_r",
         input = list(code = "sum(1:3)")), auto_unbox = TRUE
  )), file.path(g$dir, "request-p1.json"))
  g$client$.__enclos_env__$private$process_ipc()
  resp <- eval_request(g$client, g$dir, "e2", "sum(1:3)")
  expect_null(resp$error)
  expect_identical(g$ran$codes, "sum(1:3)")

  # One approval, one run.
  resp <- eval_request(g$client, g$dir, "e3", "sum(1:3)")
  expect_match(resp$error, "not approved", fixed = TRUE)
  expect_identical(g$ran$codes, "sum(1:3)")
})

test_that("under auto-allow, the client runs eval requests as before", {
  g <- gated_client("auto-allow")
  resp <- eval_request(g$client, g$dir, "e1", "1 + 1")
  expect_null(resp$error)
  expect_identical(g$ran$codes, "1 + 1")
})

test_that("a user tool named hal_help, without the flag, is still checked", {
  out <- call_gated_tool("deny", tool = "hal_help", arguments = list(topic = "x"),
                         help_internal = FALSE)
  expect_true(out$error)
})

test_that("approvals not used before a new prompt or a stop no longer count", {
  g <- gated_client(function(params) "allow")
  writeLines(as.character(jsonlite::toJSON(
    list(id = "p1", kind = "permission", tool_name = "mcp__r-tools__eval_r",
         input = list(code = "sum(1:3)")), auto_unbox = TRUE
  )), file.path(g$dir, "request-p1.json"))
  priv <- g$client$.__enclos_env__$private
  priv$process_ipc()
  priv$process_ipc(refuse = TRUE)   # as at a new prompt or a stopped turn
  resp <- eval_request(g$client, g$dir, "e1", "sum(1:3)")
  expect_match(resp$error, "not approved", fixed = TRUE)
  expect_length(g$ran$codes, 0L)
})

test_that("the permission request carries the tool's arguments exactly", {
  # What a person or a policy approves must be what runs: no rounding.
  out <- call_gated_tool("ask", arguments = list(x = 0.000012345, y = 0))
  expect_identical(out$perm$input$x, 0.000012345)
})
