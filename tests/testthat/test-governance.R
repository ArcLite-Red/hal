# Tests for hal governance module

test_that("denylist blocks system() calls", {
  msg <- .hal_check_eval_denylist("system('ls')")
  expect_match(msg, "system")
  expect_match(msg, "Blocked")
})

test_that("denylist blocks namespaced calls", {
  msg <- .hal_check_eval_denylist("base::system('ls')")
  expect_match(msg, "system")
})

test_that("denylist passes clean code", {
  msg <- .hal_check_eval_denylist("1 + 1")
  expect_null(msg)
})

test_that("denylist passes when disabled via FALSE", {
  withr::with_options(list(hal.eval_denylist = FALSE), {
    msg <- .hal_check_eval_denylist("system('ls')")
    expect_null(msg)
  })
})

test_that("denylist handles parse errors gracefully", {
  msg <- .hal_check_eval_denylist("if (")
  expect_null(msg)  # let eval report the error
})

test_that("denylist blocks file writers (crossover with SDK write tools)", {
  for (fn in c("writeLines", "write.csv", "write.table", "writeBin",
               "saveRDS", "save", "save.image", "sink",
               "file.create", "file.copy", "dir.create")) {
    code <- paste0(fn, "(x)")
    msg <- .hal_check_eval_denylist(code)
    expect_match(msg, fn, fixed = TRUE,
                 info = paste("expected denylist to block", fn))
  }
})

test_that("denylist blocks env/state mutation functions", {
  for (fn in c("rm", "assign", "setwd")) {
    code <- paste0(fn, "(x)")
    msg <- .hal_check_eval_denylist(code)
    expect_match(msg, fn, fixed = TRUE,
                 info = paste("expected denylist to block", fn))
  }
})

test_that("denylist blocks package surgery functions", {
  for (fn in c("install.packages", "remove.packages", "update.packages")) {
    code <- paste0(fn, "('pkg')")
    msg <- .hal_check_eval_denylist(code)
    expect_match(msg, fn, fixed = TRUE,
                 info = paste("expected denylist to block", fn))
  }
})

test_that("denylist passes R env manipulation code", {
  # eval_r's real purpose -- these must not be blocked
  expect_null(.hal_check_eval_denylist("df <- mtcars"))
  expect_null(.hal_check_eval_denylist("mean(df$mpg)"))
  expect_null(.hal_check_eval_denylist("df$new_col <- df$mpg * 2"))
  expect_null(.hal_check_eval_denylist("summary(lm(mpg ~ wt, data = df))"))
  expect_null(.hal_check_eval_denylist("options(scipen = 999)"))
  expect_null(.hal_check_eval_denylist("library(dplyr)"))
})

test_that("credential scanner detects GitHub PAT", {
  result <- .hal_scan_credentials("token: ghp_aBcDeFgHiJkLmNoPqRsTuVwXyZ0123456789")
  expect_true(result$found)
  expect_true("github_pat" %in% result$matches)
})

test_that("credential scanner cleans detected patterns", {
  result <- .hal_scan_credentials("key: ghp_aBcDeFgHiJkLmNoPqRsTuVwXyZ0123456789")
  expect_match(result$cleaned, "REDACTED", fixed = TRUE)
})

test_that("credential scanner passes clean text", {
  result <- .hal_scan_credentials("Hello, this is a normal message")
  expect_false(result$found)
})

test_that("scan_outbound respects warn action", {
  withr::with_options(list(hal.credential_action = "warn"), {
    expect_warning(
      .hal_scan_outbound("ghp_aBcDeFgHiJkLmNoPqRsTuVwXyZ0123456789"),
      "credentials"
    )
  })
})

test_that("scan_outbound respects redact action", {
  withr::with_options(list(hal.credential_action = "redact"), {
    result <- suppressWarnings(
      .hal_scan_outbound("ghp_aBcDeFgHiJkLmNoPqRsTuVwXyZ0123456789")
    )
    expect_match(result, "REDACTED", fixed = TRUE)
  })
})

test_that("scan_outbound respects block action", {
  withr::with_options(list(hal.credential_action = "block"), {
    expect_error(
      .hal_scan_outbound("ghp_aBcDeFgHiJkLmNoPqRsTuVwXyZ0123456789"),
      "blocked"
    )
  })
})

test_that("eval_with_timeout works for fast code", {
  result <- .hal_eval_with_timeout(quote(1 + 1), globalenv())
  expect_equal(result, 2)
})



# ------------------------------------------------------------------------------
# HalChat$chat() credential scan
# ------------------------------------------------------------------------------

fake_pat <- "ghp_aBcDeFgHiJkLmNoPqRsTuVwXyZ0123456789"

test_that("HalChat$chat() blocks a credential before sending it", {
  # Regression: $chat() sent prompts unscanned, so hal_chat() users had no
  # credential check at all.
  chat <- mock_chat("basic")
  withr::defer(chat$get_client()$stop())
  withr::local_options(hal.credential_action = "block")
  expect_error(chat$chat(paste("my token is", fake_pat)),
               class = "hal_credential_error")
  expect_length(chat$get_turns(), 0)
})

test_that("HalChat$chat() redacts a credential before sending it", {
  chat <- mock_chat("basic")
  withr::defer(chat$get_client()$stop())
  withr::local_options(hal.credential_action = "redact")
  expect_warning(chat$chat(paste("my token is", fake_pat)),
                 class = "hal_credential_warning")
  sent <- chat$get_turns()[[1]]$content
  expect_no_match(sent, fake_pat, fixed = TRUE)
  expect_match(sent, "[REDACTED]", fixed = TRUE)
})

test_that("a prompt already scanned by the caller is not scanned twice", {
  chat <- mock_chat("basic")
  withr::defer(chat$get_client()$stop())
  withr::local_options(hal.credential_action = "warn")
  n <- 0L
  withCallingHandlers(
    chat$chat(hal:::.hal_scan_prompt(paste("my token is", fake_pat))),
    hal_credential_warning = function(w) {
      n <<- n + 1L
      invokeRestart("muffleWarning")
    }
  )
  expect_identical(n, 1L)
})

test_that("HalChat$chat() scans the system prompt sent on the first turn", {
  # Regression: only the message was scanned; the system prompt prepended on
  # the first turn went out unchecked, even under "block".
  client <- mock_client("basic")
  withr::defer(client$stop())
  chat <- HalChat$new(client = client, echo = "none", quiet = TRUE,
                      system_prompt = paste("use key", fake_pat))
  withr::local_options(hal.credential_action = "block")
  expect_error(chat$chat(hal:::.hal_scan_prompt("hello")),
               class = "hal_credential_error")
})

test_that("a forged scanned mark does not skip the scan", {
  # Regression: any string carrying attr "hal_scanned" = TRUE skipped the
  # scan in $chat(), so a block could be bypassed from public input.
  chat <- mock_chat("basic")
  withr::defer(chat$get_client()$stop())
  withr::local_options(hal.credential_action = "block")
  forged <- structure(paste("my token is", fake_pat), hal_scanned = TRUE)
  expect_error(chat$chat(forged), class = "hal_credential_error")
  expect_false(hal:::.hal_is_scanned(forged))
  expect_true(hal:::.hal_is_scanned(hal:::.hal_scan_prompt("clean text")))
})

test_that("hal() lets a credential block through its error handler", {
  # Regression: hal() caught every error from $chat() and, in scripts,
  # re-raised it as hal_transport_error, so a block on the system prompt
  # could not be caught as a credential error.
  cred_error <- function(...) {
    rlang::abort("blocked", class = c("hal_credential_error", "hal_error"))
  }
  fake_session <- new.env()
  fake_session$chat <- list(chat = cred_error)
  fake_session$memory_injected <- TRUE
  local_mocked_bindings(
    .hal_ensure_session = function(...) fake_session,
    .hal_ensure_memory_file = function(...) invisible(NULL)
  )
  # A plain tryCatch, as calling code would write it: expect_error(class =)
  # would also match the credential error as the *parent* of the transport
  # error, which is the bug.
  caught <- tryCatch(
    hal("hello", use_env = FALSE),
    hal_credential_error = function(e) "credential",
    error = function(e) class(e)[1]
  )
  expect_identical(caught, "credential")
})

test_that("hal_excel() lets a credential block through its worker handler", {
  # Regression: the worker's catch-all turned the block into NULL, reported
  # as "no candidate".
  cred_error <- function(...) {
    rlang::abort("blocked", class = c("hal_credential_error", "hal_error"))
  }
  local_mocked_bindings(HalChat = list(new = function(...) list(chat = cred_error)))
  expect_error(
    hal:::.hal_excel_translate_one(list(cached = 1), data.frame(a = 1),
                                   list(), NULL, 1e-8, 0L),
    class = "hal_credential_error"
  )
})

# =============================================================================
# The low-level clients scan too (#15)
# =============================================================================

test_that("hal_client()$prompt() blocks a credential on copilot", {
  client <- mock_client("echo")
  withr::defer(client$stop())
  withr::local_options(hal.credential_action = "block")
  expect_error(client$prompt(paste("my token is", fake_pat)),
               class = "hal_credential_error")
  # Blocked before anything was sent: no session was created.
  expect_null(client$get_session_id())
})

test_that("hal_client()$prompt() redacts before sending, on copilot and claude", {
  withr::local_options(hal.credential_action = "redact")
  # One function call per client, so each defer stops its own client.
  check <- function(client) {
    withr::defer(client$stop())
    expect_warning(res <- client$prompt(paste("my token is", fake_pat)),
                   class = "hal_credential_warning")
    # The echo mocks send back what they received.
    expect_no_match(res$text, fake_pat, fixed = TRUE)
    expect_match(res$text, "[REDACTED]", fixed = TRUE)
  }
  check(mock_client("echo"))
  check(mock_claude_client("echo"))
})

test_that("hal_ask() lets a credential block from the backend through", {
  withr::local_options(hal.credential_action = "warn")
  restored <- "not called"
  fake_client <- list(
    swap_session = function() "main-sid",
    restore_session = function(sid) { restored <<- sid; invisible(NULL) },
    get_session_id = function() "disposable",
    prompt = function(p) {
      rlang::abort("blocked", class = c("hal_credential_error", "hal_error"))
    }
  )
  fake_session <- list(chat = list(get_client = function() fake_client))
  local_mocked_bindings(.hal_ensure_session = function(...) fake_session)
  expect_error(hal_ask("some data", "summarize"), class = "hal_credential_error")
  # The main session is restored even though hal_ask() errored.
  expect_identical(restored, "main-sid")
})

test_that("the claude client blocks a credential before starting the CLI", {
  client <- mock_claude_client("echo")
  withr::defer(client$stop())
  withr::local_options(hal.credential_action = "block")
  expect_error(client$prompt(paste("my token is", fake_pat)),
               class = "hal_credential_error")
  expect_null(client$.__enclos_env__$private$process)
})

test_that("hal_ask() scans once, though the backend scans too", {
  withr::local_options(hal.credential_action = "warn")
  fake_client <- list(
    swap_session = function() "sid",
    restore_session = function(sid) invisible(NULL),
    get_session_id = function() "sid",
    # Stand-in for a backend prompt(): scans unless already marked.
    prompt = function(p) { hal:::.hal_scan_unless_scanned(p); "ok" }
  )
  fake_session <- list(chat = list(get_client = function() fake_client))
  local_mocked_bindings(
    .hal_ensure_session = function(...) fake_session,
    .hal_display_response = function(...) invisible(NULL)
  )
  n <- 0L
  withCallingHandlers(
    hal_ask(paste("my token is", fake_pat), "summarize this"),
    hal_credential_warning = function(w) {
      n <<- n + 1L
      invokeRestart("muffleWarning")
    }
  )
  expect_identical(n, 1L)
})

test_that("the scanner catches the value of COPILOT_GITHUB_TOKEN", {
  # A token format no pattern matches is still caught by its variable's value.
  withr::local_envvar(COPILOT_GITHUB_TOKEN = "zz-unpatterned-secret-value-123456")
  res <- hal:::.hal_scan_credentials("here: zz-unpatterned-secret-value-123456")
  expect_true(res$found)
})
