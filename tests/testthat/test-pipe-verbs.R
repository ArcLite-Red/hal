# Tests for pipe-verbs helpers (offline — no CLI needed)

# -- extract_code: backtick stripping -----------------------------------------

test_that("extract_code strips inline backtick wrapping", {
  expect_equal(
    .hal_extract_code("`my_sum <- 10 + 32`"),
    "my_sum <- 10 + 32"
  )
})

test_that("extract_code strips triple backtick wrapping", {
  expect_equal(
    .hal_extract_code("```my_sum <- 10 + 32```"),
    "my_sum <- 10 + 32"
  )
})

test_that("extract_code handles fenced code blocks", {
  response <- "```r\nx <- 1\ny <- 2\n```"
  result <- .hal_extract_code(response)
  expect_equal(result, "x <- 1\ny <- 2")
})

test_that("extract_code passes through plain code", {
  expect_equal(
    .hal_extract_code("x <- 1 + 1"),
    "x <- 1 + 1"
  )
})

test_that("extract_code returns empty for NULL/empty input", {
  expect_equal(.hal_extract_code(NULL), "")
  expect_equal(.hal_extract_code(""), "")
})

# -- .data cleaning for edit-in-place -----------------------------------------

test_that("clean strips .data pipe prefix (native pipe)", {
  code <- ".data |> dplyr::filter(mpg > 25)"
  clean <- sub("^\\s*\\.data\\s*\\|>\\s*", "", code)
  expect_equal(clean, "dplyr::filter(mpg > 25)")
})

test_that("clean strips .data pipe prefix (magrittr)", {
  code <- ".data %>% dplyr::filter(mpg > 25)"
  clean <- sub("^\\s*\\.data\\s*%>%\\s*", "", code)
  expect_equal(clean, "dplyr::filter(mpg > 25)")
})

test_that("clean strips .data as first function argument", {
  code <- "dplyr::filter(.data, mpg > 25)"
  clean <- sub("(\\w+\\()\\s*\\.data\\s*,\\s*", "\\1", code)
  expect_equal(clean, "dplyr::filter(mpg > 25)")
})

test_that("clean strips .data with namespace prefix", {
  code <- "dplyr::group_by(.data, cyl)"
  clean <- sub("(\\w+\\()\\s*\\.data\\s*,\\s*", "\\1", code)
  expect_equal(clean, "dplyr::group_by(cyl)")
})

test_that("clean does not strip .data in non-first-arg position", {
  code <- "mutate(x, val = nrow(.data))"
  clean <- sub("(\\w+\\()\\s*\\.data\\s*,\\s*", "\\1", code)
  # Should be unchanged — .data is not the first argument
  expect_equal(clean, "mutate(x, val = nrow(.data))")
})

# -- find_do_call_range: comment skipping -------------------------------------

test_that("find_do_call skips comment lines", {
  # Simulate editor context
  contents <- c(
    "mtcars |>",
    "  hal_do(\"filter\")",
    "",
    "# hal_do() is great",
    ""
  )

  # Search backward from line 5 (cursor after comment)
  # Should find the real call on line 2, not the comment on line 4
  target_row <- NULL
  search_start <- 4L
  for (row in seq(search_start, 1L)) {
    line <- contents[row]
    if (grepl("^\\s*#", line)) next
    pos <- regexpr("hal_do\\(", line)
    if (pos > 0L) {
      before <- substr(line, 1L, pos - 1L)
      if (!grepl("#", before)) {
        target_row <- row
        break
      }
    }
  }
  expect_equal(target_row, 2L)
})

test_that("find_do_call skips inline comments", {
  contents <- c(
    "x <- 1  # hal_do() note",
    "iris |> hal_do(\"filter\")"
  )

  target_row <- NULL
  for (row in seq(2L, 1L)) {
    line <- contents[row]
    if (grepl("^\\s*#", line)) next
    pos <- regexpr("hal_do\\(", line)
    if (pos > 0L) {
      before <- substr(line, 1L, pos - 1L)
      if (!grepl("#", before)) {
        target_row <- row
        break
      }
    }
  }
  expect_equal(target_row, 2L)
})

# -- show_generated_code output ------------------------------------------------

test_that("show_generated_code produces output", {
  withr::with_options(list(hal.use_colors = FALSE), {
    out <- capture.output(.hal_show_generated_code("x <- 1"))
    expect_true(any(grepl("x <- 1", out)))
  })
})

test_that("show_generated_code is silent for empty code", {
  out <- capture.output(.hal_show_generated_code(""))
  expect_length(out, 0)
})

# -- system prompt content -----------------------------------------------------

test_that("pipe system prompt instructs pipe style", {
  prompt <- .hal_do_pipe_system_prompt()
  expect_match(prompt, "\\.data \\|>")
  expect_match(prompt, "Do NOT pass")
})

test_that("standalone system prompt exists", {
  prompt <- .hal_do_standalone_system_prompt()
  expect_match(prompt, "code generation")
})

# -- retry prompt construction -------------------------------------------------

test_that("retry prompt includes error message and code", {
  prompt <- .hal_do_retry_prompt("object 'x' not found", "x + 1")
  expect_match(prompt, "object 'x' not found")
  expect_match(prompt, "x \\+ 1")
  expect_match(prompt, "failed")
  expect_match(prompt, "fixed code")
})

test_that("retry prompt works with empty code", {
  prompt <- .hal_do_retry_prompt("No valid R code", "")
  expect_match(prompt, "No valid R code")
  # Should not have a code block section
  expect_false(grepl("```r", prompt))
})

test_that("retry prompt includes code block when code is provided", {
  prompt <- .hal_do_retry_prompt("parse error", ".data |> bad_fn()")
  expect_match(prompt, "```r")
  expect_match(prompt, "bad_fn")
})

# -- retry config defaults ----------------------------------------------------

test_that("default do_retries is 1", {
  withr::with_options(list(hal.do_retries = NULL), {
    expect_equal(getOption("hal.do_retries", 1L), 1L)
  })
})

test_that("do_retries option is respected", {
  withr::with_options(list(hal.do_retries = 3L), {
    expect_equal(getOption("hal.do_retries", 1L), 3L)
  })
})

# -- describe_env: data frames ------------------------------------------------

test_that("describe_df includes column names and types", {
  desc <- .hal_describe_df("df", mtcars)
  expect_match(desc, "data.frame \\[32 x 11\\]")
  expect_match(desc, "mpg")
  expect_match(desc, "cyl")
  expect_match(desc, "numeric")
})

test_that("describe_df handles empty data frame", {
  empty <- data.frame()
  desc <- .hal_describe_df("empty", empty)
  expect_match(desc, "data.frame \\[0 x 0\\]")
  expect_false(grepl("cols:", desc))
})

test_that("describe_df caps wide data frames", {
  wide <- as.data.frame(matrix(1, nrow = 1, ncol = 100))
  desc <- .hal_describe_df("wide", wide)
  expect_true(nchar(desc) < 600)
})

test_that("describe_df shows mixed column types", {
  df <- data.frame(
    name = "alice",
    age = 30L,
    score = 0.95,
    stringsAsFactors = FALSE
  )
  desc <- .hal_describe_df("df", df)
  expect_match(desc, "character")
  expect_match(desc, "integer")
  expect_match(desc, "numeric")
})

# -- describe_env: functions ---------------------------------------------------

test_that("describe_fn shows signature", {
  fn <- function(x, y, z) x + y + z
  desc <- .hal_describe_fn("add", fn)
  expect_match(desc, "function\\(x, y, z\\)")
})

test_that("describe_fn includes body for small functions", {
  fn <- function(x) x * 2
  desc <- .hal_describe_fn("dbl", fn)
  expect_match(desc, "body:")
  expect_match(desc, "x \\* 2")
})

test_that("describe_fn omits body for large functions", {
  fn <- function(x) {
    a <- x + 1
    b <- a + 2
    c <- b + 3
    d <- c + 4
    e <- d + 5
    f <- e + 6
  }
  desc <- .hal_describe_fn("big", fn)
  expect_false(grepl("body:", desc))
})

test_that("describe_fn handles primitives", {
  desc <- .hal_describe_fn("plus", `+`)
  expect_match(desc, "function")
})

# -- describe_env: full integration --------------------------------------------

test_that("describe_env includes column info for data frames", {
  env <- new.env(parent = emptyenv())
  env$df <- mtcars[1:5, 1:3]
  env$threshold <- 0.05

  desc <- .hal_describe_env(env)
  expect_match(desc, "mpg")
  expect_match(desc, "cyl")
  expect_match(desc, "disp")
  expect_match(desc, "threshold.*numeric.*0.05")
})

test_that("describe_env includes function bodies for small fns", {
  env <- new.env(parent = emptyenv())
  env$double_it <- function(x) x * 2

  desc <- .hal_describe_env(env)
  expect_match(desc, "body:")
  expect_match(desc, "x \\* 2")
})

# -- detect_env_refs ----------------------------------------------------------

test_that("detect_env_refs matches identifiers present in env", {
  env <- new.env(parent = emptyenv())
  env$df <- data.frame(x = 1)
  env$threshold <- 0.05

  expect_equal(.hal_detect_env_refs("what is the mean of df?", env), "df")
  expect_setequal(
    .hal_detect_env_refs("compare df against threshold", env),
    c("df", "threshold")
  )
})

test_that("detect_env_refs returns empty when nothing matches", {
  env <- new.env(parent = emptyenv())
  env$df <- data.frame(x = 1)

  expect_equal(.hal_detect_env_refs("hello world", env), character())
  expect_equal(.hal_detect_env_refs("analyze the dataframe", env), character())
})

test_that("detect_env_refs handles empty env and empty prompt", {
  empty <- new.env(parent = emptyenv())
  expect_equal(.hal_detect_env_refs("anything", empty), character())

  env <- new.env(parent = emptyenv())
  env$x <- 1
  expect_equal(.hal_detect_env_refs("", env), character())
})

test_that("detect_env_refs is word-boundary aware", {
  env <- new.env(parent = emptyenv())
  env$df <- data.frame(x = 1)

  # "df" should not match inside "dfs" or "mydf"
  expect_equal(.hal_detect_env_refs("look at mydf and dfs", env), character())
})

# ------------------------------------------------------------------------------
# .hal_do_fail -- failure contract (warn interactive, abort non-interactive)
# ------------------------------------------------------------------------------

test_that(".hal_do_fail aborts with classed condition when do_on_fail = 'abort'", {
  withr::with_options(list(hal.do_on_fail = "abort"), {
    expect_error(
      .hal_do_fail("hal_do: boom", mtcars),
      class = "hal_do_error"
    )
    expect_error(
      .hal_do_fail("hal_do: boom", mtcars),
      class = "hal_error"
    )
  })
})

test_that(".hal_do_fail warns and returns fail_return when do_on_fail = 'warn'", {
  withr::with_options(list(hal.do_on_fail = "warn"), {
    expect_warning(
      out <- .hal_do_fail("hal_do: boom", mtcars),
      class = "hal_do_warning"
    )
    expect_identical(out, mtcars)
  })
})

test_that(".hal_do_fail defaults to abort in non-interactive sessions", {
  # Test suites run non-interactively, so the unset default is "abort"
  skip_if(interactive())
  withr::with_options(list(hal.do_on_fail = NULL), {
    expect_error(.hal_do_fail("hal_do: boom", NULL), class = "hal_do_error")
  })
})

# ------------------------------------------------------------------------------
# .hal_detect_env_refs -- stopword handling
# ------------------------------------------------------------------------------

test_that("env detection still matches ordinary object names", {
  env <- new.env()
  env$df <- mtcars
  env$my_model <- lm(mpg ~ wt, data = mtcars)
  expect_setequal(
    .hal_detect_env_refs("summarize df and my_model please", env),
    c("df", "my_model")
  )
})

test_that("env detection ignores English function-word collisions", {
  env <- new.env()
  env$the <- 1
  env$on <- 2
  env$all <- 3
  expect_identical(
    .hal_detect_env_refs("show me all the columns on that table", env),
    character()
  )
})

test_that("deliberate references rescue stopword-named objects", {
  env <- new.env()
  env$all <- data.frame(x = 1)
  env$on <- data.frame(y = 2)
  env$use <- function() 1
  expect_identical(.hal_detect_env_refs("what is in `all`?", env), "all")
  expect_identical(.hal_detect_env_refs("summarize on$y for me", env), "on")
  expect_identical(.hal_detect_env_refs("call use() and report", env), "use")
})

test_that("contested data-science nouns still match (FN worse than FP)", {
  env <- new.env()
  env$data <- mtcars
  env$model <- lm(mpg ~ wt, data = mtcars)
  expect_setequal(
    .hal_detect_env_refs("explain how the model fits the data", env),
    c("data", "model")
  )
})

# -- hal_ask: character data is passed in full -----------------------------------

test_that("hal_ask includes long character data verbatim, not str()-truncated", {
  sent <- NULL
  fake_client <- list(
    swap_session = function() "sid",
    restore_session = function(sid) invisible(NULL),
    get_session_id = function() "sid",
    prompt = function(p) { sent <<- p; "ok" }
  )
  fake_session <- list(chat = list(get_client = function() fake_client))
  local_mocked_bindings(
    .hal_ensure_session = function(...) fake_session,
    .hal_display_response = function(...) invisible(NULL)
  )

  long_text <- paste(rep("lorem ipsum dolor", 100), collapse = " ")
  expect_gt(nchar(long_text), 128)

  out <- hal_ask(long_text, "summarize this")
  expect_equal(out, long_text, ignore_attr = "hal_response")
  expect_true(grepl(long_text, sent, fixed = TRUE))
  expect_false(grepl("__truncated__", sent, fixed = TRUE))
})

test_that("hal_ask still uses str() for non-character data", {
  sent <- NULL
  fake_client <- list(
    swap_session = function() "sid",
    restore_session = function(sid) invisible(NULL),
    get_session_id = function() "sid",
    prompt = function(p) { sent <<- p; "ok" }
  )
  fake_session <- list(chat = list(get_client = function() fake_client))
  local_mocked_bindings(
    .hal_ensure_session = function(...) fake_session,
    .hal_display_response = function(...) invisible(NULL)
  )

  hal_ask(mtcars, "describe")
  expect_true(grepl("'data.frame':\t32 obs. of  11 variables", sent, fixed = TRUE))
})

test_that("hal_ask keeps names and dimensions of structured character data", {
  sent <- NULL
  fake_client <- list(
    swap_session = function() "sid",
    restore_session = function(sid) invisible(NULL),
    get_session_id = function() "sid",
    prompt = function(p) { sent <<- p; "ok" }
  )
  fake_session <- list(chat = list(get_client = function() fake_client))
  local_mocked_bindings(
    .hal_ensure_session = function(...) fake_session,
    .hal_display_response = function(...) invisible(NULL)
  )

  groups <- c(control = "low", treatment = "high")
  hal_ask(groups, "compare")
  expect_true(grepl("control", sent, fixed = TRUE))
  expect_true(grepl("treatment", sent, fixed = TRUE))

  long <- strrep("x", 300)
  m <- matrix(c("a", "b", long, "d"), nrow = 2,
              dimnames = list(c("r1", "r2"), c("c1", "c2")))
  hal_ask(m, "describe")
  expect_true(grepl("r1", sent, fixed = TRUE))
  expect_true(grepl("c2", sent, fixed = TRUE))
  expect_true(grepl(long, sent, fixed = TRUE))
})

# -- hal_ask: credential governance ----------------------------------------------

test_that("hal_ask scans the full prompt for credentials (block / redact)", {
  sent <- NULL
  swapped <- FALSE
  fake_client <- list(
    swap_session = function() { swapped <<- TRUE; "sid" },
    restore_session = function(sid) invisible(NULL),
    get_session_id = function() "sid",
    prompt = function(p) { sent <<- p; "ok" }
  )
  fake_session <- list(chat = list(get_client = function() fake_client))
  local_mocked_bindings(
    .hal_ensure_session = function(...) fake_session,
    .hal_display_response = function(...) invisible(NULL)
  )

  token <- "ghp_aBcDeFgHiJkLmNoPqRsTuVwXyZ0123456789"
  # Credential sits past the old 128-char str() boundary
  text <- paste(strrep("filler ", 40), token)

  withr::with_options(list(hal.credential_action = "block"), {
    expect_error(hal_ask(text, "summarize"), "Transmission blocked")
  })
  expect_null(sent)
  expect_false(swapped)

  withr::with_options(list(hal.credential_action = "redact"), {
    expect_warning(hal_ask(text, "summarize"), "redacted")
  })
  expect_false(grepl(token, sent, fixed = TRUE))
  expect_true(grepl("[REDACTED]", sent, fixed = TRUE))

  # Standalone mode is scanned too
  sent <- NULL
  withr::with_options(list(hal.credential_action = "block"), {
    expect_error(hal_ask("summarize:", text), "Transmission blocked")
  })
  expect_null(sent)
})

# -- hal_ask: response attribute in pipe mode ------------------------------------

local_fake_hal_ask <- function(response = "the answer", fail = FALSE,
                               env = parent.frame()) {
  fake_client <- list(
    swap_session = function() "sid",
    restore_session = function(sid) invisible(NULL),
    get_session_id = function() "sid",
    prompt = function(p) if (fail) stop("boom") else response
  )
  fake_session <- list(chat = list(get_client = function() fake_client))
  local_mocked_bindings(
    .hal_ensure_session = function(...) fake_session,
    .hal_display_response = function(...) invisible(NULL),
    .env = env
  )
}

test_that("pipe-mode hal_ask attaches the response as an attribute", {
  local_fake_hal_ask("Mazdas have high mpg.")
  x <- mtcars |> hal_ask("tell me about the mazdas")
  expect_identical(attr(x, "hal_response"), "Mazdas have high mpg.")
  # Data is otherwise unchanged
  attr(x, "hal_response") <- NULL
  expect_identical(x, mtcars)
})

test_that("hal_ask extracts text from hal_response objects", {
  local_fake_hal_ask(list(text = "from object"))
  x <- mtcars |> hal_ask("q")
  expect_identical(attr(x, "hal_response"), "from object")
})

test_that("hal_ask sets no attribute when the request fails", {
  local_fake_hal_ask(fail = TRUE)
  expect_warning(x <- mtcars |> hal_ask("q"), class = "hal_ask_warning")
  expect_null(attr(x, "hal_response"))
  expect_identical(x, mtcars)
})

test_that("hal_ask never mutates environments via the attribute", {
  local_fake_hal_ask("answer")
  e <- new.env()
  out <- e |> hal_ask("q")
  expect_identical(out, e)
  expect_null(attr(e, "hal_response"))
})

test_that("standalone hal_ask still returns plain response text", {
  local_fake_hal_ask("plain")
  expect_identical(hal_ask("a question"), "plain")
})

test_that("a failed hal_ask drops a stale hal_response from an earlier call", {
  local_fake_hal_ask("first answer")
  x <- mtcars |> hal_ask("a")
  expect_identical(attr(x, "hal_response"), "first answer")

  local_fake_hal_ask(fail = TRUE)
  expect_warning(y <- x |> hal_ask("b"), class = "hal_ask_warning")
  expect_null(attr(y, "hal_response"))
  expect_identical(y, mtcars)
})

test_that("an earlier hal_response does not leak into the next prompt", {
  sent <- NULL
  fake_client <- list(
    swap_session = function() "sid",
    restore_session = function(sid) invisible(NULL),
    get_session_id = function() "sid",
    prompt = function(p) { sent <<- p; "second answer" }
  )
  fake_session <- list(chat = list(get_client = function() fake_client))
  local_mocked_bindings(
    .hal_ensure_session = function(...) fake_session,
    .hal_display_response = function(...) invisible(NULL)
  )

  x <- mtcars
  attr(x, "hal_response") <- "SECRET-OLD-ANSWER"
  y <- x |> hal_ask("b")
  expect_false(grepl("SECRET-OLD-ANSWER", sent, fixed = TRUE))
  expect_identical(attr(y, "hal_response"), "second answer")

  v <- c(a = "1", b = "2")
  attr(v, "hal_response") <- "SECRET-OLD-ANSWER"
  v |> hal_ask("c")
  expect_false(grepl("SECRET-OLD-ANSWER", sent, fixed = TRUE))
})

test_that("hal_ask answers when there is no main session yet, and restores none", {
  # After a copilot CLI restart (or before the first hal()), swap_session()
  # saves NULL. That is not a failed swap: hal_ask must still answer, and
  # restore "no session" so hal() does not continue in the disposable one.
  restored <- "not called"
  fake_client <- list(
    swap_session = function() invisible(NULL),
    restore_session = function(sid) { restored <<- sid; invisible(NULL) },
    get_session_id = function() "disposable",
    prompt = function(p) "the answer"
  )
  fake_session <- list(chat = list(get_client = function() fake_client))
  local_mocked_bindings(
    .hal_ensure_session = function(...) fake_session,
    .hal_display_response = function(...) invisible(NULL)
  )

  out <- hal_ask("what is 2 + 2?")
  expect_match(out, "the answer")
  expect_null(restored)
})

test_that("hal_ask stops with a warning when the swap itself fails", {
  prompted <- FALSE
  fake_client <- list(
    swap_session = function() stop("no session for you"),
    restore_session = function(sid) invisible(NULL),
    get_session_id = function() "main",
    prompt = function(p) { prompted <<- TRUE; "x" }
  )
  fake_session <- list(chat = list(get_client = function() fake_client))
  local_mocked_bindings(.hal_ensure_session = function(...) fake_session)

  expect_warning(out <- hal_ask("q"), class = "hal_ask_warning")
  expect_null(out)
  expect_false(prompted)
})

# =============================================================================
# Disposable workers are stopped when they finish (#26)
# =============================================================================

fake_worker <- function(reply, counter) {
  force(reply)
  list(
    chat = function(...) if (is.function(reply)) reply() else reply,
    get_client = function() list(stop = function() counter$stopped <- counter$stopped + 1L)
  )
}

test_that("hal_do() stops its worker's client after a successful run", {
  counter <- new.env()
  counter$stopped <- 0L
  local_mocked_bindings(HalChat = list(new = function(...) {
    fake_worker("```r\nhal_do_test_value <- 1 + 1\n```", counter)
  }))
  # Never edit the developer's open file (RStudio), and fail loudly, so the
  # check below really is on the success path.
  withr::local_options(hal.edit_in_place = FALSE, hal.do_on_fail = "abort")
  env <- new.env()
  suppressMessages(local(hal_do("set hal_do_test_value to 2"), envir = env))
  expect_identical(env$hal_do_test_value, 2)
  expect_identical(counter$stopped, 1L)
})

test_that("hal_do() stops its worker's client when the request fails", {
  counter <- new.env()
  counter$stopped <- 0L
  local_mocked_bindings(HalChat = list(new = function(...) {
    fake_worker(function() stop("backend down"), counter)
  }))
  suppressWarnings(suppressMessages(try(hal_do(mtcars, "keep rows"), silent = TRUE)))
  expect_identical(counter$stopped, 1L)
})

test_that("hal_excel()'s per-column worker is stopped when the column is done", {
  counter <- new.env()
  counter$stopped <- 0L
  local_mocked_bindings(HalChat = list(new = function(...) {
    fake_worker(function() stop("backend down"), counter)
  }))
  res <- hal:::.hal_excel_translate_one(
    list(cached = NA, letter = "C", formula = "=A2*B2", name = "c"),
    data.frame(), list(), model = NULL, tol = 1e-8, max_retries = 0L
  )
  # The failed request is reported as a row, not an error.
  expect_identical(res$row$status, "error")
  expect_identical(res$row$note, "no candidate")
  expect_identical(counter$stopped, 1L)
})
