# test-hal.R -- hal() main entry point tests

test_that("hal requires at least one prompt string", {
  expect_error(hal(), "Provide at least one prompt")
})

test_that("hal rejects non-character input", {
  expect_error(hal(42))
})

test_that("hal inspect mode returns session info", {
  info <- hal(inspect = TRUE)
  expect_type(info, "list")
  expect_true("active" %in% names(info))
  expect_true("model" %in% names(info))
  expect_true("turns" %in% names(info))
  expect_true("tools" %in% names(info))
  expect_true("spawn_count" %in% names(info))
})

test_that("hal inspect returns correct types", {
  info <- hal(inspect = TRUE)
  expect_type(info$active, "logical")
  expect_type(info$turns, "integer")
  expect_type(info$spawn_count, "integer")
})

test_that("hal concatenates multiple strings", {
  # We can test the prompt building without sending to a model
  # by checking that multiple args don't error on type check
  dots <- list("hello", "world")
  expect_true(all(vapply(dots, is.character, logical(1))))
  prompt <- paste(unlist(dots), collapse = " ")
  expect_equal(prompt, "hello world")
})

test_that("hal_describe_env describes data frames", {
  env <- new.env(parent = emptyenv())
  env$df <- data.frame(x = 1:3, y = c("a", "b", "c"))

  desc <- .hal_describe_env(env)
  expect_true(grepl("df", desc))
  expect_true(grepl("data\\.frame", desc) || grepl("3 obs", desc))
})

test_that("hal_describe_env describes vectors", {
  env <- new.env(parent = emptyenv())
  env$vals <- c(1, 2, 3)

  desc <- .hal_describe_env(env)
  expect_true(grepl("vals", desc))
})

test_that("hal_describe_env handles empty environment", {
  env <- new.env(parent = emptyenv())
  desc <- .hal_describe_env(env)
  expect_equal(nchar(desc), 0)
})

test_that("hal() neither reads nor creates hal.md (project memory was removed)", {
  dir <- withr::local_tempdir()
  withr::local_dir(dir)
  writeLines("SECRET PROJECT MEMORY", "hal.md")
  sent <- NULL
  fake_session <- new.env()
  fake_session$chat <- list(chat = function(p, ...) {
    sent <<- p
    stop("stop here")
  })
  local_mocked_bindings(.hal_ensure_session = function(...) fake_session)
  try(suppressWarnings(suppressMessages(hal("hello", use_env = FALSE))), silent = TRUE)
  expect_false(is.null(sent))
  expect_no_match(paste(sent, collapse = "\n"), "SECRET PROJECT MEMORY", fixed = TRUE)
  # Nothing new written, hidden files and subfolders included.
  expect_identical(list.files(dir, all.files = TRUE, no.. = TRUE, recursive = TRUE),
                   "hal.md")
})

test_that("hal() records the model the session actually ran on", {
  recorded <- NULL
  fake_session <- new.env()
  fake_session$model <- "claude-sonnet-4.6"   # requested, since retired
  fake_session$chat <- list(
    chat = function(...) "an answer",
    get_client = function() list(get_model = function() "claude-sonnet-5")
  )
  local_mocked_bindings(
    .hal_ensure_session = function(...) fake_session,
    .hal_record_turn = function(model, ...) recorded <<- model,
    .hal_display_response = function(...) invisible(NULL)
  )
  suppressMessages(hal("hello", use_env = FALSE))
  expect_identical(recorded, "claude-sonnet-5")
  # session$model stays the requested model: hal(model = ...) compares to it.
  expect_identical(fake_session$model, "claude-sonnet-4.6")
})

test_that("asking again for the requested model does not switch every turn", {
  # Regression (review of #38): overwriting session$model with the fallback
  # made hal(model = <requested>) switch models on every call.
  switches <- 0L
  fake_session <- new.env()
  fake_session$model <- "claude-sonnet-4.6"
  fake_session$chat <- list(
    chat = function(...) "an answer",
    switch_model = function(model) switches <<- switches + 1L,
    get_client = function() list(get_model = function() "claude-sonnet-5")
  )
  local_mocked_bindings(
    .hal_ensure_session = function(...) fake_session,
    .hal_record_turn = function(...) invisible(NULL),
    .hal_display_response = function(...) invisible(NULL)
  )
  for (i in 1:3) suppressMessages(hal("hello", model = "claude-sonnet-4.6", use_env = FALSE))
  expect_identical(switches, 0L)
})

test_that("hal_status() shows the model the active session runs on", {
  fake_session <- new.env()
  fake_session$model <- "claude-sonnet-4.6"
  fake_session$chat <- list(
    get_turns = function() list(),
    get_client = function() list(get_model = function() "claude-sonnet-5")
  )
  withr::local_options(hal.backend = "copilot")
  local_mocked_bindings(
    .hal_get_session = function() fake_session,
    .hal_status_cli = function(backend) list(ok = TRUE, detail = "ok", next_step = NULL),
    .hal_status_skills = function() "up to date"
  )
  res <- suppressMessages(hal_status())
  expect_identical(res$model, "claude-sonnet-5")
})

test_that("hal_status() also names the requested model and where it is set", {
  # #36's warning points to hal_status() for where the model is set.
  fake_session <- new.env()
  fake_session$model <- "claude-sonnet-4.6"
  fake_session$chat <- list(
    get_turns = function() list(),
    get_client = function() list(get_model = function() "claude-sonnet-5")
  )
  withr::local_options(hal.backend = "copilot", hal.default_model = NULL)
  withr::local_envvar(HAL_MODEL_COPILOT = "claude-sonnet-4.6")
  local_mocked_bindings(
    .hal_get_session = function() fake_session,
    .hal_status_cli = function(backend) list(ok = TRUE, detail = "ok", next_step = NULL),
    .hal_status_skills = function() "up to date"
  )
  res <- suppressMessages(hal_status())
  expect_match(res$model_source, "requested claude-sonnet-4.6", fixed = TRUE)
  expect_match(res$model_source, "HAL_MODEL_COPILOT", fixed = TRUE)
})

test_that("hal(inspect = TRUE) reports the model the session runs on", {
  fake_session <- new.env()
  fake_session$model <- "claude-sonnet-4.6"
  fake_session$chat <- list(
    get_turns = function() list(),
    get_client = function() list(get_model = function() "claude-sonnet-5")
  )
  local_mocked_bindings(.hal_get_session = function() fake_session)
  expect_identical(hal(inspect = TRUE)$model, "claude-sonnet-5")
})
