# hal_status() -- consolidated diagnostic

test_that("hal_status returns a structured list with the expected fields", {
  withr::with_options(list(hal.backend = "copilot"), {
    withr::with_envvar(c(COPILOT_CLI_PATH = ""), {
      withr::with_path("", action = "replace", {
        res <- suppressMessages(hal_status())
        expect_type(res, "list")
        expect_named(
          res,
          c("backend", "backend_source", "available", "detail",
            "session_active", "model", "model_source", "skills", "next_step")
        )
        expect_true(res$skills %in% c("not installed", "out of date",
                                      "up to date", NA_character_))
        expect_identical(res$backend, "copilot")
        expect_false(res$available)
        expect_type(res$next_step, "character")
      })
    })
  })
})

test_that("hal_status reports backend source as option when set", {
  withr::with_options(list(hal.backend = "claude"), {
    withr::with_envvar(c(CLAUDE_CLI_PATH = ""), {
      withr::with_path("", action = "replace", {
        res <- suppressMessages(hal_status())
        expect_identical(res$backend, "claude")
        expect_identical(res$backend_source, "hal.backend option")
      })
    })
  })
})

test_that("hal_status vscode probe fails cleanly outside Positron", {
  withr::with_options(list(hal.backend = "vscode"), {
    withr::with_envvar(c(POSITRON_VERSION = ""), {
      res <- suppressMessages(hal_status())
      expect_false(res$available)
      expect_match(res$detail, "not inside Positron")
      expect_match(res$next_step, "hal_configure")
    })
  })
})

test_that("hal_status surfaces an invalid backend option without erroring", {
  withr::with_options(list(hal.backend = "nonsense"), {
    res <- suppressMessages(hal_status())
    expect_true(is.na(res$backend))
    expect_false(res$available)
    expect_match(res$next_step, "hal_configure")
  })
})

# ---- missing Copilot, Claude available -------------------------------------

test_that("status names the Claude switch when Copilot is missing but Claude is installed", {
  local_mocked_bindings(
    find_hal_cli = function(...) stop("not found"),
    .hal_claude_installed = function() TRUE
  )
  res <- .hal_status_cli("copilot")
  expect_false(res$ok)
  expect_match(res$detail, "Claude Code is installed")
  expect_match(res$next_step, 'hal_configure(backend = "claude")', fixed = TRUE)
})

test_that("status keeps the setup step when Copilot is missing and Claude is too", {
  local_mocked_bindings(
    find_hal_cli = function(...) stop("not found"),
    .hal_claude_installed = function() FALSE
  )
  res <- .hal_status_cli("copilot")
  expect_false(res$ok)
  expect_match(res$next_step, "hal_setup()", fixed = TRUE)
  expect_no_match(res$next_step, "claude")
})

test_that("hal_status reports the skills state without making it the next step", {
  local_mocked_bindings(.hal_skills_state = function(...) list(
    dest = "d", installed = "hal-x", outdated = "hal-x", conflicts = character()
  ))
  withr::with_options(list(hal.backend = "copilot"), {
    withr::with_envvar(c(COPILOT_CLI_PATH = ""), {
      withr::with_path("", action = "replace", {
        res <- suppressMessages(hal_status())
      })
    })
  })
  expect_identical(res$skills, "out of date")
  expect_no_match(res$next_step, "hal_install_skills", fixed = TRUE)
})

test_that("the skills status line pluralises by the number of skills", {
  # Regression: cli took the count from the one-element path, so two skills
  # read "is from an older hal".
  local_mocked_bindings(.hal_skills_state = function(...) list(
    dest = "d", installed = c("hal-a", "hal-b"), outdated = c("hal-a", "hal-b"),
    conflicts = character()
  ))
  expect_message(hal:::.hal_status_skills(), "are from an older hal")
})

# A classic token where the Copilot CLI looks for one (see ?hal_setup) ---------

classic <- "ghp_aBcDeFgHiJkLmNoPqRsTuVwXyZ0123456789"

test_that("only the first token variable set counts, and only a classic token", {
  withr::local_envvar(COPILOT_GITHUB_TOKEN = NA, GH_TOKEN = NA, GITHUB_TOKEN = NA)
  expect_null(hal:::.hal_copilot_token_problem())

  withr::local_envvar(GITHUB_TOKEN = classic)
  expect_identical(hal:::.hal_copilot_token_problem(), "GITHUB_TOKEN")

  # GH_TOKEN comes first; a fine-grained token there is what the CLI uses.
  withr::local_envvar(GH_TOKEN = "github_pat_abc123")
  expect_null(hal:::.hal_copilot_token_problem())

  withr::local_envvar(GH_TOKEN = classic)
  expect_identical(hal:::.hal_copilot_token_problem(), "GH_TOKEN")

  withr::local_envvar(COPILOT_GITHUB_TOKEN = "gho_oauthtoken")
  expect_null(hal:::.hal_copilot_token_problem())
})

test_that("GITHUB_PAT is not one of the variables the Copilot CLI reads", {
  withr::local_envvar(COPILOT_GITHUB_TOKEN = NA, GH_TOKEN = NA, GITHUB_TOKEN = NA,
                      GITHUB_PAT = classic)
  expect_null(hal:::.hal_copilot_token_problem())
})

test_that("hal_status makes a classic token the next step, without showing it", {
  withr::local_options(hal.backend = "copilot")
  withr::local_envvar(COPILOT_GITHUB_TOKEN = NA, GITHUB_TOKEN = NA, GH_TOKEN = classic)
  local_mocked_bindings(
    .hal_status_cli = function(backend) list(ok = TRUE, detail = "Copilot CLI 1.0", next_step = NULL),
    .hal_status_skills = function() "up to date"
  )
  out <- capture.output(res <- hal_status(), type = "message")
  expect_true(res$available)
  expect_match(res$next_step, "GH_TOKEN", fixed = TRUE)
  expect_true(any(grepl("classic GitHub token", out, fixed = TRUE)))
  expect_false(any(grepl(classic, c(out, res$next_step), fixed = TRUE)))
})

test_that("hal_status says nothing about tokens on the claude backend", {
  withr::local_options(hal.backend = "claude")
  withr::local_envvar(GH_TOKEN = classic)
  local_mocked_bindings(
    .hal_status_cli = function(backend) list(ok = TRUE, detail = "Claude Code 2.0", next_step = NULL),
    .hal_status_skills = function() "up to date"
  )
  out <- capture.output(res <- hal_status(), type = "message")
  expect_null(res$next_step)
  expect_false(any(grepl("classic GitHub token", out, fixed = TRUE)))
})

test_that("hal_setup warns about a classic token when Copilot is already set up", {
  withr::local_envvar(COPILOT_GITHUB_TOKEN = NA, GH_TOKEN = NA, GITHUB_TOKEN = classic)
  local_mocked_bindings(
    hal_available = function(...) TRUE,
    .hal_cli_version = function() NULL
  )
  out <- capture.output(hal_setup(backend = "copilot"), type = "message")
  expect_true(any(grepl("GITHUB_TOKEN", out, fixed = TRUE)))
  expect_true(any(grepl("classic GitHub token", out, fixed = TRUE)))
  expect_false(any(grepl(classic, out, fixed = TRUE)))
})

test_that("hal_setup's sign-in step warns about a classic token, and mentions gh", {
  withr::local_envvar(COPILOT_GITHUB_TOKEN = NA, GITHUB_TOKEN = NA, GH_TOKEN = classic)
  local_mocked_bindings(
    hal_available = function(...) TRUE,
    .hal_cli_version = function() NULL,
    find_hal_cli = function(...) list(command = "copilot", prefix_args = character())
  )
  out <- capture.output(hal:::.hal_setup_finish(quiet = FALSE), type = "message")
  expect_true(any(grepl("gh auth login", out, fixed = TRUE)))
  expect_true(any(grepl("classic GitHub token", out, fixed = TRUE)))
  expect_false(any(grepl(classic, out, fixed = TRUE)))
})

test_that("hal_setup's token warning shows even with quiet = TRUE", {
  withr::local_envvar(COPILOT_GITHUB_TOKEN = NA, GITHUB_TOKEN = NA, GH_TOKEN = classic)
  local_mocked_bindings(
    hal_available = function(...) TRUE,
    .hal_cli_version = function() NULL,
    find_hal_cli = function(...) list(command = "copilot", prefix_args = character())
  )
  out <- capture.output(hal:::.hal_setup_finish(quiet = TRUE), type = "message")
  expect_true(any(grepl("classic GitHub token", out, fixed = TRUE)))
})

test_that("on the gh copilot path, setup does not repeat the gh sign-in hint", {
  withr::local_envvar(COPILOT_GITHUB_TOKEN = NA, GITHUB_TOKEN = NA, GH_TOKEN = NA)
  local_mocked_bindings(
    hal_available = function(...) TRUE,
    .hal_cli_version = function() NULL,
    find_hal_cli = function(...) list(command = "gh", prefix_args = c("copilot", "--"))
  )
  out <- capture.output(hal:::.hal_setup_finish(quiet = FALSE), type = "message")
  expect_identical(sum(grepl("gh auth login", out, fixed = TRUE)), 1L)
  expect_false(any(grepl("Already signed in", out, fixed = TRUE)))
})
