# hal_install_skills() and the attach-time notice. Every test writes only
# under tempdir(): source skills are built per test, and the default
# destination (~/.posit/assistant/skills) is never written, only mocked around.

# A source directory with two skills and one non-skill folder.
local_skill_src <- function(env = parent.frame()) {
  src <- withr::local_tempdir("hal_skill_src_", .local_envir = env)
  dir.create(file.path(src, "hal-a"))
  writeLines(c("---", "name: hal-a", "description: A.", "---", "Body A."),
             file.path(src, "hal-a", "SKILL.md"))
  dir.create(file.path(src, "hal-b", "references"), recursive = TRUE)
  writeLines(c("---", "name: hal-b", "description: B.", "---", "Body B."),
             file.path(src, "hal-b", "SKILL.md"))
  writeLines("Reference.", file.path(src, "hal-b", "references", "ref.md"))
  dir.create(file.path(src, "drafts"))
  writeLines("not a skill", file.path(src, "drafts", "notes.txt"))
  src
}

copy <- function(src, dest) {
  hal:::.hal_copy_skills(dest = dest, src = src, quiet = TRUE)
}

# Count the hal_skills_warning conditions `expr` raises (muffling them), so
# a test can expect one per skill instead of leaking all but the first.
count_skill_warnings <- function(expr) {
  n <- 0L
  withCallingHandlers(expr, hal_skills_warning = function(w) {
    n <<- n + 1L
    invokeRestart("muffleWarning")
  })
  n
}

stamp_of <- function(dest, name) {
  readLines(file.path(dest, name, ".hal-version"))
}

test_that("installs each skill with a version stamp, and skips folders without SKILL.md", {
  src <- local_skill_src()
  dest <- withr::local_tempdir("hal_skill_dest_")
  written <- copy(src, dest)

  expect_setequal(basename(written), c("hal-a", "hal-b"))
  expect_true(file.exists(file.path(dest, "hal-b", "references", "ref.md")))
  expect_false(dir.exists(file.path(dest, "drafts")))
  expect_identical(stamp_of(dest, "hal-a"), as.character(utils::packageVersion("hal")))
})

test_that("running again replaces hal's copy, including removed files", {
  src <- local_skill_src()
  dest <- withr::local_tempdir("hal_skill_dest_")
  copy(src, dest)
  writeLines("Body B v2.", file.path(src, "hal-b", "SKILL.md"))
  unlink(file.path(src, "hal-b", "references"), recursive = TRUE)

  copy(src, dest)
  expect_identical(readLines(file.path(dest, "hal-b", "SKILL.md")), "Body B v2.")
  expect_false(dir.exists(file.path(dest, "hal-b", "references")))
})

test_that("a folder with a shipped skill's name but no stamp is never touched", {
  src <- local_skill_src()
  dest <- withr::local_tempdir("hal_skill_dest_")
  dir.create(file.path(dest, "hal-a"))
  writeLines("my own skill", file.path(dest, "hal-a", "SKILL.md"))

  expect_warning(written <- copy(src, dest), class = "hal_skills_warning")
  expect_identical(basename(written), "hal-b")
  expect_identical(readLines(file.path(dest, "hal-a", "SKILL.md")), "my own skill")
  expect_false(file.exists(file.path(dest, "hal-a", ".hal-version")))
  expect_identical(hal:::.hal_skills_state(dest, src)$conflicts, "hal-a")
})

test_that("a failed copy warns and keeps the stamp, so the next run repairs it", {
  # The stamp must survive a failure part-way, or hal would treat its own
  # half-written folder as the user's and refuse to touch it again.
  src <- local_skill_src()
  dest <- withr::local_tempdir("hal_skill_dest_")
  copy(src, dest)
  local_mocked_bindings(.hal_copy_skill = function(skill, target) FALSE)
  expect_identical(count_skill_warnings(written <- copy(src, dest)), 2L)
  expect_length(written, 0)
  expect_true(file.exists(file.path(dest, "hal-a", ".hal-version")))
  expect_false(hal:::.hal_not_ours(file.path(dest, "hal-a")))
})

test_that("state: not installed, up to date, from an older hal", {
  src <- local_skill_src()
  dest <- withr::local_tempdir("hal_skill_dest_")
  st <- hal:::.hal_skills_state(dest, src)
  expect_length(st$installed, 0)
  expect_length(st$outdated, 0)

  copy(src, dest)
  st <- hal:::.hal_skills_state(dest, src)
  expect_setequal(st$installed, c("hal-a", "hal-b"))
  expect_length(st$outdated, 0)

  writeLines("0.0.1", file.path(dest, "hal-a", ".hal-version"))
  writeLines("not a version", file.path(dest, "hal-b", ".hal-version"))
  expect_setequal(hal:::.hal_skills_state(dest, src)$outdated, c("hal-a", "hal-b"))
})

test_that("skills stamped by a newer hal are not reported as out of date", {
  # Two R versions with different hal versions share one skills folder; the
  # older hal must not nag about the newer one's skills.
  src <- local_skill_src()
  dest <- withr::local_tempdir("hal_skill_dest_")
  copy(src, dest)
  writeLines("999.0.0", file.path(dest, "hal-a", ".hal-version"))
  expect_length(hal:::.hal_skills_state(dest, src)$outdated, 0)
})

test_that("a failed first install still leaves a folder hal recognises and repairs", {
  # Regression: the stamp was written only after a successful copy, so a
  # failed first copy left an unstamped folder that later runs skipped as the
  # user's.
  src <- local_skill_src()
  dest <- withr::local_tempdir("hal_skill_dest_")
  local_mocked_bindings(.hal_copy_skill = function(skill, target) FALSE)
  expect_identical(count_skill_warnings(copy(src, dest)), 2L)
  expect_false(hal:::.hal_not_ours(file.path(dest, "hal-a")))
  expect_setequal(hal:::.hal_skills_state(dest, src)$outdated, c("hal-a", "hal-b"))

  local_mocked_bindings(.hal_copy_skill = function(skill, target) TRUE)
  expect_setequal(basename(copy(src, dest)), c("hal-a", "hal-b"))
})

test_that("skills installed by a newer hal are skipped, not downgraded", {
  src <- local_skill_src()
  dest <- withr::local_tempdir("hal_skill_dest_")
  copy(src, dest)
  writeLines("999.0.0", file.path(dest, "hal-a", ".hal-version"))
  writeLines("newer body", file.path(dest, "hal-a", "SKILL.md"))
  expect_identical(basename(copy(src, dest)), "hal-b")
  expect_identical(readLines(file.path(dest, "hal-a", "SKILL.md")), "newer body")
  expect_identical(stamp_of(dest, "hal-a"), "999.0.0")
})

test_that("an empty or unreadable stamp counts as older, never as NA", {
  src <- local_skill_src()
  dest <- withr::local_tempdir("hal_skill_dest_")
  copy(src, dest)
  file.create(file.path(dest, "hal-a", ".hal-version"))   # empty
  out <- hal:::.hal_skills_state(dest, src)$outdated
  expect_identical(out, "hal-a")
})

test_that("a regular file with a skill's name is never overwritten", {
  src <- local_skill_src()
  dest <- withr::local_tempdir("hal_skill_dest_")
  writeLines("my file", file.path(dest, "hal-a"))
  expect_warning(written <- copy(src, dest), "not installed by hal",
                 class = "hal_skills_warning")
  expect_identical(basename(written), "hal-b")
  expect_identical(readLines(file.path(dest, "hal-a")), "my file")
  expect_identical(hal:::.hal_skills_state(dest, src)$conflicts, "hal-a")
})

# ------------------------------------------------------------------------------
# hal_install_skills(): permission and arguments
# ------------------------------------------------------------------------------

test_that("dest must be a single path or NULL", {
  local_mocked_bindings(.hal_copy_skills = function(...) stop("must not write"))
  for (bad in list(NA_character_, c("a", "b"), "", 1, character()))
    expect_error(hal_install_skills(dest = bad), class = "hal_skills_error")
})

test_that("with no dest, a non-interactive session writes nothing and errors", {
  local_mocked_bindings(
    .hal_skills_interactive = function() FALSE,
    .hal_skills_ask = function(msg) stop("must not ask"),
    .hal_copy_skills = function(...) stop("must not write")
  )
  expect_error(hal_install_skills(), class = "hal_skills_error")
})

test_that("with no dest, an interactive no writes nothing", {
  asked <- NULL
  local_mocked_bindings(
    .hal_skills_interactive = function() TRUE,
    .hal_skills_ask = function(msg) { asked <<- msg; FALSE },
    .hal_copy_skills = function(...) stop("must not write")
  )
  expect_length(hal_install_skills(quiet = TRUE), 0)
  expect_match(asked, "hal-second-opinion", fixed = TRUE)
  expect_match(asked, ".posit", fixed = TRUE)
})

test_that("the question names the existing copies it will replace", {
  asked <- NULL
  local_mocked_bindings(
    .hal_skills_interactive = function() TRUE,
    .hal_skills_state = function(...) list(installed = "hal-second-opinion"),
    .hal_skills_ask = function(msg) { asked <<- msg; FALSE },
    .hal_copy_skills = function(...) stop("must not write")
  )
  hal_install_skills(quiet = TRUE)
  expect_match(asked, "replaces hal's earlier copies of hal-second-opinion", fixed = TRUE)
})

test_that("with no dest, an interactive yes installs to the default directory", {
  got <- NULL
  local_mocked_bindings(
    .hal_skills_interactive = function() TRUE,
    .hal_skills_ask = function(msg) TRUE,
    .hal_copy_skills = function(dest, ...) { got <<- dest; invisible("x") }
  )
  hal_install_skills(quiet = TRUE)
  expect_identical(got, "~/.posit/assistant/skills")
})

test_that("an explicit dest is written without asking, and says so", {
  dest <- withr::local_tempdir("hal_skill_dest_")
  local_mocked_bindings(.hal_skills_ask = function(msg) stop("must not ask"))
  expect_message(written <- hal_install_skills(dest = dest), "hal-second-opinion")
  expect_true("hal-second-opinion" %in% basename(written))
})

# ------------------------------------------------------------------------------
# Attach-time notice
# ------------------------------------------------------------------------------

local_attach_check <- function(outdated, env = parent.frame()) {
  local_mocked_bindings(
    .hal_skills_interactive = function() TRUE,
    .hal_skills_state = function(...) list(dest = "d", installed = "hal-a",
                                           outdated = outdated,
                                           conflicts = character()),
    .hal_skills_ask = function(msg) stop("the attach check must never prompt"),
    .hal_copy_skills = function(...) stop("the attach check must never write"),
    .env = env
  )
}

test_that("attach: skills from an older hal print a startup notice, and nothing is written", {
  local_attach_check("hal-a")
  expect_message(hal:::.hal_check_skills_on_attach(), "hal_install_skills",
                 class = "packageStartupMessage")
  expect_no_message(suppressPackageStartupMessages(hal:::.hal_check_skills_on_attach()))
})

test_that("attach: silent when never installed or up to date", {
  local_attach_check(character())
  expect_no_message(hal:::.hal_check_skills_on_attach())
})

test_that("attach: off in non-interactive sessions and under hal.check_skills = FALSE", {
  local_attach_check("hal-a")
  withr::local_options(hal.check_skills = FALSE)
  expect_no_message(hal:::.hal_check_skills_on_attach())

  withr::local_options(hal.check_skills = NULL)
  local_mocked_bindings(.hal_skills_interactive = function() FALSE)
  expect_no_message(hal:::.hal_check_skills_on_attach())
})

test_that("attach check never errors", {
  local_attach_check("hal-a")
  local_mocked_bindings(.hal_skills_state = function(...) stop("boom"))
  expect_no_error(hal:::.hal_check_skills_on_attach())
})

# ------------------------------------------------------------------------------
# Path expansion
# ------------------------------------------------------------------------------

test_that("only a leading ~ or ~/ resolves against USERPROFILE on Windows", {
  expect_identical(hal:::.hal_skills_expand_dest("C:/x/skills"), "C:/x/skills")
  skip_if_not(.Platform$OS.type == "windows")
  withr::local_envvar(USERPROFILE = "C:\\Users\\someone")
  expect_identical(hal:::.hal_skills_expand_dest("~/.posit/assistant/skills"),
                   "C:\\Users\\someone/.posit/assistant/skills")
  expect_identical(hal:::.hal_skills_expand_dest("~"), "C:\\Users\\someone")
  expect_false(startsWith(hal:::.hal_skills_expand_dest("~bob/skills"),
                          "C:\\Users\\someone"))
})
