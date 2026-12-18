# hal_install_skills() and the attach-time check. Every test writes only under
# tempdir(): source skills are built per test, and the default destination
# (~/.posit/assistant/skills) is never written, only mocked around.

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

sync <- function(src, dest, ...) {
  hal:::.hal_sync_skills(dest = dest, src = src, quiet = TRUE, ...)
}

test_that("installs each skill with a stamp, and skips folders without SKILL.md", {
  src <- local_skill_src()
  dest <- withr::local_tempdir("hal_skill_dest_")
  written <- sync(src, dest)

  expect_setequal(basename(written), c("hal-a", "hal-b"))
  expect_true(file.exists(file.path(dest, "hal-b", "references", "ref.md")))
  expect_false(dir.exists(file.path(dest, "drafts")))
  stamp <- readLines(file.path(dest, "hal-a", ".hal-version"))
  expect_identical(stamp[1], as.character(utils::packageVersion("hal")))
  expect_identical(stamp[2], hal:::.hal_skill_hash(file.path(src, "hal-a")))
})

test_that("an unchanged skill is not copied again; force copies everything", {
  src <- local_skill_src()
  dest <- withr::local_tempdir("hal_skill_dest_")
  sync(src, dest)
  expect_length(sync(src, dest), 0)
  expect_length(sync(src, dest, force = TRUE), 2)
})

test_that("editing a skill redeploys that skill only", {
  src <- local_skill_src()
  dest <- withr::local_tempdir("hal_skill_dest_")
  sync(src, dest)
  cat("More.\n", file = file.path(src, "hal-b", "references", "ref.md"), append = TRUE)
  expect_identical(basename(sync(src, dest)), "hal-b")
})

test_that("only stamped hal-* skills that are no longer shipped are removed", {
  src <- local_skill_src()
  dest <- withr::local_tempdir("hal_skill_dest_")
  stamped <- function(name) {
    dir.create(file.path(dest, name))
    writeLines("x", file.path(dest, name, "SKILL.md"))
    writeLines(c("0.0.1", "old"), file.path(dest, name, ".hal-version"))
  }
  stamped("hal-old")                       # hal put it there: remove
  stamped("other-stamped")                 # stamped but not hal-*: keep
  dir.create(file.path(dest, "hal-mine"))  # hal-* but not stamped: keep
  writeLines("mine", file.path(dest, "hal-mine", "SKILL.md"))

  sync(src, dest)
  expect_false(dir.exists(file.path(dest, "hal-old")))
  expect_true(dir.exists(file.path(dest, "other-stamped")))
  expect_true(dir.exists(file.path(dest, "hal-mine")))
})

test_that("a failed copy writes no stamp and prunes nothing", {
  src <- local_skill_src()
  dest <- withr::local_tempdir("hal_skill_dest_")
  dir.create(file.path(dest, "hal-old"))
  writeLines(c("0.0.1", "old"), file.path(dest, "hal-old", ".hal-version"))
  local_mocked_bindings(.hal_copy_skill = function(skill, target) FALSE)

  expect_warning(written <- sync(src, dest), "Could not fully copy")
  expect_length(written, 0)
  expect_false(file.exists(file.path(dest, "hal-a", ".hal-version")))
  expect_true(dir.exists(file.path(dest, "hal-old")))
})

test_that("with no dest, a non-interactive session writes nothing and errors", {
  local_mocked_bindings(
    .hal_skills_interactive = function() FALSE,
    .hal_skills_ask = function(msg) stop("must not ask"),
    .hal_sync_skills = function(...) stop("must not write")
  )
  expect_error(hal_install_skills(), class = "hal_skills_error")
})

test_that("with no dest, an interactive no writes nothing", {
  asked <- NULL
  local_mocked_bindings(
    .hal_skills_interactive = function() TRUE,
    .hal_skills_ask = function(msg) { asked <<- msg; FALSE },
    .hal_sync_skills = function(...) stop("must not write")
  )
  out <- hal_install_skills(quiet = TRUE)
  expect_length(out, 0)
  expect_match(asked, "hal-second-opinion", fixed = TRUE)
  expect_match(asked, ".posit", fixed = TRUE)
})

test_that("with no dest, an interactive yes installs to the default directory", {
  got <- NULL
  local_mocked_bindings(
    .hal_skills_interactive = function() TRUE,
    .hal_skills_ask = function(msg) TRUE,
    .hal_sync_skills = function(dest, ...) { got <<- dest; invisible("x") }
  )
  hal_install_skills(quiet = TRUE)
  expect_identical(got, "~/.posit/assistant/skills")
})

test_that("an explicit dest is written without asking", {
  dest <- withr::local_tempdir("hal_skill_dest_")
  local_mocked_bindings(.hal_skills_ask = function(msg) stop("must not ask"))
  written <- hal_install_skills(dest = dest, quiet = TRUE)
  expect_true("hal-second-opinion" %in% basename(written))
})

test_that("state: not installed, up to date, out of date, stale", {
  src <- local_skill_src()
  dest <- withr::local_tempdir("hal_skill_dest_")
  st <- hal:::.hal_skills_state(dest, src)
  expect_false(st$installed)
  expect_false(st$out_of_date)   # never installed: nothing to update

  sync(src, dest)
  st <- hal:::.hal_skills_state(dest, src)
  expect_true(st$installed)
  expect_false(st$out_of_date)

  cat("More.\n", file = file.path(src, "hal-a", "SKILL.md"), append = TRUE)
  st <- hal:::.hal_skills_state(dest, src)
  expect_true(st$out_of_date)
  expect_identical(st$outdated, "hal-a")

  sync(src, dest)
  unlink(file.path(src, "hal-b"), recursive = TRUE)  # no longer shipped
  st <- hal:::.hal_skills_state(dest, src)
  expect_true(st$out_of_date)
  expect_identical(st$stale, "hal-b")
})

# ------------------------------------------------------------------------------
# Attach-time check
# ------------------------------------------------------------------------------

local_attach_check <- function(state, answer, env = parent.frame()) {
  calls <- new.env()
  calls$asked <- 0L
  calls$synced <- 0L
  skills_env <- hal:::.hal_skills_env   # an environment: changed in place
  old <- skills_env$asked
  skills_env$asked <- NULL
  withr::defer(skills_env$asked <- old, envir = env)
  local_mocked_bindings(
    .hal_skills_interactive = function() TRUE,
    .hal_skills_state = function(...) state,
    .hal_skills_ask = function(msg) { calls$asked <- calls$asked + 1L; answer },
    .hal_sync_skills = function(...) { calls$synced <- calls$synced + 1L; invisible() },
    .env = env
  )
  calls
}

out_of_date <- list(dest = "d", installed = TRUE, outdated = "hal-a",
                    stale = character(), out_of_date = TRUE)

test_that("attach check: asks once per session when installed and out of date", {
  calls <- local_attach_check(out_of_date, answer = TRUE)
  hal:::.hal_check_skills_on_attach()
  hal:::.hal_check_skills_on_attach()
  expect_identical(calls$asked, 1L)
  expect_identical(calls$synced, 1L)
})

test_that("attach check: a no writes nothing and is not asked again this session", {
  calls <- local_attach_check(out_of_date, answer = FALSE)
  hal:::.hal_check_skills_on_attach()
  hal:::.hal_check_skills_on_attach()
  expect_identical(calls$asked, 1L)
  expect_identical(calls$synced, 0L)
})

test_that("attach check: silent when never installed, or up to date", {
  never <- list(dest = "d", installed = FALSE, outdated = c("hal-a"),
                stale = character(), out_of_date = FALSE)
  calls <- local_attach_check(never, answer = TRUE)
  hal:::.hal_check_skills_on_attach()
  expect_identical(calls$asked, 0L)

  current <- list(dest = "d", installed = TRUE, outdated = character(),
                  stale = character(), out_of_date = FALSE)
  calls <- local_attach_check(current, answer = TRUE)
  hal:::.hal_check_skills_on_attach()
  expect_identical(calls$asked, 0L)
})

test_that("attach check: off in non-interactive sessions and under hal.check_skills = FALSE", {
  calls <- local_attach_check(out_of_date, answer = TRUE)
  withr::local_options(hal.check_skills = FALSE)
  hal:::.hal_check_skills_on_attach()
  expect_identical(calls$asked, 0L)

  withr::local_options(hal.check_skills = NULL)
  local_mocked_bindings(.hal_skills_interactive = function() FALSE)
  hal:::.hal_check_skills_on_attach()
  expect_identical(calls$asked, 0L)
})

test_that("attach check never errors", {
  calls <- local_attach_check(out_of_date, answer = TRUE)
  local_mocked_bindings(.hal_skills_state = function(...) stop("boom"))
  expect_no_error(hal:::.hal_check_skills_on_attach())
})

test_that("a leading ~ resolves against USERPROFILE on Windows; other paths are untouched", {
  expect_identical(hal:::.hal_skills_expand_dest("C:/x/skills"), "C:/x/skills")
  skip_if_not(.Platform$OS.type == "windows")
  withr::local_envvar(USERPROFILE = "C:\\Users\\someone")
  expect_identical(hal:::.hal_skills_expand_dest("~/.posit/assistant/skills"),
                   "C:\\Users\\someone/.posit/assistant/skills")
})
