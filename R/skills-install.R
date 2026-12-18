# ==============================================================================
# Posit Assistant skills: install, and an update notice on attach
# ==============================================================================
#
# hal ships Posit Assistant skills under inst/skills/. Posit Assistant finds
# skills only in its own directories (by default ~/.posit/assistant/skills/),
# never in the R library, so they have to be copied there. hal never does that
# without permission: hal_install_skills() asks first in an interactive session
# and needs an explicit `dest` otherwise. On attach, hal at most prints a
# one-line notice; it never writes or asks.

HAL_SKILLS_DEST <- "~/.posit/assistant/skills"

# Stamp file written into each installed skill; its one line is the hal
# version that installed it. A folder without it is not hal's.
HAL_SKILLS_STAMP <- ".hal-version"

#' Install hal's Posit Assistant skills
#'
#' Copies the skills hal ships into a directory Posit Assistant searches, so
#' the assistant can load them. Posit Assistant finds skills only in its own
#' skill directories (by default `~/.posit/assistant/skills/`), not in the R
#' package library, so this copy is needed once per machine, and again after
#' upgrading hal.
#'
#' hal writes outside the R session's temporary directory only because you
#' called this function:
#'
#' * With `dest = NULL` in an interactive session, it shows which skills it
#'   will write to `~/.posit/assistant/skills/` and asks first.
#' * With `dest = NULL` in a non-interactive session (a script, R Markdown,
#'   `Rscript`), it writes nothing and errors: pass `dest` explicitly.
#' * With an explicit `dest`, it writes there without asking.
#'
#' Each installed skill gets a `.hal-version` file recording the hal version
#' that installed it. Running the function again replaces hal's copies with
#' the current ones, so edits you made to them are lost; the question names
#' the folders it will replace. A skill installed by a newer hal (from another
#' R installation sharing the folder) is skipped, not downgraded. Anything
#' without that file is never touched, even a folder or file with the same
#' name as a skill hal ships (hal warns and skips it). A skill
#' that a later hal no longer ships is left in place; delete its folder to
#' remove it. Posit Assistant picks up new or updated skills in your next
#' conversation (start one with `/new`).
#'
#' @section Update notice:
#' When hal is attached in an interactive session and the skills installed in
#' `~/.posit/assistant/skills/` came from an older hal, it prints a one-line
#' notice suggesting `hal_install_skills()`. It never writes or asks on
#' attach, and says nothing when the skills were never installed.
#' `options(hal.check_skills = FALSE)` turns the notice off. The notice and
#' [hal_status()] look only at `~/.posit/assistant/skills/`; skills installed
#' to another `dest` are not checked, so rerun `hal_install_skills(dest = ...)`
#' yourself after upgrading hal.
#'
#' @param dest Destination skills directory: one path, or `NULL` (the default)
#'   for `~/.posit/assistant/skills/`, which needs an interactive yes. A
#'   leading `~/` is resolved against your real user profile, as Posit
#'   Assistant does.
#' @param quiet Suppress the per-skill messages. Default `FALSE`.
#' @return Invisibly, a character vector of the skill directories written
#'   (empty when you answered no).
#' @section What this does not decide:
#' Which skills Posit Assistant loads, and when, is up to Posit Assistant: it
#' matches each skill's description to your request. A project-level skill
#' with the same name (in a workspace's `.posit/assistant/skills/`) takes
#' precedence over the copy installed here.
#' @family setup functions
#' @export
#' @examples
#' \dontrun{
#' hal_install_skills()                           # asks, then copies
#' hal_install_skills(dest = "~/.agents/skills")  # another searched directory
#' }
hal_install_skills <- function(dest = NULL, quiet = FALSE) {
  if (!is.null(dest) &&
      !(is.character(dest) && length(dest) == 1L && !is.na(dest) && nzchar(dest))) {
    cli::cli_abort("{.arg dest} must be a single path or {.code NULL}.",
                   class = c("hal_skills_error", "hal_error"))
  }
  if (is.null(dest)) {
    if (!.hal_skills_interactive()) {
      cli::cli_abort(c(
        "Not installing skills without permission.",
        "i" = "This session is not interactive, so hal cannot ask. Pass {.arg dest} explicitly, e.g. {.code hal_install_skills(dest = \"{HAL_SKILLS_DEST}\")}."
      ), class = c("hal_skills_error", "hal_error"))
    }
    dest <- HAL_SKILLS_DEST
    replaces <- .hal_skills_state(dest)$installed
    ok <- .hal_skills_ask(paste0(
      sprintf("Install hal's Posit Assistant skills (%s) to %s?",
              paste(basename(.hal_bundled_skills()), collapse = ", "),
              .hal_skills_expand_dest(dest)),
      if (length(replaces)) {
        sprintf(" This replaces hal's earlier copies of %s; edits you made to them are lost.",
                paste(replaces, collapse = ", "))
      }
    ))
    if (!ok) {
      if (!quiet) cli::cli_inform("No skills installed.")
      return(invisible(character()))
    }
  }
  .hal_copy_skills(dest = dest, quiet = quiet)
}

#' Copy every bundled skill into `dest`, stamped; skip folders not hal's
#'
#' A new folder is stamped "0" before anything is copied, and an existing
#' stamp stays in place while the old files are replaced, so a failure
#' part-way leaves a folder hal still recognises, reports as out of date, and
#' repairs on the next run. A skill stamped by a newer hal is skipped.
#' @param src Source skills directory; overridable for tests.
#' @return Invisibly, the skill directories written.
#' @keywords internal
#' @noRd
.hal_copy_skills <- function(dest, quiet = FALSE,
                             src = system.file("skills", package = "hal")) {
  current <- utils::packageVersion("hal")
  ver <- as.character(current)
  dest <- .hal_skills_expand_dest(dest)
  written <- character()
  for (skill in .hal_bundled_skills(src)) {
    name <- basename(skill)
    target <- file.path(dest, name)
    if (.hal_not_ours(target)) {
      .hal_skills_warn(c(
        "Skipped {.path {target}}: it was not installed by hal (no {.file {HAL_SKILLS_STAMP}}), so hal leaves it alone.",
        "i" = "Rename or remove it to install hal's {.val {name}} skill."
      ))
      next
    }
    stamp <- file.path(target, HAL_SKILLS_STAMP)
    installed_by <- .hal_stamp_version(target)
    if (!is.null(installed_by) && installed_by > current) {
      if (!quiet) {
        newer <- as.character(installed_by)
        cli::cli_inform("hal: skipped {.val {name}}: installed by a newer hal (v{newer}), so hal {ver} leaves it alone.")
      }
      next
    }
    if (!dir.exists(target)) {
      dir.create(target, recursive = TRUE, showWarnings = FALSE)
      if (!dir.exists(target)) {
        .hal_skills_warn("Could not create {.path {target}}.")
        next
      }
      writeLines("0", stamp)
    }
    old <- list.files(target, all.files = TRUE, no.. = TRUE, full.names = TRUE)
    unlink(old[basename(old) != HAL_SKILLS_STAMP], recursive = TRUE)
    if (!.hal_copy_skill(skill, target)) {
      .hal_skills_warn("Could not copy every file of skill {.val {name}} to {.path {target}}. Run {.code hal_install_skills()} again.")
      next
    }
    writeLines(ver, stamp)
    written <- c(written, target)
    if (!quiet) {
      cli::cli_inform("hal: installed Posit Assistant skill {.val {name}} (v{ver}) to {.path {target}}")
    }
  }
  if (!quiet && length(written)) {
    cli::cli_inform(c("i" = "Start a new Posit Assistant conversation ({.code /new}) to load them."))
  }
  invisible(written)
}

# ------------------------------------------------------------------------------
# State and attach-time notice
# ------------------------------------------------------------------------------

#' What hal has installed in `dest`
#'
#' @return A list: `dest` (expanded); `installed` (names of shipped skills
#'   there with hal's stamp); `outdated` (those stamped by an older hal);
#'   `conflicts` (shipped names held by a folder without hal's stamp).
#' @keywords internal
#' @noRd
.hal_skills_state <- function(dest = HAL_SKILLS_DEST,
                              src = system.file("skills", package = "hal")) {
  dest <- .hal_skills_expand_dest(dest)
  names <- basename(.hal_bundled_skills(src))
  targets <- file.path(dest, names)
  stamped <- file.exists(file.path(targets, HAL_SKILLS_STAMP))
  current <- utils::packageVersion("hal")
  older <- vapply(targets[stamped], function(t) {
    v <- .hal_stamp_version(t)
    is.null(v) || v < current
  }, logical(1))
  list(
    dest = dest,
    installed = names[stamped],
    outdated = names[stamped][older],
    conflicts = names[!stamped & file.exists(targets)]
  )
}

#' On attach: a one-line notice when installed skills came from an older hal
#'
#' Called from .onAttach. Interactive sessions only; never writes, never asks
#' (a prompt at attach would read the next pasted line as its answer), never
#' errors.
#' @keywords internal
#' @noRd
.hal_check_skills_on_attach <- function() {
  if (!.hal_skills_interactive()) return(invisible(FALSE))
  if (isFALSE(getOption("hal.check_skills", TRUE))) return(invisible(FALSE))
  tryCatch({
    st <- .hal_skills_state()
    if (!length(st$outdated)) return(invisible(FALSE))
    cli::cli_inform(c(
      "i" = "hal's Posit Assistant skills in {.path {st$dest}} are from an older hal ({st$outdated}).",
      " " = "Update them with {.code hal_install_skills()}."
    ), class = "packageStartupMessage")
    invisible(TRUE)
  }, error = function(e) invisible(FALSE))
}

# ------------------------------------------------------------------------------
# Helpers
# ------------------------------------------------------------------------------

#' The skill directories hal ships: subdirectories of `src` with a SKILL.md
#' @keywords internal
#' @noRd
.hal_bundled_skills <- function(src = system.file("skills", package = "hal")) {
  if (!nzchar(src) || !dir.exists(src)) return(character())
  dirs <- list.dirs(src, recursive = FALSE)
  dirs[file.exists(file.path(dirs, "SKILL.md"))]
}

#' Copy one skill's files over `target`; TRUE only when every file copied
#'
#' file.copy() reports per-file success instead of erroring. Separate so
#' tests can simulate a failed copy.
#' @keywords internal
#' @noRd
.hal_copy_skill <- function(skill, target) {
  copied <- file.copy(
    list.files(skill, all.files = TRUE, no.. = TRUE, full.names = TRUE),
    target, recursive = TRUE, overwrite = TRUE
  )
  length(copied) > 0L && all(copied)
}

#' Does anything exist at `target` without hal's stamp (someone else's)?
#'
#' file.exists() so a regular file with a skill's name counts too.
#' @keywords internal
#' @noRd
.hal_not_ours <- function(target) {
  file.exists(target) && !file.exists(file.path(target, HAL_SKILLS_STAMP))
}

#' The hal version in `target`'s stamp, or NULL if absent or unreadable
#' @keywords internal
#' @noRd
.hal_stamp_version <- function(target) {
  stamp <- file.path(target, HAL_SKILLS_STAMP)
  if (!file.exists(stamp)) return(NULL)
  v <- tryCatch(package_version(readLines(stamp, n = 1L, warn = FALSE)),
                error = function(e) NULL)
  if (length(v) != 1L) NULL else v
}

#' Resolve a leading `~` or `~/` against the real user profile
#'
#' RStudio and Positron can point R's `~` at a OneDrive-redirected Documents
#' folder on Windows. Posit Assistant is a separate process and resolves `~`
#' against the real profile (`USERPROFILE`). Other forms (`~user/...`) are
#' left to path.expand().
#' @keywords internal
#' @noRd
.hal_skills_expand_dest <- function(dest) {
  if (!grepl("^~([/\\\\]|$)", dest)) return(path.expand(dest))
  home <- if (.Platform$OS.type == "windows") Sys.getenv("USERPROFILE") else ""
  if (!nzchar(home)) home <- path.expand("~")
  paste0(home, substring(dest, 2))
}

#' Warn with class hal_skills_warning (callers' glue is interpolated there)
#' @keywords internal
#' @noRd
.hal_skills_warn <- function(message, .envir = parent.frame()) {
  cli::cli_warn(message, class = c("hal_skills_warning", "hal_warning"),
                .envir = .envir)
}

# Isolated so tests can mock them.
.hal_skills_interactive <- function() interactive()
.hal_skills_ask <- function(msg) isTRUE(utils::askYesNo(msg, default = FALSE))
