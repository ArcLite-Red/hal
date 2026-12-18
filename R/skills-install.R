# ==============================================================================
# Posit Assistant skills: install, and an update notice on attach
# ==============================================================================
#
# hal ships Posit Assistant skills under inst/skills/. Posit Assistant finds
# skills only in its own directories (by default ~/.posit/assistant/skills/),
# never in the R library, so they have to be copied there. hal never does that
# without permission: hal_install_skills() asks first in an interactive session
# and needs an explicit `dest` otherwise. On attach, hal only prints a notice
# when its installed skills are out of date, unless the user has opted in to
# automatic updates with options(hal.auto_update_skills = TRUE). Adapted from
# daisy's skills-install.R.

HAL_SKILLS_DEST <- "~/.posit/assistant/skills"

# Name of the stamp file written into each deployed skill: hal version (line 1,
# informational) and the content hash of the skill source (line 2, the key).
HAL_SKILLS_STAMP <- ".hal-version"

# Session state for the attach-time check (at most once per session).
.hal_skills_env <- new.env(parent = emptyenv())

#' Install hal's Posit Assistant skills
#'
#' Copies the skills hal ships into a directory Posit Assistant searches, so
#' the assistant can load them. Posit Assistant finds skills only in its own
#' skill directories (by default `~/.posit/assistant/skills/`), not in the R
#' package library, so this copy is needed once per machine, and again after a
#' hal upgrade changes a skill.
#'
#' hal writes outside the R session's temporary directory only because you
#' called this function, or opted in to automatic updates (below):
#'
#' * With `dest = NULL` in an interactive session, it shows which skills it
#'   will write to `~/.posit/assistant/skills/` and asks first.
#' * With `dest = NULL` in a non-interactive session (a script, R Markdown,
#'   `Rscript`), it writes nothing and errors: pass `dest` explicitly.
#' * With an explicit `dest`, it writes there without asking.
#'
#' Each deployed skill carries a `.hal-version` stamp recording the hal version
#' and a content hash of the skill. A skill is copied only when that hash no
#' longer matches the one hal ships (or with `force = TRUE`), so running this
#' again is cheap. A new copy is made beside the old one and swapped in only
#' when it is complete, so a failed copy leaves the old skill working. A
#' `hal-*` skill that hal deployed earlier but no longer ships is removed.
#' A folder without hal's stamp is never touched, even one with the same name
#' as a skill hal ships (hal warns and skips it). Posit Assistant picks up new
#' or updated skills in your next conversation (start one with `/new`).
#'
#' @section Keeping the skills up to date:
#' When hal is attached in an interactive session and its skills are installed
#' in `~/.posit/assistant/skills/` but out of date, hal prints a one-line
#' notice once per session; it does not ask or write anything. It says nothing
#' when the skills were never installed or are current.
#'
#' * `options(hal.auto_update_skills = TRUE)` (off by default; set it in your
#'   `.Rprofile`) updates out-of-date skills at attach instead of printing the
#'   notice. Setting it is your permission for hal to write to
#'   `~/.posit/assistant/skills/` on attach. It only updates skills that are
#'   already installed; it never installs them the first time.
#' * `options(hal.check_skills = FALSE)` turns the check off entirely.
#'
#' @param dest Destination skills directory, or `NULL` (the default) for
#'   `~/.posit/assistant/skills/`, which needs an interactive yes. A leading `~`
#'   is resolved against your real user profile, as Posit Assistant does.
#' @param force Copy every skill even when the deployed copy already matches.
#'   Default `FALSE`. A folder without hal's stamp is still skipped.
#' @param quiet Suppress the per-skill messages. Default `FALSE`.
#' @return Invisibly, a character vector of the skill directories written
#'   (empty when everything was current, or when you answered no).
#' @section What this does not decide:
#' Which skills Posit Assistant loads, and when, is up to Posit Assistant: it
#' matches each skill's description to your request. A project-level skill
#' with the same name (in a workspace's `.posit/assistant/skills/`) takes
#' precedence over the copy installed here.
#' @family setup functions
#' @export
#' @examples
#' \dontrun{
#' hal_install_skills()                  # asks, then copies new or updated skills
#' hal_install_skills(force = TRUE)      # re-copy every skill (still asks)
#' hal_install_skills(dest = "~/.agents/skills")  # another searched directory
#'
#' # In .Rprofile, to keep installed skills current without being asked:
#' options(hal.auto_update_skills = TRUE)
#' }
hal_install_skills <- function(dest = NULL, force = FALSE, quiet = FALSE) {
  if (is.null(dest)) {
    if (!.hal_skills_interactive()) {
      cli::cli_abort(c(
        "Not installing skills without permission.",
        "i" = "This session is not interactive, so hal cannot ask. Pass {.arg dest} explicitly, e.g. {.code hal_install_skills(dest = \"{HAL_SKILLS_DEST}\")}."
      ), class = c("hal_skills_error", "hal_error"))
    }
    dest <- HAL_SKILLS_DEST
    skill_names <- basename(.hal_bundled_skills())
    ok <- .hal_skills_ask(sprintf(
      "Copy hal's Posit Assistant skills (%s) to %s?",
      paste(skill_names, collapse = ", "), .hal_skills_expand_dest(dest)
    ))
    if (!ok) {
      if (!quiet) cli::cli_inform("No skills installed.")
      return(invisible(character()))
    }
  }
  .hal_sync_skills(dest = dest, force = force, quiet = quiet)
}

# ------------------------------------------------------------------------------
# Attach-time check
# ------------------------------------------------------------------------------

#' On attach: notice, or (opted in) update, out-of-date installed skills
#'
#' Called from .onAttach. Interactive sessions only; at most once per session;
#' silent unless hal's skills are installed in the default directory and out
#' of date. Without the opt-in it prints a notice and writes nothing; it never
#' asks (a prompt at attach would read the next pasted line as its answer).
#' Never errors: a failure here must not break attach.
#' @keywords internal
#' @noRd
.hal_check_skills_on_attach <- function() {
  if (!.hal_skills_interactive()) return(invisible(FALSE))
  if (isFALSE(getOption("hal.check_skills", TRUE))) return(invisible(FALSE))
  if (isTRUE(.hal_skills_env$checked)) return(invisible(FALSE))
  .hal_skills_env$checked <- TRUE
  tryCatch({
    state <- .hal_skills_state()
    if (!isTRUE(state$out_of_date)) return(invisible(FALSE))
    if (isTRUE(getOption("hal.auto_update_skills", FALSE))) {
      .hal_sync_skills(dest = HAL_SKILLS_DEST, startup = TRUE)
      return(invisible(TRUE))
    }
    changed <- c(state$outdated, state$stale)
    cli::cli_inform(c(
      "i" = "hal's Posit Assistant skills in {.path {state$dest}} are out of date ({changed}).",
      " " = "Update with {.code hal_install_skills()}, or keep them current with {.code options(hal.auto_update_skills = TRUE)}."
    ), class = "packageStartupMessage")
    invisible(FALSE)
  }, error = function(e) invisible(FALSE))
}

#' What is deployed in `dest`, compared with what hal ships
#'
#' @return A list: `dest` (expanded); `installed` (any skill there carries
#'   hal's stamp); `outdated` (shipped skills whose deployed hash differs or
#'   that are missing); `stale` (stamped `hal-*` skills hal no longer ships);
#'   `conflicts` (shipped skill names occupied by a folder without hal's
#'   stamp, which hal never touches); `out_of_date` (`installed`, and anything
#'   outdated or stale).
#' @keywords internal
#' @noRd
.hal_skills_state <- function(dest = HAL_SKILLS_DEST,
                              src = system.file("skills", package = "hal")) {
  dest <- .hal_skills_expand_dest(dest)
  bundled <- .hal_bundled_skills(src)
  outdated <- character()
  conflicts <- character()
  for (skill in bundled) {
    target <- file.path(dest, basename(skill))
    if (.hal_not_ours(target)) {
      conflicts <- c(conflicts, basename(skill))
    } else if (!identical(.hal_deployed_hash(target), .hal_skill_hash(skill))) {
      outdated <- c(outdated, basename(skill))
    }
  }
  stale <- basename(.hal_stale_skills(dest, bundled))
  installed <- length(.hal_stamped_skills(dest)) > 0L
  list(
    dest = dest,
    installed = installed,
    outdated = outdated,
    stale = stale,
    conflicts = conflicts,
    out_of_date = installed && length(c(outdated, stale)) > 0L
  )
}

# ------------------------------------------------------------------------------
# Sync worker
# ------------------------------------------------------------------------------

#' Copy changed skills into `dest`, then prune stale stamped `hal-*` skills
#'
#' @param startup Report as package startup messages (attach), so
#'   suppressPackageStartupMessages() silences them.
#' @param src Source skills directory; overridable for tests.
#' @return Invisibly, the skill directories written.
#' @keywords internal
#' @noRd
.hal_sync_skills <- function(dest = HAL_SKILLS_DEST, force = FALSE,
                             quiet = FALSE, startup = FALSE,
                             src = system.file("skills", package = "hal")) {
  say <- function(text) {
    if (quiet) return(invisible())
    cli::cli_inform(text, class = if (startup) "packageStartupMessage",
                    .envir = parent.frame())
  }
  ver <- as.character(utils::packageVersion("hal"))
  dest <- .hal_skills_expand_dest(dest)
  bundled <- .hal_bundled_skills(src)
  written <- character()
  failed <- FALSE

  for (skill in bundled) {
    name <- basename(skill)
    target <- file.path(dest, name)
    if (.hal_not_ours(target)) {
      .hal_skills_warn(c(
        "Skipped {.path {target}}: it was not installed by hal (no {.file {HAL_SKILLS_STAMP}}), so hal leaves it alone.",
        "i" = "Rename or remove it to install hal's {.val {name}} skill."
      ))
      next
    }
    new_hash <- .hal_skill_hash(skill)
    if (!force && identical(.hal_deployed_hash(target), new_hash)) next

    ok <- .hal_replace_skill(skill, target, c(ver, new_hash))
    if (ok) {
      written <- c(written, target)
      say("hal: installed Posit Assistant skill {.val {name}} (v{ver}) to {.path {target}}")
    } else {
      failed <- TRUE
    }
  }

  # Prune a stamped hal-* skill hal no longer ships (after a rename or
  # removal), so it cannot compete with its replacement. Only when every copy
  # succeeded: after a failure the old one may be the only working skill.
  if (!failed) {
    for (old in .hal_stale_skills(dest, bundled)) {
      if (unlink(old, recursive = TRUE) == 0L) {
        old_name <- basename(old)
        say("hal: removed Posit Assistant skill {.val {old_name}}, no longer shipped")
      }
    }
  }

  invisible(written)
}

#' Replace `target` with a fresh copy of `skill`, stamped
#'
#' The copy goes into a hidden sibling folder first and is stamped there; the
#' old skill is removed and the new one renamed into place only once the copy
#' is complete. A failure at any step warns, leaves the old skill in place
#' (unless the final rename itself fails), and writes no stamp, so the next run
#' retries it.
#' @return TRUE on success.
#' @keywords internal
#' @noRd
.hal_replace_skill <- function(skill, target, stamp_lines) {
  name <- basename(target)
  staging <- file.path(dirname(target), paste0(".", name, ".hal-staging"))
  tryCatch({
    unlink(staging, recursive = TRUE)
    if (!dir.create(staging, recursive = TRUE, showWarnings = FALSE)) {
      stop("could not create ", staging)
    }
    if (!.hal_copy_skill(skill, staging)) stop("not every file copied")
    writeLines(stamp_lines, file.path(staging, HAL_SKILLS_STAMP))
    if (dir.exists(target) && unlink(target, recursive = TRUE) != 0L) {
      stop("could not remove the old copy")
    }
    if (!file.rename(staging, target)) stop("could not move the new copy into place")
    TRUE
  }, error = function(e) {
    unlink(staging, recursive = TRUE)
    msg <- conditionMessage(e)
    .hal_skills_warn(c(
      "Could not install skill {.val {name}} to {.path {target}}: {msg}.",
      "i" = "No stamp written, so the next run retries it."
    ))
    FALSE
  })
}

# ------------------------------------------------------------------------------
# Helpers
# ------------------------------------------------------------------------------

#' The skill directories hal ships: subdirectories of `src` with a SKILL.md
#'
#' A directory without SKILL.md is not a skill (the one file the spec
#' requires), so it is skipped rather than copied into the user's assistant.
#' @keywords internal
#' @noRd
.hal_bundled_skills <- function(src = system.file("skills", package = "hal")) {
  if (!nzchar(src) || !dir.exists(src)) return(character())
  dirs <- list.dirs(src, recursive = FALSE)
  dirs[file.exists(file.path(dirs, "SKILL.md"))]
}

#' `hal-*` folders in `dest` that carry hal's stamp
#' @keywords internal
#' @noRd
.hal_stamped_skills <- function(dest) {
  if (!dir.exists(dest)) return(character())
  deployed <- list.dirs(dest, recursive = FALSE)
  deployed[startsWith(basename(deployed), "hal-") &
             file.exists(file.path(deployed, HAL_SKILLS_STAMP))]
}

#' Stamped `hal-*` folders in `dest` that hal no longer ships
#' @keywords internal
#' @noRd
.hal_stale_skills <- function(dest, bundled) {
  stamped <- .hal_stamped_skills(dest)
  stamped[!basename(stamped) %in% basename(bundled)]
}

#' Does `target` exist without hal's stamp (someone else's folder)?
#' @keywords internal
#' @noRd
.hal_not_ours <- function(target) {
  dir.exists(target) && !file.exists(file.path(target, HAL_SKILLS_STAMP))
}

#' Content hash of a skill directory: every file's relative path and MD5
#'
#' Hidden files count (they are copied too); the stamp does not. File order is
#' locale-independent (radix), so the same skill hashes the same in every
#' session.
#' @keywords internal
#' @noRd
.hal_skill_hash <- function(skill_dir) {
  files <- list.files(skill_dir, recursive = TRUE, full.names = TRUE,
                      all.files = TRUE, no.. = TRUE)
  files <- sort(files[basename(files) != HAL_SKILLS_STAMP], method = "radix")
  if (!length(files)) return("empty")
  rel <- substring(files, nchar(skill_dir) + 2L)
  sums <- unname(tools::md5sum(files))
  tmp <- tempfile("hal_skill_hash_")
  on.exit(unlink(tmp), add = TRUE)
  writeLines(paste(rel, sums, sep = "\t"), tmp)
  unname(tools::md5sum(tmp))
}

#' Hash recorded in a deployed skill's stamp, or NA
#' @keywords internal
#' @noRd
.hal_deployed_hash <- function(target) {
  stamp <- file.path(target, HAL_SKILLS_STAMP)
  if (!file.exists(stamp)) return(NA_character_)
  ln <- readLines(stamp, warn = FALSE)
  if (length(ln) >= 2L) ln[2] else NA_character_
}

#' Copy one skill's files; TRUE only when every file copied
#'
#' file.copy() reports per-file success instead of erroring. Separate so
#' tests can simulate a failed copy.
#' @keywords internal
#' @noRd
.hal_copy_skill <- function(skill, target) {
  copied <- file.copy(list.files(skill, full.names = TRUE, all.files = TRUE,
                                 no.. = TRUE),
                      target, recursive = TRUE)
  length(copied) > 0L && all(copied)
}

#' Resolve a leading `~` against the real user profile
#'
#' RStudio and Positron can point R's `~` at a OneDrive-redirected Documents
#' folder on Windows. Posit Assistant is a separate process and resolves `~`
#' against the real profile (`USERPROFILE`), so `path.expand()` could deploy
#' skills where Assistant never looks.
#' @keywords internal
#' @noRd
.hal_skills_expand_dest <- function(dest) {
  if (!startsWith(dest, "~")) return(dest)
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
