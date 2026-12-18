# ==============================================================================
# Posit Assistant skills: install, and an ask-first update check on attach
# ==============================================================================
#
# hal ships Posit Assistant skills under inst/skills/. Posit Assistant finds
# skills only in its own directories (by default ~/.posit/assistant/skills/),
# never in the R library, so they have to be copied there. hal never does that
# without permission: hal_install_skills() asks first in an interactive session
# and needs an explicit `dest` otherwise, and the attach-time check
# (.hal_check_skills_on_attach) only ever asks, and only when hal's skills are
# already installed and out of date. Adapted from daisy's skills-install.R.

HAL_SKILLS_DEST <- "~/.posit/assistant/skills"

# Name of the stamp file written into each deployed skill: hal version (line 1,
# informational) and the content hash of the skill source (line 2, the key).
HAL_SKILLS_STAMP <- ".hal-version"

# Session state for the attach-time check (asked at most once per session).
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
#' called this function, and only after a yes:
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
#' again is cheap. A `hal-*` skill that hal deployed earlier but no longer
#' ships is removed; skills without hal's stamp are never touched. Posit
#' Assistant picks up new or updated skills in your next conversation (start
#' one with `/new`).
#'
#' When hal is attached in an interactive session and its skills are installed
#' in `~/.posit/assistant/skills/` but out of date, hal asks once per R session
#' whether to update them. It says nothing when they were never installed or
#' are current. `options(hal.check_skills = FALSE)` turns that check off.
#'
#' @param dest Destination skills directory, or `NULL` (the default) for
#'   `~/.posit/assistant/skills/`, which needs an interactive yes. A leading `~`
#'   is resolved against your real user profile, as Posit Assistant does.
#' @param force Copy every skill even when the deployed copy already matches.
#'   Default `FALSE`.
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

#' Ask whether to update out-of-date skills, at most once per session
#'
#' Called from .onAttach. Interactive sessions only; silent unless hal's skills
#' are installed in the default directory and out of date; never writes
#' without a yes; never errors (a failure here must not break attach).
#' @keywords internal
#' @noRd
.hal_check_skills_on_attach <- function() {
  if (!.hal_skills_interactive()) return(invisible(FALSE))
  if (isFALSE(getOption("hal.check_skills", TRUE))) return(invisible(FALSE))
  if (isTRUE(.hal_skills_env$asked)) return(invisible(FALSE))
  tryCatch({
    state <- .hal_skills_state()
    if (!isTRUE(state$out_of_date)) return(invisible(FALSE))
    .hal_skills_env$asked <- TRUE
    changed <- c(state$outdated, state$stale)
    ok <- .hal_skills_ask(sprintf(
      "hal's Posit Assistant skills in %s are out of date (%s). Update them now?",
      state$dest, paste(changed, collapse = ", ")
    ))
    if (ok) .hal_sync_skills(dest = HAL_SKILLS_DEST, startup = TRUE)
    invisible(ok)
  }, error = function(e) invisible(FALSE))
}

#' What is deployed in `dest`, compared with what hal ships
#'
#' @return A list: `dest` (expanded), `installed` (any stamped `hal-*` skill
#'   present), `outdated` (bundled skills whose deployed hash differs or that
#'   are missing), `stale` (stamped `hal-*` skills hal no longer ships), and
#'   `out_of_date` (`installed` and anything outdated or stale).
#' @keywords internal
#' @noRd
.hal_skills_state <- function(dest = HAL_SKILLS_DEST,
                              src = system.file("skills", package = "hal")) {
  dest <- .hal_skills_expand_dest(dest)
  bundled <- .hal_bundled_skills(src)
  deployed <- if (dir.exists(dest)) list.dirs(dest, recursive = FALSE) else character()
  stamped <- deployed[startsWith(basename(deployed), "hal-") &
                        file.exists(file.path(deployed, HAL_SKILLS_STAMP))]
  outdated <- character()
  for (skill in bundled) {
    if (!identical(.hal_deployed_hash(file.path(dest, basename(skill))),
                   .hal_skill_hash(skill))) {
      outdated <- c(outdated, basename(skill))
    }
  }
  stale <- setdiff(basename(stamped), basename(bundled))
  installed <- length(stamped) > 0L
  list(
    dest = dest,
    installed = installed,
    outdated = outdated,
    stale = stale,
    out_of_date = installed && length(c(outdated, stale)) > 0L
  )
}

# ------------------------------------------------------------------------------
# Sync worker
# ------------------------------------------------------------------------------

#' Copy changed skills into `dest`, then prune stale stamped `hal-*` skills
#'
#' @param startup Report through packageStartupMessage() (attach) rather than
#'   message().
#' @param src Source skills directory; overridable for tests.
#' @return Invisibly, the skill directories written.
#' @keywords internal
#' @noRd
.hal_sync_skills <- function(dest = HAL_SKILLS_DEST, force = FALSE,
                             quiet = FALSE, startup = FALSE,
                             src = system.file("skills", package = "hal")) {
  say <- function(msg) {
    if (quiet) return(invisible())
    if (startup) packageStartupMessage(msg) else message(msg)
  }
  ver <- as.character(utils::packageVersion("hal"))
  dest <- .hal_skills_expand_dest(dest)
  bundled <- .hal_bundled_skills(src)
  written <- character()
  failed <- FALSE

  for (skill in bundled) {
    name <- basename(skill)
    target <- file.path(dest, name)
    new_hash <- .hal_skill_hash(skill)
    if (!force && identical(.hal_deployed_hash(target), new_hash)) next

    ok <- tryCatch({
      unlink(target, recursive = TRUE)
      dir.create(target, recursive = TRUE, showWarnings = FALSE)
      # The stamp is written only after a complete copy: a stamp over a
      # partial copy would record it as current, and it would never be
      # retried.
      if (.hal_copy_skill(skill, target)) {
        writeLines(c(ver, new_hash), file.path(target, HAL_SKILLS_STAMP))
        TRUE
      } else {
        cli::cli_warn(c(
          "Could not fully copy skill {.path {name}} to {.path {target}}.",
          "i" = "No stamp written, so the next run retries it."
        ))
        FALSE
      }
    }, error = function(e) FALSE)

    if (isTRUE(ok)) {
      written <- c(written, target)
      say(sprintf("hal: installed Posit Assistant skill '%s' (v%s) -> %s",
                  name, ver, target))
    } else {
      failed <- TRUE
    }
  }

  # Prune a stamped hal-* skill hal no longer ships (after a rename or
  # removal), so it cannot compete with its replacement. Only when every
  # bundled skill is in place: after a failed copy the old one may be the only
  # working copy.
  if (!failed && dir.exists(dest)) {
    deployed <- list.dirs(dest, recursive = FALSE)
    stale <- deployed[startsWith(basename(deployed), "hal-") &
                        !basename(deployed) %in% basename(bundled) &
                        file.exists(file.path(deployed, HAL_SKILLS_STAMP))]
    for (old in stale) {
      if (unlink(old, recursive = TRUE) == 0L) {
        say(sprintf("hal: removed Posit Assistant skill '%s', no longer shipped",
                    basename(old)))
      }
    }
  }

  invisible(written)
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

#' Content hash of a skill directory: every file's relative path and MD5
#' @keywords internal
#' @noRd
.hal_skill_hash <- function(skill_dir) {
  files <- sort(list.files(skill_dir, recursive = TRUE, full.names = TRUE))
  files <- files[basename(files) != HAL_SKILLS_STAMP]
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

# Isolated so tests can mock them.
.hal_skills_interactive <- function() interactive()
.hal_skills_ask <- function(msg) isTRUE(utils::askYesNo(msg, default = FALSE))
