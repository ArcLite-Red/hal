# ==============================================================================
# hal_setup -- Guided CLI installation and verification
# ==============================================================================

#' Set up hal for your environment
#'
#' Interactive helper that walks through a backend's prerequisites:
#'
#' - **GitHub Copilot** (the default, in every IDE including Positron):
#'   installs the GitHub Copilot CLI (`gh copilot` extension preferred, npm
#'   `@github/copilot` fallback).
#' - **Claude Code**: verifies the `claude` CLI and points at the download
#'   and one-time sign-in. hal does not install this one for you: Claude
#'   Code's sign-in is an interactive browser flow, and installing it via
#'   npm yields a shim whose output is unreliable when driven from R.
#'
#' - **vscode** (deprecated): installs the hal-bridge extension in
#'   Positron. Positron 2026.12 removed the bundled Copilot Chat, so this
#'   backend has no Copilot models there; it warns once per session and will
#'   be removed in a future release.
#'
#' Pass `backend = "claude"` to check the Claude Code CLI instead.
#'
#' @section Signing in to Copilot:
#' hal never handles your GitHub token; the Copilot CLI signs itself in. It
#' uses the first of these that is set: the `COPILOT_GITHUB_TOKEN`,
#' `GH_TOKEN` or `GITHUB_TOKEN` environment variable, then the sign-in saved
#' by `copilot login`, then your GitHub CLI sign-in (`gh auth login`). So if
#' you already use `gh`, no separate login is needed, unless gh itself was
#' signed in with a classic token (`gh auth login --with-token`), which hal
#' cannot see.
#'
#' The CLI does not accept classic personal access tokens (`ghp_...`), and a
#' token variable overrides `copilot login`. A classic token kept in one of
#' those variables (for example in `.Renviron`) therefore breaks Copilot
#' even after you sign in. `hal_setup()` and [hal_status()] warn about this
#' and name the variable. `GITHUB_PAT`, the name usethis and gitcreds use,
#' is not read by the Copilot CLI.
#'
#' @param force Logical; re-run setup even if the backend is already ready.
#' @param quiet Logical; suppress progress messages.
#' @param backend Optional backend override (`"copilot"`, `"claude"`, or the
#'   deprecated `"vscode"`). When `NULL`, uses the configured backend
#'   (`copilot` unless set; see [hal_configure()]).
#'
#' @return Invisibly `TRUE` if the backend transport is available after
#'   setup, `FALSE` otherwise.
#'
#' @seealso [hal_available()], [hal_install_bridge()],
#'   [hal_bridge_status()], [hal_models()]
#'
#' @family setup functions
#' @export
#' @examples
#' \dontrun{
#' hal_setup()                          # the configured backend (copilot by default)
#' hal_setup(backend = "copilot")       # force the Copilot CLI path
#' hal_setup(backend = "claude")        # check the Claude Code CLI
#' }
hal_setup <- function(force = FALSE, quiet = FALSE, backend = NULL) {

  # Resolve which backend we're setting up; honors an explicit override.
  b <- .hal_backend(backend)

  if (identical(b, "vscode")) {
    .hal_warn_vscode_deprecated()
    return(.hal_setup_positron(force = force, quiet = quiet))
  }

  if (identical(b, "claude")) {
    return(.hal_setup_claude(force = force, quiet = quiet))
  }

  # Step 0: Already installed?
  if (!force && hal_available(backend = b)) {
    cli::cli_alert_success("Copilot CLI is already installed and working.")
    version <- .hal_cli_version()
    if (!is.null(version)) {
      cli::cli_alert_info("Version: {version}")
    }
    cli::cli_alert_info("Run {.code hal_setup(force = TRUE)} to reinstall.")
    .hal_warn_copilot_token()
    return(invisible(TRUE))
  }

  cli::cli_h1("hal setup")

  # ---- Path A: GitHub CLI (gh copilot) -- preferred, no Node.js needed ----

  gh_path <- Sys.which("gh")

  if (nzchar(gh_path)) {
    if (!quiet) cli::cli_alert_success("GitHub CLI found: {.path {gh_path}}")

    # Check if copilot extension is installed
    has_copilot <- .gh_has_copilot(gh_path)

    if (!has_copilot) {
      if (!quiet) cli::cli_alert_info("Installing the {.pkg gh-copilot} extension...")
      ext_result <- tryCatch(
        processx::run(
          as.character(gh_path),
          c("extension", "install", "github/gh-copilot"),
          error_on_status = FALSE,
          timeout = 120
        ),
        error = function(e) list(status = 1L, stderr = e$message)
      )
      if (ext_result$status != 0L) {
        stderr <- trimws(ext_result$stderr %||% "")
        if (!quiet) {
          cli::cli_alert_warning("Extension install failed.")
          if (nzchar(stderr)) cli::cli_alert_warning("Output: {stderr}")
          cli::cli_alert_info("Try manually: {.code gh extension install github/gh-copilot}")
        }
      } else {
        has_copilot <- .gh_has_copilot(gh_path)
      }
    }

    if (has_copilot) {
      if (!quiet) cli::cli_alert_success("gh copilot is available.")
      return(.hal_setup_finish(quiet))
    }
  }

  # ---- Path B: Standalone npm install -- fallback, requires Node.js ----

  npm <- Sys.which("npm")
  node <- Sys.which("node")

  if (nzchar(npm) && nzchar(node)) {
    node_version <- tryCatch(
      trimws(processx::run("node", "--version", error_on_status = FALSE)$stdout),
      error = function(e) "unknown"
    )
    if (!quiet) cli::cli_alert_success("Node.js found: {node_version}")
    if (!quiet) cli::cli_alert_info("Installing the Copilot CLI via npm...")

    install_result <- tryCatch(
      processx::run(
        as.character(npm),
        c("install", "-g", "@github/copilot"),
        error_on_status = FALSE,
        timeout = 120
      ),
      error = function(e) list(status = 1L, stderr = e$message)
    )

    if (install_result$status == 0L) {
      if (!quiet) cli::cli_alert_success("Copilot CLI installed via npm.")

      if (!hal_available(backend = "copilot")) {
        cli::cli_alert_warning(
          "CLI installed but not found on PATH. You may need to restart your IDE."
        )
        npm_bin <- tryCatch(
          trimws(processx::run(as.character(npm), c("bin", "-g"),
                               error_on_status = FALSE)$stdout),
          error = function(e) ""
        )
        if (nzchar(npm_bin)) {
          cli::cli_alert_info("npm global bin: {.path {npm_bin}}")
          cli::cli_alert_info("Make sure this directory is on your PATH.")
        }
        return(invisible(FALSE))
      }

      return(.hal_setup_finish(quiet))
    }

    # npm failed
    stderr <- trimws(install_result$stderr %||% "")
    if (!quiet) {
      cli::cli_alert_warning("npm install failed.")
      if (nzchar(stderr)) cli::cli_alert_warning("npm output: {stderr}")
    }
  }

  # ---- Neither path available ----

  cli::cli_alert_danger("No installation method available.")
  claude_hint <- .hal_claude_hint()
  if (length(claude_hint)) cli::cli_bullets(claude_hint)
  cli::cli_alert_info("Install one of the following, then run {.code hal_setup()} again:")
  if (.Platform$OS.type == "windows") {
    cli::cli_bullets(c(
      "i" = "GitHub CLI (recommended, no Node.js needed):",
      " " = "  {.code winget install GitHub.cli}",
      " " = "  then: {.code gh extension install github/gh-copilot}",
      "i" = "Or Node.js (for standalone Copilot CLI):",
      " " = "  {.code winget install OpenJS.NodeJS}"
    ))
  } else if (Sys.info()[["sysname"]] == "Darwin") {
    cli::cli_bullets(c(
      "i" = "GitHub CLI (recommended, no Node.js needed):",
      " " = "  {.code brew install gh}",
      " " = "  then: {.code gh extension install github/gh-copilot}",
      "i" = "Or Node.js (for standalone Copilot CLI):",
      " " = "  {.code brew install node}"
    ))
  } else {
    cli::cli_bullets(c(
      "i" = "GitHub CLI (recommended, no Node.js needed):",
      " " = "  {.url https://cli.github.com}",
      " " = "  then: {.code gh extension install github/gh-copilot}",
      "i" = "Or Node.js (for standalone Copilot CLI):",
      " " = "  {.code sudo apt install nodejs npm}  (Debian/Ubuntu)",
      " " = "  {.code sudo dnf install nodejs npm}  (Fedora)"
    ))
  }
  cli::cli_alert_warning("Restart your IDE (Positron/RStudio) after installing.")
  return(invisible(FALSE))
}


# -- Setup helpers -------------------------------------------------------------

#' Which token variable makes the Copilot CLI reject its sign-in, if any
#'
#' The Copilot CLI reads COPILOT_GITHUB_TOKEN, then GH_TOKEN, then
#' GITHUB_TOKEN, and the first one set overrides a `copilot login`. It does
#' not accept classic personal access tokens (`ghp_`), so a classic token
#' there breaks sign-in with no hint why. Looks only at the prefix; the
#' token is never printed or sent.
#' @return The variable's name, or `NULL`.
#' @keywords internal
#' @noRd
.hal_copilot_token_problem <- function() {
  for (var in c("COPILOT_GITHUB_TOKEN", "GH_TOKEN", "GITHUB_TOKEN")) {
    value <- Sys.getenv(var, "")
    if (nzchar(value)) {
      return(if (startsWith(trimws(value), "ghp_")) var else NULL)
    }
  }
  NULL
}

#' The fix for .hal_copilot_token_problem(), as a next step
#' @keywords internal
#' @noRd
.hal_copilot_token_fix <- function(var) {
  sprintf(
    "Remove the classic token from %s (in .Renviron via usethis::edit_r_environ(), or your system environment), or set COPILOT_GITHUB_TOKEN to a fine-grained token with the Copilot Requests permission; then restart R",
    var
  )
}

#' Warn about a classic token that overrides the Copilot sign-in
#' @return Invisibly, the variable's name or `NULL`.
#' @keywords internal
#' @noRd
.hal_warn_copilot_token <- function() {
  var <- .hal_copilot_token_problem()
  if (!is.null(var)) {
    cli::cli_alert_warning(
      "{.envvar {var}} holds a classic GitHub token ({.val ghp_...}). The Copilot CLI rejects classic tokens, and this variable overrides your Copilot sign-in."
    )
    fix <- .hal_copilot_token_fix(var)
    cli::cli_alert_info("Fix: {.code {fix}}")
  }
  invisible(var)
}

#' Check if gh has the copilot extension
#' @param gh_path Path to the gh binary.
#' @return Logical.
#' @noRd
.gh_has_copilot <- function(gh_path) {
  check <- tryCatch(
    processx::run(as.character(gh_path), c("copilot", "--", "--version"),
                  timeout = 10, error_on_status = FALSE),
    error = function(e) list(status = 1L)
  )
  check$status == 0L
}

#' Finish setup: verify, show version, run auth
#' @param quiet Suppress messages.
#' @return Invisibly TRUE/FALSE.
#' @noRd
.hal_setup_finish <- function(quiet) {
  # Verify the Copilot CLI just set up, not whichever backend is configured.
  if (!hal_available(backend = "copilot")) {
    cli::cli_alert_warning(
      "CLI reports ready but verification failed. Restart your IDE and try again."
    )
    return(invisible(FALSE))
  }

  version <- .hal_cli_version()
  if (!quiet && !is.null(version)) {
    cli::cli_alert_success("Copilot CLI verified: {version}")
  }

  # Authentication
  if (!quiet) {
    cli::cli_h2("Authentication")
    cli_info <- tryCatch(find_hal_cli(), error = function(e) NULL)
    gh_path <- !is.null(cli_info) && length(cli_info$prefix_args) > 0
    if (gh_path) {
      cli::cli_alert_info(
        "Run {.code gh auth login} in your terminal to authenticate with GitHub."
      )
    } else {
      cli::cli_alert_info(
        "Run {.code copilot login} in your terminal to authenticate with GitHub."
      )
    }
    cli::cli_bullets(c(
      "i" = "This opens a browser for GitHub device flow authentication.",
      "i" = "You need a GitHub Copilot subscription (Free tier works).",
      "i" = "After login, credentials are cached automatically.",
      if (!gh_path) c("i" = "Already signed in with {.code gh auth login}? The Copilot CLI uses that too; see {.code ?hal_setup}.")
    ))
  }
  # Not tied to `quiet`: a sign-in that cannot work is always worth saying.
  .hal_warn_copilot_token()

  # Offer to run login interactively
  if (interactive()) {
    cli_info <- tryCatch(find_hal_cli(), error = function(e) NULL)
    if (!is.null(cli_info)) {
      # Build the login command based on which CLI we found
      if (length(cli_info$prefix_args) > 0) {
        login_prompt <- "Run `gh auth login` now? (y/n): "
        login_args <- c("auth", "login")
        login_cmd <- cli_info$command
      } else {
        login_prompt <- "Run `copilot login` now? (y/n): "
        login_args <- c(cli_info$prefix_args, "login")
        login_cmd <- cli_info$command
      }

      run_login <- tryCatch(
        {
          response <- readline(login_prompt)
          tolower(trimws(response)) %in% c("y", "yes")
        },
        error = function(e) FALSE
      )
      if (run_login) {
        cli::cli_alert_info("Follow the prompts in your browser.")
        tryCatch(
          processx::run(
            login_cmd, login_args,
            echo = TRUE, spinner = TRUE,
            timeout = 120, error_on_status = FALSE
          ),
          error = function(e) {
            cli::cli_alert_warning("Login process error: {e$message}")
          }
        )
      }
    }
  }

  if (!quiet) {
    cli::cli_h2("Ready")
    cli::cli_alert_success("Setup complete. Try: {.code hal(\"Hello!\")}")
  }

  invisible(TRUE)
}


# ==============================================================================
# Claude branch -- Claude Code CLI setup
# ==============================================================================

#' Set up the Claude Code backend
#'
#' Detect-and-instruct rather than auto-install, unlike the Copilot path.
#' Two reasons: Claude Code's sign-in is an interactive OAuth flow that cannot
#' be driven from R, and installing it through npm yields the `.cmd` shim
#' whose stdio gets dropped under processx -- the exact problem
#' `.hal_prefer_native_claude()` exists to route around. Pointing users at the
#' native installer avoids manufacturing that situation.
#'
#' @param force Re-check even if the CLI already reports as working.
#' @param quiet Suppress progress messages.
#' @return Invisibly `TRUE` if the CLI is present and runnable.
#' @noRd
.hal_setup_claude <- function(force = FALSE, quiet = FALSE) {
  if (!force && hal_available(backend = "claude")) {
    cli::cli_alert_success("Claude Code CLI is already installed and working.")
    version <- .hal_claude_cli_version()
    if (!is.null(version)) cli::cli_alert_info("Version: {version}")
    if (!quiet) {
      cli::cli_alert_info(
        "Select it with {.code hal_configure(backend = \"claude\")}."
      )
      cli::cli_alert_info("Run {.code hal_setup(force = TRUE)} to re-check.")
    }
    return(invisible(TRUE))
  }

  if (!quiet) cli::cli_h1("hal setup (Claude Code)")

  info <- tryCatch(find_claude_cli(), error = function(e) NULL)
  if (is.null(info)) {
    cli::cli_alert_danger("Claude Code CLI not found.")
    .hal_claude_install_hint()
    return(invisible(FALSE))
  }

  if (!quiet) cli::cli_alert_success("Found: {.path {info$command}}")

  version <- .hal_claude_cli_version()
  if (is.null(version)) {
    cli::cli_alert_warning(
      "The {.code claude} binary was found but did not report a version."
    )
    cli::cli_bullets(c(
      "i" = "Run {.code claude --version} in a terminal to see the error.",
      "i" = "If it asks you to sign in, run {.code claude} once and complete OAuth."
    ))
    return(invisible(FALSE))
  }

  if (!quiet) cli::cli_alert_success("Claude Code CLI verified: {version}")

  # Sign-in cannot be probed from here: `claude --version` succeeds whether or
  # not OAuth has been completed. Surface it as a reminder instead of a check.
  if (!quiet) {
    cli::cli_h2("Authentication")
    cli::cli_bullets(c(
      "i" = "hal reuses your existing Claude.ai subscription sign-in.",
      "i" = "Not signed in yet? Run {.code claude} in a terminal once and complete the browser flow.",
      "i" = "hal cannot verify sign-in from R -- the first {.code hal()} call will surface an auth error if it is missing."
    ))

    cli::cli_h2("Ready")
    cli::cli_alert_info(
      "Select the backend: {.code hal_configure(backend = \"claude\")}"
    )
    cli::cli_alert_success("Then try: {.code hal(\"Hello!\")}")
  }

  invisible(TRUE)
}

#' Platform-appropriate Claude Code install instructions.
#' @return Invisibly `NULL`, called for its side effect.
#' @noRd
.hal_claude_install_hint <- function() {
  cli::cli_alert_info(
    "Install Claude Code, then run {.code hal_setup(backend = \"claude\")} again:"
  )
  cli::cli_bullets(c(
    "i" = "Download: {.url https://claude.ai/download}",
    "i" = "Then run {.code claude} once in a terminal to complete sign-in."
  ))
  cli::cli_alert_info(
    "Already installed elsewhere? Set {.envvar CLAUDE_CLI_PATH} to the binary."
  )
  cli::cli_alert_warning("Restart your IDE (Positron/RStudio) after installing.")
  invisible(NULL)
}


# ==============================================================================
# Positron branch -- vscode backend setup
# ==============================================================================

#' Positron-specific setup: install the bundled hal-bridge extension.
#'
#' The VSIX ships inside hal at inst/extdata/ -- there is no download and
#' no GitHub CLI involvement. The only external requirement is a Copilot
#' sign-in inside Positron itself, which `vscode.lm` uses for model access;
#' hal cannot verify that from R, so we surface it as a reminder rather
#' than a gate.
#'
#' Steps:
#' 1. Verify Positron context (already done by caller).
#' 2. Install / verify the hal-bridge extension from the bundled VSIX.
#' 3. Remind about the cold restart + Copilot sign-in.
#'
#' @keywords internal
#' @noRd
.hal_setup_positron <- function(force = FALSE, quiet = FALSE) {
  cli::cli_h1("hal setup (Positron)")
  if (!quiet) {
    cli::cli_alert_warning(c(
      "The vscode backend is deprecated: Positron 2026.12 removed Copilot Chat, so {.code vscode.lm} may have no Copilot models.",
      " " = "For GitHub Copilot, use {.code hal_setup(backend = \"copilot\")} instead."
    ))
  }

  # Fast path: bridge already installed and reachable?
  if (!force && hal_available(backend = "vscode")) {
    if (!quiet) cli::cli_alert_success("hal-bridge is installed and running.")
    hal_bridge_status()
    if (!quiet) {
      cli::cli_alert_info(
        "To switch to Copilot: {.code hal_configure(backend = \"copilot\")}"
      )
    }
    return(invisible(TRUE))
  }

  # Offer to install the bridge.
  if (interactive() && !force) {
    response <- tryCatch(
      readline("Install hal-bridge extension now? [Y/n]: "),
      error = function(e) ""
    )
    if (tolower(trimws(response)) %in% c("n", "no")) {
      cli::cli_alert_info(
        "Skipped. Run {.code hal_install_bridge()} when ready."
      )
      return(invisible(FALSE))
    }
  }

  installed <- tryCatch(
    {
      hal_install_bridge(force = isTRUE(force))
      TRUE
    },
    error = function(e) {
      cli::cli_alert_danger("hal-bridge install failed: {conditionMessage(e)}")
      FALSE
    }
  )
  if (!isTRUE(installed)) return(invisible(FALSE))

  cli::cli_h2("Next step")
  cli::cli_bullets(c(
    "i" = "Fully quit Positron and reopen it -- not just 'Reload Window', and not just restarting R. New extensions only load on a cold start.",
    "i" = "Make sure you are signed in to GitHub Copilot in Positron (account menu, lower left). The bridge uses that sign-in for model access -- no API keys, no gh CLI.",
    "i" = "After Positron is back up, verify: {.run hal_bridge_status()}",
    "i" = "Then try:  {.code hal('Hello!')}"
  ))
  invisible(TRUE)
}


#' Get the Claude Code CLI version string
#' @return Character string or NULL.
#' @noRd
.hal_claude_cli_version <- function() {
  tryCatch({
    info <- find_claude_cli()
    result <- processx::run(info$command, "--version",
                            timeout = 10, error_on_status = FALSE)
    if (result$status != 0L) return(NULL)
    ver <- trimws(result$stdout)
    if (!grepl("[0-9]", ver)) return(NULL)
    ver
  }, error = function(e) NULL)
}


#' Get the Copilot CLI version string
#' @return Character string or NULL.
#' @noRd
.hal_cli_version <- function() {
  tryCatch({
    info <- find_hal_cli()
    args <- c(info$prefix_args, "--version")
    result <- processx::run(info$command, args,
                            timeout = 10, error_on_status = FALSE)
    if (result$status != 0L) return(NULL)
    ver <- trimws(result$stdout)
    # Sanity check: a version string should contain at least one digit
    if (!grepl("[0-9]", ver)) return(NULL)
    ver
  }, error = function(e) NULL)
}
