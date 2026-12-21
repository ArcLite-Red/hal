# cran-comments

## Submission

This is a new submission (hal 0.1.4).

## Test environments

- local: Windows 11, R 4.x (release)
- GitHub Actions: ubuntu-latest (R release), ubuntu-latest (R devel),
  ubuntu-latest (R oldrel-1), windows-latest (R release),
  macos-latest (R release)
- win-builder: R devel (2026-09-21 r90579 ucrt)

## R CMD check results

0 errors | 0 warnings | 1 note

- This is a new submission.
- Possibly misspelled words in DESCRIPTION: "agentic" and "stateful" are
  correct technical terms ("agentic" = AI tools that take actions such as
  running code, not just generate text; "stateful" = keeps conversation
  state between calls).

## Notes for reviewers

- **External CLIs are optional runtime dependencies, not build/check
  dependencies.** hal is an interface to locally installed coding-agent
  command line interfaces ('GitHub Copilot', 'Claude Code'). None are
  required to install, check, or test the package: the test suite runs
  fully offline against mock CLIs implemented in R (shipped in `inst/mock-cli/`), and tests
  that spawn mock subprocesses are additionally `skip_on_cran()`.
  Examples that would invoke a real CLI or model are wrapped in
  `\dontrun{}` for the same reason (they require third-party tools,
  authentication, and network access, and would incur costs).

- **Defunct exports**: `hal_install_bridge()` and `hal_bridge_status()`
  belonged to a backend that used an editor extension bundled with hal 0.1.4
  (`inst/extdata/hal-bridge-0.1.4.vsix`). The IDE it targeted stopped
  providing the models it relied on, so the backend and the bundled file
  were removed. The two functions remain as `.Defunct()` stubs that stop
  with a message pointing to the replacement, so existing scripts get an
  explanation rather than "could not find function".

- **File writes**: hal's own code writes only to `tempfile()`/`tempdir()`,
  during checks and tests and at run time, with one exception the user
  calls for: `hal_install_skills()` copies hal's skill files into another
  tool's skills folder, to the `dest` the user passes, or, when `dest` is
  left out, to the default folder after asking in an interactive session
  (it errors in a non-interactive one). Separately, `hal()` and `hal_do()`
  drive a coding agent at the user's request; the agent's file edits are
  governed by the user's `permission_policy` (see `?hal_configure`).
  (Earlier versions could also offer to create a `hal.md` file in the
  working directory; that feature was removed.)

- **Subprocesses**: runtime operation spawns the user's locally installed
  CLI via 'processx'. On CRAN machines no subprocess is ever spawned
  (guards described above).
