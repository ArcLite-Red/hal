# Contributing to hal

This is how to propose a change to hal. It is written for human contributors
and for AI coding assistants alike. Assistants are a primary audience twice
over: they help develop hal, and the model inside hal reads hal's own help
pages through the `hal_help` tool. The documentation rules below are
load-bearing, not cosmetic.

For a general introduction to contributing to R packages, see the
[tidyverse development guide](https://www.tidyverse.org/contribute/).

## Small fixes

Typos and small documentation fixes can go straight to a pull request. Edit
the **roxygen comment in the `.R` file**, never the generated `.Rd` file in
`man/`: `man/` is rebuilt by `roxygen2::roxygenise()` and hand edits are lost.

## Bigger changes

Open an issue first so we can agree the problem is worth solving. For a bug,
include a minimal [reprex](https://reprex.tidyverse.org/articles/reprex-dos-and-donts.html),
the backend you use, and the output of `hal_status()`.

### Pull request steps

1. Branch off `main` with a short descriptive name.
2. Confirm a clean baseline before changing anything: `devtools::test()`.
3. Make the change through the fix procedure below.
4. If you touched any roxygen comment, run `roxygen2::roxygenise()` and commit
   `man/` and `NAMESPACE` with the source.
5. Add a bullet to `NEWS.md` for anything a user would notice.
6. Bump the development version once per PR with
   `usethis::use_version("dev")` (`0.1.4.9000`, `0.1.4.9001`, ...), so every
   build can be told apart from the one before it. The `version-bumped` check
   fails until the version is higher than `main`'s.
7. Open the PR. The title says what changed; the body links the issue.
8. Before merging, have the diff reviewed by something that did not write it:
   Copilot code review, `/code-review`, or a fresh assistant session. Check
   each finding against the source before acting on it.

Do not commit unless asked, and never push without being asked.

### Code style

- Follow the [tidyverse style guide](https://style.tidyverse.org).
- hal supports **R >= 4.1**. Use the base pipe `|>` and `\(x)` lambdas, but
  nothing newer: no `_` pipe placeholder (R 4.2) and no base `%||%`
  (R 4.4; hal imports it from rlang).
- hal keeps its dependencies small (cli, curl, jsonlite, processx, R6, rlang).
  Adding an `Imports` entry needs a reason in the PR.
- Errors use `cli::cli_abort()` with a `class`, so callers can catch them.
  Messages use `cli::`. `cat()` is for rendering model output only
  (`R/output.R`).
- Documentation is [roxygen2](https://roxygen2.r-lib.org) with Markdown.
  Tests are [testthat](https://testthat.r-lib.org), edition 3.
- Put code, flags, and paths in backticks. In roxygen this matters: Rd turns
  `--` into an en-dash, so a bare `--model` renders one hyphen short.
- Commits made with an AI assistant carry a `Co-Authored-By:` trailer naming
  the model.

## CRAN rules that shape the code

hal is on CRAN, which constrains what the package may do on a user's machine.

- **No files outside `tempdir()`** unless the user calls a function whose
  only job is to write them, as `hal_install_bridge()` does. A function that
  edits another tool's settings shows what it will change and asks first in an
  interactive session; in a non-interactive one it requires an explicit path.
  Nothing writes or prompts on load or attach, unless the user has opted in
  with an option that is off by default (such as `hal.auto_update_skills`).
- **No network, CLI, or model calls in tests or examples.** Tests run against
  the mock CLIs in `inst/mock-cli/`; tests that spawn subprocesses call
  `testthat::skip_on_cran()`. Examples that need a real backend go in
  `\dontrun{}`.
- **External tools are optional at run time.** A missing CLI or bridge is a
  clear, classed error with the next step, never a failure at install or load.

## Safety boundaries

hal runs model-generated R code by design, so a few paths must never be
bypassed. When you add a new way to send text to a model or run code, route
it through the same gates:

- Outbound text: `.hal_scan_outbound()` (credential scanner).
- Code execution: `.hal_check_eval_denylist()` then `.hal_eval_with_timeout()`.
- Tool calls on backends without a native permission request: the client's
  permission policy (see `HalClientVSCode`'s `authorize()`).

Report suspected bypasses privately (see `SECURITY.md`), not in an issue.

## Backends

Each backend is an R6 client built by `.hal_make_client()` (`R/backend.R`)
and exposes the same public methods: `start`, `stop`, `handshake`,
`new_session`, `register_tools`, `switch_model`, `set_mode`,
`get_session_id`, `swap_session`, `restore_session`, `set_ipc`, `cancel`,
`is_alive`, `read_stderr`, and `prompt` (which returns a `hal_response`). A
new backend implements all of them, and a method that does not apply is a
documented no-op, not a missing method.

## Documenting a function so a model can use it

Roxygen is the single source of truth for what a function is and when to
reach for it. A copy of a signature anywhere else is a copy nothing keeps in
sync. A model needs five things from a help page, and each maps to a tag:

1. **Discovery: `@family`.** Every export carries a `@family` named after its
   `_pkgdown.yml` reference section, in the plural (`"conversation
   functions"`). roxygen then writes cross-links on every member's page, so a
   model that lands on one function sees its neighbours.
2. **Selection: `@seealso`.** Only for "you probably wanted this instead",
   with a reason. Family membership is already covered.
3. **Invocation: `@param` and `@examples`.** An argument that changes the
   result gets its own `@param` line, with its default and what changes when
   you set it. Never group decision-bearing arguments under a vague label.
   Examples never show only the bare minimal call when there are meaningful
   options.
4. **Interpretation: `@return`, and `@details` when needed.** Name the
   returned fields and which appear only under some argument. Add `@details`
   only when the caller faces a choice the signature hides, a safety or cost
   limit, or an easy mix-up with a neighbour.
5. **Boundary: `@section What this does not decide:`.** A named section,
   where the function reports and the user or model judges.

Two habits make output trustworthy to a model:

- **Say which path ran.** When a call falls back (another model, another
  backend, a denied tool), the result or a message records it. A model
  reports what it asked for unless the output says what happened.
- **Describe a label by its rule.** A computed status states the condition
  that produced it, not a verdict about what it means.

Safety facts (what is sent to the backend, what `eval_r` refuses, what needs
permission) belong on the help pages `hal_help` serves, not only in
`vignette("safety")` or `dev/`. `data-raw/build_help.R` builds the bundle in
`inst/help_text.rds` from every export that has a man page, except the R6
generators and low-level wrappers listed in its `omit`. Rebuild it with
`Rscript data-raw/build_help.R` after any roxygen change to an export:
`tests/testthat/test-help-bundle.R` fails when the bundle is stale or missing
an export.

### Adding an export

`pkgdown::build_reference_index()` fails when an exported topic is missing
from `_pkgdown.yml`. `R CMD check` does not notice, but
`tests/testthat/test-pkgdown-index.R` does, and `test-docs-intent.R` checks
that each `@family` matches its section. After adding an `@export`:

1. `roxygen2::roxygenise()`.
2. Add the topic to the right `reference:` section of `_pkgdown.yml`.
3. Add a `@family` matching that section.
4. Rebuild the help bundle with `Rscript data-raw/build_help.R`. The new
   export is picked up automatically; add it to `omit` there (and to the
   matching allowlist in `test-help-bundle.R`) only if the model should not
   see it.
5. Verify with `pkgdown:::build_reference_index(pkgdown::as_pkgdown("."))`.

## The fix procedure

Two habits cause most regressions: trusting a description of the code over
the code, and rewriting a working block when an addition would do.

1. **State the claim as one falsifiable sentence, then prove it from the
   source.** Quote the lines. Don't assert a count or a behaviour without a
   search or read behind it.
2. **Find why the defect exists before choosing the fix.** Trace it
   (`git log -S`, `git blame`). An error that explains a bad default is weaker
   than a default that cannot fail. Say what the fix removes, not only what it
   adds.
3. **Make the smallest change that closes the gap.** Where it goes, in order
   of preference: roxygen (the behaviour was not discoverable), then a
   mechanism (a guard, a classed error, a test), then prose in a guide.
4. **Before adding a rule to a guide, grep for it.** If it is already there,
   repeating it is not the fix.
5. **Write a test that fails on current behaviour first**, then make it pass.
   This applies to documentation too.
6. **Verify, then stop.**
   - Full suite: `devtools::test()`; `devtools::check()` for anything
     nontrivial.
   - Break the input on purpose and watch the test fail. A check that cannot
     fail is not evidence.
   - Take edge cases from the inputs: for each argument, missing, empty,
     partly filled, and given.
   - Match conditions by class, not message text. cli wraps messages at the
     console width.
7. **One item at a time**, with the problem and the proposed fix agreed before
   coding.

## Testing

- Tests run offline against the mock CLIs in `inst/mock-cli/`
  (`mock_copilot.R`, `mock_claude.R`) through the helpers in
  `tests/testthat/helper-*.R`. Add a mock scenario rather than calling a real
  backend.
- Use `withr::local_*()` for options, files, and directories; never
  `setwd()`.
- The mocks cannot notice when the real CLIs change. The weekly `canary`
  workflow checks that they still install and that hal still finds them.
  Before a release, run `hal_models()` on each backend locally, since model
  ids change without notice.

## Test passes

A test pass is a recorded session in which an assistant uses hal on a real
task. Passes find what unit tests cannot: features the model never
discovered, failures that printed nothing, and help pages that misled.

- Keep each pass in `test_pass_results/<label>/`: the transcript and the files
  it produced. The folder is gitignored and build-ignored. Never edit a
  transcript, and never commit anything from one.
- Review a pass in a session that did not write the changes under test.
- Give each problem exactly one cause: hal code, hal documentation, the
  backend CLI or editor, the model's own judgment, or conflicting
  instructions. Only the first two are hal defects.
- Record the same measures every pass: turns to the first correct result,
  user turns that corrected the assistant, capabilities found only by reading
  source, and helpers written by hand that hal already provides.
- Log findings in `test_pass_results/REVIEW_LOG.md`, and count a pattern
  across passes before calling it recurring.

## Releasing to CRAN

1. Start from an up-to-date `main` with a clean `devtools::check()`.
2. Run `hal_models()` on each backend and update any stale default model ids.
3. Check on win-builder: `devtools::check_win_devel()`.
4. Set the release version (`usethis::use_version("patch")`, or `"minor"`),
   turn the NEWS heading into that version, and update `cran-comments.md`.
5. Submit with `devtools::submit_cran()`.
6. After CRAN accepts: tag and create the GitHub release
   (`usethis::use_github_release()`), then return to a development version
   with `usethis::use_dev_version()`.
