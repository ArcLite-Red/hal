# Copilot review instructions: hal

hal is an R package (on CRAN) that drives coding-agent backends from R: the
GitHub Copilot CLI over ACP, the Claude Code CLI, and a Positron extension
(hal-bridge) over localhost HTTP. It runs model-generated R code in the user's
session behind a governance layer. It supports R >= 4.1 and keeps a small
dependency set: cli, curl, jsonlite, processx, R6, rlang.

Full rationale lives in [`CONTRIBUTING.md`](CONTRIBUTING.md). This file is the
review checklist.

## What to flag

### Safety and CRAN (highest severity)

| Issue | Severity |
|---|---|
| A new path that sends text to a model without `.hal_scan_outbound()` | Blocker |
| A new path that runs code without `.hal_check_eval_denylist()` and `.hal_eval_with_timeout()` | Blocker |
| A tool call executed without the client's permission policy | Blocker |
| A credential, token, or real user data committed | Blocker |
| Writing outside `tempdir()` from anything but an explicit user call | Error: CRAN policy |
| Writing files, prompting, starting processes, or calling the network in `.onLoad()` / `.onAttach()`, other than behind an off-by-default opt-in option | Error: CRAN policy |
| A test or example that needs a real CLI, network, or credentials without `skip_on_cran()` or `\dontrun{}` | Error: CRAN check fails |

### R and package code

| Issue | Severity |
|---|---|
| Unqualified call to a function from an `Imports` package that is not imported in `NAMESPACE` | Error: `R CMD check` fails |
| R features newer than 4.1: the `_` pipe placeholder, base `%||%` | Error: breaks the R 4.1 floor |
| `stop()` / `warning()` in an exported function | Error: use `cli::cli_abort()` / `cli::cli_warn()` |
| `cli::cli_abort()` without a `class` on a condition callers may need to catch | Warning |
| `cat()` / `print()` for messages outside `R/output.R` | Warning: use `cli::` so it can be suppressed |
| `%>%` in new code | Warning: use `\|>` |
| A new `Imports` dependency without a stated reason | Warning |
| `tryCatch()` that turns an error into silence (returns `NULL` or `""` with no message) | Warning: say what failed |
| `setwd()` in tests | Error: use `withr::local_dir()` |
| A new exported function without a test | Warning |
| Asserting on message text instead of condition class | Warning |

### Backends

| Issue | Severity |
|---|---|
| A client missing any shared method (`start`, `stop`, `handshake`, `new_session`, `register_tools`, `switch_model`, `set_mode`, `get_session_id`, `swap_session`, `restore_session`, `set_ipc`, `cancel`, `is_alive`, `read_stderr`, `prompt`) | Error |
| `prompt()` returning anything other than a `hal_response` | Error |
| A hard-coded model id with no fallback when the backend does not offer it | Warning |
| A fallback (model, backend, denied tool) that happens without a message or a record in the result | Warning |

### Documentation

| Issue | Severity |
|---|---|
| Editing `man/*.Rd` by hand | Error: edit the roxygen in `R/` |
| New export missing from `_pkgdown.yml` | Error: the pkgdown build fails |
| New export missing `@return` | Error |
| New export missing `@family` | Warning |
| Grouped `@param` mixing arguments that each change the result | Warning: one line each |
| `@examples` showing only the bare minimal call for a function with meaningful options | Warning |
| Bare `--flag` in roxygen, not in backticks | Warning: Rd renders it one hyphen short |
| Safety behaviour documented only in a vignette or `dev/`, not on the function's help page | Warning: `hal_help` serves help pages only |
| A guide or skill restating a function's arguments | Warning: link to the help page instead |
| User-visible change without a `NEWS.md` bullet | Warning |
