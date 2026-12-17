# hal: instructions for coding assistants

**Read [`.github/CONTRIBUTING.md`](.github/CONTRIBUTING.md) before proposing any
change.** It is the single source of development guidance for this package,
for humans and assistants alike.

Four rules matter enough to state twice:

1. **Prove every claim from the source before acting on it.** Quote the lines.
   Issue text, handoff notes, earlier summaries, and this file can all be
   wrong.
2. **Roxygen is the single source of truth for what a function does.** The
   model inside hal reads hal's own help pages through the `hal_help` tool, so
   a help page is what hal's agent knows. Other docs and guides name a
   function and point to `?hal::<fn>`; they never restate its arguments.
3. **Guidance is not free.** Before adding a rule to this file or
   CONTRIBUTING, grep for it. A rule that is already there and still being
   broken needs a mechanism (a test, a guard, a check), not more emphasis.
4. **Do not commit unless asked, and never push without being asked.**

hal is on CRAN. It never writes outside the R session's temporary directory
unless the user calls a function that exists to do so, and its tests run
offline against the mock CLIs in `inst/mock-cli/`.
