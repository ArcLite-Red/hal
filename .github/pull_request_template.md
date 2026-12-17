## What and why
<!-- One or two sentences. Link the issue: "Closes #123". -->

## Checklist
- [ ] I read the whole diff
- [ ] `devtools::test()` passes; `devtools::check()` for anything nontrivial
- [ ] A test fails without this change, or none applies (say why)
- [ ] Roxygen updated and `roxygen2::roxygenise()` run, if behaviour changed
- [ ] Help bundle rebuilt with `Rscript data-raw/build_help.R`, if roxygen changed
- [ ] New exports added to `_pkgdown.yml`
- [ ] `NEWS.md` updated, if users would notice
- [ ] Version bumped with `usethis::use_version("dev")`
- [ ] No credentials, tokens, or real data included
