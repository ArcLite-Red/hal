# pkgdown::build_reference_index() fails when an exported topic is missing
# from _pkgdown.yml, and R CMD check does not notice. These tests catch that,
# and the reverse (a listed topic with no help page), offline. Helpers are in
# helper-docs.R.

test_that("_pkgdown.yml lists every export once, and nothing without a help page", {
  secs <- reference_sections()
  skip_if(is.null(secs), "_pkgdown.yml or yaml not available")
  skip_if(is.na(pkg_file("man")), "man/ not available (installed check)")

  listed <- unlist(lapply(secs, `[[`, "contents"))

  expect_identical(
    setdiff(hal_exports(), listed), character(),
    info = "add each new export to a `reference:` section of _pkgdown.yml"
  )
  expect_identical(listed[duplicated(listed)], character())
  expect_identical(
    listed[is.na(vapply(listed, function(t) pkg_file("man", paste0(t, ".Rd")),
                        character(1)))],
    character(),
    info = "a _pkgdown.yml topic has no man/ page"
  )
})
