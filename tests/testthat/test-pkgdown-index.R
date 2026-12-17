# pkgdown::build_reference_index() fails when an exported topic is missing
# from _pkgdown.yml, and R CMD check does not notice. These tests catch that,
# and the reverse (a listed topic with no help page), offline.

test_that("_pkgdown.yml lists every exported topic once, and nothing without a help page", {
  yml <- testthat::test_path("..", "..", "_pkgdown.yml")
  man <- testthat::test_path("..", "..", "man")
  skip_if_not(file.exists(yml) && dir.exists(man),
              "_pkgdown.yml or man/ not available (installed check)")
  skip_if_not_installed("yaml")

  listed <- unlist(lapply(yaml::read_yaml(yml)$reference, `[[`, "contents"))

  # Exports minus S3 methods (dotted names), which document no topic of their
  # own.
  exported <- getNamespaceExports("hal")
  exported <- exported[!grepl("\\.", exported)]

  expect_identical(
    setdiff(exported, listed), character(),
    info = "add each new export to a `reference:` section of _pkgdown.yml"
  )
  expect_identical(listed[duplicated(listed)], character())
  expect_identical(
    listed[!file.exists(file.path(man, paste0(listed, ".Rd")))], character(),
    info = "a _pkgdown.yml topic has no man/ page"
  )
})
