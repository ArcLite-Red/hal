# Guards on the intent layer of hal's documentation.
#
# hal's agent learns what a function does from its help page, served by the
# hal_help tool, so what the model needs to know has to be on that page. These
# tests check the parts of the CONTRIBUTING documentation convention that can
# be checked mechanically.

# Reach the package root from tests/testthat; NA in an installed check, where
# man/ and _pkgdown.yml are absent.
pkg_file <- function(...) {
  p <- testthat::test_path("..", "..", ...)
  if (file.exists(p)) p else NA_character_
}

rd_text <- function(topic) {
  f <- pkg_file("man", paste0(topic, ".Rd"))
  if (is.na(f)) return(NA_character_)
  paste(readLines(f, warn = FALSE), collapse = "\n")
}

rd_families <- function(topic) {
  txt <- rd_text(topic)
  m <- regmatches(txt, gregexpr("\\\\concept\\{[^}]*\\}", txt))[[1]]
  sub("^\\\\concept\\{(.*)\\}$", "\\1", m)
}

reference_sections <- function() {
  yml <- pkg_file("_pkgdown.yml")
  if (is.na(yml) || !requireNamespace("yaml", quietly = TRUE)) return(NULL)
  yaml::read_yaml(yml)$reference
}

test_that("every reference topic carries @return, and @family unless alone in its section", {
  # @family writes the "Other ... functions" cross-links, so a model that lands
  # on one page can reach its neighbours. @return is how a caller reads the
  # output. A section of one has no neighbours to link, so it is exempt from
  # @family. @details, @examples and the boundary section are judgment calls
  # and are not enforced here.
  secs <- reference_sections()
  skip_if(is.null(secs), "_pkgdown.yml or yaml not available")

  no_family <- character()
  no_return <- character()
  for (s in secs) {
    for (topic in s$contents) {
      txt <- rd_text(topic)
      if (is.na(txt)) next
      if (length(s$contents) > 1 && !length(rd_families(topic))) {
        no_family <- c(no_family, topic)
      }
      if (!grepl("\\\\value\\{", txt)) no_return <- c(no_return, topic)
    }
  }

  expect_identical(
    no_family, character(),
    info = "add `@family <section> functions`; see CONTRIBUTING.md"
  )
  expect_identical(
    no_return, character(),
    info = "add `@return`, naming the fields and any that appear conditionally"
  )
})

test_that("hal_configure says what its safety settings do not stop", {
  # These limits lived only in dev/security_model.Rmd, which hal_help does
  # not serve, so hal's own agent (and a user reading ?hal_configure) could
  # take the denylist or the credential scan for a sandbox.
  txt <- rd_text("hal_configure")
  skip_if(is.na(txt), "man/ not available (installed check)")
  expect_match(txt, "\\\\section\\{What the safety settings do not stop")
  expect_match(txt, "no sandbox", fixed = TRUE)
  expect_match(txt, "do.call(\"system\"", fixed = TRUE)   # denylist bypass
  expect_match(txt, "hal_client()$prompt()", fixed = TRUE) # unscanned path
  expect_match(txt, "setTimeLimit", fixed = TRUE)           # timeout limit
})

test_that("each @family matches exactly one _pkgdown.yml reference section", {
  # A family is the help-page view of a pkgdown section. If the two drift, the
  # "Other ..." links on a page and the reference index group functions
  # differently.
  secs <- reference_sections()
  skip_if(is.null(secs), "_pkgdown.yml or yaml not available")
  skip_if(is.na(pkg_file("man")), "man/ not available (installed check)")

  family_of_section <- character()
  for (s in secs) {
    fams <- unique(unlist(lapply(s$contents, rd_families)))
    expect_lte(length(fams), 1)
    if (length(s$contents) > 1) {
      expect_length(fams, 1)
      family_of_section[s$title] <- fams[1]
    }
  }
  # No two sections share a family.
  expect_false(anyDuplicated(family_of_section) > 0)
})
