# Guards on the intent layer of hal's documentation.
#
# hal's agent learns what a function does from its help page, served by the
# hal_help tool, so what the model needs to know has to be on that page. These
# tests check the parts of the CONTRIBUTING documentation convention that can
# be checked mechanically. Helpers are in helper-docs.R.

# Sections whose topics carry no @family, with the reason:
# - "Data Objects": hal_response, hal_turn and hal_tool_call are class pages,
#   but internal constructors share their names, so roxygen renders the
#   family links as calls (`hal_response()`) to functions users cannot call.
#   The pages link each other through @seealso instead.
family_exempt_sections <- "Data Objects"

needs_family <- function(section) {
  length(section$contents) > 1 && !section$title %in% family_exempt_sections
}

test_that("every reference topic carries @return, and @family where its section needs one", {
  # @family writes the "Other ... functions" cross-links, so a model that lands
  # on one page can reach its neighbours. @return is how a caller reads the
  # output. A section of one has no neighbours to link. @details, @examples
  # and the boundary section are judgment calls and are not enforced here.
  secs <- reference_sections()
  skip_if(is.null(secs), "_pkgdown.yml or yaml not available")
  skip_if(is.na(pkg_file("man")), "man/ not available (installed check)")

  no_family <- character()
  no_return <- character()
  for (s in secs) {
    for (topic in s$contents) {
      txt <- rd_text(topic)
      if (is.na(txt)) next
      if (needs_family(s) && !length(rd_families(topic))) {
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

test_that("each @family matches exactly one _pkgdown.yml reference section", {
  # A family is the help-page view of a pkgdown section. If the two drift, the
  # "Other ..." links on a page and the reference index group functions
  # differently. Every section's family is recorded, one-topic and exempt
  # sections included, so a lone topic cannot borrow another section's family.
  secs <- reference_sections()
  skip_if(is.null(secs), "_pkgdown.yml or yaml not available")
  skip_if(is.na(pkg_file("man")), "man/ not available (installed check)")

  family_of_section <- character()
  for (s in secs) {
    fams <- unique(unlist(lapply(s$contents, rd_families)))
    expect_lte(length(fams), 1, label = paste("families in section", s$title))
    if (!needs_family(s)) {
      expect_length(fams, 0)
    }
    if (length(fams) == 1) family_of_section[s$title] <- fams
  }
  # No two sections share a family.
  expect_identical(family_of_section[duplicated(family_of_section)], character(0),
                   ignore_attr = TRUE)
})

test_that("hal_configure says what its safety settings do not stop", {
  # These limits lived only in dev/security_model.Rmd, which hal_help does
  # not serve, so hal's own agent (and a user reading ?hal_configure) could
  # take the denylist or the credential scan for a sandbox.
  txt <- rd_text("hal_configure")
  skip_if(is.na(txt), "man/ not available (installed check)")
  expect_match(txt, "\\\\section\\{What the safety settings do not stop")
  expect_match(txt, "no sandbox", fixed = TRUE)
  expect_match(txt, "do.call(\"system\"", fixed = TRUE)    # denylist bypass
  expect_match(txt, "hal_client()$prompt()", fixed = TRUE)  # unscanned path
  expect_match(txt, "tools you register", fixed = TRUE)     # unscanned output
  expect_match(txt, "checked before they run", fixed = TRUE)  # claude: hal tools gated (#11)
  expect_match(txt, "hal_do()", fixed = TRUE)               # ungated eval
  expect_match(txt, "setTimeLimit", fixed = TRUE)           # timeout limit
})
