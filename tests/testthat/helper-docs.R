# Helpers for the documentation tests (test-docs-intent.R,
# test-pkgdown-index.R, test-help-bundle.R).

# A file under the package root, or NA in an installed check, where man/ and
# _pkgdown.yml are absent.
pkg_file <- function(...) {
  p <- testthat::test_path("..", "..", ...)
  if (file.exists(p)) p else NA_character_
}

# A help page's Rd source as one string, or NA when man/ is absent.
rd_text <- function(topic) {
  f <- pkg_file("man", paste0(topic, ".Rd"))
  if (is.na(f)) return(NA_character_)
  paste(readLines(f, warn = FALSE), collapse = "\n")
}

# The families a page belongs to. Read from the "Other <family>:" lines that
# only @family writes, not from \concept{}, which @concept writes too.
rd_families <- function(topic) {
  txt <- rd_text(topic)
  if (is.na(txt)) return(character())
  m <- regmatches(txt, gregexpr("(?m)^Other ([^\n]+):$", txt, perl = TRUE))[[1]]
  sub("^Other (.+):$", "\\1", m)
}

# The `reference:` sections of _pkgdown.yml, or NULL when it or yaml is
# unavailable.
reference_sections <- function() {
  yml <- pkg_file("_pkgdown.yml")
  if (is.na(yml) || !requireNamespace("yaml", quietly = TRUE)) return(NULL)
  yaml::read_yaml(yml)$reference
}

# hal's exports. S3 methods registered with S3method() are not exports, so
# nothing needs filtering out.
hal_exports <- function() sort(getNamespaceExports("hal"))
