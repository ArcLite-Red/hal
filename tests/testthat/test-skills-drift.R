# The skills hal ships must stay loadable by Posit Assistant and must not
# drift from hal's API. A skill that names a function hal no longer exports
# teaches the assistant a call that fails.

bundled_skill_dirs <- function() {
  src <- system.file("skills", package = "hal")
  if (!nzchar(src)) return(character())
  list.dirs(src, recursive = FALSE)
}

skill_frontmatter <- function(skill_md) {
  lines <- readLines(skill_md, warn = FALSE, encoding = "UTF-8")
  if (!length(lines) || lines[1] != "---") return(NULL)
  end <- which(lines[-1] == "---")[1] + 1L
  if (is.na(end)) return(NULL)
  yaml::yaml.load(paste(lines[2:(end - 1L)], collapse = "\n"))
}

test_that("hal ships at least one skill, and every skill folder has a SKILL.md", {
  dirs <- bundled_skill_dirs()
  expect_true("hal-second-opinion" %in% basename(dirs))
  for (d in dirs) expect_true(file.exists(file.path(d, "SKILL.md")), info = d)
})

test_that("each SKILL.md has the frontmatter Posit Assistant requires", {
  # name: lowercase letters, numbers and hyphens, at most 64 characters, the
  # same as the folder; description: present, at most 1024 characters. A skill
  # breaking these is not loaded.
  skip_if_not_installed("yaml")
  for (d in bundled_skill_dirs()) {
    fm <- skill_frontmatter(file.path(d, "SKILL.md"))
    expect_false(is.null(fm), info = d)
    expect_identical(fm$name, basename(d), info = d)
    expect_match(fm$name, "^[a-z0-9-]{1,64}$", info = d)
    expect_true(is.character(fm$description) && nzchar(fm$description), info = d)
    expect_lte(nchar(fm$description), 1024)
  }
})

test_that("every hal function a skill names is exported", {
  for (d in bundled_skill_dirs()) {
    files <- list.files(d, pattern = "\\.md$", recursive = TRUE, full.names = TRUE)
    txt <- unlist(lapply(files, readLines, warn = FALSE, encoding = "UTF-8"))
    named <- unique(sub("^hal::", "", unlist(regmatches(
      txt, gregexpr("hal::[A-Za-z.][A-Za-z0-9._]*", txt)
    ))))
    expect_identical(setdiff(named, hal_exports()), character(),
                     info = paste(basename(d), "names a function hal does not export"))
  }
})
