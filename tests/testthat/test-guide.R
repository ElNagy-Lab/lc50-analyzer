test_that("both user guides are shipped as PDFs", {
  for (g in GUIDE_FILES) {
    p <- guide_path(g)
    expect_true(file.exists(p), info = g$file)
    expect_identical(readBin(p, "raw", 5), charToRaw("%PDF-"))
    expect_gt(file.size(p), 100000)
  }
  expect_setequal(vapply(GUIDE_FILES, `[[`, "", "lang"), c("en", "ar"))
})

test_that("guide dialog offers view and download for each language", {
  html <- as.character(guide_dialog())
  for (g in GUIDE_FILES) {
    expect_match(html, sprintf('id="guide-view-%s"', g$key), fixed = TRUE)
    expect_match(html, sprintf('id="guide-dl-%s"', g$key), fixed = TRUE)
    expect_match(html, sprintf('href="guide/%s"', g$file), fixed = TRUE)
    expect_match(html, sprintf('download="%s"', g$file), fixed = TRUE)
  }
  expect_match(html, 'target="_blank"', fixed = TRUE)
  expect_match(html, 'dir="rtl"', fixed = TRUE)
})

test_that("missing guide files are reported instead of giving broken links", {
  tmp <- tempfile(); dir.create(file.path(tmp, "www", "guide"), recursive = TRUE)
  html <- as.character(guide_dialog(root = tmp))
  expect_false(grepl("guide-dl-", html, fixed = TRUE))
  expect_match(html, "Not available on this server", fixed = TRUE)
})

test_that("R sources are pure ASCII (non-ASCII text uses \\u escapes, safe in any locale)", {
  for (f in c(list.files(file.path(app_root(), "R"), full.names = TRUE), file.path(app_root(), "app.R"))) {
    bytes <- readBin(f, "raw", file.size(f))
    expect_false(any(as.integer(bytes) > 127L), info = basename(f))
  }
})
