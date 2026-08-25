# XHTML 版のパーサと二実装照合(SPEC F-06 / G-02)
test_that("T-017 両版の見出し列が順序込みで一致する", {
  ht <- az_headings(fixture_parsed())
  hx <- az_xhtml_headings(fixture_html())
  expect_identical(ht$title, hx$title)
  expect_identical(ht$level, hx$level)
})

test_that("T-009 両版の本文(改行を除く)が一致する(G-02)", {
  a <- fixture_parsed()$text
  b <- az_xhtml_body(fixture_html())
  cmp <- az_compare_bodies(a, b)
  expect_true(cmp$equal, info = cmp$report)
})
