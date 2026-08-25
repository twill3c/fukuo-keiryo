# 文分割(SPEC F-04)
test_that("T-007 文末記号に続く閉じ括弧を文に含める", {
  s <- az_split_sentences("ああ。「いいです」。うう！")
  expect_equal(length(s), 3L)
  expect_equal(s[2], "「いいです」。")
})

test_that("T-008 文の文字数合計が入力と一致する(G-03)", {
  x <- "ああ。いい？うう"
  s <- az_split_sentences(x)
  expect_equal(sum(nchar(s)), nchar(x))
})
