# 対照群と特徴語(SPEC F-05 / F-10 / F-19 / G-01 / G-02 / G-06)
#
# 期待値の出所(HC-016):
#   - 選定規則   … docs/taisho.md に書いた規則そのもの
#   - 閉形式     … 対数尤度比の定義(手計算できる小例)
#   - 実測       … pins の sha256 に紐づく 2026-08-26 の測定

test_that("T-050 対照群は著者単独・新字新仮名・福翁自伝を除く 30 篇", {
  pins <- az_read_pins(file.path(proj_root(), "data", "pins.csv"))
  tx <- pins[grepl("^text", pins$id) & pins$id != "text1864", ]
  xh <- pins[grepl("^xhtml", pins$id) & pins$id != "xhtml1864", ]
  expect_equal(nrow(tx), 30L)
  expect_equal(nrow(xh), 30L)
  # テキスト版と XHTML 版が同じ作品集合を指す(G-02 を全篇で成立させるため)
  expect_setequal(sub("^text", "", tx$id), sub("^xhtml", "", xh$id))
  expect_true(all(tx$license == "public-domain"))
})

test_that("T-051 対照群の全篇で往復検査が exact(G-01 / G-03)", {
  d <- fixture_taisho()
  expect_equal(sum(d$works$roundtrip), nrow(d$works))
  # 文の文字数の合計は記法除去後の本文に一致する(断片を落としていない)
  expect_equal(sum(d$sent$nchar_raw), sum(d$works$body_chars))
})

test_that("T-052 対照群の全篇で二実装照合が一致する(G-02)", {
  d <- fixture_taisho()
  bad <- d$works$title[!d$works$g02]
  expect_equal(length(bad), 0L, info = paste(bad, collapse = ", "))
})

test_that("T-053 対数尤度比が閉形式と一致する", {
  # 手計算: a=10/N1=100, b=5/N2=1000
  # E1 = 100*15/1100, E2 = 1000*15/1100
  # G2 = 2*(10*log(10/E1) + 5*log(5/E2))
  a <- 10; n1 <- 100; b <- 5; n2 <- 1000
  e1 <- n1 * (a + b) / (n1 + n2); e2 <- n2 * (a + b) / (n1 + n2)
  want <- 2 * (a * log(a / e1) + b * log(b / e2))
  got <- az_keyness(a, n1, b, n2)
  expect_equal(got$g2, want, tolerance = 1e-12)
  expect_equal(got$sign, 1)          # 対象側で相対的に多い
})

test_that("T-054 キーネスの符号と退化の扱い", {
  expect_equal(az_keyness(1, 1000, 50, 1000)$sign, -1)   # 対象側で少ない
  expect_equal(az_keyness(0, 100, 0, 100)$g2, 0)          # どちらにも無い
  expect_true(is.finite(az_keyness(5, 100, 0, 1000)$g2))  # 片側 0 でも有限
})

test_that("T-055 G-06 同じ人の書字と口述が分類器の出力で分かれる", {
  d <- fixture_taisho()
  tb <- fixture_registers()
  bod <- tb[tb$part == "body" & tb$kind == "sentence", ]
  w <- d$sent[d$sent$kind == "sentence", ]
  # 書いた文章は文語が優勢で、敬体はほぼ皆無
  expect_gt(mean(w$register == "文語"), 0.5)
  expect_lt(mean(w$register == "敬体"), 0.01)
  # 口述は口語が優勢で、文語はほぼ無い
  expect_gt(mean(bod$register %in% c("敬体", "常体")), 0.9)
  expect_lt(mean(bod$register == "文語"), 0.02)
})

test_that("T-056 F-19 較正: 対照群でも判定不能率が本文と同程度に収まる", {
  d <- fixture_taisho()
  w <- d$sent[d$sent$kind == "sentence", ]
  # 較正前は 31.5% だった。口語で作った規則を文語に当てただけでは足りない(HC-026)
  expect_lt(mean(w$register == "unknown"), 0.10)
})

test_that("T-057 ナビゲーションが 7 枚になり、対照と特徴語が入る", {
  expect_equal(length(AZ_NAV), 7L)
  expect_true(all(c("taishou", "tokuchou") %in% names(AZ_NAV)))
  h <- az_page(title = "見出し", nav_current = "taishou", body = "<p>x</p>")
  expect_true(grepl(AZ_NAV[["tokuchou"]], h, fixed = TRUE))
})
