# 青空文庫テキスト版のパーサ(SPEC F-02 / F-03 / F-04)
#
# 期待値の出所(HC-016):
#   - 合成フィクスチャ … 記法の定義(docs/notation.md の表)から導出
#   - 実データの件数 … data/pins.csv の text1864(sha256 95e83c53…)に紐づく実測値。
#     実測日 2026-08-26。版が固定されているので定数で書いてよい(TEST_SPEC 実行規約)

body_fixture <- function() {
  paste0(
    "　彼は｜自《みず》から行った。\r\n",
    "［＃５字下げ］幼少の時",
    "［＃「幼少の時」は大見出し］\r\n",
    "※［＃「石＋鹵」、第4水準2-82-52］",
    "砂を見た。\r\n"
  )
}

test_that("T-004 記法(ルビ・｜・注記・外字)が本文から取り除かれる", {
  p <- az_txt_parse(body_fixture())
  expect_false(grepl("《|》|｜|［＃", p$text))
  # 外字は 1 文字の代替文字になる(T-019)
  expect_equal(sum(strsplit(p$text, "")[[1]] == AZ_GAIJI_CHAR), 1L)
})

test_that("T-003 記法除去 → 復元の往復検査が exact(合成フィクスチャ)", {
  b <- body_fixture()
  expect_identical(az_txt_restore(az_txt_parse(b)), b)
})

test_that("T-019 外字の原表記が対応表に残る", {
  p <- az_txt_parse(body_fixture())
  expect_equal(nrow(p$gaiji), 1L)
  expect_true(grepl("石＋鹵", p$gaiji$raw[1]))
})

test_that("T-003 往復検査が実データで exact", {
  txt <- fixture_text()
  parts <- az_txt_split(txt)
  expect_identical(paste0(parts$header, parts$body, parts$footer), txt)
  expect_identical(az_txt_restore(az_txt_parse(parts$body)), parts$body)
})

test_that("T-005 / T-020 見出しは注記の直前の文字列と一致する", {
  p <- fixture_parsed()
  h <- az_headings(p)
  # 実測 2026-08-26(sha256 95e83c53… に紐づく): 大見出し 15 / 窓中見出し 241
  expect_equal(sum(h$level == "o"), 15L)
  expect_equal(sum(h$level == "mado"), 241L)
  # 注記の直前が見出し語であること自体は az_headings が検査し、破れば失敗する
  expect_true(all(nchar(h$title) > 0))
})

test_that("T-018 石河幹明の序が preface として分離される", {
  p <- fixture_parsed()
  s <- az_sections(p, az_headings(p))
  pre <- s[s$part == "preface", ]
  expect_equal(nrow(pre), 1L)
  # 序は成立過程の一次証言を含み、末尾は署名で終わる(docs/notation.md、実測 2026-08-26)
  expect_true(grepl("速記者に口授して筆記せしめ", pre$text[1], fixed = TRUE))
  expect_true(grepl("石河幹明", pre$text[1], fixed = TRUE))
  expect_true(endsWith(trimws(pre$text[1]), "記"))
  # 本文の書き出しは序に入らない
  expect_false(grepl("福澤諭吉の父は", pre$text[1], fixed = TRUE))
  # 本文側の最初の節は「幼少の時」の章に属する
  b <- s[s$part == "body", ]
  expect_equal(b$chapter[1], "幼少の時")
  # 注: 「石河幹明」は本文中にも現れる(章「老余の半生」節「時事新報」で
  # 福澤が時事新報の執筆陣を挙げる箇所)。名前の不在で序の分離を検査してはならない。
  expect_true(any(grepl("石河幹明", b$text, fixed = TRUE)))
})

test_that("T-021 入れ子の入力者注を取りこぼさない", {
  # 実在の形(実測 2026-08-26): ［＃「貳朱を」は底本では「※［＃「弋＋頁」、74-10］」］
  b <- paste0("あ［＃「貳朱を」は底本では「※［＃「弋＋頁」、74-10］」］い")
  p <- az_txt_parse(b)
  expect_identical(p$text, "あい")
  expect_identical(az_txt_restore(p), b)
})

test_that("T-006 節別字数の合計が本文総字数と一致する(G-03)", {
  p <- fixture_parsed()
  h <- az_headings(p)
  s <- az_sections(p, h)
  # 節本文 + 見出し語の総和が、記法除去後の本文全体に等しい
  expect_equal(sum(nchar(s$text)) + sum(nchar(h$title)), nchar(p$text))
})
