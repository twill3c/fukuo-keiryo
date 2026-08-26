# 文体の指標(SPEC F-07 / F-08 / F-09)
#
# 期待値の出所(HC-016):
#   - 合成フィクスチャ … 分類規則の定義そのもの(docs/style_rules.md)から導出
#   - 実データの数値  … data/pins.csv の text1864(sha256 95e83c53…)に紐づく実測。実測日 2026-08-26

test_that("T-022 文末辞が四つに分かれる", {
  expect_equal(az_classify_ending("私は行きました。"), "敬体")
  expect_equal(az_classify_ending("私は行った。"), "常体")
  expect_equal(az_classify_ending("掲載したり。"), "文語")
  expect_equal(az_classify_ending("私は末子。"), "unknown")     # 体言止め
})

test_that("T-022 終助詞が付いても素の述語で判定する", {
  expect_equal(az_classify_ending("行きましたか。"), "敬体")
  expect_equal(az_classify_ending("行ったね。"), "常体")
  expect_equal(az_classify_ending("宜しいではないか。"), "常体")
})

test_that("T-023 判定不能を潰さない — 分母に残る", {
  s <- c("行きました。", "私は末子。", "行った。")
  tb <- az_register_table(data.frame(section = 1L, idx = seq_along(s), text = s,
                                     stringsAsFactors = FALSE))
  expect_equal(sum(tb$register == "unknown"), 1L)
  # 分類対象の文数は 3(unknown を落とさない)
  r <- az_register_rates(tb)
  expect_equal(r$n, 3L)
  expect_equal(r$keitai, 1 / 3)
})

AZ_NL_FIXTURE <- rawToChar(as.raw(c(13L, 10L)))   # 改行のみの断片

test_that("T-025 空白のみの断片は blank として区別され、統計から外れる", {
  s <- c("行きました。", AZ_NL_FIXTURE, "行った。")
  tb <- az_register_table(data.frame(section = 1L, idx = seq_along(s), text = s,
                                     stringsAsFactors = FALSE))
  expect_equal(sum(tb$kind == "blank"), 1L)
  expect_equal(sum(tb$kind == "sentence"), 2L)
  # 総和保存(G-03): 断片を落とさないので文字数の合計は入力に等しい
  expect_equal(sum(tb$nchar_raw), sum(nchar(s)))
  r <- az_register_rates(tb)
  expect_equal(r$n, 2L)
})

test_that("T-024 会話込みと会話除外の二系統が両方出る(F-08)", {
  s <- c("行きました。", "「そうです。", "行った。")
  tb <- az_register_table(data.frame(section = 1L, idx = seq_along(s), text = s,
                                     stringsAsFactors = FALSE))
  expect_true("has_kagi" %in% names(tb))
  expect_equal(sum(tb$has_kagi), 1L)
  a <- az_register_rates(tb, speech = "include")
  b <- az_register_rates(tb, speech = "exclude")
  expect_equal(a$n, 3L)
  expect_equal(b$n, 2L)
  expect_identical(a$speech, "include")
  expect_identical(b$speech, "exclude")
})

test_that("T-026 G-06 スポット: 序は文語、本文は口語(実測 2026-08-26)", {
  tb <- fixture_registers()
  pre <- tb[tb$part == "preface" & tb$kind == "sentence", ]
  bod <- tb[tb$part == "body" & tb$kind == "sentence", ]
  # 石河幹明の序は文語で書かれている — 口語(敬体・常体)が優勢になってはならない
  expect_gt(mean(pre$register == "文語"), 0.5)
  expect_equal(sum(pre$register %in% c("敬体", "常体")), 0L)
  # 本文は口語。文語は 1% 未満
  expect_lt(mean(bod$register == "文語"), 0.01)
  expect_gt(mean(bod$register %in% c("敬体", "常体")), 0.9)
})

test_that("T-027 判定不能率が実測の範囲に収まる(実測 5.58% / 2026-08-26)", {
  tb <- fixture_registers()
  bod <- tb[tb$part == "body" & tb$kind == "sentence", ]
  # 規則を緩めて unknown を減らすのは「潰す」ことに当たる。上下に幅を持たせて監視する
  expect_gt(mean(bod$register == "unknown"), 0.03)
  expect_lt(mean(bod$register == "unknown"), 0.09)
})

test_that("T-028 節ごとの指標が算出される(F-09)", {
  m <- az_section_metrics(fixture_registers())
  expect_true(all(c("section", "n_sentences", "mean_len", "median_len",
                    "touten_rate", "kanji_rate", "hira_rate", "kata_rate") %in% names(m)))
  expect_true(all(m$touten_rate >= 0))
  expect_true(all(m$kanji_rate + m$hira_rate + m$kata_rate <= 1 + 1e-9))
  expect_true(all(m$n_sentences >= 0))
})

test_that("T-029 文字種の数え上げが定義どおり", {
  x <- "漢字とカタカナ、あ。"
  expect_equal(az_count_class(x, AZ_RANGE_KANJI), 2L)      # 漢字
  expect_equal(az_count_class(x, AZ_RANGE_KATA), 4L)       # カタカナ
  expect_equal(az_count_class(x, AZ_RANGE_HIRA), 2L)       # と、あ
})
