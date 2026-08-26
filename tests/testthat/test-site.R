# 対応分析・作図・ページ生成(SPEC F-14 / F-15 / F-16 / F-17 / F-18 / G-04)

test_that("T-040 対応分析の総イナーシャが閉形式(カイ二乗/N)と一致する", {
  # 期待値の出所: 対応分析の定義そのもの。sum(特異値^2) = chi2 / N
  m <- matrix(c(30, 10, 5, 5, 25, 10, 12, 8, 40), nrow = 3, byrow = TRUE,
              dimnames = list(c("a", "b", "c"), c("x", "y", "z")))
  r <- az_ca(m)
  expected <- unname(suppressWarnings(stats::chisq.test(m)$statistic) / sum(m))
  expect_equal(sum(r$sv^2), expected, tolerance = 1e-10)
  # 行・列の質量は 1 に和する
  expect_equal(sum(r$row_mass), 1, tolerance = 1e-12)
  expect_equal(sum(r$col_mass), 1, tolerance = 1e-12)
})

test_that("T-041 対応分析が ca パッケージと一致する(二実装照合)", {
  skip_if_not_installed("ca")
  m <- matrix(c(30, 10, 5, 5, 25, 10, 12, 8, 40, 7, 19, 22), nrow = 4, byrow = TRUE,
              dimnames = list(letters[1:4], c("x", "y", "z")))
  mine <- az_ca(m)
  theirs <- ca::ca(m)
  expect_equal(mine$sv[1:2], theirs$sv[1:2], tolerance = 1e-8)
  # 座標は軸の符号が任意なので、符号を揃えてから比べる
  for (k in 1:2) {
    a <- mine$row_coord[, k]
    b <- theirs$rowcoord[, k] * theirs$sv[k]
    s <- sign(sum(a * b))
    expect_equal(a * s, b * s, tolerance = 1e-8, ignore_attr = TRUE)
  }
})

test_that("T-042 G-04 同じ入力から同じ SVG が出る(決定論)", {
  p <- az_plot_segments(data.frame(from = c(1, 43), to = c(42, 250),
                                   rate = c(0.181, 0.257), lo = c(0.151, 0.231),
                                   hi = c(0.214, 0.286), stringsAsFactors = FALSE))
  f1 <- tempfile(fileext = ".svg"); f2 <- tempfile(fileext = ".svg")
  on.exit(unlink(c(f1, f2)), add = TRUE)
  az_save_svg(p, f1, width = 7, height = 4)
  az_save_svg(p, f2, width = 7, height = 4)
  expect_identical(digest::digest(file = f1, algo = "sha256"),
                   digest::digest(file = f2, algo = "sha256"))
})

test_that("T-043 フッタが共通規約の 5 項目を持つ(F-17)", {
  h <- az_page(title = "見出し", nav_current = "index", body = "<p>本文</p>")
  # 規約は「並びと項目数」を揃えるもので、ラベルの文言は各アプリの和名を温存する。
  # だから文言ではなく **5 つの行き先** が揃っていることを検査する。
  for (needle in c("MIT License", "GitHub", AZ_ARUKIKATA, AZ_SEKKEIZU, AZ_APP_MENU)) {
    expect_true(grepl(needle, h, fixed = TRUE), info = needle)
  }
  expect_equal(length(gregexpr("<span class=\"sep\">", h)[[1]]), 4L)   # 5 項目 = 区切り 4 つ
  expect_true(grepl("fleet: fixed footer", h, fixed = TRUE))
})

test_that("T-044 閲覧に JS を要求しない(F-16)", {
  h <- az_page(title = "見出し", nav_current = "index", body = "<p>本文</p>")
  expect_false(grepl("<script", h, fixed = TRUE))
  expect_false(grepl("onclick", h, fixed = TRUE))
})

test_that("T-046 出典・加工の明記・入力者と校正者がページに出る(N-04)", {
  h <- az_page(title = "見出し", nav_current = "index", body = "<p>本文</p>")
  for (needle in c("青空文庫", "田中哲郎", "りゅうぞう", "加工")) {
    expect_true(grepl(needle, h, fixed = TRUE), info = needle)
  }
})

test_that("T-045 図には会話の系統が刻まれる(F-18)", {
  cap <- az_figure("fig/x.svg", "説明", speech = "include")
  expect_true(grepl("会話込み", cap, fixed = TRUE))
  expect_true(grepl("alt=", cap, fixed = TRUE))
  expect_true(grepl("会話除外", az_figure("fig/y.svg", "説明", speech = "exclude"), fixed = TRUE))
})

test_that("T-047 生成した HTML のタグが対応している(簡易)", {
  h <- az_page(title = "見出し", nav_current = "index", body = "<p>本文</p>")
  # "<head" は "<header" にも当たる。開きタグは閉じ記号まで含めて数える
  for (tag in c("html", "head", "body", "main", "footer", "header")) {
    expect_equal(length(gregexpr(paste0("<", tag, ">"), h, fixed = TRUE)[[1]]),
                 length(gregexpr(paste0("</", tag, ">"), h, fixed = TRUE)[[1]]),
                 info = tag)
  }
})

test_that("T-048 ナビゲーションは全ページ共通で、現在地に印が付く", {
  h <- az_page(title = "見出し", nav_current = "shiomi", body = "<p>x</p>")
  expect_true(grepl("aria-current", h, fixed = TRUE))
  # 現在地はリンクにしない + フッタ 5 リンク + 出典節の図書カード 1 リンク
  expect_equal(length(gregexpr("<a href=", h, fixed = TRUE)[[1]]),
               length(AZ_NAV) - 1L + 5L + 1L)
  expect_false(grepl(paste0(">", AZ_NAV[["shiomi"]], "</a>"), h, fixed = TRUE))
})

test_that("T-015 G-04 固定入力の SVG が保存したハッシュと一致する(回帰)", {
  # 期待値の出所: 自プロジェクトの過去出力。図を意図して変えたときは
  # `test: update fixtures` の専用コミットで更新し、理由をループログに記す(TEST_SPEC 実行規約)
  d <- data.frame(from = c(1L, 43L, 150L), to = c(42L, 149L, 250L),
                  rate = c(0.181, 0.062, 0.257), lo = c(0.151, 0.051, 0.231),
                  hi = c(0.214, 0.076, 0.286), stringsAsFactors = FALSE)
  f <- tempfile(fileext = ".svg")
  on.exit(unlink(f), add = TRUE)
  az_save_svg(az_plot_segments(d), f, width = 8, height = 2.8)
  want <- readLines(file.path(proj_root(), "tests", "testthat", "fixtures",
                              "segments.sha256"), warn = FALSE)[1]
  expect_identical(digest::digest(file = f, algo = "sha256"), want)
})
