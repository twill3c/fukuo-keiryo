# 検定層(SPEC F-11 / F-12 / F-13)
#
# 期待値の出所(HC-016):
#   - 合成フィクスチャ … 真の変化点を作り込んだ決定論データ。導出前提をテスト内で検算する
#   - 閉形式          … Wilson の得点区間(ブートストラップの照合相手)
#   - 実測            … data/pins.csv の text1864 に紐づく 2026-08-26 の測定

test_that("T-030 決定論 PRNG: 同じ seed は同じ順列、順列は全単射", {
  a <- az_perm(50L, seed = 7L)
  b <- az_perm(50L, seed = 7L)
  c <- az_perm(50L, seed = 8L)
  expect_identical(a, b)
  expect_false(identical(a, c))
  expect_setequal(a, 1:50)
})

test_that("T-031 決定論 PRNG: 一様乱数が [0,1) に入り再現する", {
  u <- az_unif(1000L, seed = 3L)
  expect_length(u, 1000L)
  expect_true(all(u >= 0 & u < 1))
  expect_identical(u, az_unif(1000L, seed = 3L))
  # 粗い一様性(区間の 10 分割で各 5% 以上)
  expect_true(all(table(cut(u, breaks = seq(0, 1, 0.1))) > 50))
})

test_that("T-032 二項対数尤度が閉形式と一致する", {
  # k=1, n=2 -> p=0.5, ll = 1*log(0.5) + 1*log(0.5)
  expect_equal(az_binom_ll(1, 2), 2 * log(0.5))
  # 退化(k=0 または k=n)は 0*log(0) を 0 と定義する
  expect_equal(az_binom_ll(0, 5), 0)
  expect_equal(az_binom_ll(5, 5), 0)
})

test_that("T-033 既知の変化点を正しい位置で当てる(合成)", {
  m <- 100L
  n <- rep(10L, 2 * m)
  k <- c(rep(1L, m), rep(5L, m))
  # 導出前提の検算: 左右で率が実際に違う
  expect_equal(sum(k[1:m]) / sum(n[1:m]), 0.1)
  expect_equal(sum(k[(m + 1):(2 * m)]) / sum(n[(m + 1):(2 * m)]), 0.5)
  s <- az_best_split(k, n, min_size = 5L)
  expect_equal(s$index, m)
  expect_gt(s$stat, 0)
})

test_that("T-034 変化のない系列では帰無仮説を棄却しない", {
  n <- rep(10L, 120L)
  k <- rep(c(1L, 2L), 60L)   # 交互 — 位置に依存する構造はない
  r <- az_perm_test(k, n, B = 199L, seed = 11L, min_size = 5L)
  expect_gt(r$p, 0.05)
})

test_that("T-036 真の変化点がある系列では順列検定が棄却する", {
  n <- rep(10L, 200L)
  k <- c(rep(1L, 100L), rep(5L, 100L))
  r <- az_perm_test(k, n, B = 199L, seed = 11L, min_size = 5L)
  expect_lte(r$p, 0.01)
})

test_that("T-035 順列 p 値の定義と再現性", {
  n <- rep(10L, 60L); k <- rep(c(1L, 3L), 30L)
  r1 <- az_perm_test(k, n, B = 99L, seed = 5L, min_size = 5L)
  r2 <- az_perm_test(k, n, B = 99L, seed = 5L, min_size = 5L)
  expect_identical(r1, r2)
  expect_true(r1$p > 0 && r1$p <= 1)
  # (1 + #{perm >= obs}) / (B + 1) の刻み幅
  expect_equal(r1$p * (99 + 1), round(r1$p * (99 + 1)))
})

test_that("T-012 同一 seed の変化点検出は完全に再現する(N-01)", {
  n <- rep(10L, 120L); k <- c(rep(1L, 60L), rep(4L, 60L))
  a <- az_changepoints(k, n, alpha = 0.05, B = 99L, seed = 42L, min_size = 5L)
  b <- az_changepoints(k, n, alpha = 0.05, B = 99L, seed = 42L, min_size = 5L)
  expect_identical(a, b)
  expect_gte(nrow(a), 1L)
})

test_that("T-037 ブートストラップ CI が閉形式(Wilson)と整合する", {
  w <- az_wilson_ci(30, 100, level = 0.95)
  expect_true(w$lo > 0 && w$hi < 1 && w$lo < 0.3 && w$hi > 0.3)
  b <- az_boot_ci(30, 100, B = 2000L, seed = 9L, level = 0.95)
  expect_identical(b, az_boot_ci(30, 100, B = 2000L, seed = 9L, level = 0.95))
  # 二つの区間は同じものを推定している。中心と幅で照合する
  expect_lt(abs((b$lo + b$hi) / 2 - (w$lo + w$hi) / 2), 0.03)
  expect_lt(abs((b$hi - b$lo) - (w$hi - w$lo)), 0.03)
})

test_that("T-013 G-05 帰無較正: シャッフル系列の偽陽性率が基準内(alpha=0.05, 上限 0.10)", {
  d <- fixture_series()
  cal <- az_null_calibration(d$k, d$n, alpha = 0.05, B = 199L, reps = 100L,
                             seed = 2026L, min_size = 5L)
  expect_equal(cal$reps, 100L)
  expect_lte(cal$fpr, 0.10)
})
