# 検定層(純関数のみ — N-02)。SPEC F-11 / F-12 / F-13。
#
# 乱数は R の乱数生成器を使わず、**seed から決まる計数器ベースの混合関数**で作る。
# R/ が Sys.time や set.seed に触れないための措置であり、同じ seed から同じ結果が出る
# ことがそのまま N-01(決定論)の担保になる。倍精度で正確に扱える範囲(2^53)を超えない
# ように、32 ビットの乗算は 16 ビットずつに分けて行う。

AZ_M32 <- 4294967296          # 2^32

az_mulmod32 <- function(a, b) {
  ah <- a %/% 65536; al <- a %% 65536
  bh <- b %/% 65536; bl <- b %% 65536
  ((((ah * bl + al * bh) %% 65536) * 65536) + al * bl) %% AZ_M32
}

az_xor32 <- function(a, b) {
  bitwXor(a %/% 65536, b %/% 65536) * 65536 + bitwXor(a %% 65536, b %% 65536)
}

az_hash32 <- function(i, seed) {
  z <- (az_mulmod32(i %% AZ_M32, 2654435761) + (as.numeric(seed) %% AZ_M32)) %% AZ_M32
  z <- az_xor32(z, z %/% 65536)
  z <- az_mulmod32(z, 2246822519)
  z <- az_xor32(z, z %/% 8192)
  z <- az_mulmod32(z, 3266489917)
  az_xor32(z, z %/% 65536)
}

az_unif <- function(n, seed) az_hash32(seq_len(as.integer(n)), seed) / AZ_M32

# 順列は乱数キーの順序で作る(逐次交換より速く、全単射であることが自明)。
az_perm <- function(m, seed) order(az_unif(m, seed))

# 二項の対数尤度。0*log(0) は 0 と定義する。
az_ll_vec <- function(k, n) {
  p <- ifelse(n > 0, k / n, 0)
  a <- ifelse(k > 0, k * log(p), 0)
  b <- ifelse(n - k > 0, (n - k) * log(1 - p), 0)
  a + b
}
az_binom_ll <- function(k, n) az_ll_vec(k, n)

# 尤度比が最大になる分割点。index は左側の最後の位置。
az_best_split <- function(k, n, min_size = 5L) {
  m <- length(k)
  if (m < 2L * as.integer(min_size)) return(list(index = NA_integer_, stat = 0))
  ck <- cumsum(k); cn <- cumsum(n)
  K <- ck[m]; N <- cn[m]
  j <- seq.int(as.integer(min_size), m - as.integer(min_size))
  ll <- az_ll_vec(ck[j], cn[j]) + az_ll_vec(K - ck[j], N - cn[j])
  stat <- 2 * (ll - az_ll_vec(K, N))
  i <- which.max(stat)
  list(index = j[i], stat = stat[i])
}

# 並び順を入れ替えた帰無分布に対する順列検定。
# p = (1 + #{並べ替えの統計量 >= 観測}) / (B + 1)。0 にならない定義を採る。
az_perm_test <- function(k, n, B = 999L, seed = 1L, min_size = 5L) {
  B <- as.integer(B)
  obs <- az_best_split(k, n, min_size)
  if (is.na(obs$index)) return(list(index = NA_integer_, stat = 0, p = 1, B = B))
  m <- length(k)
  ge <- 0L
  for (b in seq_len(B)) {
    o <- az_perm(m, as.numeric(seed) + b)
    s <- az_best_split(k[o], n[o], min_size)
    if (s$stat >= obs$stat) ge <- ge + 1L
  }
  list(index = obs$index, stat = obs$stat, p = (1 + ge) / (B + 1), B = B)
}

AZ_CP_EMPTY <- function() {
  data.frame(position = integer(0), stat = numeric(0), p = numeric(0),
             lo = integer(0), hi = integer(0), depth = integer(0))
}

# 二分割の再帰。各段で順列検定にかけ、棄却したときだけ下へ降りる。
az_changepoints <- function(k, n, alpha = 0.05, B = 999L, seed = 1L, min_size = 5L) {
  res <- list()
  rec <- function(lo, hi, depth, sd) {
    if (hi - lo + 1L < 2L * as.integer(min_size)) return(invisible(NULL))
    r <- az_perm_test(k[lo:hi], n[lo:hi], B = B, seed = sd, min_size = min_size)
    if (is.na(r$index) || r$p > alpha) return(invisible(NULL))
    pos <- lo + r$index - 1L
    res[[length(res) + 1L]] <<- data.frame(position = pos, stat = r$stat, p = r$p,
                                           lo = lo, hi = hi, depth = depth)
    rec(lo, pos, depth + 1L, sd + 7919)
    rec(pos + 1L, hi, depth + 1L, sd + 104729)
  }
  rec(1L, length(k), 0L, as.numeric(seed))
  if (!length(res)) return(AZ_CP_EMPTY())
  out <- do.call(rbind, res)
  out <- out[order(out$position), , drop = FALSE]
  row.names(out) <- NULL
  out
}

# 帰無較正(G-05)。節の並びを崩した系列に同じ手続きをかけ、
# 「変化点を 1 つ以上見つけてしまう率」を測る。名目水準 alpha に対する実測の偽陽性率。
az_null_calibration <- function(k, n, alpha = 0.05, B = 199L, reps = 100L,
                                seed = 1L, min_size = 5L) {
  reps <- as.integer(reps)
  m <- length(k)
  hits <- 0L
  for (r in seq_len(reps)) {
    o <- az_perm(m, as.numeric(seed) + r * 1013)
    cp <- az_changepoints(k[o], n[o], alpha = alpha, B = B,
                          seed = as.numeric(seed) + r, min_size = min_size)
    if (nrow(cp) > 0L) hits <- hits + 1L
  }
  list(reps = reps, hits = hits, fpr = hits / reps, alpha = alpha, B = as.integer(B))
}

# 割合の信頼区間。閉形式(Wilson)はブートストラップの照合相手として置く。
az_wilson_ci <- function(k, n, level = 0.95) {
  z <- stats::qnorm(1 - (1 - level) / 2)
  p <- k / n
  d <- 1 + z^2 / n
  centre <- (p + z^2 / (2 * n)) / d
  half <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / d
  list(lo = centre - half, hi = centre + half)
}

az_boot_ci <- function(k, n, B = 2000L, seed = 1L, level = 0.95) {
  B <- as.integer(B); n <- as.integer(n)
  p <- k / n
  u <- az_unif(B * n, seed)
  ps <- colMeans(matrix(u < p, nrow = n))
  a <- (1 - level) / 2
  q <- stats::quantile(ps, c(a, 1 - a), names = FALSE, type = 7)
  list(lo = q[1], hi = q[2])
}
