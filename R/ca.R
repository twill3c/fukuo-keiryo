# 対応分析(純関数 — N-02)。SPEC F-14。
#
# 定義そのものを実装する。P = N/総和、行質量 r、列質量 c、
# 標準化残差 S = (P - r c^T) / sqrt(r c^T) を特異値分解し、
# 主座標 行 = D_r^{-1/2} U D、列 = D_c^{-1/2} V D を返す。
# 総イナーシャ sum(特異値^2) は カイ二乗/総和 に等しい — これが閉形式のオラクル(T-040)。
# ca パッケージとの一致は T-041 が別に検査する(二実装照合)。

az_ca <- function(m) {
  stopifnot(is.matrix(m), all(m >= 0), sum(m) > 0)
  N <- sum(m)
  P <- m / N
  r <- rowSums(P)
  cm <- colSums(P)
  if (any(r <= 0) || any(cm <= 0)) stop("質量 0 の行または列がある — 先に畳むこと")
  E <- outer(r, cm)
  S <- (P - E) / sqrt(E)
  d <- svd(S)
  k <- min(nrow(m), ncol(m)) - 1L
  sv <- d$d[seq_len(k)]
  U <- d$u[, seq_len(k), drop = FALSE]
  V <- d$v[, seq_len(k), drop = FALSE]
  row_coord <- sweep(U, 2L, sv, "*") / sqrt(r)
  col_coord <- sweep(V, 2L, sv, "*") / sqrt(cm)
  dimnames(row_coord) <- list(rownames(m), paste0("dim", seq_len(k)))
  dimnames(col_coord) <- list(colnames(m), paste0("dim", seq_len(k)))
  list(sv = sv, inertia = sv^2, prop = sv^2 / sum(sv^2),
       row_mass = r, col_mass = cm,
       row_coord = row_coord, col_coord = col_coord)
}
