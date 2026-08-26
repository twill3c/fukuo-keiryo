# 特徴語(キーネス)。SPEC F-10。純関数のみ — N-02。
#
# 形態素解析器を使わない(SPEC §5)ので、単位は**文字 n-gram**。
# 対数尤度比(Dunning の G2)で、対象と参照のどちらに偏っているかを測る。
#   E1 = n1(a+b)/(n1+n2), E2 = n2(a+b)/(n1+n2)
#   G2 = 2( a ln(a/E1) + b ln(b/E2) )   ただし 0 ln 0 = 0
# 符号は対象側の相対頻度が参照側以上なら +1、そうでなければ -1。

az_keyness <- function(a, n1, b, n2) {
  tot <- a + b
  e1 <- n1 * tot / (n1 + n2)
  e2 <- n2 * tot / (n1 + n2)
  t1 <- ifelse(a > 0, a * log(a / e1), 0)
  t2 <- ifelse(b > 0, b * log(b / e2), 0)
  g2 <- 2 * (t1 + t2)
  g2[!is.finite(g2)] <- 0
  list(g2 = g2, sign = ifelse(a / n1 >= b / n2, 1, -1))
}

# 文字 n-gram の数え上げ。空白と改行は先に落とす。
az_ngrams <- function(x, k = 2L) {
  s <- gsub(paste0(AZ_WS, "+"), "", paste0(x, collapse = ""), perl = TRUE)
  ch <- strsplit(s, "", fixed = TRUE)[[1]]
  n <- length(ch)
  if (n < k) return(table(character(0)))
  idx <- seq_len(n - k + 1L)
  g <- do.call(paste0, lapply(seq_len(k), function(j) ch[idx + j - 1L]))
  table(g)
}

# 対象と参照の n-gram 表からキーネスの表を作る。
az_keyness_table <- function(target, reference, min_count = 5L, top = 20L) {
  keys <- union(names(target), names(reference))
  a <- as.integer(target[keys]); a[is.na(a)] <- 0L
  b <- as.integer(reference[keys]); b[is.na(b)] <- 0L
  n1 <- sum(target); n2 <- sum(reference)
  kn <- az_keyness(a, n1, b, n2)
  d <- data.frame(gram = keys, a = a, b = b,
                  rate_target = a / n1, rate_reference = b / n2,
                  g2 = kn$g2, sign = kn$sign, stringsAsFactors = FALSE)
  d <- d[(d$a + d$b) >= min_count, , drop = FALSE]
  d$score <- d$g2 * d$sign
  d <- d[order(-d$score), , drop = FALSE]
  row.names(d) <- NULL
  if (is.finite(top) && nrow(d) > top) d[seq_len(top), , drop = FALSE] else d
}
