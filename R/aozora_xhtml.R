# 青空文庫 XHTML 版のパーサ(純関数のみ — N-02)。
# テキスト版とは独立の経路で本文を取り出し、G-02 二実装照合の相手方とする。
#
# 版のあいだの表記差は docs/notation.md の表に対応する。改行の表現は版で異なるため
# (テキスト版 LF / XHTML の br タグ)、照合は改行を除いた文字列で行う。
#
# 正規表現に後方参照を使わない — 使うと表現がバックスラッシュに依存し、
# ファイル生成の経路で落ちる事故が起きる(loop_001 の TOOL-MISUSE)。

az_xhtml_main <- function(html) {
  s <- regexpr('<div class="main_text">', html, fixed = TRUE)
  if (s == -1L) stop("div.main_text が見つからない")
  e <- regexpr('<div class="bibliographical_information">', html, fixed = TRUE)
  if (e == -1L) stop("div.bibliographical_information が見つからない")
  if (e <= s) stop("main_text と奥付の順序が想定と違う")
  inner <- substring(html, s + attr(s, "match.length"), e - 1L)
  sub("(?s)</div>[[:space:]]*$", "", inner, perl = TRUE)
}

az_unescape <- function(x) {
  x <- gsub("&lt;", "<", x, fixed = TRUE)
  x <- gsub("&gt;", ">", x, fixed = TRUE)
  x <- gsub("&quot;", AZ_DQ, x, fixed = TRUE)
  x <- gsub("&nbsp;", " ", x, fixed = TRUE)
  gsub("&amp;", "&", x, fixed = TRUE)   # 最後 — 二重復元を避ける
}

# 改行の文字クラス。バックスラッシュ表記を経路で落とさないため文字コードから組む。
AZ_NL_CLASS <- paste0("[", rawToChar(as.raw(c(13L, 10L))), "]")

AZ_DQ <- rawToChar(as.raw(34))
AZ_RE_WARICHU <- paste0("(?s)<span class=", AZ_DQ, "warichu", AZ_DQ, ">（(.*?)）</span>")
AZ_RE_GAIJI_IMG <- paste0("<img[^>]*class=", AZ_DQ, "gaiji", AZ_DQ, "[^>]*>")
AZ_RE_ALT <- paste0("^.*alt=", AZ_DQ, "([^", AZ_DQ, "]*)", AZ_DQ, ".*$")

az_xhtml_body <- function(html) {
  s <- az_xhtml_main(html)
  # 割注: テキスト版は ［＃割り注］正使［＃割り注終わり］ で丸括弧を持たない。
  # XHTML 版は span.warichu の中に （正使） と括弧つきで書く — 括弧は変換器の付加なので落とす。
  s <- gsub(AZ_RE_WARICHU, AZ_RE_1, s, perl = TRUE)
  # 返り点。テキスト版は ［＃レ］ の注記(記号説明に「［＃…］：返り点」と明記がある)で、
  # XHTML 版は <small><sub>レ</sub></small> の実文字として出る。
  # 返り点は字の脇に printed される読みの補助であって本文の文字列ではない。
  # 対照群 30 篇のうち 3 篇(女大学評論・徳育如何・慶応義塾の記)で G-02 が検出した。
  s <- gsub("(?s)<small><sub>.*?</sub></small>", "", s, perl = TRUE)
  s <- gsub("(?s)<rp>.*?</rp>", "", s, perl = TRUE)
  s <- gsub("(?s)<rt>.*?</rt>", "", s, perl = TRUE)
  # 外字は XHTML 版では二通りに現れる:
  #   (a) img.gaiji の画像 — その場に字がある
  #   (b) 本文中の ※ 一文字 + 直後(ルビの外)に span.notes の説明
  # どちらも 1 文字ぶんの代替文字に写す。説明の注記は字の代わりではないので落とす。
  s <- gsub(AZ_RE_GAIJI_IMG, AZ_GAIJI_CHAR, s, perl = TRUE)
  s <- gsub("<[^>]*>", "", s, perl = TRUE)
  s <- az_unescape(s)
  # 注記を落とす。**先行する ※ を巻き込まないこと** — ※ は字そのものの標識であって
  # 注記の一部ではない。巻き込むと外字が 5 文字ぶん消える(loop_001 で踏んだ)。
  s <- gsub(AZ_RE_NOTE_PLAIN, "", s, perl = TRUE)
  s <- gsub("※", AZ_GAIJI_CHAR, s, fixed = TRUE)
  gsub(AZ_NL_CLASS, "", s, perl = TRUE)
}

az_xhtml_gaiji <- function(html) {
  s <- az_xhtml_main(html)
  m <- gregexpr(AZ_RE_GAIJI_IMG, s, perl = TRUE)[[1]]
  if (m[1] == -1L) return(data.frame(alt = character(0), stringsAsFactors = FALSE))
  tags <- substring(s, as.integer(m), as.integer(m) + attr(m, "match.length") - 1L)
  data.frame(alt = az_unescape(sub(AZ_RE_ALT, AZ_RE_1, tags, perl = TRUE)),
             stringsAsFactors = FALSE)
}

az_xhtml_headings <- function(html) {
  s <- az_xhtml_main(html)
  re_o <- paste0("(?s)<h3 class=", AZ_DQ, "o-midashi", AZ_DQ, ">.*?</h3>")
  re_m <- paste0("(?s)<h4 class=", AZ_DQ, "mado-naka-midashi", AZ_DQ, ">.*?</h4>")
  m <- gregexpr(paste0(re_o, "|", re_m), s, perl = TRUE)[[1]]
  if (m[1] == -1L) stop("XHTML に見出しが見つからない")
  tags <- substring(s, as.integer(m), as.integer(m) + attr(m, "match.length") - 1L)
  level <- ifelse(substring(tags, 1L, 3L) == "<h3", "o", "mado")
  title <- az_unescape(gsub("<[^>]*>", "", tags, perl = TRUE))
  data.frame(level = level, title = title, stringsAsFactors = FALSE)
}

# 改行を除いた文字列として比較し、食い違えば最初の位置と前後を返す。
az_compare_bodies <- function(a_text, b_text) {
  a <- gsub(AZ_NL_CLASS, "", a_text, perl = TRUE)
  if (identical(a, b_text)) return(list(equal = TRUE, first_diff = NA_integer_, report = "一致"))
  ca <- strsplit(a, "", fixed = TRUE)[[1]]
  cb <- strsplit(b_text, "", fixed = TRUE)[[1]]
  n <- min(length(ca), length(cb))
  d <- which(ca[seq_len(n)] != cb[seq_len(n)])
  i <- if (length(d)) d[1] else n + 1L
  ctx <- function(v, i) paste0(v[max(1L, i - 25L):min(length(v), i + 25L)], collapse = "")
  list(equal = FALSE, first_diff = i,
       report = sprintf("長さ text=%d xhtml=%d / 最初の相違 %d | text: %s | xhtml: %s",
                        length(ca), length(cb), i, ctx(ca, i), ctx(cb, i)))
}
