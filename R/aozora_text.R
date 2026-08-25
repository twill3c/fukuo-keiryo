# 青空文庫テキスト版のパーサ(純関数のみ — N-02)。
#
# 記法の定義は docs/notation.md(2026-08-26 実測)に対応する:
#   《…》 ルビ / ｜ ルビ始点 / ［＃…］ 入力者注 / ※［＃…］ 外字
#
# 外字は本文では 1 文字を占めるので、代替文字 1 文字に写像し、原表記を対応表に残す。

AZ_GAIJI_CHAR <- "〓"

# 正規表現の後方参照。ヒアドキュメント経由でバックスラッシュが落ちる事故を避け、
# 文字コードから組み立てる(loop_001 の TOOL-MISUSE)。
# 入力者注は入れ子になることがある(例: 「…」は底本では「※［＃「弋＋頁」、104-12］」)。
# 入れ子を許さない正規表現は内側の ］ で閉じてしまい、残骸が本文に残る。
# G-02(二実装照合)がこれを検出した — loop_001。
AZ_RE_INNER <- "※?［＃[^］]*］"
AZ_RE_NOTE <- paste0("※?［＃(?:[^［］]|", AZ_RE_INNER, ")*］")
# ※ を巻き込まない版(XHTML 側で使う。※ は字の標識であって注記の一部ではない)。
AZ_RE_NOTE_PLAIN <- paste0("［＃(?:[^［］]|", AZ_RE_INNER, ")*］")

AZ_RE_1 <- paste0(rawToChar(as.raw(92)), "1")
AZ_RE_2 <- paste0(rawToChar(as.raw(92)), "2")

# 配布テキストを 前付 / 本文 / 奥付 に分ける。三つを連結すると原文に戻る。
az_txt_split <- function(txt) {
  m <- gregexpr("(?m)^-{20,}\r?$", txt, perl = TRUE)[[1]]
  if (length(m) < 2L || m[1] == -1L) stop("記号説明のルーラー行が 2 本見つからない")
  hdr_end <- as.integer(m[2]) + attr(m, "match.length")[2] - 1L
  f <- gregexpr("(?m)^底本：", txt, perl = TRUE)[[1]]   # ^底本：
  if (f[1] == -1L) stop("奥付(底本：)が見つからない")
  if (length(f) > 1L) stop("行頭の '底本：' が複数ある — 境界を一意に決められない")
  foot_start <- as.integer(f[1])
  list(
    header = substring(txt, 1L, hdr_end),
    body   = substring(txt, hdr_end + 1L, foot_start - 1L),
    footer = substring(txt, foot_start, nchar(txt))
  )
}

# 本文から記法を取り除き、取り除いた位置と原表記を残す。
az_txt_parse <- function(body) {
  ch <- strsplit(body, "", fixed = TRUE)[[1]]
  n <- length(ch)
  pat <- paste0(AZ_RE_NOTE, "|《[^》]*》|｜")
  m <- gregexpr(pat, body, perl = TRUE)[[1]]
  keep <- rep(TRUE, n)
  starts <- integer(0); lens <- integer(0); raws <- character(0); types <- character(0)
  if (m[1] != -1L) {
    starts <- as.integer(m); lens <- attr(m, "match.length")
    # substring() を長い原文に対して 1 万回超え呼ぶと O(n*m) になる。
    # 文字ベクトル ch から切り出す(切り出し長の合計にしか比例しない)。
    raws <- vapply(seq_along(starts),
                   function(k) paste0(ch[starts[k]:(starts[k] + lens[k] - 1L)], collapse = ""),
                   character(1))
    head1 <- ch[starts]
    types <- ifelse(head1 == "※", "gaiji",
             ifelse(head1 == "［", "note",
             ifelse(head1 == "《", "ruby", "bar")))
    # 一括でマスクを立てる。1 万回超のスライス代入はベクタ全体の複写を招く。
    idx <- unlist(mapply(seq.int, starts, starts + lens - 1L, SIMPLIFY = FALSE),
                  use.names = FALSE)
    keep[idx] <- FALSE
    g <- which(types == "gaiji")
    if (length(g)) { ch[starts[g]] <- AZ_GAIJI_CHAR; keep[starts[g]] <- TRUE }
  }
  cum <- cumsum(keep)
  clean <- paste0(ch[keep], collapse = "")
  pos <- integer(length(starts))
  if (length(starts)) {
    before <- ifelse(starts == 1L, 0L, cum[pmax(starts - 1L, 1L)])
    pos <- ifelse(types == "gaiji", cum[starts], before + 1L)
  }
  if (grepl("［＃", clean, fixed = TRUE)) {
    j <- regexpr("［＃", clean, fixed = TRUE)
    stop("記法の除去に取りこぼしがある(入れ子の可能性): ",
         substring(clean, j, j + 60L))
  }
  ops <- data.frame(pos = pos, type = types, raw = raws, stringsAsFactors = FALSE)
  list(
    text  = clean,
    ops   = ops,
    gaiji = ops[ops$type == "gaiji", c("pos", "raw"), drop = FALSE],
    notes = ops[ops$type == "note",  c("pos", "raw"), drop = FALSE]
  )
}

# 往復検査: 取り除いた記法を元の位置へ戻すと原文に一致する。
az_txt_restore <- function(p) {
  ch <- strsplit(p$text, "", fixed = TRUE)[[1]]
  ops <- p$ops
  if (nrow(ops) == 0L) return(p$text)
  out <- vector("list", 2L * nrow(ops) + 1L)
  j <- 0L; prev <- 1L
  for (k in seq_len(nrow(ops))) {
    pk <- ops$pos[k]
    if (pk > prev) { j <- j + 1L; out[[j]] <- ch[prev:(pk - 1L)] }
    j <- j + 1L; out[[j]] <- ops$raw[k]
    prev <- if (ops$type[k] == "gaiji") pk + 1L else pk
  }
  if (prev <= length(ch)) { j <- j + 1L; out[[j]] <- ch[prev:length(ch)] }
  paste0(unlist(out[seq_len(j)]), collapse = "")
}

# 見出し注記から章(大見出し)と節(窓中見出し)を取り出す。
# 注記の直前が見出し語であることを検査する — 破れたら黙って進まず落とす(T-020)。
az_headings <- function(p) {
  notes <- p$notes
  if (nrow(notes) == 0L) stop("入力者注が 1 件も無い")
  re <- "^［＃「(.*)」は(大見出し|窓中見出し)］$"
  hit <- grepl(re, notes$raw, perl = TRUE)
  if (!any(hit)) stop("見出し注記が見つからない")
  title <- sub(re, AZ_RE_1, notes$raw[hit], perl = TRUE)
  kind  <- sub(re, AZ_RE_2, notes$raw[hit], perl = TRUE)
  level <- ifelse(kind == "大見出し", "o", "mado")
  pos <- notes$pos[hit]
  start <- pos - nchar(title)
  end <- pos - 1L
  got <- substring(p$text, start, end)
  bad <- which(got != title)
  if (length(bad)) {
    stop("見出し注記の直前が見出し語と一致しない: ",
         paste0(sprintf("[%s] 期待 '%s' / 実際 '%s'", pos[bad], title[bad], got[bad]),
                collapse = " ; "))
  }
  data.frame(level = level, title = title, start = start, end = end,
             stringsAsFactors = FALSE)
}

# 章・節に切り分ける。最初の大見出しより前は preface(石河幹明の序)として分離する。
az_sections <- function(p, h) {
  n <- nchar(p$text)
  first_o <- which(h$level == "o")[1]
  if (is.na(first_o)) stop("大見出しが 1 件も無い")
  starts <- h$end + 1L
  ends <- c(h$start[-1] - 1L, n)
  pre_text <- if (h$start[1] > 1L) substring(p$text, 1L, h$start[1] - 1L) else ""
  chapter <- character(nrow(h))
  cur <- NA_character_
  for (i in seq_len(nrow(h))) {
    if (h$level[i] == "o") cur <- h$title[i]
    chapter[i] <- cur
  }
  body_df <- data.frame(
    part = "body", level = h$level, chapter = chapter, title = h$title,
    start = starts, end = ends,
    text = substring(p$text, starts, ends),
    stringsAsFactors = FALSE
  )
  pre_df <- data.frame(
    part = "preface", level = NA_character_, chapter = NA_character_,
    title = NA_character_, start = 1L, end = h$start[1] - 1L, text = pre_text,
    stringsAsFactors = FALSE
  )
  rbind(pre_df, body_df)
}

# 文分割。文末記号に続く閉じ括弧は文に含める。
# 鉤括弧の内側は保護しない — 本文の鉤括弧は閉じないので状態機械が成立しない(docs/notation.md)。
az_split_sentences <- function(x) {
  if (!nzchar(x)) return(character(0))
  m <- gregexpr("[。？！]+[」』）］】]*", x, perl = TRUE)[[1]]
  if (m[1] == -1L) return(x)
  ends <- as.integer(m) + attr(m, "match.length") - 1L
  starts <- c(1L, ends[-length(ends)] + 1L)
  out <- substring(x, starts, ends)
  last <- ends[length(ends)]
  if (last < nchar(x)) out <- c(out, substring(x, last + 1L, nchar(x)))
  out
}
