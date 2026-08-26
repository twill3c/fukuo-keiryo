# 文体の指標(純関数のみ — N-02)。SPEC F-07 / F-08 / F-09。
#
# 形態素解析器は使わない(SPEC §5)。文末の表層形だけで判定し、
# 決めきれないものは unknown のまま下流へ運ぶ — 既定値に丸めない(AGENTS.md §4)。
#
# 規則は実測から起こした(docs/style_rules.md、2026-08-26)。
# 分類の順序は 敬体 → 文語 → 常体 → unknown。先に当たったものを採る。

AZ_RANGE_KANJI <- paste0("[", intToUtf8(0x4E00), "-", intToUtf8(0x9FFF), intToUtf8(0x3005), "]")
AZ_RANGE_HIRA  <- paste0("[", intToUtf8(0x3041), "-", intToUtf8(0x309F), "]")
AZ_RANGE_KATA  <- paste0("[", intToUtf8(0x30A1), "-", intToUtf8(0x30FF), "]")
AZ_WS <- paste0("[[:space:]", intToUtf8(0x3000), "]")

# 文末の終端記号と空白を落として、判定の対象になる末尾を得る。
AZ_RE_TERM <- paste0("[。？！」』）］】", intToUtf8(0x3000), "[:space:]]+$")
az_sentence_core <- function(x) sub(AZ_RE_TERM, "", x, perl = TRUE)

az_is_blank <- function(x) !nzchar(gsub(paste0(AZ_WS, "+"), "", x, perl = TRUE))

# 終助詞は素の述語の後ろに付く。判定は素の述語で行う。
AZ_SHU <- "(かい|かね|かしら|か|ね|よ|ぞ|ぜ|さ|わ|な|の)?"
AZ_KEITAI <- paste0("(ます|ました|ませぬ|ません|ませんでした|ましょう|まする|ますまい|",
                    "です|でした|でしょう|でござる|でござります|ございます|ございました)", AZ_SHU, "$")
# 文語の形。**対照群(福澤が書いた 30 篇)の実測で拡張してある**(2026-08-26)。
# 口語だけで較正した規則を文語のテキストに当てると判定不能が 31.5% に膨らんだ。
# 移植した分岐は対象データで較正し直す(HC-026)。
# 拡張したのは 形容詞の文語終止形(…し)/ 限定の「のみ」/ ラ変(あり をり えり めり)/
# 疑問の「や」/ 「也 哉 候」。いずれも本文側への影響を先に測ってから足した:
#   し → 本文 7 件(6 件が判定不能から文語へ・妥当)/ のみ → 7 件(全て判定不能から)/
#   あり類 → 1 件 / や・也哉候 → 0 件。
# **「り」で終わる形は足さなかった** — 本文の 18 件は「ばかり」「許り」など体言止めで文語ではない。
AZ_BUNGO <- paste0("(なり|たり|けり|べし|ごとし|ざる|ざり|らず|をり|えり|めり|せり|あり|",
                   "たれ|なれ|ずや|ず|べからず|しむ|のみ|し|や|也|哉|候)", AZ_SHU, "$")
# 常体は口語の素の述語。動詞のウ段・形容詞のイ・助動詞(た/だ/ない/う/よう/ん/まい/らしい)。
AZ_JOTAI <- paste0("([くぐすつぬぶむるう]|た|だ|ない|い|う|よう|ん|まい|らしい)", AZ_SHU, "$")

az_classify_ending <- function(x) {
  core <- az_sentence_core(x)
  out <- rep("unknown", length(core))
  out[grepl(AZ_JOTAI, core, perl = TRUE)] <- "常体"
  out[grepl(AZ_BUNGO, core, perl = TRUE)] <- "文語"
  out[grepl(AZ_KEITAI, core, perl = TRUE)] <- "敬体"
  out[!nzchar(core)] <- "unknown"
  out
}

az_count_class <- function(x, range) {
  m <- gregexpr(range, x, perl = TRUE)
  vapply(m, function(v) if (v[1] == -1L) 0L else length(v), integer(1))
}

# 文の表に指標を付ける。断片は落とさない(G-03 総和保存)。
# 空白のみの断片は kind = "blank" として区別し、統計の分母から外す。
az_register_table <- function(sent) {
  stopifnot("text" %in% names(sent))
  txt <- sent$text
  blank <- az_is_blank(txt)
  trimmed <- gsub(paste0(AZ_WS, "+"), "", txt, perl = TRUE)
  sent$nchar_raw <- nchar(txt)
  sent$nchar_trim <- nchar(trimmed)
  sent$kind <- ifelse(blank, "blank", "sentence")
  sent$register <- ifelse(blank, "blank", az_classify_ending(txt))
  # 会話の扱い(F-08)。本文の鉤括弧は閉じないので、開き鉤括弧を含む文を会話とみなす。
  sent$has_kagi <- grepl("「", txt, fixed = TRUE)
  sent$touten <- az_count_class(txt, "、")
  sent$kanji <- az_count_class(txt, AZ_RANGE_KANJI)
  sent$hira <- az_count_class(txt, AZ_RANGE_HIRA)
  sent$kata <- az_count_class(txt, AZ_RANGE_KATA)
  sent
}

# 敬体率などの割合。speech = "include"(会話込み) / "exclude"(会話除外)の二系統(F-08)。
az_register_rates <- function(tb, speech = c("include", "exclude")) {
  speech <- match.arg(speech)
  x <- tb[tb$kind == "sentence", , drop = FALSE]
  if (speech == "exclude") x <- x[!x$has_kagi, , drop = FALSE]
  n <- nrow(x)
  rate <- function(k) if (n == 0L) NA_real_ else sum(x$register == k) / n
  list(n = n, speech = speech,
       keitai = rate("敬体"), jotai = rate("常体"),
       bungo = rate("文語"), unknown = rate("unknown"))
}

# 節ごとの指標(F-09)。分母はいずれも空白を除いた字数。
az_section_metrics <- function(tb, speech = c("include", "exclude")) {
  speech <- match.arg(speech)
  x <- tb[tb$kind == "sentence", , drop = FALSE]
  if (speech == "exclude") x <- x[!x$has_kagi, , drop = FALSE]
  secs <- sort(unique(tb$section))
  safe <- function(num, den) if (den == 0) 0 else num / den
  do.call(rbind, lapply(secs, function(s) {
    y <- x[x$section == s, , drop = FALSE]
    den <- sum(y$nchar_trim)
    data.frame(
      section = s,
      part = if (nrow(y)) y$part[1] else NA_character_,
      chapter = if (nrow(y)) y$chapter[1] else NA_character_,
      n_sentences = nrow(y),
      chars = den,
      mean_len = if (nrow(y)) mean(y$nchar_trim) else 0,
      median_len = if (nrow(y)) stats::median(y$nchar_trim) else 0,
      touten_rate = safe(sum(y$touten), den),
      kanji_rate = safe(sum(y$kanji), den),
      hira_rate = safe(sum(y$hira), den),
      kata_rate = safe(sum(y$kata), den),
      keitai_rate = if (nrow(y)) sum(y$register == "敬体") / nrow(y) else NA_real_,
      unknown_rate = if (nrow(y)) sum(y$register == "unknown") / nrow(y) else NA_real_,
      speech = speech,
      stringsAsFactors = FALSE
    )
  }))
}
