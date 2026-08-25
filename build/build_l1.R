# L1: 素材の取得物から本文・章・節・文を確定して data/l1*.json を書く。
# 使い方: Rscript build/build_l1.R
# 出力の最後に done マーカーを出す。パイプで包んで成否判定しないこと(HC-002 / AGENTS.md §4)。
suppressPackageStartupMessages(library(jsonlite))
for (f in list.files("R", pattern = "[.]R$", full.names = TRUE)) source(f, encoding = "UTF-8")
source("build/io.R", encoding = "UTF-8")

pins <- az_read_pins("data/pins.csv")
zip_path <- file.path("data", "raw", basename(pins$url[pins$id == "text1864"]))
html_path <- file.path("data", "raw", basename(pins$url[pins$id == "xhtml1864"]))
az_verify_pin(pins, "text1864", zip_path)
az_verify_pin(pins, "xhtml1864", html_path)
cat("G-01 pin 照合: ok
")

txt <- az_read_text_zip(zip_path)
parts <- az_txt_split(txt)
p <- az_txt_parse(parts$body)
stopifnot(identical(az_txt_restore(p), parts$body))
cat("G-03 往復検査: exact
")

h <- az_headings(p)
sec <- az_sections(p, h)
stopifnot(sum(nchar(sec$text)) + sum(nchar(h$title)) == nchar(p$text))
cat("G-03 総和保存: ok
")

cmp <- az_compare_bodies(p$text, az_xhtml_body(az_read_xhtml(html_path)))
if (!cmp$equal) stop("G-02 二実装照合に失敗: ", cmp$report)
cat("G-02 二実装照合: 一致
")

sent <- do.call(rbind, lapply(seq_len(nrow(sec)), function(i) {
  s <- az_split_sentences(sec$text[i])
  if (!length(s)) return(NULL)
  data.frame(section = i, idx = seq_along(s), nchar = nchar(s), text = s,
             stringsAsFactors = FALSE)
}))
stopifnot(sum(sent$nchar) == sum(nchar(sec$text)))
cat("G-03 文の総和保存: ok
")

sec$n_sentences <- as.integer(table(factor(sent$section, levels = seq_len(nrow(sec)))))
sec$nchar <- nchar(sec$text)

meta <- list(
  source = "青空文庫 card1864 福翁自伝",
  pins = pins[, c("id", "url", "sha256", "fetched_at")],
  body_chars = nchar(p$text),
  preface_chars = sec$nchar[sec$part == "preface"],
  chapters = sum(h$level == "o"),
  sections = sum(h$level == "mado"),
  sentences = nrow(sent),
  gaiji = nrow(p$gaiji),
  notes = nrow(p$notes)
)
write_json(list(meta = meta, sections = sec[, setdiff(names(sec), "text")]),
           "data/l1.json", auto_unbox = TRUE, pretty = TRUE)
write_json(sent, "data/l1_sentences.json", auto_unbox = TRUE)

cat(sprintf("本文 %d 字 / 序 %d 字 / 章 %d / 節 %d / 文 %d / 外字 %d / 注記 %d
",
            meta$body_chars, meta$preface_chars, meta$chapters, meta$sections,
            meta$sentences, meta$gaiji, meta$notes))
cat("done build_l1
")
