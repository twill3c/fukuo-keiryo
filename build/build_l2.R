# L2: 文体の指標を算出して data/l2.json を書く。
# 使い方: Rscript build/build_l2.R
suppressPackageStartupMessages(library(jsonlite))
for (f in list.files("R", pattern = "[.]R$", full.names = TRUE)) source(f, encoding = "UTF-8")
source("build/io.R", encoding = "UTF-8")

pins <- az_read_pins("data/pins.csv")
zip_path <- file.path("data", "raw", basename(pins$url[pins$id == "text1864"]))
az_verify_pin(pins, "text1864", zip_path)

p <- az_txt_parse(az_txt_split(az_read_text_zip(zip_path))$body)
h <- az_headings(p)
sec <- az_sections(p, h)
sent <- do.call(rbind, lapply(seq_len(nrow(sec)), function(i) {
  x <- az_split_sentences(sec$text[i])
  if (!length(x)) return(NULL)
  data.frame(section = i, idx = seq_along(x), text = x, part = sec$part[i],
             chapter = sec$chapter[i], stringsAsFactors = FALSE)
}))
tb <- az_register_table(sent)

# G-03: 断片を一つも落としていない
stopifnot(sum(tb$nchar_raw) == sum(nchar(sec$text)))
cat("G-03 断片の総和保存: ok
")

body <- tb[tb$part == "body", , drop = FALSE]
pre <- tb[tb$part == "preface" & tb$kind == "sentence", , drop = FALSE]

rates <- lapply(c("include", "exclude"), function(sp) az_register_rates(body, sp))
names(rates) <- c("include", "exclude")

# 十分位の敬体率(両系統)。位置は本文の文の並び順。
decile <- function(sp) {
  x <- body[body$kind == "sentence", , drop = FALSE]
  if (sp == "exclude") x <- x[!x$has_kagi, , drop = FALSE]
  n <- nrow(x)
  g <- pmin(10L, as.integer((seq_len(n) - 1L) * 10L / n) + 1L)
  vapply(1:10, function(d) mean(x$register[g == d] == "敬体"), numeric(1))
}
dec <- list(include = decile("include"), exclude = decile("exclude"))

metrics <- do.call(rbind, lapply(c("include", "exclude"), function(sp) az_section_metrics(tb, sp)))

write_json(list(
  rates = rates,
  decile_keitai = dec,
  preface = list(n = nrow(pre),
                 bungo = mean(pre$register == "文語"),
                 registers = as.list(table(pre$register))),
  sections = metrics
), "data/l2.json", auto_unbox = TRUE, pretty = TRUE, na = "null")

fmt <- function(v) paste(sprintf("%.1f", v * 100), collapse = " ")
cat(sprintf("本文の文 %d(会話込み) / %d(会話除外)
", rates$include$n, rates$exclude$n))
cat(sprintf("敬体 %.1f%% / 常体 %.1f%% / 文語 %.1f%% / 判定不能 %.1f%%  [会話込み]
",
            rates$include$keitai * 100, rates$include$jotai * 100,
            rates$include$bungo * 100, rates$include$unknown * 100))
cat(sprintf("敬体 %.1f%% / 常体 %.1f%% / 文語 %.1f%% / 判定不能 %.1f%%  [会話除外]
",
            rates$exclude$keitai * 100, rates$exclude$jotai * 100,
            rates$exclude$bungo * 100, rates$exclude$unknown * 100))
cat("敬体率 十分位 [会話込み]: ", fmt(dec$include), "
")
cat("敬体率 十分位 [会話除外]: ", fmt(dec$exclude), "
")
cat(sprintf("序(石河幹明)の文 %d 件 — 文語 %.0f%%
", nrow(pre), mean(pre$register == "文語") * 100))
cat("done build_l2
")
