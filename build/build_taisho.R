# L5: 対照群(福澤が書いた 30 篇)と特徴語のページ・図を out/ に足す。
# 使い方: Rscript build/build_taisho.R (build/build_site.R の後に走らせる)
suppressPackageStartupMessages({library(jsonlite); library(ggplot2)})
for (f in list.files("R", pattern = "[.]R$", full.names = TRUE)) source(f, encoding = "UTF-8")
source("build/io.R", encoding = "UTF-8")

OUT <- "out"
dir.create(file.path(OUT, "fig"), recursive = TRUE, showWarnings = FALSE)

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
body <- tb[tb$part == "body" & tb$kind == "sentence", , drop = FALSE]

d <- az_load_taisho(".")
w <- d$works
ws <- d$sent[d$sent$kind == "sentence", , drop = FALSE]
stopifnot(all(w$roundtrip), all(w$g02))
cat(sprintf("対照群 %d 篇 / 文 %d(往復検査 exact %d・二実装照合 一致 %d)\n",
            nrow(w), nrow(ws), sum(w$roundtrip), sum(w$g02)))

pct <- function(v, dg = 1) sprintf(paste0("%.", dg, "f%%"), v * 100)
num <- function(v) formatC(v, format = "d", big.mark = ",")
reg_lv <- c("敬体", "常体", "文語", "判定不能")
lab <- function(r) ifelse(r == "unknown", "判定不能", r)

# ---- 図: 二標本の構成 ------------------------------------------------------
mk_share <- function(x, name) {
  v <- vapply(reg_lv, function(r) sum(lab(x$register) == r), integer(1))
  data.frame(sample = name, register = reg_lv, share = v / sum(v),
             n = v, stringsAsFactors = FALSE)
}
cmp <- rbind(mk_share(body, "話した(福翁自伝・口述)"), mk_share(ws, "書いた(30 篇)"))
az_save_svg(az_plot_register_compare(cmp), file.path(OUT, "fig", "compare.svg"),
            width = 8, height = 2.6)

# ---- 図: 作品ごとの文語率 --------------------------------------------------
bw <- do.call(rbind, lapply(seq_len(nrow(w)), function(i) {
  ci <- az_wilson_ci(w$bun[i], w$n[i])
  data.frame(title = w$title[i], kind = "書いた", n = w$n[i], bun = w$bun[i],
             rate = w$bun[i] / w$n[i], lo = ci$lo, hi = ci$hi, stringsAsFactors = FALSE)
}))
jb <- sum(body$register == "文語"); jn <- nrow(body)
jci <- az_wilson_ci(jb, jn)
bw <- rbind(bw, data.frame(title = "福翁自伝(口述)", kind = "話した(口述)", n = jn,
                           bun = jb, rate = jb / jn, lo = jci$lo, hi = jci$hi,
                           stringsAsFactors = FALSE))
az_save_svg(az_plot_work_bungo(bw), file.path(OUT, "fig", "bungo.svg"),
            width = 8, height = 6.4)

# ---- 図: 口述と書字を分ける文字 2-gram ------------------------------------
tg <- az_ngrams(paste0(sec$text[sec$part == "body"], collapse = ""), 2L)
rf <- az_ngrams(paste0(ws$text, collapse = ""), 2L)
k_spoken <- az_keyness_table(tg, rf, min_count = 20L, top = 12L)
k_written <- az_keyness_table(rf, tg, min_count = 20L, top = 12L)
k_spoken$kind <- "口述(福翁自伝)"
k_written$kind <- "書字(30 篇)"
k_written$score <- -k_written$score
kk <- rbind(k_spoken[, c("gram", "score", "kind")], k_written[, c("gram", "score", "kind")])
az_save_svg(az_plot_keyness(kk), file.path(OUT, "fig", "keyness.svg"),
            width = 8, height = 5.6)
cat("図 3 枚を書いた\n")

# ---- 章ごとの特徴語 --------------------------------------------------------
chapters <- unique(body$chapter)
ch_key <- do.call(rbind, lapply(chapters, function(ch) {
  tgt <- az_ngrams(paste0(body$text[body$chapter == ch], collapse = ""), 2L)
  ref <- az_ngrams(paste0(body$text[body$chapter != ch], collapse = ""), 2L)
  kt <- az_keyness_table(tgt, ref, min_count = 8L, top = 6L)
  df <- data.frame(ch, paste(kt$gram, collapse = "　"), stringsAsFactors = FALSE)
  names(df) <- c("chapter", "grams")
  df
}))

# ---- ページ: 書いた文と話した文 -------------------------------------------
kei1 <- ws$text[ws$register == "敬体"][1]
w_rows <- do.call(rbind, lapply(order(-w$n), function(i) {
  data.frame(title = w$title[i], n = num(w$n[i]),
             bungo = pct(w$bun[i] / w$n[i]),
             jotai = pct(w$jou[i] / w$n[i]),
             unk = pct(w$unk[i] / w$n[i]), stringsAsFactors = FALSE)
}))
cmp_rows <- data.frame(
  sample = c("話した(福翁自伝・口述)", "書いた(30 篇)"),
  n = c(num(nrow(body)), num(nrow(ws))),
  kei = c(pct(mean(body$register == "敬体")), pct(mean(ws$register == "敬体"), 2)),
  jou = c(pct(mean(body$register == "常体")), pct(mean(ws$register == "常体"))),
  bun = c(pct(mean(body$register == "文語")), pct(mean(ws$register == "文語"))),
  unk = c(pct(mean(body$register == "unknown")), pct(mean(ws$register == "unknown"))),
  stringsAsFactors = FALSE)

body_taishou <- paste0(
  '<p class="lead">同じ人が書いた文章と、同じ人が話した(口述された)文章を並べる。',
  "対照は<strong>福澤諭吉自身の作品だけ</strong>に限った。他の著者とは比べない。</p>",
  az_figure("fig/compare.svg", "二つの標本の文末辞の構成。", speech = "include",
            alt = "口述と書字の文末辞構成を比べた積み上げ横棒グラフ"),
  az_table(c("標本", "文", "敬体", "常体", "文語", "判定不能"), cmp_rows),
  '<div class="note"><strong>同じ人物である。</strong>',
  "書けば文語が ", pct(mean(ws$register == "文語")), "、敬体は ",
  num(sum(ws$register == "敬体")), " 文しかない。話せば常体が ",
  pct(mean(body$register == "常体")), "、敬体が ", pct(mean(body$register == "敬体")),
  " で、文語は ", pct(mean(body$register == "文語")), " に落ちる。",
  "変わったのは人ではなく<strong>書くか話すか</strong>である。</div>",
  "<h2>書字 5,017 文のうち、敬体はただ 1 文</h2>",
  "<p>その 1 文は『学問のすすめ』にある。しかも<strong>教師が子供に話しかける場面の引用</strong>である。</p>",
  '<blockquote class="quote">', az_esc(substring(kei1, max(1, nchar(kei1) - 90), nchar(kei1))),
  "</blockquote>",
  "<p>書いた文章の中で敬体が現れるのは、<strong>誰かが話している場面を写すとき</strong>だけだった。",
  "福翁自伝の敬体 ", pct(mean(body$register == "敬体")), " は、まさにその「話している」が本文になったものである。</p>",
  "<h2>作品ごとの文語率</h2>",
  az_figure("fig/bungo.svg", "作品ごとの文語率と 95% 信頼区間。福翁自伝だけが下端に離れる。",
            speech = "include",
            alt = "作品ごとの文語率を点と信頼区間で示した図。福翁自伝だけが極端に低い"),
  az_table(c("作品", "文", "文語", "常体", "判定不能"), w_rows),
  "<h2>どう選んだか</h2>",
  "<p>青空文庫の福澤諭吉のページには <strong>43 作</strong>が公開されている。",
  "そこから次の規則で 30 篇を採った。</p>",
  "<ul>",
  "<li><strong>著者が福沢諭吉ひとり</strong> — 『アメリカ独立宣言』(訳)、",
  "『修身要領』(慶應義塾との共著)、『瘠我慢の説』の往復書簡(勝海舟・榎本武揚を含む)を外した</li>",
  "<li><strong>文字遣いが新字新仮名</strong> — 分類規則はひらがなの表層形で判定するので、",
  "旧字旧仮名では当たらない。この規則で 11 作が外れた</li>",
  "<li><strong>福翁自伝そのものを外す</strong></li>",
  "</ul>",
  '<div class="note">この規則で外れたものの中に、',
  "<strong>「明治三十一年三月十二日三田演説会に於ける演説」</strong>がある。",
  "口述でも書字でもない<strong>演説</strong>という第三の層で、対照として最も面白かったはずだが、",
  "旧字旧仮名なので分類規則が当たらない。<strong>題名で判断せず、本文を見て外した。</strong></div>",
  "<h2>この対照が成立している根拠</h2>",
  "<p>30 篇すべてについて、記法除去の往復検査が exact で、",
  "テキスト版と XHTML 版から独立に取り出した本文が一致している。",
  "後者の照合は、この 30 篇で<strong>返り点の取りこぼしを 3 篇ぶん検出した</strong> — ",
  "テキスト版は返り点を注記で書き、XHTML 版は実文字で出す。福翁自伝だけを見ていたときには現れなかった形である。</p>"
)

# ---- ページ: 特徴語 --------------------------------------------------------
ks_rows <- data.frame(
  rank = seq_len(nrow(k_spoken)),
  spoken = k_spoken$gram,
  g2s = sprintf("%.0f", k_spoken$g2),
  written = k_written$gram,
  b2 = sprintf("%.0f", k_written$g2),
  stringsAsFactors = FALSE)

body_tokuchou <- paste0(
  '<p class="lead">形態素解析器を使わずに特徴語を出す。単位は<strong>文字 2-gram</strong>、',
  "指標は対数尤度比(Dunning の G<sup>2</sup>)。</p>",
  "<h2>口述と書字を分ける文字列</h2>",
  az_figure("fig/keyness.svg", "口述(福翁自伝)と書字(30 篇)を分ける文字 2-gram。",
            speech = "include",
            alt = "文字2-gramの対数尤度比を左右に振り分けた棒グラフ"),
  az_table(c("順", "口述に偏る", "対数尤度比", "書字に偏る", "対数尤度比"), ks_rows),
  '<div class="note">口述側に出るのは「と云」「云う」「ない」「て居」、',
  "そして<strong>「ソレ」</strong>である。",
  "「ソレ」は福翁自伝に ", num(sum(tg[["ソレ"]])), " 回現れ、書字 30 篇には<strong>一度も出ない</strong>。",
  "カタカナで書かれた指示詞は、速記者が耳で聞いた音をそのまま写した痕跡と読める。",
  "書字側に出るのは「なり」「ざる」「らず」「べし」— 文語の助動詞である。</div>",
  "<h2>章ごとの特徴</h2>",
  "<p>各章を、その章以外の本文全体と比べたときに偏る 2-gram を 6 つずつ。</p>",
  az_table(c("章", "特徴的な 2-gram"), ch_key, cls = "keys"),
  "<h2>方法と限界</h2>",
  "<ul>",
  "<li>単位は文字 2-gram。語の切れ目とは一致しないので、",
  "「と云」のように<strong>語をまたぐ断片</strong>が上位に来る。それ自体が話し方の癖を写している</li>",
  "<li>合計 20 回以上現れる 2-gram に限った。まれな組み合わせは対数尤度比が不安定になる</li>",
  "<li>対数尤度比は<strong>偏りの強さ</strong>であって重要さではない。頻度の高い機能的な文字列が上位に来やすい</li>",
  "</ul>"
)

for (k in c("taishou", "tokuchou")) {
  pg <- if (k == "taishou")
    list(title = "書いた文と話した文", body = body_taishou) else
    list(title = "特徴語", body = body_tokuchou)
  az_write_text(az_page(title = pg$title, nav_current = k, body = pg$body),
                file.path(OUT, paste0(k, ".html")))
}
cat("ページ 2 枚を書いた\n")
cat("done build_taisho\n")
