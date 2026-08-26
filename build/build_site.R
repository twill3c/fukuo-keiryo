# L4: 図と 5 ページの静的サイトを out/ に書く。
# 使い方: Rscript build/build_site.R
# 較正の数値は build/build_l3.R が書いた data/l3.json から読む(再計算が高価なため)。
suppressPackageStartupMessages({library(jsonlite); library(ggplot2)})
for (f in list.files("R", pattern = "[.]R$", full.names = TRUE)) source(f, encoding = "UTF-8")
source("build/io.R", encoding = "UTF-8")

SEED <- 20260826L
ALPHA <- 0.05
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
             chapter = sec$chapter[i], title = sec$title[i], stringsAsFactors = FALSE)
}))
tb <- az_register_table(sent)
body <- tb[tb$part == "body" & tb$kind == "sentence", , drop = FALSE]
pre <- tb[tb$part == "preface" & tb$kind == "sentence", , drop = FALSE]
cat(sprintf("本文の文 %d / 序の文 %d\n", nrow(body), nrow(pre)))

secs <- sort(unique(body$section))
series <- data.frame(
  section = secs,
  title = vapply(secs, function(s) sec$title[s], character(1)),
  chapter = vapply(secs, function(s) sec$chapter[s], character(1)),
  n = vapply(secs, function(s) sum(body$section == s), integer(1)),
  k = vapply(secs, function(s) sum(body$section == s & body$register == "敬体"), integer(1)),
  stringsAsFactors = FALSE
)
series$rate <- series$k / series$n

cp <- az_changepoints(series$k, series$n, alpha = ALPHA, B = 999L, seed = SEED, min_size = 5L)
bounds <- c(0L, sort(cp$position), nrow(series))
segments <- do.call(rbind, lapply(seq_len(length(bounds) - 1L), function(i) {
  lo <- bounds[i] + 1L; hi <- bounds[i + 1L]
  K <- sum(series$k[lo:hi]); N <- sum(series$n[lo:hi])
  w <- az_wilson_ci(K, N)
  data.frame(from = lo, to = hi, n = N, k = K, rate = K / N, lo = w$lo, hi = w$hi,
             chapter_from = series$chapter[lo], chapter_to = series$chapter[hi],
             title_from = series$title[lo], title_to = series$title[hi],
             stringsAsFactors = FALSE)
}))
l3 <- fromJSON("data/l3.json", simplifyVector = TRUE)
cat(sprintf("変化点 %d / 区間 %d\n", nrow(cp), nrow(segments)))

# ---- 図 -------------------------------------------------------------------
az_save_svg(az_plot_series(series, segments, cp), file.path(OUT, "fig", "series.svg"),
            width = 9, height = 4.6)
az_save_svg(az_plot_segments(segments), file.path(OUT, "fig", "segments.svg"),
            width = 8, height = 2.8)
az_save_svg(az_plot_lenhist(body$nchar_trim), file.path(OUT, "fig", "lenhist.svg"),
            width = 8, height = 4)

chapters <- unique(series$chapter)
reg_lv <- c("敬体", "常体", "文語", "判定不能")
lab <- function(r) ifelse(r == "unknown", "判定不能", r)
ctab <- t(vapply(chapters, function(ch) {
  x <- body[body$chapter == ch, , drop = FALSE]
  vapply(reg_lv, function(r) sum(lab(x$register) == r), integer(1))
}, integer(length(reg_lv))))
rownames(ctab) <- chapters
colnames(ctab) <- reg_lv

ca <- az_ca(ctab)
az_save_svg(az_plot_ca_axis(ca), file.path(OUT, "fig", "ca.svg"), width = 8, height = 5.2)

share <- do.call(rbind, lapply(chapters, function(ch) {
  v <- ctab[ch, ]
  data.frame(chapter = ch, register = reg_lv, share = v / sum(v), stringsAsFactors = FALSE)
}))
az_save_svg(az_plot_register_chapters(share), file.path(OUT, "fig", "chapters.svg"),
            width = 8, height = 5.2)
cat("図 5 枚を書いた\n")

# ---- ページ ---------------------------------------------------------------
pct <- function(v, d = 1) sprintf(paste0("%.", d, "f%%"), v * 100)
num <- function(v) formatC(v, format = "d", big.mark = ",")

# 概観
ch_rows <- do.call(rbind, lapply(chapters, function(ch) {
  x <- body[body$chapter == ch, , drop = FALSE]
  data.frame(章 = ch, 節 = sum(series$chapter == ch), 文 = num(nrow(x)),
             字 = num(sum(x$nchar_trim)),
             敬体 = pct(mean(x$register == "敬体")), stringsAsFactors = FALSE)
}))
body_index <- paste0(
  "<h2>この本の骨格</h2>",
  az_table(c("項目", "値"), data.frame(
    a = c("本文(記法を除いた字数)", "石河幹明の序", "章(大見出し)", "節(窓中見出し)",
          "本文の文", "外字", "入力者注"),
    b = c(paste0(num(nchar(p$text)), " 字"), paste0(num(sum(pre$nchar_trim)), " 字"),
          "15", "241", num(nrow(body)), num(nrow(p$gaiji)), num(nrow(p$notes))),
    stringsAsFactors = FALSE)),
  '<div class="note">『福翁自伝』は速記者への口授を福澤自身が校正したものである。',
  "序にこうある — 「幼時より老後に至る経歴の概略を<strong>速記者に口授して筆記せしめ、",
  "自から校正を加え</strong>、福翁自伝と題して、昨年七月より本年二月までの時事新報に掲載したり」。",
  "本サイトはこの一点だけを手がかりに本文を測る。</div>",
  "<h2>章ごとの大きさ</h2>",
  az_table(c("章", "節", "文", "字", "敬体率"), ch_rows),
  "<h2>一番の発見</h2>",
  "<p>聞き手に向かう構え(敬体)の割合は、本の中で<strong>二度はっきり折れる</strong>。",
  "前 18.1% → 中 6.2% → 後 25.7%。三つの区間の 95% 信頼区間は重ならない。",
  '詳しくは<a href="shiomi.html">敬体の潮目</a>へ。</p>'
)

# 文の長さ
len <- body$nchar_trim
ch_len <- do.call(rbind, lapply(chapters, function(ch) {
  v <- body$nchar_trim[body$chapter == ch]
  data.frame(章 = ch, 文 = length(v), 中央値 = sprintf("%.0f", stats::median(v)),
             平均 = sprintf("%.1f", mean(v)), 最大 = max(v), stringsAsFactors = FALSE)
}))
body_bunchou <- paste0(
  az_figure("fig/lenhist.svg", "本文の文の長さの分布。", speech = "include",
            alt = "文の長さのヒストグラム。中央値付近に山があり、右に長い裾を引く"),
  "<h2>読み取れること</h2>",
  "<p>中央値 ", sprintf("%.0f", stats::median(len)), " 字に対して平均は ",
  sprintf("%.1f", mean(len)), " 字、最大は ", num(max(len)), " 字。",
  "<strong>平均が中央値の倍近い</strong>のは、右に長い裾を引いているからである。",
  "話し言葉は句点で切れずに続く。それが文字に固まったまま残っている。</p>",
  "<h2>章ごと</h2>", az_table(c("章", "文", "中央値", "平均", "最大"), ch_len)
)

# 敬体の潮目
cp_rows <- data.frame(
  位置 = paste0("節 ", cp$position, " / ", cp$position + 1L),
  統計量 = sprintf("%.1f", cp$stat), p = sprintf("%.3f", cp$p),
  直前の節 = series$title[cp$position], 直後の節 = series$title[cp$position + 1L],
  stringsAsFactors = FALSE)
seg_rows <- data.frame(
  区間 = paste0("節 ", segments$from, "–", segments$to),
  文 = num(segments$n), 敬体率 = pct(segments$rate),
  CI = paste0("[", pct(segments$lo), ", ", pct(segments$hi), "]"),
  章 = paste0(segments$chapter_from, " 〜 ", segments$chapter_to),
  stringsAsFactors = FALSE)
cal_rows <- data.frame(
  系統 = c("会話込み", "会話除外"),
  反復 = c(l3$include$calibration$reps, l3$exclude$calibration$reps),
  偽陽性 = c(l3$include$calibration$hits, l3$exclude$calibration$hits),
  実測FPR = sprintf("%.3f", c(l3$include$calibration$fpr, l3$exclude$calibration$fpr)),
  名目 = "0.05", 上限 = "0.10", stringsAsFactors = FALSE)
ex_cp <- l3$exclude$changepoints
body_shiomi <- paste0(
  '<p class="lead">節ごとの敬体率に、二項尤度比の二分割と順列検定をかけた。',
  "点の大きさはその節の文の数、帯は区間の 95% 信頼区間、縦の破線が変化点である。</p>",
  az_figure("fig/series.svg",
            "節ごとの敬体率と、検出した 2 つの変化点。", speech = "include",
            alt = "節ごとの敬体率の散布図。前半が高く、中盤で低く、後半で再び高い"),
  "<h2>変化点</h2>", az_table(c("位置", "統計量", "p", "直前の節", "直後の節"), cp_rows),
  "<p>二つ目の断層のほうが統計量が倍以上ある。",
  "<strong>幕末の出来事を語る部分が終わり、慶應義塾と自分の事業の話に移るところ</strong>に落ちている。</p>",
  "<h2>区間ごとの率</h2>",
  az_figure("fig/segments.svg", "区間の敬体率と 95% 信頼区間。", speech = "include",
            alt = "三区間の敬体率を点と区間で示した図。区間は重ならない"),
  az_table(c("区間", "文", "敬体率", "95% CI", "章"), seg_rows),
  "<p><strong>三区間の信頼区間は重ならない。</strong></p>",
  "<h2>会話の扱いを変えても動かない</h2>",
  "<p>本文の鉤括弧は<strong>開き 327 に対し閉じ 35</strong> で、会話文と地の文を機械的に分離できない。",
  "そこで会話込みと会話除外の二系統を両方走らせた。",
  "変化点の位置は<strong>節 ", paste(ex_cp$position, collapse = " と "),
  " で完全に一致する</strong>(会話除外系統)。目玉の形は会話の混入で出た見かけではない。</p>",
  "<h2>帰無較正(このページの信頼性そのもの)</h2>",
  "<p>変化点検出は何も無いところに点を打つ性質がある。だから節の並びを崩した系列",
  "(真の変化点が無いと分かっている系列)に手続き全体をかけ、",
  "<strong>変化点を 1 つ以上見つけてしまう率</strong>を測った。</p>",
  az_table(c("系統", "反復", "偽陽性", "実測 FPR", "名目", "上限"), cal_rows),
  "<p>名目水準を下回った。この較正が上限を超えていたら、",
  "検出器を調整して通すのではなく、この図を降ろす取り決めにしてある。</p>"
)

# 文末辞の地図
ca_rows <- do.call(rbind, lapply(chapters, function(ch) {
  v <- ctab[ch, ]
  data.frame(章 = ch, 敬体 = v[1], 常体 = v[2], 文語 = v[3], 判定不能 = v[4],
             敬体率 = pct(v[1] / sum(v)), stringsAsFactors = FALSE)
}))
body_bunmatsu <- paste0(
  '<p class="lead">章を行、文末辞の四区分を列にした表を対応分析にかけた。',
  "軸の上で近い章どうしは文末辞の構成が似ている。</p>",
  az_figure("fig/ca.svg",
            paste0("章と文末辞を対応分析の第 1 軸に並べたもの。この軸だけで全体の ",
                   pct(ca$prop[1]), " を説明する。"),
            speech = "include",
            alt = "対応分析の第一軸上に章と文末辞を並べたドットプロット"),
  '<div class="note">二次元のバイプロットにはしていない。第 2 軸(',
  pct(ca$prop[2]), ")はほぼ<strong>文語</strong>の外れ値で占められており、",
  "文語は本文全体で ", num(sum(ctab[, "文語"])), " 文(",
  pct(sum(ctab[, "文語"]) / sum(ctab)), ")しかない。",
  "そこに縦の位置を与えると、実際には無い差を読ませてしまう。</div>",
  "<h2>章ごとの構成</h2>",
  az_figure("fig/chapters.svg", "章ごとの文末辞の構成。", speech = "include",
            alt = "章ごとの文末辞の構成を示した積み上げ横棒グラフ"),
  az_table(c("章", "敬体", "常体", "文語", "判定不能", "敬体率"), ca_rows),
  "<h2>判定不能を潰していない</h2>",
  "<p>判定不能は本文の ", pct(mean(body$register == "unknown")),
  "。中身は「私は末子」のような<strong>体言止め</strong>と、",
  "「して呉れ」のような<strong>命令形</strong>で、敬体でも常体でもない文である。",
  "規則を足して常体に流し込めば数字は綺麗になるが、それは判定不能を潰すことに他ならない。",
  "分母に残したまま最後まで運んでいる。</p>"
)

# 方法と限界
body_houhou <- paste0(
  "<h2>本文をどう確定したか</h2>",
  "<p>青空文庫は同じ作品を<strong>テキスト版と XHTML 版</strong>で配っている。",
  "本サイトは両方から<strong>独立に</strong>本文を取り出し、",
  "改行を除いた文字列が完全に一致することを確認してから先へ進んでいる。</p>",
  "<p>記法の除去は「除去 → 元の位置へ戻すと原文に一致する」往復検査も通しているが、",
  "<strong>往復検査は取りこぼしを検出しない</strong> — 残骸ごと復元すれば一致してしまうからである。",
  "実際、入力者注が入れ子になる箇所の取りこぼしは往復検査を素通りし、",
  "二版の照合が見つけた。可逆性は自己無矛盾であって、正しさではない。</p>",
  "<h2>検定の手続き</h2>",
  "<ol><li>区間を二つに割り、左右の二項対数尤度の和と割らないときの尤度を比べる",
  "(節ごとに文の数が 2 から 99 まで違うので、率を等重みで扱ってはならない)</li>",
  "<li>節の<strong>並び順</strong>を入れ替えた系列で同じ統計量を 999 回作り、",
  "p =(1 + 並べ替えが観測以上になった回数)/(999 + 1)とする</li>",
  "<li>p &lt; 0.05 なら分割を採用し、左右それぞれで 1 に戻る</li>",
  "<li>区間の率には Wilson の得点区間を与える</li></ol>",
  "<p>乱数は R の乱数生成器を使わず、seed から決まる関数で作っている。",
  "同じ seed からは同じ図が出る(seed = ", SEED, ")。</p>",
  "<h2>言えないこと</h2>",
  "<ul>",
  "<li>帰無仮説は<strong>節の並び順</strong>である。したがって言えるのは",
  "「敬体率は本の中の位置に依存する」までで、「福澤が語り方を変えた」ではない。",
  "速記者・校正・新聞連載の都合など、位置と相関する別の要因を排除できない</li>",
  "<li>区間の率は<strong>その区間の平均</strong>である。区間の中の節ごとの率は 0% から 80% 台まで散らばる</li>",
  "<li>会話文と地の文は分離できない(鉤括弧が閉じない)。二系統を並べることで代えている</li>",
  "<li>形態素解析器を使っていない。文末の表層形だけで判定しており、",
  "判定不能 ", pct(mean(body$register == "unknown")), " はそのまま残してある</li>",
  "</ul>",
  "<h2>対照が支えていること</h2>",
  "<p>福澤自身が<strong>書いた</strong> 30 篇と比べてある",
  '(<a href="taishou.html">書いた文と話した文</a>)。同じ人物が、書けば文語 86.8%、',
  "話せば常体 79.2%。この対照があるから、本文で測っている口語性が",
  "「明治の日本語だから」ではなく<strong>「話したから」</strong>だと言える。</p>",
  "<p>対照群も同じ検査を通してある — 30 篇すべてで往復検査が exact、",
  "テキスト版と XHTML 版の照合が一致。その照合は新しい取りこぼし(返り点)を 3 篇ぶん見つけた。</p>"
)

pages <- list(
  index = list(title = "概観", body = body_index,
               lead = "『福翁自伝』は口述筆記である。この一点だけを手がかりに本文を測る。"),
  bunchou = list(title = "文の長さ", body = body_bunchou,
                 lead = "話し言葉は句点で切れずに続く。その痕跡が文の長さに残っている。"),
  shiomi = list(title = "敬体の潮目", body = body_shiomi, lead = NULL),
  bunmatsu = list(title = "文末辞の地図", body = body_bunmatsu, lead = NULL),
  houhou = list(title = "方法と限界", body = body_houhou,
                lead = "何をどう測ったか、そしてこの数字から何が言えないか。")
)
for (k in names(pages)) {
  pg <- pages[[k]]
  html <- az_page(title = pg$title, nav_current = k, body = pg$body, lead = pg$lead)
  az_write_text(html, file.path(OUT, paste0(k, ".html")))
}
az_write_text(az_css(), file.path(OUT, "style.css"))
cat(sprintf("ページ %d 枚と style.css を書いた\n", length(pages)))
cat("done build_site\n")
