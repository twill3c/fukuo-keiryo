# L3: 変化点検出・順列検定・帰無較正を回して data/l3.json を書く。
# 使い方: Rscript build/build_l3.R
suppressPackageStartupMessages(library(jsonlite))
for (f in list.files("R", pattern = "[.]R$", full.names = TRUE)) source(f, encoding = "UTF-8")
source("build/io.R", encoding = "UTF-8")

SEED <- 20260826L
ALPHA <- 0.05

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

series <- function(speech) {
  x <- tb[tb$part == "body" & tb$kind == "sentence", , drop = FALSE]
  if (speech == "exclude") x <- x[!x$has_kagi, , drop = FALSE]
  secs <- sort(unique(x$section))
  list(section = secs,
       title = vapply(secs, function(s) sec$title[s], character(1)),
       chapter = vapply(secs, function(s) sec$chapter[s], character(1)),
       n = vapply(secs, function(s) sum(x$section == s), integer(1)),
       k = vapply(secs, function(s) sum(x$section == s & x$register == "敬体"), integer(1)))
}

out <- list(seed = SEED, alpha = ALPHA)
for (sp in c("include", "exclude")) {
  d <- series(sp)
  cat(sprintf("[%s] 節 %d / 文 %d / 敬体 %d (%.1f%%)
",
              sp, length(d$n), sum(d$n), sum(d$k), 100 * sum(d$k) / sum(d$n)))

  cp <- az_changepoints(d$k, d$n, alpha = ALPHA, B = 999L, seed = SEED, min_size = 5L)
  cat(sprintf("  変化点 %d 個
", nrow(cp)))

  # 変化点で切った区間ごとの率と信頼区間
  bounds <- c(0L, sort(cp$position), length(d$n))
  segs <- do.call(rbind, lapply(seq_len(length(bounds) - 1L), function(i) {
    lo <- bounds[i] + 1L; hi <- bounds[i + 1L]
    K <- sum(d$k[lo:hi]); N <- sum(d$n[lo:hi])
    w <- az_wilson_ci(K, N)
    data.frame(from = lo, to = hi, from_title = d$title[lo], to_title = d$title[hi],
               chapter_from = d$chapter[lo], chapter_to = d$chapter[hi],
               n = N, k = K, rate = K / N, lo = w$lo, hi = w$hi,
               stringsAsFactors = FALSE)
  }))
  for (i in seq_len(nrow(segs))) {
    cat(sprintf("  区間 %3d-%3d  n=%4d  敬体 %5.1f%%  [%.1f, %.1f]  %s → %s
",
                segs$from[i], segs$to[i], segs$n[i], 100 * segs$rate[i],
                100 * segs$lo[i], 100 * segs$hi[i],
                segs$chapter_from[i], segs$chapter_to[i]))
  }

  cal <- az_null_calibration(d$k, d$n, alpha = ALPHA, B = 199L, reps = 200L,
                             seed = SEED, min_size = 5L)
  cat(sprintf("  G-05 帰無較正: reps=%d B=%d 偽陽性 %d 件 → FPR %.3f (名目 %.2f / 上限 0.10)
",
              cal$reps, cal$B, cal$hits, cal$fpr, ALPHA))

  ci <- do.call(rbind, lapply(seq_along(d$n), function(i) {
    w <- az_wilson_ci(d$k[i], d$n[i])
    data.frame(section = d$section[i], title = d$title[i], chapter = d$chapter[i],
               n = d$n[i], k = d$k[i], rate = d$k[i] / d$n[i],
               lo = w$lo, hi = w$hi, stringsAsFactors = FALSE)
  }))

  out[[sp]] <- list(changepoints = cp, segments = segs, calibration = cal, sections = ci)
}

write_json(out, "data/l3.json", auto_unbox = TRUE, pretty = TRUE, na = "null")
cat("done build_l3
")
