# R/ は純関数のみ(N-02)。IO は build/io.R に集約してあるので、テストからは両方を読み込む。
.here <- normalizePath(file.path(dirname(dirname(getwd()))), winslash = "/")
for (f in list.files(file.path(.here, "R"), pattern = "[.]R$", full.names = TRUE)) source(f, encoding = "UTF-8")
source(file.path(.here, "build", "io.R"), encoding = "UTF-8")
raw_path <- function(name) file.path(.here, "data", "raw", name)
proj_root <- function() .here

# 実データの読み込み・解析は重い。テスト間で使い回す(結果は不変なので共有して差し支えない)。
.cache <- new.env(parent = emptyenv())
fixture_text <- function() {
  if (is.null(.cache$txt)) .cache$txt <- az_read_text_zip(raw_path("1864_ruby_61551.zip"))
  .cache$txt
}
fixture_parsed <- function() {
  if (is.null(.cache$parsed)) .cache$parsed <- az_txt_parse(az_txt_split(fixture_text())$body)
  .cache$parsed
}
fixture_html <- function() {
  if (is.null(.cache$html)) .cache$html <- az_read_xhtml(raw_path("1864_61590.html"))
  .cache$html
}

# L2: 実データの文テーブル(part 付き)。重いのでループ間で使い回す。
fixture_registers <- function() {
  if (is.null(.cache$reg)) {
    pp <- fixture_parsed()
    h <- az_headings(pp)
    sec <- az_sections(pp, h)
    sent <- do.call(rbind, lapply(seq_len(nrow(sec)), function(i) {
      x <- az_split_sentences(sec$text[i])
      if (!length(x)) return(NULL)
      data.frame(section = i, idx = seq_along(x), text = x,
                 part = sec$part[i], chapter = sec$chapter[i],
                 stringsAsFactors = FALSE)
    }))
    .cache$reg <- az_register_table(sent)
  }
  .cache$reg
}

# L3: 節ごとの (文数 n, 敬体文数 k) の系列。本文のみ・会話込み。
fixture_series <- function() {
  if (is.null(.cache$series)) {
    tb <- fixture_registers()
    x <- tb[tb$part == "body" & tb$kind == "sentence", , drop = FALSE]
    secs <- sort(unique(x$section))
    .cache$series <- list(
      section = secs,
      n = vapply(secs, function(s) sum(x$section == s), integer(1)),
      k = vapply(secs, function(s) sum(x$section == s & x$register == "敬体"), integer(1))
    )
  }
  .cache$series
}

# L5: 対照群(福澤が書いた 30 篇)。全篇の往復検査と二実装照合の結果も併せて持つ。
fixture_taisho <- function() {
  if (is.null(.cache$taisho)) .cache$taisho <- az_load_taisho(proj_root())
  .cache$taisho
}
