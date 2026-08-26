# 副作用(ファイル IO・取得)の集約点。R/ からは呼ばない(依存方向は build/ → R/)。
suppressPackageStartupMessages(library(digest))

az_sha256 <- function(path) {
  digest::digest(file = path, algo = "sha256")
}

az_read_pins <- function(path) {
  pins <- utils::read.csv(path, stringsAsFactors = FALSE, colClasses = "character",
                          fileEncoding = "UTF-8")
  req <- c("id", "url", "sha256", "bytes", "charset", "fetched_at", "license", "note")
  missing <- setdiff(req, names(pins))
  if (length(missing)) stop("pins.csv に列が無い: ", paste(missing, collapse = ", "))
  pins
}

# 既定は拒否。pins.csv に無い URL は取得も参照もしない(SPEC N-03)。
az_pin_for <- function(pins, url) {
  i <- match(url, pins$url)
  if (is.na(i)) stop("pin されていない URL は使えない: ", url)
  pins[i, , drop = FALSE]
}

az_verify_pin <- function(pins, id, path) {
  i <- match(id, pins$id)
  if (is.na(i)) stop("pin されていない id: ", id)
  got <- az_sha256(path)
  if (!identical(got, pins$sha256[i])) {
    stop("SHA256 不一致 (", id, "): 期待 ", pins$sha256[i], " / 実際 ", got)
  }
  invisible(TRUE)
}

# Shift_JIS(CP932)のバイト列を UTF-8 文字列として読む。
# 改行は変換しない — 往復検査 exact のため原文のまま保つ。
az_read_cp932 <- function(path) {
  raw <- readBin(path, "raw", n = file.size(path))
  s <- iconv(list(raw), from = "CP932", to = "UTF-8")
  if (is.na(s)) stop("CP932 として復号できない: ", path)
  s
}

az_read_text_zip <- function(zip_path, member = NULL) {
  entries <- utils::unzip(zip_path, list = TRUE)
  if (is.null(member)) {
    txt <- entries$Name[grepl("[.]txt$", entries$Name, ignore.case = TRUE)]
    if (length(txt) != 1L) stop("zip 内の .txt が 1 件でない: ", paste(txt, collapse = ", "))
    member <- txt
  }
  tmp <- tempfile()
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  utils::unzip(zip_path, files = member, exdir = tmp)
  az_read_cp932(file.path(tmp, member))
}

az_read_xhtml <- function(path) az_read_cp932(path)

# 作図の書き出し(副作用)。svglite は同じ入力から同じバイト列を出す(G-04)。
az_save_svg <- function(p, path, width = 7, height = 4.2) {
  ggplot2::ggsave(path, p, device = svglite::svglite, width = width, height = height,
                  units = "in", bg = "#fcfcfb")
  invisible(path)
}

az_write_text <- function(x, path) {
  con <- file(path, open = "wb")
  on.exit(close(con), add = TRUE)
  writeBin(charToRaw(enc2utf8(x)), con)
  invisible(path)
}

# 対照群(福澤が書いた作品)の読み込みと検査(副作用: ファイル読み込み)。
# 往復検査(G-01/G-03)と二実装照合(G-02)を全篇でその場で通す。
az_load_taisho <- function(root = ".") {
  pins <- az_read_pins(file.path(root, "data", "pins.csv"))
  tx <- pins[grepl("^text", pins$id) & pins$id != "text1864", , drop = FALSE]
  works <- list(); sents <- list()
  for (i in seq_len(nrow(tx))) {
    cid <- sub("^text", "", tx$id[i])
    zip_path <- file.path(root, "data", "raw", basename(tx$url[i]))
    az_verify_pin(pins, tx$id[i], zip_path)
    parts <- az_txt_split(az_read_text_zip(zip_path))
    p <- az_txt_parse(parts$body)
    rt <- identical(az_txt_restore(p), parts$body)
    xrow <- pins[pins$id == paste0("xhtml", cid), , drop = FALSE]
    html_path <- file.path(root, "data", "raw", basename(xrow$url[1]))
    az_verify_pin(pins, xrow$id[1], html_path)
    cmp <- az_compare_bodies(p$text, az_xhtml_body(az_read_xhtml(html_path)))
    title <- sub("^対照群 ", "", tx$note[i])
    s <- az_split_sentences(p$text)
    tb <- az_register_table(data.frame(cid = cid, title = title, section = i,
                                       idx = seq_along(s), text = s,
                                       stringsAsFactors = FALSE))
    sents[[length(sents) + 1L]] <- tb
    works[[length(works) + 1L]] <- data.frame(
      cid = cid, title = title, roundtrip = rt, g02 = cmp$equal,
      g02_report = if (cmp$equal) "" else cmp$report,
      body_chars = nchar(p$text), n = sum(tb$kind == "sentence"),
      kei = sum(tb$register == "敬体"), jou = sum(tb$register == "常体"),
      bun = sum(tb$register == "文語"), unk = sum(tb$register == "unknown"),
      stringsAsFactors = FALSE)
  }
  list(works = do.call(rbind, works), sent = do.call(rbind, sents))
}
