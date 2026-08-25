# N-02 — R/ は純関数のみ
test_that("T-014 R/ に IO・時刻・乱数の直接呼び出しが無い", {
  files <- list.files(file.path(proj_root(), "R"), pattern = "[.]R$", full.names = TRUE)
  banned <- c("Sys.time", "Sys.Date", "runif(", "sample(", "rnorm(",
              "download.file", "writeLines", "write.csv", "readLines",
              "readRDS", "saveRDS", "file.remove", "unzip(")
  for (f in files) {
    lines <- readLines(f, warn = FALSE, encoding = "UTF-8")
    lines <- lines[!grepl("^[[:space:]]*#", lines)]
    src <- paste(lines, collapse = "
")
    for (b in banned) {
      expect_false(grepl(b, src, fixed = TRUE),
                   info = paste(basename(f), "に", b, "がある"))
    }
  }
})
