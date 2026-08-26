# 全段を順に走らせる。出力の最後に done マーカーを出す。
# 使い方: Rscript build/build_all.R
# パイプで包んで成否判定しないこと(HC-002 / AGENTS.md §4)。
for (s in c("build/build_l1.R", "build/build_l2.R", "build/build_l3.R", "build/build_site.R", "build/build_taisho.R")) {
  cat("== ", s, " ==\n", sep = "")
  source(s, echo = FALSE)
}
cat("done build_all\n")
