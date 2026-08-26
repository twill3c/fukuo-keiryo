# 作図(ggplot オブジェクトの構築のみ。書き出しは build/io.R — AGENTS.md §4)。
#
# 配色は dataviz の既定パレットのカテゴリ枠 1-4 をそのまま使い、
# 検証器(scripts/validate_palette.js)に通してある(2026-08-26):
#   Lightness band PASS / Chroma floor PASS / CVD separation PASS(最悪 ΔE 9.1)/
#   Normal-vision floor PASS(ΔE 22.9)/ Contrast WARN → 直接ラベルと数表で補う
# 閲覧に JS を使わないため(F-16)、ホバー層は持たない。読み取りは直接ラベルと数表で担保する。

suppressPackageStartupMessages(library(ggplot2))

AZ_PAL <- c("#2a78d6", "#eb6834", "#1baf7a", "#eda100")
AZ_SURFACE <- "#fcfcfb"
AZ_INK <- "#0b0b0b"
AZ_INK2 <- "#52514e"
AZ_GRID <- "#e6e5e1"

az_theme <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.background = element_rect(fill = AZ_SURFACE, colour = NA),
      panel.background = element_rect(fill = AZ_SURFACE, colour = NA),
      panel.grid.major = element_line(colour = AZ_GRID, linewidth = 0.3),
      panel.grid.minor = element_blank(),
      axis.text = element_text(colour = AZ_INK2),
      axis.title = element_text(colour = AZ_INK2),
      plot.title = element_text(colour = AZ_INK, face = "bold", size = base_size + 1),
      plot.subtitle = element_text(colour = AZ_INK2, size = base_size - 1),
      plot.caption = element_text(colour = AZ_INK2, size = base_size - 2, hjust = 0),
      legend.position = "top",
      legend.title = element_blank(),
      legend.text = element_text(colour = AZ_INK2)
    )
}

# 目玉。節ごとの敬体率(点の大きさ=文数)に、区間の率と 95% CI、変化点の縦線を重ねる。
az_plot_series <- function(sections, segments, changepoints) {
  seg <- segments
  seg$xmin <- seg$from - 0.5
  seg$xmax <- seg$to + 0.5
  lab <- seg
  lab$x <- (lab$xmin + lab$xmax) / 2
  ggplot() +
    geom_rect(data = seg, aes(xmin = xmin, xmax = xmax, ymin = lo, ymax = hi),
              fill = AZ_PAL[1], alpha = 0.18) +
    geom_point(data = sections, aes(x = seq_along(rate), y = rate, size = n),
               colour = AZ_PAL[1], alpha = 0.45, stroke = 0) +
    geom_vline(xintercept = changepoints$position + 0.5,
               colour = AZ_PAL[2], linewidth = 0.7, linetype = "22") +
    geom_segment(data = seg, aes(x = xmin, xend = xmax, y = rate, yend = rate),
                 colour = AZ_PAL[1], linewidth = 1.1) +
    geom_text(data = lab, aes(x = x, y = 0.97,
                              label = sprintf("%.1f%%", rate * 100)),
              colour = AZ_INK, size = 3.8, fontface = "bold", vjust = 1) +
    scale_size_area(max_size = 5, guide = "none") +
    scale_y_continuous(labels = function(v) paste0(v * 100, "%"), limits = c(0, 1)) +
    labs(x = "節(本文の並び順)", y = "敬体で終わる文の割合", title = NULL) +
    az_theme()
}

# 区間の率と信頼区間。棒ではなく点と区間で描く(0 からの長さに意味がないため)。
az_plot_segments <- function(segments) {
  d <- segments
  d$label <- sprintf("%d–%d", d$from, d$to)
  d$label <- factor(d$label, levels = rev(d$label))
  ggplot(d, aes(y = label)) +
    geom_linerange(aes(xmin = lo, xmax = hi), colour = AZ_PAL[1], linewidth = 2) +
    geom_point(aes(x = rate), colour = AZ_PAL[1], size = 3.4) +
    geom_text(aes(x = hi, label = sprintf("  %.1f%%  [%.1f, %.1f]",
                                          rate * 100, lo * 100, hi * 100)),
              hjust = 0, colour = AZ_INK, size = 3.4) +
    scale_x_continuous(labels = function(v) paste0(v * 100, "%"),
                       limits = c(0, 0.32), expand = expansion(mult = c(0.02, 0.55))) +
    labs(x = "敬体で終わる文の割合(95% 信頼区間)", y = "節の範囲") +
    az_theme()
}

az_plot_lenhist <- function(len, binwidth = 10, xmax = 300) {
  d <- data.frame(len = pmin(len, xmax))
  ggplot(d, aes(x = len)) +
    geom_histogram(binwidth = binwidth, fill = AZ_PAL[1], colour = AZ_SURFACE,
                   linewidth = 0.3, boundary = 0) +
    geom_vline(xintercept = stats::median(len), colour = AZ_PAL[2], linewidth = 0.8) +
    annotate("text", x = stats::median(len) + 6, y = Inf, vjust = 1.6, hjust = 0,
             label = sprintf("中央値 %.0f 字", stats::median(len)),
             colour = AZ_INK, size = 3.4) +
    labs(x = sprintf("文の長さ(字。%d 字以上は右端にまとめた)", xmax), y = "文の数") +
    az_theme()
}

# 対応分析の第 1 軸。**二次元のバイプロットにはしない。**
# 第 2 軸は文語(本文の 0.33%・10 文)の外れ値がほとんどを占め、
# そこに縦の位置を与えると、実際には無い差を読ませてしまう(2026-08-26 の実測)。
# 章と文末辞を同じ一本の軸に並べる — バイプロットの読み方はそのまま残る。
az_plot_ca_axis <- function(ca, k = 1L) {
  rc <- data.frame(label = rownames(ca$row_coord), x = ca$row_coord[, k],
                   kind = "章", stringsAsFactors = FALSE)
  cc <- data.frame(label = rownames(ca$col_coord), x = ca$col_coord[, k],
                   kind = "文末辞", stringsAsFactors = FALSE)
  rc <- rc[order(rc$x), , drop = FALSE]
  cc <- cc[order(cc$x), , drop = FALSE]
  d <- rbind(rc, cc)
  d$label <- factor(d$label, levels = c(rc$label, cc$label))
  ggplot(d, aes(x = x, y = label, colour = kind)) +
    geom_vline(xintercept = 0, colour = AZ_GRID, linewidth = 0.4) +
    geom_segment(aes(x = 0, xend = x, yend = label), linewidth = 0.6, alpha = 0.5) +
    geom_point(size = 2.8) +
    geom_hline(yintercept = nrow(rc) + 0.5, colour = AZ_GRID, linewidth = 0.6,
               linetype = "22") +
    scale_colour_manual(values = c("章" = AZ_PAL[1], "文末辞" = AZ_PAL[2])) +
    labs(x = sprintf("対応分析 第 1 軸(全体の %.1f%% を説明)", ca$prop[k] * 100),
         y = NULL) +
    az_theme() +
    theme(panel.grid.major.y = element_blank())
}

# 章ごとの文末辞の構成。積み重ねの境目に地の色で 2px の隙間を入れる。
az_plot_register_chapters <- function(d) {
  d$chapter <- factor(d$chapter, levels = rev(unique(d$chapter)))
  d$register <- factor(d$register, levels = c("敬体", "常体", "文語", "判定不能"))
  ggplot(d, aes(y = chapter, x = share, fill = register)) +
    geom_col(colour = AZ_SURFACE, linewidth = 0.5, width = 0.72) +
    scale_fill_manual(values = stats::setNames(AZ_PAL, c("敬体", "常体", "文語", "判定不能"))) +
    scale_x_continuous(labels = function(v) paste0(v * 100, "%"),
                       expand = expansion(mult = c(0, 0.01))) +
    labs(x = "文の割合", y = NULL) +
    az_theme() +
    theme(panel.grid.major.y = element_blank())
}

# 二つの標本(口述 / 書字)の文末辞構成。積み重ねの境目に地の色で隙間を入れる。
az_plot_register_compare <- function(d) {
  d$sample <- factor(d$sample, levels = rev(unique(d$sample)))
  d$register <- factor(d$register, levels = c("敬体", "常体", "文語", "判定不能"))
  ggplot(d, aes(y = sample, x = share, fill = register)) +
    geom_col(colour = AZ_SURFACE, linewidth = 0.5, width = 0.55) +
    scale_fill_manual(values = stats::setNames(AZ_PAL, c("敬体", "常体", "文語", "判定不能"))) +
    scale_x_continuous(labels = function(v) paste0(v * 100, "%"),
                       expand = expansion(mult = c(0, 0.01))) +
    labs(x = "文の割合", y = NULL) +
    az_theme() + theme(panel.grid.major.y = element_blank())
}

# 作品ごとの文語率と 95% 信頼区間。福翁自伝を同じ軸に置いて見比べる。
az_plot_work_bungo <- function(d) {
  d <- d[order(d$rate), , drop = FALSE]
  d$title <- factor(d$title, levels = d$title)
  ggplot(d, aes(y = title, colour = kind)) +
    geom_linerange(aes(xmin = lo, xmax = hi), linewidth = 1.1, alpha = 0.65) +
    geom_point(aes(x = rate), size = 2.4) +
    scale_colour_manual(values = c("書いた" = AZ_PAL[2], "話した(口述)" = AZ_PAL[1])) +
    scale_x_continuous(labels = function(v) paste0(v * 100, "%"), limits = c(0, 1)) +
    labs(x = "文語で終わる文の割合(95% 信頼区間)", y = NULL) +
    az_theme() + theme(panel.grid.major.y = element_blank())
}

# 口述と書字を分ける文字 2-gram。左右に振り分けた対数尤度比。
az_plot_keyness <- function(d) {
  d <- d[order(d$score), , drop = FALSE]
  d$gram <- factor(d$gram, levels = d$gram)
  ggplot(d, aes(y = gram, x = score, fill = kind)) +
    geom_col(width = 0.7) +
    geom_vline(xintercept = 0, colour = AZ_INK2, linewidth = 0.4) +
    scale_fill_manual(values = c("口述(福翁自伝)" = AZ_PAL[1], "書字(30 篇)" = AZ_PAL[2])) +
    labs(x = "対数尤度比(左が書字寄り・右が口述寄り)", y = NULL) +
    az_theme() + theme(panel.grid.major.y = element_blank())
}
