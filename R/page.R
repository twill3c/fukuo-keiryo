# ページ生成(純関数 — N-02。書き出しは build/ が行う)。SPEC F-15 / F-16 / F-17 / F-18 / N-04。
#
# 閲覧に JS を要求しない(F-16)。図は静的 SVG を img で置き、読み取りの助けは
# 直接ラベルと数表で与える。フッタはフリート共通規約の 5 項目・下部固定。

suppressPackageStartupMessages(library(glue))

AZ_NAV <- c(index = "概観", bunchou = "文の長さ", shiomi = "敬体の潮目",
            bunmatsu = "文末辞の地図", taishou = "書いた文と話した文",
            tokuchou = "特徴語", houhou = "方法と限界")

AZ_REPO <- "https://github.com/twill3c/fukuo-keiryo"
AZ_APP_MENU <- "https://app-menu-amber.vercel.app"
AZ_ARUKIKATA <- "https://claude.ai/code/artifact/01cce047-cfef-4ded-b3d8-54170336e43c"
AZ_SEKKEIZU <- "https://claude.ai/code/artifact/0734c9cf-0431-4d7f-afdc-0467665a5d63"

AZ_SPEECH_LABEL <- c(include = "会話込み", exclude = "会話除外")

az_esc <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  gsub(">", "&gt;", x, fixed = TRUE)
}

# 図。系統(会話込み / 会話除外)を必ず刻む(F-18)。
az_figure <- function(src, caption, speech = NULL, alt = NULL) {
  tag <- if (is.null(speech)) "" else
    paste0(' <span class="speech">[', AZ_SPEECH_LABEL[[speech]], ']</span>')
  alt <- if (is.null(alt)) caption else alt
  paste0('<figure><img src="', src, '" alt="', az_esc(alt), '">',
         '<figcaption>', caption, tag, '</figcaption></figure>')
}

az_table <- function(header, rows, cls = "num") {
  th <- paste0("<th>", header, "</th>", collapse = "")
  tr <- vapply(seq_len(nrow(rows)), function(i)
    paste0("<tr>", paste0("<td>", unlist(rows[i, ]), "</td>", collapse = ""), "</tr>"),
    character(1))
  paste0('<table class="', cls, '"><thead><tr>', th, "</tr></thead><tbody>",
         paste0(tr, collapse = ""), "</tbody></table>")
}

az_nav <- function(current) {
  items <- vapply(names(AZ_NAV), function(k) {
    if (identical(k, current)) {
      paste0('<span aria-current="page">', AZ_NAV[[k]], "</span>")
    } else {
      paste0('<a href="', if (k == "index") "index.html" else paste0(k, ".html"),
             '">', AZ_NAV[[k]], "</a>")
    }
  }, character(1))
  paste0("<nav>", paste0(items, collapse = ""), "</nav>")
}

# 出典・加工の明記・入力者と校正者(N-04)。全ページに置く。
az_shutten <- function() {
  paste0(
    '<section class="shutten"><h2>出典と加工</h2>',
    "<p>本文は<strong>青空文庫</strong>の福澤諭吉『福翁自伝』",
    '(<a href="https://www.aozora.gr.jp/cards/000296/card1864.html">図書カード 1864</a>)',
    "による。底本は『福澤諭吉著作集 第12巻』慶應義塾大学出版会(2003 年 11 月 17 日 初版第1刷)、",
    "その親本は『福翁自傳』時事新報社(1899 年 6 月 15 日)。",
    "青空文庫への入力は<strong>田中哲郎</strong>、校正は<strong>りゅうぞう</strong>による。</p>",
    "<p>本サイトが行った<strong>加工</strong>は次のとおり — ",
    "ルビ・入力者注・外字記法の除去、見出しによる章と節への切り分け、句点による文への分割、",
    "文末の表層形による分類、集計と作図。本文そのものの書き換えは行っていない。</p>",
    "<p>底本の冒頭に置かれた「〔慶應義塾の社中にては〕」は<strong>石河幹明</strong>の序であり、",
    "福澤の口述ではない。計量からは外し、序として別に扱っている。</p>",
    "</section>"
  )
}

az_footer <- function() {
  paste0(
    "<footer><!-- fleet: fixed footer -->",
    # 著作権表示はリンクの文言に含めない。MIT License の直後の地の文にする(規約)。
    '<a href="', AZ_REPO, '/blob/main/LICENSE">MIT License</a> © 2026 坂田哲朗',
    '<span class="sep">・</span><a href="', AZ_REPO, '">GitHub</a>',
    '<span class="sep">・</span><a href="', AZ_ARUKIKATA, '">福翁計量の読み方</a>',
    '<span class="sep">・</span><a href="', AZ_SEKKEIZU, '">設計図</a>',
    '<span class="sep">・</span><a href="', AZ_APP_MENU, '">App Menu</a>',
    "</footer>"
  )
}

az_page <- function(title, nav_current, body, lead = NULL) {
  lead_html <- if (is.null(lead)) "" else paste0('<p class="lead">', lead, "</p>")
  paste0(
    "<!DOCTYPE html>",
    '<html lang="ja"><head><meta charset="utf-8">',
    '<meta name="viewport" content="width=device-width, initial-scale=1">',
    "<title>", az_esc(title), " — 福翁計量</title>",
    '<link rel="stylesheet" href="style.css">',
    "</head><body>",
    '<header><p class="brand">福翁計量</p>',
    '<p class="tagline">『福翁自伝』を「口述筆記である」一点で計量する</p>',
    az_nav(nav_current), "</header>",
    "<main><h1>", az_esc(title), "</h1>", lead_html, body, az_shutten(), "</main>",
    az_footer(),
    "</body></html>"
  )
}

az_css <- function() {
  paste0(
    ":root{--surface:#fcfcfb;--ink:#0b0b0b;--ink2:#52514e;--line:#e6e5e1;",
    "--accent:#2a78d6;--accent2:#eb6834}",
    "*{box-sizing:border-box}",
    "body{margin:0;background:var(--surface);color:var(--ink);",
    "font-family:'Hiragino Sans','Yu Gothic',system-ui,sans-serif;line-height:1.75;",
    "padding-bottom:4.5rem}",
    "header{border-bottom:1px solid var(--line);padding:1.2rem 1.5rem .6rem}",
    ".brand{margin:0;font-size:1.15rem;font-weight:700;letter-spacing:.04em}",
    ".tagline{margin:.15rem 0 .7rem;color:var(--ink2);font-size:.86rem}",
    "nav{display:flex;flex-wrap:wrap;gap:.2rem 1.1rem;font-size:.9rem}",
    "nav a{color:var(--accent);text-decoration:none}",
    "nav a:hover{text-decoration:underline}",
    'nav [aria-current="page"]{color:var(--ink);font-weight:700;',
    "border-bottom:2px solid var(--accent2)}",
    "main{max-width:56rem;margin:0 auto;padding:1.5rem}",
    "h1{font-size:1.5rem;margin:.4rem 0 .8rem}",
    "h2{font-size:1.08rem;margin:2rem 0 .5rem;padding-bottom:.25rem;",
    "border-bottom:1px solid var(--line)}",
    ".lead{color:var(--ink2)}",
    "figure{margin:1.2rem 0}",
    "figure img{width:100%;height:auto;display:block;border:1px solid var(--line)}",
    "figcaption{color:var(--ink2);font-size:.84rem;margin-top:.4rem}",
    ".speech{color:var(--accent2);font-weight:700}",
    "table{border-collapse:collapse;width:100%;font-size:.86rem;margin:.8rem 0;",
    "display:block;overflow-x:auto}",
    "th,td{border-bottom:1px solid var(--line);padding:.35rem .6rem;text-align:left;",
    "white-space:nowrap}",
    "thead th{color:var(--ink2);font-weight:600}",
    "table.num td:not(:first-child),table.num th:not(:first-child){text-align:right}",
    ".shutten{margin-top:2.5rem;padding-top:.5rem;font-size:.84rem;color:var(--ink2)}",
    ".shutten a{color:var(--accent)}",
    ".note{background:#f4f3ef;border-left:3px solid var(--accent2);padding:.6rem .9rem;",
    "margin:1rem 0;font-size:.9rem}",
    "blockquote.quote{margin:1rem 0;padding:.6rem 1rem;border-left:3px solid var(--accent);",
    "background:#f7f7f4;font-size:.92rem}",
    "table.keys td{white-space:normal}",
    "table.keys td:first-child{white-space:nowrap;font-weight:600}",
    "footer{position:fixed;bottom:0;left:0;right:0;background:var(--surface);",
    "border-top:1px solid var(--line);padding:.55rem 1rem;text-align:center;",
    "font-size:.78rem;color:var(--ink2)}",
    "footer a{color:var(--ink2);text-decoration:none}",
    "footer a:hover{text-decoration:underline}",
    "footer .sep{margin:0 .45rem;opacity:.6}"
  )
}
