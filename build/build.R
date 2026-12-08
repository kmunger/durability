# Builds the durability site from the agent claim sheets.
# Base R only (pdftools optional: if installed, the PDF's first page becomes the front-page thumbnail).
# Run from the repo folder (open durability.Rproj in RStudio, then source this file).
# Not published: the agents' free text (coder notes, durability notes, screening comments), the codebook, the data files.
# Writes: index.html, claims.html, papers.html, papers/<id>.html; local/claims.csv and local/screening.csv (gitignored)

# ---- settings ---------------------------------------------------------------

GITHUB  <- "C:/Users/kmunger/OneDrive - Istituto Universitario Europeo/Documents/GitHub"
if (Sys.getenv("DURABILITY_GITHUB") != "") GITHUB <- Sys.getenv("DURABILITY_GITHUB")
RESULTS <- file.path(GITHUB, "anes-durability-cleanroom_PRIVATE/results")
STUDY_LIST <- file.path(GITHUB, "anes-durability-cleanroom/01_study_list/study_list.csv")

# One folder per run, each with claims.csv and screening.csv. Add the p2rest folder once it is collected.
RUNS <- c("scoring_p1all", "A0min_p2b1", "A0min_p2b2")

TITLE   <- "Durability of ANES findings"
AUTHORS <- "Kevin Munger, Mathieu Dubied, Marcos Echevarria, Fabian Pawelczyk, Sebasti&aacute;n Ram&iacute;rez Ruiz"
PDF       <- "paper/durability.pdf"    # the working paper
THUMB     <- "paper/frontpage.png"     # its first page; made from the PDF if pdftools is installed
PREPRINT_URL <- ""                     # preprint DOI or URL, if posted
REPO_URL  <- "https://github.com/kmunger/durability"

# ---- read -------------------------------------------------------------------

read_run <- function(run, file) {
  d <- read.csv(file.path(RESULTS, run, file), stringsAsFactors = FALSE, na.strings = c("", "NA"))
  d$run <- run
  d
}
claims    <- do.call(rbind, lapply(RUNS, read_run, file = "claims.csv"))
screening <- do.call(rbind, lapply(RUNS, read_run, file = "screening.csv"))
studies   <- read.csv(STUDY_LIST, stringsAsFactors = FALSE, na.strings = c("", "NA"))

stopifnot(!anyDuplicated(screening$paper_id), !anyDuplicated(claims$claim_id))
screening <- screening[order(screening$paper_id), ]

# ---- helpers ----------------------------------------------------------------

esc <- function(x) {
  x <- ifelse(is.na(x), "", as.character(x))
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  gsub("\"", "&quot;", x, fixed = TRUE)
}
fmt <- function(n) format(n, big.mark = ",")
pct <- function(a, b) if (b == 0) "" else sprintf("%.0f%%", 100 * a / b)
trunc_txt <- function(x, n) ifelse(nchar(x) > n, paste0(substr(x, 1, n - 3), "..."), x)

# code -> key. Formal: 2 holds, 1 holds at p < .10, 0 does not. Descriptive: 1 holds, 0 does not.
code_key <- function(code, test_type) {
  ifelse(is.na(code), "na",
  ifelse(code == 0, "no",
  ifelse(code == 2 | test_type == "descriptive", "yes", "p10")))
}
LABEL <- c(yes = "holds", p10 = "p&lt;.10 only", no = "does not hold", na = "not extended")
SHORT <- c(yes = "yes", p10 = "p&lt;.10", no = "no", na = "&ndash;")
stamp <- function(k, short = FALSE) paste0('<span class="stamp ', k, '">', if (short) SHORT[[k]] else LABEL[[k]], '</span>')

by_wave <- function(yc, test_type) {
  if (is.na(yc) || yc == "") return("")
  parts <- trimws(strsplit(yc, ";", fixed = TRUE)[[1]])
  out <- vapply(parts, function(p) {
    kv <- trimws(strsplit(p, ":", fixed = TRUE)[[1]])
    if (length(kv) != 2) return(esc(p))
    k <- code_key(suppressWarnings(as.numeric(kv[2])), test_type)
    paste0('<span class="wave">', esc(kv[1]), '</span>', stamp(k, short = TRUE))
  }, "")
  paste(out, collapse = "<br>")
}

short_cite <- function(id) {
  s <- studies[studies$id == id, ]
  if (nrow(s) == 0) return(esc(id))
  sur <- trimws(sub(",.*", "", strsplit(s$authors, ";", fixed = TRUE)[[1]]))
  caps <- sur == toupper(sur)   # SIDES -> Sides
  sur[caps] <- paste0(substr(sur[caps], 1, 1), tolower(substring(sur[caps], 2)))
  who <- if (length(sur) == 1) sur else if (length(sur) == 2) paste(sur, collapse = " and ") else paste(sur[1], "et al.")
  paste0(esc(who), " (", s$year, ")")
}
# Disambiguate same-author-same-year papers: Enders (2021a), (2021b)
CITE <- vapply(screening$paper_id, short_cite, "")
dup <- CITE[duplicated(CITE) | duplicated(CITE, fromLast = TRUE)]
for (cc in unique(dup)) {
  ix <- which(CITE == cc)
  CITE[ix] <- paste0(sub("\\)$", "", cc), letters[seq_along(ix)], ")")
}
short_cite <- function(id) CITE[[id]]
paper_url <- function(id, root = "") paste0(root, "papers/", utils::URLencode(id), ".html")

TEMPORALITY <- c(pooled = "pooled", single_year = "single year", temporal = "temporal",
                 temporal_stability = "temporal stability")
yn <- function(x) ifelse(is.na(x), "&ndash;", ifelse(x == 1, "yes", "no"))

claims$key <- code_key(claims$holds_headline, claims$test_type)

# ---- style ------------------------------------------------------------------
# Early-web plain (as the PING page) with a punch card for a banner and for the register.

CSS <- r"---(
  body { background: #fff; color: #000; font-family: "Times New Roman", Times, serif; font-size: 18px; line-height: 1.4;
         max-width: 820px; margin: 0 auto; padding: 24px 16px 48px; }
  a:link { color: #0000ee; } a:visited { color: #551a8b; }
  h1 { font-size: 30px; margin: 10px 0 4px; }
  h2 { font-size: 21px; margin-top: 36px; }
  h3 { font-size: 18px; margin: 28px 0 4px; }
  hr { border: 0; border-top: 1px solid #000; }
  tt, .mono { font-family: "Courier New", Courier, monospace; }
  .small { font-size: 14px; }
  .faint { color: #555; }
  .kicker { font-family: "Courier New", Courier, monospace; font-size: 14px; margin: 0; }
  .lede { font-size: 19px; }
  .authors { margin: 0 0 10px; }
  .banner { display: block; width: 100%; max-width: 760px; height: auto; margin: 0 auto; }

  table { border-collapse: collapse; width: 100%; }
  th, td { border: 1px solid #000; padding: 4px 8px; text-align: left; vertical-align: top; }
  th { background: #c0c0c0; }
  td.n, th.n { text-align: right; }
  tr.total td { font-weight: bold; }
  table.list { font-size: 15px; line-height: 1.3; }
  table.kv th { width: 12em; background: #e6e6e6; font-weight: normal; }
  table.big td { font-size: 30px; font-weight: bold; text-align: center; }
  table.big th { text-align: center; font-size: 15px; }
  .scroll { overflow-x: auto; }
  .sub { display: block; font-size: 13px; color: #444; margin-top: 2px; }
  .wave { font-family: "Courier New", Courier, monospace; font-size: 13px; margin-right: 4px; }

  /* working paper box */
  .wp { display: grid; grid-template-columns: 170px 1fr; gap: 22px; border: 1px solid #000; padding: 14px; margin: 22px 0; }
  .wp .big { font-size: 28px; font-weight: bold; line-height: 1.2; }
  .wp .thumb { display: block; border: 1px solid #000; color: #000; text-decoration: none; }
  .wp .thumb img { display: block; width: 100%; height: auto; }
  .ph { aspect-ratio: 8.5 / 11; padding: 16px 14px; position: relative; overflow: hidden; background: #fff; }
  .ph .t { font-weight: bold; font-size: 11px; text-align: center; line-height: 1.2; margin-top: 8px; }
  .ph .a { font-size: 6px; text-align: center; margin: 4px 0 10px; }
  .ph i { display: block; height: 3px; background: #ccc; margin: 0 2px 4px; }
  .ph i.s { margin-right: 40%; } .ph i.g { height: 0; margin-bottom: 9px; }
  .ph .st { position: absolute; top: 45%; left: 50%; transform: translate(-50%, -50%) rotate(-14deg);
            border: 2px solid #b3261e; color: #b3261e; font-family: "Courier New", Courier, monospace; font-weight: bold;
            font-size: 11px; padding: 2px 6px; background: #fff; white-space: nowrap; }

  /* the register, drawn on a card */
  .key { font-size: 15px; }
  .key span { margin-right: 16px; white-space: nowrap; }
  .card { background: #f3e6c4; border: 1px solid #000; padding: 12px 14px 10px;
          clip-path: polygon(18px 0, 100% 0, 100% 100%, 0 100%, 0 18px); }
  .row { display: grid; grid-template-columns: 200px 1fr; gap: 10px; align-items: start; }
  .row .lab { font-family: "Courier New", Courier, monospace; font-size: 12px; text-align: right; white-space: nowrap;
              overflow: hidden; text-overflow: ellipsis; line-height: 15px; text-decoration: none; }
  .row .lab:hover { text-decoration: underline; }
  .holes { display: flex; flex-wrap: wrap; gap: 2px; padding-top: 1px; }
  .h { display: inline-block; width: 6px; height: 12px; }
  .h.yes { background: #000; } .h.p10 { background: #888; } .h.no { background: #b3261e; }
  .h.na { border: 1px solid #b9a77a; box-sizing: border-box; }
  .caption { font-size: 14px; color: #444; }

  .stamp { display: inline-block; font-family: "Courier New", Courier, monospace; font-size: 12px; font-weight: bold;
           text-transform: uppercase; padding: 0 4px; border: 1px solid currentColor; white-space: nowrap; }
  .stamp.yes { color: #000; } .stamp.p10 { color: #666; } .stamp.no { color: #b3261e; } .stamp.na { color: #888; border-style: dashed; }
  .claim-head { display: flex; gap: 10px; align-items: baseline; }
  .controls { margin: 0 0 14px; }
  input, select { font-family: inherit; font-size: 16px; }

  @media (max-width: 600px) {
    th, td { padding: 3px 4px; font-size: 14px; }
    .wp { grid-template-columns: 1fr; } .wp .thumb { max-width: 180px; }
    .row { grid-template-columns: 110px 1fr; }
    table.big td { font-size: 22px; }
  }
)---"

# Punch-card banner: an 80-column card with the title punched in Hollerith code and printed along the top.
punchcard_svg <- function(text) {
  text <- toupper(substr(text, 1, 80))
  chars <- strsplit(text, "")[[1]]
  rows <- c("12", "11", "0", as.character(1:9))
  holes <- lapply(chars, function(ch) {
    if (ch %in% LETTERS[1:9])   return(c("12", as.character(match(ch, LETTERS[1:9]))))
    if (ch %in% LETTERS[10:18]) return(c("11", as.character(match(ch, LETTERS[10:18]))))
    if (ch %in% LETTERS[19:26]) return(c("0", as.character(match(ch, LETTERS[19:26]) + 1)))
    if (ch %in% as.character(0:9)) return(ch)
    if (ch == "-") return("11")
    if (ch == "/") return(c("0", "1"))
    if (ch == ".") return(c("12", "3", "8"))
    character(0)
  })
  W <- 738; H <- 325; x0 <- 22; dx <- 8.7; y0 <- 30; dy <- 24.4
  cx <- x0 + (0:79) * dx
  ry <- setNames(y0 + (0:11) * dy, rows)
  out <- c(sprintf('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 %d %d" role="img" aria-label="%s">', W, H, text),
    sprintf('<path d="M20 0.5 H%.1f V%.1f H0.5 V20 Z" fill="#f3e6c4" stroke="#000" stroke-width="1"/>', W - 0.5, H - 0.5),
    sprintf('<text x="%s" y="16" font-family="Courier New, monospace" font-size="10" text-anchor="middle" fill="#000">%s</text>',
            paste(sprintf("%.1f", cx[seq_along(chars)]), collapse = " "), esc(paste(chars, collapse = ""))))
  for (r in as.character(0:9)) {
    digs <- vapply(seq_len(80), function(j) if (j <= length(chars) && r %in% holes[[j]]) " " else r, "")
    out <- c(out, sprintf('<text x="%s" y="%.1f" font-family="Courier New, monospace" font-size="8" text-anchor="middle" fill="#b3261e" xml:space="preserve">%s</text>',
                          paste(sprintf("%.1f", cx), collapse = " "), ry[[r]] + 3, paste(digs, collapse = "")))
  }
  for (j in seq_along(chars)) for (r in holes[[j]])
    out <- c(out, sprintf('<rect x="%.1f" y="%.1f" width="5" height="12" fill="#000"/>', cx[j] - 2.5, ry[[r]] - 6))
  c(out, "</svg>")
}
dir.create("assets", showWarnings = FALSE)
writeLines(punchcard_svg("DURABILITY OF ANES FINDINGS 1948-2024"), "assets/punchcard.svg")

NAV <- function(root) paste0('<p>[ <a href="', root, 'index.html">home</a> | <a href="', root, 'claims.html">claims</a> | <a href="',
  root, 'papers.html">papers</a> | <a href="', root, PDF, '">working paper</a> ]</p>')

page <- function(path, title, body, root = "", here = "", narrow = FALSE) {
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  html <- paste0('<!DOCTYPE html>\n<html lang="en">\n<head>\n<meta charset="utf-8">\n',
    '<meta name="viewport" content="width=device-width, initial-scale=1">\n',
    '<title>', title, '</title>\n<style>', CSS, '</style>\n</head>\n<body>\n',
    if (root == "" && here == "") "" else paste0('<p class="kicker"><a href="', root, 'index.html">', TITLE, '</a></p>\n'),
    if (root == "" && here == "") "" else NAV(root),
    body, '\n<hr>\n<p class="small">Built ', format(Sys.Date(), "%d %B %Y"), '. <a href="', REPO_URL, '">Source</a>.</p>\n',
    '</body>\n</html>\n')
  writeLines(html, path, useBytes = TRUE)
}

# ---- summary numbers --------------------------------------------------------

n_screened <- nrow(screening)
n_papers_c <- length(unique(claims$paper_id))
n_claims   <- nrow(claims)
n_ext      <- sum(claims$key != "na")
n_yes      <- sum(claims$key == "yes")

result_row <- function(lab, d, cls = "") {
  e <- sum(d$key != "na")
  paste0('<tr', if (cls != "") paste0(' class="', cls, '"'), '><td>', lab, "</td><td class=n>", fmt(nrow(d)),
         "</td><td class=n>", fmt(e), "</td>",
         paste0("<td class=n>", vapply(c("yes", "p10", "no"), function(k) {
           m <- sum(d$key == k); paste0(fmt(m), " (", pct(m, e), ")") }, ""), "</td>", collapse = ""),
         "</tr>")
}
results_tbl <- paste0('<div class="scroll"><table>\n<tr><th>Claim type</th><th class=n>Claims</th><th class=n>Extended</th>',
  '<th class=n>Holds</th><th class=n>p&lt;.10 only</th><th class=n>Does not hold</th></tr>\n',
  paste(vapply(names(TEMPORALITY), function(t) result_row(TEMPORALITY[[t]],
    claims[claims$claim_temporality %in% t, ]), ""), collapse = "\n"),
  "\n", result_row("All", claims, "total"), "\n</table></div>")

# ---- index.html -------------------------------------------------------------

if (file.exists(PDF) && requireNamespace("pdftools", quietly = TRUE) &&
    (!file.exists(THUMB) || file.mtime(PDF) > file.mtime(THUMB))) {
  bm <- pdftools::pdf_render_page(PDF, page = 1, dpi = 110)
  if (requireNamespace("png", quietly = TRUE)) png::writePNG(bm, THUMB)
}

thumb_inner <- if (file.exists(THUMB)) paste0('<img src="', THUMB, '" alt="First page of the working paper">') else
  paste0('<div class="ph"><div class="t">', TITLE, '</div><div class="a">', AUTHORS, '</div>',
         paste(rep('<i></i>', 6), collapse = ""), '<i class="s"></i><i class="g"></i>',
         paste(rep('<i></i>', 9), collapse = ""), '<i class="s"></i><i class="g"></i>',
         paste(rep('<i></i>', 7), collapse = ""), '<i class="s"></i>',
         '<div class="st">PLACEHOLDER</div></div>')

wp_note <- paste0(
  if (file.exists(PDF)) paste0('Version of ', format(file.mtime(PDF), "%d %B %Y"), '.') else 'PDF not yet uploaded.',
  if (PREPRINT_URL != "") paste0(' Also at <a href="', PREPRINT_URL, '">', esc(PREPRINT_URL), '</a>.') else '')

# the register: papers ordered by share of extended claims that hold, then by number of claims
ord <- do.call(rbind, lapply(split(claims, claims$paper_id), function(d) {
  e <- sum(d$key != "na")
  data.frame(paper_id = d$paper_id[1], share = if (e) sum(d$key == "yes") / e else -1, n = nrow(d))
}))
ord <- ord[order(-ord$share, -ord$n, ord$paper_id), ]
key_order <- c(yes = 1, p10 = 2, no = 3, na = 4)

card_rows <- vapply(ord$paper_id, function(id) {
  d <- claims[claims$paper_id == id, ]
  d <- d[order(key_order[d$key]), ]
  holes <- paste0('<a class="h ', d$key, '" href="', paper_url(id), '#', esc(d$claim_id), '" title="',
                  esc(trunc_txt(d$anes_claim, 160)), ' [', gsub("&lt;", "<", LABEL[d$key]), ']"></a>', collapse = "")
  paste0('<div class="row"><a class="lab" href="', paper_url(id), '">', short_cite(id), '</a><div class="holes">', holes, '</div></div>')
}, "")

index <- paste0('<img class="banner" src="assets/punchcard.svg" alt="A punch card reading DURABILITY OF ANES FINDINGS 1948-2024">
<center>
<h1>', TITLE, '</h1>
<p class="authors">', AUTHORS, '</p>
</center>
', NAV(""), '
<hr>

<div class="wp">
<a class="thumb" href="', PDF, '">', thumb_inner, '</a>
<div>
<p class="big"><a href="', PDF, '">Working paper (PDF)</a></p>
<p class="small faint">', wp_note, '</p>
<p class="lede">Findings published with American National Election Studies data, re-tested on the ANES waves released after publication.
Same model, same coding, same weights as the original authors. Only the data are new.</p>
</div>
</div>

<table class="big">
<tr><th>Papers screened</th><th>Papers extended</th><th>Claims coded</th><th>Extended claims that hold</th></tr>
<tr><td>', n_screened, '</td><td>', n_papers_c, '</td><td>', fmt(n_claims), '</td><td style="color:#b3261e">', pct(n_yes, n_ext), '</td></tr>
</table>

<h2 id="register">The register</h2>
<p class="key"><span><i class="h yes"></i> holds</span><span><i class="h p10"></i> p&lt;.10 only</span><span><i class="h no"></i> does not hold</span><span><i class="h na"></i> not extended</span></p>
<div class="card">
', paste(card_rows, collapse = "\n"), '
</div>
<p class="caption">One mark per claim, one row per paper. Papers ordered by the share of their extended claims that hold. Each mark links to the claim.</p>

<h2 id="results">Results by claim type</h2>
', results_tbl, '
<p class="caption">Percentages are of extended claims. A claim is not extended when an item was dropped or changed in later waves.</p>

<h2 id="coding">How claims are coded</h2>
<p>Each paper is screened for whether its ANES claims can be extended. Each extendable claim is re-estimated on the later waves and coded for whether it still holds.
Extraction, extension and coding were done by an LLM agent pipeline (Claude) following a codebook. The team hand-coded a subset of papers to validate it.</p>
<div class="scroll"><table>
<tr><th>Test</th><th>Code</th><th>Meaning</th></tr>
<tr><td>formal</td><td>', stamp("yes"), '</td><td>same sign as claimed, p &lt; .05</td></tr>
<tr><td>formal</td><td>', stamp("p10"), '</td><td>same sign, .05 &le; p &lt; .10</td></tr>
<tr><td>formal</td><td>', stamp("no"), '</td><td>p &ge; .10, or significant in the opposite direction</td></tr>
<tr><td>descriptive</td><td>', stamp("yes"), '</td><td>the pattern described is in the extended data</td></tr>
<tr><td>descriptive</td><td>', stamp("no"), '</td><td>it is not</td></tr>
</table></div>
<p>Null claims are coded in reverse. What the extension is compared with depends on the claim type:</p>
<ul>
<li><b>pooled</b>: the claim on the new pool, paper waves plus extension waves</li>
<li><b>single year</b>: the claim on the most recent extension wave</li>
<li><b>temporal</b>: whether the claimed trend continues through the extended series; by wave, the change from the preceding wave</li>
<li><b>temporal stability</b>: the claim on each extension wave alone; holds if it holds in at least half of them</li>
</ul>
')
page("index.html", TITLE, index)

# ---- claims.html ------------------------------------------------------------

test_line <- function(r) {
  t <- if (is.na(r$test)) "" else trunc_txt(r$test, 140)
  paste(esc(c(r$figure_table, t)[c(!is.na(r$figure_table), t != "")]), collapse = ": ")
}

claim_rows <- vapply(seq_len(nrow(claims)), function(i) {
  r <- claims[i, ]
  paste0('<tr data-t="', r$claim_temporality, '" data-h="', r$key, '">',
    '<td><a href="', paper_url(r$paper_id), '#', esc(r$claim_id), '">', short_cite(r$paper_id), '</a></td>',
    '<td>', esc(r$anes_claim), '<span class="sub">', test_line(r), '</span></td>',
    '<td>', TEMPORALITY[[r$claim_temporality]], '<span class="sub">', esc(r$test_type), '</span></td>',
    '<td class="mono small">', esc(r$paper_waves), '</td>',
    '<td>', stamp(r$key), '</td>',
    '<td>', by_wave(r$year_claims, r$test_type), '</td></tr>')
}, "")

claims_body <- paste0('<p class="kicker">', fmt(n_claims), ' claims &middot; ', n_papers_c, ' papers</p>
<h1 class="page">Claims</h1>
<p>The headline code says whether the claim holds on the extended data; <i>by wave</i> codes each extension wave.
See <a href="index.html">how claims are coded</a>.</p>
<div class="controls">
<input id="q" type="search" placeholder="search claims" size="26" oninput="f()">
<select id="t" onchange="f()"><option value="">all claim types</option>',
  paste0('<option value="', names(TEMPORALITY), '">', TEMPORALITY, '</option>', collapse = ""), '</select>
<select id="h" onchange="f()"><option value="">all results</option>',
  paste0('<option value="', names(LABEL), '">', LABEL, '</option>', collapse = ""), '</select>
<span><span id="n">', fmt(n_claims), '</span> shown</span>
</div>
<div class="scroll"><table class="list" id="claims">
<thead><tr><th>Paper</th><th>Claim</th><th>Type</th><th>Paper waves</th><th>Holds</th><th>By wave</th></tr></thead>
<tbody>
', paste(claim_rows, collapse = "\n"), '
</tbody></table></div>
<script>
var rows = Array.prototype.slice.call(document.querySelectorAll("#claims tbody tr"));
function f() {
  var q = document.getElementById("q").value.toLowerCase(),
      t = document.getElementById("t").value, h = document.getElementById("h").value, n = 0;
  rows.forEach(function (r) {
    var ok = (!q || r.textContent.toLowerCase().indexOf(q) > -1) &&
             (!t || r.getAttribute("data-t") == t) && (!h || r.getAttribute("data-h") == h);
    r.style.display = ok ? "" : "none"; if (ok) n++;
  });
  document.getElementById("n").textContent = n.toLocaleString("en");
}
</script>')
page("claims.html", paste("Claims |", TITLE), claims_body, here = "claims")

# ---- papers.html and papers/<id>.html ---------------------------------------

paper_rows <- vapply(screening$paper_id, function(id) {
  s  <- studies[studies$id == id, ]
  sc <- screening[screening$paper_id == id, ]
  d  <- claims[claims$paper_id == id, ]
  cnt <- function(k) sum(d$key == k)
  paste0('<tr><td><a href="', paper_url(id), '">', short_cite(id), '</a></td>',
    '<td>', esc(s$title), '<span class="sub">', esc(s$journal), '</span></td>',
    '<td class="mono small">', yn(sc$conceptually_extendable), ' / ', yn(sc$technically_extendable), '</td>',
    '<td class=n>', nrow(d), '</td><td class=n>', cnt("yes"), '</td><td class=n>', cnt("p10"),
    '</td><td class=n style="color:var(--red)">', cnt("no"), '</td></tr>')
}, "")

papers_body <- paste0('<p class="kicker">', n_screened, ' papers screened</p>
<h1 class="page">Papers</h1>
<p>Extendable: conceptually / technically.</p>
<div class="scroll"><table class="list">
<thead><tr><th>Paper</th><th>Title</th><th>Extendable</th><th class=n>Claims</th>
<th class=n>Holds</th><th class=n>p&lt;.10</th><th class=n>Does not hold</th></tr></thead>
<tbody>
', paste(paper_rows, collapse = "\n"), '
</tbody></table></div>')
page("papers.html", paste("Papers |", TITLE), papers_body, here = "papers")

kv <- function(label, value) if (is.na(value) || value == "") "" else
  paste0("<tr><th>", label, "</th><td>", value, "</td></tr>\n")

for (id in screening$paper_id) {
  s  <- studies[studies$id == id, ]
  sc <- screening[screening$paper_id == id, ]
  d  <- claims[claims$paper_id == id, ]
  doi <- if (nrow(s) && !is.na(s$doi)) paste0('<a href="https://doi.org/', esc(s$doi), '">doi:', esc(s$doi), '</a>') else ""

  claim_html <- if (nrow(d) == 0) "<p>No claims coded.</p>" else paste(vapply(seq_len(nrow(d)), function(i) {
    r <- d[i, ]
    paste0('<h3 id="', esc(r$claim_id), '" class="claim-head">', stamp(r$key), '<span class="mono small faint">', esc(r$claim_id), '</span></h3>\n',
      '<p>', esc(r$anes_claim), '</p>\n<table class="kv">\n',
      kv("By wave", by_wave(r$year_claims, r$test_type)),
      kv("Claim type", TEMPORALITY[[r$claim_temporality]]),
      kv("Test", paste0(esc(r$test_type), if (!is.na(r$test)) paste0(": ", esc(r$test)) else "")),
      kv("Source", paste(c(esc(r$figure_table), esc(r$claim_location)), collapse = "; ")),
      kv("Paper waves", esc(r$paper_waves)),
      kv("Extension waves", esc(r$extension_waves)),
      kv("Coder confidence", esc(r$coder_confidence)),
      '</table>')
  }, ""), collapse = "\n")

  body <- paste0('<p class="kicker"><a href="../papers.html">Papers</a> / ', esc(s$journal), '</p>',
    '<h1 class="page">', short_cite(id), '</h1>\n',
    '<p class="lede">&ldquo;', esc(s$title), '.&rdquo;</p>',
    '<p class="authors">', esc(s$authors), '. ', esc(s$year), '. <i>', esc(s$journal), '</i>. ', doi, '</p>\n',
    '<table class="kv">\n',
    kv("Conceptually extendable", yn(sc$conceptually_extendable)),
    kv("Technically extendable", yn(sc$technically_extendable)),
    '</table>\n',
    '<h2>Claims (', nrow(d), ')</h2>\n', claim_html)
  page(file.path("papers", paste0(id, ".html")), paste(short_cite(id), "|", TITLE), body, root = "../", narrow = TRUE)
}

# ---- local copies of the data (gitignored, not published) -------------------

dir.create("local", showWarnings = FALSE)
write.csv(claims[, setdiff(names(claims), c("key", "notes", "durability_quality"))], "local/claims.csv", row.names = FALSE, na = "")
write.csv(screening[, setdiff(names(screening), "comment")], "local/screening.csv", row.names = FALSE, na = "")

cat("Built", n_screened, "paper pages,", n_claims, "claims.\n")
