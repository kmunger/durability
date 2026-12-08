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
# Punch-card era survey research: manila card stock, carbon ink, printer red, IBM Plex.

FONTS <- '<link rel="preconnect" href="https://fonts.googleapis.com"><link rel="preconnect" href="https://fonts.gstatic.com" crossorigin>
<link href="https://fonts.googleapis.com/css2?family=IBM+Plex+Mono:wght@400;600&family=IBM+Plex+Serif:ital,wght@0,400;0,600;0,700;1,400&display=swap" rel="stylesheet">'

CSS <- r"---(
  :root { --paper: #f1e8d0; --card: #f8f2e2; --ink: #1d1b17; --red: #b3261e; --rule: #cbb98c;
          --faint: #6f6550; --grey: #9b9282; --mono: "IBM Plex Mono", "Courier New", monospace;
          --serif: "IBM Plex Serif", Georgia, "Times New Roman", serif; }
  * { box-sizing: border-box; }
  html { background: var(--paper); }
  body { margin: 0; color: var(--ink); font-family: var(--serif); font-size: 18px; line-height: 1.5; }
  a { color: var(--ink); text-decoration-color: var(--red); text-decoration-thickness: 2px; text-underline-offset: 3px; }
  a:hover { color: var(--red); }
  .wrap { max-width: 1100px; margin: 0 auto; padding: 0 28px; }
  .narrow { max-width: 820px; }

  /* masthead: the printed column numbers along the top of an 80-column card */
  .strip { font-family: var(--mono); font-size: 10px; letter-spacing: 0.42em; color: var(--red);
           white-space: nowrap; overflow: hidden; padding: 6px 0 4px; border-bottom: 1px solid var(--red); opacity: .8; }
  .bar { display: flex; justify-content: space-between; align-items: baseline; gap: 20px; flex-wrap: wrap;
         padding: 14px 0; border-bottom: 3px double var(--ink); margin-bottom: 40px; }
  .brand { font-family: var(--mono); font-weight: 600; text-transform: uppercase; letter-spacing: .12em;
           text-decoration: none; font-size: 14px; }
  .brand span { color: var(--red); }
  .nav a { font-family: var(--mono); text-transform: uppercase; letter-spacing: .08em; font-size: 13px;
           margin-left: 22px; text-decoration: none; border-bottom: 2px solid transparent; }
  .nav a:hover, .nav a.here { border-bottom-color: var(--red); color: var(--ink); }

  h1 { font-weight: 700; font-size: 64px; line-height: 1.0; letter-spacing: -.02em; margin: 0 0 18px; }
  h1.page { font-size: 44px; }
  h2 { font-family: var(--mono); font-weight: 600; font-size: 14px; text-transform: uppercase; letter-spacing: .14em;
       margin: 64px 0 18px; padding-top: 10px; border-top: 1px solid var(--ink); }
  h2 .no { color: var(--red); margin-right: 10px; }
  h3 { font-size: 19px; margin: 36px 0 6px; }
  .kicker { font-family: var(--mono); font-size: 13px; text-transform: uppercase; letter-spacing: .14em; color: var(--red); margin: 0 0 14px; }
  .authors { font-style: italic; margin: 0 0 22px; }
  .lede { font-size: 20px; max-width: 34em; }
  .mono { font-family: var(--mono); }
  .small { font-size: 14px; }
  .faint { color: var(--faint); }

  /* hero */
  .hero { display: grid; grid-template-columns: minmax(0, 1fr) 330px; gap: 56px; align-items: start; }
  .wp-link { display: inline-block; margin-top: 18px; background: var(--ink); color: var(--card); text-decoration: none;
             font-family: var(--mono); font-weight: 600; font-size: 21px; letter-spacing: .04em; text-transform: uppercase;
             padding: 20px 28px; box-shadow: 7px 7px 0 var(--red); transition: transform .08s, box-shadow .08s; }
  .wp-link:hover { color: var(--card); transform: translate(3px, 3px); box-shadow: 4px 4px 0 var(--red); }
  .wp-link .arrow { color: var(--red); margin-left: 12px; }
  .wp-note { font-family: var(--mono); font-size: 12px; color: var(--faint); margin-top: 16px; }
  .thumb { display: block; transform: rotate(1.6deg); border: 1px solid var(--ink); background: #fffdf7;
           box-shadow: 12px 12px 0 var(--ink); transition: transform .15s; text-decoration: none; }
  .thumb:hover { transform: rotate(0deg); }
  .thumb img { display: block; width: 100%; height: auto; }
  /* placeholder first page until the PDF exists */
  .ph { aspect-ratio: 8.5 / 11; padding: 34px 30px; position: relative; overflow: hidden; color: var(--ink); }
  .ph .t { font-weight: 700; font-size: 17px; text-align: center; line-height: 1.2; margin-top: 18px; }
  .ph .a { font-size: 9px; text-align: center; margin: 8px 0 18px; font-style: italic; }
  .ph .ab { font-family: var(--mono); font-size: 8px; text-transform: uppercase; letter-spacing: .1em; text-align: center; margin-bottom: 6px; }
  .ph i { display: block; height: 5px; background: #d8d0bd; margin: 0 6px 6px; }
  .ph i.s { margin-right: 40%; } .ph i.g { height: 0; margin-bottom: 14px; }
  .ph .st { position: absolute; top: 44%; left: 50%; transform: translate(-50%, -50%) rotate(-14deg);
            border: 3px solid var(--red); color: var(--red); font-family: var(--mono); font-weight: 600; font-size: 15px;
            letter-spacing: .12em; padding: 6px 12px; background: rgba(255, 253, 247, .85); white-space: nowrap; }

  /* big numbers */
  .figs { display: grid; grid-template-columns: repeat(4, 1fr); border-top: 1px solid var(--ink); border-bottom: 1px solid var(--ink); margin-top: 64px; }
  .figs div { padding: 18px 18px 16px; border-left: 1px solid var(--rule); }
  .figs div:first-child { border-left: 0; padding-left: 0; }
  .figs b { display: block; font-size: 54px; font-weight: 600; line-height: 1; letter-spacing: -.02em; }
  .figs b.red { color: var(--red); }
  .figs span { font-family: var(--mono); font-size: 12px; text-transform: uppercase; letter-spacing: .1em; color: var(--faint); }

  /* the register as a punch card: one mark per claim */
  .key { font-family: var(--mono); font-size: 12px; text-transform: uppercase; letter-spacing: .08em; margin: 0 0 16px; }
  .key span { margin-right: 18px; white-space: nowrap; }
  .card { background: var(--card); border: 1px solid var(--rule); padding: 18px 20px 14px;
          clip-path: polygon(22px 0, 100% 0, 100% 100%, 0 100%, 0 22px); }
  .row { display: grid; grid-template-columns: 240px 1fr; gap: 14px; align-items: start; padding: 2px 0; }
  .row:hover { background: #efe5c9; }
  .row .lab { font-family: var(--mono); font-size: 11.5px; text-align: right; white-space: nowrap; overflow: hidden;
              text-overflow: ellipsis; text-decoration: none; line-height: 16px; }
  .holes { display: flex; flex-wrap: wrap; gap: 3px; padding-top: 2px; }
  .h { display: block; width: 8px; height: 12px; }
  .h.yes { background: var(--ink); } .h.p10 { background: var(--grey); } .h.no { background: var(--red); }
  .h.na { border: 1px solid var(--rule); }
  .h:hover { outline: 2px solid var(--red); outline-offset: 1px; }
  .caption { font-size: 14px; color: var(--faint); margin-top: 12px; }

  /* tables */
  table { border-collapse: collapse; width: 100%; }
  th { font-family: var(--mono); font-weight: 600; font-size: 12px; text-transform: uppercase; letter-spacing: .08em;
       text-align: left; vertical-align: bottom; padding: 8px 10px; border-bottom: 2px solid var(--ink); }
  td { padding: 8px 10px; vertical-align: top; border-bottom: 1px solid var(--rule); }
  td.n, th.n { text-align: right; font-family: var(--mono); font-size: 15px; }
  tr.total td { border-top: 2px solid var(--ink); border-bottom: 0; font-weight: 600; }
  table.list { font-size: 15px; line-height: 1.35; }
  table.list tbody tr:hover { background: var(--card); }
  table.kv th { width: 12em; vertical-align: top; border-bottom: 1px solid var(--rule); color: var(--faint); font-weight: 400; }
  .scroll { overflow-x: auto; }
  .sub { display: block; font-family: var(--mono); font-size: 11.5px; color: var(--faint); margin-top: 4px; }
  .wave { font-family: var(--mono); font-size: 12px; margin-right: 6px; }

  /* results as rubber stamps */
  .stamp { display: inline-block; font-family: var(--mono); font-size: 11px; font-weight: 600; text-transform: uppercase;
           letter-spacing: .06em; padding: 1px 6px; border: 1.5px solid currentColor; white-space: nowrap; line-height: 1.5; }
  .stamp.yes { color: var(--ink); } .stamp.p10 { color: var(--faint); } .stamp.no { color: var(--red); }
  .stamp.na { color: var(--grey); border-style: dashed; }
  .claim-head { display: flex; gap: 14px; align-items: baseline; }

  .controls { display: flex; flex-wrap: wrap; gap: 10px; align-items: center; margin: 0 0 18px; font-family: var(--mono); font-size: 13px; }
  input, select { font-family: var(--mono); font-size: 14px; background: var(--card); color: var(--ink);
                  border: 1.5px solid var(--ink); border-radius: 0; padding: 7px 10px; }
  input:focus, select:focus { outline: 2px solid var(--red); outline-offset: 1px; }

  footer.wrap { margin-top: 80px; padding: 16px 0 40px; border-top: 3px double var(--ink); font-family: var(--mono); font-size: 12px; color: var(--faint); }
  footer a { color: var(--faint); }

  @media (max-width: 820px) {
    h1 { font-size: 42px; }
    .hero { grid-template-columns: 1fr; }
    .thumb { max-width: 280px; }
    .figs { grid-template-columns: repeat(2, 1fr); }
    .figs div:nth-child(3) { border-left: 0; padding-left: 0; }
    .row { grid-template-columns: 120px 1fr; }
    .nav a { margin: 0 16px 0 0; }
  }
)---"

STRIP <- paste(rep(c(1:9, 0), 40), collapse = " ")

header <- function(root, here = "") {
  nav <- function(href, label, key) paste0('<a href="', root, href, '"', if (here == key) ' class="here"', '>', label, '</a>')
  paste0('<div class="strip">', STRIP, '</div>\n<div class="wrap"><div class="bar">',
    '<a class="brand" href="', root, 'index.html">Durability <span>/</span> ANES</a><nav class="nav">',
    nav("claims.html", "Claims", "claims"), nav("papers.html", "Papers", "papers"),
    nav(PDF, "Working paper", "pdf"), '</nav></div></div>\n')
}

page <- function(path, title, body, root = "", here = "", narrow = FALSE) {
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  html <- paste0('<!DOCTYPE html>\n<html lang="en">\n<head>\n<meta charset="utf-8">\n',
    '<meta name="viewport" content="width=device-width, initial-scale=1">\n',
    '<title>', title, '</title>\n', FONTS, '\n<style>', CSS, '</style>\n</head>\n<body>\n',
    header(root, here), '<main class="wrap', if (narrow) ' narrow', '">\n', body, '\n</main>\n',
    '<footer class="wrap">Built ', format(Sys.Date(), "%d %B %Y"), ' &middot; <a href="', REPO_URL, '">source</a></footer>\n',
    '</body>\n</html>\n')
  writeLines(html, path, useBytes = TRUE)
}

# ---- summary numbers --------------------------------------------------------

n_screened <- nrow(screening)
n_tech     <- sum(screening$technically_extendable == 1, na.rm = TRUE)
n_papers_c <- length(unique(claims$paper_id))
n_claims   <- nrow(claims)
n_ext      <- sum(claims$key != "na")
n_yes      <- sum(claims$key == "yes")

result_row <- function(lab, d, cls = "") {
  e <- sum(d$key != "na")
  paste0('<tr', if (cls != "") paste0(' class="', cls, '"'), '><td>', lab, "</td><td class=n>", fmt(nrow(d)),
         "</td><td class=n>", fmt(e), "</td>",
         paste0("<td class=n>", vapply(c("yes", "p10", "no"), function(k) {
           m <- sum(d$key == k); paste0(fmt(m), " &nbsp;<span class=faint>", pct(m, e), "</span>") }, ""), "</td>", collapse = ""),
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
         '<div class="ab">Abstract</div>', paste(rep('<i></i>', 6), collapse = ""), '<i class="s"></i><i class="g"></i>',
         paste(rep('<i></i>', 9), collapse = ""), '<i class="s"></i><i class="g"></i>',
         paste(rep('<i></i>', 7), collapse = ""), '<i class="s"></i>',
         '<div class="st">DRAFT &middot; PLACEHOLDER</div></div>')

wp_note <- paste0(
  if (file.exists(PDF)) paste0('Version of ', format(file.mtime(PDF), "%d %B %Y")) else 'PDF not yet uploaded',
  if (PREPRINT_URL != "") paste0(' &middot; also at <a href="', PREPRINT_URL, '">', esc(PREPRINT_URL), '</a>') else '')

# the punch card: papers ordered by share of extended claims that hold, then by number of claims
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

index <- paste0('
<section class="hero">
<div>
<p class="kicker">ANES 1948&ndash;2024 &middot; ', n_papers_c, ' papers &middot; ', fmt(n_claims), ' claims</p>
<h1>', TITLE, '</h1>
<p class="authors">', AUTHORS, '</p>
<p class="lede">Findings published with American National Election Studies data, re-tested on the ANES waves released after publication.
Same model, same coding, same weights as the original authors. Only the data are new.</p>
<a class="wp-link" href="', PDF, '">Read the working paper<span class="arrow">&darr; PDF</span></a>
<p class="wp-note">', wp_note, '</p>
</div>
<a class="thumb" href="', PDF, '">', thumb_inner, '</a>
</section>

<div class="figs">
<div><b>', n_screened, '</b><span>papers screened</span></div>
<div><b>', n_papers_c, '</b><span>papers extended</span></div>
<div><b>', fmt(n_claims), '</b><span>claims coded</span></div>
<div><b class="red">', pct(n_yes, n_ext), '</b><span>of extended claims hold</span></div>
</div>

<h2><span class="no">01</span>The register</h2>
<p class="key"><span><i class="h yes" style="display:inline-block"></i> holds</span><span><i class="h p10" style="display:inline-block"></i> p&lt;.10 only</span><span><i class="h no" style="display:inline-block"></i> does not hold</span><span><i class="h na" style="display:inline-block"></i> not extended</span></p>
<div class="card">
', paste(card_rows, collapse = "\n"), '
</div>
<p class="caption">One mark per claim, one row per paper. Papers ordered by the share of their extended claims that hold. Each mark links to the claim.</p>

<h2><span class="no">02</span>Results by claim type</h2>
', results_tbl, '
<p class="caption">Percentages are of extended claims. A claim is not extended when an item was dropped or changed in later waves.</p>

<h2><span class="no">03</span>How claims are coded</h2>
<p>Each paper is screened for whether its ANES claims can be extended. Each extendable claim is re-estimated on the later waves and coded for whether it still holds.
Extraction, extension and coding were done by an LLM agent pipeline (Claude) following a codebook; the team hand-coded a subset of papers to validate it.</p>
<div class="scroll"><table>
<tr><th>Test</th><th>Code</th><th>Meaning</th></tr>
<tr><td>formal</td><td>', stamp("yes"), '</td><td>same sign as claimed, p &lt; .05</td></tr>
<tr><td>formal</td><td>', stamp("p10"), '</td><td>same sign, .05 &le; p &lt; .10</td></tr>
<tr><td>formal</td><td>', stamp("no"), '</td><td>p &ge; .10, or significant in the opposite direction</td></tr>
<tr><td>descriptive</td><td>', stamp("yes"), '</td><td>the pattern described is in the extended data</td></tr>
<tr><td>descriptive</td><td>', stamp("no"), '</td><td>it is not</td></tr>
</table></div>
<p>Null claims are coded in reverse. What the extension is compared with depends on the claim type:</p>
<table>
<tr><td style="width:11em"><b>pooled</b></td><td>the claim on the new pool, paper waves plus extension waves</td></tr>
<tr><td><b>single year</b></td><td>the claim on the most recent extension wave</td></tr>
<tr><td><b>temporal</b></td><td>whether the claimed trend continues through the extended series; by wave, the change from the preceding wave</td></tr>
<tr><td><b>temporal stability</b></td><td>the claim on each extension wave alone; holds if it holds in at least half of them</td></tr>
</table>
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
