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

# The combined agent codes for 283 papers (eleven A0min runs, codebook 1.3; combined 13 Dec 2026; Bolstad_2024 run, extension not finished)
CLAIMS_FILE    <- file.path(RESULTS, "p283_combined/claims_all.csv")
SCREENING_FILE <- file.path(RESULTS, "p283_combined/screening_all.csv")
# Example figure (shown in the durability section), copied into assets/ on each build
HEADER_SRC <- file.path(RESULTS, "wp_running_examples/fowler_nonvoter_gap.png")
HEADER_CAPTION <- paste("Fowler (2015). Democratic share among non-voters minus voters, by ANES wave, unweighted, with 95% intervals.",
  "Grey: waves in the paper. Blue: extension waves. Dashed: published pooled estimate (1952&ndash;2008) and pooled extension waves (2012&ndash;2024).",
  "Dotted: new pool, 1952&ndash;2024.")
HEADER_PAPER <- "Fowler_2015"

TITLE   <- "Durability of ANES findings"
AUTHORS <- "Kevin Munger, Mathieu Dubied, Marcos Echevarria-Eirea, Fabian Pawelczyk, Sebastian Ramirez-Ruiz"
PDF       <- "paper/durability.pdf"    # the working paper
THUMB     <- "paper/frontpage.png"     # its first page; made from the PDF if pdftools is installed
PREPRINT_URL <- ""                     # preprint DOI or URL, if posted
GOATCOUNTER <- ""                      # GoatCounter code (the part before .goatcounter.com); "" = no counter
REPO_URL  <- "https://github.com/kmunger/durability"

# ---- read -------------------------------------------------------------------

claims    <- read.csv(CLAIMS_FILE, stringsAsFactors = FALSE, na.strings = c("", "NA"))
screening <- read.csv(SCREENING_FILE, stringsAsFactors = FALSE, na.strings = c("", "NA"))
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
# alphabetical order of the citation shown (accents folded), then claim number
cite_key <- function(id) tolower(iconv(gsub("<[^>]+>|&[a-z]+;", "", vapply(id, short_cite, "")), "UTF-8", "ASCII//TRANSLIT"))
claim_num <- function(cid) { m <- regmatches(cid, regexec("-([0-9]+)-([0-9]+)$", cid)); vapply(m, function(x) if (length(x) == 3) as.numeric(x[2]) * 1000 + as.numeric(x[3]) else 0, 0) }
claims <- claims[order(cite_key(claims$paper_id), claims$paper_id, claim_num(claims$claim_id)), ]

TEMPORALITY <- c(pooled = "pooled", single_year = "single year", temporal = "temporal",
                 temporal_stability = "temporal stability")
yn <- function(x) ifelse(is.na(x), "&ndash;", ifelse(x == 1, "yes", "no"))

claims$key <- code_key(claims$holds_headline, claims$test_type)

# ---- style ------------------------------------------------------------------
# Early-web plain (as the PING page), with the register as a grid of marks.

CSS <- r"---(
  body { background: #fff; color: #000; font-family: "Times New Roman", Times, serif; font-size: 18px; line-height: 1.4;
         max-width: 820px; margin: 0 auto; padding: 24px 16px 48px; }
  a:link { color: #0000ee; } a:visited { color: #551a8b; }
  h1 { font-size: 30px; margin: 10px 0 4px; }
  h2 { font-size: 21px; margin-top: 36px; }
  h3 { font-size: 18px; margin: 28px 0 4px; }
  hr { border: 0; border-top: 1px solid #000; }
  blockquote { margin: 0 0 16px 32px; }
  tt, .mono { font-family: "Courier New", Courier, monospace; }
  .small { font-size: 14px; }
  .faint { color: #555; }
  .kicker { font-family: "Courier New", Courier, monospace; font-size: 14px; margin: 0; }
  .lede { font-size: 19px; }
  .authors { margin: 0 0 10px; }
  .banner { display: block; width: 70%; height: auto; margin: 22px auto 0; border: 1px solid #000; }
  .headcap { width: 70%; margin: 6px auto 0; }

  table { border-collapse: collapse; width: 100%; }
  th, td { border: 1px solid #000; padding: 4px 8px; text-align: left; vertical-align: top; }
  th { background: #c0c0c0; }
  td.n, th.n { text-align: right; }
  tr.total td { font-weight: bold; }
  table.list { font-size: 15px; line-height: 1.3; }
  table.kv th { width: 12em; background: #e6e6e6; font-weight: normal; }
  div.big { display: grid; grid-template-columns: repeat(4, 1fr); border: 1px solid #000; margin: 24px 0; }
  div.big div { border-left: 1px solid #000; text-align: center; padding: 8px 4px; }
  div.big div:first-child { border-left: 0; }
  div.big b { display: block; font-size: 30px; }
  div.big span { font-size: 15px; }
  mark { background: #ffff00; color: inherit; padding: 0; }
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
  .card { background: #fff; border: 1px solid #000; padding: 12px 14px 10px; }
  .row { display: grid; grid-template-columns: 200px 1fr; gap: 10px; align-items: start; }
  .row .lab { font-family: "Courier New", Courier, monospace; font-size: 12px; text-align: right; white-space: nowrap;
              overflow: hidden; text-overflow: ellipsis; line-height: 15px; text-decoration: none; }
  .row .lab:hover { text-decoration: underline; }
  .holes { display: flex; flex-wrap: wrap; gap: 2px; padding-top: 1px; }
  .h { display: inline-block; width: 6px; height: 12px; }
  .h.yes { background: #000; } .h.p10 { background: #888; } .h.no { background: #b3261e; }
  .h.na { border: 1px solid #999; box-sizing: border-box; }
  .caption { font-size: 14px; color: #444; }

  .stamp { display: inline-block; font-family: "Courier New", Courier, monospace; font-size: 12px; font-weight: bold;
           text-transform: uppercase; padding: 0 4px; border: 1px solid currentColor; white-space: nowrap; }
  .stamp.yes { color: #000; } .stamp.p10 { color: #666; } .stamp.no { color: #b3261e; } .stamp.na { color: #888; border-style: dashed; }
  .claim-head { display: flex; gap: 10px; align-items: baseline; }
  .controls { margin: 0 0 14px; }
  input, select { font-family: inherit; font-size: 16px; }

  @media (max-width: 600px) {
    .banner, .headcap { width: 100%; }
    body { font-size: 17px; padding: 14px 12px 40px; }
    h1 { font-size: 25px; }
    th, td { padding: 3px 5px; font-size: 14px; }
    .wp { grid-template-columns: 1fr; } .wp > div { order: -1; } .wp .thumb { max-width: 150px; } .wp .big { font-size: 24px; margin-top: 0; }
    div.big { grid-template-columns: 1fr 1fr; }
    div.big div:nth-child(3) { border-left: 0; }
    div.big div:nth-child(n+3) { border-top: 1px solid #000; }
    div.big b { font-size: 24px; }
    .card { padding: 10px 8px; }
    .row { grid-template-columns: 1fr; gap: 1px; margin-bottom: 5px; }
    .row .lab { text-align: left; }
    /* tables of claims and papers become one block per row */
    table.stack thead { display: none; }
    table.stack, table.stack tbody, table.stack tr, table.stack td { display: block; width: 100%; box-sizing: border-box; }
    table.stack tr { border: 1px solid #000; margin-bottom: 10px; }
    table.stack td { border: 0; border-bottom: 1px solid #ddd; }
    table.stack td:last-child { border-bottom: 0; }
    table.stack td[data-l]::before { content: attr(data-l) ": "; font-weight: bold; }
    table.stack td.n { display: inline-block; width: auto; text-align: left; border: 0; padding-right: 14px; }
    table.kv th { width: 7em; }
  }
)---"

dir.create("assets", showWarnings = FALSE)
if (file.exists(HEADER_SRC)) invisible(file.copy(HEADER_SRC, "assets/header.png", overwrite = TRUE))

# GoatCounter counts clicks on links carrying this attribute as the event "durability-pdf"
PDF_CLICK <- ' data-goatcounter-click="durability-pdf" data-goatcounter-title="Working paper PDF"'

NAV <- function(root) paste0('<p>[ <a href="', root, 'index.html">home</a> | <a href="', root, 'claims.html">claims</a> | <a href="',
  root, 'papers.html">papers</a> | <a href="', root, PDF, '"', PDF_CLICK, '>working paper</a> ]</p>')

page <- function(path, title, body, root = "", here = "", narrow = FALSE) {
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  html <- paste0('<!DOCTYPE html>\n<html lang="en">\n<head>\n<meta charset="utf-8">\n',
    '<meta name="viewport" content="width=device-width, initial-scale=1">\n',
    '<title>', title, '</title>\n<style>', CSS, '</style>\n',
    if (GOATCOUNTER == "") "" else paste0('<script data-goatcounter="https://', GOATCOUNTER,
      '.goatcounter.com/count" async src="//gc.zgo.at/count.js"></script>\n'),
    '</head>\n<body>\n',
    if (root == "" && here == "") "" else paste0('<p class="kicker"><a href="', root, 'index.html">', TITLE, '</a></p>\n'),
    if (root == "" && here == "") "" else NAV(root),
    body, '\n<hr>\n<p class="small">Built ', format(Sys.Date(), "%d %B %Y"), '. <a href="', REPO_URL, '">Source</a>.</p>\n',
    '</body>\n</html>\n')
  writeLines(html, path, useBytes = TRUE)
}

# ---- summary numbers --------------------------------------------------------

n_screened <- nrow(screening)
n_papers_c <- length(unique(claims$paper_id))
n_tech     <- sum(screening$technically_extendable == 1, na.rm = TRUE)
n_claims   <- nrow(claims)
n_ext      <- sum(claims$key != "na")
n_yes      <- sum(claims$key %in% c("yes", "p10"))   # holds = codes 1 and 2, as in the paper

result_row <- function(lab, d, cls = "") {
  e <- sum(d$key != "na")
  paste0('<tr', if (cls != "") paste0(' class="', cls, '"'), '><td>', lab, "</td><td class=n>", fmt(nrow(d)),
         "</td><td class=n>", fmt(e), "</td>",
         paste0("<td class=n>", vapply(list(c("yes", "p10"), "p10", "no"), function(k) {
           m <- sum(d$key %in% k); paste0(fmt(m), " (", pct(m, e), ")") }, ""), "</td>", collapse = ""),
         "</tr>")
}
results_tbl <- paste0('<div class="scroll"><table>\n<tr><th>Claim type</th><th class=n>Claims</th><th class=n>Extended</th>',
  '<th class=n>Holds</th><th class=n>of which p&lt;.10 only</th><th class=n>Does not hold</th></tr>\n',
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

# the register: papers in alphabetical order of the citation shown
ord <- data.frame(paper_id = unique(claims$paper_id))
key_order <- c(yes = 1, p10 = 2, no = 3, na = 4)

card_rows <- vapply(ord$paper_id, function(id) {
  d <- claims[claims$paper_id == id, ]
  d <- d[order(key_order[d$key]), ]
  holes <- paste0('<a class="h ', d$key, '" href="', paper_url(id), '#', esc(d$claim_id), '" title="',
                  esc(trunc_txt(d$anes_claim, 160)), ' [', gsub("&lt;", "<", LABEL[d$key]), ']"></a>', collapse = "")
  paste0('<div class="row"><a class="lab" href="', paper_url(id), '">', short_cite(id), '</a><div class="holes">', holes, '</div></div>')
}, "")

index <- paste0('<center>
<h1>', TITLE, '</h1>
<p class="authors">', AUTHORS, '</p>
</center>
', NAV(""), '
<hr>

<div class="wp">
<a class="thumb" href="', PDF, '"', PDF_CLICK, '>', thumb_inner, '</a>
<div>
<p class="big"><a href="', PDF, '"', PDF_CLICK, '>Working paper (PDF)</a></p>
<p class="small faint">', wp_note, '</p>
<p class="lede">Findings published with American National Election Studies data, re-tested on the ANES waves released after publication.
Same model, same coding, same weights as the original authors. Only the data are new.</p>
</div>
</div>

<h2 id="durability">What durability is</h2>
<blockquote><i>Generalizations decay. At one time a conclusion describes the existing situation well, at a later time it accounts for rather
little variance, and ultimately it is valid only as history.</i> &mdash;Cronbach (1975)</blockquote>
<p>A central tenet of the &ldquo;replication crisis&rdquo; is that published findings are only credible if they can be replicated.
Replication cannot distinguish between claims that were never true and claims that are no longer true unless we assume temporal validity
between the original and replication contexts (Munger, 2023). Put another way: replication is just the special case of durability in which
the world is assumed not to move. This is a very strong assumption, one that cuts against the &ldquo;agnostic impulse&rdquo; of the causal revolution.
If we prefer not to make this assumption, then finding that a claim is not durable tells us little about the quality or validity of the original study.</p>
<p>Durability is generalization along one dimension of context, calendar time, with the others held fixed by the survey institution rather than
by the researcher. A claim is published on ANES data from a window of waves ending in some year. Its durability at a horizon of <i>h</i> years
is the result of re-running the published operationalization of its test on the ANES waves released in the following <i>h</i> years, with as much
as possible the same population, instrument and specification, and comparing the result to the original. We keep every analytical choice the
original authors made. The standard is the one the authors set for themselves. A formal claim holds if the re-run estimate has the claimed sign
and is statistically significant, and a claim of no relationship holds if it is not significant. A descriptive claim holds if the pattern the
authors describe is still present. We do not require the estimate to match the original in magnitude.</p>
<p>There are two preconditions. A claim must be <i>conceptually extendable</i>: not specific to something that happened once, like the spread of
broadband internet in the 2000s. It must also be <i>technically extendable</i>: later ANES waves must still carry the items its test needs.
The durability of a claim that is not conceptually extendable is intrinsically undefined. For a claim that is not technically extendable it is
contingently undefined, since the ANES could add the items back.</p>
<a href="', paper_url(HEADER_PAPER), '"><img class="banner" src="assets/header.png" alt="', esc(gsub("&ndash;", "-", HEADER_CAPTION)), '"></a>
<p class="caption headcap">', HEADER_CAPTION, '</p>
<p>The figure above is one claim. <a href="', paper_url(HEADER_PAPER), '">Fowler (2015)</a> reports that, pooling the ANES from 1952 to 2008,
non-voters were more Democratic than voters. The gap was still positive in 2012. It has been negative since 2016, and in 2024 it is the most
negative in the series. Pooled through 2024 it is indistinguishable from zero, so the claim is coded as not holding. Each analysis would have
been right about the world at the time, with zero implications for the quality or validity of the original study. The useful information
generated by studying durability is when a claim held true, for theory-building, or whether it is true now, for informing policy.</p>

<div class="big">
<div><b><a href="papers.html">', n_screened, '</a></b><span>papers screened</span></div>
<div><b><a href="papers.html">', n_tech, '</a></b><span>papers extendable</span></div>
<div><b><a href="claims.html">', fmt(n_claims), '</a></b><span>claims coded</span></div>
<div><b style="color:#1b7a2e">', pct(n_yes, n_ext), '</b><span>of extended claims hold</span></div>
</div>

<h2 id="results">Results by claim type</h2>
', results_tbl, '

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

<h2 id="register">The register</h2>
<p class="key"><span><i class="h yes"></i> holds</span><span><i class="h p10"></i> p&lt;.10 only</span><span><i class="h no"></i> does not hold</span><span><i class="h na"></i> not extended</span></p>
<div class="card">
', paste(card_rows, collapse = "\n"), '
</div>
<p><a href="claims.html">All ', fmt(n_claims), ' claims, with search &raquo;</a></p>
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
    '<td class="c"><a href="', paper_url(r$paper_id), '#', esc(r$claim_id), '">', short_cite(r$paper_id), '</a></td>',
    '<td class="c">', esc(r$anes_claim), '<span class="sub">', test_line(r), '</span></td>',
    '<td data-l="Type">', TEMPORALITY[[r$claim_temporality]], '<span class="sub">', esc(r$test_type), '</span></td>',
    '<td class="mono small" data-l="Paper waves">', esc(r$paper_waves), '</td>',
    '<td data-l="Holds">', stamp(r$key), '</td>',
    '<td data-l="By wave">', by_wave(r$year_claims, r$test_type), '</td></tr>')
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
<div class="scroll"><table class="list stack" id="claims">
<thead><tr><th>Paper</th><th>Claim</th><th>Type</th><th>Paper waves</th><th>Holds</th><th>By wave</th></tr></thead>
<tbody>
', paste(claim_rows, collapse = "\n"), '
</tbody></table></div>
<script>
var rows = Array.prototype.slice.call(document.querySelectorAll("#claims tbody tr"));
var cells = [];
rows.forEach(function (r) {
  Array.prototype.forEach.call(r.querySelectorAll("td.c"), function (c) { cells.push([r, c, c.innerHTML]); });
});
function mk(t, q) {
  var lt = t.toLowerCase(), out = "", i = 0, j;
  while ((j = lt.indexOf(q, i)) > -1) { out += t.slice(i, j) + "<mark>" + t.slice(j, j + q.length) + "</mark>"; i = j + q.length; }
  return out + t.slice(i);
}
function f() {
  var q = document.getElementById("q").value.toLowerCase().trim(),
      t = document.getElementById("t").value, h = document.getElementById("h").value, n = 0;
  rows.forEach(function (r) {
    var ok = (!q || r.textContent.toLowerCase().indexOf(q) > -1) &&
             (!t || r.getAttribute("data-t") == t) && (!h || r.getAttribute("data-h") == h);
    r.style.display = ok ? "" : "none"; if (ok) n++;
  });
  cells.forEach(function (x) {
    if (q.length < 2 || x[0].style.display == "none") { if (x[1].innerHTML != x[2]) x[1].innerHTML = x[2]; return; }
    x[1].innerHTML = x[2].split(/(<[^>]*>)/).map(function (p, k) { return k % 2 ? p : mk(p, q); }).join("");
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
    '<td class="mono small" data-l="Extendable">', yn(sc$conceptually_extendable), ' / ', yn(sc$technically_extendable), '</td>',
    '<td class=n data-l="Claims">', nrow(d), '</td><td class=n data-l="Holds">', cnt("yes"), '</td><td class=n data-l="p&lt;.10">', cnt("p10"),
    '</td><td class=n style="color:#b3261e" data-l="Does not hold">', cnt("no"), '</td></tr>')
}, "")

papers_body <- paste0('<p class="kicker">', n_screened, ' papers screened</p>
<h1 class="page">Papers</h1>
<p>Extendable: conceptually / technically.</p>
<div class="scroll"><table class="list stack">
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
