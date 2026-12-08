# Builds the durability site from the agent claim sheets.
# Base R only. Run from the repo folder (open durability.Rproj in RStudio, then source this file).
# The agents' free text (coder notes, durability notes, screening comments) and the codebook are not published.
# Writes: index.html, claims.html, papers.html, papers/<id>.html, data/claims.csv, data/screening.csv

# ---- settings ---------------------------------------------------------------

GITHUB  <- "C:/Users/kmunger/OneDrive - Istituto Universitario Europeo/Documents/GitHub"
if (Sys.getenv("DURABILITY_GITHUB") != "") GITHUB <- Sys.getenv("DURABILITY_GITHUB")
RESULTS <- file.path(GITHUB, "anes-durability-cleanroom_PRIVATE/results")
STUDY_LIST <- file.path(GITHUB, "anes-durability-cleanroom/01_study_list/study_list.csv")

# One folder per run, each with claims.csv and screening.csv. Add the p2rest folder once it is collected.
RUNS <- c("scoring_p1all", "A0min_p2b1", "A0min_p2b2")

TITLE   <- "Durability of ANES findings"
AUTHORS <- "Kevin Munger, Mathieu Dubied, Marcos Echevarria, Fabian Pawelczyk, Sebasti&aacute;n Ram&iacute;rez Ruiz"
PDF          <- "paper/durability.pdf"  # put the working paper here; the front page links to it once it exists
PREPRINT_URL <- ""   # preprint DOI or URL, if posted; shown next to the PDF link
REPO_URL <- "https://github.com/kmunger/durability"

# Figures on the front page: file in figures/, paper id it belongs to (or ""), caption (descriptive only)
FIGURES <- list()   # empty = no figures section. To bring them back, replace with the list below.
FIGURES_OFF <- list(
  list(file = "durability_by_horizon.png", paper = "",
       caption = "Per-wave codes by years between the paper's last ANES wave and the extension wave. Single-year, temporal and temporal-stability claims. Under each bar: codes / papers."),
  list(file = "fowler_nonvoter_gap.png", paper = "Fowler_2015",
       caption = "Fowler (2015). Democratic share among non-voters minus voters, by ANES wave, unweighted, with 95% intervals. Grey: waves in the paper. Blue: extension waves."),
  list(file = "larsen_valence_asymmetry.png", paper = "Larsen_2021",
       caption = "Larsen (2021). Valence asymmetry in economic voting (worse minus better), by ANES wave, with 95% intervals. Grey: waves in the paper. Blue: extension waves.")
)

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

# code -> label. Formal: 2 holds, 1 holds at p < .10, 0 does not. Descriptive: 1 holds, 0 does not.
code_key <- function(code, test_type) {
  ifelse(is.na(code), "na",
  ifelse(code == 0, "no",
  ifelse(code == 2 | test_type == "descriptive", "yes", "p10")))
}
LABEL <- c(yes = "holds", p10 = "p&lt;.10 only", no = "does not hold", na = "not extended")

by_wave <- function(yc, test_type) {
  if (is.na(yc) || yc == "") return("")
  parts <- trimws(strsplit(yc, ";", fixed = TRUE)[[1]])
  out <- vapply(parts, function(p) {
    kv <- trimws(strsplit(p, ":", fixed = TRUE)[[1]])
    if (length(kv) != 2) return(esc(p))
    k <- code_key(suppressWarnings(as.numeric(kv[2])), test_type)
    paste0(esc(kv[1]), "&nbsp;", sub("does not hold", "no", sub("holds", "yes", LABEL[[k]])))
  }, "")
  paste(out, collapse = "<br>")
}

short_cite <- function(id) {
  s <- studies[studies$id == id, ]
  if (nrow(s) == 0) return(esc(id))
  sur <- trimws(sub(",.*", "", strsplit(s$authors, ";", fixed = TRUE)[[1]]))
  who <- if (length(sur) == 1) sur else if (length(sur) == 2) paste(sur, collapse = " and ") else paste(sur[1], "et al.")
  paste0(esc(who), " (", s$year, ")")
}

# Disambiguate same-author-same-year papers: Enders et al. (2020a), (2020b)
CITE <- vapply(screening$paper_id, short_cite, "")
dup <- CITE[duplicated(CITE) | duplicated(CITE, fromLast = TRUE)]
for (cc in unique(dup)) {
  ix <- which(CITE == cc)
  CITE[ix] <- paste0(sub("\\)$", "", cc), letters[seq_along(ix)], ")")
}
short_cite <- function(id) CITE[[id]]

TEMPORALITY <- c(pooled = "pooled", single_year = "single year", temporal = "temporal",
                 temporal_stability = "temporal stability")
yn <- function(x) ifelse(is.na(x), "&ndash;", ifelse(x == 1, "yes", "no"))

claims$key <- code_key(claims$holds_headline, claims$test_type)

# ---- page template ----------------------------------------------------------

CSS <- '
  body { background: #fff; color: #000; font-family: "Times New Roman", Times, serif;
         font-size: 18px; line-height: 1.4; max-width: 760px; margin: 0 auto; padding: 24px 16px 48px; }
  body.wide { max-width: 1200px; }
  a:link { color: #0000ee; } a:visited { color: #551a8b; }
  h1 { font-size: 28px; margin-bottom: 4px; }
  h2 { font-size: 20px; margin-top: 32px; }
  h3 { font-size: 18px; margin-top: 28px; margin-bottom: 4px; }
  hr { border: 0; border-top: 1px solid #000; }
  table { border-collapse: collapse; width: 100%; }
  th, td { border: 1px solid #000; padding: 4px 8px; text-align: left; vertical-align: top; }
  th { background: #c0c0c0; }
  td.n, th.n { text-align: right; }
  table.list { font-size: 15px; line-height: 1.3; }
  table.kv th { width: 11em; background: #e6e6e6; font-weight: normal; }
  .scroll { overflow-x: auto; }
  img { max-width: 100%; height: auto; }
  .small { font-size: 14px; }
  .sub { font-size: 13px; color: #444; }
  details { margin-top: 6px; font-size: 15px; }
  summary { cursor: pointer; }
  input, select { font-family: inherit; font-size: 16px; }
  @media (max-width: 600px) { th, td { padding: 3px 4px; font-size: 14px; } }
'

NAV <- function(root) paste0('<p>[ <a href="', root, 'index.html">home</a> | <a href="', root,
  'claims.html">claims</a> | <a href="', root, 'papers.html">papers</a> | <a href="', root,
  'index.html#data">data</a>',
  if (file.exists(PDF)) paste0(' | <a href="', root, PDF, '">paper</a>') else '', ' ]</p>')

page <- function(path, title, body, root = "", wide = FALSE) {
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  html <- paste0('<!DOCTYPE html>\n<html lang="en">\n<head>\n<meta charset="utf-8">\n',
    '<meta name="viewport" content="width=device-width, initial-scale=1">\n',
    '<title>', title, '</title>\n<style>', CSS, '</style>\n</head>\n<body', if (wide) ' class="wide"', '>\n',
    body, '\n<hr>\n<p class="small">Built ', format(Sys.Date(), "%d %B %Y"),
    '. <a href="', REPO_URL, '">Source</a>.</p>\n</body>\n</html>\n')
  writeLines(html, path, useBytes = TRUE)
}

# ---- summary numbers --------------------------------------------------------

n_screened <- nrow(screening)
n_concept  <- sum(screening$conceptually_extendable == 1, na.rm = TRUE)
n_tech     <- sum(screening$technically_extendable == 1, na.rm = TRUE)
n_papers_c <- length(unique(claims$paper_id))
n_claims   <- nrow(claims)
n_ext      <- sum(claims$key != "na")

result_row <- function(lab, d) {
  e <- sum(d$key != "na")
  paste0("<tr><td>", lab, "</td><td class=n>", fmt(nrow(d)), "</td><td class=n>", fmt(e), "</td>",
         paste0("<td class=n>", vapply(c("yes", "p10", "no"), function(k) {
           m <- sum(d$key == k); paste0(fmt(m), " (", pct(m, e), ")") }, ""), "</td>", collapse = ""),
         "</tr>")
}
results_tbl <- paste0('<table>\n<tr><th>Claim type</th><th class=n>Claims</th><th class=n>Extended</th>',
  '<th class=n>Holds</th><th class=n>p&lt;.10 only</th><th class=n>Does not hold</th></tr>\n',
  paste(vapply(names(TEMPORALITY), function(t) result_row(TEMPORALITY[[t]],
    claims[claims$claim_temporality %in% t, ]), ""), collapse = "\n"),
  "\n", sub("<td>All</td>", "<td><b>All</b></td>", result_row("All", claims)), "\n</table>")

# ---- index.html -------------------------------------------------------------

wp <- if (!file.exists(PDF)) "<p>Working paper: forthcoming.</p>" else paste0(
  '<p style="font-size: 22px;"><b><a href="', PDF, '">Working paper (PDF)</a></b></p>\n<p class="small">',
  'Version of ', format(file.mtime(PDF), "%d %B %Y"), '.',
  if (PREPRINT_URL != "") paste0(' Also at <a href="', PREPRINT_URL, '">', esc(PREPRINT_URL), '</a>.') else '', '</p>')

fig_html <- paste(vapply(FIGURES, function(f) {
  link <- if (f$paper == "") "" else paste0(' <a href="papers/', f$paper, '.html">Claims</a>.')
  paste0('<p><a href="figures/', f$file, '"><img src="figures/', f$file, '" alt="', esc(f$caption),
         '"></a><br><span class="small">', esc(f$caption), link, '</span></p>')
}, ""), collapse = "\n")

index <- paste0('<h1>', TITLE, '</h1>\n<p>', AUTHORS, '</p>\n', wp, '\n<hr>\n', NAV(""), '
<p>Findings published with American National Election Studies data, re-tested on ANES waves released after publication.
The model, variable coding, weights and standard errors follow the original authors. Only the data are new.</p>
<p>Each paper is screened for whether its ANES claims can be extended. Each extendable claim is then re-estimated and coded
for whether it still holds. Extraction, extension and coding were done by an LLM agent pipeline (Claude) following a
codebook. The team hand-coded a subset of papers to validate it; agreement is reported in the working paper.</p>

<h2 id="counts">Counts</h2>
<table>
<tr><td>Papers screened</td><td class=n>', fmt(n_screened), '</td></tr>
<tr><td>Conceptually extendable</td><td class=n>', fmt(n_concept), '</td></tr>
<tr><td>Technically extendable</td><td class=n>', fmt(n_tech), '</td></tr>
<tr><td>Papers with claims</td><td class=n>', fmt(n_papers_c), '</td></tr>
<tr><td>Claims</td><td class=n>', fmt(n_claims), '</td></tr>
<tr><td>Claims extended</td><td class=n>', fmt(n_ext), '</td></tr>
</table>

<h2 id="results">Results by claim type</h2>
', results_tbl, '
<p class="small">Percentages are of extended claims. Claims not extended: an item was dropped or changed in later waves, or the claim was not technically extendable.</p>

<h2 id="codes">Codes</h2>
<table>
<tr><th>Test</th><th>Code</th><th>Meaning</th></tr>
<tr><td>formal</td><td>2</td><td>holds: same sign as claimed, p &lt; .05</td></tr>
<tr><td>formal</td><td>1</td><td>holds at p &lt; .10 only</td></tr>
<tr><td>formal</td><td>0</td><td>does not hold: p &ge; .10, or significant in the opposite direction</td></tr>
<tr><td>descriptive</td><td>1</td><td>holds: the pattern described is in the extended data</td></tr>
<tr><td>descriptive</td><td>0</td><td>does not hold</td></tr>
</table>
<p>Null claims are coded in reverse. What the extension is compared to depends on the claim type:</p>
<ul>
<li><b>pooled</b>: the claim on the new pool (paper waves plus extension waves)</li>
<li><b>single year</b>: the claim on the most recent extension wave</li>
<li><b>temporal</b>: whether the claimed trend continues through the extended series; by wave, the change from the preceding wave</li>
<li><b>temporal stability</b>: the claim on each extension wave alone; holds if it holds in at least half of them</li>
</ul>

', if (length(FIGURES)) paste0('<h2 id="figures">Figures</h2>\n', fig_html) else '', '

<h2 id="data">Data</h2>
<ul>
<li><a href="data/claims.csv">claims.csv</a>: one row per claim, all coded fields (', fmt(n_claims), ' rows)</li>
<li><a href="data/screening.csv">screening.csv</a>: one row per screened paper</li>
</ul>
<p>Codes are added as new ANES waves are released.</p>
')
page("index.html", TITLE, index)

# ---- claims.html ------------------------------------------------------------

# Short line under each claim on the claims page: where in the paper, and the test (truncated)
test_line <- function(r) {
  t <- if (is.na(r$test)) "" else r$test
  if (nchar(t) > 140) t <- paste0(substr(t, 1, 137), "...")
  paste(esc(c(r$figure_table, t)[c(!is.na(r$figure_table), t != "")]), collapse = ": ")
}

claim_rows <- vapply(seq_len(nrow(claims)), function(i) {
  r <- claims[i, ]
  paste0('<tr data-t="', r$claim_temporality, '" data-h="', r$key, '">',
    '<td><a href="papers/', r$paper_id, '.html#', esc(r$claim_id), '">', short_cite(r$paper_id), '</a></td>',
    '<td>', esc(r$anes_claim), '<br><span class="sub">', test_line(r), '</span></td>',
    '<td>', TEMPORALITY[[r$claim_temporality]], '<br>', esc(r$test_type), '</td>',
    '<td>', esc(r$paper_waves), '</td>',
    '<td>', LABEL[[r$key]], '</td>',
    '<td>', by_wave(r$year_claims, r$test_type), '</td></tr>')
}, "")

claims_body <- paste0('<h1>Claims</h1>\n', NAV(""), '
<p>', fmt(n_claims), ' claims from ', n_papers_c, ' papers. "Holds" is the headline code; "by wave" codes each extension wave.
See <a href="index.html#codes">codes</a>.</p>
<p>
<input id="q" type="search" placeholder="search" size="24" oninput="f()">
<select id="t" onchange="f()"><option value="">all claim types</option>',
  paste0('<option value="', names(TEMPORALITY), '">', TEMPORALITY, '</option>', collapse = ""), '</select>
<select id="h" onchange="f()"><option value="">all results</option>',
  paste0('<option value="', names(LABEL), '">', LABEL, '</option>', collapse = ""), '</select>
<span id="n">', fmt(n_claims), '</span> shown
</p>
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
page("claims.html", paste("Claims |", TITLE), claims_body, wide = TRUE)

# ---- papers.html and papers/<id>.html ---------------------------------------

paper_rows <- vapply(screening$paper_id, function(id) {
  s  <- studies[studies$id == id, ]
  sc <- screening[screening$paper_id == id, ]
  d  <- claims[claims$paper_id == id, ]
  cnt <- function(k) sum(d$key == k)
  paste0('<tr><td><a href="papers/', id, '.html">', short_cite(id), '</a></td>',
    '<td>', esc(s$title), '</td><td>', esc(s$journal), '</td>',
    '<td>', yn(sc$conceptually_extendable), ' / ', yn(sc$technically_extendable), '</td>',
    '<td class=n>', nrow(d), '</td><td class=n>', cnt("yes"), '</td><td class=n>', cnt("p10"),
    '</td><td class=n>', cnt("no"), '</td></tr>')
}, "")

papers_body <- paste0('<h1>Papers</h1>\n', NAV(""), '
<p>', n_screened, ' papers screened. Extendable: conceptually / technically.</p>
<div class="scroll"><table class="list">
<tr><th>Paper</th><th>Title</th><th>Journal</th><th>Extendable</th><th class=n>Claims</th>
<th class=n>Holds</th><th class=n>p&lt;.10</th><th class=n>Does not hold</th></tr>
', paste(paper_rows, collapse = "\n"), '
</table></div>')
page("papers.html", paste("Papers |", TITLE), papers_body, wide = TRUE)

kv <- function(label, value) if (is.na(value) || value == "") "" else
  paste0("<tr><th>", label, "</th><td>", value, "</td></tr>\n")

for (id in screening$paper_id) {
  s  <- studies[studies$id == id, ]
  sc <- screening[screening$paper_id == id, ]
  d  <- claims[claims$paper_id == id, ]
  doi <- if (nrow(s) && !is.na(s$doi)) paste0('<a href="https://doi.org/', esc(s$doi), '">doi:', esc(s$doi), '</a>') else ""

  claim_html <- if (nrow(d) == 0) "<p>No claims coded.</p>" else paste(vapply(seq_len(nrow(d)), function(i) {
    r <- d[i, ]
    paste0('<h3 id="', esc(r$claim_id), '">', esc(r$claim_id), '</h3>\n<p>', esc(r$anes_claim), '</p>\n<table class="kv">\n',
      kv("Holds", paste0("<b>", LABEL[[r$key]], "</b>")),
      kv("By wave", by_wave(r$year_claims, r$test_type)),
      kv("Claim type", TEMPORALITY[[r$claim_temporality]]),
      kv("Test", paste0(esc(r$test_type), if (!is.na(r$test)) paste0(": ", esc(r$test)) else "")),
      kv("Source", paste(c(esc(r$figure_table), esc(r$claim_location)), collapse = "; ")),
      kv("Paper waves", esc(r$paper_waves)),
      kv("Extension waves", esc(r$extension_waves)),
      kv("Coder confidence", esc(r$coder_confidence)),
      '</table>')
  }, ""), collapse = "\n")

  body <- paste0('<p>[ <a href="../papers.html">all papers</a> ]</p>\n',
    '<h1>', short_cite(id), '</h1>\n',
    '<p>', esc(s$authors), '. ', esc(s$year), '. &ldquo;', esc(s$title), '.&rdquo; <i>', esc(s$journal), '</i>. ', doi, '</p>\n',
    NAV("../"),
    '<h2>Screening</h2>\n<table class="kv">\n',
    kv("Conceptually extendable", yn(sc$conceptually_extendable)),
    kv("Technically extendable", yn(sc$technically_extendable)),
    '</table>\n',
    '<h2>Claims (', nrow(d), ')</h2>\n', claim_html)
  page(file.path("papers", paste0(id, ".html")), paste(short_cite(id), "|", TITLE), body, root = "../")
}

# ---- data -------------------------------------------------------------------

dir.create("data", showWarnings = FALSE)
write.csv(claims[, setdiff(names(claims), c("key", "notes", "durability_quality"))], "data/claims.csv", row.names = FALSE, na = "")
write.csv(screening[, setdiff(names(screening), "comment")], "data/screening.csv", row.names = FALSE, na = "")

cat("Built", n_screened, "paper pages,", n_claims, "claims.\n")
