# durability

Static site for the durability paper: every ANES claim, its extension, and whether it still holds.
Served at https://durability.kevinmunger.com by GitHub Pages.

Plain HTML, no framework. `build/build.R` (base R, no packages) writes every page from the agent claim sheets
in `anes-durability-cleanroom_PRIVATE/results/`.

## Rebuild

1. Open `durability.Rproj` in RStudio.
2. If there is a new run (e.g. p2rest), add its results folder name to `RUNS` at the top of `build/build.R`.
   The folder needs `claims.csv` and `screening.csv`.
3. `source("build/build.R")`
4. Commit and push. The site updates in a minute or two.

The working paper goes at `paper/durability.pdf` (export from Overleaf, overwrite, rebuild). The front page links to it
once the file exists. If it is also on a preprint server, put the link in `PREPRINT_URL`.

Download counter: set `GOATCOUNTER` in `build/build.R` to the GoatCounter site code and rebuild. Every page then sends a page view,
and clicks on the working-paper links count as the event `durability-pdf`. Direct links to the PDF from elsewhere are not counted.

Not published: the codebook, the data files and the agents' free text. The build writes local copies of the data to `local/` (gitignored).
If the `pdftools` and `png` packages are installed, the build turns the PDF's first page into `paper/frontpage.png` for the front page; otherwise the front page shows a placeholder.

## One-time setup

1. On GitHub, create a public repo `kmunger/durability` (no README). Push this folder to it.
2. Repo Settings > Pages: Source "Deploy from a branch", branch `main`, folder `/ (root)`.
   Custom domain: `durability.kevinmunger.com` (the `CNAME` file sets this too).
3. At the DNS provider for kevinmunger.com, add a record:
   type `CNAME`, name `durability`, value `kmunger.github.io`.
4. Once the certificate is issued (up to an hour), tick "Enforce HTTPS" in Settings > Pages.
