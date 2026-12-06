# ancestree 🌳

**Backward citation searching ("ancestry searching" / snowballing) for systematic, scoping and mapping reviews.**

Give *ancestree* a list of articles — DOIs, titles, author + title, or full
citations copied from a reference list — and it will:

1. **identify** each article in OpenAlex / Crossref (with a match score, so uncertain matches are flagged, never silently used);
2. **retrieve** every article's reference list (OpenAlex, supplemented by the publisher-deposited list in Crossref);
3. **de-duplicate** references across articles, count how many of your articles cite each one, and flag those already in your list;
4. **export** to **Excel** and **EndNote** (`.ris` and `.enw`).

It runs from R or as a point-and-click **web app**.

## Install

```r
# from a local copy
install.packages("path/to/ancestree", repos = NULL, type = "source")
# or, once on GitHub
remotes::install_github("<your-github-user>/ancestree")
```

## Use in R

```r
library(ancestree)
options(ancestree.mailto = "you@university.ac.uk")   # recommended: faster "polite" API access

res <- trace_references(c(
  "10.1136/bmj.n71",
  "Preferred reporting items for systematic reviews and meta-analyses: the PRISMA statement",
  "Higgins JP, Thompson SG. Quantifying heterogeneity in a meta-analysis. Stat Med 2002;21:1539-58."
))
res
#> Seed articles : 3 (3 identified, 0 to check, 0 not found)
#> References    : 136 unique ...

write_all(res, "my_review_backward_search")   # .xlsx + .ris + .enw
```

Input from a file (e.g. your included studies exported from EndNote as RIS,
or a CSV/Excel file with columns `doi`, `title`, `author`, `year`):

```r
res <- trace_references("included_studies.ris")
```

Main outputs:

| object | content |
|---|---|
| `res$references` | one row per unique reference: authors, year, title, journal, volume, issue, pages, DOI, PMID, `n_citing_seeds`, `citing_seeds`, `is_seed` |
| `res$seeds` | how each input was identified (`status`, `match_method`, `match_score`) and how many references were found |
| `res$links` | which seed article cites which reference |

## Web app

```r
ancestree::run_app()
```

### Let others use it in their browser

* **shinyapps.io / Posit Connect** – push the package to GitHub, install it from there, then
  `rsconnect::deployApp("deploy", appName = "ancestree")`.
* **Docker / own server** – `docker build -t ancestree .` then
  `docker run -p 3838:3838 -e ANCESTREE_MAILTO=team@example.org ancestree`.

## Importing into EndNote

*File › Import › File* → choose the `.ris` file with import option
**Reference Manager (RIS)**, or the `.enw` file with **EndNote Import**.
The number of citing seed articles is stored in *Notes*, the seed numbers in *Label*.

## Notes and limitations

* Data come from the open databases **OpenAlex** and **Crossref**; coverage is excellent for
  journal articles with DOIs but not perfect. Report the method in your review and spot-check
  a few reference lists by hand.
* An author name alone cannot identify an article — give at least a title or DOI.
* Matches below `min_score` (default 0.8) are reported as `check: low score` and their
  references are *not* retrieved; add the DOI and re-run.
* Optional free OpenAlex API key: `options(ancestree.api_key = "...")` or env var `OPENALEX_API_KEY`.
