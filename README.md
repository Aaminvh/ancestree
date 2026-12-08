# ancestree 🌳

**Backward and forward citation searching ("ancestry searching" / snowballing) for systematic, scoping and mapping reviews.**

Give *ancestree* a list of articles — DOIs, titles, author + title, or full
citations copied from a reference list — and it will:

1. **identify** each article in OpenAlex / Crossref (with a match score, so uncertain matches are flagged, never silently used);
2. **retrieve** every article's reference list from up to four open databases — **OpenAlex**, **Crossref** (publisher-deposited lists), **Europe PMC** and, as a fallback, **Semantic Scholar** — and merge them;
3. **check completeness**: each article's list is compared with the reference count reported by the databases, so you know which lists are complete and which need checking against the PDF;
4. **de-duplicate** references across articles and databases (DOI, PMID, then fuzzy title / citation-text matching), count how many of your articles cite each one, and flag those already in your list;
5. **export** to **Excel** and **EndNote** (`.ris` and `.enw`).

It runs from R or as a point-and-click **web app**.

## Install

```r
remotes::install_github("Aaminvh/ancestree")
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
#> Completeness  : 3 complete, 0 possibly incomplete, 0 without reference data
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
| `res$seeds` | how each input was identified (`status`, `match_method`, `match_score`), references found per database (`n_refs_openalex`, `n_refs_crossref`, ...), `expected_refs`, `n_references` and `coverage` |
| `res$links` | which seed article cites which reference, and from which database |

Options:

```r
trace_references(x,
  sources = c("openalex", "crossref", "europepmc", "semanticscholar"),  # default: all
  resolve_unstructured = TRUE)   # look up DOIs for citations given only as text (slower)
```

Check `res$seeds$coverage`: `complete`, `possibly incomplete (x of ~y)`, or
`no reference list in databases - add from PDF` (some publishers do not deposit
reference lists anywhere; add those few by hand).

By-article view: `references_by_article(res)` lists each article's references in the
order they are numbered in that article, with numbers missing from every database
flagged ("NOT IN ANY DATABASE - check the article's PDF"). The Excel file has this as
the sheet *By article (ref order)*.

### Forward citation search (articles citing yours)

```r
res <- snowball(x, direction = "both")          # references + citing articles
res <- trace_citations(x, max_per_article = 2000)  # citing articles only
res$citations                                   # one row per citing article
```

Citing articles come from OpenAlex and Europe PMC (add `"semanticscholar"` to
`forward_sources` for preprints). Google Scholar cannot be queried automatically,
but you can add its *Cited by* results: export them with the free program
[Publish or Perish](https://harzing.com/resources/publish-or-perish) as CSV or RIS,
start each file name with the article's number (e.g. `2 cited by.csv`) and pass
the files with `scholar = c("1 cited by.csv", "2 cited by.csv")`. They are merged
with the database results; records found only in Google Scholar have
`source == "Google Scholar"`.

## Web app

Use it online, no installation needed: **https://aminvahdati.shinyapps.io/ancestree/**

Or run it locally:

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

* Data come from open databases (OpenAlex, Crossref, Europe PMC, Semantic Scholar). Combining
  them recovers almost all references of journal articles with DOIs, but some publishers deposit
  no reference list at all — the `coverage` column tells you which articles to check by hand.
  Books, reports and web pages without a DOI are kept as the original citation text.
* An author name alone cannot identify an article — give at least a title or DOI.
* Matches below `min_score` (default 0.8) are reported as `check: low score` and their
  references are *not* retrieved; add the DOI and re-run.
* Optional free API keys: OpenAlex `options(ancestree.api_key = "...")` / env var `OPENALEX_API_KEY`;
  Semantic Scholar `options(ancestree.s2_key = "...")` / env var `S2_API_KEY` (faster fallback lookups).
