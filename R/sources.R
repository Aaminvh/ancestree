# Reference-list sources besides OpenAlex. Each fetcher takes one resolved
# seed (a list with doi, pmid) and returns list(recs = <ref records>,
# expected = <reference count reported by the source>) or NULL.

all_sources <- c("openalex", "crossref", "europepmc", "semanticscholar")

source_label <- c(openalex = "OpenAlex", crossref = "Crossref",
                  europepmc = "Europe PMC", semanticscholar = "Semantic Scholar")

fetch_source <- function(src, doi, pmid, mailto) {
  switch(src,
         crossref = src_crossref(doi, mailto),
         europepmc = src_europepmc(doi, pmid, mailto),
         semanticscholar = src_semanticscholar(doi, pmid, mailto),
         NULL)
}

# ---- Crossref ---------------------------------------------------------------

src_crossref <- function(doi, mailto) {
  if (is.na(doi)) return(NULL)
  cr <- cr_work(doi, mailto)
  if (is.null(cr)) return(NULL)
  refs <- cr$reference %||% list()
  n <- as.integer(cr$`reference-count` %||% NA)
  gap <- key_gaps(vapply(refs, function(r) as_chr1(r$key), character(1)))
  recs <- records_from_crossref(refs)
  # position in the article: the publisher's number if the keys are numbered,
  # otherwise the order of the deposited list
  num <- if (!is.na(gap$max)) key_numbers(vapply(refs, function(r) as_chr1(r$key), character(1)))
         else seq_along(refs)
  list(recs = recs, pos = num[attr(recs, "pos")],
       expected = if (all(is.na(c(n, gap$max)))) NA_integer_ else max(n, gap$max, na.rm = TRUE),
       missing = gap$missing)
}

key_numbers <- function(keys) {
  m <- regmatches(keys, regexec("(?i)(?:^|[^a-z])(?:bib|ref|cr|cit|r|b|c)0*([0-9]+)$", keys, perl = TRUE))
  num <- suppressWarnings(as.integer(vapply(m, function(x) if (length(x) == 2) x[2] else NA_character_, "")))
  if (!anyNA(num) && length(num) && min(num) == 0) num <- num + 1L
  num
}

# Publishers usually number their reference keys ("..._bib12", "CR12",
# "CIT0012"). Gaps in that numbering show references that were left out of
# the deposited list. Returns the highest number and the missing numbers.
key_gaps <- function(keys) {
  none <- list(max = NA_integer_, missing = integer())
  keys <- keys[!is.na(keys)]
  if (length(keys) < 3) return(none)
  num <- key_numbers(keys)
  if (anyNA(num) || anyDuplicated(num)) return(none)
  miss <- setdiff(seq_len(max(num)), num)
  # only trust plausible numbering (a few gaps, not a different scheme)
  if (length(miss) > max(3, 0.2 * length(num))) return(none)
  list(max = max(num), missing = miss)
}

# ---- Europe PMC -------------------------------------------------------------

epmc_base <- "https://www.ebi.ac.uk/europepmc/webservices/rest"

src_europepmc <- function(doi, pmid, mailto) {
  src <- NA; id <- NA
  if (!is.na(pmid)) { src <- "MED"; id <- pmid }
  else if (!is.na(doi)) {
    hit <- api_request(paste0(epmc_base, "/search"),
                       list(query = paste0('DOI:"', doi, '"'), format = "json",
                            resultType = "lite"), mailto, rate = 5)
    h <- hit$resultList$result
    if (length(h)) { src <- as_chr1(h[[1]]$source); id <- as_chr1(h[[1]]$id) }
  }
  if (is.na(id)) return(NULL)
  recs <- list(); page <- 1; total <- NA
  repeat {
    res <- api_request(sprintf("%s/%s/%s/references", epmc_base, src, id),
                       list(format = "json", pageSize = 1000, page = page), mailto, rate = 5)
    if (is.null(res)) break
    total <- as.integer(res$hitCount %||% 0)
    recs <- c(recs, res$referenceList$reference %||% list())
    if (length(recs) >= total || page >= 5) break
    page <- page + 1
  }
  if (is.na(total)) return(NULL)
  out <- records_from_europepmc(recs)
  list(recs = out, pos = attr(out, "pos"), expected = total)
}

records_from_europepmc <- function(refs) {
  rows <- lapply(refs, function(r) {
    title <- as_chr1(r$title)
    doi <- normalise_doi(as_chr1(r$doi))
    pmid <- if (identical(as_chr1(r$source), "MED")) as_chr1(r$id) else NA_character_
    if (is.na(title) && is.na(doi) && is.na(pmid)) return(NULL)
    au <- epmc_authors(as_chr1(r$authorString))
    jr <- as_chr1(r$journalAbbreviation)
    data.frame(key = NA_character_, openalex_id = NA_character_, doi = doi, pmid = pmid,
               title = sub("\\.$", "", title), authors = collapse_authors(au),
               first_author = as_chr1(au),
               year = suppressWarnings(as.integer(as_chr1(r$pubYear))), journal = jr,
               volume = as_chr1(r$volume), issue = as_chr1(r$issue),
               pages = as_chr1(r$pageInfo),
               type = if (!is.na(jr)) "article" else NA_character_,
               unstructured = NA_character_, source = "Europe PMC",
               stringsAsFactors = FALSE)
  })
  keep <- !vapply(rows, is.null, logical(1))
  out <- if (!any(keep)) empty_refs() else do.call(rbind, rows[keep])
  attr(out, "pos") <- seq_along(refs)[keep]
  out
}

# "Smith J, Doe AB, Lee C." -> c("Smith, J", "Doe, AB", "Lee, C")
epmc_authors <- function(s) {
  if (is.na(s)) return(character())
  a <- trimws(strsplit(sub("\\.$", "", s), ",\\s*")[[1]])
  a <- a[nzchar(a) & !grepl("^et al", a)]
  sub("^(.*)\\s+([A-Z]{1,4})$", "\\1, \\2", a)
}

# ---- Semantic Scholar -------------------------------------------------------

src_semanticscholar <- function(doi, pmid, mailto) {
  id <- if (!is.na(doi)) paste0("DOI:", doi) else if (!is.na(pmid)) paste0("PMID:", pmid) else NA
  if (is.na(id)) return(NULL)
  key <- getOption("ancestree.s2_key", Sys.getenv("S2_API_KEY"))
  res <- api_request(
    paste0("https://api.semanticscholar.org/graph/v1/paper/", id, "/references"),
    list(fields = "title,year,authors,venue,externalIds", limit = 1000), mailto,
    rate = if (is_blank(key)) 0.9 else 5,
    headers = if (!is_blank(key)) list(`x-api-key` = key))
  if (is.null(res)) return(NULL)
  papers <- lapply(res$data %||% list(), function(d) d$citedPaper)
  papers <- papers[!vapply(papers, function(p) is.null(p) || is.null(p$title), logical(1))]
  list(recs = records_from_s2(papers), expected = NA_integer_)
}

records_from_s2 <- function(papers) {
  if (!length(papers)) return(empty_refs())
  do.call(rbind, lapply(papers, function(p) {
    au <- vapply(p$authors %||% list(), function(a) as_chr1(a$name), character(1))
    au <- display_to_last_first(au[!is.na(au)])
    data.frame(key = NA_character_, openalex_id = NA_character_,
               doi = normalise_doi(as_chr1(p$externalIds$DOI)),
               pmid = as_chr1(p$externalIds$PubMed), title = as_chr1(p$title),
               authors = collapse_authors(au), first_author = as_chr1(au),
               year = suppressWarnings(as.integer(as_chr1(p$year))),
               journal = as_chr1(p$venue), volume = NA_character_, issue = NA_character_,
               pages = NA_character_, type = NA_character_, unstructured = NA_character_,
               source = "Semantic Scholar", stringsAsFactors = FALSE)
  }))
}

# ---- Matching a reference against a pool of references ----------------------

# Index of the record in `pool` that is the same work as `rec`, or NA.
match_ref <- function(rec, pool, title_min = 0.9, cover_min = 0.85) {
  if (!nrow(pool)) return(NA_integer_)
  if (!is.na(rec$doi)) { k <- match(rec$doi, pool$doi); if (!is.na(k)) return(k) }
  if (!is.na(rec$pmid)) { k <- match(rec$pmid, pool$pmid); if (!is.na(k)) return(k) }
  year_ok <- is.na(rec$year) | is.na(pool$year) | abs(pool$year - rec$year) <= 1
  year_near <- is.na(rec$year) | is.na(pool$year) | abs(pool$year - rec$year) <= 3
  has_t <- !is.na(pool$title) & year_ok
  if (!is.na(rec$title)) {
    rt <- norm_text(rec$title)
    any_t <- !is.na(pool$title) & year_near
    if (any(any_t) && nzchar(rt)) {
      pt <- norm_text(pool$title[any_t])
      sim <- 1 - as.vector(utils::adist(rt, pt)) / pmax(nchar(rt), nchar(pt), 1)
      # year within 1 and similar title, or near-identical title (year typos)
      sim[!year_ok[any_t] & sim < 0.97] <- 0
      # one title is the other plus a subtitle ("Title" vs "Title: subtitle")
      short <- ifelse(nchar(pt) < nchar(rt), pt, rt)
      long <- ifelse(nchar(pt) < nchar(rt), rt, pt)
      sub_ok <- year_ok[any_t] & lengths(strsplit(short, " ")) >= 5 &
        startsWith(long, paste0(short, " "))
      sim[sub_ok] <- pmax(sim[sub_ok], 0.95)
      k <- which.max(sim)
      if (sim[k] >= title_min) return(which(any_t)[k])
    }
    has_u <- is.na(pool$title) & !is.na(pool$unstructured)
    if (any(has_u)) {
      cov <- coverage_many_citations(rec$title, pool$unstructured[has_u])
      k <- which.max(cov)
      if (cov[k] >= cover_min) return(which(has_u)[k])
    }
  } else if (!is.na(rec$unstructured)) {
    if (any(has_t)) {
      cov <- coverage_many_titles(rec$unstructured, pool$title[has_t])
      k <- which.max(cov)
      if (cov[k] >= cover_min) return(which(has_t)[k])
    }
    has_u <- !is.na(pool$unstructured)
    if (any(has_u)) {
      ru <- norm_text(rec$unstructured); pu <- norm_text(pool$unstructured[has_u])
      sim <- 1 - as.vector(utils::adist(ru, pu)) / pmax(nchar(ru), nchar(pu), 1)
      k <- which.max(sim)
      if (sim[k] >= title_min) return(which(has_u)[k])
    }
  }
  NA_integer_
}

# Vectorised versions of title_coverage(): normalise each text only once
title_words <- function(x) {
  lapply(strsplit(norm_text(x), " ", fixed = TRUE), function(w) w[nchar(w) > 2])
}
coverage_many_titles <- function(citation, titles) {
  cw <- strsplit(norm_text(citation), " ", fixed = TRUE)[[1]]
  vapply(title_words(titles), function(w) if (length(w) < 3) 0 else mean(w %in% cw), numeric(1))
}
coverage_many_citations <- function(title, citations) {
  tw <- title_words(title)[[1]]
  if (length(tw) < 3) return(rep(0, length(citations)))
  vapply(strsplit(norm_text(citations), " ", fixed = TRUE), function(cw) mean(tw %in% cw), numeric(1))
}

# Look up references that have neither DOI nor OpenAlex record in Crossref
# (bibliographic search) and return the DOIs that match confidently.
resolve_unstructured_dois <- function(recs, mailto, progress = NULL) {
  out <- rep(NA_character_, nrow(recs))
  for (i in seq_len(nrow(recs))) {
    notify(progress, (i - 1) / nrow(recs),
           sprintf("Looking up citations without DOI (%d of %d)", i, nrow(recs)))
    r <- recs[i, ]
    q <- if (!is.na(r$unstructured)) r$unstructured else
      paste(stats::na.omit(c(r$first_author, r$title, r$journal, r$year)), collapse = " ")
    items <- tryCatch(ancestree_quota = rethrow, cr_bibliographic(q, n = 3, mailto = mailto), error = function(e) list())
    for (it in items) {
      t <- as_chr1(it$title)
      ok <- if (!is.na(r$title)) title_similarity(r$title, t) >= 0.9 else
        title_coverage(r$unstructured, t) >= 0.9
      if (ok) { out[i] <- normalise_doi(as_chr1(it$DOI)); break }
    }
  }
  out
}
