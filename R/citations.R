#' Find the articles that cite your articles (forward citation search)
#'
#' The forward counterpart of [trace_references()]: for every seed article it
#' retrieves the newer articles that cite it, merges them across seeds and
#' databases, and counts how many of your articles each one cites.
#'
#' Sources:
#' * `"openalex"` - citing works with full metadata (the main source);
#' * `"europepmc"` - citing articles in PubMed / PMC;
#' * `"semanticscholar"` - adds preprints and conference papers (slower
#'   without a free API key, see `options(ancestree.s2_key = "...")`).
#'
#' Highly cited articles can have thousands of citing articles; at most
#' `max_per_article` (newest first) are retrieved per article and the
#' `citing_coverage` column says when the list was cut.
#'
#' @inheritParams trace_references
#' @param sources Databases to use for citing articles.
#' @param max_per_article Maximum number of citing articles retrieved per
#'   seed article and database.
#' @param scholar Optional Google Scholar results: CSV / RIS files exported
#'   from Publish or Perish, or the output of [read_scholar()]. Start each file
#'   name with the article's number (e.g. `"2 cited by.csv"`).
#' @return An object of class `ancestree` with `citations` (one row per
#'   unique citing article), `citation_links` (which citing article cites
#'   which seed) and `seeds` (with `n_citing`, `citing_total`,
#'   `citing_coverage`).
#' @examples
#' \dontrun{
#' res <- trace_citations("10.1016/j.kint.2020.07.035")
#' res$citations
#' }
#' @export
trace_citations <- function(x, mailto = getOption("ancestree.mailto"),
                            api_key = default_api_key(),
                            sources = c("openalex", "europepmc"),
                            max_per_article = 2000, scholar = NULL, min_score = 0.8, drop_seeds = FALSE,
                            progress = if (interactive()) console_progress) {
  snowball(x, direction = "forward", mailto = mailto, api_key = api_key,
           forward_sources = sources, max_per_article = max_per_article, scholar = scholar,
           min_score = min_score, drop_seeds = drop_seeds, progress = progress)
}

#' Backward and/or forward citation search in one go
#'
#' Identifies the seed articles once, then retrieves their reference lists
#' (backward, see [trace_references()]) and/or the articles citing them
#' (forward, see [trace_citations()]).
#'
#' @inheritParams trace_references
#' @param direction `"backward"` (references), `"forward"` (citing
#'   articles) or `"both"`.
#' @param sources Databases for the backward search.
#' @param forward_sources Databases for the forward search.
#' @param max_per_article Maximum citing articles per seed and database.
#' @param scholar Optional Google Scholar results, see [trace_citations()].
#' @return An object of class `ancestree` with `references` / `links`
#'   (backward) and `citations` / `citation_links` (forward).
#' @export
snowball <- function(x, direction = c("both", "backward", "forward"),
                     mailto = getOption("ancestree.mailto"), api_key = default_api_key(),
                     sources = all_sources, forward_sources = c("openalex", "europepmc"),
                     max_per_article = 2000, scholar = NULL, resolve_unstructured = FALSE,
                     min_score = 0.8, drop_seeds = FALSE,
                     progress = if (interactive()) console_progress) {
  direction <- match.arg(direction)
  sub <- function(from, to) function(v, d) notify(progress, from + (to - from) * v, d)
  seeds <- prepare_seeds(x, mailto, api_key, min_score, sub(0, 0.15))
  if (direction == "backward")
    return(trace_references(seeds, mailto, api_key, sources, resolve_unstructured,
                            min_score, drop_seeds, sub(0.15, 1)))
  split_at <- if (direction == "both") 0.55 else 0.15
  res <- if (direction == "both")
    trace_references(seeds, mailto, api_key, sources, resolve_unstructured,
                     min_score, drop_seeds, sub(0.15, split_at))
  else structure(list(references = empty_refs_out(), links = empty_links_out(),
                      seeds = seeds[, setdiff(names(seeds), "work")]), class = "ancestree")
  if (is.character(scholar)) scholar <- read_scholar(scholar)
  fw <- forward_search(seeds, mailto, api_key, forward_sources, max_per_article,
                       sub(split_at, 1), scholar)
  if (drop_seeds) fw$citations <- fw$citations[!fw$citations$is_seed, , drop = FALSE]
  if (nrow(res$references)) {
    inref <- (!is.na(fw$citations$openalex_id) & fw$citations$openalex_id %in% res$references$openalex_id) |
             (!is.na(fw$citations$doi) & fw$citations$doi %in% res$references$doi)
    fw$citations$also_in_references <- inref
  }
  fwcols <- setdiff(names(fw$seed_cols), "seed_no")
  res$seeds[fwcols] <- fw$seed_cols[match(res$seeds$seed_no, fw$seed_cols$seed_no), fwcols]
  res$citations <- fw$citations
  res$citation_links <- fw$links
  notify(progress, 1, "Done")
  res
}

# ---- forward search ----------------------------------------------------------

forward_search <- function(seeds, mailto, api_key, sources, max_per_article, progress,
                           scholar = NULL) {
  sources <- match.arg(sources, c("openalex", "europepmc", "semanticscholar"), several.ok = TRUE)
  ok <- which(seeds$status == "matched")
  cits <- empty_refs()
  l_seed <- integer(); l_key <- character(); l_src <- character()
  totals <- matrix(NA_integer_, nrow(seeds), 4,
                   dimnames = list(NULL, c("openalex", "europepmc", "semanticscholar", "scholar")))
  n_steps <- max(1, length(ok) * length(sources)); step <- 0
  label <- c(openalex = "OpenAlex", europepmc = "Europe PMC", semanticscholar = "Semantic Scholar")

  for (i in ok) {
    sn <- seeds$seed_no[i]
    for (src in sources) {
      step <- step + 1
      notify(progress, 0.85 * (step - 1) / n_steps,
             sprintf("%s: articles citing article %d", label[[src]], sn))
      got <- tryCatch(ancestree_quota = rethrow,
        switch(src,
          openalex = oa_citing(seeds$openalex_id[i], max_per_article, mailto, api_key),
          europepmc = epmc_citing(seeds$matched_doi[i], seeds$matched_pmid[i], max_per_article, mailto),
          semanticscholar = s2_citing(seeds$matched_doi[i], seeds$matched_pmid[i], max_per_article, mailto)),
        error = function(e) NULL)
      if (is.null(got)) next
      totals[i, src] <- got$total
      recs <- got$recs
      if (!nrow(recs)) next
      if (src == "openalex") {
        new <- !recs$key %in% cits$key
        cits <- rbind(cits, recs[new, , drop = FALSE])
        keys <- recs$key
      } else {
        m <- merge_into(recs, cits, cits$key[cits$key %in% l_key[l_seed == sn]])
        cits <- m$pool
        keys <- m$keys
      }
      l_seed <- c(l_seed, rep(sn, length(keys))); l_key <- c(l_key, keys)
      l_src <- c(l_src, rep(label[[src]], length(keys)))
    }
  }
  # Google Scholar results exported from Publish or Perish
  if (!is.null(scholar) && nrow(scholar)) {
    notify(progress, 0.85, "Adding Google Scholar results")
    if (length(ok) == 1) scholar$seed_no[is.na(scholar$seed_no)] <- seeds$seed_no[ok]
    scholar$seed_no[!scholar$seed_no %in% seeds$seed_no[ok]] <- NA_integer_
    for (sn in unique(scholar$seed_no)) {
      g <- scholar[scholar$seed_no %in% sn, names(empty_refs()), drop = FALSE]
      sk <- if (is.na(sn)) cits$key else cits$key[cits$key %in% l_key[l_seed %in% sn]]
      m <- merge_into(g, cits, sk)
      cits <- m$pool
      if (!is.na(sn)) totals[match(sn, seeds$seed_no), "scholar"] <- nrow(g)
      l_seed <- c(l_seed, rep(sn, nrow(g))); l_key <- c(l_key, m$keys)
      l_src <- c(l_src, rep("Google Scholar", nrow(g)))
    }
  }
  links <- data.frame(seed_no = l_seed, key = l_key, source = l_src, stringsAsFactors = FALSE)

  # records from Europe PMC / Semantic Scholar: complete them from OpenAlex
  notify(progress, 0.88, "Completing details of citing articles")
  for (field in c("doi", "pmid")) {
    idx <- which(is.na(cits$openalex_id) & !is.na(cits[[field]]))
    if (!length(idx)) next
    en <- records_from_openalex(oa_works_batch(cits[[field]][idx], field, mailto, api_key))
    if (!nrow(en)) next
    for (g in idx) {
      h <- match(cits[[field]][g], en[[field]])
      if (is.na(h)) next
      old <- cits$key[g]; nw <- en$key[h]
      links$key[links$key == old] <- nw
      if (nw %in% cits$key) { cits$key[g] <- NA_character_; next }
      cits[g, ] <- en[h, ]
    }
    cits <- cits[!is.na(cits$key), , drop = FALSE]
  }
  links <- unique(links)
  cits <- cits[cits$key %in% links$key & !duplicated(cits$key), , drop = FALSE]

  # counts and flags
  notify(progress, 0.95, "Combining citing articles")
  cnt <- tapply(links$seed_no, links$key, function(v) length(unique(stats::na.omit(v))))
  who <- tapply(links$seed_no, links$key, function(v) {
    v <- sort(unique(stats::na.omit(v)))
    if (length(v)) paste(v, collapse = "; ") else "unknown (Google Scholar file without article number)"
  })
  srcs <- tapply(links$source, links$key, function(v) paste(unique(v), collapse = "; "))
  cits$n_cited_seeds <- as.integer(cnt[cits$key])
  cits$cited_seeds <- as.character(who[cits$key])
  cits$source <- as.character(srcs[cits$key])
  cits$is_seed <- (!is.na(cits$openalex_id) & cits$openalex_id %in% seeds$openalex_id) |
                  (!is.na(cits$doi) & cits$doi %in% stats::na.omit(c(seeds$matched_doi, seeds$doi)))
  cits <- cits[order(-cits$n_cited_seeds, -xtfrm(cits$year), cits$first_author, na.last = TRUE), , drop = FALSE]
  cits$cit_no <- seq_len(nrow(cits))
  links$cit_no <- cits$cit_no[match(links$key, cits$key)]
  links <- links[!is.na(links$cit_no), c("seed_no", "cit_no", "source"), drop = FALSE]
  links <- links[!(is.na(links$seed_no) & links$cit_no %in% links$cit_no[!is.na(links$seed_no)]), , drop = FALSE]
  links <- links[order(links$seed_no, links$cit_no), , drop = FALSE]

  per_seed <- unique(links[, c("seed_no", "cit_no")])
  found <- as.integer(table(factor(per_seed$seed_no, levels = seeds$seed_no)))
  total <- apply(totals, 1, function(v) if (all(is.na(v))) NA_integer_ else max(v, na.rm = TRUE))
  capped <- !is.na(totals[, "openalex"]) & totals[, "openalex"] > max_per_article
  matched <- seeds$status == "matched"
  cov <- ifelse(!matched, "not searched (article not identified)",
         ifelse(capped, sprintf("limited to the newest %d of %d - raise the limit to get all",
                                max_per_article, totals[, "openalex"]),
         ifelse(is.na(total) | total == 0, "no citing articles in the databases (yet)",
                "all citing articles retrieved")))
  seed_cols <- data.frame(seed_no = seeds$seed_no, n_citing = found, citing_total = total,
                          n_citing_openalex = totals[, "openalex"],
                          n_citing_europepmc = totals[, "europepmc"],
                          n_citing_semanticscholar = totals[, "semanticscholar"],
                          n_citing_scholar = totals[, "scholar"],
                          citing_coverage = cov, stringsAsFactors = FALSE)
  rownames(cits) <- rownames(links) <- NULL
  list(citations = cits[, cit_columns()], links = links, seed_cols = seed_cols)
}

# Merge records from a secondary database into the pool. Matching: DOI, PMID,
# then title (exact after normalising, else fuzzy) among `seed_keys` (works
# already found citing the same seed). Returns the updated pool and the key of
# each record.
merge_into <- function(recs, pool, seed_keys) {
  keys <- character(nrow(recs))
  nt_pool <- norm_text(pool$title)
  for (j in seq_len(nrow(recs))) {
    r <- recs[j, ]
    k <- NA_integer_
    if (!is.na(r$doi)) k <- match(r$doi, pool$doi)
    if (is.na(k) && !is.na(r$pmid)) k <- match(r$pmid, pool$pmid)
    if (is.na(k) && !is.na(r$title)) {
      cand <- which(pool$key %in% seed_keys & !is.na(pool$title) &
                    (is.na(pool$year) | is.na(r$year) | abs(pool$year - r$year) <= 1))
      if (length(cand)) {
        nt <- norm_text(r$title)
        e <- cand[nt_pool[cand] == nt]
        if (!length(e) && nchar(nt) >= 30)     # Google Scholar shortens long titles
          e <- cand[startsWith(nt_pool[cand], nt)]
        if (length(e)) k <- e[1] else {
          cand <- cand[abs(nchar(nt_pool[cand]) - nchar(nt)) <= 0.3 * nchar(nt)]
          if (length(cand)) {
            h <- match_ref(r, pool[cand, , drop = FALSE])
            if (!is.na(h)) k <- cand[h]
          }
        }
      }
    }
    if (is.na(k)) {
      r$key <- if (!is.na(r$doi)) paste0("doi:", r$doi) else if (!is.na(r$pmid))
        paste0("pmid:", r$pmid) else paste0("c", nrow(pool) + 1)
      pool <- rbind(pool, r); nt_pool <- c(nt_pool, norm_text(r$title))
      k <- nrow(pool)
    } else {
      pool[k, ] <- fill_missing(pool[k, ], r)
    }
    keys[j] <- pool$key[k]
    seed_keys <- c(seed_keys, pool$key[k])
  }
  list(pool = pool, keys = keys)
}

oa_select_cite <- paste(c("id", "doi", "display_name", "publication_year", "type",
                          "authorships", "primary_location", "biblio", "ids"), collapse = ",")

# Works citing OpenAlex work `id`, newest first, at most `max`.
oa_citing <- function(id, max, mailto, api_key) {
  if (is.na(id)) return(NULL)
  works <- list(); cursor <- "*"; total <- NA_integer_
  repeat {
    res <- oa_get("works", list(filter = paste0("cites:", short_oa_id(id)), `per-page` = 200,
                                sort = "publication_date:desc", cursor = cursor,
                                select = oa_select_cite), mailto, api_key)
    total <- as.integer(res$meta$count %||% NA)
    works <- c(works, res$results %||% list())
    cursor <- res$meta$next_cursor
    if (is.null(cursor) || !length(res$results) || length(works) >= max) break
  }
  list(recs = records_from_openalex(utils::head(works, max)), total = total)
}

epmc_citing <- function(doi, pmid, max, mailto) {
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
  out <- list(); page <- 1; total <- NA_integer_
  repeat {
    res <- api_request(sprintf("%s/%s/%s/citations", epmc_base, src, id),
                       list(format = "json", pageSize = 1000, page = page), mailto, rate = 5)
    if (is.null(res)) break
    total <- as.integer(res$hitCount %||% 0)
    got <- res$citationList$citation %||% list()
    out <- c(out, got)
    if (!length(got) || length(out) >= min(total, max)) break
    page <- page + 1
  }
  if (is.na(total)) return(NULL)
  recs <- records_from_europepmc(utils::head(out, max))
  list(recs = recs, total = total)
}

s2_citing <- function(doi, pmid, max, mailto) {
  id <- if (!is.na(doi)) paste0("DOI:", doi) else if (!is.na(pmid)) paste0("PMID:", pmid) else NA
  if (is.na(id)) return(NULL)
  key <- getOption("ancestree.s2_key", Sys.getenv("S2_API_KEY"))
  papers <- list(); offset <- 0
  repeat {
    res <- api_request(
      paste0("https://api.semanticscholar.org/graph/v1/paper/", id, "/citations"),
      list(fields = "title,year,authors,venue,externalIds", limit = 1000, offset = offset), mailto,
      rate = if (is_blank(key)) 0.9 else 5,
      headers = if (!is_blank(key)) list(`x-api-key` = key))
    if (is.null(res)) break
    got <- lapply(res$data %||% list(), function(d) d$citingPaper)
    papers <- c(papers, got)
    if (is.null(res$`next`) || !length(got) || length(papers) >= max) break
    offset <- res$`next`
  }
  papers <- papers[!vapply(papers, function(p) is.null(p) || is.null(p$title), logical(1))]
  recs <- records_from_s2(utils::head(papers, max))
  list(recs = recs, total = nrow(recs))
}

cit_columns <- function() {
  c("cit_no", "n_cited_seeds", "cited_seeds", "is_seed", "authors", "first_author",
    "year", "title", "journal", "volume", "issue", "pages", "doi", "pmid",
    "openalex_id", "type", "source")
}

empty_refs_out <- function() {
  r <- empty_refs()
  r$ref_no <- integer(); r$n_citing_seeds <- integer(); r$citing_seeds <- character()
  r$is_seed <- logical(); r$other_versions <- character()
  r[, ref_columns()]
}

empty_links_out <- function() {
  data.frame(seed_no = integer(), ref_no = integer(), source = character(),
             position = integer(), citation = character(), stringsAsFactors = FALSE)
}
