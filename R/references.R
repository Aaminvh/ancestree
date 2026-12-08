#' Retrieve and combine the reference lists of a set of articles
#'
#' This is the main function. It identifies every seed article
#' ([resolve_seeds()]), downloads its reference list from several open
#' databases, merges the lists (matching by DOI, PubMed ID, and fuzzy title /
#' citation text), removes duplicates across seeds, and counts how many seeds
#' cite each reference. For every seed it also reports how complete the
#' retrieved list is compared with the reference count the databases report.
#'
#' Sources:
#' * `"openalex"` - linked references with full metadata;
#' * `"crossref"` - the publisher-deposited list; usually the most complete,
#'   including books, reports and other items without a DOI (kept as the
#'   original citation text);
#' * `"europepmc"` - reference lists of PubMed / PMC articles;
#' * `"semanticscholar"` - used only for articles the other databases leave
#'   incomplete; fills gaps for some publishers (slower without a
#'   free API key, see `options(ancestree.s2_key = "...")`).
#'
#' @param x Seeds: a character vector of DOIs/titles/citations, a data frame
#'   (see [as_seeds()]), or a path to a file (see [read_seeds()]).
#' @param sources Which databases to use (default: all).
#' @param resolve_unstructured Look up references that have no DOI (e.g.
#'   given only as citation text) in Crossref to find their DOI and full
#'   details. Improves de-duplication and EndNote records; slower (about one
#'   second per such reference).
#' @param drop_seeds Drop references that are themselves in the seed list?
#'   (By default they are kept and flagged in column `is_seed`.)
#' @inheritParams resolve_seeds
#' @return An object of class `ancestree`: a list with
#'   * `references` - one row per unique reference;
#'   * `seeds` - one row per seed article with matching details and
#'     completeness (`expected_refs`, `n_references`, `coverage`);
#'   * `links` - which seed cites which reference, and from which source.
#' @examples
#' \dontrun{
#' options(ancestree.mailto = "me@uni.ac.uk")
#' res <- trace_references(c("10.1136/bmj.n71",
#'                           "Preferred reporting items for systematic reviews and meta-analyses: the PRISMA statement"))
#' res
#' write_all(res, "my_review_refs")
#' }
#' @export
trace_references <- function(x, mailto = getOption("ancestree.mailto"),
                             api_key = default_api_key(), sources = all_sources,
                             resolve_unstructured = FALSE,
                             min_score = 0.8, drop_seeds = FALSE,
                             progress = if (interactive()) console_progress) {
  sources <- match.arg(sources, all_sources, several.ok = TRUE)
  sub_progress <- function(from, to) function(v, d) notify(progress, from + (to - from) * v, d)
  seeds <- prepare_seeds(x, mailto, api_key, min_score, sub_progress(0, 0.2))
  ok <- seeds$status == "matched"

  refs <- empty_refs()
  link_seed <- integer(); link_key <- character(); link_src <- character()
  link_pos <- integer(); link_cit <- character()
  add_link <- function(s, k, src, pos = NA_integer_, cit = NA_character_) {
    link_cit <<- c(link_cit, as.character(cit))
    link_seed <<- c(link_seed, s); link_key <<- c(link_key, k); link_src <<- c(link_src, src)
    link_pos <<- c(link_pos, as.integer(pos))
  }
  counts <- matrix(NA_integer_, nrow(seeds), length(all_sources),
                   dimnames = list(NULL, all_sources))
  expected <- rep(NA_integer_, nrow(seeds))
  gaps <- rep(NA_character_, nrow(seeds))
  upd_expected <- function(i, n) {
    n <- suppressWarnings(as.integer(n))
    if (length(n) && !is.na(n)) expected[i] <<- max(expected[i], n, na.rm = TRUE)
  }

  # ---- 1. OpenAlex ------------------------------------------------------------
  if ("openalex" %in% sources) {
    for (i in which(ok)) {
      w <- seeds$work[[i]]
      if (is.null(w)) next
      ids <- unique(short_oa_id(unlist(w$referenced_works %||% list())))
      counts[i, "openalex"] <- length(ids)
      upd_expected(i, length(ids))
      for (id in ids) add_link(seeds$seed_no[i], id, "OpenAlex")
    }
    refs <- records_from_openalex(
      oa_works_batch(unique(link_key), "openalex", mailto, api_key,
                     progress = sub_progress(0.2, 0.4)))
    # IDs missing from the batch were usually merged into another OpenAlex
    # record; single lookups follow the redirect.
    lost <- utils::head(setdiff(unique(link_key), refs$key), 300)
    for (k in seq_along(lost)) {
      notify(progress, 0.4, sprintf("Recovering merged records (%d of %d)", k, length(lost)))
      w <- tryCatch(ancestree_quota = rethrow, oa_work_by_id(lost[k], mailto, api_key), error = function(e) NULL)
      if (is.null(w)) next
      rec <- records_from_openalex(list(w))
      link_key[link_key == lost[k]] <- rec$key
      if (!rec$key %in% refs$key) refs <- rbind(refs, rec)
    }
  }

  # ---- 2. Other sources, merged into each seed's list -------------------------
  extra <- setdiff(sources, "openalex")
  todo <- which(ok)
  n_new <- 0; step <- 0; n_steps <- max(1, length(todo) * length(extra))
  for (i in todo) {
    s_no <- seeds$seed_no[i]
    for (src in extra) {
      step <- step + 1
      # Semantic Scholar is noisier (other editions, parsing fragments), so it
      # is only used when the other databases leave the list incomplete.
      if (src == "semanticscholar" && !is.na(expected[i]) && expected[i] > 0 &&
          length(unique(link_key[link_seed == s_no])) >= 0.95 * expected[i]) next
      notify(progress, 0.4 + 0.35 * step / n_steps,
             sprintf("%s: reference list of article %d", source_label[[src]], s_no))
      got <- tryCatch(ancestree_quota = rethrow, fetch_source(src, seeds$matched_doi[i], seeds$matched_pmid[i], mailto),
                      error = function(e) NULL)
      if (is.null(got)) next
      recs <- got$recs
      pos <- got$pos %||% rep(NA_integer_, nrow(recs))
      counts[i, src] <- nrow(recs)
      upd_expected(i, got$expected); upd_expected(i, nrow(recs))
      if (length(got$missing)) gaps[i] <- paste(got$missing, collapse = ", ")
      seed_keys <- unique(link_key[link_seed == s_no])
      for (j in seq_len(nrow(recs))) {
        rec <- recs[j, ]
        pool <- which(refs$key %in% seed_keys)
        k <- match_ref(rec, refs[pool, , drop = FALSE])
        g <- if (!is.na(k)) pool[k] else {
          d <- if (!is.na(rec$doi)) match(rec$doi, refs$doi) else NA
          if (is.na(d) && !is.na(rec$pmid)) d <- match(rec$pmid, refs$pmid)
          d
        }
        if (is.na(g)) {
          n_new <- n_new + 1
          rec$key <- if (!is.na(rec$doi)) paste0("doi:", rec$doi)
                     else if (!is.na(rec$pmid)) paste0("pmid:", rec$pmid)
                     else paste0("x", n_new)
          refs <- rbind(refs, rec)
          g <- nrow(refs)
        } else {
          refs[g, ] <- fill_missing(refs[g, ], rec)
        }
        # the citation as printed, so that e.g. several chapters of one book
        # (same DOI) can still be shown under their own numbers
        cit <- if (!is.na(rec$unstructured)) rec$unstructured else rec$title
        add_link(s_no, refs$key[g], source_label[[src]], pos[j], cit)
        seed_keys <- c(seed_keys, refs$key[g])
      }
    }
  }
  links <- data.frame(seed_no = link_seed, key = link_key, source = link_src,
                      position = link_pos, citation = link_cit, stringsAsFactors = FALSE)

  # ---- 3. Optional DOI lookup for citation-only references ---------------------
  if (resolve_unstructured) {
    idx <- which(is.na(refs$doi) & is.na(refs$openalex_id) & is.na(refs$pmid))
    if (length(idx)) {
      found <- resolve_unstructured_dois(refs[idx, ], mailto, sub_progress(0.75, 0.88))
      refs$doi[idx] <- found
    }
  }

  # ---- 4. Upgrade non-OpenAlex references to full OpenAlex records ------------
  notify(progress, 0.88, "Completing reference details")
  for (field in c("doi", "pmid")) {
    idx <- which(is.na(refs$openalex_id) & !is.na(refs[[field]]))
    if (!length(idx)) next
    en <- records_from_openalex(oa_works_batch(refs[[field]][idx], field, mailto, api_key))
    if (!nrow(en)) next
    for (g in idx) {
      h <- match(refs[[field]][g], en[[field]])
      if (is.na(h)) next
      old <- refs$key[g]; new <- en$key[h]
      links$key[links$key == old] <- new
      if (new %in% refs$key) { refs$key[g] <- NA_character_; next }
      keep_u <- refs$unstructured[g]
      refs[g, ] <- en[h, ]
      if (!is.na(keep_u)) refs$unstructured[g] <- keep_u
    }
    refs <- refs[!is.na(refs$key), , drop = FALSE]
  }
  # DOIs that OpenAlex does not know: take details from Crossref
  idx <- which(is.na(refs$openalex_id) & !is.na(refs$doi) & is.na(refs$title))
  if (length(idx)) {
    cw <- records_from_crossref_works(cr_works_batch(refs$doi[idx], mailto))
    for (g in idx) {
      h <- match(refs$doi[g], cw$doi)
      if (!is.na(h)) refs[g, ] <- fill_missing(refs[g, ], cw[h, ])
    }
  }

  # ---- 5. De-duplicate across seeds (non-OpenAlex records) -------------------
  notify(progress, 0.93, "Combining and de-duplicating")
  cand <- which(is.na(refs$openalex_id))
  dead <- rep(FALSE, nrow(refs))
  for (g in cand) {
    pool <- which(!dead & seq_len(nrow(refs)) != g)
    k <- match_ref(refs[g, ], refs[pool, , drop = FALSE])
    if (is.na(k)) next
    t <- pool[k]
    refs[t, ] <- fill_missing(refs[t, ], refs[g, ])
    links$key[links$key == refs$key[g]] <- refs$key[t]
    dead[g] <- TRUE
  }
  refs <- refs[!dead, , drop = FALSE]
  links <- links[!duplicated(links[, c("seed_no", "key", "source", "position")]), , drop = FALSE]
  refs <- refs[!duplicated(refs$key), , drop = FALSE]

  # ---- 5b. Other versions of a cited work -----------------------------------
  # OpenAlex sometimes links a citation to another record of the same work
  # (published paper for a cited preprint, whole book for a cited chapter,
  # software for a cited paper, duplicate record). When an article has a
  # numbered list, such OpenAlex-only references are merged into the
  # reference the article actually cites; the other version is kept in
  # `other_versions`.
  other_v <- character()
  for (sn in unique(links$seed_no)) {
    l <- links[links$seed_no == sn, , drop = FALSE]
    numk <- unique(l$key[l$source %in% c("Crossref", "Europe PMC") & !is.na(l$position)])
    if (!length(numk)) next
    nb <- match(numk, refs$key); nb <- nb[!is.na(nb)]
    cit <- vapply(refs$key[nb], function(k) {
      v <- l$citation[l$key == k & !is.na(l$citation)]; if (length(v)) v[1] else NA_character_
    }, character(1))
    for (k in setdiff(unique(l$key), numk)) {
      g <- match(k, refs$key); if (is.na(g)) next
      t <- version_match(refs[g, ], refs[nb, , drop = FALSE], cit)
      if (is.na(t)) next
      tk <- refs$key[nb[t]]
      links$key[links$seed_no == sn & links$key == k] <- tk
      other_v[tk] <- paste(stats::na.omit(c(other_v[tk], version_label(refs[g, ]))), collapse = " | ")
    }
  }
  links <- links[!duplicated(links[, c("seed_no", "key", "source", "position")]), , drop = FALSE]
  refs <- refs[refs$key %in% links$key, , drop = FALSE]

  # Keep references whose metadata could not be retrieved as placeholder rows
  missing <- setdiff(links$key, refs$key)
  if (length(missing)) {
    ph <- empty_refs()[rep(NA_integer_, length(missing)), ]
    ph$key <- missing
    ph$openalex_id <- ifelse(grepl("^W\\d+$", missing), missing, NA_character_)
    ph$unstructured <- paste0("[metadata unavailable: ", missing, "]")
    refs <- rbind(refs, ph)
  }

  # ---- 6. Counts, seed flags, completeness, ordering -------------------------
  cnt <- tapply(links$seed_no, links$key, function(v) length(unique(v)))
  who <- tapply(links$seed_no, links$key, function(v) paste(sort(unique(v)), collapse = "; "))
  src <- tapply(links$source, links$key, function(v) paste(unique(v), collapse = "; "))
  refs$n_citing_seeds <- as.integer(cnt[refs$key])
  refs$citing_seeds <- as.character(who[refs$key])
  refs$source <- as.character(src[refs$key])
  refs$other_versions <- unname(other_v[refs$key])
  refs$is_seed <- (!is.na(refs$openalex_id) & refs$openalex_id %in% seeds$openalex_id) |
                  (!is.na(refs$doi) & refs$doi %in% stats::na.omit(c(seeds$matched_doi, seeds$doi)))
  if (drop_seeds) refs <- refs[!refs$is_seed, , drop = FALSE]
  refs <- refs[order(-refs$n_citing_seeds, refs$first_author, refs$year, na.last = TRUE), ]
  refs$ref_no <- seq_len(nrow(refs))

  per_seed <- unique(links[, c("seed_no", "key")])
  seeds$n_references <- as.integer(table(factor(per_seed$seed_no, levels = seeds$seed_no)))
  for (s in all_sources) seeds[[paste0("n_refs_", s)]] <- counts[, s]
  seeds$expected_refs <- expected
  seeds$missing_ref_numbers <- gaps
  seeds$coverage <- ifelse(
    !ok, "not searched (article not identified)",
    ifelse(is.na(expected) | expected == 0,
           "no reference list in databases - add from PDF",
           ifelse(!is.na(gaps) & seeds$n_references < expected,
                  sprintf("incomplete (%d of %d): reference no. %s not in any database - add from PDF",
                          seeds$n_references, expected, gaps),
           ifelse(seeds$n_references >= 0.95 * expected, "complete",
                  sprintf("possibly incomplete (%d of ~%d)", seeds$n_references, expected)))))

  links$ref_no <- refs$ref_no[match(links$key, refs$key)]
  links <- links[!is.na(links$ref_no), c("seed_no", "ref_no", "source", "position", "citation")]
  links <- links[order(links$seed_no, links$ref_no), ]

  rownames(refs) <- rownames(links) <- rownames(seeds) <- NULL
  notify(progress, 1, "Done")
  structure(list(references = refs[, ref_columns()],
                 seeds = seeds[, setdiff(names(seeds), "work")],
                 links = links),
            class = "ancestree")
}

# Fill empty fields of record `a` from record `b` (same work); if `a` is only
# a citation string and `b` is structured, take b's details.
fill_missing <- function(a, b) {
  for (f in setdiff(names(a), c("key", "source", "openalex_id"))) {
    if (is.na(a[[f]]) && !is.na(b[[f]])) a[[f]] <- b[[f]]
  }
  if (is.na(a$openalex_id) && !is.na(b$openalex_id)) a$openalex_id <- b$openalex_id
  a
}

#' @export
print.ancestree <- function(x, ...) {
  s <- x$seeds; r <- x$references; ci <- x$citations
  cat("<ancestree> citation search
")
  cat(sprintf("  Seed articles : %d (%d identified, %d to check, %d not found)
",
              nrow(s), sum(s$status == "matched", na.rm = TRUE),
              sum(grepl("^check", s$status)), sum(!grepl("^(matched|check)", s$status))))
  if (!is.null(s$coverage)) {
    cat(sprintf("  Completeness  : %d complete, %d (possibly) incomplete, %d without reference data
",
                sum(s$coverage == "complete"), sum(grepl("^(possibly|incomplete)", s$coverage)),
                sum(grepl("^no reference", s$coverage))))
    cat(sprintf("  References    : %d unique (%d links), %d with DOI, %d citation text only
",
                nrow(r), nrow(unique(x$links[, c("seed_no", "ref_no")])), sum(!is.na(r$doi)),
                sum(is.na(r$title) & !is.na(r$unstructured))))
    cat(sprintf("  Already seeds : %d
", sum(r$is_seed, na.rm = TRUE)))
  }
  if (!is.null(ci)) {
    cat(sprintf("  Citing articles: %d unique, %d cite 2+ of your articles%s
", nrow(ci),
                sum(ci$n_cited_seeds >= 2, na.rm = TRUE),
                if (any(grepl("^limited", s$citing_coverage)))
                  sprintf("; %d article(s) limited (see citing_coverage)", sum(grepl("^limited", s$citing_coverage)))
                else ""))
  }
  cat("Use write_all(x, \"file_stem\") to export Excel + EndNote files.
")
  invisible(x)
}

ref_columns <- function() {
  c("ref_no", "n_citing_seeds", "citing_seeds", "is_seed", "authors", "first_author",
    "year", "title", "journal", "volume", "issue", "pages", "doi", "pmid",
    "openalex_id", "type", "unstructured", "other_versions", "source")
}

empty_links <- function() {
  data.frame(seed_no = integer(), key = character(), source = character(),
             stringsAsFactors = FALSE)
}

empty_refs <- function() {
  data.frame(key = character(), openalex_id = character(), doi = character(),
             pmid = character(), title = character(), authors = character(),
             first_author = character(), year = integer(), journal = character(),
             volume = character(), issue = character(), pages = character(),
             type = character(), unstructured = character(), source = character(),
             stringsAsFactors = FALSE)
}

records_from_openalex <- function(works) {
  if (!length(works)) return(empty_refs())
  rows <- lapply(works, function(w) {
    au <- vapply(w$authorships %||% list(), function(a) as_chr1(a$author$display_name), character(1))
    au <- display_to_last_first(au[!is.na(au)])
    b <- w$biblio %||% list()
    fp <- as_chr1(b$first_page); lp <- as_chr1(b$last_page)
    id <- short_oa_id(as_chr1(w$id))
    data.frame(
      key = id, openalex_id = id, doi = normalise_doi(as_chr1(w$doi)),
      pmid = sub("^.*/", "", as_chr1(w$ids$pmid)),
      title = as_chr1(w$display_name), authors = collapse_authors(au),
      first_author = as_chr1(au), year = suppressWarnings(as.integer(as_chr1(w$publication_year))),
      journal = as_chr1(w$primary_location$source$display_name),
      volume = as_chr1(b$volume), issue = as_chr1(b$issue),
      pages = if (is.na(fp)) NA_character_ else if (is.na(lp) || lp == fp) fp else paste0(fp, "-", lp),
      type = as_chr1(w$type), unstructured = NA_character_, source = "OpenAlex",
      stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

records_from_crossref <- function(refs) {
  if (!length(refs)) return(empty_refs())
  rows <- lapply(refs, function(r) {
    doi <- normalise_doi(as_chr1(r$DOI))
    title <- as_chr1(r$`article-title` %||% r$`volume-title` %||% r$`series-title`)
    unstr <- as_chr1(r$unstructured)
    if (is.na(doi) && is.na(title) && is.na(unstr)) {
      # structured but untitled deposit: "Author (Year) Journal Vol:Page"
      parts <- c(as_chr1(r$author), if (!is.null(r$year)) paste0("(", as_chr1(r$year), ")"),
                 as_chr1(r$`journal-title`),
                 paste(stats::na.omit(c(as_chr1(r$volume), as_chr1(r$`first-page`))), collapse = ":"))
      parts <- parts[!is.na(parts) & nzchar(parts)]
      if (length(parts) < 2) return(NULL)
      unstr <- paste(parts, collapse = " ")
    }
    au <- as_chr1(r$author)
    data.frame(
      key = NA_character_, openalex_id = NA_character_, doi = doi, pmid = NA_character_,
      title = title, authors = au, first_author = au,
      year = suppressWarnings(as.integer(substr(gsub("[^0-9]", "", as_chr1(r$year)), 1, 4))),
      journal = as_chr1(r$`journal-title`), volume = as_chr1(r$volume),
      issue = as_chr1(r$issue), pages = as_chr1(r$`first-page`),
      type = if (!is.null(r$`journal-title`)) "article" else if (!is.null(r$`volume-title`)) "book" else NA_character_,
      unstructured = unstr, source = "Crossref", stringsAsFactors = FALSE)
  })
  keep <- !vapply(rows, is.null, logical(1))
  out <- if (!any(keep)) empty_refs() else do.call(rbind, rows[keep])
  attr(out, "pos") <- seq_along(refs)[keep]
  out
}

# Index of the reference in `pool` of which `rec` is probably another version
# (preprint vs published, book vs chapter, duplicate record), or NA.
# `cit` are the pool references' citations as printed in the article.
version_match <- function(rec, pool, cit = rep(NA_character_, nrow(pool)), min_score = 0.7) {
  if (is.na(rec$title) || !nrow(pool)) return(NA_integer_)
  nz <- function(v) ifelse(is.na(v), "", v)
  txt <- paste(nz(pool$title), nz(cit), nz(pool$unstructured))
  sim <- vapply(pool$title, function(t) title_similarity(rec$title, t), numeric(1))
  cov1 <- coverage_many_citations(rec$title, txt)       # its title within their citation
  cov2 <- coverage_many_titles(rec$title, pool$title)   # their title within its title
  score <- pmax(sim, cov1, cov2, na.rm = TRUE)
  year_ok <- is.na(rec$year) | is.na(pool$year) | abs(pool$year - rec$year) <= 3
  score[!year_ok & score < 0.9] <- 0
  # different editions of a guideline/statement ("CONSORT 2010" vs "CONSORT")
  yrs <- function(t) regmatches(t, gregexpr("\\b(19|20)[0-9]{2}\\b", t))[[1]]
  ry <- yrs(nz(rec$title))
  diff_ed <- vapply(nz(pool$title), function(t) !setequal(yrs(t), ry), logical(1))
  score[diff_ed] <- 0
  k <- which.max(score)
  if (length(k) && score[k] >= min_score) unname(k) else NA_integer_
}

version_label <- function(r) {
  paste0(r$title, if (!is.na(r$year)) paste0(" (", r$year, ")"),
         if (!is.na(r$journal)) paste0(", ", r$journal),
         if (!is.na(r$doi)) paste0(", doi:", r$doi))
}

# Read and identify the seed articles once (skipped if `x` is already the
# output of this function, e.g. when both search directions are run).
prepare_seeds <- function(x, mailto, api_key, min_score, progress = NULL) {
  if (is.data.frame(x) && "work" %in% names(x)) return(x)
  seeds <- if (is.character(x) && length(x) == 1 && file.exists(x)) read_seeds(x)
           else if (is.data.frame(x) && "seed_no" %in% names(x)) x
           else as_seeds(x)
  if (!nrow(seeds)) stop("No usable seed articles in the input.", call. = FALSE)
  seeds <- resolve_seeds(seeds, mailto, api_key, min_score, progress)
  seeds$matched_pmid <- vapply(seeds$work, function(w)
    if (is.null(w)) NA_character_ else sub("^.*/", "", as_chr1(w$ids$pmid)), character(1))
  seeds
}
