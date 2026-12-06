#' Retrieve and combine the reference lists of a set of articles
#'
#' This is the main function. It identifies every seed article
#' ([resolve_seeds()]), downloads its reference list from OpenAlex
#' (supplemented by the publisher-deposited list in Crossref), removes
#' duplicates across seeds, and counts how many seeds cite each reference.
#'
#' @param x Seeds: a character vector of DOIs/titles/citations, a data frame
#'   (see [as_seeds()]), or a path to a file (see [read_seeds()]).
#' @param crossref Also use Crossref reference lists? They often contain
#'   references OpenAlex could not link (books, reports, grey literature),
#'   which are returned as unstructured citations.
#' @param drop_seeds Drop references that are themselves in the seed list?
#'   (By default they are kept and flagged in column `is_seed`.)
#' @inheritParams resolve_seeds
#' @return An object of class `ancestree`: a list with
#'   * `references` - one row per unique reference;
#'   * `seeds` - one row per seed article with matching details;
#'   * `links` - which seed cites which reference.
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
                             api_key = default_api_key(), crossref = TRUE,
                             min_score = 0.8, drop_seeds = FALSE,
                             progress = if (interactive()) console_progress) {
  seeds <- if (is.character(x) && length(x) == 1 && file.exists(x)) read_seeds(x)
           else if (is.data.frame(x) && "seed_no" %in% names(x)) x
           else as_seeds(x)
  if (!nrow(seeds)) stop("No usable seed articles in the input.", call. = FALSE)

  sub_progress <- function(from, to) function(v, d) notify(progress, from + (to - from) * v, d)
  seeds <- resolve_seeds(seeds, mailto, api_key, min_score, sub_progress(0, 0.35))

  # ---- OpenAlex reference lists ----------------------------------------------
  links <- list()
  for (i in seq_len(nrow(seeds))) {
    w <- seeds$work[[i]]
    if (is.null(w)) next
    ids <- short_oa_id(unlist(w$referenced_works %||% list()))
    if (length(ids)) links[[length(links) + 1]] <-
      data.frame(seed_no = seeds$seed_no[i], key = ids, source = "OpenAlex",
                 stringsAsFactors = FALSE)
  }
  links <- do.call(rbind, c(links, list(empty_links())))
  oa_recs <- oa_works_batch(unique(links$key), "openalex", mailto, api_key,
                            progress = sub_progress(0.35, 0.75))
  refs <- records_from_openalex(oa_recs)
  # IDs missing from the batch were usually merged into another OpenAlex
  # record; single lookups follow the redirect.
  lost <- utils::head(setdiff(unique(links$key), refs$key), 300)
  for (k in seq_along(lost)) {
    notify(progress, 0.75, sprintf("Recovering merged records (%d of %d)", k, length(lost)))
    w <- tryCatch(oa_work_by_id(lost[k], mailto, api_key), error = function(e) NULL)
    if (is.null(w)) next
    rec <- records_from_openalex(list(w))
    links$key[links$key == lost[k]] <- rec$key
    if (!rec$key %in% refs$key) refs <- rbind(refs, rec)
  }
  seeds$n_refs_openalex <- as.integer(table(factor(links$seed_no, levels = seeds$seed_no)))

  # ---- Crossref reference lists ----------------------------------------------
  seeds$n_refs_crossref <- NA_integer_
  if (crossref) {
    cr_rows <- list(); cr_links <- list()
    todo <- which(!is.na(seeds$matched_doi) & grepl("^matched", seeds$status))
    for (k in seq_along(todo)) {
      i <- todo[k]
      notify(progress, 0.75 + 0.15 * (k - 1) / length(todo),
             sprintf("Checking Crossref reference list %d of %d", k, length(todo)))
      cr <- tryCatch(cr_work(seeds$matched_doi[i], mailto), error = function(e) NULL)
      cr_refs <- cr$reference %||% list()
      seeds$n_refs_crossref[i] <- length(cr_refs)
      if (!length(cr_refs)) next
      recs <- records_from_crossref(cr_refs)
      have_doi <- !is.na(recs$doi) & recs$doi %in% refs$doi
      # Unstructured references are only added when OpenAlex had nothing for
      # this seed, to avoid duplicating references OpenAlex already linked.
      add <- if (seeds$n_refs_openalex[i] == 0) !have_doi else (!is.na(recs$doi) & !have_doi)
      if (any(have_doi)) cr_links[[length(cr_links) + 1]] <-
        data.frame(seed_no = seeds$seed_no[i], key = refs$openalex_id[match(recs$doi[have_doi], refs$doi)],
                   source = "Crossref", stringsAsFactors = FALSE)
      if (any(add)) {
        recs <- recs[add, , drop = FALSE]
        recs$seed_no <- seeds$seed_no[i]
        cr_rows[[length(cr_rows) + 1]] <- recs
      }
    }
    if (length(cr_rows)) {
      extra <- do.call(rbind, cr_rows)
      # Enrich Crossref references that have a DOI with full OpenAlex metadata
      enrich <- records_from_openalex(
        oa_works_batch(unique(extra$doi), "doi", mailto, api_key,
                       progress = sub_progress(0.9, 0.97)))
      hit <- match(extra$doi, enrich$doi)
      extra_keys <- ifelse(!is.na(hit), enrich$openalex_id[hit],
                    ifelse(!is.na(extra$doi), paste0("doi:", extra$doi),
                           paste0("cr:", extra$seed_no, ":", seq_len(nrow(extra)))))
      cr_links[[length(cr_links) + 1]] <-
        data.frame(seed_no = extra$seed_no, key = extra_keys, source = "Crossref",
                   stringsAsFactors = FALSE)
      new_oa <- enrich[!enrich$openalex_id %in% refs$openalex_id, , drop = FALSE]
      unmatched <- extra[is.na(hit), setdiff(names(extra), "seed_no"), drop = FALSE]
      unmatched$key <- extra_keys[is.na(hit)]
      refs <- rbind(refs, new_oa, unmatched[!duplicated(unmatched$key), names(refs), drop = FALSE])
    }
    links <- rbind(links, do.call(rbind, c(cr_links, list(empty_links()))))
  }
  notify(progress, 0.98, "Combining and de-duplicating")
  links <- links[!duplicated(links[, c("seed_no", "key")]), , drop = FALSE]
  refs <- refs[!duplicated(refs$key), , drop = FALSE]

  # Keep references OpenAlex could not return as placeholder rows
  missing <- setdiff(links$key, refs$key)
  if (length(missing)) {
    ph <- empty_refs()[rep(NA_integer_, length(missing)), ]
    ph$key <- missing
    ph$openalex_id <- ifelse(grepl("^W\\d+$", missing), missing, NA_character_)
    ph$source <- "OpenAlex (metadata unavailable)"
    refs <- rbind(refs, ph)
  }

  # ---- Counts, seed flags, ordering ------------------------------------------
  cnt <- tapply(links$seed_no, links$key, function(v) length(unique(v)))
  who <- tapply(links$seed_no, links$key, function(v) paste(sort(unique(v)), collapse = "; "))
  refs$n_citing_seeds <- as.integer(cnt[refs$key])
  refs$citing_seeds <- as.character(who[refs$key])
  refs$is_seed <- (!is.na(refs$openalex_id) & refs$openalex_id %in% seeds$openalex_id) |
                  (!is.na(refs$doi) & refs$doi %in% stats::na.omit(c(seeds$matched_doi, seeds$doi)))
  if (drop_seeds) refs <- refs[!refs$is_seed, , drop = FALSE]
  refs <- refs[order(-refs$n_citing_seeds, refs$first_author, refs$year, na.last = TRUE), ]
  refs$ref_no <- seq_len(nrow(refs))
  links$ref_no <- refs$ref_no[match(links$key, refs$key)]
  links <- links[!is.na(links$ref_no), c("seed_no", "ref_no", "source")]
  links <- links[order(links$seed_no, links$ref_no), ]
  seeds$n_references <- as.integer(table(factor(links$seed_no, levels = seeds$seed_no)))

  rownames(refs) <- rownames(links) <- rownames(seeds) <- NULL
  notify(progress, 1, "Done")
  structure(list(references = refs[, ref_columns()],
                 seeds = seeds[, setdiff(names(seeds), "work")],
                 links = links),
            class = "ancestree")
}

#' @export
print.ancestree <- function(x, ...) {
  s <- x$seeds
  cat("<ancestree> backward citation search\n")
  cat(sprintf("  Seed articles : %d (%d identified, %d to check, %d not found)\n",
              nrow(s), sum(s$status == "matched", na.rm = TRUE),
              sum(grepl("^check", s$status)), sum(!grepl("^(matched|check)", s$status))))
  cat(sprintf("  References    : %d unique (%d links), %d with DOI, %d unstructured\n",
              nrow(x$references), nrow(x$links), sum(!is.na(x$references$doi)),
              sum(x$references$source == "Crossref (unstructured)", na.rm = TRUE)))
  cat(sprintf("  Already seeds : %d\n", sum(x$references$is_seed, na.rm = TRUE)))
  cat("Use write_all(x, \"file_stem\") to export Excel + EndNote files.\n")
  invisible(x)
}

ref_columns <- function() {
  c("ref_no", "n_citing_seeds", "citing_seeds", "is_seed", "authors", "first_author",
    "year", "title", "journal", "volume", "issue", "pages", "doi", "pmid",
    "openalex_id", "type", "unstructured", "source")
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
    au <- as_chr1(r$author)
    data.frame(
      key = NA_character_, openalex_id = NA_character_, doi = doi, pmid = NA_character_,
      title = title, authors = au, first_author = au,
      year = suppressWarnings(as.integer(substr(as_chr1(r$year), 1, 4))),
      journal = as_chr1(r$`journal-title`), volume = as_chr1(r$volume),
      issue = as_chr1(r$issue), pages = as_chr1(r$`first-page`),
      type = if (!is.null(r$`journal-title`)) "article" else if (!is.null(r$`volume-title`)) "book" else NA_character_,
      unstructured = unstr,
      source = if (is.na(doi) && is.na(title)) "Crossref (unstructured)" else "Crossref",
      stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}
