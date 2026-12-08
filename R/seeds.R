#' Build a table of seed articles from any reasonable input
#'
#' Seed articles are the articles whose reference lists you want to search
#' (usually the studies included in your review). Each seed can be given as
#' a DOI, a title, an author + title combination, or a full free-text
#' citation such as one copied from a reference list.
#'
#' @param x One of:
#'   * a character vector, one article per element (DOI, title or citation);
#'   * a data frame with any of the columns `doi`, `title`, `author`/`authors`,
#'     `year`, `journal` (case-insensitive; other columns are ignored).
#' @return A data frame with columns `seed_no`, `input`, `doi`, `title`,
#'   `author`, `year`, `journal`.
#' @examples
#' as_seeds(c("10.1136/bmj.n71",
#'            "Page MJ et al. The PRISMA 2020 statement. BMJ 2021;372:n71"))
#' as_seeds(data.frame(Title = "The PRISMA 2020 statement", Authors = "Page MJ"))
#' @export
as_seeds <- function(x) {
  if (is.data.frame(x)) {
    nm <- tolower(trimws(names(x)))
    pick <- function(...) {
      i <- match(c(...), nm)
      i <- i[!is.na(i)]
      if (length(i)) blank_to_na(x[[i[1]]]) else rep(NA_character_, nrow(x))
    }
    out <- data.frame(
      doi     = normalise_doi(extract_doi(pick("doi", "dois", "do", "digital object identifier"))),
      title   = pick("title", "titles", "article title", "ti", "t1"),
      author  = pick("author", "authors", "au", "first author", "author(s)"),
      year    = pick("year", "publication year", "py", "date"),
      journal = pick("journal", "source", "secondary title", "journal title", "jo", "t2"),
      stringsAsFactors = FALSE)
    out$input <- apply(out[, c("author", "year", "title", "doi")], 1, function(r)
      paste(r[!is.na(r)], collapse = " | "))
    # A single unnamed text column: treat it as free text
    known <- c("doi", "dois", "title", "titles", "article title", "ti", "t1",
               "author", "authors", "au", "first author", "author(s)")
    if (all(is.na(out$doi) & is.na(out$title)) && !any(nm %in% known)) {
      return(as_seeds(as.character(x[[1]])))
    }
  } else {
    x <- as.character(unlist(x))
    x <- trimws(x[!is_blank(x)])
    doi <- extract_doi(x)
    rest <- trimws(gsub("(https?://(dx\\.)?doi\\.org/|doi:?\\s*)?10\\.\\d{4,9}/[^\\s\"<>{}]+",
                        " ", x, perl = TRUE, ignore.case = TRUE))
    out <- data.frame(doi = doi,
                      title = ifelse(is.na(doi) | nchar(rest) > 20, rest, NA_character_),
                      author = NA_character_, year = NA_character_,
                      journal = NA_character_, input = x, stringsAsFactors = FALSE)
    out$title[is_blank(out$title)] <- NA_character_
  }
  out$year <- suppressWarnings(as.integer(substr(gsub("[^0-9]", "", out$year), 1, 4)))
  keep <- !(is.na(out$doi) & is.na(out$title))
  if (any(!keep)) warning(sum(!keep), " row(s) have neither a DOI nor a title ",
                          "and were dropped (an author name alone cannot identify an article).",
                          call. = FALSE)
  out <- out[keep, , drop = FALSE]
  out$seed_no <- seq_len(nrow(out))
  rownames(out) <- NULL
  out[, c("seed_no", "input", "doi", "title", "author", "year", "journal")]
}

#' Read seed articles from a file
#'
#' @param path Path to a file:
#'   * `.ris` / `.txt` exported from EndNote, Zotero, Mendeley etc. in RIS
#'     format (detected automatically by its `TY  - ` tags);
#'   * `.csv` or `.xlsx`/`.xls` with columns such as `doi`, `title`, `author`,
#'     `year` (see [as_seeds()]);
#'   * any other plain-text file with one DOI, title or citation per line.
#' @return A seed table, see [as_seeds()].
#' @examples
#' \dontrun{
#' seeds <- read_seeds("included_studies.ris")
#' }
#' @export
read_seeds <- function(path) {
  if (!file.exists(path)) stop("File not found: ", path, call. = FALSE)
  ext <- tolower(tools::file_ext(path))
  if (ext %in% c("xlsx", "xls")) {
    if (!requireNamespace("readxl", quietly = TRUE))
      stop("Install the 'readxl' package to read Excel files.", call. = FALSE)
    return(as_seeds(as.data.frame(readxl::read_excel(path))))
  }
  if (ext == "csv") {
    df <- utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE,
                          encoding = "UTF-8", fileEncoding = "UTF-8-BOM")
    return(as_seeds(df))
  }
  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  lines <- sub("^﻿", "", lines)
  if (any(grepl("^TY  - ", lines))) return(as_seeds(parse_ris(lines)))
  as_seeds(lines)
}

# Minimal RIS reader -> data frame (title, author, year, doi, journal)
parse_ris <- function(lines) {
  tag <- substr(lines, 1, 2)
  val <- trimws(sub("^[A-Z0-9]{2}  - ?", "", lines))
  is_tag <- grepl("^[A-Z][A-Z0-9]  - ?", lines)
  rec <- cumsum(is_tag & tag == "TY")
  recs <- split(data.frame(tag = tag[is_tag], val = val[is_tag], stringsAsFactors = FALSE),
                rec[is_tag])
  get <- function(r, tags) {
    v <- r$val[r$tag %in% tags]
    v <- v[nzchar(v)]
    if (length(v)) v[1] else NA_character_
  }
  do.call(rbind, lapply(recs, function(r) data.frame(
    title   = get(r, c("TI", "T1", "CT", "BT")),
    author  = get(r, c("AU", "A1", "A2")),
    year    = get(r, c("PY", "Y1", "DA")),
    doi     = get(r, c("DO", "M3", "UR", "L3")),
    journal = get(r, c("T2", "JO", "JF", "JA")),
    stringsAsFactors = FALSE)))
}

#' Identify seed articles in OpenAlex / Crossref
#'
#' DOIs are looked up directly. Titles are searched in OpenAlex and the best
#' candidate is accepted only if its title is similar enough (and the author's
#' surname matches, when one is given). Free-text citations are matched with
#' Crossref's bibliographic search. Every decision is reported with a score so
#' that uncertain matches can be checked by hand.
#'
#' @param seeds Seed table from [as_seeds()] / [read_seeds()], or anything
#'   [as_seeds()] accepts.
#' @param mailto Your e-mail address (recommended by OpenAlex and Crossref
#'   for faster, "polite" access). Defaults to `getOption("ancestree.mailto")`.
#' @param api_key Optional free OpenAlex API key. Defaults to
#'   `getOption("ancestree.api_key")` or the `OPENALEX_API_KEY` env variable.
#' @param min_score Minimum match score (0-1) to accept a title match.
#' @param progress `NULL`, or a function `(value, detail)` for progress updates.
#' @return The seed table with extra columns `openalex_id`, `matched_doi`,
#'   `matched_title`, `matched_year`, `matched_first_author`, `match_method`,
#'   `match_score`, `status` and a list column `work` (the OpenAlex record).
#' @export
resolve_seeds <- function(seeds, mailto = getOption("ancestree.mailto"),
                          api_key = default_api_key(), min_score = 0.8,
                          progress = NULL) {
  if (!is.data.frame(seeds) || !"seed_no" %in% names(seeds)) seeds <- as_seeds(seeds)
  n <- nrow(seeds)
  res <- vector("list", n)
  for (i in seq_len(n)) {
    notify(progress, (i - 1) / max(n, 1),
           sprintf("Identifying article %d of %d", i, n))
    res[[i]] <- tryCatch(ancestree_quota = rethrow, resolve_one(seeds[i, ], mailto, api_key, min_score),
                         error = function(e) list(status = paste("error:", conditionMessage(e))))
  }
  col <- function(f, na = NA_character_) vapply(res, function(r) as_chr1(r[[f]]) %||% na, character(1))
  seeds$openalex_id   <- col("openalex_id")
  seeds$matched_doi   <- col("doi")
  seeds$matched_title <- col("title")
  seeds$matched_year  <- suppressWarnings(as.integer(col("year")))
  seeds$matched_first_author <- col("first_author")
  seeds$match_method  <- col("method")
  seeds$match_score   <- round(suppressWarnings(as.numeric(col("score"))), 3)
  seeds$status        <- col("status")
  seeds$work          <- lapply(res, function(r) r$work)
  seeds
}

default_api_key <- function() {
  k <- getOption("ancestree.api_key", Sys.getenv("OPENALEX_API_KEY"))
  if (is_blank(k)) NULL else k
}

resolve_one <- function(s, mailto, api_key, min_score) {
  # 1. DOI given: direct lookup
  if (!is.na(s$doi)) {
    w <- oa_work_by_doi(s$doi, mailto, api_key)
    if (!is.null(w)) return(work_result(w, "doi", 1, "matched"))
    cr <- tryCatch(ancestree_quota = rethrow, cr_work(s$doi, mailto), error = function(e) NULL)
    if (!is.null(cr))
      return(list(doi = s$doi, title = as_chr1(cr$title), year = cr_year(cr),
                  first_author = cr_first_author(cr), method = "doi (Crossref only)",
                  score = 1, status = "matched", crossref = cr))
    if (is.na(s$title)) return(list(status = "doi not found", method = "doi"))
  }

  # 2. Title search in OpenAlex
  looks_like_citation <- is.na(s$author) &&
    (grepl("\\b(19|20)\\d{2}\\b", s$title) || grepl("\\bet al\\b", s$title))
  best <- list(score = 0)
  if (!looks_like_citation) {
    cands <- oa_title_search(s$title, mailto = mailto, api_key = api_key)
    for (w in cands) {
      sc <- score_candidate(s, as_chr1(w$display_name), oa_surnames(w),
                            as_chr1(w$publication_year))
      if (sc > best$score) best <- list(score = sc, work = w)
    }
    if (best$score >= min_score)
      return(work_result(best$work, "title (OpenAlex)", best$score, "matched"))
  }

  # 3. Free-text / bibliographic search in Crossref, then fetch from OpenAlex
  q <- paste(stats::na.omit(c(s$author, s$title, s$journal, s$year)), collapse = " ")
  items <- tryCatch(ancestree_quota = rethrow, cr_bibliographic(q, mailto = mailto), error = function(e) list())
  cbest <- list(score = 0)
  for (it in items) {
    t <- as_chr1(it$title)
    sc <- if (looks_like_citation) {
      max(title_coverage(s$title, t), 0) *
        (if (any(nchar(cr_surnames(it)) > 1 &
                 vapply(cr_surnames(it), grepl, logical(1), x = norm_text(s$title), fixed = TRUE)))
          1 else 0.9)
    } else score_candidate(s, t, cr_surnames(it), cr_year(it))
    if (sc > cbest$score) cbest <- list(score = sc, item = it)
  }
  if (cbest$score >= min_score) {
    doi <- normalise_doi(cbest$item$DOI)
    w <- oa_work_by_doi(doi, mailto, api_key)
    if (!is.null(w)) return(work_result(w, "citation (Crossref)", cbest$score, "matched"))
    return(list(doi = doi, title = as_chr1(cbest$item$title), year = cr_year(cbest$item),
                first_author = cr_first_author(cbest$item),
                method = "citation (Crossref only)", score = cbest$score,
                status = "matched"))
  }

  # Nothing good enough: report the best candidate for manual checking
  if (best$score >= cbest$score && !is.null(best$work)) {
    r <- work_result(best$work, "title (OpenAlex)", best$score, "check: low score")
  } else if (!is.null(cbest$item)) {
    r <- list(doi = normalise_doi(cbest$item$DOI), title = as_chr1(cbest$item$title),
              year = cr_year(cbest$item), first_author = cr_first_author(cbest$item),
              method = "citation (Crossref)", score = cbest$score,
              status = "check: low score")
  } else {
    return(list(status = "not found", score = 0))
  }
  r$work <- NULL         # do not harvest references of unconfirmed matches
  r$openalex_id <- NA_character_
  r
}

score_candidate <- function(s, cand_title, cand_surnames, cand_year) {
  sc <- title_similarity(s$title, cand_title)
  if (!is.na(s$author) && length(cand_surnames)) {
    given <- surname_of(strsplit(s$author, "[;&]| and ")[[1]][1])
    given <- strsplit(given, " ")[[1]][1]
    if (!is.na(given) && nzchar(given))
      sc <- sc * if (any(startsWith(cand_surnames, given) | startsWith(given, cand_surnames))) 1.05 else 0.85
  }
  y <- suppressWarnings(as.integer(cand_year))
  if (!is.na(s$year) && !is.na(y) && abs(s$year - y) > 1) sc <- sc * 0.9
  min(sc, 1)
}

work_result <- function(w, method, score, status) {
  list(openalex_id = short_oa_id(as_chr1(w$id)), doi = normalise_doi(as_chr1(w$doi)),
       title = as_chr1(w$display_name), year = as_chr1(w$publication_year),
       first_author = as_chr1(display_to_last_first(as_chr1(w$authorships[[1]]$author$display_name))),
       method = method, score = score, status = status, work = w)
}

oa_surnames <- function(w) {
  n <- vapply(w$authorships %||% list(), function(a) as_chr1(a$author$display_name), character(1))
  surname_of(n[!is.na(n)])
}

cr_surnames <- function(it) {
  n <- vapply(it$author %||% list(), function(a) as_chr1(a$family %||% a$name), character(1))
  norm_text(n[!is.na(n)])
}

cr_first_author <- function(it) {
  a <- (it$author %||% list())
  if (!length(a)) return(NA_character_)
  a <- a[[1]]
  if (!is.null(a$family)) paste0(a$family, if (!is.null(a$given)) paste0(", ", a$given))
  else as_chr1(a$name)
}

cr_year <- function(it) {
  for (f in c("issued", "published-print", "published-online", "created")) {
    y <- as_chr1(it[[f]]$`date-parts`[[1]][[1]])
    if (!is.na(y)) return(y)
  }
  NA_character_
}
