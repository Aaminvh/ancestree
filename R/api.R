# Low-level access to the OpenAlex and Crossref REST APIs.
# Both are free. OpenAlex accepts an optional (free) API key and both
# give better service to "polite" requests that include an e-mail address.

ancestree_user_agent <- function(mailto = NULL) {
  ua <- "ancestree R package (backward citation searching)"
  if (!is_blank(mailto %||% NA)) ua <- paste0(ua, "; mailto:", mailto)
  ua
}

api_request <- function(url, query = list(), mailto = NULL, rate = 8, headers = NULL) {
  query <- query[!vapply(query, function(v) is.null(v) || all(is.na(v)), logical(1))]
  req <- httr2::request(url)
  if (length(query)) req <- httr2::req_url_query(req, !!!query)
  req <- httr2::req_user_agent(req, ancestree_user_agent(mailto))
  if (length(headers)) req <- httr2::req_headers(req, !!!headers)
  req <- httr2::req_timeout(req, 60)
  # Retry short hiccups only. A long "Retry-After" (e.g. OpenAlex's daily
  # allowance used up) must not make the app sit and wait for hours.
  wait_of <- function(resp) suppressWarnings(as.numeric(httr2::resp_header(resp, "retry-after") %||% NA))
  req <- httr2::req_retry(req, max_tries = 4, max_seconds = 30,
                          backoff = function(i) min(2^i, 8),
                          is_transient = function(resp) {
                            st <- httr2::resp_status(resp)
                            w <- wait_of(resp)
                            st %in% c(500, 502, 503, 504) ||
                              (st == 429 && (is.na(w) || w <= 30))
                          },
                          after = function(resp) {
                            w <- wait_of(resp)
                            if (length(w) && !is.na(w) && w <= 30) w else NA
                          })
  host <- sub("^https?://([^/]+).*$", "\\1", url)
  req <- httr2::req_throttle(req, rate = rate, realm = host)
  req <- httr2::req_error(req, is_error = function(resp) FALSE)
  resp <- httr2::req_perform(req)
  status <- httr2::resp_status(resp)
  if (status == 404) return(NULL)
  if (status == 429) {
    w <- wait_of(resp)
    when <- if (length(w) && !is.na(w))
      sprintf(" It resets in about %s (at %s UTC).", fmt_wait(w),
              format(Sys.time() + w, "%H:%M", tz = "UTC")) else ""
    if (grepl("openalex", host))
      quota_stop("The daily OpenAlex allowance has been used up.", when,
                 " A free OpenAlex API key (https://openalex.org/settings/api) gives a much larger allowance.")
    stop(host, " is limiting requests (too many requests).", when, call. = FALSE)
  }
  if (status >= 400) stop("HTTP ", status, " from ", url, call. = FALSE)
  httr2::resp_body_json(resp, simplifyVector = FALSE)
}

# ---- OpenAlex ---------------------------------------------------------------

oa_base <- "https://api.openalex.org"

oa_select <- paste(c("id", "doi", "display_name", "publication_year", "type",
                     "authorships", "primary_location", "biblio", "ids",
                     "referenced_works", "referenced_works_count"), collapse = ",")

oa_get <- function(path, query = list(), mailto = NULL, api_key = NULL) {
  query$mailto <- if (!is_blank(mailto %||% NA)) mailto
  query$api_key <- if (!is_blank(api_key %||% NA)) api_key
  api_request(paste0(oa_base, "/", path), query, mailto)
}

oa_work_by_doi <- function(doi, mailto = NULL, api_key = NULL) {
  oa_get(paste0("works/doi:", doi), list(select = oa_select), mailto, api_key)
}

oa_work_by_id <- function(id, mailto = NULL, api_key = NULL) {
  oa_get(paste0("works/", short_oa_id(id)), list(select = oa_select), mailto, api_key)
}

oa_title_search <- function(title, n = 10, mailto = NULL, api_key = NULL) {
  q <- gsub("[,:|()\"]+", " ", title)          # characters with meaning in filters
  q <- trimws(gsub("\\s+", " ", q))
  res <- oa_get("works", list(filter = paste0("title.search:", q),
                              `per-page` = n, select = oa_select), mailto, api_key)
  hits <- res$results %||% list()
  if (!length(hits)) {
    res <- oa_get("works", list(search = q, `per-page` = n, select = oa_select),
                  mailto, api_key)
    hits <- res$results %||% list()
  }
  hits
}

# Fetch many works at once by OpenAlex ID or DOI (pipe-separated OR filter)
oa_works_batch <- function(ids, field = c("openalex", "doi", "pmid"), mailto = NULL,
                           api_key = NULL, batch = 50, progress = NULL,
                           p_from = 0, p_to = 1) {
  field <- match.arg(field)
  ids <- unique(ids[!is.na(ids)])
  if (!length(ids)) return(list())
  if (field == "openalex") ids <- short_oa_id(ids)
  groups <- split(ids, ceiling(seq_along(ids) / batch))
  out <- vector("list", length(groups))
  for (g in seq_along(groups)) {
    notify(progress, p_from + (p_to - p_from) * (g - 1) / length(groups),
           sprintf("Downloading reference details (batch %d of %d)", g, length(groups)))
    filt <- paste0(switch(field, openalex = "ids.openalex:", doi = "doi:", pmid = "pmid:"),
                   paste(groups[[g]], collapse = "|"))
    res <- tryCatch(ancestree_quota = rethrow, 
      oa_get("works", list(filter = filt, `per-page` = batch, select = oa_select),
             mailto, api_key),
      error = function(e) { warning(conditionMessage(e), call. = FALSE); NULL })
    out[[g]] <- res$results %||% list()
  }
  unlist(out, recursive = FALSE)
}

short_oa_id <- function(x) sub("^https?://openalex\\.org/", "", as.character(x))

# ---- Crossref ---------------------------------------------------------------

cr_base <- "https://api.crossref.org"

cr_work <- function(doi, mailto = NULL) {
  res <- api_request(paste0(cr_base, "/works/", doi),
                     list(mailto = if (!is_blank(mailto %||% NA)) mailto),
                     mailto, rate = 5)
  res$message
}

# Metadata for many DOIs at once (filter=doi:a,doi:b,...)
cr_works_batch <- function(dois, mailto = NULL, batch = 40) {
  dois <- unique(dois[!is.na(dois)])
  groups <- split(dois, ceiling(seq_along(dois) / batch))
  out <- lapply(groups, function(g) {
    res <- tryCatch(ancestree_quota = rethrow, api_request(paste0(cr_base, "/works"),
      list(filter = paste0("doi:", g, collapse = ","), rows = batch,
           select = "DOI,title,author,issued,container-title,volume,issue,page,type",
           mailto = if (!is_blank(mailto %||% NA)) mailto), mailto, rate = 5),
      error = function(e) NULL)
    res$message$items %||% list()
  })
  unlist(out, recursive = FALSE)
}

records_from_crossref_works <- function(items) {
  if (!length(items)) return(empty_refs())
  do.call(rbind, lapply(items, function(it) {
    au <- vapply(it$author %||% list(), function(a)
      as_chr1(if (!is.null(a$family)) paste0(a$family, if (!is.null(a$given)) paste0(", ", a$given)) else a$name),
      character(1))
    au <- au[!is.na(au)]
    ty <- as_chr1(it$type); if (is.na(ty)) ty <- ""
    type <- switch(ty, `journal-article` = "article", book = "book",
                   monograph = "book", `book-chapter` = "book-chapter",
                   `proceedings-article` = "proceedings-article", report = "report",
                   dissertation = "dissertation", NA_character_)
    data.frame(key = NA_character_, openalex_id = NA_character_,
               doi = normalise_doi(as_chr1(it$DOI)), pmid = NA_character_,
               title = as_chr1(it$title), authors = collapse_authors(au),
               first_author = as_chr1(au),
               year = suppressWarnings(as.integer(cr_year(it))),
               journal = as_chr1(it$`container-title`), volume = as_chr1(it$volume),
               issue = as_chr1(it$issue), pages = as_chr1(it$page), type = type,
               unstructured = NA_character_, source = "Crossref", stringsAsFactors = FALSE)
  }))
}

cr_bibliographic <- function(citation, n = 5, mailto = NULL) {
  res <- api_request(paste0(cr_base, "/works"),
                     list(query.bibliographic = citation, rows = n,
                          select = "DOI,title,author,issued,container-title,score",
                          mailto = if (!is_blank(mailto %||% NA)) mailto),
                     mailto, rate = 5)
  res$message$items %||% list()
}

fmt_wait <- function(sec) {
  sec <- round(sec)
  if (sec < 90) return(paste(sec, "seconds"))
  h <- sec %/% 3600; m <- (sec %% 3600) %/% 60
  if (h > 0) sprintf("%d h %d min", h, m) else sprintf("%d min", m)
}

# Rate-limit errors stop the whole run (instead of being treated as a failed
# lookup of one article) so the user sees why.
quota_stop <- function(...) {
  stop(structure(class = c("ancestree_quota", "error", "condition"),
                 list(message = paste0(...), call = NULL)))
}
rethrow <- function(e) stop(e)
