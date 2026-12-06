# Low-level access to the OpenAlex and Crossref REST APIs.
# Both are free. OpenAlex accepts an optional (free) API key and both
# give better service to "polite" requests that include an e-mail address.

ancestree_user_agent <- function(mailto = NULL) {
  ua <- "ancestree R package (backward citation searching)"
  if (!is_blank(mailto %||% NA)) ua <- paste0(ua, "; mailto:", mailto)
  ua
}

api_request <- function(url, query = list(), mailto = NULL, rate = 8) {
  query <- query[!vapply(query, function(v) is.null(v) || all(is.na(v)), logical(1))]
  req <- httr2::request(url)
  if (length(query)) req <- httr2::req_url_query(req, !!!query)
  req <- httr2::req_user_agent(req, ancestree_user_agent(mailto))
  req <- httr2::req_timeout(req, 60)
  req <- httr2::req_retry(req, max_tries = 4,
                          is_transient = function(resp)
                            httr2::resp_status(resp) %in% c(429, 500, 502, 503, 504))
  req <- httr2::req_throttle(req, rate = rate, realm = sub("^https?://([^/]+).*$", "\\1", url))
  req <- httr2::req_error(req, is_error = function(resp) FALSE)
  resp <- httr2::req_perform(req)
  status <- httr2::resp_status(resp)
  if (status == 404) return(NULL)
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
oa_works_batch <- function(ids, field = c("openalex", "doi"), mailto = NULL,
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
    filt <- paste0(if (field == "openalex") "ids.openalex:" else "doi:",
                   paste(groups[[g]], collapse = "|"))
    res <- tryCatch(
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

cr_bibliographic <- function(citation, n = 5, mailto = NULL) {
  res <- api_request(paste0(cr_base, "/works"),
                     list(query.bibliographic = citation, rows = n,
                          select = "DOI,title,author,issued,container-title,score",
                          mailto = if (!is_blank(mailto %||% NA)) mailto),
                     mailto, rate = 5)
  res$message$items %||% list()
}
