#' Read Google Scholar "Cited by" results exported from Publish or Perish
#'
#' Google Scholar cannot be searched automatically, but its "Cited by" lists
#' can be exported with the free program *Publish or Perish* (Harzing):
#' search the article, then *Save Results* as CSV or RIS. Start each file name
#' with the number of the article it belongs to (its `seed_no`, i.e. its line
#' in your input), e.g. `"2 Casiraghi cited by.csv"`.
#'
#' The records are merged with the database results by [trace_citations()] /
#' [snowball()] (argument `scholar`): matches are tagged "Google Scholar" in
#' the source column, the rest are added as Google-Scholar-only records.
#'
#' @param path One or more CSV / RIS files.
#' @param seed_no Article number for each file; by default taken from the
#'   number at the start of the file name.
#' @param name Original file names (used for the article number), if `path`
#'   are temporary upload paths.
#' @return A data frame of records with a `seed_no` column.
#' @export
read_scholar <- function(path, seed_no = NULL, name = basename(path)) {
  out <- lapply(seq_along(path), function(i) {
    ext <- tolower(tools::file_ext(name[i]))
    recs <- if (ext %in% c("ris", "txt")) scholar_from_ris(readLines(path[i], encoding = "UTF-8", warn = FALSE))
            else if (ext == "csv") scholar_from_csv(path[i])
            else stop("Google Scholar file '", name[i], "': use a CSV or RIS export from Publish or Perish.",
                      call. = FALSE)
    sn <- if (!is.null(seed_no)) seed_no[i]
          else if (grepl("^\\s*\\d+", name[i])) as.integer(sub("^\\s*(\\d+).*$", "\\1", name[i]))
          else NA_integer_
    recs$seed_no <- rep(as.integer(sn), nrow(recs))
    recs$file <- rep(name[i], nrow(recs))
    recs
  })
  out <- do.call(rbind, out)
  rownames(out) <- NULL
  out
}

scholar_from_csv <- function(path) {
  d <- utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE,
                       encoding = "UTF-8", fileEncoding = "UTF-8-BOM")
  names(d) <- tolower(gsub("[^A-Za-z]", "", names(d)))
  col <- function(...) {
    k <- intersect(c(...), names(d))
    if (length(k)) blank_to_na(as.character(d[[k[1]]])) else rep(NA_character_, nrow(d))
  }
  if (!nrow(d)) return(empty_refs())
  if (all(is.na(col("title")))) stop("No 'Title' column found in ", basename(path), call. = FALSE)
  au <- col("authors", "author")
  au <- vapply(au, function(a) {
    if (is.na(a)) return(NA_character_)
    p <- trimws(strsplit(a, ",|;|\\band\\b")[[1]])
    p <- p[nzchar(p) & p != "..." & p != "\u2026"]
    collapse_authors(display_to_last_first(p))
  }, character(1), USE.NAMES = FALSE)
  sp <- col("startpage"); ep <- col("endpage")
  type <- tolower(col("type"))
  data.frame(key = NA_character_, openalex_id = NA_character_,
             doi = normalise_doi(col("doi")), pmid = NA_character_,
             title = sub("\\s*(\u2026|\\.\\.\\.)$", "", col("title")), authors = au,
             first_author = sub(";.*$", "", au),
             year = suppressWarnings(as.integer(col("year"))),
             journal = col("source", "journal"), volume = col("volume"), issue = col("issue"),
             pages = ifelse(is.na(sp), NA_character_, ifelse(is.na(ep), sp, paste0(sp, "-", ep))),
             type = ifelse(type %in% c("book"), "book", ifelse(is.na(type) | type == "", NA_character_, "article")),
             unstructured = NA_character_, source = "Google Scholar", stringsAsFactors = FALSE)
}

scholar_from_ris <- function(lines) {
  tag <- substr(lines, 1, 2)
  val <- trimws(sub("^[A-Z0-9]{2}  - ?", "", lines))
  is_tag <- grepl("^[A-Z][A-Z0-9]  - ?", lines)
  rec <- cumsum(is_tag & tag == "TY")
  recs <- split(data.frame(tag = tag[is_tag], val = val[is_tag], stringsAsFactors = FALSE), rec[is_tag])
  if (!length(recs)) return(empty_refs())
  get <- function(r, tags) { v <- r$val[r$tag %in% tags & nzchar(r$val)]; if (length(v)) v[1] else NA_character_ }
  rows <- lapply(recs, function(r) {
    au <- r$val[r$tag %in% c("AU", "A1") & nzchar(r$val)]
    au <- ifelse(grepl(",", au), au, display_to_last_first(au))
    sp <- get(r, "SP"); ep <- get(r, "EP")
    ty <- get(r, "TY")
    data.frame(key = NA_character_, openalex_id = NA_character_,
               doi = normalise_doi(get(r, c("DO", "M3"))), pmid = NA_character_,
               title = get(r, c("TI", "T1")), authors = collapse_authors(au),
               first_author = if (length(au)) au[1] else NA_character_,
               year = suppressWarnings(as.integer(substr(get(r, c("PY", "Y1", "DA")), 1, 4))),
               journal = get(r, c("T2", "JO", "JF", "PB")), volume = get(r, "VL"),
               issue = get(r, "IS"),
               pages = if (is.na(sp)) NA_character_ else if (is.na(ep)) sp else paste0(sp, "-", ep),
               type = if (identical(ty, "BOOK")) "book" else if (identical(ty, "JOUR")) "article" else NA_character_,
               unstructured = NA_character_, source = "Google Scholar", stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}
