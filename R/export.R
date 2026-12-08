#' Export results to Excel
#'
#' Writes a workbook with three sheets: `References` (one row per unique
#' reference, with how many seed articles cite it), `Seed articles` (how
#' each input was identified - check rows whose status starts with "check")
#' and `Links` (which seed cites which reference).
#'
#' @param x Result of [trace_references()].
#' @param path Output `.xlsx` path.
#' @return `path`, invisibly.
#' @export
export_excel <- function(x, path) {
  stopifnot(inherits(x, "ancestree"))
  doi_link <- function(d) ifelse(is.na(d), NA_character_, paste0("https://doi.org/", d))
  seeds <- x$seeds
  sheets <- list()
  refs <- x$references
  if (!is.null(refs) && nrow(refs)) {
    refs$doi_link <- doi_link(refs$doi)
    links <- x$links
    links$seed_title <- seeds$matched_title[match(links$seed_no, seeds$seed_no)]
    links$ref_title <- ifelse(is.na(refs$title), refs$unstructured, refs$title)[match(links$ref_no, refs$ref_no)]
    sheets$References <- refs
    sheets$`By article (ref order)` <- references_by_article(x)
  }
  ci <- x$citations
  if (!is.null(ci)) {
    ci$doi_link <- doi_link(ci$doi)
    cl <- x$citation_links
    cl$seed_title <- seeds$matched_title[match(cl$seed_no, seeds$seed_no)]
    cl$citing_title <- ci$title[match(cl$cit_no, ci$cit_no)]
    sheets$`Citing articles` <- ci
  }
  sheets$`Seed articles` <- seeds
  if (!is.null(refs) && nrow(refs)) sheets$Links <- links
  if (!is.null(ci)) sheets$`Citation links` <- cl
  g <- column_guide()
  sheets$`Column guide` <- g[g$sheet %in% c("All sheets", names(sheets)), , drop = FALSE]
  writexl::write_xlsx(sheets, path = path)
  invisible(path)
}

#' Export references for EndNote (RIS format)
#'
#' RIS is imported by EndNote (File > Import > File, import option
#' "Reference Manager (RIS)"), Zotero, Mendeley, Rayyan and Covidence.
#' The number of citing seed articles is stored in the Notes field and the
#' seed numbers in the Label field, so you can sort and group in EndNote.
#'
#' @param x Result of [trace_references()] (or its `references` data frame).
#' @param path Output `.ris` path.
#' @param include_seeds Include references that are already seed articles?
#' @return `path`, invisibly.
#' @export
export_ris <- function(x, path, include_seeds = TRUE) {
  refs <- export_refs(x, include_seeds)
  recs <- vapply(seq_len(nrow(refs)), function(i) {
    r <- refs[i, ]
    lines <- c(
      tag("TY", ris_type(r$type)),
      tag("AU", split_authors(r$authors)),
      tag("TI", title_or_unstructured(r)),
      tag("PY", r$year),
      tag(if (ris_type(r$type) == "BOOK") "PB" else "T2", r$journal),
      tag("JO", if (ris_type(r$type) == "JOUR") r$journal),
      tag("VL", r$volume), tag("IS", r$issue),
      tag("SP", page_part(r$pages, 1)), tag("EP", page_part(r$pages, 2)),
      tag("DO", r$doi),
      tag("UR", if (!is.na(r$doi)) paste0("https://doi.org/", r$doi)),
      tag("AN", r$pmid),
      tag("LB", rec_label(r)),
      tag("KW", paste0("ancestree ", r$direction %||% "backward")),
      tag("N1", ref_note(r)),
      tag("DB", r$source),
      "ER  - ", "")
    paste(lines, collapse = "\r\n")
  }, character(1))
  write_utf8(recs, path)
}

#' Export references in EndNote tagged format (.enw)
#'
#' The `.enw` file opens directly in EndNote (double-click, or File > Import >
#' File with import option "EndNote Import").
#'
#' @inheritParams export_ris
#' @param path Output `.enw` path.
#' @return `path`, invisibly.
#' @export
export_endnote <- function(x, path, include_seeds = TRUE) {
  refs <- export_refs(x, include_seeds)
  recs <- vapply(seq_len(nrow(refs)), function(i) {
    r <- refs[i, ]
    ty <- enw_type(r$type)
    lines <- c(
      tag("%0", ty, sep = " "),
      tag("%A", split_authors(r$authors), sep = " "),
      tag("%T", title_or_unstructured(r), sep = " "),
      tag("%D", r$year, sep = " "),
      tag(if (ty == "Book") "%I" else if (ty == "Journal Article") "%J" else "%B", r$journal, sep = " "),
      tag("%V", r$volume, sep = " "), tag("%N", r$issue, sep = " "),
      tag("%P", r$pages, sep = " "), tag("%R", r$doi, sep = " "),
      tag("%U", if (!is.na(r$doi)) paste0("https://doi.org/", r$doi), sep = " "),
      tag("%M", r$pmid, sep = " "),
      tag("%F", rec_label(r), sep = " "),
      tag("%K", paste0("ancestree ", r$direction %||% "backward"), sep = " "),
      tag("%Z", ref_note(r), sep = " "),
      tag("%W", r$source, sep = " "),
      "")
    paste(lines, collapse = "\r\n")
  }, character(1))
  write_utf8(recs, path)
}

#' Write every output file at once
#'
#' @param x Result of [trace_references()].
#' @param stem Path and file name without extension, e.g. `"output/refs"`.
#' @param formats Any of `"xlsx"`, `"ris"`, `"enw"`.
#' @return Character vector of written paths, invisibly.
#' @export
write_all <- function(x, stem, formats = c("xlsx", "ris", "enw")) {
  formats <- match.arg(formats, several.ok = TRUE)
  out <- character()
  if ("xlsx" %in% formats) out <- c(out, export_excel(x, paste0(stem, ".xlsx")))
  if ("ris" %in% formats) out <- c(out, export_ris(x, paste0(stem, ".ris")))
  if ("enw" %in% formats) out <- c(out, export_endnote(x, paste0(stem, ".enw")))
  message("Written: ", paste(out, collapse = ", "))
  invisible(out)
}

# ---- helpers -----------------------------------------------------------------

# References (backward) and citing articles (forward) as one table for
# RIS / EndNote; a work found in both directions appears once.
export_refs <- function(x, include_seeds) {
  refs <- if (inherits(x, "ancestree")) x$references else x
  if (is.null(refs)) refs <- empty_refs_out()
  refs$direction <- rep("backward", nrow(refs))
  ci <- if (inherits(x, "ancestree")) x$citations else NULL
  if (!is.null(ci) && nrow(ci)) {
    both <- (!is.na(ci$openalex_id) & ci$openalex_id %in% refs$openalex_id) |
            (!is.na(ci$doi) & ci$doi %in% refs$doi)
    ci <- ci[!both, , drop = FALSE]
    add <- data.frame(ref_no = NA_integer_, n_citing_seeds = NA_integer_, citing_seeds = NA_character_,
                      ci[, c("is_seed", "authors", "first_author", "year", "title", "journal", "volume",
                             "issue", "pages", "doi", "pmid", "openalex_id", "type")],
                      unstructured = NA_character_, other_versions = NA_character_,
                      source = ci$source, direction = "forward",
                      n_cited_seeds = ci$n_cited_seeds, cited_seeds = ci$cited_seeds,
                      stringsAsFactors = FALSE)
    refs$n_cited_seeds <- NA_integer_; refs$cited_seeds <- NA_character_
    refs <- rbind(refs, add[, names(refs)])
  }
  if (!include_seeds && "is_seed" %in% names(refs)) refs <- refs[!refs$is_seed %in% TRUE, , drop = FALSE]
  refs
}

tag <- function(code, value, sep = "  - ") {
  value <- as.character(unlist(value))
  value <- value[!is.na(value) & nzchar(trimws(value)) & !value %in% c("seeds: NA", "cites seeds: NA")]
  if (!length(value)) return(character())
  value <- gsub("[\r\n]+", " ", value)
  paste0(code, sep, value)
}

split_authors <- function(a) if (is.na(a)) character() else trimws(strsplit(a, ";", fixed = TRUE)[[1]])

title_or_unstructured <- function(r) if (!is.na(r$title)) r$title else r$unstructured

page_part <- function(p, k) {
  if (is.na(p)) return(NA_character_)
  parts <- strsplit(p, "[-–]")[[1]]
  if (length(parts) >= k) trimws(parts[k]) else NA_character_
}

rec_label <- function(r) {
  if (identical(r$direction, "forward")) paste0("cites seeds: ", r$cited_seeds)
  else paste0("seeds: ", r$citing_seeds)
}

ref_note <- function(r) {
  if (identical(r$direction, "forward"))
    return(paste0("Forward citation search (ancestree): cites ", r$n_cited_seeds,
                  " of your seed article(s) (", r$cited_seeds, ")",
                  if (isTRUE(r$is_seed)) "; ALREADY IN SEED LIST" else ""))
  n <- r$n_citing_seeds %||% NA
  paste0("Backward citation search (ancestree): cited by ", n, " seed article(s)",
         if (isTRUE(r$is_seed)) "; ALREADY IN SEED LIST" else "",
         if (!is.na(r$unstructured) && !is.na(r$title)) paste0("; Original citation: ", r$unstructured) else "",
         if (!is.na(r$other_versions %||% NA)) paste0("; Other version: ", r$other_versions) else "")
}

ris_type <- function(t) {
  if (length(t) == 0 || is.na(t)) t <- ""
  switch(t, article = "JOUR", review = "JOUR", letter = "JOUR", editorial = "JOUR",
         erratum = "JOUR", preprint = "JOUR", book = "BOOK", `book-chapter` = "CHAP",
         dissertation = "THES", report = "RPRT", dataset = "DATA",
         `proceedings-article` = "CPAPER", standard = "STAND", "GEN")
}

enw_type <- function(t) {
  if (length(t) == 0 || is.na(t)) t <- ""
  switch(t, article = , review = , letter = , editorial = , erratum = ,
         preprint = "Journal Article", book = "Book", `book-chapter` = "Book Section",
         dissertation = "Thesis", report = "Report", dataset = "Dataset",
         `proceedings-article` = "Conference Proceedings", "Generic")
}

write_utf8 <- function(lines, path) {
  con <- file(path, open = "wb")
  on.exit(close(con))
  writeBin(charToRaw(enc2utf8(paste(lines, collapse = "\r\n"))), con)
  invisible(path)
}
