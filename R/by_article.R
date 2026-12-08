#' Reference lists in the order of each article
#'
#' Lists every seed article's references in the order they are numbered in
#' that article (reference 1, 2, 3, ...). Numbers that the publisher left out
#' of every database are included as flagged rows
#' (`note = "NOT IN ANY DATABASE - check the article's PDF"`), so you can see
#' exactly which references to add by hand. Several references that point to
#' the same work (e.g. chapters of one book sharing the book's DOI) each keep
#' their own number. References found only in a database that does not record
#' the order (OpenAlex) are listed after the numbered ones; when they look
#' like another version of a numbered reference (preprint vs published paper,
#' book vs chapter, duplicate database record) this is noted.
#'
#' @param x Result of [trace_references()].
#' @param seeds Optional seed numbers to include (default: all).
#' @return A data frame with one row per (seed article, reference number).
#' @examples
#' \dontrun{
#' res <- trace_references("10.1016/j.kint.2020.07.035")
#' references_by_article(res)
#' }
#' @export
references_by_article <- function(x, seeds = NULL) {
  stopifnot(inherits(x, "ancestree"))
  s <- x$seeds; refs <- x$references; links <- x$links
  if (is.null(links$position)) links$position <- NA_integer_
  if (is.null(links$citation)) links$citation <- NA_character_
  if (is.null(seeds)) seeds <- s$seed_no
  cols <- c("authors", "year", "title", "journal", "volume", "pages", "doi", "type")
  missing_note <- "NOT IN ANY DATABASE - check the article's PDF"

  out <- lapply(seeds, function(sn) {
    l <- links[links$seed_no == sn, , drop = FALSE]
    m <- s$missing_ref_numbers[s$seed_no == sn]
    m <- if (is.null(m) || !length(m) || is.na(m)) integer() else as.integer(strsplit(m, ",\\s*")[[1]])
    if (!nrow(l) && !length(m)) return(NULL)
    # numbering: Crossref (publisher numbering) if the article has it,
    # otherwise the Europe PMC order
    pref <- if (any(l$source == "Crossref" & !is.na(l$position))) "Crossref" else "Europe PMC"
    lp <- l[l$source == pref & !is.na(l$position), , drop = FALSE]
    lp <- lp[!duplicated(lp$position), , drop = FALSE]
    numbered <- data.frame(ref_in_article = lp$position, ref_no = lp$ref_no,
                           citation = lp$citation, stringsAsFactors = FALSE)
    rest <- setdiff(unique(l$ref_no), numbered$ref_no)
    unnum <- data.frame(ref_in_article = rep(NA_integer_, length(rest)), ref_no = rest,
                        citation = rep(NA_character_, length(rest)), stringsAsFactors = FALSE)
    d <- rbind(numbered, unnum)
    r <- refs[match(d$ref_no, refs$ref_no), , drop = FALSE]
    d <- data.frame(seed_no = rep(sn, nrow(d)), d, r[, cols], found_in = r$source,
                    note = rep("", nrow(d)), stringsAsFactors = FALSE)
    d$title <- ifelse(is.na(d$title), r$unstructured, d$title)

    # several numbers pointing to one record (e.g. chapters of one book)
    dup <- !is.na(d$ref_in_article) & d$ref_no %in% d$ref_no[duplicated(d$ref_no) & !is.na(d$ref_in_article)]
    for (i in which(dup)) {
      first <- min(d$ref_in_article[dup & d$ref_no == d$ref_no[i]])
      if (d$ref_in_article[i] == first) next
      if (!is.na(d$citation[i])) d$title[i] <- d$citation[i]
      d$note[i] <- sprintf("same record (DOI) as ref. %d - e.g. another chapter of the same book", first)
    }

    # unnumbered references: probably another version of a numbered one?
    un <- which(is.na(d$ref_in_article))
    nb <- which(!is.na(d$ref_in_article))
    for (i in un) {
      d$note[i] <- "not in the article's numbered list (found only in OpenAlex)"
      if (!length(nb) || is.na(d$title[i])) next
      txt <- paste(ifelse(is.na(d$title[nb]), "", d$title[nb]),
                   ifelse(is.na(d$citation[nb]), "", d$citation[nb]))
      sim <- vapply(d$title[nb], function(t) title_similarity(d$title[i], t), numeric(1))
      cov1 <- coverage_many_citations(d$title[i], txt)            # its title within their text
      cov2 <- coverage_many_titles(d$title[i], d$title[nb])        # their title within its title
      score <- pmax(sim, cov1, cov2, na.rm = TRUE)
      k <- which.max(score)
      if (length(k) && score[k] >= 0.7)
        d$note[i] <- sprintf("probably another version of ref. %d (e.g. preprint vs published, book vs chapter, duplicate record)",
                             d$ref_in_article[nb[k]])
    }

    miss <- setdiff(m, d$ref_in_article)
    if (length(miss)) {
      mr <- d[rep(NA_integer_, length(miss)), , drop = FALSE]
      mr$seed_no <- sn; mr$ref_in_article <- miss; mr$note <- missing_note
      d <- rbind(d, mr)
    }
    d[order(is.na(d$ref_in_article), d$ref_in_article, d$authors, na.last = TRUE), , drop = FALSE]
  })
  out <- do.call(rbind, out[!vapply(out, is.null, logical(1))])
  if (is.null(out)) return(data.frame())
  out$seed_title <- s$matched_title[match(out$seed_no, s$seed_no)]
  out <- out[, c("seed_no", "seed_title", "ref_in_article", "ref_no", cols, "found_in", "note")]
  rownames(out) <- NULL
  out
}
