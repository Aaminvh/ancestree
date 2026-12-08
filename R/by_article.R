#' Reference lists in the order of each article
#'
#' Lists every seed article's references in the order they are numbered in
#' that article (reference 1, 2, 3, ...). Numbers that the publisher left out
#' of every database are included as flagged rows
#' (`note = "NOT IN ANY DATABASE - check the article's PDF"`), so you can see
#' exactly which references to add by hand. References found only in a
#' database that does not record the order (e.g. OpenAlex) are listed after
#' the numbered ones.
#'
#' @param x Result of [trace_references()].
#' @param seeds Optional seed numbers to include (default: all).
#' @return A data frame with one row per (seed article, reference).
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
  if (is.null(seeds)) seeds <- s$seed_no
  cols <- c("authors", "year", "title", "journal", "volume", "pages", "doi", "type")
  out <- lapply(seeds, function(sn) {
    l <- links[links$seed_no == sn, , drop = FALSE]
    if (!nrow(l)) {
      m <- s$missing_ref_numbers[s$seed_no == sn]
      if (is.null(m) || is.na(m)) return(NULL)
    }
    # one position per reference: Crossref (publisher numbering) if the
    # article has it, otherwise Europe PMC order
    pref <- if (any(l$source == "Crossref" & !is.na(l$position))) "Crossref" else "Europe PMC"
    lp <- l[l$source == pref & !is.na(l$position), , drop = FALSE]
    ref_nos <- unique(l$ref_no)
    pos <- vapply(ref_nos, function(r) {
      p <- lp$position[lp$ref_no == r]; if (length(p)) min(p) else NA_integer_
    }, integer(1))
    r <- refs[match(ref_nos, refs$ref_no), , drop = FALSE]
    d <- data.frame(seed_no = sn, ref_in_article = pos, ref_no = ref_nos,
                    r[, cols], stringsAsFactors = FALSE)
    d$title <- ifelse(is.na(d$title), r$unstructured, d$title)
    d$found_in <- r$source
    d$note <- ifelse(is.na(pos), "number not known (found only in a database without order)", "")
    m <- s$missing_ref_numbers[s$seed_no == sn]
    if (!is.null(m) && !is.na(m)) {
      miss <- as.integer(strsplit(m, ",\\s*")[[1]])
      miss <- setdiff(miss, pos)
      if (length(miss)) {
        mr <- d[rep(NA_integer_, length(miss)), , drop = FALSE]
        mr$seed_no <- sn; mr$ref_in_article <- miss
        mr$note <- "NOT IN ANY DATABASE - check the article's PDF"
        d <- rbind(d, mr)
      }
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
