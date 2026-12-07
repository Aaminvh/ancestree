`%||%` <- function(x, y) if (is.null(x) || length(x) == 0) y else x

# NA_character_ for NULL / empty values, otherwise a length-1 string
as_chr1 <- function(x) {
  if (is.null(x) || length(x) == 0) return(NA_character_)
  x <- unlist(x, use.names = FALSE)
  if (length(x) == 0 || all(is.na(x))) return(NA_character_)
  x <- as.character(x[[1]])
  if (!nzchar(trimws(x))) NA_character_ else trimws(x)
}

is_blank <- function(x) is.na(x) | !nzchar(trimws(ifelse(is.na(x), "", x)))

blank_to_na <- function(x) {
  x <- as.character(x)
  x[is_blank(x)] <- NA_character_
  trimws(x)
}

#' Normalise DOIs
#'
#' Strips URL prefixes (`https://doi.org/`, `dx.doi.org`), `doi:` labels,
#' whitespace and trailing punctuation, and converts to lower case.
#'
#' @param x Character vector of DOIs in any common format.
#' @return Character vector of bare, lower-case DOIs (`NA` where no DOI found).
#' @examples
#' normalise_doi(c("https://doi.org/10.1000/ABC.123", "doi: 10.1000/xyz."))
#' @export
normalise_doi <- function(x) {
  x <- trimws(tolower(as.character(x)))
  enc <- !is.na(x) & grepl("%[0-9a-f]{2}", x)          # Crossref sometimes URL-encodes
  x[enc] <- vapply(x[enc], utils::URLdecode, character(1), USE.NAMES = FALSE)
  x <- sub("^(https?://)?(dx\\.)?doi\\.org/", "", x)
  x <- sub("^doi:\\s*", "", x)
  x <- sub("[\\.,;\\s]+$", "", x, perl = TRUE)
  x[!grepl("^10\\.\\d{4,9}/\\S+$", x, perl = TRUE)] <- NA_character_
  x
}

# First DOI found anywhere in each string (NA when none)
extract_doi <- function(x) {
  x <- as.character(x)
  m <- regexpr("10\\.\\d{4,9}/[^\\s\"<>{}]+", x, perl = TRUE)
  out <- rep(NA_character_, length(x))
  hit <- !is.na(m) & m > 0
  out[hit] <- regmatches(x, m)
  normalise_doi(out)
}

# Lower-case, ASCII-ish, punctuation-free version of a title for matching
norm_text <- function(x) {
  x <- as.character(x)
  x <- gsub("[‐-―−]", "-", x)          # unicode dashes
  x <- iconv(x, to = "ASCII//TRANSLIT", sub = " ")
  x <- tolower(gsub("<[^>]+>", " ", x))
  x <- gsub("[^a-z0-9 ]+", " ", x)
  trimws(gsub("\\s+", " ", x))
}

# Similarity in [0, 1] between two titles (normalised edit distance)
title_similarity <- function(a, b) {
  a <- norm_text(a); b <- norm_text(b)
  if (is.na(a) || is.na(b) || !nzchar(a) || !nzchar(b)) return(0)
  d <- utils::adist(a, b)[1, 1]
  1 - d / max(nchar(a), nchar(b))
}

# Share of the candidate title's words that appear in a free-text citation
title_coverage <- function(citation, title) {
  tw <- strsplit(norm_text(title), " ", fixed = TRUE)[[1]]
  tw <- tw[nchar(tw) > 2]
  if (length(tw) < 3) return(0)          # too short to match safely
  cw <- strsplit(norm_text(citation), " ", fixed = TRUE)[[1]]
  mean(tw %in% cw)
}

# "Jane A. Smith" -> "Smith, Jane A."
display_to_last_first <- function(x) {
  vapply(x, function(n) {
    if (is.na(n) || !nzchar(n)) return(NA_character_)
    if (grepl(",", n, fixed = TRUE)) return(trimws(n))
    parts <- strsplit(trimws(n), "\\s+")[[1]]
    # Corporate / group authors: keep whole, trailing comma = EndNote convention
    if (length(parts) > 4 || grepl(paste0("\\b(group|collaborat\\w*|consortium|committee|",
        "standards?|initiative|organi[sz]ation|association|society|network|working|",
        "investigators|team|council|institute|agency|department|ministry|panel|",
        "taskforce|task force|foundation|world|national|centre|center)\\b"),
        tolower(n), perl = TRUE)) return(paste0(trimws(n), ","))
    if (length(parts) < 2) return(n)
    # keep lower-case particles (van, de, da, von...) with the surname
    i <- length(parts)
    while (i > 2 && grepl("^(van|von|de|da|del|der|di|du|la|le|dos|das|ten|ter)$",
                          parts[i - 1])) i <- i - 1
    paste0(paste(parts[i:length(parts)], collapse = " "), ", ",
           paste(parts[seq_len(i - 1)], collapse = " "))
  }, character(1), USE.NAMES = FALSE)
}

surname_of <- function(x) {
  x <- as.character(x)
  out <- ifelse(grepl(",", x, fixed = TRUE), sub(",.*$", "", x),
                sub("^.*\\s", "", trimws(x)))
  norm_text(out)
}

collapse_authors <- function(x, sep = "; ") {
  x <- x[!is.na(x) & nzchar(x)]
  if (!length(x)) NA_character_ else paste(x, collapse = sep)
}

notify <- function(progress, value, detail) {
  if (is.function(progress)) progress(value, detail)
  invisible(NULL)
}

console_progress <- function(value, detail) message(sprintf("[%3.0f%%] %s", 100 * value, detail))
