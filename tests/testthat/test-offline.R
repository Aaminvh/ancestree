test_that("DOIs are normalised and extracted", {
  expect_equal(normalise_doi("https://doi.org/10.1000/ABC.1."), "10.1000/abc.1")
  expect_equal(ancestree:::extract_doi("see doi:10.1136/bmj.n71 here"), "10.1136/bmj.n71")
  expect_true(is.na(normalise_doi("not a doi")))
})

test_that("as_seeds handles vectors and data frames", {
  s <- as_seeds(c("10.1136/bmj.n71", "Quantifying heterogeneity in a meta-analysis"))
  expect_equal(nrow(s), 2)
  expect_equal(s$doi[1], "10.1136/bmj.n71")
  expect_true(is.na(s$title[1]))
  expect_equal(s$title[2], "Quantifying heterogeneity in a meta-analysis")

  d <- as_seeds(data.frame(Title = c("A study", NA), DOI = c(NA, "10.1000/xyz"),
                           Authors = c("Smith J", NA), Year = c("2020", NA)))
  expect_equal(d$year[1], 2020L)
  expect_equal(d$author[1], "Smith J")
  expect_warning(as_seeds(data.frame(author = "Smith J", title = NA)), "neither")
})

test_that("RIS files are read", {
  f <- tempfile(fileext = ".ris")
  writeLines(c("TY  - JOUR", "AU  - Page, M. J.", "TI  - The PRISMA 2020 statement",
               "PY  - 2021", "DO  - 10.1136/bmj.n71", "ER  - ", "",
               "TY  - JOUR", "TI  - Another title", "ER  - "), f)
  s <- read_seeds(f)
  expect_equal(nrow(s), 2)
  expect_equal(s$doi[1], "10.1136/bmj.n71")
  expect_equal(s$title[2], "Another title")
})

test_that("name and title helpers work", {
  expect_equal(ancestree:::display_to_last_first("Jane A. Smith"), "Smith, Jane A.")
  expect_equal(ancestree:::display_to_last_first("Ludwig van Beethoven"), "van Beethoven, Ludwig")
  expect_equal(ancestree:::display_to_last_first("Standards for Reporting of Diagnostic Accuracy"),
               "Standards for Reporting of Diagnostic Accuracy,")
  expect_gt(ancestree:::title_similarity("The PRISMA 2020 statement.", "The PRISMA 2020 Statement"), 0.95)
  expect_lt(ancestree:::title_similarity("Cats", "Statistical misuse in dentistry"), 0.5)
})

test_that("exports produce valid files", {
  refs <- data.frame(ref_no = 1:2, n_citing_seeds = c(2L, 1L), citing_seeds = c("1; 2", "1"),
                     is_seed = c(FALSE, TRUE), authors = c("Smith, Jane; Doe, John", NA),
                     first_author = c("Smith, Jane", NA), year = c(2020L, NA),
                     title = c("A title", NA), journal = c("BMJ", NA), volume = c("1", NA),
                     issue = NA, pages = c("10-20", NA), doi = c("10.1/a", NA), pmid = NA,
                     openalex_id = c("W1", NA), type = c("article", NA),
                     unstructured = c(NA, "Some report, 2019."), source = c("OpenAlex", "Crossref (unstructured)"),
                     stringsAsFactors = FALSE)
  x <- structure(list(references = refs,
                      seeds = data.frame(seed_no = 1:2, matched_title = c("S1", "S2")),
                      links = data.frame(seed_no = c(1L, 2L, 1L), ref_no = c(1L, 1L, 2L),
                                         source = "OpenAlex")), class = "ancestree")
  ris <- tempfile(fileext = ".ris"); enw <- tempfile(fileext = ".enw")
  xl <- tempfile(fileext = ".xlsx")
  export_ris(x, ris); export_endnote(x, enw); export_excel(x, xl)
  r <- readLines(ris)
  expect_equal(sum(r == "ER  - "), 2)
  expect_true("AU  - Doe, John" %in% r)
  expect_true("SP  - 10" %in% r && "EP  - 20" %in% r)
  expect_true("TI  - Some report, 2019." %in% r)
  expect_true("TY  - GEN" %in% r)
  e <- readLines(enw)
  expect_true("%0 Journal Article" %in% e)
  expect_true("%R 10.1/a" %in% e)
  expect_gt(file.size(xl), 1000)
  expect_true("Column guide" %in% readxl::excel_sheets(xl))
  expect_equal(sum(grepl("^ER", readLines(export_ris(x, ris, include_seeds = FALSE)))), 1)
})

test_that("URL-encoded DOIs are decoded", {
  expect_equal(normalise_doi("10.1111%2Fj.1600-0528.1996.tb00811.x"), "10.1111/j.1600-0528.1996.tb00811.x")
})

test_that("references from different databases are matched", {
  pool <- ancestree:::empty_refs()[rep(NA_integer_, 3), ]
  pool$title <- c("Statistical techniques reported in pathology journals during 1983-1985",
                  "Reporting clinical trials in general surgical journals", NA)
  pool$year <- c(1987L, 1983L, NA)
  pool$doi <- c(NA, "10.1/x", NA)
  pool$unstructured <- c(NA, NA, "Cohen J. Statistical power analysis for the behavioral sciences. 2nd ed. Hillsdale: Erlbaum; 1988.")
  rec <- ancestree:::empty_refs()[NA_integer_, ]
  rec$title <- "Statistical techniques reported in pathology journals during 1983‐1985: the need for change"
  rec$year <- 1987L
  expect_equal(ancestree:::match_ref(rec, pool), 1L)                 # subtitle + unicode dash
  rec$title <- "Reporting Clinical Trials in General Surgical Journals"; rec$year <- 1985L
  expect_equal(ancestree:::match_ref(rec, pool), 2L)                 # year typo
  rec$title <- "Statistical Power Analysis for the Behavioral Sciences"; rec$year <- 1988L
  expect_equal(ancestree:::match_ref(rec, pool), 3L)                 # vs citation text
  rec$title <- "A totally different paper about caries"; rec$year <- 1990L
  expect_true(is.na(ancestree:::match_ref(rec, pool)))
})

test_that("gaps in publisher reference numbering are detected", {
  k <- paste0("10.1016/j.kint.2020.07.035_bib", c(1, 3:27, 29, 30))
  g <- ancestree:::key_gaps(k)
  expect_equal(g$max, 30)
  expect_equal(g$missing, c(2L, 28L))
  expect_equal(ancestree:::key_gaps(paste0("CR", 1:10))$missing, integer())
  expect_true(is.na(ancestree:::key_gaps(c("e_1_2_8_2_1", "e_1_2_8_3_1", "e_1_2_8_4_1"))$max))
  expect_true(is.na(ancestree:::key_gaps(paste0("bib", c(1, 50, 99)))$max))
})

test_that("references are listed in article order with missing numbers flagged", {
  refs <- ancestree:::empty_refs()[rep(NA_integer_, 3), ]
  refs$ref_no <- 1:3; refs$title <- c("C title", "A title", "B title")
  refs$authors <- c("Zed, A", "Ann, B", "Moe, C"); refs$source <- "Crossref"
  x <- structure(list(references = refs,
    seeds = data.frame(seed_no = 1L, matched_title = "S", missing_ref_numbers = "2"),
    links = data.frame(seed_no = 1L, ref_no = c(1L, 2L, 3L, 3L),
                       source = c("Crossref", "Crossref", "OpenAlex", "Crossref"),
                       position = c(3L, 1L, NA, 4L))), class = "ancestree")
  b <- references_by_article(x)
  expect_equal(b$ref_in_article, 1:4)
  expect_equal(b$title[c(1, 3, 4)], c("A title", "C title", "B title"))
  expect_match(b$note[2], "NOT IN ANY DATABASE")
})

test_that("chapters of one book keep their numbers and other versions are noted", {
  refs <- ancestree:::empty_refs()[rep(NA_integer_, 3), ]
  refs$ref_no <- 1:3
  refs$title <- c("Handbook of Missing Data Methodology", "A note on the required sample size of dose-finding methods",
                  "A note on the required sample size of dose-finding methods")
  refs$source <- c("Crossref", "Crossref", "OpenAlex")
  x <- structure(list(references = refs,
    seeds = data.frame(seed_no = 1L, matched_title = "S", missing_ref_numbers = NA),
    links = data.frame(seed_no = 1L, ref_no = c(1L, 1L, 2L, 3L), source = c("Crossref", "Crossref", "Crossref", "OpenAlex"),
                       position = c(1L, 3L, 2L, NA),
                       citation = c("Carlin. Chapter 12 of Handbook", "Fitzmaurice. Chapter 7 of Handbook", NA, NA))),
    class = "ancestree")
  b <- references_by_article(x)
  expect_equal(b$ref_in_article[1:3], 1:3)
  expect_equal(b$title[3], "Fitzmaurice. Chapter 7 of Handbook")
  expect_match(b$note[3], "same record")
  expect_match(b$note[4], "another version of ref. 2")
})

test_that("other versions are recognised but editions are kept apart", {
  pool <- ancestree:::empty_refs()[rep(NA_integer_, 2), ]
  pool$title <- c("CONSORT statement: extension to cluster randomised trials",
                  "Post-COVID Phenotypic Manifestations are Associated with New-Onset Psychiatric Disease")
  pool$year <- c(NA, 2023L)
  rec <- ancestree:::empty_refs()[NA_integer_, ]
  rec$title <- "Consort 2010 statement: extension to cluster randomised trials"; rec$year <- 2012L
  expect_true(is.na(ancestree:::version_match(rec, pool)))
  rec$title <- "Association of post-COVID phenotypic manifestations with new-onset psychiatric disease"; rec$year <- 2024L
  expect_equal(ancestree:::version_match(rec, pool), 2L)
})

test_that("a long rate-limit wait stops at once with a clear message", {
  httr2::local_mocked_responses(function(req)
    httr2::response(429, headers = list(`Retry-After` = "6000")))
  t0 <- Sys.time()
  expect_error(ancestree:::api_request("https://api.openalex.org/works"),
               "OpenAlex allowance", class = "ancestree_quota")
  expect_lt(as.numeric(Sys.time() - t0, units = "secs"), 5)
  expect_error(ancestree:::api_request("https://api.semanticscholar.org/x"), "limiting requests")
})

test_that("citing articles from several databases are merged", {
  pool <- ancestree:::empty_refs()[rep(NA_integer_, 2), ]
  pool$key <- c("W1", "W2"); pool$openalex_id <- pool$key
  pool$title <- c("Multiple imputation in nephrology research", "Missing data in dental trials")
  pool$year <- c(2022L, 2023L); pool$pmid <- c("111", NA); pool$doi <- c(NA, "10.1000/abc")
  recs <- ancestree:::empty_refs()[rep(NA_integer_, 3), ]
  recs$pmid <- c("111", NA, NA)
  recs$title <- c("x", "Missing Data in Dental Trials.", "A brand new citing paper")
  recs$year <- c(2022L, 2023L, 2024L)
  m <- ancestree:::merge_into(recs, pool, c("W1", "W2"))
  expect_equal(m$keys[1:2], c("W1", "W2"))
  expect_equal(nrow(m$pool), 3)
})

test_that("RIS export combines backward and forward records", {
  refs <- ancestree:::empty_refs_out()[NA_integer_, ]
  refs$ref_no <- 1L; refs$n_citing_seeds <- 1L; refs$citing_seeds <- "1"; refs$is_seed <- FALSE
  refs$title <- "A reference"; refs$doi <- "10.1000/ref"
  ci <- data.frame(cit_no = 1:2, n_cited_seeds = c(2L, 1L), cited_seeds = c("1; 2", "1"), is_seed = FALSE,
                   authors = "Doe, J", first_author = "Doe, J", year = 2024L,
                   title = c("A citing paper", "The reference again"), journal = NA, volume = NA,
                   issue = NA, pages = NA, doi = c("10.1000/cit", "10.1000/ref"), pmid = NA,
                   openalex_id = NA, type = "article", source = "OpenAlex", stringsAsFactors = FALSE)
  x <- structure(list(references = refs, seeds = data.frame(seed_no = 1:2, matched_title = c("S1", "S2")),
                      links = ancestree:::empty_links_out(), citations = ci,
                      citation_links = data.frame(seed_no = 1L, cit_no = 1L, source = "OpenAlex")),
                 class = "ancestree")
  f <- tempfile(fileext = ".ris"); export_ris(x, f); r <- readLines(f)
  expect_equal(sum(r == "ER  - "), 2)
  expect_true("KW  - ancestree forward" %in% r)
  expect_true(any(grepl("cites 2 of your seed", r)))
  xl <- tempfile(fileext = ".xlsx"); export_excel(x, xl)
  expect_true(all(c("Citing articles", "Citation links", "Column guide") %in% readxl::excel_sheets(xl)))
})

test_that("Publish or Perish exports (CSV and RIS) are read", {
  d <- tempfile(); dir.create(d)
  csv <- file.path(d, "2 cited by.csv")
  writeLines(c('Cites,Authors,Title,Year,Source,Publisher,ArticleURL,DOI,Type,StartPage,EndPage',
               '12,"J Smith, A Brown",A long study of oral health outcomes in adults across Europe and …,2021,BMC Oral Health,Springer,,10.1186/abc,,10,20',
               '0,"K Lee",Some thesis,2023,,,,,,,'), csv)
  ris <- file.path(d, "notes.ris")
  writeLines(c("TY  - JOUR", "AU  - Smith, John", "TI  - Another paper", "PY  - 2022",
               "T2  - J Dent", "DO  - 10.1000/xyz", "ER  - ", "",
               "TY  - BOOK", "AU  - Jane Doe", "TI  - A book", "PY  - 2020", "ER  - "), ris)
  s <- read_scholar(c(csv, ris))
  expect_equal(nrow(s), 4)
  expect_equal(s$seed_no, c(2L, 2L, NA, NA))
  expect_equal(s$authors[1], "Smith, J; Brown, A")
  expect_false(grepl("\u2026", s$title[1]))
  expect_equal(s$doi[c(1, 3)], c("10.1186/abc", "10.1000/xyz"))
  expect_equal(s$pages[1], "10-20")
  expect_equal(s$first_author[4], "Doe, Jane")
  expect_equal(s$type[3:4], c("article", "book"))
  expect_true(all(s$source == "Google Scholar"))
  expect_error(read_scholar(file.path(d, "x.xlsx")), "CSV or RIS")
})

test_that("truncated Google Scholar titles merge with the database record", {
  pool <- ancestree:::empty_refs()
  pool[1, "key"] <- "W1"; pool$title[1] <- "A long study of oral health outcomes in adults across Europe and Asia"
  pool$year[1] <- 2021L
  g <- ancestree:::empty_refs()
  g[1, "title"] <- "A long study of oral health outcomes in adults across Europe and"; g$year[1] <- 2021L
  g[2, "title"] <- "Something else entirely"; g$year[2] <- 2020L
  m <- ancestree:::merge_into(g, pool, "W1")
  expect_equal(m$keys[1], "W1")
  expect_equal(nrow(m$pool), 2)
})
