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

  d <- as_seeds(data.frame(Title = c("A study", NA), DOI = c(NA, "10.1/xyz"),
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
  expect_equal(sum(grepl("^ER", readLines(export_ris(x, ris, include_seeds = FALSE)))), 1)
})
