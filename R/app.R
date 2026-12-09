#' Launch the ancestree web app locally
#'
#' Opens the point-and-click interface in your browser. Paste or upload your
#' list of articles, press *Trace references*, review the results and
#' download Excel / EndNote files.
#'
#' @param ... Passed to [shiny::runApp()] (e.g. `port`, `launch.browser`).
#' @export
run_app <- function(...) {
  shiny::runApp(ancestree_app(), ...)
}

#' The ancestree Shiny application object
#'
#' Returns a [shiny::shinyApp()] object; use this in an `app.R` file to
#' deploy the app on a server (shinyapps.io, Posit Connect, Shiny Server or
#' Docker) so that anyone can use it from a web browser.
#'
#' @return A `shiny.appobj`.
#' @export
ancestree_app <- function() {
  for (p in c("shiny", "bslib"))
    if (!requireNamespace(p, quietly = TRUE))
      stop("Install the '", p, "' package to use the web app.", call. = FALSE)
  has_dt <- requireNamespace("DT", quietly = TRUE)
  table_out <- if (has_dt) DT::DTOutput else shiny::tableOutput

  example <- paste(
    "10.1136/bmj.n71",
    "Preferred reporting items for systematic reviews and meta-analyses: the PRISMA statement",
    "Higgins JP, Thompson SG. Quantifying heterogeneity in a meta-analysis. Stat Med 2002;21:1539-58.",
    sep = "\n")

  ui <- bslib::page_sidebar(
    title = shiny::div(shiny::strong("ancestree"),
                       shiny::span(" – trace the references and citations of your articles",
                                   style = "font-weight:300;font-size:0.9em;")),
    theme = bslib::bs_theme(version = 5, primary = "#2E7D5B"),
    sidebar = bslib::sidebar(
      width = 380,
      shiny::textAreaInput("seeds_text", "Articles (one per line: DOI, title or full citation)",
                           rows = 9, placeholder = example),
      shiny::fileInput("seeds_file", "…or upload a file",
                       accept = c(".ris", ".txt", ".csv", ".xlsx", ".xls"),
                       placeholder = "RIS (EndNote export), CSV, Excel, TXT"),
      shiny::helpText("CSV/Excel: columns named doi, title, author, year. ",
                      "RIS: export your included studies from EndNote as RIS."),
      shiny::radioButtons("direction", "Search for",
        choices = c("References in my articles (backward)" = "backward",
                    "Articles that cite my articles (forward)" = "forward",
                    "Both" = "both"),
        selected = "backward"),
      shiny::conditionalPanel(
        "input.direction != 'backward'",
        shiny::fileInput("scholar_files", "Optional: Google Scholar 'Cited by' results",
                         multiple = TRUE, accept = c(".csv", ".ris", ".txt"),
                         placeholder = "CSV / RIS from Publish or Perish"),
        shiny::helpText("Export each article's Google Scholar 'Cited by' list with the free program ",
                        shiny::a("Publish or Perish", href = "https://harzing.com/resources/publish-or-perish",
                                 target = "_blank"),
                        " (Save Results as CSV or RIS). Start each file name with the article's number ",
                        "(its line in your list), e.g. '2 cited by.csv'.")),
      shiny::textInput("mailto", "Your e-mail (optional, faster API access)",
                       value = getOption("ancestree.mailto", "")),
      bslib::accordion(open = FALSE, bslib::accordion_panel(
        "Advanced options",
        shiny::sliderInput("min_score", "Minimum title match score", 0.5, 1, 0.8, 0.05),
        shiny::checkboxGroupInput("sources", "Databases to search",
          choices = c("OpenAlex" = "openalex", "Crossref" = "crossref",
                      "Europe PMC" = "europepmc", "Semantic Scholar" = "semanticscholar"),
          selected = all_sources),
        shiny::checkboxInput("resolve_unstructured",
          "Look up DOIs for citations without one (slower, better EndNote records)", FALSE),
        shiny::numericInput("max_cit", "Forward search: maximum citing articles per article",
                            2000, min = 100, max = 10000, step = 100),
        shiny::checkboxInput("s2_forward",
          "Forward search: also search Semantic Scholar (adds preprints, slower)", FALSE),
        shiny::checkboxInput("drop_seeds", "Remove articles already in my list", FALSE),
        shiny::passwordInput("api_key", "OpenAlex API key (optional)")
      )),
      shiny::actionButton("go", "Search", class = "btn-primary btn-lg w-100",
                          icon = shiny::icon("diagram-project")),
      shiny::actionLink("load_example", "Load an example")
    ),
    bslib::layout_columns(
      fill = FALSE,
      bslib::value_box("Articles identified", shiny::textOutput("vb_seeds"),
                       showcase = shiny::icon("file-lines")),
      bslib::value_box("Unique references", shiny::textOutput("vb_refs"),
                       shiny::textOutput("vb_refs_missing"),
                       showcase = shiny::icon("book")),
      bslib::value_box("Complete reference lists", shiny::textOutput("vb_complete"),
                       showcase = shiny::icon("list-check")),
      bslib::value_box("Cited by ≥ 2 articles", shiny::textOutput("vb_multi"),
                       showcase = shiny::icon("link")),
      bslib::value_box("Citing articles", shiny::textOutput("vb_cit"),
                       shiny::textOutput("vb_cit_multi"),
                       showcase = shiny::icon("arrow-right-to-bracket"))
    ),
    bslib::card(
      bslib::card_header(
        class = "d-flex justify-content-between align-items-center flex-wrap gap-2",
        "Results",
        shiny::div(
          shiny::downloadButton("dl_xlsx", "Excel", class = "btn-sm btn-outline-success"),
          shiny::downloadButton("dl_ris", "EndNote / RIS", class = "btn-sm btn-outline-primary"),
          shiny::downloadButton("dl_enw", "EndNote (.enw)", class = "btn-sm btn-outline-primary"))),
      bslib::navset_underline(
        id = "result_tabs",
        bslib::nav_panel("References", value = "refs",
          shiny::uiOutput("missing_note"),
          shiny::radioButtons("ref_order", NULL, inline = TRUE,
            choices = c("Most cited first" = "cited", "Alphabetical" = "alpha",
                        "By article (reference number)" = "article")),
          table_out("tbl_refs")),
        bslib::nav_panel("Citing articles", value = "cits",
          shiny::uiOutput("cit_note"),
          table_out("tbl_cits")),
        bslib::nav_panel("Seed articles", shiny::uiOutput("seed_note"), table_out("tbl_seeds")),
        bslib::nav_panel("How it works", shiny::markdown(app_help_text())))
    )
  )

  server <- function(input, output, session) {
    result <- shiny::reactiveVal(NULL)

    shiny::observeEvent(input$load_example, {
      shiny::updateTextAreaInput(session, "seeds_text", value = example)
    })

    seeds_input <- shiny::reactive({
      if (!is.null(input$seeds_file)) {
        f <- input$seeds_file
        tmp <- file.path(dirname(f$datapath), f$name)
        file.copy(f$datapath, tmp, overwrite = TRUE)
        return(read_seeds(tmp))
      }
      lines <- strsplit(input$seeds_text %||% "", "\n", fixed = TRUE)[[1]]
      lines <- trimws(lines[nzchar(trimws(lines))])
      if (!length(lines)) return(NULL)
      as_seeds(lines)
    })

    shiny::observeEvent(input$go, {
      seeds <- tryCatch(seeds_input(), error = function(e) {
        shiny::showNotification(conditionMessage(e), type = "error"); NULL })
      if (is.null(seeds) || !nrow(seeds)) {
        shiny::showNotification("Please paste or upload at least one article.", type = "warning")
        return()
      }
      if (nrow(seeds) > 500) {
        shiny::showNotification("Please run at most 500 articles at a time.", type = "warning")
        return()
      }
      scholar <- NULL
      if (!is.null(input$scholar_files) && (input$direction %||% "backward") != "backward") {
        scholar <- tryCatch(read_scholar(input$scholar_files$datapath, name = input$scholar_files$name),
          error = function(e) { shiny::showNotification(conditionMessage(e), type = "error"); NULL })
        if (!is.null(scholar) && anyNA(scholar$seed_no) && nrow(seeds) > 1)
          shiny::showNotification(paste("Some Google Scholar file names do not start with an article number;",
            "their records are matched to the database results but cannot be linked to a specific article."),
            type = "warning", duration = 15)
      }
      res <- shiny::withProgress(message = "Searching", value = 0, {
        last <- 0
        tryCatch(snowball(
          seeds, direction = input$direction %||% "backward",
          mailto = input$mailto, api_key = if (nzchar(input$api_key)) input$api_key else default_api_key(),
          sources = if (length(input$sources)) input$sources else all_sources,
          forward_sources = c("openalex", "europepmc", if (isTRUE(input$s2_forward)) "semanticscholar"),
          max_per_article = max(100, min(10000, input$max_cit %||% 2000, na.rm = TRUE)),
          scholar = scholar,
          resolve_unstructured = input$resolve_unstructured, min_score = input$min_score, drop_seeds = input$drop_seeds,
          progress = function(v, d) { shiny::incProgress(v - last, detail = d); last <<- v }),
          error = function(e) {
            shiny::showNotification(paste("Error:", conditionMessage(e)), type = "error",
                                    duration = NULL); NULL })
      })
      result(res)
      # show the list that was asked for
      bslib::nav_select("result_tabs", if (!has_back(res)) "cits" else "refs")
      if (!is.null(res$citations) && has_back(res))
        shiny::showNotification("Citing articles are in the 'Citing articles' tab under Results.",
                                type = "message", duration = 10)
    })

    output$vb_seeds <- shiny::renderText({
      r <- result(); if (is.null(r)) return("–")
      sprintf("%d / %d", sum(r$seeds$status == "matched"), nrow(r$seeds))
    })
    has_back <- function(r) !is.null(r$seeds$coverage)
    output$vb_refs <- shiny::renderText({
      r <- result(); if (is.null(r) || !has_back(r)) "–" else format(nrow(r$references), big.mark = ",")
    })
    output$vb_cit <- shiny::renderText({
      r <- result(); if (is.null(r) || is.null(r$citations)) "–" else format(nrow(r$citations), big.mark = ",")
    })
    output$vb_cit_multi <- shiny::renderText({
      r <- result(); if (is.null(r)) return("")
      if (is.null(r$citations)) return("Not searched - choose 'Articles that cite my articles' or 'Both' under Search for")
      sprintf("%d cite 2 or more of your articles", sum(r$citations$n_cited_seeds >= 2, na.rm = TRUE))
    })
    output$cit_note <- shiny::renderUI({
      r <- result(); shiny::req(r)
      if (is.null(r$citations))
        return(shiny::div(class = "alert alert-info py-2 my-2",
          "Choose 'Articles that cite my articles (forward)' or 'Both' and press Search to find citing articles."))
      lim <- grepl("^limited", r$seeds$citing_coverage %||% "")
      shiny::tagList(
        shiny::div(class = "alert alert-info py-2 my-2",
          paste0("Newer articles that cite your articles, from OpenAlex and Europe PMC",
                 if (isTRUE(input$s2_forward)) ", Semantic Scholar",
                 if (any(grepl("Google Scholar", r$citations$source))) " and your Google Scholar file(s)", ". ",
                 "'Cites' = how many of your articles each one cites; those citing several are usually the most relevant.")),
        if (any(lim)) shiny::div(class = "alert alert-warning py-2 my-2",
          shiny::strong("Some articles have more citing articles than the limit: "),
          paste(sprintf("article %d (%s)", r$seeds$seed_no[lim], r$seeds$citing_coverage[lim]), collapse = "; "),
          ". Raise the limit under Advanced options to get all."))
    })
    show_cits <- shiny::reactive({
      r <- result(); shiny::req(r, r$citations)
      d <- r$citations
      d <- d[, c("cit_no", "n_cited_seeds", "first_author", "year", "title", "journal", "doi", "source", "is_seed")]
      names(d) <- c("#", "Cites", "First author", "Year", "Title", "Journal", "DOI", "Found in", "Already in list")
      d
    })
    n_missing <- function(r) {
      m <- r$seeds$missing_ref_numbers
      if (is.null(m)) return(0L)
      sum(lengths(strsplit(m[!is.na(m)], ",", fixed = TRUE)))
    }
    output$vb_refs_missing <- shiny::renderText({
      r <- result(); if (is.null(r)) return("")
      n <- n_missing(r)
      if (n) sprintf("+ %d not in any database (check PDF)", n) else ""
    })
    output$missing_note <- shiny::renderUI({
      r <- result(); shiny::req(r)
      if (!has_back(r))
        return(shiny::div(class = "alert alert-info py-2 my-2",
          "This search looked for articles citing yours only - see the ",
          shiny::actionLink("goto_cits", "Citing articles tab"), ". ",
          "Choose 'References in my articles' or 'Both' to get reference lists."))
      m <- r$seeds$missing_ref_numbers
      has <- !is.na(m %||% NA)
      if (!any(has)) return(NULL)
      items <- sprintf("Article %d: reference no. %s", r$seeds$seed_no[has], m[has])
      shiny::div(class = "alert alert-danger py-2 my-2",
        shiny::strong(sprintf("%d reference(s) are not in any database", n_missing(r))),
        " - the publisher left them out, so they must be added by hand from the article's PDF. ",
        "Choose 'By article (reference number)' to see where they belong.",
        shiny::tags$ul(class = "mb-0", lapply(items, shiny::tags$li)))
    })
    output$vb_complete <- shiny::renderText({
      r <- result(); if (is.null(r) || !has_back(r)) return("–")
      sprintf("%d / %d", sum(r$seeds$coverage == "complete"), sum(r$seeds$status == "matched"))
    })
    output$vb_multi <- shiny::renderText({
      r <- result(); if (is.null(r) || !has_back(r)) "–" else sum(r$references$n_citing_seeds >= 2, na.rm = TRUE)
    })

    shiny::observeEvent(input$goto_cits, bslib::nav_select("result_tabs", "cits"))
    show_refs <- shiny::reactive({
      r <- result(); shiny::req(r, has_back(r))
      ord <- input$ref_order %||% "cited"
      if (ord == "article") {
        d <- references_by_article(r)
        if (!nrow(d)) return(data.frame(note = "No reference order available"))
        d$authors <- sub(";.*$", " et al.", d$authors)
        d <- d[, c("seed_no", "ref_in_article", "authors", "year", "title", "journal", "doi", "note")]
        names(d) <- c("Article", "Ref. no. in article", "Authors", "Year", "Title", "Journal", "DOI", "Note")
        return(d)
      }
      d <- r$references
      d$title <- ifelse(is.na(d$title), d$unstructured, d$title)
      if (ord == "alpha") d <- d[order(is.na(d$first_author), tolower(d$first_author), d$year), ]
      d <- d[, c("ref_no", "n_citing_seeds", "first_author", "year", "title", "journal", "doi", "is_seed")]
      names(d) <- c("#", "Cited by", "First author", "Year", "Title", "Journal", "DOI", "Already in list")
      d
    })
    show_seeds <- shiny::reactive({
      r <- result(); shiny::req(r)
      cols <- c("seed_no", "input", "status", "coverage", "n_references", "expected_refs",
                "citing_coverage", "n_citing", "citing_total",
                "match_score", "matched_title", "matched_year", "matched_doi")
      r$seeds[, intersect(cols, names(r$seeds))]
    })

    if (has_dt) {
      opts <- list(pageLength = 25, scrollX = TRUE, dom = "frtip")
      output$tbl_refs <- DT::renderDT({
        d <- show_refs()
        tb <- DT::datatable(d, rownames = FALSE, filter = "top",
                            options = c(opts, list(ordering = TRUE)))
        if ("Note" %in% names(d))
          tb <- DT::formatStyle(tb, "Note", target = "row",
            backgroundColor = DT::styleEqual("NOT IN ANY DATABASE - check the article's PDF", "#FDE7E7"),
            fontWeight = DT::styleEqual("NOT IN ANY DATABASE - check the article's PDF", "bold"))
        tb
      })
      output$tbl_cits <- DT::renderDT(DT::datatable(show_cits(), rownames = FALSE, filter = "top",
                                                    options = opts))
      output$tbl_seeds <- DT::renderDT({
        d <- show_seeds()
        st <- intersect(c("status", "coverage", "citing_coverage"), names(d))
        DT::formatStyle(DT::datatable(d, rownames = FALSE, options = opts), st,
          color = DT::styleEqual(c("matched", "complete", "all citing articles retrieved"),
                                 rep("#2E7D5B", 3), default = "#B3261E"))
      })
    } else {
      output$tbl_refs <- shiny::renderTable(utils::head(show_refs(), 200))
      output$tbl_seeds <- shiny::renderTable(show_seeds())
      output$tbl_cits <- shiny::renderTable(utils::head(show_cits(), 200))
    }

    output$seed_note <- shiny::renderUI({
      r <- result(); shiny::req(r)
      bad <- sum(r$seeds$status != "matched")
      inc <- sum(grepl("^(possibly|incomplete|no reference)", r$seeds$coverage %||% character()))
      if (!bad && !inc) return(shiny::div(class = "alert alert-success",
        "All articles were identified and their reference lists look complete."))
      shiny::div(class = "alert alert-warning",
        if (bad) shiny::p(sprintf("%d article(s) were not confidently identified, so their references ", bad),
                          "were not retrieved. Add the DOI for these rows (or lower the match score) and run again."),
        if (inc) shiny::p(sprintf("%d article(s) have an incomplete or missing reference list in the databases ", inc),
                          "(see the coverage column). Check these reference lists by hand from the PDF."))
    })

    stamp <- function(ext) function() paste0("ancestree_", format(Sys.Date()), ".", ext)
    output$dl_xlsx <- shiny::downloadHandler(stamp("xlsx"), function(file) {
      shiny::req(result()); export_excel(result(), file) })
    output$dl_ris <- shiny::downloadHandler(stamp("ris"), function(file) {
      shiny::req(result()); export_ris(result(), file) })
    output$dl_enw <- shiny::downloadHandler(stamp("enw"), function(file) {
      shiny::req(result()); export_endnote(result(), file) })
  }

  shiny::shinyApp(ui, server)
}

app_help_text <- function() {
  "
### How ancestree works

1. **Identify** each article: DOIs are looked up directly in OpenAlex; titles are
   searched in OpenAlex and accepted only if the title is very similar (and the
   author matches, if given); full citations are matched with Crossref's
   bibliographic search. Uncertain matches are **not** used and are listed in
   *Seed articles* so you can fix them.
2. **Retrieve** each article's reference list from four open databases: **OpenAlex**,
   the publisher-deposited list in **Crossref** (which also captures books, reports and
   other grey literature as citation text), **Europe PMC** and, for lists still
   incomplete, **Semantic Scholar**.
3. **Combine**: the lists are merged (by DOI, PubMed ID and fuzzy title matching),
   duplicates are removed, and each reference shows how many of your articles cite it
   (*Cited by*), which databases found it, and whether it is already in your list.
4. **Check completeness**: for each article the number of references found is compared
   with the reference count reported by the databases (*coverage* column).

### Forward search (articles citing your articles)
Choose *Articles that cite my articles* or *Both*. Citing articles come from
**OpenAlex** and **Europe PMC** (optionally **Semantic Scholar**, which adds preprints),
are merged and de-duplicated, and *Cites* shows how many of your articles each one
cites. Very highly cited articles are limited to the newest 2,000 citing articles
(change under *Advanced options*); the *citing_coverage* column says when this happened.
Google Scholar cannot be searched automatically (it has no API and does not allow it), but
you can add its results: run each article's *Cited by* search in the free program
**Publish or Perish**, save the results as CSV or RIS, start the file name with the
article's number (e.g. `2 cited by.csv`) and upload the files. They are merged with the
database results; *Found in* shows Google Scholar for records found only there.

### Importing into EndNote
*File › Import › File*, choose the `.ris` file with import option
**Reference Manager (RIS)**, or the `.enw` file with **EndNote Import**.
The number of citing articles is in the *Notes* field; the seed numbers in *Label*.
Records have the keyword *ancestree backward* (references) or *ancestree forward*
(citing articles), so you can make a group of each in EndNote.

### Limitations
Reference lists come from open bibliographic databases. Coverage is very good for
journal articles with a DOI but not perfect - for a systematic review, report
this as *\"reference lists were checked using ancestree (OpenAlex/Crossref)\"* and
spot-check a few articles by hand.
"
}
