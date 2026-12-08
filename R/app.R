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
                       shiny::span(" – trace the references of your articles",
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
        shiny::checkboxInput("drop_seeds", "Remove references already in my list", FALSE),
        shiny::passwordInput("api_key", "OpenAlex API key (optional)")
      )),
      shiny::actionButton("go", "Trace references", class = "btn-primary btn-lg w-100",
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
                       showcase = shiny::icon("link"))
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
        bslib::nav_panel("References",
          shiny::uiOutput("missing_note"),
          shiny::radioButtons("ref_order", NULL, inline = TRUE,
            choices = c("Most cited first" = "cited", "Alphabetical" = "alpha",
                        "By article (reference number)" = "article")),
          table_out("tbl_refs")),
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
      res <- shiny::withProgress(message = "Tracing references", value = 0, {
        last <- 0
        tryCatch(trace_references(
          seeds, mailto = input$mailto, api_key = if (nzchar(input$api_key)) input$api_key else default_api_key(),
          sources = if (length(input$sources)) input$sources else all_sources,
          resolve_unstructured = input$resolve_unstructured, min_score = input$min_score, drop_seeds = input$drop_seeds,
          progress = function(v, d) { shiny::incProgress(v - last, detail = d); last <<- v }),
          error = function(e) {
            shiny::showNotification(paste("Error:", conditionMessage(e)), type = "error",
                                    duration = NULL); NULL })
      })
      result(res)
    })

    output$vb_seeds <- shiny::renderText({
      r <- result(); if (is.null(r)) return("–")
      sprintf("%d / %d", sum(r$seeds$status == "matched"), nrow(r$seeds))
    })
    output$vb_refs <- shiny::renderText({
      r <- result(); if (is.null(r)) "–" else format(nrow(r$references), big.mark = ",")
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
      r <- result(); if (is.null(r)) return("–")
      sprintf("%d / %d", sum(r$seeds$coverage == "complete"), sum(r$seeds$status == "matched"))
    })
    output$vb_multi <- shiny::renderText({
      r <- result(); if (is.null(r)) "–" else sum(r$references$n_citing_seeds >= 2, na.rm = TRUE)
    })

    show_refs <- shiny::reactive({
      r <- result(); shiny::req(r)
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
      r$seeds[, c("seed_no", "input", "status", "coverage", "n_references", "expected_refs",
                  "match_score", "matched_title", "matched_year", "matched_doi")]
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
      output$tbl_seeds <- DT::renderDT(DT::formatStyle(
        DT::datatable(show_seeds(), rownames = FALSE, options = opts),
        c("status", "coverage"), color = DT::styleEqual(c("matched", "complete"),
                                                         c("#2E7D5B", "#2E7D5B"), default = "#B3261E")))
    } else {
      output$tbl_refs <- shiny::renderTable(utils::head(show_refs(), 200))
      output$tbl_seeds <- shiny::renderTable(show_seeds())
    }

    output$seed_note <- shiny::renderUI({
      r <- result(); shiny::req(r)
      bad <- sum(r$seeds$status != "matched")
      inc <- sum(grepl("^(possibly|incomplete|no reference)", r$seeds$coverage))
      if (!bad && !inc) return(shiny::div(class = "alert alert-success",
        "All articles were identified and their reference lists look complete."))
      shiny::div(class = "alert alert-warning",
        if (bad) shiny::p(sprintf("%d article(s) were not confidently identified, so their references ", bad),
                          "were not retrieved. Add the DOI for these rows (or lower the match score) and run again."),
        if (inc) shiny::p(sprintf("%d article(s) have an incomplete or missing reference list in the databases ", inc),
                          "(see the coverage column). Check these reference lists by hand from the PDF."))
    })

    stamp <- function(ext) function() paste0("ancestree_references_", format(Sys.Date()), ".", ext)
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

### Importing into EndNote
*File › Import › File*, choose the `.ris` file with import option
**Reference Manager (RIS)**, or the `.enw` file with **EndNote Import**.
The number of citing articles is in the *Notes* field; the seed numbers in *Label*.

### Limitations
Reference lists come from open bibliographic databases. Coverage is very good for
journal articles with a DOI but not perfect - for a systematic review, report
this as *\"reference lists were checked using ancestree (OpenAlex/Crossref)\"* and
spot-check a few articles by hand.
"
}
