#' Find Parentage module UI
#'
#' @param id Module id
#'
#' @noRd
mod_find_parentage_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shinyjs::useShinyjs(),
    shiny::fluidRow(

      # Column 1: Inputs
      shiny::column(
        width = 3,
        bs4Dash::box(
          title       = "Inputs",
          width       = 12,
          collapsible = TRUE,
          collapsed   = FALSE,
          status      = "info",
          solidHeader = TRUE,
          shiny::p(
            "Upload genotype, parents, and progeny files to assign parentage.",
            style = "color: #6c757d; font-size: 12px; margin-bottom: 15px;"
          ),
          example_files_ui(ns, example_files$find_parentage),
          shiny::fileInput(ns("genotypes_file"), "Genotypes File (.txt, .csv, .vcf, .vcf.gz, .ped)", accept = genotype_upload_accept),
          shiny::fileInput(ns("parents_file"),   "Parents File",   accept = c(".txt", ".tsv", ".csv")),
          shiny::fileInput(ns("progeny_file"),   "Progeny / Pedigree File",   accept = c(".txt", ".tsv", ".csv")),
          shiny::hr(),
          shiny::p("Parameters:", style = "color: #6c757d; font-size: 12px; margin-bottom: 5px;"),
          shinyWidgets::pickerInput(
            ns("method"), "Method",
            choices = c(
              "Best pair"          = "best_pair",
              "Best male parent"   = "best_male_parent",
              "Best female parent" = "best_female_parent",
              "Best match"         = "best_match",
              "Fill in pedigree"   = "fill_pedigree"
            ),
            selected   = "best_pair",
            choicesOpt = list(disabled = c(FALSE, FALSE, FALSE, FALSE, TRUE))
          ),
          shiny::p(
            "The file can be a list of progeny (id column) or a pedigree (id, male_parent, female_parent). Fill in pedigree is available only for a pedigree.",
            style = "color: #6c757d; font-size: 11px; margin-top: -8px; margin-bottom: 10px;"
          ),
          # Founders are only used by Fill in pedigree
          shiny::conditionalPanel(
            condition = "input.method == 'fill_pedigree'",
            ns        = ns,
            shiny::fileInput(ns("founders_file"), "Founders File (optional)", accept = c(".txt", ".tsv", ".csv")),
            shiny::p(
              "One id per line. Founders with both parents unknown are skipped; without this file they get a full parent search.",
              style = "color: #6c757d; font-size: 11px; margin-top: -8px; margin-bottom: 10px;"
            )
          ),
          shiny::numericInput(ns("error_threshold"), "Error Threshold (%)",   value = 5.0,  min = 0, max = 100, step = 0.1),
          shiny::numericInput(ns("min_markers"),     "Min Markers",           value = 10,   min = 1, step = 1),
          shiny::numericInput(ns("ploidy"),          "Ploidy",                value = 2,    min = 2, max = 20, step = 1),
          shiny::numericInput(ns("top_n"),           "Top N matches",         value = 1,    min = 1, step = 1),
          shiny::checkboxInput(ns("show_ties"),            "Show ties",              value = TRUE),
          shiny::checkboxInput(ns("allow_parent_selfing"), "Allow parent selfing",   value = FALSE),
          shiny::checkboxInput(ns("exclude_self_match"),   "Exclude self-match",     value = TRUE),
          shiny::hr(),
          shiny::actionButton(ns("run_parentage"), "Run Parentage Assignment"),
          shiny::hr(),
          shinyjs::disabled(
            shiny::downloadButton(ns("download_parentage_all"), "Download Results (Excel)")
          ),
          shiny::hr(),
          shiny::div(
            style = "text-align: center; margin-top: 5px;",
            shiny::actionButton(
              ns("help_btn"),
              shiny::tagList(shiny::icon("circle-question"), "Help"),
              style = "background-color: #FFD700; color: #000000; border: none; padding: 8px 16px; border-radius: 5px;"
            )
          )
        )
      ),

      # Column 2: Results
      shiny::column(
        width = 6,
        bs4Dash::box(
          title       = "Parentage Assignment Results",
          status      = "info",
          solidHeader = FALSE,
          width       = 12,
          height      = 650,
          maximizable = TRUE,
          bs4Dash::tabsetPanel(
            id   = ns("parentage_results_tabs"),
            type = "tabs",
            shiny::tabPanel(
              "Instructions",
              shiny::fluidRow(
                shiny::column(12, shiny::wellPanel(shiny::HTML('
                  <ul>
                    <li>Upload a genotypes file, either as a table (.txt tab-separated or .csv) with an <code>id</code> column followed by marker columns coded as allele-B dosage (0, 1, ..., ploidy; e.g. 0, 1, 2 for diploid), as a VCF (<code>.vcf</code> / <code>.vcf.gz</code>), whose <code>GT</code> calls are converted to dosages using the selected ploidy, or as a PLINK <code>.ped</code> file (diploid only, no <code>.map</code> needed).</li>
                    <li>Upload a parents file with an <code>id</code> column and an optional <code>sex</code> column (<code>M</code>, <code>F</code>, or <code>A</code>).</li>
                    <li>Upload a progeny file with an <code>id</code> column, or a pedigree file with <code>id</code>, <code>male_parent</code> and <code>female_parent</code> columns (for example the validated pedigree from Validate Pedigree).</li>
                    <li>For <strong>Fill in pedigree</strong>, optionally upload a founders file (one id per line). Founders are skipped; without it, every individual with both parents unknown, founders included, gets a full parent search.</li>
                    <li>The <strong>Data Overview</strong> tab opens when a file is uploaded and counts the candidate parents, the progeny and the markers.</li>
                    <li>Set the <strong>Ploidy</strong> (2 = diploid, 4 = tetraploid, ...) to match your data. Odd ploidy such as triploid uses a homozygosity-only check. The run stops when the Ploidy does not match the dosages of the genotypes.</li>
                    <li>Select a method and set parameters, then click <strong>Run Parentage Assignment</strong>.</li>
                    <li>Results are split into:</li>
                    <ul>
                      <li><strong>Pass</strong> - progeny with a confident assignment below the error threshold.</li>
                      <li><strong>High Error</strong> - progeny exceeding the error threshold.</li>
                      <li><strong>Low Markers</strong> - progeny with insufficient markers.</li>
                    </ul>
                    <li>In the <strong>Mendelian Error Plot</strong>, click a bar to list its progeny under the plot.</li>
                    <li>Review results in the Issue Tables tab. <strong>Download Results</strong> gives one Excel file with every progeny and its issue, one sheet per table and the run settings.</li>
                  </ul>
                ')))
              ),
              style = "overflow-y: auto; height: 550px"
            ),
            shiny::tabPanel(
              "Data Overview",
              shiny::uiOutput(ns("dashboard")),   # summary tiles, filled in when the files are uploaded
              style = "overflow-y: auto; height: 550px; padding: 10px;"
            ),
            shiny::tabPanel(
              "Issue Tables",
              shiny::uiOutput(ns("results_ui")),
              style = "overflow-y: auto; height: 550px; padding: 10px;"
            ),
            shiny::tabPanel(
              "Mendelian Error Plot",
              shiny::plotOutput(ns("error_plot"), height = "450px",
                                click = ns("error_plot_click"),
                                hover = shiny::hoverOpts(ns("error_plot_hover"), delay = 150, delayType = "debounce")),
              shiny::div(class = "plot-hint", shiny::textOutput(ns("error_plot_hint"), inline = TRUE)),
              shiny::uiOutput(ns("error_plot_bar_ui")),
              style = "overflow-y: auto; height: 550px; padding: 10px;"
            )
          )
        )
      ),

      # Column 3: Status + Summary
      shiny::column(
        width = 3,
        bs4Dash::box(
          title       = "Status",
          width       = 12,
          collapsible = TRUE,
          status      = "info",
          shinyWidgets::progressBar(
            id          = ns("pb_parentage"),
            value       = 0,
            status      = "info",
            display_pct = TRUE,
            striped     = TRUE,
            title       = " "
          )
        ),
        bs4Dash::box(
          title       = "Run Summary",
          width       = 12,
          collapsible = TRUE,
          collapsed   = FALSE,
          status      = "info",
          solidHeader = TRUE,
          shiny::uiOutput(ns("summary_banner"))
        ),
        bs4Dash::box(
          title       = "Plot Controls",
          width       = 12,
          collapsible = TRUE,
          collapsed   = FALSE,
          status      = "info",
          solidHeader = TRUE,
          shiny::div(
            style = "display:inline-block; float:left",
            shinyWidgets::dropdownButton(
              shiny::tags$h3("Save Image"),
              shiny::selectInput(ns("plot_image_type"), "File Type",
                                 choices = c("jpeg", "tiff", "png", "svg"), selected = "jpeg"),
              shiny::sliderInput(ns("plot_image_res"),    "Resolution", value = 300, min = 50,  max = 1000, step = 50),
              shiny::sliderInput(ns("plot_image_width"),  "Width",      value = 8,   min = 1,   max = 20,   step = 0.5),
              shiny::sliderInput(ns("plot_image_height"), "Height",     value = 5,   min = 1,   max = 20,   step = 0.5),
              circle  = FALSE,
              status  = "info",
              icon    = shiny::icon("sliders"),
              width   = "300px",
              label   = "Image Options",
              tooltip = shinyWidgets::tooltipOptions(title = "File type, resolution and size")
            )
          ),
          # Download button kept outside the dropdown so the link is always active
          shiny::div(
            style = "display:inline-block; float:left; margin-left: 8px;",
            shiny::downloadButton(ns("download_parentage_plot"), "Save Image", class = "btn-danger")
          )
        )
      )
    )
  )
}

#' Find Parentage module server
#'
#' @param id Module id
#' @param parent_session Parent (app) session
#'
#' @noRd
mod_find_parentage_server <- function(id, parent_session) {
  shiny::moduleServer(id, function(input, output, session) {

    `%||%` <- function(x, y) if (is.null(x)) y else x
    parentage_results <- shiny::reactiveVal(NULL)
    run_settings      <- shiny::reactiveVal(NULL)   # inputs of the run, for the Settings sheet

    # Example files
    output$download_examples <- example_download_handler(example_files$find_parentage,
                                                         "find_parentage_examples.zip")

    make_collapse_panel <- function(panel_id, icon_name, label, body_content) {
      shiny::tags$div(
        class = "card mb-1",
        style = "border: 1px solid #dee2e6; border-radius: 4px;",
        shiny::tags$div(
          class = "card-header p-0",
          style = "background-color: #f8f9fa;",
          shiny::tags$button(
            class           = "btn btn-link btn-sm w-100 text-left d-flex align-items-center",
            style           = "color: #343a40; text-decoration: none; font-size: 13px; padding: 8px 12px; gap: 6px;",
            `data-toggle`   = "collapse",
            `data-target`   = paste0("#", panel_id),
            `aria-expanded` = "false",
            shiny::icon(icon_name),
            shiny::tags$span(label)
          )
        ),
        shiny::tags$div(
          id    = panel_id,
          class = "collapse",
          shiny::tags$div(
            class = "card-body",
            style = "padding: 12px 14px; font-size: 13px;",
            body_content
          )
        )
      )
    }

    sanitize_id <- function(x) gsub("[^A-Za-z0-9]", "_", tolower(x))

    # Uploaded files, read once for the summary tiles and the run. Genotypes
    # are read without the Ploidy check, which is done when the run starts.
    geno_input <- shiny::reactive({
      shiny::req(input$genotypes_file)
      read_genotype_upload(input$genotypes_file, ploidy = NULL)
    })
    parents_input <- shiny::reactive({
      shiny::req(input$parents_file)
      read_table_upload(input$parents_file)
    })
    progeny_input <- shiny::reactive({
      shiny::req(input$progeny_file)
      read_table_upload(input$progeny_file)
    })

    # Enable "Fill in pedigree" only when the progeny file is a 3-column pedigree
    method_choices <- c(
      "Best pair"          = "best_pair",
      "Best male parent"   = "best_male_parent",
      "Best female parent" = "best_female_parent",
      "Best match"         = "best_match",
      "Fill in pedigree"   = "fill_pedigree"
    )
    shiny::observeEvent(input$progeny_file, {
      hdr    <- tryCatch(names(progeny_input()), error = function(e) character(0))
      hdr    <- gsub("[^a-z0-9]", "", tolower(hdr))
      is_ped <- all(c("id", "maleparent", "femaleparent") %in% hdr)
      shinyWidgets::updatePickerInput(
        session, "method",
        choices    = method_choices,
        selected   = if (!is_ped && identical(input$method, "fill_pedigree")) "best_pair" else input$method,
        choicesOpt = list(disabled = c(FALSE, FALSE, FALSE, FALSE, !is_ped))
      )
    }, ignoreNULL = TRUE)

    # Help button
    shiny::observeEvent(input$help_btn, {
      shiny::showModal(
        shiny::modalDialog(
          title     = shiny::tagList(shiny::icon("circle-question"), " Find Parentage - Help"),
          size      = "l",
          easyClose = TRUE,
          footer    = shiny::modalButton("Close"),
          help_content_find_parentage(collapse_fn = make_collapse_panel, id_prefix = "modal")
        )
      )
    })

    # Summary tiles (Data Overview tab)
    output$dashboard <- shiny::renderUI({
      tiles <- list("Candidate parents" = NA, "Male (M)" = NA, "Female (F)" = NA,
                    "Either sex (A)" = NA, "Progeny" = NA, "Genotyped individuals" = NA,
                    "Markers" = NA)
      notes <- character(0)
      if (!is.null(input$parents_file)) {
        parents <- tryCatch(parents_input(), error = function(e) e)
        if (inherits(parents, "error")) {
          notes <- c(notes, paste("Could not read the parents file:", conditionMessage(parents)))
        } else {
          sex_col <- names(parents)[tolower(trimws(names(parents))) == "sex"]
          sex     <- if (length(sex_col) > 0) toupper(trimws(parents[[sex_col[1]]])) else rep("A", nrow(parents))
          tiles[["Candidate parents"]] <- nrow(parents)
          tiles[["Male (M)"]]          <- sum(sex %in% "M")
          tiles[["Female (F)"]]        <- sum(sex %in% "F")
          tiles[["Either sex (A)"]]    <- sum(!sex %in% c("M", "F"))
        }
      }
      if (!is.null(input$progeny_file)) {
        progeny <- tryCatch(progeny_input(), error = function(e) e)
        if (inherits(progeny, "error")) {
          notes <- c(notes, paste("Could not read the progeny file:", conditionMessage(progeny)))
        } else {
          tiles[["Progeny"]] <- nrow(progeny)
        }
      }
      if (!is.null(input$genotypes_file)) {
        geno <- tryCatch(geno_input(), error = function(e) e)
        if (inherits(geno, "error")) {
          notes <- c(notes, paste("Could not read the genotypes file:", conditionMessage(geno)))
        } else {
          gc <- genotype_counts(geno)
          tiles[["Genotyped individuals"]] <- length(gc$ids)
          tiles[["Markers"]]               <- gc$markers
        }
      }
      summary_strip(tiles, if (length(notes) > 0) paste(notes, collapse = " "))
    })

    # Uploading the genotypes, parents or progeny opens the Data Overview tab
    # (NULL until a file is uploaded, so nothing happens at start-up)
    shiny::observeEvent(c(input$genotypes_file$datapath, input$parents_file$datapath,
                          input$progeny_file$datapath), {
      shiny::updateTabsetPanel(session, "parentage_results_tabs", selected = "Data Overview")
    })

    # Run parentage assignment
    shiny::observeEvent(input$run_parentage, {
      shiny::req(input$genotypes_file, input$parents_file, input$progeny_file)
      parentage_results(NULL)
      shinyjs::disable("download_parentage_all")

      tryCatch({
        shinyWidgets::updateProgressBar(
          session = session, id = "pb_parentage",
          value = 10, status = "info",
          title = "Reading input files..."
        )

        geno_raw    <- geno_input()
        check_upload_ploidy(geno_raw, input$genotypes_file, input$ploidy)
        parents_raw <- parents_input()
        progeny_raw <- progeny_input()

        # Founders file: only used by Fill in pedigree
        founders_path <- if (!is.null(input$founders_file)) input$founders_file$datapath else NULL
        if (identical(input$method, "fill_pedigree") && is.null(founders_path)) {
          shiny::showNotification(
            "No founders file: every individual with both parents unknown, founders included, gets a full parent search.",
            type = "warning", duration = 10
          )
        }

        shinyWidgets::updateProgressBar(
          session = session, id = "pb_parentage",
          value = 35, status = "info",
          title = "Running parentage assignment..."
        )

        # BIGpopA also prints the plot: send it to a null device, so it does not
        # open a plot window or write Rplots.pdf in the working directory
        grDevices::pdf(NULL)
        report <- tryCatch(
          BIGpopA::find_parentage(
            genotypes_file       = geno_raw,
            parents_file         = parents_raw,
            progeny_file         = progeny_raw,
            method               = input$method,
            min_markers          = as.integer(input$min_markers),
            error_threshold      = as.numeric(input$error_threshold),
            show_ties            = input$show_ties,
            allow_parent_selfing = input$allow_parent_selfing,
            exclude_self_match   = input$exclude_self_match,
            ploidy               = as.integer(input$ploidy),
            top_n                = as.integer(input$top_n),
            founders_file        = founders_path,
            verbose              = FALSE,
            plot_results         = TRUE
          ),
          finally = grDevices::dev.off()
        )

        shinyWidgets::updateProgressBar(
          session = session, id = "pb_parentage",
          value = 85, status = "info",
          title = "Compiling results..."
        )

        run_settings(list(
          genotypes_file       = input$genotypes_file$name,
          parents_file         = input$parents_file$name,
          progeny_file         = input$progeny_file$name,
          founders_file        = if (is.null(founders_path)) "none" else input$founders_file$name,
          method               = input$method,
          error_threshold      = as.numeric(input$error_threshold),
          min_markers          = as.integer(input$min_markers),
          ploidy               = as.integer(input$ploidy),
          top_n                = as.integer(input$top_n),
          show_ties            = input$show_ties,
          allow_parent_selfing = input$allow_parent_selfing,
          exclude_self_match   = input$exclude_self_match
        ))
        parentage_results(report)

        shinyWidgets::updateProgressBar(
          session = session, id = "pb_parentage",
          value = 100, status = "success",
          title = "Finished"
        )
        shinyjs::enable("download_parentage_all")
        shiny::updateTabsetPanel(session, "parentage_results_tabs", selected = "Issue Tables")

      }, error = function(e) {
        shinyWidgets::updateProgressBar(
          session = session, id = "pb_parentage",
          value = 100, status = "danger",
          title = paste0("Failed: ", e$message)
        )
      })
    })

    # Summary banner
    output$summary_banner <- shiny::renderUI({
      shiny::req(parentage_results())
      report <- parentage_results()

      get_count <- function(df) if (is.null(df) || !is.data.frame(df) && !data.table::is.data.table(df)) 0L else nrow(df)
      n_pass   <- get_count(report$pass)
      n_high   <- get_count(report$high_error)
      n_low    <- get_count(report$low_markers)
      total    <- get_count(report$full_results)

      banner_color <- if (n_high == 0 && n_low == 0) "#d4edda" else "#fff3cd"
      border_color <- if (n_high == 0 && n_low == 0) "#c3e6cb" else "#ffeeba"
      text_color   <- if (n_high == 0 && n_low == 0) "#155724"  else "#856404"
      headline     <- if (n_high == 0 && n_low == 0) "All progeny assigned confidently!" else
        paste0(n_high + n_low, " progeny flagged. Review the Issue Tables tab.")

      shiny::HTML(paste0(
        "<div style='background-color:", banner_color, "; border: 1px solid ", border_color,
        "; padding: 12px; border-radius: 6px; margin-bottom: 12px;'>",
        "<p style='color:", text_color, "; margin: 0; font-weight: bold; font-size: 14px;'>",
        headline, "</p>",
        "<p style='color:", text_color, "; margin: 6px 0 0 0; font-size: 12px;'>",
        "- Total progeny: <strong>", total, "</strong> &nbsp;",
        "- Pass: <strong>", n_pass, "</strong> &nbsp;",
        "- High error: <strong>", n_high, "</strong> &nbsp;",
        "- Low markers: <strong>", n_low, "</strong>",
        "</p></div>"
      ))
    })

    # Results UI
    output$results_ui <- shiny::renderUI({
      shiny::req(parentage_results())
      report <- parentage_results()

      get_count <- function(df) if (is.null(df) || !is.data.frame(df) && !data.table::is.data.table(df)) 0L else nrow(df)

      make_section <- function(title, icon_name, df, color_hex) {
        n      <- get_count(df)
        tbl_id <- paste0("tbl_", sanitize_id(title))
        bs4Dash::box(
          title = shiny::tagList(
            shiny::icon(icon_name),
            shiny::strong(paste0(" ", title, ": ")),
            shiny::span(
              if (n == 0) "None found" else paste0(n, " record(s) found"),
              style = paste0("color: ", if (n == 0) "#28a745" else color_hex, ";")
            )
          ),
          width       = 12,
          collapsible = TRUE,
          collapsed   = (n == 0),
          status      = if (n == 0) "success" else "warning",
          style       = paste0("border-left: 4px solid ", color_hex, ";"),
          if (n > 0) {
            DT::DTOutput(session$ns(tbl_id))
          } else {
            shiny::p("No records found.", style = "color: #28a745; margin: 0;")
          }
        )
      }

      render_if <- function(title, df) {
        output_id <- paste0("tbl_", sanitize_id(title))
        if (!is.null(df) && (is.data.frame(df) || data.table::is.data.table(df)) && nrow(df) > 0) {
          output[[output_id]] <- DT::renderDT({
            results_datatable(df)
          })
        }
      }

      render_if("Pass",        report$pass)
      render_if("High Error",  report$high_error)
      render_if("Low Markers", report$low_markers)

      shiny::tagList(
        shiny::h5(
          shiny::tagList(shiny::icon("list-check"), " Parentage Assignment Results"),
          style = "font-weight: bold; margin-bottom: 10px;"
        ),
        make_section("Pass",        "circle-check",         report$pass,        "#28a745"),
        make_section("High Error",  "triangle-exclamation", report$high_error,  "#721c24"),
        make_section("Low Markers", "exclamation",          report$low_markers, "#856404")
      )
    })

    # Mendelian error plot. The ggplot is returned, not printed, so Shiny knows
    # its axes and clicks/hovers arrive in data units (error %)
    output$error_plot <- shiny::renderPlot({
      shiny::req(parentage_results())
      report <- parentage_results()
      shiny::validate(shiny::need(!is.null(report$plot), "Run parentage assignment to generate the plot."))
      report$plot
    })

    # Progeny of a bar of the plot: hovering gives the count, clicking lists them
    plot_breaks <- shiny::reactive({
      p <- parentage_results()$plot
      shiny::req(p)
      histogram_breaks(p)
    })
    selected_bar <- shiny::reactiveVal(NULL)
    shiny::observeEvent(parentage_results(), selected_bar(NULL), ignoreNULL = FALSE)
    shiny::observeEvent(input$error_plot_click, {
      report <- parentage_results()
      shiny::req(report$plot)
      selected_bar(histogram_bar_rows(report$full_results, plot_breaks(), input$error_plot_click$x,
                                      "mendelian_error_pct"))
    })
    output$error_plot_hint <- shiny::renderText({
      report <- parentage_results()
      shiny::req(report$plot)
      hover <- input$error_plot_hover
      bar   <- if (is.null(hover)) NULL else
        histogram_bar_rows(report$full_results, plot_breaks(), hover$x, "mendelian_error_pct")
      if (is.null(bar)) "Click a bar to list its progeny under the plot." else
        paste0("Bar ", bar$label, ": ", nrow(bar$rows), " progeny. Click to list them.")
    })
    output$error_plot_bar_ui <- shiny::renderUI({
      bar <- selected_bar()
      if (is.null(bar)) return(NULL)
      shiny::tagList(
        shiny::h6(paste0("Progeny with an error of ", bar$label, " (", nrow(bar$rows), ")"),
                  style = "font-weight: bold; margin-top: 6px;"),
        DT::DTOutput(session$ns("error_plot_bar_table"))
      )
    })
    output$error_plot_bar_table <- DT::renderDT({
      bar <- selected_bar()
      shiny::req(bar)
      results_datatable(bar$rows)
    })

    # Figure download
    output$download_parentage_plot <- shiny::downloadHandler(
      filename = function() {
        ext <- input$plot_image_type %||% "jpeg"
        paste0("find_parentage_plot_", Sys.Date(), ".", ext)
      },
      content = function(file) {
        shiny::req(parentage_results())
        p      <- parentage_results()$plot
        shiny::validate(shiny::need(!is.null(p), "No plot available."))
        ext    <- input$plot_image_type   %||% "jpeg"
        width  <- as.numeric(input$plot_image_width  %||% 8)
        height <- as.numeric(input$plot_image_height %||% 5)
        dpi    <- as.numeric(input$plot_image_res    %||% 300)
        save_plot_file(p, file, ext, width = width, height = height, dpi = dpi)
      }
    )
    # The button sits in a dropdown hidden at start-up; keep its link active
    shiny::outputOptions(output, "download_parentage_plot", suspendWhenHidden = FALSE)

    # Results download: one Excel workbook, every progeny with its issue first
    output$download_parentage_all <- shiny::downloadHandler(
      filename = function() {
        paste0("find_parentage_results_", Sys.Date(), ".xlsx")
      },
      content = function(file) {
        shiny::req(parentage_results())
        report <- parentage_results()
        s      <- run_settings()
        write_results_xlsx(list(
          "All Progeny" = parentage_issues(report$full_results, s$error_threshold, s$min_markers),
          "Pass"        = report$pass,
          "High Error"  = report$high_error,
          "Low Markers" = report$low_markers,
          "Settings"    = settings_table(
            "Tab"                  = "Find Parentage",
            "Genotypes file"       = s$genotypes_file,
            "Parents file"         = s$parents_file,
            "Progeny file"         = s$progeny_file,
            "Founders file"        = s$founders_file,
            "Method"               = s$method,
            "Error threshold (%)"  = s$error_threshold,
            "Min markers"          = s$min_markers,
            "Ploidy"               = s$ploidy,
            "Top N matches"        = s$top_n,
            "Show ties"            = s$show_ties,
            "Allow parent selfing" = s$allow_parent_selfing,
            "Exclude self-match"   = s$exclude_self_match
          )
        ), file)
      }
    )

  })
}

## To be copied in the UI
# mod_find_parentage_ui("find_parentage_1")

## To be copied in the server
# mod_find_parentage_server("find_parentage_1")
