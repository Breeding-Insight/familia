#' PolyBreedTools UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
#' @import shinydisconnect
mod_polybreedtools_ui <- function(id) {
  ns <- NS(id)
  tagList(
    shinyjs::useShinyjs(),
    fluidRow(

      #  Column 1: Inputs
      column(
        width = 3,
        bs4Dash::box(
          title       = "Inputs",
          width       = 12,
          collapsible = TRUE,
          collapsed   = FALSE,
          status      = "info",
          solidHeader = TRUE,
          example_files_ui(ns, example_files$polybreedtools),
          fileInput(ns("reference_file"), "Reference Genotypes (.txt, .csv, .vcf, .vcf.gz, .ped)",  accept = genotype_upload_accept),
          uiOutput(ns("reference_map_ui")),    # shown only for a .ped reference
          fileInput(ns("ref_ids_file"),   "Reference IDs (.txt, .csv)",                             accept = c(".txt", ".tsv", ".csv")),
          fileInput(ns("validation_file"),"Validation Genotypes (.txt, .csv, .vcf, .vcf.gz, .ped)", accept = genotype_upload_accept),
          uiOutput(ns("validation_map_ui")),   # shown only for a .ped validation file
          numericInput(ns("ploidy"), "Ploidy", value = 2, min = 1, max = 20, step = 1),
          numericInput(ns("assign_threshold"), "Assignment threshold (%)", value = 50, min = 0, max = 100, step = 1),
          actionButton(ns("run"), "Run Estimation"),
          shiny::hr(),
          shinyjs::disabled(
            shiny::downloadButton(ns("download_poly_all"), "Download Results")
          ),
          shiny::hr(),
          shiny::div(
            style = "text-align: center; margin-top: 5px;",
            shiny::actionButton(
              ns("help_btn"),
              shiny::tagList(shiny::icon("circle-question"), "Help"),
              style = "background-color: #FFD700; color: #000000; border:none; padding: 8px 16px; border-radius: 5px;"
            )
          )
        )
      ),
      
      #  Column 2: Results
      column(
        width = 6,
        bs4Dash::box(
          title       = "Line/breed content estimation",
          status      = "info",
          solidHeader = FALSE,
          width       = 12,
          height      = 600,
          maximizable = TRUE,
          bs4Dash::tabsetPanel(
            id   = ns("polybreedtools_results_tabs"),
            type = "tabs",
            tabPanel(
              "Instructions",
              fluidRow(
                column(12, shiny::wellPanel(shiny::HTML('
                  <ul>
                    <li>This tool was developed by Breeding Insight.</li>
                    <li>It estimates the proportion of each of the lines/groups included in the <strong>reference population</strong> from genotype samples using methods from
                      <a href="https://www.animalsciencepublications.org/publications/tas/articles/1/1/36" target="_blank">Funkhouser et al. (2017)</a>.</li>
                    <li><strong>Input format:</strong></li>
                    <ul>
                      <li><strong>Reference Genotypes:</strong> Either a genotype matrix (.txt tab-separated or .csv) with samples in rows and SNP markers in columns, with an <code>ID</code> column holding the sample IDs (the name is not case sensitive, so <code>id</code> also works) and missing values coded as <code>NA</code>; a VCF file (<code>.vcf</code> / <code>.vcf.gz</code>), whose <code>GT</code> calls are converted to allele-B dosages using the selected ploidy; or a PLINK <code>.ped</code> file (diploid only) together with its <code>.map</code> file, which supplies the marker names.</li>
                      <li><strong>Assignment threshold (%):</strong> A sample is assigned to its highest-proportion line only if that proportion meets the threshold; otherwise it is labelled <code>Undetermined</code>. The default is 50. Use 0 to always assign the highest line. Changes apply immediately without re-running.</li>
                      <li><strong>Reference IDs:</strong> A tab-separated (.txt) or comma-separated (.csv) file with one column per population: the header is the population name and the column lists its reference sample IDs, which must match the IDs in the reference genotypes. Header example: <code>Group1</code>, <code>Group2</code>.</li>
                      <li><strong>Validation Genotypes:</strong> Same formats as the reference genotype file. Reference and validation files do not need to be the same format, but marker names must match. The exception is <code>.ped</code>: if either file is a <code>.ped</code>, both must be <code>.ped</code> files, each uploaded with its <code>.map</code>. Markers are matched by the names in the <code>.map</code> files, so their order does not need to match.</li>
                      <li><strong>Ploidy:</strong> must match the coding of the genotypes, whose dosages go from 0 to the ploidy. The run stops when a dosage is above the Ploidy, or when the highest dosage of the reference genotypes does not reach it.</li>
                    </ul>
                    <li><strong>Data Overview:</strong> opens when a file is uploaded and counts the reference lines and samples, the samples to assign and the shared markers.</li>
                    <li><strong>Results Table:</strong> the estimated percentage of each line, the <code>Predicted line</code> and <code>R2</code>. R2 is how well the estimated mix of lines explains the sample (squared correlation between its dosages divided by the ploidy and the line frequencies weighted by its proportions). It is usually well below 1, so compare it between samples: a much lower R2 than the rest suggests a line missing from the reference panel or poor-quality genotypes.</li>
                  </ul>
                ')))
              ),
              style = "overflow-y: auto; height: 500px"
            ),
            shiny::tabPanel(
              "Data Overview",
              uiOutput(ns("dashboard")),   # summary tiles, filled in when the files are uploaded
              style = "overflow-y: auto; height: 500px; padding: 10px;"
            ),
            shiny::tabPanel("Results Table", DT::DTOutput(ns("preview")),                         style = "overflow-y: auto; height: 500px"),
            shiny::tabPanel("Ancestry Plot", shiny::plotOutput(ns("bar_plot"), height = "450px"), style = "overflow-y: auto; height: 500px")
          )
        ),
        box(
          title       = "Example Inputs",
          status      = "info",
          solidHeader = FALSE,
          width       = 12,
          height      = 400,
          maximizable = TRUE,
          bs4Dash::tabsetPanel(
            id   = ns("example_tabs"),
            type = "tabs",
            tabPanel(
              "Reference IDs",
              tableOutput(ns("example_ids")),
              br(),
              downloadButton(ns("download_ids"), "Download Sample Reference IDs"),
              style = "overflow-y: auto; height: 350px"
            ),
            tabPanel(
              "Genotypes",
              tableOutput(ns("example_genos")),
              br(),
              downloadButton(ns("download_genos"), "Download Sample Genotypes"),
              style = "overflow-y: auto; height: 350px"
            )
          )
        )
      ),
      
      #  Column 3: Status + Plot Controls
      shiny::column(
        width = 3,
        bs4Dash::box(
          title       = "Status",
          width       = 12,
          collapsible = TRUE,
          status      = "info",
          shiny::verbatimTextOutput(ns("status")),
          # wrap long messages instead of cutting them at the box edge
          shiny::tags$style(paste0("#", ns("status"), " { white-space: pre-wrap; word-break: break-word; }"))
        ),
        box(
          title       = "Plot Controls",
          width       = 12,
          status      = "info",
          solidHeader = TRUE,
          collapsible = TRUE,
          selectInput(
            ns("color_choice"), "Color Palette",
            choices = list(
              "Standard Palettes"   = c("Set1","Set3","Pastel2","Pastel1","Accent","Spectral","RdYlGn","RdGy"),
              "Colorblind Friendly" = c("Set2","Paired","Dark2","YlOrRd","YlOrBr","YlGnBu","YlGn",
                                        "Reds","RdPu","Purples","PuRd","PuBuGn","PuBu","OrRd",
                                        "Oranges","Greys","Greens","GnBu","BuPu","BuGn","Blues",
                                        "RdYlBu","RdBu","PuOr","PRGn","PiYG","BrBG")
            ),
            selected = "Set1"
          ),
          checkboxInput(ns("poly_show_sample_labels"), "Show sample labels",     value = FALSE),
          checkboxInput(ns("poly_sort_by_predicted"),  "Sort by predicted line", value = TRUE),
          sliderInput(ns("poly_label_size"), "Label size", min = 6, max = 14, value = 8, step = 1),
          div(
            style = "display:inline-block; float:left",
            dropdownButton(
              tags$h3("Save"),
              selectInput(ns("poly_image_type"), "File Type",
                          choices  = c("png", "jpeg", "svg", "pdf"),
                          selected = "png"),
              sliderInput(ns("poly_image_res"),    "Resolution (DPI)", value = 300, min = 50,  max = 1000, step = 50),
              sliderInput(ns("poly_image_width"),  "Width (in)",       value = 10,  min = 3,   max = 30,   step = 0.5),
              sliderInput(ns("poly_image_height"), "Height (in)",      value = 5,   min = 3,   max = 20,   step = 0.5),
              circle  = FALSE,
              status  = "info",
              icon    = icon("sliders"),
              width   = "300px",
              label   = "Image Options",
              tooltip = tooltipOptions(title = "File type, resolution and size")
            )
          ),
          # Download button kept outside the dropdown so the link is always active
          div(
            style = "display:inline-block; float:left; margin-left: 8px;",
            downloadButton(ns("download_poly_figure"), "Save Image", class = "btn-danger")
          )
        )
      )
    )
  )
}

#' PolyBreedTools Server Functions
#'
#' @import ggplot2
#' @import RColorBrewer
#' @import openxlsx
#' @import BIGpopA
#'
#' @noRd
mod_polybreedtools_server <- function(input, output, session, parent_session) {
  ns <- session$ns
  `%||%` <- function(x, y) if (is.null(x)) y else x
  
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
  
  #  Help button
  shiny::observeEvent(input$help_btn, {
    shiny::showModal(
      shiny::modalDialog(
        title     = shiny::tagList(shiny::icon("circle-question"), " PolyBreedTools - Help"),
        size      = "l",
        easyClose = TRUE,
        footer    = shiny::modalButton("Close"),
        help_content_polybreedtools(collapse_fn = make_collapse_panel, id_prefix = "modal")
      )
    )
  })
  
  format_percent <- function(x) {
    scales::percent_format(accuracy = 0.1)(x)
  }
  
  #  PLINK .map inputs: shown when the matching genotype upload is a .ped
  output$reference_map_ui <- renderUI({
    req(input$reference_file)
    if (genotype_upload_format(input$reference_file) != "ped") return(NULL)
    fileInput(ns("reference_map"), "Reference Map (.map)", accept = ".map")
  })
  output$validation_map_ui <- renderUI({
    req(input$validation_file)
    if (genotype_upload_format(input$validation_file) != "ped") return(NULL)
    fileInput(ns("validation_map"), "Validation Map (.map)", accept = ".map")
  })

  # Track maps separately so a new .ped upload never reuses an old .map
  ped_maps <- reactiveValues(reference = NULL, validation = NULL)
  observeEvent(input$reference_file,  { ped_maps$reference  <- NULL })
  observeEvent(input$validation_file, { ped_maps$validation <- NULL })
  observeEvent(input$reference_map,   { ped_maps$reference  <- input$reference_map })
  observeEvent(input$validation_map,  { ped_maps$validation <- input$validation_map })

  #  Uploaded files, read once for the summary tiles and the run. Genotypes are
  #  read without the Ploidy check, which is done when the run starts; a .ped
  #  waits for its .map, and a validation .ped is coded like the reference .ped
  reference_input <- reactive({
    req(input$reference_file)
    if (genotype_upload_format(input$reference_file) == "ped") req(ped_maps$reference)
    read_genotype_upload(input$reference_file, ploidy = NULL, id_name = "ID",
                         map_input = ped_maps$reference)
  })
  validation_input <- reactive({
    req(input$validation_file)
    counted_allele <- NULL
    if (genotype_upload_format(input$validation_file) == "ped") {
      req(ped_maps$validation)
      if (!is.null(input$reference_file) && genotype_upload_format(input$reference_file) == "ped") {
        counted_allele <- attr(reference_input(), "counted_allele")
      }
    }
    read_genotype_upload(input$validation_file, ploidy = NULL, id_name = "ID",
                         counted_allele = counted_allele, map_input = ped_maps$validation)
  })

  #  Reference IDs: one column per population (header = population name);
  #  .csv is comma-separated, .txt / .tsv tab-separated, empty cells are skipped
  ref_ids_input <- reactive({
    req(input$ref_ids_file)
    ids_sep       <- if (tolower(tools::file_ext(input$ref_ids_file$name)) == "csv") "," else "\t"
    reference_ids <- utils::read.table(input$ref_ids_file$datapath, header = TRUE, sep = ids_sep,
                                       quote = "\"", comment.char = "", fill = TRUE,
                                       check.names = FALSE, colClasses = "character",
                                       na.strings = c("", "NA"))
    lapply(as.list(reference_ids), function(x) { x <- trimws(x[!is.na(x)]); x[nzchar(x)] })
  })

  #  Summary tiles (Data Overview tab)
  output$dashboard <- renderUI({
    notes <- character(0)
    # NULL while a file is missing or waits for its .map; reading errors become notes
    read_or_note <- function(expr, what) {
      x <- tryCatch(expr, error = function(e) e)
      if (inherits(x, "shiny.silent.error")) return(NULL)
      if (inherits(x, "error")) {
        notes <<- c(notes, paste0("Could not read the ", what, ": ", conditionMessage(x)))
        return(NULL)
      }
      x
    }
    reference  <- if (is.null(input$reference_file))  NULL else read_or_note(reference_input(),  "reference genotypes")
    validation <- if (is.null(input$validation_file)) NULL else read_or_note(validation_input(), "validation genotypes")
    ref_ids    <- if (is.null(input$ref_ids_file))    NULL else read_or_note(ref_ids_input(),    "Reference IDs file")

    # Reference samples per line: found in the reference genotypes once uploaded
    ref_label <- "Reference samples per line"
    ref_value <- NA
    if (!is.null(ref_ids) && length(ref_ids) > 0) {
      n_line    <- if (is.null(reference)) lengths(ref_ids) else
        vapply(ref_ids, function(x) sum(x %in% reference$ID), integer(1))
      more      <- if (length(n_line) > 4) " / ..." else ""
      ref_label <- paste0("Reference samples (", paste(utils::head(names(n_line), 4), collapse = " / "), more, ")")
      ref_value <- paste0(paste(utils::head(n_line, 4), collapse = " / "), more)
    }
    tiles <- list()
    tiles[["Reference lines"]]   <- if (is.null(ref_ids)) NA else length(ref_ids)
    tiles[[ref_label]]           <- ref_value
    tiles[["Samples to assign"]] <- if (is.null(validation)) NA else nrow(validation)
    tiles[["Shared markers"]]    <- if (is.null(reference) || is.null(validation)) NA else
      length(intersect(setdiff(names(reference), "ID"), setdiff(names(validation), "ID")))
    summary_strip(tiles, if (length(notes) > 0) paste(notes, collapse = " "))
  })

  #  Uploading the reference genotypes, Reference IDs or validation genotypes
  #  opens the Data Overview tab (NULL until a file is uploaded, so nothing
  #  happens at start-up)
  observeEvent(c(input$reference_file$datapath, input$ref_ids_file$datapath,
                 input$validation_file$datapath), {
    shiny::updateTabsetPanel(session, "polybreedtools_results_tabs", selected = "Data Overview")
  })

  result_data <- reactiveVal(NULL)
  poly_items  <- reactiveValues(
    prediction        = NULL,   # numeric proportions, samples in rows
    r2                = NULL,   # model fit per sample, named by sample ID
    pred_results      = NULL,
    pred_results_long = NULL,
    id_order          = NULL
  )

  #  Line assignment: the line with the highest proportion, or "Undetermined"
  #  when that proportion is below the assignment threshold. Recomputed when
  #  the threshold changes, without re-running the estimation.
  observe({
    req(poly_items$prediction)
    prediction        <- poly_items$prediction
    columns_to_select <- colnames(prediction)

    threshold <- suppressWarnings(as.numeric(input$assign_threshold))
    if (length(threshold) == 0 || is.na(threshold)) threshold <- 0
    threshold <- min(max(threshold, 0), 100) / 100

    top_value      <- apply(prediction[, columns_to_select, drop = FALSE], 1, max, na.rm = TRUE)
    top_line       <- columns_to_select[max.col(prediction[, columns_to_select, drop = FALSE], ties.method = "first")]
    predicted_line <- ifelse(top_value >= threshold, top_line, "Undetermined")

    pred_results <- tibble::rownames_to_column(prediction, var = "ID")
    pred_results <- dplyr::mutate(pred_results, `Predicted line` = predicted_line)
    pred_results <- dplyr::mutate(pred_results, dplyr::across(dplyr::all_of(columns_to_select), ~format_percent(.x)))
    if (!is.null(poly_items$r2)) {
      pred_results$R2 <- round(unname(poly_items$r2[pred_results$ID]), 3)
    }

    id_order <- data.frame(
      ID              = rownames(prediction),
      predicted_line  = predicted_line,
      predicted_value = top_value,
      stringsAsFactors = FALSE
    )

    pred_results_long <- tibble::rownames_to_column(prediction, var = "ID")
    pred_results_long <- tidyr::pivot_longer(
      pred_results_long,
      cols      = dplyr::all_of(columns_to_select),
      names_to  = "category",
      values_to = "percent"
    )
    pred_results_long$predicted_line <- id_order$predicted_line[match(pred_results_long$ID, id_order$ID)]

    result_data(pred_results)
    poly_items$pred_results      <- pred_results
    poly_items$pred_results_long <- pred_results_long
    poly_items$id_order          <- id_order
  })

  output$preview <- DT::renderDT({
    req(poly_items$pred_results)
    results_datatable(poly_items$pred_results)
  })
  
  #  Run estimation
  observeEvent(input$run, {
    req(input$reference_file, input$ref_ids_file, input$validation_file)
    shinyjs::disable("download_poly_all")
    output$status <- renderText("Running estimation...")

    # Clear the previous results, so a run that stops (e.g. a Ploidy that does
    #   not match the genotypes) does not leave them in the table and the plot
    poly_items$prediction        <- NULL
    poly_items$r2                <- NULL
    poly_items$pred_results      <- NULL
    poly_items$pred_results_long <- NULL
    poly_items$id_order          <- NULL
    result_data(NULL)
    
    tryCatch({
      # .ped allele letters can only be coded consistently against another .ped,
      #   and each .ped needs its .map so markers are matched by name
      ref_is_ped <- genotype_upload_format(input$reference_file)  == "ped"
      val_is_ped <- genotype_upload_format(input$validation_file) == "ped"
      if (xor(ref_is_ped, val_is_ped)) {
        stop("When using a PLINK .ped file, both the reference and validation genotypes must be .ped files.")
      }
      if (ref_is_ped && is.null(ped_maps$reference)) {
        stop("Upload the .map file for the reference .ped.")
      }
      if (val_is_ped && is.null(ped_maps$validation)) {
        stop("Upload the .map file for the validation .ped.")
      }

      # The Ploidy must match the reference genotypes: for a dosage table, no
      #   dosage above it and some dosage reaching it (the reference panel
      #   defines the coding)
      reference <- reference_input()
      check_upload_ploidy(reference, input$reference_file, input$ploidy, what = "reference genotypes")
      reference <- dplyr::distinct(reference, ID, .keep_all = TRUE)
      reference <- tibble::column_to_rownames(reference, "ID")

      ref_ids <- ref_ids_input()

      # A population without any of its IDs in the reference genotypes has no
      #   allele frequencies, so stop here with the reason
      n_found   <- vapply(ref_ids, function(x) sum(x %in% rownames(reference)), integer(1))
      not_found <- names(n_found)[n_found == 0]
      if (length(not_found) > 0) {
        stop("None of the IDs listed under ", paste0("'", not_found, "'", collapse = ", "),
             " in the Reference IDs file are in the Reference Genotypes.\n\n",
             "The Reference IDs file needs one column per population: the header is the ",
             "population name and the column lists its reference sample IDs (see Example Inputs). ",
             "A file with one column of sample IDs and another of population names has to be ",
             "rearranged to that layout.", call. = FALSE)
      }
      ids_missing <- setdiff(unlist(ref_ids, use.names = FALSE), rownames(reference))

      # Validation .ped is coded with the reference's counted allele per marker;
      #   validation dosages must not go above the Ploidy, but need not reach it
      #   (a few samples may have no homozygote)
      validation_raw <- validation_input()
      check_upload_ploidy(validation_raw, input$validation_file, input$ploidy,
                          what = "validation genotypes", reach = FALSE)

      # Markers are matched by name, so the two files must share some
      shared_markers <- intersect(setdiff(names(reference), "ID"),
                                  setdiff(names(validation_raw), "ID"))
      if (length(shared_markers) == 0) {
        stop("No marker names are shared between the reference and validation genotypes.")
      }
      
      validation_markers  <- validation_raw[, colnames(validation_raw) != "ID", drop = FALSE]
      sample_call_rate    <- rowSums(!is.na(validation_markers)) / ncol(validation_markers)
      removed_samples     <- validation_raw$ID[sample_call_rate < 0.5]
      validation_filtered <- validation_raw[sample_call_rate >= 0.5, , drop = FALSE]
      
      if (nrow(validation_filtered) == 0) {
        stop("No validation samples remain after filtering for genotyping rate >= 50%.")
      }
      
      validation_marker_filtered <- validation_filtered[, colnames(validation_filtered) != "ID", drop = FALSE]
      col_call_counts <- colSums(!is.na(validation_marker_filtered))
      removed_markers <- colnames(validation_marker_filtered)[col_call_counts == 0]
      validation      <- validation_filtered[, c(TRUE, col_call_counts > 0), drop = FALSE]
      
      warning_messages <- c()
      if (length(ids_missing) > 0) {
        warning_messages <- c(warning_messages, paste(
          "WARNING: The following Reference IDs are not in the Reference Genotypes and were not used:\n",
          paste0("  • ", ids_missing, collapse = "\n")
        ))
      }
      if (length(removed_samples) > 0) {
        warning_messages <- c(warning_messages, paste(
          "WARNING: The following validation samples were removed due to genotyping rate < 50%:\n",
          paste0("  \u2022 ", removed_samples, collapse = "\n")
        ))
      }
      if (length(removed_markers) > 0) {
        warning_messages <- c(warning_messages, paste(
          "WARNING: The following markers were removed from validation because they had no successful genotype calls:\n",
          paste0("  \u2022 ", removed_markers, collapse = "\n")
        ))
      }
      
      val_ids <- validation[, 1]
      dup_val <- val_ids[duplicated(val_ids)]
      if (length(dup_val) > 0) {
        dup_val_msg <- paste(
          "Error: The following sample IDs have duplicates in your validation file.",
          "Please check your input file and remove or rename the following IDs:\n",
          paste0("  \u2022 ", dup_val, collapse = "\n")
        )
        output$status <- renderText(dup_val_msg)
        return()
      }
      
      validation <- dplyr::distinct(validation, ID, .keep_all = TRUE)
      validation <- tibble::column_to_rownames(validation, "ID")
      
      freq <- BIGpopA::allele_freq_poly(reference, ref_ids, ploidy = input$ploidy)
      
      na_pos <- which(is.na(freq), arr.ind = TRUE)
      if (nrow(na_pos) > 0) {
        na_report <- lapply(unique(na_pos[, 2]), function(col_idx) {
          rows_with_na <- na_pos[na_pos[, 2] == col_idx, 1]
          paste0(
            "  \u2022 ", colnames(freq)[col_idx], ": ",
            paste(rownames(freq)[rows_with_na], collapse = ", ")
          )
        })
        NaN_freq_msg <- paste(
          "Error: The following markers were not successfully genotyped for at least one reference population, please remove or correct them:",
          paste(na_report, collapse = "\n"),
          "\nPlease remove or correct these markers", sep = "\n"
        )
        output$status <- renderText(NaN_freq_msg)
        return()
      }
      
      prediction <- BIGpopA::solve_composition_poly(validation, freq, ploidy = input$ploidy)
      prediction <- as.data.frame(prediction, check.names = FALSE)
      prediction[] <- lapply(prediction, as.numeric)

      # R2 (model fit) is shown as its own column, not as a line
      poly_items$r2 <- if ("R2" %in% colnames(prediction)) {
        stats::setNames(prediction$R2, rownames(prediction))
      } else {
        NULL
      }
      prediction <- prediction[, !colnames(prediction) %in% c("R2"), drop = FALSE]

      # Line assignment is derived reactively from the stored proportions
      #   (see "Line assignment" below), so the threshold applies without re-running
      poly_items$prediction <- prediction

      final_status <- "Estimation complete. File ready for download."
      if (length(warning_messages) > 0) {
        final_status <- paste(final_status, "\n\n", paste(warning_messages, collapse = "\n\n"))
      }
      output$status <- renderText(final_status)
      shinyjs::enable("download_poly_all")
      
    }, error = function(e) {
      output$status <- renderText(paste("Error during estimation:", e$message))
    })
  })
  
  #  Ancestry plot
  ancestry_plot <- reactive({
    req(poly_items$pred_results_long, poly_items$id_order)
    dat <- poly_items$pred_results_long
    
    if (isTRUE(input$poly_sort_by_predicted)) {
      # Group by predicted line (Undetermined last), highest proportion first
      io     <- poly_items$id_order
      ord    <- io[order(io$predicted_line == "Undetermined", io$predicted_line, -io$predicted_value), , drop = FALSE]
      dat$ID <- factor(dat$ID, levels = ord$ID)
    } else {
      dat$ID <- factor(dat$ID, levels = unique(dat$ID))
    }
    
    p <- ggplot(dat, aes(x = ID, y = percent, fill = category)) +
      geom_bar(stat = "identity") +
      scale_fill_brewer(palette = input$color_choice) +
      scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
      labs(x = "Individual ID", y = "Ancestry Proportion", fill = "Line") +
      theme_minimal() +
      theme(
        axis.text.x = element_text(
          angle = 45, hjust = 1,
          size  = as.numeric(input$poly_label_size %||% 8)
        )
      )
    
    if (!isTRUE(input$poly_show_sample_labels)) {
      p <- p + theme(
        axis.text.x  = element_blank(),
        axis.ticks.x = element_blank()
      )
    }
    p
  })
  
  output$bar_plot <- renderPlot({
    req(poly_items$pred_results_long)
    ancestry_plot()
  })
  
  #  Unified data download (Excel only)
  output$download_poly_all <- shiny::downloadHandler(
    filename = function() {
      paste0("polybreedtools_results_", Sys.Date(), ".zip")
    },
    content = function(file) {
      req(poly_items$pred_results)
      
      tmp_dir <- tempfile("poly_export")
      dir.create(tmp_dir)
      on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)
      
      openxlsx::write.xlsx(
        poly_items$pred_results,
        file     = file.path(tmp_dir, paste0("lineage_estimation_", Sys.Date(), ".xlsx")),
        rowNames = FALSE
      )
      
      zip_files <- list.files(tmp_dir)
      zip::zip(zipfile = file, files = zip_files, root = tmp_dir)
      unlink(tmp_dir, recursive = TRUE)
    },
    contentType = "application/zip"
  )
  
  #  Figure download (unchanged from original)
  output$download_poly_figure <- downloadHandler(
    filename = function() {
      ext <- input$poly_image_type %||% "png"
      paste0("polybreedtools_ancestry_plot_", format(Sys.Date(), "%Y-%m-%d"), ".", ext)
    },
    content = function(file) {
      req(poly_items$pred_results_long)
      p      <- ancestry_plot()
      ext    <- input$poly_image_type   %||% "png"
      width  <- as.numeric(input$poly_image_width  %||% 10)
      height <- as.numeric(input$poly_image_height %||% 5)
      dpi    <- as.numeric(input$poly_image_res    %||% 300)
      save_plot_file(p, file, ext, width = width, height = height, dpi = dpi)
    }
  )
  # The button sits in a dropdown hidden at start-up; keep its link active
  shiny::outputOptions(output, "download_poly_figure", suspendWhenHidden = FALSE)
  
  #  Example files (inst/extdata): previews and downloads
  output$download_examples <- example_download_handler(example_files$polybreedtools,
                                                       "breedtools_examples.zip")

  example_ids_df   <- read_example_table("example_breedtools_ref_ids.txt",   n_rows = 8, n_cols = 3)
  example_genos_df <- read_example_table("example_breedtools_reference.txt", n_rows = 5, n_cols = 6)

  output$example_ids   <- renderTable({ example_ids_df   }, bordered = TRUE)
  output$example_genos <- renderTable({ example_genos_df }, bordered = TRUE, digits = 0)

  output$download_ids   <- example_download_handler("example_breedtools_ref_ids.txt")
  output$download_genos <- example_download_handler(
    c("example_breedtools_reference.txt", "example_breedtools_validation.txt"),
    "breedtools_example_genotypes.zip"
  )
}

## To be copied in the UI
# mod_polybreedtools_ui("polybreedtools_1")

## To be copied in the server
# mod_polybreedtools_server("polybreedtools_1")
