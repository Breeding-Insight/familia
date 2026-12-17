# help_content_polybreedtools.R
#' PolyBreedTools help content
#'
#' Returns the UI content for the PolyBreedTools help section.
#' Used by both mod_help and the PolyBreedTools module's own help button.
#'
#' @param collapse_fn A function with signature (panel_id, icon_name, label, body_content).
#'   Defaults to the internal make_collapse_panel.
#' @param id_prefix A string prefix to namespace panel IDs and avoid duplicate DOM ids.
#'
#' @noRd
help_content_polybreedtools <- function(collapse_fn = NULL, id_prefix = "") {
  pid <- function(x) if (nchar(id_prefix) > 0) paste0(id_prefix, "_", x) else x
  
  if (is.null(collapse_fn)) {
    collapse_fn <- function(panel_id, icon_name, label, body_content) {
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
  }
  
  # -- Shared input format table helper ----------------------------------
  geno_table <- function(rows) {
    shiny::tags$table(
      class = "table table-bordered table-sm",
      style = "width: auto; font-size: 12px; margin-bottom: 6px;",
      shiny::tags$thead(
        shiny::tags$tr(
          shiny::tags$th("ID"),
          shiny::tags$th("Marker1"),
          shiny::tags$th("Marker2"),
          shiny::tags$th("Marker3")
        )
      ),
      shiny::tags$tbody(rows)
    )
  }
  
  geno_row <- function(id, m1, m2, m3, bg = NULL) {
    style <- if (!is.null(bg)) paste0("background-color:", bg, ";") else ""
    shiny::tags$tr(
      style = style,
      shiny::tags$td(id),
      shiny::tags$td(m1),
      shiny::tags$td(m2),
      shiny::tags$td(m3)
    )
  }
  
  ref_ids_table <- function(rows) {
    shiny::tags$table(
      class = "table table-bordered table-sm",
      style = "width: auto; font-size: 12px; margin-bottom: 6px;",
      shiny::tags$thead(
        shiny::tags$tr(
          shiny::tags$th("Group1"),
          shiny::tags$th("Group2")
        )
      ),
      shiny::tags$tbody(rows)
    )
  }
  
  ref_ids_row <- function(g1, g2, bg = NULL) {
    style <- if (!is.null(bg)) paste0("background-color:", bg, ";") else ""
    shiny::tags$tr(
      style = style,
      shiny::tags$td(g1),
      shiny::tags$td(g2)
    )
  }
  
  shiny::tagList(
    
    shiny::h6(shiny::tagList(shiny::icon("circle-info"), " Overview"),
              style = "font-weight: bold;"),
    shiny::p(
      "PolyBreedTools estimates the proportion of each line or breed in a validation population
       using a reference panel of known genotypes. It supports any ploidy level and produces
       both a results table and a stacked ancestry bar plot. The Example files link in the
       Inputs box downloads a small tetraploid data set (set Ploidy to 4).",
      style = "font-size: 13px;"
    ),
    shiny::hr(style = "margin: 8px 0;"),
    
    # -- Steps --------------------------------------------------------
    shiny::h6(shiny::tagList(shiny::icon("list-ol"), " Steps"),
              style = "font-weight: bold;"),
    shiny::tags$ol(
      style = "font-size: 13px;",
      shiny::tags$li(shiny::HTML(
        "<strong>Upload Reference Genotypes</strong> - either a tab-separated <code>.txt</code> or
  comma-separated <code>.csv</code> file with samples in rows and SNP markers in columns (an
  <code>ID</code> column in any case, missing values coded as <code>NA</code>), a VCF
  (<code>.vcf</code> / <code>.vcf.gz</code>), or a PLINK <code>.ped</code> file (diploid only).
  For a <code>.ped</code>, a <strong>Reference Map (.map)</strong> input appears; upload the matching
  <code>.map</code> file there."
      )),
      shiny::tags$li(shiny::HTML(
        "<strong>Upload Reference IDs</strong> - a tab-separated <code>.txt</code> or comma-separated
  <code>.csv</code> file assigning each reference sample to a group/line. Each column is one group;
  values are sample IDs."
      )),
      shiny::tags$li(shiny::HTML(
        "<strong>Upload Validation Genotypes</strong> - same formats as the reference genotype file.
  Reference and validation files can be different formats (e.g. a VCF reference and a
  .txt validation file), but marker names must match. If either file is a <code>.ped</code>,
  both must be <code>.ped</code> files, each with its <code>.map</code> (a <strong>Validation Map
  (.map)</strong> input appears for a validation <code>.ped</code>)."
      )),
      shiny::tags$li(shiny::HTML(
        "<strong>Set Ploidy</strong> - enter the ploidy level of the species (e.g., 2 for diploid, 4 for tetraploid).
         It must match the dosages (0 to the ploidy): the run stops when a dosage is above the Ploidy,
         or when the highest dosage of the reference genotypes does not reach it."
      )),
      shiny::tags$li(shiny::HTML(
        "<strong>Set Assignment threshold (%)</strong> - each sample is assigned to the line with its
  highest estimated proportion only if that proportion is at least this value; otherwise its
  Predicted line is <code>Undetermined</code>. The default is 50; use 0 to always assign the highest line.
  Changing the threshold updates the results immediately, without re-running the estimation."
      )),
      shiny::tags$li(shiny::HTML("<strong>Run Estimation</strong> - computes ancestry proportions for each validation sample.")),
      shiny::tags$li(shiny::HTML("<strong>Review</strong> the Results Table and Ancestry Plot tabs.
  The table's <em>Search</em> box finds the text in any column, ignoring case; to search one column,
  type in the box under its header.")),
      shiny::tags$li(shiny::HTML("<strong>Export</strong> results as an <code>.xlsx</code> file or save the plot image."))
    ),
    shiny::hr(style = "margin: 8px 0;"),
    
    # -- Input Format Details -----------------------------------------
    shiny::h6(
      shiny::tagList(shiny::icon("file-lines"), " Input Format Details"),
      style = "font-weight: bold;"
    ),
    shiny::p("Click each input type to see a format example.",
             style = "color: #6c757d; font-size: 12px; margin-bottom: 8px;"),
    
    collapse_fn(
      panel_id     = pid("pbt_help_ref_genos"),
      icon_name    = "dna",
      label        = "Reference & Validation Genotypes (.txt / .csv)",
      body_content = shiny::tagList(
        shiny::p(
          "Tab-separated (.txt) or comma-separated (.csv) file with an ID column followed by one column per SNP marker.
           Genotypes are encoded as dosage counts (e.g., 0, 1, 2 for diploid).
           Missing genotypes should be coded as NA.",
          style = "margin-bottom: 6px;"
        ),
        shiny::tags$strong("Example:"),
        geno_table(shiny::tagList(
          geno_row("Sample1", "0", "NA", "1"),
          geno_row("Sample2", "1", "1",  "0"),
          geno_row("Sample3", "2", "0",  "NA")
        )),
        shiny::p(
          "The ID column name is not case sensitive (ID, id, Id). All other columns are treated as SNP markers.",
          style = "color: #6c757d; font-size: 11px;"
        )
      )
    ),

    collapse_fn(
      panel_id     = pid("pbt_help_vcf"),
      icon_name    = "file-code",
      label        = "Reference & Validation Genotypes (.vcf / .vcf.gz)",
      body_content = shiny::tagList(
        shiny::p(
          "Standard VCF with a GT field. Each call is converted to the dosage of the ALT
           (allele B) allele using the selected Ploidy, e.g. 0/1 = 1 for diploid and
           0/1/1/1 = 3 for tetraploid. Sample names come from the VCF header and marker
           names from the ID column (or CHROM_POS when IDs are missing or duplicated).",
          style = "margin-bottom: 6px;"
        ),
        shiny::p(
          "Multiallelic markers are dropped, and calls whose ploidy differs from the selected
           Ploidy are set to missing. Marker names must match between the reference and
           validation files.",
          style = "color: #6c757d; font-size: 11px;"
        )
      )
    ),

    collapse_fn(
      panel_id     = pid("pbt_help_ped"),
      icon_name    = "table-cells",
      label        = "Reference & Validation Genotypes (PLINK .ped + .map)",
      body_content = shiny::tagList(
        shiny::p(
          "PLINK 1 .ped file: six pedigree columns (only the individual ID in column 2 is
           used) followed by two allele columns per marker. Diploid only, so Ploidy must be 2.
           Missing alleles are coded 0. When a .ped is uploaded, a Map (.map) input appears
           below it; the .map is required and supplies the marker names (column 2, or
           CHROM_POSITION when the name is missing).",
          style = "margin-bottom: 6px;"
        ),
        shiny::p(
          "If either genotype file is a .ped, both must be .ped files. Markers are matched by
           their .map names, so the two files can list markers in a different order. The
           counted allele at each marker is taken from the reference file and applied to the
           validation file, so both are coded the same way even when a marker is monomorphic
           in the validation samples.",
          style = "color: #6c757d; font-size: 11px;"
        )
      )
    ),

    collapse_fn(
      panel_id     = pid("pbt_help_ref_ids"),
      icon_name    = "users",
      label        = "Reference IDs (.txt / .csv)",
      body_content = shiny::tagList(
        shiny::p(
          "Tab-separated (.txt) or comma-separated (.csv) file where each column represents one
           reference group or line. Column headers are the group names. Each column lists the sample
           IDs belonging to that group. Columns may have different lengths - empty cells are ignored.",
          style = "margin-bottom: 6px;"
        ),
        shiny::tags$strong("Example:"),
        ref_ids_table(shiny::tagList(
          ref_ids_row("SampleAlpha", "SampleOne"),
          ref_ids_row("S3",          "SampleTwo"),
          ref_ids_row("ExampleFour", "SampleThree")
        )),
        shiny::p(
          "Sample IDs in this file must match IDs present in the Reference Genotypes file. IDs that
           are not found are listed in the Status panel and not used. If none of the IDs of a group
           are found, the run stops and names the group: a file with one column of sample IDs and
           another of group names has to be rearranged to one column per group.",
          style = "color: #6c757d; font-size: 11px;"
        )
      )
    ),
    
    shiny::hr(style = "margin: 8px 0;"),
    
    # -- Warnings & Automatic Filtering ------------------------------
    shiny::h6(
      shiny::tagList(shiny::icon("triangle-exclamation"), " Automatic Filtering & Warnings"),
      style = "font-weight: bold;"
    ),
    shiny::p("Click each item to learn what is filtered automatically.",
             style = "color: #6c757d; font-size: 12px; margin-bottom: 8px;"),
    
    collapse_fn(
      panel_id     = pid("pbt_help_low_callrate"),
      icon_name    = "filter",
      label        = "Low Call Rate Samples Removed",
      body_content = shiny::tagList(
        shiny::p(
          "Validation samples with a genotyping call rate below 50% are automatically removed
           before estimation. A warning listing the removed sample IDs will appear in the Status panel.",
          style = "margin-bottom: 6px;"
        ),
        shiny::p(
          "If too many samples are removed, check your validation file for excessive missing data.",
          style = "color: #856404; font-size: 11px;"
        )
      )
    ),
    
    collapse_fn(
      panel_id     = pid("pbt_help_empty_markers"),
      icon_name    = "filter",
      label        = "Empty Markers Removed",
      body_content = shiny::tagList(
        shiny::p(
          "After sample filtering, any marker (column) with no successful genotype calls across
           all remaining validation samples is removed. A warning listing the removed markers
           will appear in the Status panel.",
          style = "margin-bottom: 6px;"
        ),
        shiny::p(
          "If many markers are removed, verify that reference and validation files share the same marker set.",
          style = "color: #856404; font-size: 11px;"
        )
      )
    ),
    
    collapse_fn(
      panel_id     = pid("pbt_help_dup_ids"),
      icon_name    = "exclamation",
      label        = "Duplicate Sample IDs",
      body_content = shiny::tagList(
        shiny::p(
          "If duplicate sample IDs are detected in the validation file, estimation is halted
           and an error message listing the duplicated IDs is shown in the Status panel.",
          style = "margin-bottom: 6px;"
        ),
        shiny::p(
          "Remove or rename duplicate IDs in your validation file before re-running.",
          style = "color: #721c24; font-size: 11px;"
        )
      )
    ),
    
    shiny::hr(style = "margin: 8px 0;"),
    
    # -- Export Contents ----------------------------------------------
    shiny::h6(shiny::tagList(shiny::icon("download"), " Export Contents"),
              style = "font-weight: bold;"),
    shiny::tags$ul(
      style = "font-size: 13px;",
      shiny::tags$li(shiny::HTML(
        "<strong>Results Table</strong> - <em>Download Results</em> gives a zip with
         <code>lineage_estimation_&lt;date&gt;.xlsx</code>. It contains each validation sample's estimated
         ancestry proportion per group, its predicted line (<code>Undetermined</code> when the highest
         proportion is below the assignment threshold) and <code>R2</code>."
      )),
      shiny::tags$li(shiny::HTML(
        "<strong>R2</strong> - how well the estimated mix of reference lines explains the sample: the squared
         correlation between its dosages divided by the ploidy and the line frequencies weighted by its
         estimated proportions. It describes the fit, not the accuracy of the proportions, and is usually well
         below 1 even for pure samples. Compare it between samples: a much lower R2 than the rest suggests a
         line missing from the reference panel or poor-quality genotypes."
      )),
      shiny::tags$li(shiny::HTML(
        "<strong>Ancestry Plot</strong> - stacked bar chart of ancestry proportions.
         Exportable as <code>png</code>, <code>jpeg</code>, <code>svg</code>, or <code>pdf</code>
         via <em>Save Image</em>. Resolution, width, and height are configurable."
      ))
    )
  )
}
