# help_content_find_parentage.R
#' Find Parentage help content
#'
#' Returns the UI content for the Find Parentage help section.
#' Used by both mod_help and the Find Parentage module's own help button.
#'
#' @param collapse_fn A function with signature (panel_id, icon_name, label, body_content).
#'   Defaults to the internal make_collapse_panel.
#' @param id_prefix A string prefix to namespace panel IDs and avoid duplicate DOM ids.
#'
#' @noRd
help_content_find_parentage <- function(collapse_fn = NULL, id_prefix = "") {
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
  
  # Shared genotype table helper
  geno_table <- function(rows) {
    shiny::tags$table(
      class = "table table-bordered table-sm",
      style = "width: auto; font-size: 12px; margin-bottom: 6px;",
      shiny::tags$thead(
        shiny::tags$tr(
          shiny::tags$th("id"),
          shiny::tags$th("marker_1"),
          shiny::tags$th("marker_2"),
          shiny::tags$th("...")
        )
      ),
      shiny::tags$tbody(rows)
    )
  }
  
  geno_row <- function(id, m1, m2, dots = "...", bg = NULL) {
    style <- if (!is.null(bg)) paste0("background-color:", bg, ";") else ""
    shiny::tags$tr(
      style = style,
      shiny::tags$td(id),
      shiny::tags$td(m1),
      shiny::tags$td(m2),
      shiny::tags$td(dots)
    )
  }
  
  result_table <- function(rows) {
    shiny::tags$table(
      class = "table table-bordered table-sm",
      style = "width: auto; font-size: 12px; margin-bottom: 6px;",
      shiny::tags$thead(
        shiny::tags$tr(
          shiny::tags$th("progeny"),
          shiny::tags$th("male_parent"),
          shiny::tags$th("female_parent"),
          shiny::tags$th("error_rate"),
          shiny::tags$th("status")
        )
      ),
      shiny::tags$tbody(rows)
    )
  }
  
  result_row <- function(progeny, sire, dam, error, status, bg = NULL) {
    style <- if (!is.null(bg)) paste0("background-color:", bg, ";") else ""
    shiny::tags$tr(
      style = style,
      shiny::tags$td(progeny),
      shiny::tags$td(sire),
      shiny::tags$td(dam),
      shiny::tags$td(error),
      shiny::tags$td(status)
    )
  }
  
  shiny::tagList(
    
    shiny::h6(shiny::tagList(shiny::icon("circle-info"), " Overview"),
              style = "font-weight: bold;"),
    shiny::p(
      "The Find Parentage module assigns the most likely parents to each progeny individual
      using genotype data and Mendelian error analysis. Upload genotype, parents, and progeny
      files, select a method, set parameters, and run the assignment. Results are categorized
      as Pass, High Error, or Low Markers, and can be exported as one Excel file. The Example
      files link in the Inputs box downloads a small data set to try the tab.",
      style = "font-size: 13px;"
    ),
    shiny::hr(style = "margin: 8px 0;"),
    
    # Steps
    shiny::h6(shiny::tagList(shiny::icon("list-ol"), " Steps"),
              style = "font-weight: bold;"),
    shiny::tags$ol(
      style = "font-size: 13px;",
      shiny::tags$li(shiny::HTML(
        "<strong>Upload a Genotypes File</strong> - either a tab-separated .txt/.tsv or comma-separated
        .csv with an <code>id</code> column followed by marker columns coded as allele-B dosage
        (<code>0</code>, <code>1</code>, ..., <code>ploidy</code>; e.g. <code>0</code>, <code>1</code>,
        <code>2</code> for diploid), or a VCF (<code>.vcf</code> / <code>.vcf.gz</code>). VCF
        <code>GT</code> calls are converted to allele-B (ALT) dosages using the selected Ploidy;
        multiallelic markers are dropped and calls with a different ploidy are set to missing.
        PLINK <code>.ped</code> files are also accepted (diploid only, Ploidy = 2); no
        <code>.map</code> is needed. Missing alleles are coded <code>0</code>, and the
        alphabetically last allele at each marker is counted (e.g. <code>2</code> in 1/2 coding)."
      )),
      shiny::tags$li(shiny::HTML(
        "<strong>Upload a Parents File</strong> - must include an <code>id</code> column and an optional
        <code>sex</code> column (<code>M</code>, <code>F</code>, or <code>A</code>)."
      )),
      shiny::tags$li(shiny::HTML(
        "<strong>Upload a Progeny / Pedigree File</strong> - either a list of progeny with an <code>id</code> column, or a pedigree with <code>id</code>, <code>male_parent</code> and <code>female_parent</code> columns (required for Fill in pedigree)."
      )),
      shiny::tags$li(shiny::HTML(
        "<strong>Select a Method</strong> and configure parameters (error threshold, minimum markers, ploidy, ties, selfing, self-match)."
      )),
      shiny::tags$li(shiny::HTML(
        "<strong>Fill in pedigree only: upload a Founders File</strong> (optional, one id per line). Founders
        with both parents unknown are skipped. Without it, every individual with both parents unknown,
        founders included, gets a full parent search."
      )),
      shiny::tags$li(shiny::HTML("<strong>Click Run Parentage Assignment</strong> to execute the analysis.")),
      shiny::tags$li(shiny::HTML(
        "<strong>Review</strong> the Run Summary panel and the Issue Tables tab for categorized results.
        A table's <em>Search</em> box finds the text in any column, ignoring case; to search one column,
        type in the box under its header. In the Mendelian Error Plot, click a bar to list its progeny."
      )),
      shiny::tags$li(shiny::HTML("<strong>Export</strong> all results as one Excel file."))
    ),
    shiny::hr(style = "margin: 8px 0;"),
    
    # Methods
    shiny::h6(shiny::tagList(shiny::icon("sliders"), " Methods"),
              style = "font-weight: bold;"),
    shiny::p("Click each method to learn when to use it.",
             style = "color: #6c757d; font-size: 12px; margin-bottom: 8px;"),
    
    collapse_fn(
      panel_id     = pid("fp_help_best_pair"),
      icon_name    = "users",
      label        = "Best Pair (Mendelian) - default",
      body_content = shiny::tagList(
        shiny::p(
          "Finds the male-female parent pair that minimises the Mendelian error rate for each progeny.
          Use this when both parents are unknown and sex information is available in the parents file.
          Score: the trio Mendelian error over every marker where the progeny and both candidates have
          a call, heterozygous markers included (the same test as Validate Pedigree).",
          style = "margin-bottom: 0;"
        )
      )
    ),
    
    collapse_fn(
      panel_id     = pid("fp_help_best_male"),
      icon_name    = "person",
      label        = "Best Male Parent",
      body_content = shiny::tagList(
        shiny::p(
          shiny::HTML(
            "Identifies the best male parent for each progeny while the female parent is already known
            or not of interest. Requires <code>sex</code> column in the parents file. Score: the
            single-parent error, using only markers where the candidate and the progeny are both homozygous."
          ),
          style = "margin-bottom: 0;"
        )
      )
    ),
    
    collapse_fn(
      panel_id     = pid("fp_help_best_female"),
      icon_name    = "person",
      label        = "Best Female Parent",
      body_content = shiny::tagList(
        shiny::p(
          shiny::HTML(
            "Identifies the best female parent for each progeny. Requires <code>sex</code> column
            in the parents file. Score: the single-parent error on homozygous markers, as for Best Male Parent."
          ),
          style = "margin-bottom: 0;"
        )
      )
    ),
    
    collapse_fn(
      panel_id     = pid("fp_help_best_match"),
      icon_name    = "dna",
      label        = "Best Match (Homozygous)",
      body_content = shiny::tagList(
        shiny::p(
          "Finds the single parent (sex-agnostic) with the best genotype match to the progeny.
          Suitable for self-pollinating or vegetatively propagated species. Score: the single-parent
          error on homozygous markers. Prefer Best Pair when both parents are among the candidates,
          because it uses all markers and both parents together.",
          style = "margin-bottom: 0;"
        )
      )
    ),
    
    shiny::hr(style = "margin: 8px 0;"),
    
    # Parameters
    shiny::h6(shiny::tagList(shiny::icon("gear"), " Parameters"),
              style = "font-weight: bold;"),
    shiny::p("Click each parameter to see details.",
             style = "color: #6c757d; font-size: 12px; margin-bottom: 8px;"),
    
    collapse_fn(
      panel_id     = pid("fp_help_error_threshold"),
      icon_name    = "percent",
      label        = "Error Threshold (%)",
      body_content = shiny::tagList(
        shiny::p(
          "The maximum allowable Mendelian error rate (%) for a parentage assignment to be classified
          as Pass. Assignments with an error rate above this value are placed in the High Error category.
          Default: 5.0%.",
          style = "margin-bottom: 0;"
        )
      )
    ),
    
    collapse_fn(
      panel_id     = pid("fp_help_min_markers"),
      icon_name    = "hashtag",
      label        = "Min Markers",
      body_content = shiny::tagList(
        shiny::p(
          "Minimum number of informative markers required to make a parentage call. Progeny with
          fewer markers than this value are placed in the Low Markers category. Default: 10.",
          style = "margin-bottom: 0;"
        )
      )
    ),

    collapse_fn(
      panel_id     = pid("fp_help_ploidy"),
      icon_name    = "dna",
      label        = "Ploidy",
      body_content = shiny::tagList(
        shiny::p(
          "Ploidy level of the species, matching how the genotypes are dosage-coded
          (2 = diploid, 4 = tetraploid, ...). Even ploidy uses the full polysomic
          Mendelian test across all co-genotyped markers. Odd ploidy (e.g. triploid),
          where balanced gametes are undefined, automatically switches to a
          homozygosity-only check that flags a marker only when the progeny is
          homozygous and a candidate parent is the opposite homozygote (reduced power).
          The run stops when the Ploidy does not match the genotypes: a dosage above
          it (e.g. a 4 with Ploidy 2), or no dosage reaching it (only 0 to 4 with
          Ploidy 6). Default: 2.",
          style = "margin-bottom: 0;"
        )
      )
    ),

    collapse_fn(
      panel_id     = pid("fp_help_show_ties"),
      icon_name    = "equals",
      label        = "Show Ties",
      body_content = shiny::tagList(
        shiny::p(
          "When checked, all tied best-parent assignments (identical error rates) are reported.
          When unchecked, only the first tied result is returned.",
          style = "margin-bottom: 0;"
        )
      )
    ),
    
    collapse_fn(
      panel_id     = pid("fp_help_fill_pedigree"),
      icon_name    = "puzzle-piece",
      label        = "Fill in Pedigree",
      body_content = shiny::tagList(
        shiny::p(
          "Available when the Progeny File is a pedigree with id, male_parent and female_parent columns
          (for example the validated pedigree from Validate Pedigree). A parent coded 0, NA or empty is unknown.
          A known male searches only females, a known female searches only males, and rows with both parents
          unknown get the full pair search, unless they are listed in the optional Founders File. Rows with
          both parents known are skipped. The Parents File (M/F/A) is still required for the candidates.
          Results add search_mode and known_parent_error_pct; a high known_parent_error_pct suggests the
          known parent is wrong. A known parent without genotypes gives the status known_parent_no_genotype,
          which is listed only in the All Progeny sheet of the results.",
          style = "margin-bottom: 0;"
        )
      )
    ),

    collapse_fn(
      panel_id     = pid("fp_help_top_n"),
      icon_name    = "list-ol",
      label        = "Top N Matches",
      body_content = shiny::tagList(
        shiny::p(
          "Number of best candidates reported per progeny (default 1). With N > 1, candidates are ranked by
          Mendelian error (ties broken by markers tested). Rank 1 stays in the main columns and ranks 2 to N are
          added as suffix columns (e.g. male_parent_2, female_parent_2, mendelian_error_pct_2, markers_tested_2).
          Ties are ranked like any other candidate, so Show Ties has no effect when N > 1.
          Status refers to rank 1 only. The tied_candidates column gives the number of candidates that share the
          lowest error; values above 1 mean the best assignment is ambiguous.",
          style = "margin-bottom: 0;"
        )
      )
    ),

    collapse_fn(
      panel_id     = pid("fp_help_selfing"),
      icon_name    = "rotate",
      label        = "Allow Parent Selfing",
      body_content = shiny::tagList(
        shiny::p(
          "When checked, the same individual is allowed to appear as both the male and female parent
          (i.e., selfing is a valid assignment). Default: unchecked.",
          style = "margin-bottom: 0;"
        )
      )
    ),
    
    collapse_fn(
      panel_id     = pid("fp_help_self_match"),
      icon_name    = "ban",
      label        = "Exclude Self-Match",
      body_content = shiny::tagList(
        shiny::p(
          "When checked, a progeny individual is excluded from being matched to itself as a parent,
          preventing trivial self-assignments. Default: checked.",
          style = "margin-bottom: 0;"
        )
      )
    ),
    
    shiny::hr(style = "margin: 8px 0;"),
    
    # Result categories
    shiny::h6(shiny::tagList(shiny::icon("table-list"), " Result Categories"),
              style = "font-weight: bold;"),
    shiny::p("Click each category to see an example.",
             style = "color: #6c757d; font-size: 12px; margin-bottom: 8px;"),
    
    collapse_fn(
      panel_id     = pid("fp_help_pass"),
      icon_name    = "circle-check",
      label        = "Pass - confident assignment within error threshold",
      body_content = shiny::tagList(
        shiny::p(
          "Progeny whose best parent assignment has a Mendelian error rate at or below the threshold
          and has sufficient markers.",
          style = "margin-bottom: 6px;"
        ),
        shiny::tags$strong("Example:"),
        result_table(
          result_row("P001", "M01", "F01", "2.1%", "Pass", bg = "#d4edda")
        )
      )
    ),
    
    collapse_fn(
      panel_id     = pid("fp_help_high_error"),
      icon_name    = "triangle-exclamation",
      label        = "High Error - assignment exceeds error threshold",
      body_content = shiny::tagList(
        shiny::p(
          "Progeny whose best parent assignment exceeds the error threshold. These may indicate
          incorrect candidate parents, genotyping errors, or true non-parentage.",
          style = "margin-bottom: 6px;"
        ),
        shiny::tags$strong("Example:"),
        result_table(
          result_row("P002", "M03", "F02", "18.4%", "High Error", bg = "#f8d7da")
        )
      )
    ),
    
    collapse_fn(
      panel_id     = pid("fp_help_low_markers"),
      icon_name    = "exclamation",
      label        = "Low Markers - insufficient markers for a reliable call",
      body_content = shiny::tagList(
        shiny::p(
          "Progeny with fewer informative markers than the Min Markers threshold. The assignment
          cannot be made reliably and is flagged for review.",
          style = "margin-bottom: 6px;"
        ),
        shiny::tags$strong("Example:"),
        result_table(
          result_row("P003", "NA", "NA", "NA", "Low Markers", bg = "#fff3cd")
        )
      )
    ),
    
    shiny::hr(style = "margin: 8px 0;"),
    
    # Export
    shiny::h6(shiny::tagList(shiny::icon("download"), " Export Contents"),
              style = "font-weight: bold;"),
    shiny::tags$ul(
      style = "font-size: 13px;",
      shiny::tags$li(shiny::HTML("<strong>Download Results (Excel)</strong> - one workbook: <em>All Progeny</em>
        (every progeny, including statuses that have no table in the app such as
        <code>known_parent_no_genotype</code>, with an <code>issue</code> column, e.g.
        <em>high error: best error 12.50% &gt; 5%</em> or the number of tied candidates), the
        <em>Pass</em>, <em>High Error</em> and <em>Low Markers</em> sheets, and a <em>Settings</em>
        sheet with the method and parameters of the run."))
    )
  )
}