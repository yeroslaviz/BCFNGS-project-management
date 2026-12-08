# app_modified.R
ngs_max_upload_mb <- suppressWarnings(as.numeric(Sys.getenv(
  "NGS_MAX_UPLOAD_MB",
  "5"
)))
if (!is.finite(ngs_max_upload_mb) || ngs_max_upload_mb <= 0) {
  ngs_max_upload_mb <- 5
}
ngs_max_upload_bytes <- floor(ngs_max_upload_mb * 1024^2)
options(shiny.maxRequestSize = ngs_max_upload_bytes)

library(shiny)
library(shinyjs)
library(DBI)
library(RSQLite)
library(digest)
library(DT)
library(shinyWidgets)

if (!requireNamespace("readxl", quietly = TRUE)) {
  stop("The readxl package is required to validate NGS sample sheets.")
}

source("sample_sheet_helpers.R", local = TRUE)

# Email and LDAP are not needed for local UI testing. Keep both dependencies
# mandatory in every other mode so production cannot silently lose features.
local_dependency_bypass <-
  tolower(Sys.getenv("APP_ENV", "")) == "dev" &&
  tolower(Sys.getenv("AUTH_MODE", "local")) == "local"

mailr_available <- requireNamespace("mailR", quietly = TRUE)
if (!mailr_available && !local_dependency_bypass) {
  stop("The mailR package is required outside local development mode.")
}

ldapr_available <- requireNamespace("ldapr", quietly = TRUE)
if (!ldapr_available && !local_dependency_bypass) {
  stop("The ldapr package is required outside local development mode.")
}

send_app_mail <- function(...) {
  if (!mailr_available) {
    message("APP_ENV=dev: email notification skipped because mailR is unavailable.")
    return(invisible(NULL))
  }

  mailR::send.mail(...)
}

# Shared announcement/service blocks (shown after login in both local + LDAP modes)
# Content lives in SQLite and is editable by admins via the UI.
default_announcement_seed <- function() {
  list(
    list(
      panel_key = "announcement",
      title = "Announcement",
      subtitle = "**Updated February 2026**",
      display_order = 1L,
      items = c(
        "**QC submission**: Everyday **9:00 - 11:00**, Result will be available **13:00-15:00** in your datashare folder or ask a link.",
        "**8-strip tube**: If you submit more than **(>=) 4 samples for Qubit**, please use 8-strip PCR tube.",
        paste(
          "**NGS data in your personal pool folder:**",
          "(Windows) \\\\samba-pool-dnaseq\\pool-dnaseq\\",
          "(Mac) smb://samba-pool-dnaseq/pool-dnaseq/",
          "or, via datashare - ask a link.",
          sep = "\n"
        ),
        "**NGS Facility will not store your samples and data.** Please submit **aliquot** of your sample and **back-up** the data in your group storage space. We will discard the sample and data every two weeks."
      )
    ),
    list(
      panel_key = "service_info",
      title = "",
      subtitle = "",
      display_order = 2L,
      items = c(
        paste(
          "The NGS lab of the Core Facility is providing sequencing as a service. We highly recommend to contact us before the start of your experiment. In collaboration with the Bioinformatics Core Facility, we provide:",
          "",
          "- Assistance with experimental design of the studies (required number of samples and replicates)",
          "- Assistance with the use of NGS open source analysis tools",
          "- Data analysis on collaborative basis",
          sep = "\n"
        ),
        "If you have any further questions, please do not hesitate to contact us @ [**@NGS**](mailto:ngs@biochem.mpg.de) !",
        paste(
          "- To start, Click on **'Create New Project'**.",
          "- For better overview, we recommend keeping the project Name to this preferred format - **YYYYMMDD_AB_CD** - AB-Groupleader's initial, CD-Researcher's initial)",
          "- After creating the project an email will be sent to you as well as your group leader for approval. The NGS facility will also get a copy of this mail notifying them of a new project.",
          sep = "\n"
        )
      )
    )
  )
}

announcement_box_background_choices <- c(
  "Default (white)" = "default",
  "Light blue" = "light-blue",
  "Light yellow" = "light-yellow",
  "Light green" = "light-green",
  "Light red" = "light-red",
  "Lavender" = "lavender",
  "Light gray" = "light-gray",
  "Dark blue" = "dark-blue"
)

normalize_announcement_box_background <- function(value) {
  if (is.null(value) || length(value) == 0 || is.na(value[1])) {
    return("default")
  }
  value <- as.character(value[1])
  if (length(value) != 1 || is.na(value) ||
      !value %in% unname(announcement_box_background_choices)) {
    return("default")
  }
  value
}

announcement_box_background_label <- function(value) {
  value <- normalize_announcement_box_background(value)
  names(announcement_box_background_choices)[
    match(value, unname(announcement_box_background_choices))
  ]
}

is_safe_markdown_href <- function(href) {
  href <- trimws(tolower(href))
  grepl("^(https?://|mailto:|smb://)", href)
}

escape_inline_markdown <- function(text) {
  escaped <- htmltools::htmlEscape(ifelse(
    is.null(text) || is.na(text),
    "",
    as.character(text)
  ))
  gsub("\\*\\*([^*]+)\\*\\*", "<strong>\\1</strong>", escaped, perl = TRUE)
}

render_inline_markdown <- function(text) {
  if (is.null(text) || is.na(text)) {
    return("")
  }

  remaining <- as.character(text)
  out <- character()
  patterns <- list(
    link = "\\[([^\\]]+)\\]\\(([^)]+)\\)",
    color = "\\[color=(#[0-9A-Fa-f]{6})\\](.*?)\\[/color\\]"
  )

  while (nchar(remaining) > 0) {
    matches <- lapply(patterns, function(pattern) {
      match_pos <- regexec(pattern, remaining, perl = TRUE)
      list(
        pos = match_pos,
        vals = regmatches(remaining, match_pos)[[1]]
      )
    })
    starts <- vapply(matches, function(match) {
      if (length(match$vals) == 0) Inf else as.integer(match$pos[[1]][1])
    }, numeric(1))

    if (all(is.infinite(starts))) {
      out <- c(out, escape_inline_markdown(remaining))
      break
    }

    match_type <- names(which.min(starts))
    selected_match <- matches[[match_type]]
    match_pos <- selected_match$pos
    match_vals <- selected_match$vals
    start <- as.integer(match_pos[[1]][1])
    len <- attr(match_pos[[1]], "match.length")[1]

    if (start > 1) {
      out <- c(out, escape_inline_markdown(substr(remaining, 1, start - 1)))
    }

    if (identical(match_type, "link")) {
      label <- match_vals[2]
      href <- trimws(match_vals[3])

      if (is_safe_markdown_href(href)) {
        out <- c(
          out,
          paste0(
            '<a href="',
            htmltools::htmlEscape(href, attribute = TRUE),
            '">',
            escape_inline_markdown(label),
            "</a>"
          )
        )
      } else {
        out <- c(out, escape_inline_markdown(match_vals[1]))
      }
    } else {
      color <- toupper(match_vals[2])
      colored_text <- match_vals[3]
      out <- c(
        out,
        paste0(
          '<span class="markdown-colored-text" style="color:',
          color,
          ' !important;">',
          render_inline_markdown(colored_text),
          "</span>"
        )
      )
    }

    next_start <- start + len
    remaining <- if (next_start <= nchar(remaining)) {
      substr(remaining, next_start, nchar(remaining))
    } else {
      ""
    }
  }

  paste(out, collapse = "")
}

markdown_lite_to_html <- function(markdown_text) {
  if (is.null(markdown_text) || is.na(markdown_text)) {
    return("")
  }

  markdown_text <- gsub("\r\n?", "\n", as.character(markdown_text))
  if (trimws(markdown_text) == "") {
    return("")
  }

  lines <- strsplit(markdown_text, "\n", fixed = TRUE)[[1]]
  html_parts <- character()
  paragraph_buffer <- character()
  list_buffer <- character()
  list_type <- NULL

  flush_paragraph <- function() {
    if (length(paragraph_buffer) == 0) {
      return()
    }
    paragraph_html <- paste(
      vapply(paragraph_buffer, render_inline_markdown, character(1)),
      collapse = "<br/>"
    )
    html_parts <<- c(html_parts, paste0("<p>", paragraph_html, "</p>"))
    paragraph_buffer <<- character()
  }

  flush_list <- function() {
    if (length(list_buffer) == 0) {
      return()
    }
    tag_name <- if (identical(list_type, "ol")) "ol" else "ul"
    item_html <- vapply(
      list_buffer,
      function(item_text) {
        paste0("<li>", render_inline_markdown(item_text), "</li>")
      },
      character(1)
    )
    html_parts <<- c(
      html_parts,
      paste0(
        "<",
        tag_name,
        ">",
        paste(item_html, collapse = ""),
        "</",
        tag_name,
        ">"
      )
    )
    list_buffer <<- character()
    list_type <<- NULL
  }

  for (line in lines) {
    trimmed <- trimws(line)

    if (trimmed == "") {
      flush_paragraph()
      flush_list()
      next
    }

    if (grepl("^[-*+]\\s+", trimmed)) {
      flush_paragraph()
      if (!is.null(list_type) && !identical(list_type, "ul")) {
        flush_list()
      }
      list_type <- "ul"
      list_buffer <- c(list_buffer, sub("^[-*+]\\s+", "", trimmed))
      next
    }

    if (grepl("^[0-9]+\\.\\s+", trimmed)) {
      flush_paragraph()
      if (!is.null(list_type) && !identical(list_type, "ol")) {
        flush_list()
      }
      list_type <- "ol"
      list_buffer <- c(list_buffer, sub("^[0-9]+\\.\\s+", "", trimmed))
      next
    }

    flush_list()
    paragraph_buffer <- c(paragraph_buffer, trimmed)
  }

  flush_paragraph()
  flush_list()

  paste(html_parts, collapse = "\n")
}

announcement_blocks <- function(announcement_data) {
  if (length(announcement_data) == 0) {
    return(NULL)
  }

  tagList(lapply(announcement_data, function(entry) {
    panel <- entry$panel
    panel_items <- entry$items

    panel_class <- if (
      !is.null(panel$panel_key) && panel$panel_key == "announcement"
    ) {
      "announcement-panel"
    } else {
      "service-panel"
    }

    content_nodes <- list()

    if (
      !is.null(panel$title) && !is.na(panel$title) && trimws(panel$title) != ""
    ) {
      content_nodes <- c(
        content_nodes,
        list(div(class = "panel-title", panel$title))
      )
    }

    if (
      !is.null(panel$subtitle) &&
        !is.na(panel$subtitle) &&
        trimws(panel$subtitle) != ""
    ) {
      content_nodes <- c(
        content_nodes,
        list(
          div(
            class = "panel-updated",
            HTML(markdown_lite_to_html(panel$subtitle))
          )
        )
      )
    }

    if (nrow(panel_items) == 0) {
      content_nodes <- c(
        content_nodes,
        list(div(class = "info-box", tags$em("No content configured.")))
      )
    } else {
      for (i in seq_len(nrow(panel_items))) {
        background_style <- normalize_announcement_box_background(
          if ("background_style" %in% names(panel_items)) {
            panel_items$background_style[i]
          } else {
            "default"
          }
        )
        content_nodes <- c(
          content_nodes,
          list(
            div(
              class = paste0("info-box info-box--", background_style),
              HTML(markdown_lite_to_html(panel_items$markdown_text[i]))
            )
          )
        )
      }
    }

    do.call(div, c(list(class = panel_class), content_nodes))
  }))
}

# UI definition
ui <- fluidPage(
  useShinyjs(),
  tags$head(
    #    tags$link(rel = "stylesheet", type = "text/css", href = "styles.css"),
    tags$style(
      "
  @font-face {
    font-family: 'Inter';
    src: url('Inter/Inter-VariableFont_opsz,wght.ttf') format('truetype');
    font-weight: 100 900;
    font-style: normal;
    font-display: swap;
  }
  @font-face {
    font-family: 'Inter';
    src: url('Inter/Inter-Italic-VariableFont_opsz,wght.ttf') format('truetype');
    font-weight: 100 900;
    font-style: italic;
    font-display: swap;
  }
  /* Reset colors and ensure visibility */
  body {
    color: #333333 !important;
    background-color: #ffffff !important;
  }
  
  .app-header {
    background-color: #2c3e50 !important;
    color: white !important;
    padding: 10px 0;
  }
  
  .login-info {
    font-size: 0.9em;
    line-height: 1.5;
    color: #333333 !important;
  }
  .login-info ul {
    margin: 10px 0;
    padding-left: 20px;
  }
  .login-info li {
    margin-bottom: 5px;
    color: #333333 !important;
  }
  .login-info a {
    color: #3498db;
    text-decoration: none;
  }
  .login-info a:hover {
    text-decoration: underline;
  }
  .modal-body .form-group {
    margin-bottom: 15px;
  }
  .shiny-input-container {
    width: 100% !important;
  }
  .action-buttons {
    margin: 20px 0;
    display: flex;
    gap: 10px;
    flex-wrap: wrap;
  }
  .projects-table {
    margin-top: 20px;
  }
  .admin-management-table {
    margin: 15px 0;
  }
  .dataTables_wrapper {
    overflow-x: auto;
  }
  /* Project list readability (scoped: do not affect admin modal tables) */
  #projects_table_wrapper,
  #admin_projects_table_wrapper {
    width: 100%;
  }
  #projects_table_wrapper .dataTables_scrollBody,
  #admin_projects_table_wrapper .dataTables_scrollBody {
    overflow-x: auto !important;
  }
  #projects_table.dataTable,
  #admin_projects_table.dataTable {
    width: 100% !important;
  }
  #projects_table.dataTable th,
  #projects_table.dataTable td,
  #admin_projects_table.dataTable th,
  #admin_projects_table.dataTable td {
    white-space: normal !important;
    word-break: break-word;
    vertical-align: top;
    font-size: 12px;
    line-height: 1.35;
    padding: 6px 8px;
  }
  #shiny-modal .sample-sheet-diagnostics-modal {
    width: 96vw;
    max-width: 1680px;
  }
  #sample_sheet_diagnostics_table_wrapper {
    width: 100%;
    overflow-x: auto;
  }
  #sample_sheet_diagnostics_table.dataTable {
    width: 100% !important;
  }
  #sample_sheet_diagnostics_table.dataTable th,
  #sample_sheet_diagnostics_table.dataTable td {
    padding: 4px 6px !important;
    font-size: 12px;
    line-height: 1.25;
    vertical-align: top;
  }
  #sample_sheet_diagnostics_table.dataTable td {
    white-space: normal;
    overflow-wrap: anywhere;
  }
  #sample_sheet_diagnostics_table.dataTable .ngs-diagnostics-nowrap {
    white-space: nowrap !important;
    overflow-wrap: normal;
  }
  #shiny-modal .cost-review-modal {
    width: 96vw;
    max-width: 1680px;
  }
  #cost_review_table_admin_wrapper {
    width: 100%;
    overflow-x: auto;
  }
  #cost_review_table_admin.dataTable {
    width: 100% !important;
  }
  #cost_review_table_admin.dataTable th,
  #cost_review_table_admin.dataTable td {
    padding: 4px 6px !important;
    font-size: 12px;
    line-height: 1.25;
    vertical-align: top;
  }
  #cost_review_table_admin.dataTable td {
    white-space: normal;
    overflow-wrap: anywhere;
  }
  #cost_review_table_admin.dataTable .cost-review-nowrap {
    white-space: nowrap !important;
    overflow-wrap: normal;
  }
  .status-application-received { background-color: #fff3cd !important; color: #333333 !important; }
  .status-under-review { background-color: #cce7ff !important; color: #333333 !important; }
  .status-approved { background-color: #d4edda !important; color: #333333 !important; }
  .status-rejected { background-color: #f8d7da !important; color: #333333 !important; }
  .status-sequencing-in-progress { background-color: #e2e3e5 !important; color: #333333 !important; }
  .status-data-delivered { background-color: #d1ecf1 !important; color: #333333 !important; }
  .status-project-completed { background-color: #d4edda !important; color: #333333 !important; }
  .edit-status-current {
    margin-bottom: 8px;
  }
  .edit-status-readonly-label {
    display: block;
    margin-bottom: 6px;
    font-weight: 700;
  }
  .edit-status-badge {
    display: inline-flex;
    align-items: center;
    min-height: 24px;
    border-radius: 999px;
    padding: 3px 10px;
    color: #263238 !important;
    font-weight: 700;
    font-size: 12px;
    white-space: nowrap;
  }
  .edit-status-history {
    margin: 2px 0 18px 0;
    padding: 0;
  }
  .edit-status-history-title {
    margin: 0 0 6px 0;
    color: #607d8b !important;
    font-size: 12px;
    font-weight: 700;
  }
  .edit-status-history-row {
    display: grid;
    grid-template-columns: max-content max-content;
    gap: 10px;
    justify-content: start;
    align-items: center;
    min-height: 34px;
    padding: 4px 0;
  }
  .edit-status-history-date {
    color: #607d8b !important;
    font-size: 14px;
    font-variant-numeric: tabular-nums;
    white-space: nowrap;
  }
  .home-page {
    text-align: center;
    padding: 40px 20px;
    color: #333333 !important;
  }
  .home-title {
    color: #2c3e50 !important;
    margin-bottom: 30px;
    font-size: 2.5em;
  }
  .home-subtitle {
    color: #34495e !important;
    font-size: 1.3em;
    margin-bottom: 40px;
    line-height: 1.6;
  }
  .home-features {
    display: flex;
    justify-content: center;
    gap: 30px;
    margin-top: 40px;
    flex-wrap: wrap;
  }
  .feature-card {
    background: white;
    padding: 30px;
    border-radius: 10px;
    box-shadow: 0 4px 6px rgba(0,0,0,0.1);
    width: 300px;
    text-align: center;
    color: #333333 !important;
  }
  .feature-icon {
    font-size: 3em;
    color: #3498db;
    margin-bottom: 20px;
  }
  .feature-title {
    font-size: 1.5em;
    color: #2c3e50 !important;
    margin-bottom: 15px;
  }
  .feature-description {
    color: #7f8c8d !important;
    line-height: 1.5;
  }
  .announcement-panel,
  .service-panel {
    background-color: #cadced;
    border: 1px solid #d8c4f0;
    border-radius: 6px;
    padding: 16px 18px;
    margin: 20px 0;
    color: #2c3e50 !important;
    font-family: 'Inter', 'Helvetica Neue', Arial, sans-serif;
    font-weight: 200;
    font-style: italic;
  }
  .panel-title {
    font-size: 1.2em;
    font-weight: 700;
    color: #2c3e50 !important;
    margin-bottom: 8px;
  }
  .panel-updated {
    font-weight: 700;
    margin-bottom: 12px;
  }
  .info-box {
    border: 1.5pt solid #c9b7ea;
    border-radius: 4px;
    background-color: #ffffff;
    padding: 10px 12px;
    margin: 8px 0;
    line-height: 1.45;
  }
  .info-box--light-blue {
    background-color: #eaf4ff;
    border-color: #9bc7ed;
  }
  .info-box--light-yellow {
    background-color: #fff7d6;
    border-color: #e4cc68;
  }
  .info-box--light-green {
    background-color: #e8f6ec;
    border-color: #91c9a0;
  }
  .info-box--light-red {
    background-color: #fdeaea;
    border-color: #e5a1a1;
  }
  .info-box--lavender {
    background-color: #f2ecff;
    border-color: #bda8ea;
  }
  .info-box--light-gray {
    background-color: #f1f3f5;
    border-color: #b8c0c8;
  }
  .info-box--dark-blue {
    background-color: #163a5f;
    border-color: #0c2945;
    color: #ffffff !important;
  }
  .info-box.info-box--dark-blue a {
    color: #ffffff;
  }
  .markdown-colored-text {
    color: inherit;
  }
  .info-box p {
    margin: 0 0 8px 0;
  }
  .info-box ul {
    margin: 0 0 0 20px;
    padding-left: 18px;
  }
  .info-box a {
    color: #2c3e50;
    text-decoration: underline;
  }
  .header-container {
    display: flex;
    justify-content: space-between;
    align-items: center;
    width: 100%;
    padding: 0 20px;
  }
  .header-left {
    display: flex;
    align-items: center;
    gap: 15px;
  }
  .header-right {
    display: flex;
    align-items: center;
    gap: 15px;
  }
  .header-logo {
    height: 50px;
    width: auto;
  }
  #main_app {
    min-height: 100vh;
    display: flex;
    flex-direction: column;
  }
  #main_content {
    flex: 1 0 auto;
  }
  .app-footer {
    flex-shrink: 0;
    padding: 10px 20px 18px 20px;
    text-align: left;
  }
  .footer-logo {
    height: 104px;
    width: auto;
    max-width: 720px;
  }
  .institute-name {
    color: white !important;
    font-size: 1.2em;
    font-weight: bold;
    margin: 0;
  }
  .app-title {
    color: white !important;
    font-size: 1.5em;
    font-weight: bold;
    margin: 0;
    text-align: center;
    flex-grow: 1;
  }
  .user-info-panel {
    display: flex;
    align-items: center;
    gap: 15px;
    color: white !important;
  }
  .user-info-panel .shiny-text-output {
    color: white !important;
  }
  .instructions-panel {
    background-color: #f8f9fa;
    border-left: 4px solid #3498db;
    padding: 20px;
    margin: 20px 0;
    border-radius: 4px;
    color: #333333 !important;
  }
  .instructions-title {
    color: #2c3e50 !important;
    font-size: 1.3em;
    margin-bottom: 15px;
    font-weight: bold;
  }
  .instructions-list {
    color: #34495e !important;
    line-height: 1.6;
    margin: 0;
    padding-left: 20px;
  }
  .instructions-list li {
    margin-bottom: 8px;
    color: #34495e !important;
  }
  .cost-calculation {
    background-color: #f8f9fa;
    border: 1px solid #dee2e6;
    border-radius: 5px;
    padding: 15px;
    margin-top: 20px;
    color: #333333 !important;
  }
  .cost-total {
    font-size: 1.2em;
    font-weight: bold;
    color: #2c3e50 !important;
  }
  .cost-warning {
    color: #e74c3c !important;
    font-style: italic;
  }
  .cost-breakdown {
    margin-top: 12px;
    padding: 16px;
    border: 1px solid #d9e2e7;
    border-radius: 8px;
    background: #f8fbfc;
  }
  .cost-breakdown h4 {
    margin-top: 0;
  }
  .cost-breakdown table {
    margin-bottom: 14px;
    background: #ffffff;
  }
  .cost-breakdown th {
    width: 42%;
    color: #2c4054 !important;
  }
  .cost-breakdown td {
    text-align: right;
  }
  .cost-breakdown-subtotal th,
  .cost-breakdown-subtotal td {
    border-top: 2px solid #aebdc5 !important;
  }
  .cost-breakdown-total th,
  .cost-breakdown-total td {
    border-top: 2px solid #2c4054 !important;
    color: #b00020 !important;
    font-size: 15px;
    font-weight: 700;
  }
  .coverage-calculator-layout {
    display: flex;
    gap: 24px;
    align-items: stretch;
    margin: 24px 0;
  }
  .coverage-panel {
    flex: 1 1 0;
    background-color: #f8f9fa;
    border: 1px solid #dee2e6;
    border-radius: 8px;
    padding: 24px;
    color: #333333 !important;
  }
  .coverage-panel-title {
    margin-top: 0;
    margin-bottom: 12px;
    color: #2c3e50 !important;
  }
  .coverage-section-title {
    margin-top: 0;
    margin-bottom: 10px;
    font-size: 1.1em;
    color: #2c3e50 !important;
  }
  .coverage-info-section {
    margin-bottom: 22px;
  }
  .coverage-info-section ul {
    margin: 0;
    padding-left: 20px;
  }
  .coverage-info-section li {
    margin-bottom: 10px;
    line-height: 1.5;
  }
  .coverage-inline-fields {
    display: flex;
    gap: 16px;
    align-items: flex-start;
    flex-wrap: wrap;
  }
  .coverage-inline-field {
    flex: 1 1 220px;
    min-width: 180px;
  }
  .coverage-inline-field-wide {
    flex: 1 1 280px;
  }
  .coverage-inline-field-narrow {
    flex: 0 0 140px;
    min-width: 120px;
  }
  .coverage-help-text {
    color: #51606f !important;
    line-height: 1.5;
    margin-bottom: 14px;
  }
  .coverage-result-card {
    background-color: #ffffff;
    border: 1px solid #d9e3ee;
    border-left: 4px solid #3498db;
    border-radius: 6px;
    padding: 18px;
    margin-top: 18px;
  }
  .coverage-result-warning {
    border-left-color: #e67e22;
    background-color: #fff8ef;
  }
  .coverage-result-muted {
    border-left-color: #95a5a6;
    background-color: #fcfcfc;
  }
  .coverage-result-label {
    font-size: 0.95em;
    text-transform: uppercase;
    letter-spacing: 0.04em;
    color: #51606f !important;
    margin-bottom: 6px;
  }
  .coverage-result-value {
    font-size: 2em;
    font-weight: 700;
    color: #2c3e50 !important;
    margin-bottom: 10px;
  }
  .coverage-supporting-text {
    color: #51606f !important;
    margin-bottom: 8px;
    line-height: 1.45;
  }
  .coverage-formula-block {
    background-color: #ffffff;
    border: 1px solid #dde4eb;
    border-radius: 6px;
    padding: 14px 16px;
    margin-bottom: 14px;
  }
  .coverage-formula {
    margin-top: 8px;
    font-family: 'Inter', 'Helvetica Neue', Arial, sans-serif;
    font-size: 1.02em;
    line-height: 1.5;
    color: #2c3e50 !important;
  }
  .sample-sheet-download,
  .sample-sheet-download:visited {
    display: inline-flex;
    align-items: center;
    gap: 6px;
    width: auto !important;
    background-color: #1d3825 !important;
    border-color: #1d3825 !important;
    color: #ffffff !important;
  }
  .sample-sheet-download:hover,
  .sample-sheet-download:focus {
    background-color: #294f35 !important;
    border-color: #294f35 !important;
    color: #ffffff !important;
  }
  .sample-sheet-download .glyphicon {
    color: #ffffff !important;
  }
  .sample-sheet-upload {
    margin-top: 12px;
  }
  @media (max-width: 991px) {
    .coverage-calculator-layout {
      flex-direction: column;
    }
  }

  .dev-mode-badge {
    display: inline-block;
    padding: 4px 8px;
    border-radius: 12px;
    font-size: 0.8em;
    font-weight: bold;
    color: white !important;
  }
  .dev-mode-ldap { background-color: #17a2b8 !important; }
  .dev-mode-local { background-color: #f39c12 !important; }
  
/*   Ensure all text is visible */
 /* * {                         */
 /*   color: #333333 !important;*/
 /* }                           */
  
  h1, h2, h3, h4, h5, h6 {
    color: #2c3e50 !important;
  }
  
  p, span, div {
    color: #333333 !important;
  }
  "
    ),
    tags$script(HTML(paste0(
      "window.ngsSampleSheetMaxBytes = ",
      ngs_max_upload_bytes,
      ";"
    ))),
    tags$script(HTML(
      "
      (function() {
        var pendingKey = 'ngsPendingSampleSheetDiagnostic';
        var lastFile = null;
        var ackHandlerRegistered = false;

        function readPending() {
          try {
            return window.localStorage.getItem(pendingKey);
          } catch (error) {
            return null;
          }
        }

        function writePending(payload) {
          try {
            window.localStorage.setItem(pendingKey, JSON.stringify(payload));
          } catch (error) {
            return;
          }
        }

        function clearPending() {
          try {
            window.localStorage.removeItem(pendingKey);
          } catch (error) {
            return;
          }
        }

        function formatBytes(bytes) {
          var value = Number(bytes || 0);
          if (!isFinite(value) || value < 0) return 'unknown size';
          if (value < 1024) return value + ' bytes';
          if (value < 1024 * 1024) return (value / 1024).toFixed(1) + ' KiB';
          return (value / (1024 * 1024)).toFixed(2) + ' MiB';
        }

        function newEventKey() {
          if (window.crypto && window.crypto.randomUUID) {
            return 'upload-' + window.crypto.randomUUID();
          }
          return 'upload-' + Date.now() + '-' + Math.random().toString(16).slice(2);
        }

        function sendPendingDiagnostic(replayed) {
          if (!window.Shiny || !Shiny.setInputValue) return;
          var stored = readPending();
          if (!stored) return;
          try {
            var payload = JSON.parse(stored);
            payload.replayed = !!replayed;
            Shiny.setInputValue(
              'sample_sheet_upload_client_error',
              payload,
              {priority: 'event'}
            );
          } catch (error) {
            clearPending();
          }
        }

        function registerAckHandler() {
          if (
            ackHandlerRegistered ||
            !window.Shiny ||
            !Shiny.addCustomMessageHandler
          ) return;
          Shiny.addCustomMessageHandler('ngs-upload-diagnostic-ack', function(message) {
            var stored = readPending();
            if (!stored) return;
            try {
              var payload = JSON.parse(stored);
              if (payload.event_key === message.event_key) {
                clearPending();
              }
            } catch (error) {
              clearPending();
            }
          });
          ackHandlerRegistered = true;
        }

        function showFriendlyUploadError(rawMessage) {
          var progress = $('#sample_sheet_upload_progress');
          var bar = progress.find('.progress-bar');
          if (!bar.length || bar.attr('data-ngs-friendly') === '1') return;

          var maxBytes = Number(window.ngsSampleSheetMaxBytes || 0);
          var fileSize = lastFile ? Number(lastFile.size || 0) : 0;
          var actuallyTooLarge = maxBytes > 0 && fileSize > maxBytes;
          var explanation = actuallyTooLarge
            ? 'The selected file is ' + formatBytes(fileSize) +
              '. The application limit is ' + formatBytes(maxBytes) + '.'
            : 'The upload failed before the workbook could be checked. ' +
              'The selected file is ' + formatBytes(fileSize) +
              ', below the ' + formatBytes(maxBytes) +
              ' application limit. This usually indicates a server, session, ' +
              'or upload-transport problem rather than the workbook size.';

          bar.attr('data-ngs-friendly', '1').text('Upload failed');
          $('#sample_sheet_upload_diagnostic').remove();
          $('<div>', {
            id: 'sample_sheet_upload_diagnostic',
            class: 'alert alert-danger',
            role: 'alert',
            text: explanation + ' Please retry once. If it happens again, contact omicsdesk.'
          }).insertAfter(progress);

          var payload = {
            event_key: newEventKey(),
            raw_message: String(rawMessage || 'Upload failed'),
            file_name: lastFile ? String(lastFile.name || '') : '',
            file_size: fileSize,
            mime_type: lastFile ? String(lastFile.type || '') : '',
            max_bytes: maxBytes,
            online: navigator.onLine,
            client_url: window.location.pathname,
            user_agent: navigator.userAgent,
            occurred_at: new Date().toISOString(),
            replayed: false
          };
          writePending(payload);
          sendPendingDiagnostic(false);
        }

        function inspectSampleSheetProgress() {
          var bar = $('#sample_sheet_upload_progress .progress-bar-danger');
          if (!bar.length || bar.attr('data-ngs-friendly') === '1') return;
          var message = $.trim(bar.text());
          if (message) showFriendlyUploadError(message);
        }

        $(document).on('change', '#sample_sheet_upload', function(event) {
          lastFile = event.target.files && event.target.files.length
            ? event.target.files[0]
            : null;
          $('#sample_sheet_upload_diagnostic').remove();
          $('#sample_sheet_upload_progress .progress-bar')
            .removeAttr('data-ngs-friendly');
          setTimeout(inspectSampleSheetProgress, 0);
        });

        $(document).on('shiny:connected', function() {
          registerAckHandler();
          sendPendingDiagnostic(true);
        });

        $(document).ready(function() {
          var observer = new MutationObserver(inspectSampleSheetProgress);
          observer.observe(document.body, {
            childList: true,
            subtree: true,
            characterData: true,
            attributes: true,
            attributeFilter: ['class']
          });
          registerAckHandler();
          sendPendingDiagnostic(true);
        });
      })();
      "
    )),
    tags$script(
      "
      function publishUrlSearch() {
        if (window.Shiny && Shiny.setInputValue) {
          Shiny.setInputValue('client_url_search', window.location.search || '', {priority: 'event'});
        }
      }

      function adjustProjectsTable() {
        if (!window.jQuery || !$.fn || !$.fn.dataTable) return;
        ['#projects_table', '#admin_projects_table'].forEach(function(selector) {
          var tableEl = $(selector);
          if (tableEl.length === 0) return;

          if ($.fn.dataTable.isDataTable(tableEl[0])) {
            tableEl.DataTable().columns.adjust();
          }
        });
      }

      $(document).ready(function() {
        $(document).on('keyup', '#login_username, #login_password', function(e) {
          if (e.keyCode === 13) {
            $('#login_btn').click();
          }
        });

        $(document).on('shown.bs.tab', 'a[data-toggle=\"tab\"], a[data-bs-toggle=\"tab\"]', function() {
          setTimeout(adjustProjectsTable, 50);
        });

        var resizeTimer = null;
        $(window).on('resize', function() {
          clearTimeout(resizeTimer);
          resizeTimer = setTimeout(adjustProjectsTable, 150);
        });

        publishUrlSearch();
        $(window).on('popstate hashchange', publishUrlSearch);
        setTimeout(publishUrlSearch, 300);
        setTimeout(adjustProjectsTable, 250);
      });
    "
    )
  ),

  # Login screen
  div(
    id = "login_screen",
    class = "login-container",
    div(
      class = "login-box",
      h2("Sequencing Project Application", class = "login-title"),
      div(
        class = "login-info",
        style = "text-align: left; margin-bottom: 20px; padding: 15px; background-color: #f8f9fa; border-radius: 5px; border-left: 4px solid #3498db;",
        h4("NGS Sequencing Service", style = "color: #2c3e50; margin-top: 0;"),
        p(
          "The NGS lab of the Core Facility is providing sequencing as a service. We highly recommend to contact us before the start of your experiment. In collaboration with the Bioinformatics Core Facility, we provide:"
        ),
        tags$ul(
          tags$li(
            "Assistance with experimental design of the studies (required number of samples and replicates)"
          ),
          tags$li("Assistance with the use of NGS open source analysis tools"),
          tags$li("Data analysis on collaborative basis")
        ),
        p(
          "If you have any further questions, please do not hesitate to ",
          tags$a(href = "mailto:ngs.biochem.mpg.de", "contact us @ NGS"),
          "!"
        ),

        h4("Registration", style = "color: #2c3e50; margin-top: 20px;"),
        p(
          "If you want to use the NGS service for the first time, you have to ",
          tags$a(
            href = "https://ngs-vm.biochem.mpg.de/register.cgi",
            "register for an account",
            target = "_blank"
          ),
          ". Please use your MPIB credentials for account registration."
        ),

        h4("Login", style = "color: #2c3e50; margin-top: 20px;"),
        p(
          "After registration is complete, you can directly login with your MPIB account to submit your new project(s)."
        )
      ),
      textInput(
        "login_username",
        "Username",
        placeholder = "Enter your username"
      ),
      passwordInput(
        "login_password",
        "Password",
        placeholder = "Enter your password"
      ),
      actionButton("login_btn", "Login", class = "btn-login"),
      div(
        class = "login-links",
        actionLink("show_register_btn", "New user? Register here"),
        style = "text-align: center; margin-top: 1rem;"
      ),
      uiOutput("dev_tools_ui"),
      uiOutput("dev_login_ui"),
      div(id = "login_error", class = "error-message")
    )
  ),

  # Main application (hidden until login)
  hidden(
    div(
      id = "main_app",

      # Header with logos and logout on right
      div(
        class = "app-header",
        div(
          class = "header-container",
          div(
            class = "header-left",
            img(src = "logo.png", class = "header-logo", alt = "Logo"),
            h3("MPIB Sequencing facility", class = "institute-name")
          ),
          div(
            class = "app-title",
            "Sequencing Project Application System"
          ),
          div(
            class = "header-right",
            img(src = "minerva.png", class = "header-logo", alt = "Minerva"),
            div(
              class = "user-info-panel",
              textOutput("welcome_user"),
              uiOutput("dev_mode_badge"),
              actionButton("logout_btn", "End Session", class = "btn-logout")
            )
          )
        )
      ),

      # Main content with tabs for admins
      uiOutput("main_content"),
      div(
        class = "app-footer",
        img(
          src = "bioinfo_core_concept_01_lockup.svg",
          class = "footer-logo",
          alt = "Bioinformatics Core Facility"
        )
      )
    )
  )
)

# Server logic
server <- function(input, output, session) {
  if (Sys.getenv("LDAP_DEBUG", "") == "1") {
    cat(
      "LDAP DEBUG: startup env",
      "AUTH_MODE=",
      Sys.getenv("AUTH_MODE", "<unset>"),
      "APP_ENV=",
      Sys.getenv("APP_ENV", "<unset>"),
      "ALLOW_UNTRUSTED_AUTH_FALLBACK=",
      Sys.getenv("ALLOW_UNTRUSTED_AUTH_FALLBACK", "<unset>"),
      "TRUST_PROXY_AUTH_USER_QUERY=",
      Sys.getenv("TRUST_PROXY_AUTH_USER_QUERY", "<unset>"),
      "\n",
      file = stderr()
    )
    flush.console()

    session$onFlushed(
      function() {
        tryCatch(
          {
            req <- session$request
            keys <- names(req)
            keys <- keys[grepl("^HTTP_|REMOTE_USER$", keys)]
            cat("LDAP DEBUG: session headers snapshot\n", file = stderr())
            if (length(keys) == 0) {
              cat(
                "  (no HTTP_* or REMOTE_USER headers found)\n",
                file = stderr()
              )
            } else {
              for (k in keys) {
                val <- req[[k]]
                cat(
                  "  ",
                  k,
                  "=",
                  ifelse(is.null(val) || val == "", "<empty>", val),
                  "\n",
                  file = stderr()
                )
              }
            }

            x_remote <- req$HTTP_X_REMOTE_USER
            remote_user <- req$REMOTE_USER
            x_forwarded <- req$HTTP_X_FORWARDED_USER
            authz <- req$HTTP_AUTHORIZATION

            cat(
              "LDAP DEBUG: resolved auth candidates",
              "X_REMOTE_USER=",
              ifelse(
                is.null(x_remote) || x_remote == "",
                "<missing>",
                x_remote
              ),
              "REMOTE_USER=",
              ifelse(
                is.null(remote_user) || remote_user == "",
                "<missing>",
                remote_user
              ),
              "X_FORWARDED_USER=",
              ifelse(
                is.null(x_forwarded) || x_forwarded == "",
                "<missing>",
                x_forwarded
              ),
              "AUTHORIZATION=",
              ifelse(is.null(authz) || authz == "", "<missing>", "<present>"),
              "CLIENT_URL_SEARCH=",
              client_url_search() %||% "<missing>",
              "SESSION_URL_SEARCH=",
              scalar_text(session$clientData$url_search) %||% "<missing>",
              "REQ_QUERY_STRING=",
              scalar_text(req$QUERY_STRING) %||% "<missing>",
              "\n",
              file = stderr()
            )
          },
          error = function(e) {
            cat(
              "LDAP DEBUG ERROR (onFlushed):",
              e$message,
              "\n",
              file = stderr()
            )
          }
        )
        flush.console()
      },
      once = TRUE
    )
  }

  ##################################################################
  # ANNOUNCEMENT STORAGE HELPERS
  ##################################################################

  ensure_announcement_tables <- function(con) {
    dbExecute(
      con,
      "
      CREATE TABLE IF NOT EXISTS announcement_panels (
        id INTEGER PRIMARY KEY AUTOINCREMENT,
        panel_key TEXT UNIQUE NOT NULL,
        title TEXT,
        subtitle TEXT,
        display_order INTEGER NOT NULL,
        is_active INTEGER NOT NULL DEFAULT 1,
        updated_at DATETIME DEFAULT CURRENT_TIMESTAMP,
        updated_by TEXT
      )
    "
    )

    dbExecute(
      con,
      "
      CREATE TABLE IF NOT EXISTS announcement_items (
        id INTEGER PRIMARY KEY AUTOINCREMENT,
        panel_id INTEGER NOT NULL,
        display_order INTEGER NOT NULL,
        markdown_text TEXT NOT NULL,
        background_style TEXT NOT NULL DEFAULT 'default',
        is_active INTEGER NOT NULL DEFAULT 1,
        updated_at DATETIME DEFAULT CURRENT_TIMESTAMP,
        updated_by TEXT,
        FOREIGN KEY (panel_id) REFERENCES announcement_panels(id)
      )
    "
    )

    announcement_item_columns <- dbGetQuery(
      con,
      "PRAGMA table_info(announcement_items)"
    )$name
    if (!"background_style" %in% announcement_item_columns) {
      dbExecute(
        con,
        "ALTER TABLE announcement_items ADD COLUMN background_style TEXT NOT NULL DEFAULT 'default'"
      )
    }
  }

  seed_announcement_defaults <- function(con, updated_by = "system") {
    seed <- default_announcement_seed()
    if (length(seed) == 0) {
      return(invisible(NULL))
    }

    existing_panels <- dbGetQuery(
      con,
      "SELECT id, panel_key FROM announcement_panels"
    )

    for (panel in seed) {
      panel_key <- panel$panel_key
      panel_row <- existing_panels[
        existing_panels$panel_key == panel_key,
        ,
        drop = FALSE
      ]
      inserted_panel <- FALSE

      if (nrow(panel_row) == 0) {
        dbExecute(
          con,
          "
          INSERT INTO announcement_panels (panel_key, title, subtitle, display_order, is_active, updated_by)
          VALUES (?, ?, ?, ?, 1, ?)
        ",
          params = list(
            panel_key,
            panel$title,
            panel$subtitle,
            as.integer(panel$display_order),
            updated_by
          )
        )

        panel_id <- dbGetQuery(
          con,
          "SELECT id FROM announcement_panels WHERE panel_key = ?",
          params = list(panel_key)
        )$id[1]
        inserted_panel <- TRUE
      } else {
        panel_id <- panel_row$id[1]
      }

      if (isTRUE(inserted_panel) && length(panel$items) > 0) {
        for (idx in seq_along(panel$items)) {
          dbExecute(
            con,
            "
            INSERT INTO announcement_items (panel_id, display_order, markdown_text, is_active, updated_by)
            VALUES (?, ?, ?, 1, ?)
          ",
            params = list(
              panel_id,
              as.integer(idx),
              panel$items[[idx]],
              updated_by
            )
          )
        }
      }
    }
  }

  load_announcement_content <- function(con = NULL, active_only = TRUE) {
    close_con <- FALSE
    if (is.null(con)) {
      con <- dbConnect(RSQLite::SQLite(), "sequencing_projects.db")
      close_con <- TRUE
    }
    on.exit(if (close_con) dbDisconnect(con), add = TRUE)

    ensure_announcement_tables(con)
    seed_announcement_defaults(con)

    panel_query <- "
      SELECT id, panel_key, title, subtitle, display_order, is_active
      FROM announcement_panels
    "
    item_query <- "
      SELECT id, panel_id, display_order, markdown_text, background_style, is_active
      FROM announcement_items
    "

    if (isTRUE(active_only)) {
      panel_query <- paste(panel_query, "WHERE is_active = 1")
      item_query <- paste(item_query, "WHERE is_active = 1")
    }

    panel_query <- paste(panel_query, "ORDER BY display_order, id")
    item_query <- paste(item_query, "ORDER BY display_order, id")

    panels <- dbGetQuery(con, panel_query)
    items <- dbGetQuery(con, item_query)

    lapply(seq_len(nrow(panels)), function(i) {
      panel_row <- panels[i, , drop = FALSE]
      panel_items <- items[items$panel_id == panel_row$id[1], , drop = FALSE]
      list(panel = panel_row, items = panel_items)
    })
  }

  ##################################################################
  # DATABASE VALIDATION AND REPAIR FUNCTIONS
  ##################################################################

  # Database validation and repair function
  validate_and_repair_database <- function() {
    tryCatch(
      {
        con <- dbConnect(RSQLite::SQLite(), "sequencing_projects.db")
        on.exit(dbDisconnect(con), add = TRUE)

        ensure_projects_additional_cost_column(con)
        ensure_ngs_cost_schema(con)
        ensure_archive_schema(con)
        ensure_projects_status_schema(con)
        ensure_project_status_history_schema(con)
        ensure_sample_sheet_schema(con)
        ensure_users_full_name_column(con)
        ensure_reference_genome_size_column(con)
        ensure_reference_integrity_guards(con)
        ensure_cost_snapshot_schema(con)
        backfill_released_cost_snapshots(con)
        ensure_announcement_tables(con)
        seed_announcement_defaults(con)

        # Check if all essential tables exist
        required_tables <- c(
          "users",
          "projects",
          "budget_holders",
          "service_types",
          "sequencing_depths",
          "sequencing_cycles",
          "machine_cycles_options",
          "project_cost_snapshots",
          "project_cost_unlock_log",
          "project_status_history",
          "app_settings",
          "project_sample_sheets",
          "sample_sheet_diagnostics",
          "types",
          "sequencing_platforms",
          "reference_genomes",
          "announcement_panels",
          "announcement_items"
        )

        existing_tables <- dbListTables(con)
        missing_tables <- setdiff(required_tables, existing_tables)

        if (length(missing_tables) > 0) {
          showNotification(
            paste(
              "Missing tables detected:",
              paste(missing_tables, collapse = ", ")
            ),
            type = "warning",
            duration = 10
          )
          # Don't auto-recreate, just warn the admin
          return(FALSE)
        }

        # Test basic query
        dbGetQuery(con, "SELECT 1 as test")

        migration_result <- tryCatch(
          normalize_legacy_responsible_users(con),
          error = function(e) {
            cat(
              "RESPONSIBLE USER MIGRATION ERROR:",
              conditionMessage(e),
              "\n",
              file = stderr()
            )
            list(
              updated_rows = 0L,
              normalized_values = 0L,
              unresolved_values = character(0)
            )
          }
        )
        if (length(migration_result$unresolved_values) > 0) {
          showNotification(
            paste0(
              "Some legacy responsible-user values could not be auto-mapped (",
              length(migration_result$unresolved_values),
              "). Please review project assignments."
            ),
            type = "warning",
            duration = 12
          )
        }

        return(TRUE)
      },
      error = function(e) {
        showNotification(
          paste("Database error:", e$message),
          type = "error",
          duration = 10
        )
        return(FALSE)
      }
    )
  }

  # Check database on app start
  observe({
    if (!validate_and_repair_database()) {
      showModal(modalDialog(
        title = "Database Issue Detected",
        tagList(
          p("There seems to be an issue with the database."),
          p("Please contact the administrator."),
          p(
            "Do NOT recreate the database as this will lose all existing data."
          ),
          br(),
          actionButton(
            "debug_db_btn",
            "Show Database Debug Info",
            class = "btn-info"
          )
        ),
        footer = modalButton("Close"),
        size = "m"
      ))
    }
  })

  # Debug database info
  observeEvent(input$debug_db_btn, {
    tryCatch(
      {
        con <- dbConnect(RSQLite::SQLite(), "sequencing_projects.db")
        tables <- dbListTables(con)
        table_counts <- sapply(tables, function(table) {
          count <- dbGetQuery(
            con,
            paste("SELECT COUNT(*) as count FROM", table)
          )$count
          paste0(table, ": ", count, " rows")
        })
        dbDisconnect(con)

        showModal(modalDialog(
          title = "Database Debug Information",
          tagList(
            h4("Tables and Row Counts:"),
            pre(paste(table_counts, collapse = "\n")),
            h4("Database File Info:"),
            pre(paste(
              capture.output(file.info("sequencing_projects.db")),
              collapse = "\n"
            ))
          ),
          footer = modalButton("Close"),
          size = "l"
        ))
      },
      error = function(e) {
        showNotification(paste("Debug failed:", e$message), type = "error")
      }
    )
  })

  ##################################################################
  # END DATABASE VALIDATION AND REPAIR FUNCTIONS
  ##################################################################

  # Reactive values
  user <- reactiveValues(
    logged_in = FALSE,
    username = NULL,
    full_name = NULL,
    user_id = NULL,
    is_admin = FALSE
  )
  projects_data <- reactiveVal()
  edit_existing_additional_cost <- reactiveVal(NA_real_)
  edit_cost_snapshot <- reactiveVal(NULL)
  cost_review_data <- reactiveVal(data.frame())
  archived_entries_data <- reactiveVal(data.frame())
  announcement_refresh <- reactiveVal(0)
  announcement_items_current <- reactiveVal(data.frame())
  announcement_editing_item_id <- reactiveVal(NULL)
  sample_sheet_settings_refresh <- reactiveVal(0L)
  sample_sheet_diagnostics_refresh <- reactiveVal(0L)
  sample_sheet_validation_state <- reactiveVal(NULL)
  max_announcement_chars <- 4000L

  # Reactive values for admin management
  admin_data <- reactiveValues(
    users = data.frame(),
    reference_genomes = data.frame(),
    budget_holders = data.frame(),
    types = data.frame(),
    service_types = data.frame(),
    sequencing_depths = data.frame(),
    sequencing_cycles = data.frame(),
    machine_cycles_options = data.frame(),
    sequencing_platforms = data.frame()
  )

  ##################################################################
  # AUTH / LDAP HELPERS
  ##################################################################

  initial_auth_mode <- tolower(Sys.getenv("AUTH_MODE", "local"))
  if (!initial_auth_mode %in% c("ldap", "local")) {
    initial_auth_mode <- "local"
  }
  auth_mode_val <- reactiveVal(initial_auth_mode)
  get_auth_mode <- function() auth_mode_val()

  to_bool <- function(x) {
    tolower(trimws(x)) %in% c("1", "true", "yes", "on")
  }

  app_env_is_dev <- tolower(Sys.getenv("APP_ENV", "")) == "dev"
  dev_mode <- app_env_is_dev || to_bool(Sys.getenv("SHOW_DEV_TOOLS", ""))
  # Security: untrusted URL/cookie fallback must be explicitly enabled.
  # Never auto-enable it just because APP_ENV=dev.
  allow_untrusted_auth_fallback <- to_bool(Sys.getenv(
    "ALLOW_UNTRUSTED_AUTH_FALLBACK",
    ""
  ))
  # Trusted only when Apache canonicalizes auth_user from REMOTE_USER.
  trust_proxy_auth_user_query <- to_bool(Sys.getenv(
    "TRUST_PROXY_AUTH_USER_QUERY",
    ""
  ))

  ldap_warned <- reactiveVal(FALSE)
  ldap_bind_warned <- reactiveVal(FALSE)
  ldap_login_blocked <- reactiveVal(FALSE)
  dev_auth_user <- reactiveVal(Sys.getenv("DEV_REMOTE_USER", ""))
  client_url_search <- reactiveVal("")

  pending_profile <- reactiveValues(
    active = FALSE,
    username = NULL,
    attrs = list(),
    is_new = FALSE
  )

  `%||%` <- function(x, y) {
    if (!is.null(x) && !is.na(x) && x != "") x else y
  }

  scalar_text <- function(x) {
    if (is.null(x) || length(x) == 0) {
      return(NULL)
    }
    x <- as.character(x[[1]])
    x <- trimws(x)
    if (is.na(x) || x == "") {
      return(NULL)
    }
    x
  }

  observeEvent(
    input$client_url_search,
    {
      qs <- scalar_text(input$client_url_search)
      client_url_search(qs %||% "")
      if (Sys.getenv("LDAP_DEBUG", "") == "1") {
        cat(
          "LDAP DEBUG: client url_search =",
          client_url_search(),
          "\n",
          file = stderr()
        )
        flush.console()
      }
    },
    ignoreInit = FALSE
  )

  get_req_header <- function(req, header_name) {
    if (is.null(req) || is.null(header_name) || header_name == "") {
      return(NULL)
    }

    key_upper <- toupper(gsub("-", "_", header_name))
    env_key <- paste0("HTTP_", key_upper)

    candidates <- c(req[[env_key]], req[[key_upper]])

    hdrs <- req$HEADERS
    if (is.null(hdrs) || !is.list(hdrs)) {
      hdrs <- req$headers
    }
    if (is.list(hdrs)) {
      candidates <- c(
        candidates,
        hdrs[[tolower(header_name)]],
        hdrs[[header_name]],
        hdrs[[key_upper]]
      )
    }

    for (v in candidates) {
      vv <- scalar_text(v)
      if (!is.null(vv)) return(vv)
    }
    NULL
  }

  get_proxy_authenticated_user <- function(session) {
    req <- session$request
    candidates <- c(
      get_req_header(req, "x-remote-user"),
      get_req_header(req, "remote-user"),
      scalar_text(req$REMOTE_USER),
      get_req_header(req, "x-forwarded-user")
    )
    candidates <- candidates[!is.na(candidates) & candidates != ""]
    if (length(candidates) == 0) {
      return(NULL)
    }
    candidates[1]
  }

  base64_decode_raw <- function(encoded) {
    encoded <- gsub("[[:space:]]", "", encoded)
    if (encoded == "" || nchar(encoded) %% 4 != 0) {
      return(NULL)
    }

    alphabet <- c(LETTERS, letters, as.character(0:9), "+", "/")
    map <- stats::setNames(0:63, alphabet)
    chars <- strsplit(encoded, "", fixed = TRUE)[[1]]
    values <- rep(NA_integer_, length(chars))

    for (i in seq_along(chars)) {
      ch <- chars[i]
      if (ch == "=") {
        values[i] <- 0L
      } else {
        v <- map[[ch]]
        if (is.null(v)) {
          return(NULL)
        }
        values[i] <- as.integer(v)
      }
    }

    out <- raw()
    for (i in seq(1, length(values), by = 4)) {
      v <- values[i:(i + 3)]
      b1 <- bitwShiftL(v[1], 2) + bitwShiftR(v[2], 4)
      b2 <- bitwShiftL(bitwAnd(v[2], 15), 4) + bitwShiftR(v[3], 2)
      b3 <- bitwShiftL(bitwAnd(v[3], 3), 6) + v[4]
      out <- c(out, as.raw(c(b1, b2, b3)))
    }

    pad <- sum(chars == "=")
    if (pad > 0 && length(out) >= pad) {
      out <- out[seq_len(length(out) - pad)]
    }
    out
  }

  parse_basic_auth_username <- function(auth_header) {
    auth_header <- scalar_text(auth_header)
    if (is.null(auth_header)) {
      return(NULL)
    }

    m <- regexec("^[Bb]asic[[:space:]]+(.+)$", auth_header)
    mm <- regmatches(auth_header, m)
    if (length(mm) == 0 || length(mm[[1]]) < 2) {
      return(NULL)
    }

    token <- trimws(mm[[1]][2])
    if (token == "") {
      return(NULL)
    }

    decoded <- tryCatch(
      {
        raw <- base64_decode_raw(token)
        if (is.null(raw) || length(raw) == 0) {
          return(NULL)
        }
        rawToChar(raw)
      },
      error = function(e) NULL
    )
    if (is.null(decoded) || decoded == "") {
      return(NULL)
    }

    user <- sub(":.*$", "", decoded)
    user <- trimws(user)
    if (is.na(user) || user == "") {
      return(NULL)
    }
    user
  }

  get_auth_username <- function(session) {
    if (get_auth_mode() != "ldap") {
      return(NULL)
    }

    req <- session$request
    basic_user <- parse_basic_auth_username(get_req_header(
      req,
      "authorization"
    ))
    candidates <- c(get_proxy_authenticated_user(session), basic_user)
    candidates <- candidates[!is.na(candidates) & candidates != ""]
    header_user <- if (length(candidates) > 0) candidates[1] else NULL

    if (!is.null(header_user) && header_user != "") {
      if (ldap_login_blocked()) {
        return(NULL)
      }
      return(header_user)
    }

    parse_auth_user_from_qs <- function(qs) {
      qs <- scalar_text(qs)
      if (is.null(qs)) {
        return(NULL)
      }
      parsed <- shiny::parseQueryString(qs)
      if (is.null(parsed$auth_user) || parsed$auth_user == "") {
        return(NULL)
      }
      auth_vals <- parsed$auth_user
      if (length(auth_vals) > 1) {
        auth_vals <- auth_vals[length(auth_vals)]
      }
      scalar_text(auth_vals)
    }

    query_candidates <- unique(c(
      client_url_search(),
      session$clientData$url_search,
      req$QUERY_STRING
    ))

    if (trust_proxy_auth_user_query) {
      for (qs in query_candidates) {
        auth_user_qs <- parse_auth_user_from_qs(qs)
        if (!is.null(auth_user_qs) && auth_user_qs != "") return(auth_user_qs)
      }
    }

    # Optional emergency fallback for controlled debugging only.
    # This is intentionally disabled unless ALLOW_UNTRUSTED_AUTH_FALLBACK=true.
    if (allow_untrusted_auth_fallback) {
      for (qs in query_candidates) {
        auth_user_qs <- parse_auth_user_from_qs(qs)
        if (!is.null(auth_user_qs) && auth_user_qs != "") return(auth_user_qs)
      }

      cookie_header <- session$request$HTTP_COOKIE
      if (!is.null(cookie_header) && cookie_header != "") {
        cookies <- unlist(strsplit(cookie_header, ";"))
        cookies <- trimws(cookies)
        auth_kv <- cookies[grepl("^auth_user=", cookies)]
        if (length(auth_kv) > 0) {
          auth_val <- sub("^auth_user=", "", auth_kv[1])
          if (!is.null(auth_val) && auth_val != "") {
            return(utils::URLdecode(auth_val))
          }
        }
      }
    }

    if (dev_mode) {
      dev_user <- dev_auth_user()
      if (!is.null(dev_user) && dev_user != "") return(dev_user)
    }
    return(NULL)
  }

  parse_ldap_uris <- function(uri_string) {
    if (is.null(uri_string) || uri_string == "") {
      return(list())
    }
    uris <- trimws(unlist(strsplit(uri_string, ",")))
    uris <- uris[uris != ""]
    lapply(uris, function(uri) {
      scheme <- ifelse(
        grepl("^ldaps://", uri, ignore.case = TRUE),
        "ldaps",
        "ldap"
      )
      host_port <- sub("^ldaps?://", "", uri, ignore.case = TRUE)
      host_port <- sub("/.*$", "", host_port)
      host <- host_port
      port <- NA_integer_
      if (grepl(":", host_port, fixed = TRUE)) {
        parts <- unlist(strsplit(host_port, ":", fixed = TRUE))
        host <- parts[1]
        port <- suppressWarnings(as.integer(parts[2]))
      }
      if (is.na(port)) {
        port <- if (scheme == "ldaps") 636L else 389L
      }
      list(host = host, port = port, use_ssl = (scheme == "ldaps"))
    })
  }

  extract_ldap_attr <- function(result, attr) {
    if (is.null(result) || is.null(attr) || attr == "") {
      return(NULL)
    }
    value <- NULL
    if (is.data.frame(result) && attr %in% names(result)) {
      value <- result[[attr]][1]
    } else if (is.list(result)) {
      if (!is.null(result[[attr]])) {
        value <- result[[attr]][1]
      } else if (
        length(result) > 0 &&
          is.list(result[[1]]) &&
          !is.null(result[[1]][[attr]])
      ) {
        value <- result[[1]][[attr]][1]
      }
    }
    if (is.null(value) || length(value) == 0 || is.na(value)) {
      return(NULL)
    }
    as.character(value)
  }

  ldap_lookup_user <- function(username) {
    attrs <- list(
      email = NULL,
      phone = NULL,
      ou = NULL,
      full_name = NULL,
      bind_ok = NA
    )
    if (is.null(username) || username == "") {
      return(attrs)
    }

    default_uri <- paste(
      "ldaps://ldapserv1.biochem.mpg.de",
      "ldaps://ldapserv2.biochem.mpg.de",
      "ldaps://ldapserv3.biochem.mpg.de",
      sep = ","
    )
    ldap_uri <- Sys.getenv("LDAP_URI", default_uri)
    ldap_base_dn <- Sys.getenv("LDAP_BASE_DN", "dc=biochem,dc=mpg,dc=de")
    attr_uid <- Sys.getenv("LDAP_ATTR_UID", "uid")
    attr_mail <- Sys.getenv("LDAP_ATTR_MAIL", "mail")
    attr_phone <- Sys.getenv("LDAP_ATTR_PHONE", "telephoneNumber")
    attr_ou <- Sys.getenv("LDAP_ATTR_OU", "ou")
    attr_cn <- Sys.getenv("LDAP_ATTR_CN", "cn")
    attr_given <- Sys.getenv("LDAP_ATTR_GIVENNAME", "givenName")
    attr_sn <- Sys.getenv("LDAP_ATTR_SN", "sn")
    bind_dn <- Sys.getenv("LDAP_BIND_DN", "")
    bind_pw <- Sys.getenv("LDAP_BIND_PW", "")

    bind_base_dn <- ""
    if (bind_dn != "" && grepl(",", bind_dn, fixed = TRUE)) {
      bind_base_dn <- sub("^[^,]+,", "", bind_dn)
    }

    ldap_targets <- parse_ldap_uris(ldap_uri)
    if (length(ldap_targets) == 0) {
      return(attrs)
    }

    filter <- sprintf(
      "(&(%s=%s)(objectClass=posixAccount))",
      attr_uid,
      username
    )

    ldap_try_bind <- function(conn, bind_dn, bind_pw) {
      if (bind_dn != "" && bind_pw != "") {
        rdn <- unlist(strsplit(bind_dn, ",", fixed = TRUE))[1]
        parts <- unlist(strsplit(rdn, "=", fixed = TRUE))
        if (length(parts) == 2) {
          attr <- tolower(trimws(parts[1]))
          user <- trimws(parts[2])
          if (attr %in% c("cn", "uid")) {
            ok <- tryCatch(
              {
                conn$bind(user = user, pw = bind_pw, type = attr)
                TRUE
              },
              error = function(e) FALSE
            )
            if (ok) return(TRUE)
          }
        }

        if (!grepl("=", bind_dn, fixed = TRUE)) {
          return(tryCatch(
            {
              conn$bind(user = bind_dn, pw = bind_pw, type = "uid")
              TRUE
            },
            error = function(e) FALSE
          ))
        }

        return(FALSE)
      }

      tryCatch(
        {
          conn$bind()
          TRUE
        },
        error = function(e) {
          tryCatch(
            {
              conn$bind(user = "", pw = "", type = "uid")
              TRUE
            },
            error = function(e2) FALSE
          )
        }
      )
    }

    ldap_search <- function(conn, base_dn, filter, attrs) {
      tryCatch(
        {
          conn$search(base = base_dn, filter = filter, attrs = attrs)
        },
        error = function(e1) {
          tryCatch(
            {
              conn$search(base = base_dn, filter = filter, attributes = attrs)
            },
            error = function(e2) {
              tryCatch(
                {
                  conn$search(base = base_dn, filter = filter)
                },
                error = function(e3) {
                  tryCatch(
                    {
                      conn$search(filter = filter)
                    },
                    error = function(e4) NULL
                  )
                }
              )
            }
          )
        }
      )
    }

    ldapsearch_lookup <- function(
      uri,
      base_dn,
      filter,
      attrs,
      bind_dn,
      bind_pw
    ) {
      ldapsearch_cmd <- Sys.getenv("LDAPSEARCH_PATH", "ldapsearch")
      args <- c("-LLL", "-x", "-H", uri)

      pw_file <- NULL
      if (
        !is.null(bind_dn) && bind_dn != "" && !is.null(bind_pw) && bind_pw != ""
      ) {
        pw_file <- tempfile("ldap_pw_")
        writeLines(bind_pw, pw_file)
        Sys.chmod(pw_file, "600")
        args <- c(args, "-D", bind_dn, "-y", pw_file)
      }

      args <- c(args, "-b", base_dn, filter, attrs)

      output <- tryCatch(
        {
          quoted_args <- vapply(args, shQuote, character(1))
          cmd <- paste(
            shQuote(ldapsearch_cmd),
            paste(quoted_args, collapse = " ")
          )
          cmd_with_err <- paste(cmd, "2>&1")
          out <- system(cmd_with_err, intern = TRUE)
          attr(out, "cmd") <- cmd
          out
        },
        error = function(e) NULL
      )

      if (!is.null(pw_file) && file.exists(pw_file)) {
        unlink(pw_file)
      }

      if (dev_mode && Sys.getenv("LDAP_DEBUG", "") == "1") {
        cmd_preview <- attr(output, "cmd")
        if (is.null(cmd_preview)) {
          cmd_preview <- paste(
            shQuote(ldapsearch_cmd),
            paste(vapply(args, shQuote, character(1)), collapse = " ")
          )
        }
        cat("LDAPSEARCH CMD:\n", cmd_preview, "\n")
        cat("LDAPSEARCH STATUS:\n", attr(output, "status"), "\n")
        if (is.null(output) || length(output) == 0) {
          cat("LDAPSEARCH OUTPUT: (empty)\n")
        }
      }

      if (is.null(output)) {
        return(list())
      }
      status <- attr(output, "status")
      if (!is.null(status) && status != 0) {
        return(list())
      }
      output
    }

    normalize_ldap_lines <- function(lines) {
      if (is.null(lines) || length(lines) == 0) {
        return(character(0))
      }
      lines <- gsub("\r", "", lines, fixed = TRUE)
      out <- character(0)
      for (line in lines) {
        if (grepl("^[ \t]", line)) {
          if (length(out) > 0) {
            out[length(out)] <- paste0(
              out[length(out)],
              sub("^[ \t]+", "", line)
            )
          }
        } else {
          out <- c(out, line)
        }
      }
      out
    }

    parse_ldapsearch_output <- function(lines, key) {
      if (is.null(lines) || length(lines) == 0) {
        return(NULL)
      }
      lines <- normalize_ldap_lines(lines)
      safe_key <- gsub(
        "([\\^\\$\\.|\\?\\*\\+\\(\\)\\[\\]\\{\\}\\\\])",
        "\\\\\\1",
        key
      )
      pattern <- paste0("^", safe_key, "(;[^:]*)?::?[[:space:]]*(.*)$")
      matches <- regexec(pattern, lines, ignore.case = TRUE)
      match_list <- regmatches(lines, matches)
      values <- vapply(
        match_list,
        function(m) {
          if (length(m) > 2) m[3] else NA_character_
        },
        character(1)
      )
      values <- values[!is.na(values) & values != ""]
      if (length(values) > 0) values[1] else NULL
    }

    for (target in ldap_targets) {
      l <- tryCatch(
        {
          if (isTRUE(target$use_ssl)) {
            try(
              assignInNamespace(
                x = "ldap_string",
                value = function(host, port) {
                  paste0("ldaps://", host, ":", port)
                },
                ns = "ldapr"
              ),
              silent = TRUE
            )
          }
          base_for_bind <- if (bind_base_dn != "") {
            bind_base_dn
          } else {
            ldap_base_dn
          }
          tryCatch(
            {
              ldapr::ldap$new(
                host = target$host,
                base_dn = base_for_bind,
                port = target$port
              )
            },
            error = function(e) {
              ldapr::ldap$new(host = target$host, base_dn = base_for_bind)
            }
          )
        },
        error = function(e) NULL
      )

      if (is.null(l)) {
        next
      }

      bind_ok <- ldap_try_bind(l, bind_dn, bind_pw)
      attrs$bind_ok <- bind_ok

      result <- NULL
      if (isTRUE(bind_ok)) {
        result <- ldap_search(
          l,
          ldap_base_dn,
          filter,
          c(attr_mail, attr_phone, attr_ou, attr_cn, attr_given, attr_sn)
        )
      }

      if (!is.null(result)) {
        attrs$email <- extract_ldap_attr(result, attr_mail)
        attrs$phone <- extract_ldap_attr(result, attr_phone)
        attrs$ou <- extract_ldap_attr(result, attr_ou)
        attrs$full_name <- extract_ldap_attr(result, attr_cn)
        if (is.null(attrs$full_name) || attrs$full_name == "") {
          given <- extract_ldap_attr(result, attr_given)
          sn <- extract_ldap_attr(result, attr_sn)
          if (!is.null(given) && given != "" && !is.null(sn) && sn != "") {
            attrs$full_name <- paste(given, sn)
          } else if (!is.null(given) && given != "") {
            attrs$full_name <- given
          } else if (!is.null(sn) && sn != "") {
            attrs$full_name <- sn
          }
        }
      }

      needs_lookup <- is.null(attrs$email) ||
        is.null(attrs$phone) ||
        is.null(attrs$ou) ||
        is.null(attrs$full_name)
      if (needs_lookup) {
        ldapsearch_lines <- ldapsearch_lookup(
          uri = if (isTRUE(target$use_ssl)) {
            paste0("ldaps://", target$host, ":", target$port)
          } else {
            paste0("ldap://", target$host, ":", target$port)
          },
          base_dn = ldap_base_dn,
          filter = filter,
          attrs = c(
            attr_mail,
            attr_phone,
            attr_ou,
            attr_cn,
            attr_given,
            attr_sn
          ),
          bind_dn = bind_dn,
          bind_pw = bind_pw
        )
        if (dev_mode && Sys.getenv("LDAP_DEBUG", "") == "1") {
          cat(
            "LDAPSEARCH OUTPUT:\n",
            paste(ldapsearch_lines, collapse = "\n"),
            "\n"
          )
        }
        if (is.null(attrs$email)) {
          attrs$email <- parse_ldapsearch_output(ldapsearch_lines, attr_mail)
        }
        if (is.null(attrs$phone)) {
          attrs$phone <- parse_ldapsearch_output(ldapsearch_lines, attr_phone)
        }
        if (is.null(attrs$ou)) {
          attrs$ou <- parse_ldapsearch_output(ldapsearch_lines, attr_ou)
        }
        if (is.null(attrs$full_name)) {
          attrs$full_name <- parse_ldapsearch_output(ldapsearch_lines, attr_cn)
          if (is.null(attrs$full_name) || attrs$full_name == "") {
            given <- parse_ldapsearch_output(ldapsearch_lines, attr_given)
            sn <- parse_ldapsearch_output(ldapsearch_lines, attr_sn)
            if (!is.null(given) && given != "" && !is.null(sn) && sn != "") {
              attrs$full_name <- paste(given, sn)
            } else if (!is.null(given) && given != "") {
              attrs$full_name <- given
            } else if (!is.null(sn) && sn != "") {
              attrs$full_name <- sn
            }
          }
        }
        if (dev_mode && Sys.getenv("LDAP_DEBUG", "") == "1") {
          cat(
            "LDAP ATTRS PARSED: ",
            "email=",
            attrs$email %||% "NULL",
            " phone=",
            attrs$phone %||% "NULL",
            " ou=",
            attrs$ou %||% "NULL",
            " full_name=",
            attrs$full_name %||% "NULL",
            "\n"
          )
        }
      }

      return(attrs)
    }

    attrs
  }

  normalize_group_key <- function(value) {
    if (is.null(value)) {
      return("")
    }
    tolower(trimws(value))
  }

  extract_group_key_from_ou <- function(ou_value) {
    if (is.null(ou_value) || ou_value == "") {
      return("")
    }
    # Prefer text inside parentheses, e.g. "(Cox)"
    m <- regexec("\\(([^\\)]+)\\)", ou_value)
    matches <- regmatches(ou_value, m)
    if (length(matches) > 0 && length(matches[[1]]) > 1) {
      return(trimws(matches[[1]][2]))
    }
    ou_value
  }

  map_group_from_ldap_ou <- function(ou_value, con) {
    if (is.null(ou_value) || ou_value == "") {
      return(NULL)
    }

    group_key <- extract_group_key_from_ou(ou_value)
    if (group_key == "") {
      return(NULL)
    }

    holders <- tryCatch(
      {
        dbGetQuery(
          con,
          "SELECT id, name, surname, cost_center FROM budget_holders"
        )
      },
      error = function(e) NULL
    )

    if (is.null(holders) || nrow(holders) == 0) {
      return(NULL)
    }

    full_names <- paste(holders$name, holders$surname)

    key_norm <- normalize_group_key(group_key)
    name_norm <- normalize_group_key(holders$name)
    surname_norm <- normalize_group_key(holders$surname)
    full_norm <- normalize_group_key(full_names)

    idx <- which(full_norm == key_norm)
    if (length(idx) == 0) {
      idx <- which(name_norm == key_norm)
    }
    if (length(idx) == 0) {
      idx <- which(surname_norm == key_norm)
    }
    if (length(idx) == 0) {
      idx <- which(grepl(key_norm, full_norm, fixed = TRUE))
    }

    if (length(idx) == 0) {
      return(NULL)
    }
    full_names[idx[1]]
  }

  budget_holder_notice_ui <- function(selected_id) {
    if (
      is.null(selected_id) ||
        selected_id == "" ||
        is.null(admin_data$budget_holders)
    ) {
      return(NULL)
    }
    if (selected_id == "other") {
      return(NULL)
    }

    holders <- admin_data$budget_holders
    if (nrow(holders) == 0) {
      return(NULL)
    }

    sel_id <- suppressWarnings(as.numeric(selected_id))
    sel_row <- holders[holders$id == sel_id, ]
    if (nrow(sel_row) == 0) {
      return(NULL)
    }

    group_key <- paste(sel_row$name[1], sel_row$surname[1])
    group_rows <- holders[paste(holders$name, holders$surname) == group_key, ]

    cc_values <- unique(trimws(group_rows$cost_center))
    cc_values <- cc_values[!is.na(cc_values) & cc_values != ""]
    has_multiple <- length(cc_values) > 1

    sel_cc <- trimws(sel_row$cost_center[1])
    sel_cc_norm <- toupper(gsub("[^A-Z0-9]", "", sel_cc))
    missing_cc <- is.na(sel_cc) || sel_cc == "" || sel_cc_norm == "NA"

    notices <- list()
    if (has_multiple) {
      notices <- c(
        notices,
        list(
          div(
            class = "alert alert-info",
            "Note: This group has multiple cost centers. Please verify the correct selection."
          )
        )
      )
    }
    if (missing_cc) {
      notices <- c(
        notices,
        list(
          div(
            class = "alert alert-warning",
            "No cost center is set for this group. Please notify the core facility."
          )
        )
      )
    }

    if (length(notices) == 0) {
      return(NULL)
    }
    tagList(notices)
  }

  budget_holder_other_fields_ui <- function(prefix = "") {
    name_id <- paste0(prefix, "other_bh_name")
    surname_id <- paste0(prefix, "other_bh_surname")
    cost_id <- paste0(prefix, "other_bh_cost_center")
    email_id <- paste0(prefix, "other_bh_email")

    tagList(
      h4("New Budget Holder"),
      textInput(name_id, "PI Name *", placeholder = "Enter PI first name"),
      textInput(surname_id, "PI Surname *", placeholder = "Enter PI surname"),
      textInput(
        cost_id,
        "Cost Center (optional)",
        placeholder = "Enter cost center if known"
      ),
      textInput(
        email_id,
        "PI Email (optional)",
        placeholder = "Enter PI email if known"
      ),
      tags$small("* Required fields")
    )
  }

  budget_holder_other_notice_ui <- function(cost_center_value) {
    cc <- trimws(cost_center_value %||% "")
    cc_norm <- toupper(gsub("[^A-Z0-9]", "", cc))
    if (cc == "" || cc_norm == "NA") {
      return(div(
        class = "alert alert-warning",
        "No cost center is set for this group. Please notify the core facility."
      ))
    }
    NULL
  }

  complete_login <- function(user_data) {
    if (
      "is_active" %in% names(user_data) &&
        !isTRUE(as.logical(user_data$is_active[[1]]))
    ) {
      showNotification(
        "This account is archived. Please contact an administrator.",
        type = "error",
        duration = 10
      )
      return(invisible(FALSE))
    }
    user$logged_in <- TRUE
    user$username <- user_data$username
    full_name_val <- scalar_text(user_data$full_name)
    if (is.null(full_name_val) || full_name_val == "") {
      full_name_val <- scalar_text(user_data$username)
    }
    user$full_name <- full_name_val
    user$user_id <- user_data$id
    user$is_admin <- as.logical(user_data$is_admin)

    admin_data$budget_holders <- load_budget_holders()
    admin_data$service_types <- load_service_types()
    admin_data$sequencing_depths <- load_sequencing_depths()
    admin_data$sequencing_cycles <- load_sequencing_cycles()
    admin_data$machine_cycles_options <- load_machine_cycles_options()
    admin_data$types <- load_types()
    admin_data$sequencing_platforms <- load_sequencing_platforms()
    admin_data$reference_genomes <- load_reference_genomes()

    shinyjs::hide("login_screen", anim = FALSE)
    shinyjs::show("main_app", anim = FALSE)

    if (user$is_admin) {
      load_admin_data()
    }
    invisible(TRUE)
  }

  show_profile_modal <- function(username, attrs, is_new) {
    pending_profile$active <- TRUE
    pending_profile$username <- username
    pending_profile$attrs <- attrs
    pending_profile$is_new <- is_new

    showModal(modalDialog(
      title = "Complete Your Profile",
      size = "m",
      footer = tagList(
        actionButton(
          "ldap_profile_cancel_btn",
          "Cancel",
          class = "btn-secondary"
        ),
        actionButton("ldap_profile_save_btn", "Save", class = "btn-primary")
      ),
      textInput("ldap_profile_email", "Email *", value = attrs$email %||% ""),
      textInput("ldap_profile_phone", "Phone", value = attrs$phone %||% ""),
      textInput(
        "ldap_profile_group",
        "Research Group *",
        value = attrs$ou %||% ""
      ),
      tags$small("* Required fields")
    ))
  }

  maybe_prompt_profile_update <- function(user_row, attrs) {
    if (pending_profile$active) {
      return()
    }
    missing_email <- is.null(user_row$email) ||
      is.na(user_row$email) ||
      user_row$email == ""
    missing_group <- is.null(user_row$research_group) ||
      is.na(user_row$research_group) ||
      user_row$research_group == ""

    if (missing_email || missing_group) {
      show_profile_modal(
        user_row$username,
        list(
          email = user_row$email %||% attrs$email,
          phone = user_row$phone %||% attrs$phone,
          ou = user_row$research_group %||% attrs$ou
        ),
        is_new = FALSE
      )
    }
  }

  handle_ldap_login <- function(username) {
    con <- get_db_connection()
    on.exit(dbDisconnect(con))

    user_data <- dbGetQuery(
      con,
      "SELECT * FROM users WHERE username = ?",
      params = list(username)
    )
    if (
      nrow(user_data) == 1 &&
        "is_active" %in% names(user_data) &&
        !isTRUE(as.logical(user_data$is_active[[1]]))
    ) {
      showNotification(
        "This account is archived. Please contact an administrator.",
        type = "error",
        duration = 10
      )
      ldap_login_blocked(TRUE)
      return()
    }
    attrs <- ldap_lookup_user(username)
    attrs$email <- scalar_text(attrs$email)
    attrs$phone <- scalar_text(attrs$phone)
    attrs$ou <- scalar_text(attrs$ou)
    attrs$full_name <- scalar_text(attrs$full_name)

    if (Sys.getenv("LDAP_DEBUG", "") == "1") {
      cat(
        "LDAP LOGIN ATTRS:",
        "user=",
        username,
        "email=",
        attrs$email %||% "<missing>",
        "phone=",
        attrs$phone %||% "<missing>",
        "ou=",
        attrs$ou %||% "<missing>",
        "full_name=",
        attrs$full_name %||% "<missing>",
        "\n",
        file = stderr()
      )
      flush.console()
    }

    mapped_group <- map_group_from_ldap_ou(attrs$ou, con)
    if (!is.null(mapped_group) && mapped_group != "") {
      attrs$ou <- mapped_group
    }

    if (
      dev_mode &&
        isFALSE(attrs$bind_ok) &&
        !ldap_bind_warned() &&
        is.null(attrs$email) &&
        is.null(attrs$phone) &&
        is.null(attrs$ou)
    ) {
      showNotification(
        "LDAP bind failed. Attribute lookup is disabled until LDAP_BIND_DN/PW are set.",
        type = "warning",
        duration = 10
      )
      ldap_bind_warned(TRUE)
    }

    if (nrow(user_data) == 0) {
      if (is.null(attrs$email) || attrs$email == "") {
        show_profile_modal(username, attrs, is_new = TRUE)
        return()
      }

      placeholder_pw <- digest::digest(paste0("ldap-", username))
      if (users_has_full_name(con)) {
        dbExecute(
          con,
          "
          INSERT INTO users (username, full_name, password, email, phone, research_group, is_admin)
          VALUES (?, ?, ?, ?, ?, ?, 0)
        ",
          params = list(
            username,
            attrs$full_name %||% username,
            placeholder_pw,
            attrs$email,
            attrs$phone %||% "",
            attrs$ou %||% ""
          )
        )
      } else {
        dbExecute(
          con,
          "
          INSERT INTO users (username, password, email, phone, research_group, is_admin)
          VALUES (?, ?, ?, ?, ?, 0)
        ",
          params = list(
            username,
            placeholder_pw,
            attrs$email,
            attrs$phone %||% "",
            attrs$ou %||% ""
          )
        )
      }

      user_data <- dbGetQuery(
        con,
        "SELECT * FROM users WHERE username = ?",
        params = list(username)
      )
    } else {
      # Normalize existing group value if it doesn't match budget holder names
      if (
        !is.null(user_data$research_group) && user_data$research_group[1] != ""
      ) {
        normalized_group <- map_group_from_ldap_ou(
          user_data$research_group[1],
          con
        )
        if (
          !is.null(normalized_group) &&
            normalized_group != "" &&
            normalized_group != user_data$research_group[1]
        ) {
          dbExecute(
            con,
            "
            UPDATE users SET research_group = ?
            WHERE username = ?
          ",
            params = list(normalized_group, username)
          )
          user_data <- dbGetQuery(
            con,
            "SELECT * FROM users WHERE username = ?",
            params = list(username)
          )
        }
      }

      updates <- list()
      if (
        (is.null(user_data$email) ||
          is.na(user_data$email) ||
          user_data$email == "") &&
          !is.null(attrs$email) &&
          attrs$email != ""
      ) {
        updates$email <- attrs$email
      }
      if (
        (is.null(user_data$phone) ||
          is.na(user_data$phone) ||
          user_data$phone == "") &&
          !is.null(attrs$phone) &&
          attrs$phone != ""
      ) {
        updates$phone <- attrs$phone
      }
      if (
        (is.null(user_data$research_group) ||
          is.na(user_data$research_group) ||
          user_data$research_group == "") &&
          !is.null(attrs$ou) &&
          attrs$ou != ""
      ) {
        updates$research_group <- attrs$ou
      }
      if (users_has_full_name(con)) {
        if (
          (is.null(user_data$full_name) ||
            is.na(user_data$full_name) ||
            user_data$full_name == "") &&
            !is.null(attrs$full_name) &&
            attrs$full_name != ""
        ) {
          updates$full_name <- attrs$full_name
        }
      }

      if (length(updates) > 0) {
        if (users_has_full_name(con)) {
          dbExecute(
            con,
            "
            UPDATE users SET email = ?, phone = ?, research_group = ?, full_name = ?
            WHERE username = ?
          ",
            params = list(
              updates$email %||% user_data$email,
              updates$phone %||% user_data$phone,
              updates$research_group %||% user_data$research_group,
              updates$full_name %||% user_data$full_name,
              username
            )
          )
        } else {
          dbExecute(
            con,
            "
            UPDATE users SET email = ?, phone = ?, research_group = ?
            WHERE username = ?
          ",
            params = list(
              updates$email %||% user_data$email,
              updates$phone %||% user_data$phone,
              updates$research_group %||% user_data$research_group,
              username
            )
          )
        }

        user_data <- dbGetQuery(
          con,
          "SELECT * FROM users WHERE username = ?",
          params = list(username)
        )
      }
    }

    if (nrow(user_data) == 1) {
      complete_login(user_data)
      maybe_prompt_profile_update(user_data[1, ], attrs)
    }
  }

  ##################################################################
  # END AUTH / LDAP HELPERS
  ##################################################################

  # Define status options
  status_options <- c(
    "Created",
    "Samples received",
    "Library preparation",
    "QC done",
    "Sequencing and demultiplexing",
    "Data released",
    "Legacy project"
  )

  status_colors <- c(
    "Created" = "#fff3cd",
    "Samples received" = "#cce7ff",
    "Library preparation" = "#e2e3e5",
    "QC done" = "#d1ecf1",
    "Sequencing and demultiplexing" = "#f8d7da",
    "Data released" = "#d4edda",
    "Legacy project" = "#e9ecef"
  )

  edit_status_colors <- c(
    "Created" = "#D73027",
    "Samples received" = "#FDAE61",
    "Library preparation" = "#FEE08B",
    "QC done" = "#D9EF8B",
    "Sequencing and demultiplexing" = "#91CF60",
    "Data released" = "#1A9850",
    "Legacy project" = "#E9ECEF"
  )

  edit_status_color <- function(status) {
    color <- unname(edit_status_colors[[to_scalar_text(status, "")]])
    if (length(color) == 0 || is.na(color) || !nzchar(color)) {
      "#E9ECEF"
    } else {
      color
    }
  }

  edit_status_badge <- function(status) {
    status_value <- to_scalar_text(status, "Created")
    span(
      class = "edit-status-badge",
      style = paste0("background-color:", edit_status_color(status_value), ";"),
      status_value
    )
  }

  status_history_date <- function(value) {
    value <- to_scalar_text(value, "")
    if (!nzchar(value)) return("")
    if (grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}", value)) {
      return(substr(value, 1, 10))
    }
    parsed <- suppressWarnings(as.POSIXct(value))
    if (is.na(parsed)) value else format(parsed, "%Y-%m-%d")
  }

  load_project_status_history <- function(con, project_id) {
    dbGetQuery(
      con,
      "
      SELECT id, status, changed_at, changed_by
      FROM project_status_history
      WHERE project_id = ?
      ORDER BY changed_at, id
      ",
      params = list(project_id)
    )
  }

  project_status_history_ui <- function(history, current_status) {
    if (is.null(history) || nrow(history) == 0) return(NULL)

    previous <- history
    last_row <- nrow(previous)
    if (
      last_row > 0 &&
        identical(
          to_scalar_text(previous$status[[last_row]], ""),
          to_scalar_text(current_status, "")
        )
    ) {
      previous <- previous[-last_row, , drop = FALSE]
    }
    if (nrow(previous) == 0) return(NULL)

    div(
      class = "edit-status-history",
      div(class = "edit-status-history-title", "Completed statuses"),
      lapply(seq_len(nrow(previous)), function(i) {
        div(
          class = "edit-status-history-row",
          edit_status_badge(previous$status[[i]]),
          span(
            class = "edit-status-history-date",
            status_history_date(previous$changed_at[[i]])
          )
        )
      })
    )
  }

  make_status_choices <- function(current_status = NULL) {
    choices <- status_options
    if (
      !is.null(current_status) &&
        nzchar(current_status) &&
        !(current_status %in% choices)
    ) {
      choices <- c(
        choices,
        setNames(current_status, paste0(current_status, " (legacy)"))
      )
    }
    choices
  }

  legacy_status_replacements <- c(
    "Data analysis" = "Sequencing and demultiplexing"
  )

  projects_has_additional_cost <- function(con) {
    tryCatch(
      {
        "additional_cost" %in%
          dbGetQuery(con, "PRAGMA table_info(projects)")$name
      },
      error = function(e) FALSE
    )
  }

  ensure_projects_additional_cost_column <- function(con) {
    if (!projects_has_additional_cost(con)) {
      dbExecute(con, "ALTER TABLE projects ADD COLUMN additional_cost REAL")
    }
    invisible(NULL)
  }

  default_machine_cycles_options <- c(
    "2×60bp NovaSeq",
    "2× 75bp Aviti",
    "2× 75bp PE-Seq",
    "45bp SE-seq - CRISPR"
  )

  legacy_machine_cycles_map <- c(
    "2x 60bp NovaSeq" = "2×60bp NovaSeq",
    "2x 75bp AVITI" = "2× 75bp Aviti",
    "2x 75bp paired end sequencing" = "2× 75bp PE-Seq",
    "45bp single end sequencing - CRISPR" = "45bp SE-seq - CRISPR"
  )

  ensure_ngs_cost_schema <- function(con) {
    project_columns <- dbGetQuery(con, "PRAGMA table_info(projects)")$name
    if (!("machine_cycles" %in% project_columns)) {
      dbExecute(con, "ALTER TABLE projects ADD COLUMN machine_cycles TEXT")
    }

    cycle_columns <- dbGetQuery(
      con,
      "PRAGMA table_info(sequencing_cycles)"
    )$name
    if (!("pricing_mode" %in% cycle_columns)) {
      dbExecute(
        con,
        "ALTER TABLE sequencing_cycles ADD COLUMN pricing_mode TEXT NOT NULL DEFAULT 'additional'"
      )
    }

    machine_options_table_exists <- dbExistsTable(
      con,
      "machine_cycles_options"
    )
    dbExecute(
      con,
      "
      CREATE TABLE IF NOT EXISTS machine_cycles_options (
        id INTEGER PRIMARY KEY AUTOINCREMENT,
        label TEXT UNIQUE NOT NULL,
        created_at DATETIME DEFAULT CURRENT_TIMESTAMP
      )
      "
    )
    if (!machine_options_table_exists) {
      for (option_label in default_machine_cycles_options) {
        dbExecute(
          con,
          "INSERT INTO machine_cycles_options (label) VALUES (?)",
          params = list(option_label)
        )
      }
    }

    pricing_assignments <- list(
      upto_150 = c(
        "upto 100/150 cycles (2x60 or 2x 75)",
        names(legacy_machine_cycles_map)
      ),
      upto_300 = "upto 200/300 cycles (2x 110 or 2x150)",
      additional = c(
        "upto 600 cycels (2x 300bp)",
        "ONT - Nanopore sequencing "
      )
    )
    for (pricing_mode in names(pricing_assignments)) {
      for (description in pricing_assignments[[pricing_mode]]) {
        dbExecute(
          con,
          "UPDATE sequencing_cycles SET pricing_mode = ? WHERE cycles_description = ?",
          params = list(pricing_mode, description)
        )
      }
    }

    for (legacy_label in names(legacy_machine_cycles_map)) {
      dbExecute(
        con,
        "
        UPDATE projects
        SET machine_cycles = ?
        WHERE (machine_cycles IS NULL OR trim(machine_cycles) = '')
          AND sequencing_cycles_id IN (
            SELECT id FROM sequencing_cycles WHERE cycles_description = ?
          )
        ",
        params = list(
          unname(legacy_machine_cycles_map[[legacy_label]]),
          legacy_label
        )
      )
    }

    invisible(NULL)
  }

  ensure_archive_schema <- function(con) {
    archive_tables <- c(
      "users",
      "budget_holders",
      "service_types",
      "sequencing_depths",
      "sequencing_cycles",
      "sequencing_platforms",
      "types",
      "reference_genomes",
      "machine_cycles_options"
    )
    for (table_name in archive_tables) {
      fields <- dbListFields(con, table_name)
      table_sql <- as.character(dbQuoteIdentifier(con, table_name))
      if (!("is_active" %in% fields)) {
        dbExecute(
          con,
          paste0(
            "ALTER TABLE ",
            table_sql,
            " ADD COLUMN is_active INTEGER NOT NULL DEFAULT 1"
          )
        )
      }
      if (!("archived_at" %in% fields)) {
        dbExecute(
          con,
          paste0("ALTER TABLE ", table_sql, " ADD COLUMN archived_at DATETIME")
        )
      }
      if (!("archived_by" %in% fields)) {
        dbExecute(
          con,
          paste0("ALTER TABLE ", table_sql, " ADD COLUMN archived_by TEXT")
        )
      }
    }
    invisible(NULL)
  }

  ensure_sample_sheet_schema <- function(con) {
    dbExecute(
      con,
      "
      CREATE TABLE IF NOT EXISTS app_settings (
        setting_key TEXT PRIMARY KEY,
        setting_value TEXT NOT NULL,
        updated_at DATETIME DEFAULT CURRENT_TIMESTAMP,
        updated_by TEXT
      )
      "
    )
    dbExecute(
      con,
      "
      INSERT OR IGNORE INTO app_settings (
        setting_key, setting_value, updated_by
      ) VALUES ('sample_sheet_required', '0', 'migration')
      "
    )
    dbExecute(
      con,
      "
      INSERT OR IGNORE INTO app_settings (
        setting_key, setting_value, updated_by
      ) VALUES ('sample_sheet_diagnostics_enabled', '1', 'migration')
      "
    )
    dbExecute(
      con,
      "
      INSERT OR IGNORE INTO app_settings (
        setting_key, setting_value, updated_by
      ) VALUES ('sample_sheet_diagnostic_email_enabled', '0', 'migration')
      "
    )
    ngs_ensure_upload_diagnostic_schema(con)
    dbExecute(
      con,
      "
      CREATE TABLE IF NOT EXISTS project_sample_sheets (
        id INTEGER PRIMARY KEY AUTOINCREMENT,
        project_row_id INTEGER UNIQUE NOT NULL,
        original_name TEXT NOT NULL,
        stored_name TEXT NOT NULL,
        stored_path TEXT,
        storage_root TEXT,
        storage_status TEXT NOT NULL,
        storage_error TEXT,
        sha256 TEXT NOT NULL,
        uploaded_by TEXT NOT NULL,
        created_at DATETIME DEFAULT CURRENT_TIMESTAMP,
        updated_at DATETIME DEFAULT CURRENT_TIMESTAMP,
        FOREIGN KEY (project_row_id) REFERENCES projects (id) ON DELETE CASCADE
      )
      "
    )
    dbExecute(
      con,
      "
      CREATE INDEX IF NOT EXISTS idx_project_sample_sheets_status
      ON project_sample_sheets (storage_status, created_at)
      "
    )
    invisible(NULL)
  }

  sample_sheet_upload_required <- function(con = NULL) {
    close_connection <- FALSE
    if (is.null(con)) {
      con <- dbConnect(RSQLite::SQLite(), "sequencing_projects.db")
      close_connection <- TRUE
    }
    on.exit(if (close_connection) dbDisconnect(con), add = TRUE)
    ensure_sample_sheet_schema(con)
    value <- dbGetQuery(
      con,
      "SELECT setting_value FROM app_settings WHERE setting_key = 'sample_sheet_required' LIMIT 1"
    )
    nrow(value) > 0 && ngs_env_flag_value(value$setting_value[[1]])
  }

  set_sample_sheet_upload_required <- function(con, required, updated_by) {
    dbExecute(
      con,
      "
      INSERT INTO app_settings (
        setting_key, setting_value, updated_at, updated_by
      ) VALUES ('sample_sheet_required', ?, CURRENT_TIMESTAMP, ?)
      ON CONFLICT(setting_key) DO UPDATE SET
        setting_value = excluded.setting_value,
        updated_at = CURRENT_TIMESTAMP,
        updated_by = excluded.updated_by
      ",
      params = list(if (isTRUE(required)) "1" else "0", updated_by)
    )
    invisible(required)
  }

  sample_sheet_diagnostics_settings <- function(con = NULL) {
    close_connection <- FALSE
    if (is.null(con)) {
      con <- dbConnect(RSQLite::SQLite(), "sequencing_projects.db")
      close_connection <- TRUE
    }
    on.exit(if (close_connection) dbDisconnect(con), add = TRUE)
    ensure_sample_sheet_schema(con)
    list(
      enabled = ngs_app_setting_flag(
        con,
        "sample_sheet_diagnostics_enabled",
        default = TRUE
      ),
      email_enabled = ngs_app_setting_flag(
        con,
        "sample_sheet_diagnostic_email_enabled",
        default = FALSE
      )
    )
  }

  set_sample_sheet_diagnostics_settings <- function(
    con,
    enabled,
    email_enabled,
    updated_by
  ) {
    ngs_set_app_setting_flag(
      con,
      "sample_sheet_diagnostics_enabled",
      enabled,
      updated_by
    )
    ngs_set_app_setting_flag(
      con,
      "sample_sheet_diagnostic_email_enabled",
      isTRUE(enabled) && isTRUE(email_enabled),
      updated_by
    )
    invisible(NULL)
  }

  sample_sheet_session_id <- function() {
    token <- ngs_scalar_text(session$token)
    if (!nzchar(token)) return("")
    substr(digest::digest(token, algo = "sha256", serialize = FALSE), 1L, 16L)
  }

  record_sample_sheet_diagnostic <- function(
    event_type,
    severity,
    message,
    file_name = "",
    file_size = NA_real_,
    mime_type = "",
    details = "",
    client_url = "",
    user_agent = "",
    event_key = ""
  ) {
    con <- get_db_connection()
    on.exit(dbDisconnect(con), add = TRUE)
    settings <- sample_sheet_diagnostics_settings(con)
    event_key <- ngs_scalar_text(event_key)
    if (!nzchar(event_key)) {
      event_key <- paste0(
        "server-",
        digest::digest(
          paste(
            sample_sheet_session_id(),
            event_type,
            file_name,
            file_size,
            message,
            format(Sys.time(), "%Y-%m-%d %H:%M:%OS6"),
            runif(1),
            sep = "|"
          ),
          algo = "sha256",
          serialize = FALSE
        )
      )
    }
    if (!isTRUE(settings$enabled)) {
      return(list(id = NA_integer_, event_key = event_key, enabled = FALSE))
    }
    diagnostic_username <- ngs_scalar_text(user$username)
    if (!nzchar(diagnostic_username)) {
      request_user_candidates <- c(
        session$request$HTTP_X_REMOTE_USER,
        session$request$HTTP_X_FORWARDED_USER,
        session$request$REMOTE_USER
      )
      request_user_candidates <- request_user_candidates[
        !is.na(request_user_candidates) & nzchar(trimws(request_user_candidates))
      ]
      if (length(request_user_candidates) > 0) {
        diagnostic_username <- trimws(request_user_candidates[[1]])
      }
    }
    diagnostic_id <- ngs_record_upload_diagnostic(
      con = con,
      event_key = event_key,
      event_type = event_type,
      severity = severity,
      username = diagnostic_username,
      file_name = file_name,
      file_size = file_size,
      mime_type = mime_type,
      message = message,
      details = details,
      session_id = sample_sheet_session_id(),
      client_url = client_url,
      user_agent = user_agent
    )
    cat(
      "SAMPLE SHEET DIAGNOSTIC:",
      paste0("id=", diagnostic_id),
      paste0("type=", event_type),
      paste0("user=", diagnostic_username),
      paste0("message=", message),
      "\n",
      file = stderr()
    )
    flush.console()
    isolate(
      sample_sheet_diagnostics_refresh(sample_sheet_diagnostics_refresh() + 1L)
    )
    list(
      id = diagnostic_id,
      event_key = event_key,
      enabled = TRUE,
      email_enabled = isTRUE(settings$email_enabled)
    )
  }

  ensure_reference_integrity_guards <- function(con) {
    guard_triggers <- c(
      protect_users_in_use = "
        CREATE TRIGGER IF NOT EXISTS protect_users_in_use
        BEFORE DELETE ON users
        WHEN EXISTS (
          SELECT 1 FROM projects
          WHERE user_id = OLD.id
             OR lower(trim(responsible_user)) = lower(trim(OLD.username))
             OR (
               OLD.full_name IS NOT NULL
               AND trim(OLD.full_name) <> ''
               AND lower(trim(responsible_user)) = lower(trim(OLD.full_name))
             )
             OR lower(trim(responsible_user)) LIKE
                ('%(' || lower(trim(OLD.username)) || ')')
        )
        BEGIN
          SELECT RAISE(ABORT, 'User is referenced by one or more projects');
        END",
      protect_budget_holders_in_use = "
        CREATE TRIGGER IF NOT EXISTS protect_budget_holders_in_use
        BEFORE DELETE ON budget_holders
        WHEN EXISTS (SELECT 1 FROM projects WHERE budget_id = OLD.id)
        BEGIN
          SELECT RAISE(ABORT, 'Budget holder is referenced by one or more projects');
        END",
      protect_service_types_in_use = "
        CREATE TRIGGER IF NOT EXISTS protect_service_types_in_use
        BEFORE DELETE ON service_types
        WHEN EXISTS (SELECT 1 FROM projects WHERE service_type_id = OLD.id)
        BEGIN
          SELECT RAISE(ABORT, 'Sample service type is referenced by one or more projects');
        END",
      protect_sequencing_depths_in_use = "
        CREATE TRIGGER IF NOT EXISTS protect_sequencing_depths_in_use
        BEFORE DELETE ON sequencing_depths
        WHEN EXISTS (SELECT 1 FROM projects WHERE sequencing_depth_id = OLD.id)
        BEGIN
          SELECT RAISE(ABORT, 'Sequencing depth is referenced by one or more projects');
        END",
      protect_sequencing_cycles_in_use = "
        CREATE TRIGGER IF NOT EXISTS protect_sequencing_cycles_in_use
        BEFORE DELETE ON sequencing_cycles
        WHEN EXISTS (SELECT 1 FROM projects WHERE sequencing_cycles_id = OLD.id)
        BEGIN
          SELECT RAISE(ABORT, 'Sequencing cycle is referenced by one or more projects');
        END",
      protect_types_in_use = "
        CREATE TRIGGER IF NOT EXISTS protect_types_in_use
        BEFORE DELETE ON types
        WHEN EXISTS (SELECT 1 FROM projects WHERE type_id = OLD.id)
        BEGIN
          SELECT RAISE(ABORT, 'Sample type is referenced by one or more projects');
        END",
      protect_reference_genomes_in_use = "
        CREATE TRIGGER IF NOT EXISTS protect_reference_genomes_in_use
        BEFORE DELETE ON reference_genomes
        WHEN EXISTS (
          SELECT 1 FROM projects
          WHERE lower(trim(reference_genome)) = lower(trim(OLD.name))
        )
        BEGIN
          SELECT RAISE(ABORT, 'Reference genome is referenced by one or more projects');
        END",
      protect_reference_genome_renames_in_use = "
        CREATE TRIGGER IF NOT EXISTS protect_reference_genome_renames_in_use
        BEFORE UPDATE OF name ON reference_genomes
        WHEN lower(trim(NEW.name)) <> lower(trim(OLD.name))
          AND EXISTS (
            SELECT 1 FROM projects
            WHERE lower(trim(reference_genome)) = lower(trim(OLD.name))
          )
        BEGIN
          SELECT RAISE(ABORT, 'Update project values before renaming this reference genome');
        END",
      protect_sequencing_platforms_in_use = "
        CREATE TRIGGER IF NOT EXISTS protect_sequencing_platforms_in_use
        BEFORE DELETE ON sequencing_platforms
        WHEN EXISTS (
          SELECT 1 FROM projects
          WHERE lower(trim(sequencing_platform)) = lower(trim(OLD.name))
        )
        BEGIN
          SELECT RAISE(ABORT, 'Sequencing platform is referenced by one or more projects');
        END",
      protect_sequencing_platform_renames_in_use = "
        CREATE TRIGGER IF NOT EXISTS protect_sequencing_platform_renames_in_use
        BEFORE UPDATE OF name ON sequencing_platforms
        WHEN lower(trim(NEW.name)) <> lower(trim(OLD.name))
          AND EXISTS (
            SELECT 1 FROM projects
            WHERE lower(trim(sequencing_platform)) = lower(trim(OLD.name))
          )
        BEGIN
          SELECT RAISE(ABORT, 'Update project values before renaming this sequencing platform');
        END"
    )

    for (trigger_sql in unname(guard_triggers)) {
      dbExecute(con, trigger_sql)
    }
    invisible(NULL)
  }

  ensure_cost_snapshot_schema <- function(con) {
    dbExecute(
      con,
      "
      CREATE TABLE IF NOT EXISTS project_cost_snapshots (
        id INTEGER PRIMARY KEY AUTOINCREMENT,
        project_row_id INTEGER UNIQUE NOT NULL,
        project_public_id INTEGER,
        num_samples REAL,
        service_type_label TEXT,
        service_unit_cost REAL,
        service_subtotal REAL,
        depth_label TEXT,
        cycles_label TEXT,
        pricing_mode TEXT,
        sequencing_cost REAL,
        additional_cost REAL,
        base_cost REAL,
        calculated_total REAL,
        locked_total REAL NOT NULL,
        completeness TEXT NOT NULL DEFAULT 'complete',
        review_status TEXT NOT NULL DEFAULT 'complete',
        review_reason TEXT,
        review_note TEXT,
        source TEXT NOT NULL,
        locked_at DATETIME DEFAULT CURRENT_TIMESTAMP,
        locked_by TEXT,
        reviewed_at DATETIME,
        reviewed_by TEXT,
        FOREIGN KEY (project_row_id) REFERENCES projects (id)
      )
      "
    )
    dbExecute(
      con,
      "
      CREATE TABLE IF NOT EXISTS project_cost_unlock_log (
        id INTEGER PRIMARY KEY AUTOINCREMENT,
        project_row_id INTEGER NOT NULL,
        project_public_id INTEGER,
        previous_snapshot_id INTEGER,
        previous_locked_total REAL,
        unlock_reason TEXT NOT NULL,
        unlocked_at DATETIME DEFAULT CURRENT_TIMESTAMP,
        unlocked_by TEXT NOT NULL,
        relocked_at DATETIME,
        relocked_by TEXT,
        FOREIGN KEY (project_row_id) REFERENCES projects (id)
      )
      "
    )
    dbExecute(
      con,
      "
      CREATE UNIQUE INDEX IF NOT EXISTS one_open_cost_unlock_per_project
      ON project_cost_unlock_log (project_row_id)
      WHERE relocked_at IS NULL
      "
    )
    invisible(NULL)
  }

  create_project_cost_snapshot <- function(
    con,
    project_row_id,
    locked_by = "system",
    source = "status_transition"
  ) {
    existing <- dbGetQuery(
      con,
      "SELECT id FROM project_cost_snapshots WHERE project_row_id = ?",
      params = list(project_row_id)
    )
    if (nrow(existing) > 0) {
      return(invisible(FALSE))
    }

    row <- dbGetQuery(
      con,
      "
      SELECT
        p.id AS project_row_id,
        p.project_id AS project_public_id,
        p.num_samples,
        p.service_type_id,
        p.sequencing_depth_id,
        p.sequencing_cycles_id,
        p.additional_cost,
        p.total_cost AS stored_total,
        st.service_type AS service_type_label,
        st.costs_per_sample AS service_unit_cost,
        sd.depth_description AS depth_label,
        sd.cost_upto_150_cycles,
        sd.cost_upto_300_cycles,
        sc.cycles_description AS cycles_label,
        sc.pricing_mode
      FROM projects p
      LEFT JOIN service_types st ON st.id = p.service_type_id
      LEFT JOIN sequencing_depths sd ON sd.id = p.sequencing_depth_id
      LEFT JOIN sequencing_cycles sc ON sc.id = p.sequencing_cycles_id
      WHERE p.id = ?
      LIMIT 1
      ",
      params = list(project_row_id)
    )
    if (nrow(row) == 0) {
      return(invisible(FALSE))
    }

    scalar_number <- function(value) {
      value <- suppressWarnings(as.numeric(value[[1]]))
      if (length(value) == 0 || is.na(value)) NA_real_ else value
    }
    scalar_label <- function(value, fallback) {
      if (length(value) == 0 || is.na(value[[1]]) || !nzchar(trimws(value[[1]]))) {
        fallback
      } else {
        trimws(as.character(value[[1]]))
      }
    }
    snapshot_currency <- function(value) {
      if (is.na(value)) return("(unavailable)")
      paste0(
        "€",
        format(
          round(as.numeric(value), 2),
          nsmall = 2,
          big.mark = ",",
          scientific = FALSE,
          trim = TRUE
        )
      )
    }

    sample_count <- scalar_number(row$num_samples)
    service_unit_cost <- scalar_number(row$service_unit_cost)
    additional_cost <- scalar_number(row$additional_cost)
    if (is.na(additional_cost)) additional_cost <- 0
    stored_total <- scalar_number(row$stored_total)
    pricing_mode <- scalar_label(row$pricing_mode, "")

    missing_parts <- character(0)
    if (is.na(service_unit_cost)) missing_parts <- c(missing_parts, "sample service")
    if (is.na(row$depth_label[[1]])) missing_parts <- c(missing_parts, "sequencing depth")
    if (!nzchar(pricing_mode)) missing_parts <- c(missing_parts, "read length/cycles")

    service_subtotal <- if (!is.na(sample_count) && !is.na(service_unit_cost)) {
      sample_count * service_unit_cost
    } else {
      NA_real_
    }
    sequencing_cost <- NA_real_
    if (!is.na(row$depth_label[[1]]) && nzchar(pricing_mode)) {
      if (identical(pricing_mode, "upto_150")) {
        sequencing_cost <- scalar_number(row$cost_upto_150_cycles)
      } else if (identical(pricing_mode, "upto_300")) {
        sequencing_cost <- scalar_number(row$cost_upto_300_cycles)
      } else if (identical(pricing_mode, "additional")) {
        sequencing_cost <- 0
      }
    }
    if (is.na(sequencing_cost) && !"sequencing depth" %in% missing_parts && !"read length/cycles" %in% missing_parts) {
      missing_parts <- c(missing_parts, "sequencing price")
    }

    base_cost <- if (!is.na(service_subtotal) && !is.na(sequencing_cost)) {
      service_subtotal + sequencing_cost
    } else {
      NA_real_
    }
    calculated_total <- if (!is.na(base_cost)) base_cost + additional_cost else NA_real_
    locked_total <- if (!is.na(stored_total)) {
      stored_total
    } else if (!is.na(calculated_total)) {
      calculated_total
    } else {
      0
    }

    review_status <- "complete"
    completeness <- "complete"
    review_reason <- ""
    if (length(missing_parts) > 0) {
      review_status <- "needs_review"
      completeness <- "incomplete"
      review_reason <- paste0(
        "Historical lookup data is missing: ",
        paste(unique(missing_parts), collapse = ", "),
        ". The stored total was preserved."
      )
    } else if (is.na(stored_total)) {
      review_status <- "needs_review"
      review_reason <- "No stored total was available; the current calculated total was locked."
    } else if (is.na(calculated_total) || abs(stored_total - calculated_total) >= 0.01) {
      review_status <- "needs_review"
      review_reason <- paste0(
        "Stored total ",
        snapshot_currency(stored_total),
        " differs from the current calculation ",
        snapshot_currency(calculated_total),
        ". The stored total was preserved."
      )
    }

    dbExecute(
      con,
      "
      INSERT INTO project_cost_snapshots (
        project_row_id, project_public_id, num_samples,
        service_type_label, service_unit_cost, service_subtotal,
        depth_label, cycles_label, pricing_mode, sequencing_cost,
        additional_cost, base_cost, calculated_total, locked_total,
        completeness, review_status, review_reason, source, locked_by
      ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)
      ",
      params = list(
        row$project_row_id[[1]],
        row$project_public_id[[1]],
        sample_count,
        scalar_label(
          row$service_type_label,
          paste0("[Missing service type ID ", row$service_type_id[[1]], "]")
        ),
        service_unit_cost,
        service_subtotal,
        scalar_label(
          row$depth_label,
          paste0("[Missing depth ID ", row$sequencing_depth_id[[1]], "]")
        ),
        scalar_label(
          row$cycles_label,
          paste0("[Missing cycles ID ", row$sequencing_cycles_id[[1]], "]")
        ),
        if (nzchar(pricing_mode)) pricing_mode else NA_character_,
        sequencing_cost,
        additional_cost,
        base_cost,
        calculated_total,
        locked_total,
        completeness,
        review_status,
        review_reason,
        source,
        locked_by
      )
    )
    dbExecute(
      con,
      "
      UPDATE project_cost_unlock_log
      SET relocked_at = CURRENT_TIMESTAMP, relocked_by = ?
      WHERE project_row_id = ? AND relocked_at IS NULL
      ",
      params = list(locked_by, project_row_id)
    )
    invisible(TRUE)
  }

  backfill_released_cost_snapshots <- function(con) {
    rows <- dbGetQuery(
      con,
      "
      SELECT p.id
      FROM projects p
      LEFT JOIN project_cost_snapshots pcs ON pcs.project_row_id = p.id
      LEFT JOIN project_cost_unlock_log pcul
        ON pcul.project_row_id = p.id AND pcul.relocked_at IS NULL
      WHERE p.status = 'Data released'
        AND pcs.id IS NULL
        AND pcul.id IS NULL
      ORDER BY p.id
      "
    )
    if (nrow(rows) > 0) {
      for (project_row_id in rows$id) {
        create_project_cost_snapshot(
          con,
          project_row_id,
          locked_by = "migration",
          source = "legacy_stored_total"
        )
      }
    }
    invisible(nrow(rows))
  }

  projects_table_sql <- function(con) {
    row <- dbGetQuery(
      con,
      "
      SELECT sql
      FROM sqlite_master
      WHERE type = 'table' AND name = 'projects'
    "
    )
    if (nrow(row) == 0 || is.null(row$sql[[1]]) || is.na(row$sql[[1]])) {
      return("")
    }
    row$sql[[1]]
  }

  projects_status_constraint_needs_rebuild <- function(con) {
    table_sql <- projects_table_sql(con)
    has_status_check <- grepl(
      "CHECK\\s*\\(\\s*status\\s+IN",
      table_sql,
      ignore.case = TRUE
    )
    has_old_status <- grepl(
      names(legacy_status_replacements)[[1]],
      table_sql,
      fixed = TRUE
    )
    has_new_status <- grepl(
      unname(legacy_status_replacements)[[1]],
      table_sql,
      fixed = TRUE
    )

    has_status_check && (has_old_status || !has_new_status)
  }

  ensure_auto_project_id_trigger <- function(con) {
    dbExecute(con, "DROP TRIGGER IF EXISTS auto_project_id")
    dbExecute(
      con,
      "
      CREATE TRIGGER IF NOT EXISTS auto_project_id
      AFTER INSERT ON projects
      FOR EACH ROW
      WHEN NEW.project_id IS NULL
      BEGIN
        UPDATE projects
        SET project_id = (SELECT COALESCE(MAX(project_id), 0) + 1 FROM projects)
        WHERE id = NEW.id;
      END;
    "
    )
    invisible(NULL)
  }

  create_projects_table_with_current_statuses <- function(
    con,
    table_name = "projects"
  ) {
    table_name_sql <- as.character(dbQuoteIdentifier(con, table_name))

    dbExecute(
      con,
      paste0(
        "
      CREATE TABLE ",
        table_name_sql,
        " (
        id INTEGER PRIMARY KEY AUTOINCREMENT,
        project_id INTEGER UNIQUE,
        project_name TEXT NOT NULL,
        user_id INTEGER NOT NULL,
        responsible_user TEXT NOT NULL,
        reference_genome TEXT NOT NULL,
        service_type_id INTEGER NOT NULL,
        budget_id INTEGER NOT NULL,
        description TEXT,
        num_samples INTEGER,
        sequencing_platform TEXT,
        machine_cycles TEXT,
        sequencing_depth_id INTEGER NOT NULL,
        sequencing_cycles_id INTEGER NOT NULL,
        kickoff_meeting INTEGER,
        type_id INTEGER,
        additional_cost REAL,
        total_cost REAL,
        status TEXT DEFAULT 'Created' CHECK(status IN (
          'Created',
          'Samples received',
          'Library preparation',
          'QC done',
          'Sequencing and demultiplexing',
          'Data released',
          'Legacy project'
        )),
        created_at DATETIME DEFAULT CURRENT_TIMESTAMP,
        updated_at DATETIME DEFAULT CURRENT_TIMESTAMP,
        FOREIGN KEY (user_id) REFERENCES users (id),
        FOREIGN KEY (type_id) REFERENCES types (id),
        FOREIGN KEY (service_type_id) REFERENCES service_types (id),
        FOREIGN KEY (budget_id) REFERENCES budget_holders (id),
        FOREIGN KEY (sequencing_depth_id) REFERENCES sequencing_depths (id),
        FOREIGN KEY (sequencing_cycles_id) REFERENCES sequencing_cycles (id)
      )
    "
      )
    )
  }

  copy_projects_rows <- function(
    con,
    source_table,
    destination_table = "projects"
  ) {
    source_table_sql <- as.character(dbQuoteIdentifier(con, source_table))
    destination_table_sql <- as.character(dbQuoteIdentifier(
      con,
      destination_table
    ))
    source_columns <- dbGetQuery(
      con,
      paste0("PRAGMA table_info(", source_table_sql, ")")
    )$name
    destination_columns <- dbGetQuery(
      con,
      paste0("PRAGMA table_info(", destination_table_sql, ")")
    )$name
    copy_columns <- destination_columns[destination_columns %in% source_columns]

    insert_columns <- vapply(
      copy_columns,
      function(column) as.character(dbQuoteIdentifier(con, column)),
      character(1)
    )
    select_columns <- vapply(
      copy_columns,
      function(column) {
        if (column == "status") {
          return(
            "
          CASE
            WHEN status = 'Data analysis' THEN 'Sequencing and demultiplexing'
            ELSE status
          END AS status
        "
          )
        }
        as.character(dbQuoteIdentifier(con, column))
      },
      character(1)
    )

    dbExecute(
      con,
      paste0(
        "INSERT INTO ",
        destination_table_sql,
        " (",
        paste(insert_columns, collapse = ", "),
        ") ",
        "SELECT ",
        paste(select_columns, collapse = ", "),
        " FROM ",
        source_table_sql
      )
    )
  }

  rebuild_projects_status_constraint <- function(con) {
    new_table <- paste0(
      "projects_status_migration_new_",
      format(Sys.time(), "%Y%m%d%H%M%S")
    )
    new_table_sql <- as.character(dbQuoteIdentifier(con, new_table))
    previous_foreign_keys <- dbGetQuery(
      con,
      "PRAGMA foreign_keys"
    )$foreign_keys[[1]]

    dbExecute(con, "PRAGMA foreign_keys=OFF")
    dbBegin(con)

    committed <- FALSE
    tryCatch(
      {
        create_projects_table_with_current_statuses(con, new_table)
        copy_projects_rows(con, "projects", new_table)
        dbExecute(con, "DROP TABLE projects")
        dbExecute(
          con,
          paste("ALTER TABLE", new_table_sql, "RENAME TO projects")
        )
        ensure_auto_project_id_trigger(con)

        dbCommit(con)
        committed <- TRUE
      },
      error = function(e) {
        if (!committed) {
          try(dbRollback(con), silent = TRUE)
        }
        stop(e)
      },
      finally = {
        if (isTRUE(previous_foreign_keys == 1)) {
          dbExecute(con, "PRAGMA foreign_keys=ON")
        }
      }
    )

    invisible(NULL)
  }

  normalize_legacy_project_status_values <- function(con) {
    dbExecute(
      con,
      "
      UPDATE projects
      SET status = ?
      WHERE status = ?
    ",
      params = list(
        unname(legacy_status_replacements)[[1]],
        names(legacy_status_replacements)[[1]]
      )
    )
    invisible(NULL)
  }

  ensure_projects_status_schema <- function(con) {
    if (projects_status_constraint_needs_rebuild(con)) {
      rebuild_projects_status_constraint(con)
    } else {
      normalize_legacy_project_status_values(con)
    }
    invisible(NULL)
  }

  ensure_project_status_history_schema <- function(con) {
    dbExecute(
      con,
      "
      CREATE TABLE IF NOT EXISTS project_status_history (
        id INTEGER PRIMARY KEY AUTOINCREMENT,
        project_id INTEGER NOT NULL,
        status TEXT NOT NULL,
        changed_at DATETIME NOT NULL DEFAULT CURRENT_TIMESTAMP,
        changed_by TEXT,
        FOREIGN KEY (project_id) REFERENCES projects (id) ON DELETE CASCADE
      )
      "
    )
    dbExecute(
      con,
      "
      CREATE INDEX IF NOT EXISTS idx_project_status_history_project_id
      ON project_status_history (project_id, changed_at, id)
      "
    )
    dbExecute(
      con,
      "
      INSERT INTO project_status_history (
        project_id, status, changed_at, changed_by
      )
      SELECT
        p.id,
        COALESCE(NULLIF(trim(p.status), ''), 'Created'),
        COALESCE(NULLIF(p.updated_at, ''), NULLIF(p.created_at, ''), CURRENT_TIMESTAMP),
        'migration'
      FROM projects p
      WHERE NOT EXISTS (
        SELECT 1
        FROM project_status_history h
        WHERE h.project_id = p.id
      )
      "
    )
    invisible(NULL)
  }

  format_cost_amount <- function(value) {
    numeric_value <- suppressWarnings(as.numeric(value))
    if (length(numeric_value) == 0 || is.na(numeric_value)) {
      return("")
    }
    sprintf("%.2f", numeric_value)
  }

  parse_additional_cost <- function(value) {
    raw_value <- ""
    if (!is.null(value) && length(value) > 0) {
      raw_value <- as.character(value[[1]])
    }
    raw_value <- trimws(raw_value)

    if (raw_value == "") {
      return(list(valid = TRUE, empty = TRUE, value = NA_real_, error = NULL))
    }

    normalized <- gsub(",", ".", raw_value, fixed = TRUE)
    normalized <- gsub("\\s+", "", normalized)

    if (!grepl("^([0-9]+(\\.[0-9]+)?|\\.[0-9]+)$", normalized)) {
      return(list(
        valid = FALSE,
        empty = FALSE,
        value = NA_real_,
        error = "Additional costs must be a non-negative number (e.g., 125 or 125.50)."
      ))
    }

    numeric_value <- suppressWarnings(as.numeric(normalized))
    if (is.na(numeric_value) || numeric_value < 0) {
      return(list(
        valid = FALSE,
        empty = FALSE,
        value = NA_real_,
        error = "Additional costs must be a non-negative number (e.g., 125 or 125.50)."
      ))
    }

    list(
      valid = TRUE,
      empty = FALSE,
      value = round(numeric_value, 2),
      error = NULL
    )
  }

  users_has_full_name <- function(con) {
    tryCatch(
      {
        "full_name" %in% dbGetQuery(con, "PRAGMA table_info(users)")$name
      },
      error = function(e) FALSE
    )
  }

  ensure_users_full_name_column <- function(con) {
    if (!users_has_full_name(con)) {
      dbExecute(con, "ALTER TABLE users ADD COLUMN full_name TEXT")
    }
    dbExecute(
      con,
      "
      UPDATE users
      SET full_name = username
      WHERE full_name IS NULL OR TRIM(full_name) = ''
    "
    )
    invisible(NULL)
  }

  reference_genome_seed_rows <- function() {
    data.frame(
      name = c(
        "Caenorhabditis elegans",
        "Danio rerio - Zebrafish",
        "Drosophila melanogaster",
        "Drosophila pseudoobscura",
        "Escherichia coli",
        "Gallus gallus",
        "Homo sapiens",
        "Mus musculus",
        "Saccharomyces cerevisiae - yeast"
      ),
      genome_size_bp = c(
        100300000,
        1400000000,
        143700000,
        163300000,
        4600000,
        1100000000,
        3100000000,
        2700000000,
        12100000
      ),
      stringsAsFactors = FALSE
    )
  }

  legacy_reference_genome_alias_rows <- function() {
    data.frame(
      legacy_name = c(
        "Hsp.GRCh38",
        "Mmu.GrCm38",
        "Cel.WBcel235",
        "Sce.R64-1-1",
        "Dme.BDGP6.28",
        "Dps.3.0.49",
        "Dre.GRCz11",
        "Eco.HUSEC2011CHR1"
      ),
      canonical_name = c(
        "Homo sapiens",
        "Mus musculus",
        "Caenorhabditis elegans",
        "Saccharomyces cerevisiae - yeast",
        "Drosophila melanogaster",
        "Drosophila pseudoobscura",
        "Danio rerio - Zebrafish",
        "Escherichia coli"
      ),
      genome_size_bp = c(
        3100000000,
        2700000000,
        100300000,
        12100000,
        143700000,
        163300000,
        1400000000,
        4600000
      ),
      stringsAsFactors = FALSE
    )
  }

  reference_genomes_have_size_column <- function(con) {
    tryCatch(
      {
        "genome_size_bp" %in%
          dbGetQuery(con, "PRAGMA table_info(reference_genomes)")$name
      },
      error = function(e) FALSE
    )
  }

  ensure_reference_genome_seed_rows <- function(con) {
    genome_seeds <- reference_genome_seed_rows()

    for (i in seq_len(nrow(genome_seeds))) {
      dbExecute(
        con,
        "
        INSERT OR IGNORE INTO reference_genomes (name, genome_size_bp)
        VALUES (?, ?)
      ",
        params = list(
          genome_seeds$name[[i]],
          genome_seeds$genome_size_bp[[i]]
        )
      )
    }

    invisible(NULL)
  }

  migrate_legacy_reference_genome_names <- function(con) {
    alias_rows <- legacy_reference_genome_alias_rows()

    for (i in seq_len(nrow(alias_rows))) {
      legacy_name <- alias_rows$legacy_name[[i]]
      canonical_name <- alias_rows$canonical_name[[i]]
      canonical_size_bp <- alias_rows$genome_size_bp[[i]]

      legacy_row <- dbGetQuery(
        con,
        "
          SELECT id, name, genome_size_bp
          FROM reference_genomes
          WHERE lower(trim(name)) = lower(trim(?))
          ORDER BY id
          LIMIT 1
        ",
        params = list(legacy_name)
      )

      if (nrow(legacy_row) == 0) {
        next
      }

      canonical_row <- dbGetQuery(
        con,
        "
          SELECT id, name, genome_size_bp
          FROM reference_genomes
          WHERE lower(trim(name)) = lower(trim(?))
          ORDER BY id
          LIMIT 1
        ",
        params = list(canonical_name)
      )

      dbExecute(
        con,
        "
          UPDATE projects
          SET reference_genome = ?
          WHERE lower(trim(reference_genome)) = lower(trim(?))
        ",
        params = list(canonical_name, legacy_name)
      )

      if (nrow(canonical_row) == 0) {
        dbExecute(
          con,
          "
            UPDATE reference_genomes
            SET name = ?, genome_size_bp = COALESCE(genome_size_bp, ?)
            WHERE id = ?
          ",
          params = list(
            canonical_name,
            canonical_size_bp,
            legacy_row$id[[1]]
          )
        )
      } else {
        dbExecute(
          con,
          "
            UPDATE reference_genomes
            SET genome_size_bp = COALESCE(genome_size_bp, ?)
            WHERE id = ?
          ",
          params = list(
            canonical_size_bp,
            canonical_row$id[[1]]
          )
        )

        dbExecute(
          con,
          "DELETE FROM reference_genomes WHERE id = ?",
          params = list(legacy_row$id[[1]])
        )
      }

    }

    invisible(NULL)
  }

  seed_reference_genome_sizes <- function(con) {
    genome_seeds <- reference_genome_seed_rows()

    for (i in seq_len(nrow(genome_seeds))) {
      dbExecute(
        con,
        "
        UPDATE reference_genomes
        SET genome_size_bp = ?
        WHERE name = ?
          AND (genome_size_bp IS NULL OR genome_size_bp <= 0)
      ",
        params = list(
          genome_seeds$genome_size_bp[[i]],
          genome_seeds$name[[i]]
        )
      )
    }

    invisible(NULL)
  }

  ensure_reference_genome_size_column <- function(con) {
    if (!reference_genomes_have_size_column(con)) {
      dbExecute(
        con,
        "ALTER TABLE reference_genomes ADD COLUMN genome_size_bp INTEGER"
      )
    }

    ensure_reference_genome_seed_rows(con)
    migrate_legacy_reference_genome_names(con)
    seed_reference_genome_sizes(con)
    invisible(NULL)
  }

  project_creation_template_default_body <- function() {
    paste(
      c(
        "Dear NGS Core Facility,",
        "",
        "The Group of {name} {surname} has submitted a new sequencing project under the cost center {cost_center}.",
        "",
        "Project Details:",
        "- Project Name: {project_name}",
        "- Responsible User: {responsible_user}",
        "- Number of Samples: {num_samples}",
        "- Sample Service Type: {service_type}",
        "- Total Project Costs will be provided soon after project assessment by the NGS core facility.",
        "",
        "{cost_warning}",
        "",
        "Best regards,",
        "Sequencing Facility Team"
      ),
      collapse = "\n"
    )
  }

  project_creation_template_legacy_bodies <- function() {
    intro_lines <- c(
      "Dear {surname} {name},",
      "",
      "A new sequencing project has been created under your cost center {cost_center}.",
      "",
      "Project Details:",
      "- Project Name: {project_name}",
      "- Responsible User: {responsible_user}",
      "- Number of Samples: {num_samples}"
    )
    closing_lines <- c(
      "",
      "{cost_warning}",
      "",
      "Best regards,",
      "Sequencing Facility Team"
    )

    unique(c(
      paste(
        c(
          intro_lines,
          "- Service Type: {service_type}",
          "- Total Estimated Cost: €{total_cost}",
          closing_lines
        ),
        collapse = "\n"
      ),
      paste(
        c(
          intro_lines,
          "- Sample Service Type: {service_type}",
          "- Total Estimated Cost: €{total_cost}",
          closing_lines
        ),
        collapse = "\n"
      ),
      paste(
        c(
          intro_lines,
          "- Service Type: {service_type}",
          "- Total Project Costs will be provided soon after project assessment by the NGS core facility.",
          closing_lines
        ),
        collapse = "\n"
      ),
      paste(
        c(
          intro_lines,
          "- Sample Service Type: {service_type}",
          "- Total Project Costs will be provided soon after project assessment by the NGS core facility.",
          closing_lines
        ),
        collapse = "\n"
      )
    ))
  }

  ensure_project_creation_email_template_body <- function(con) {
    legacy_bodies <- project_creation_template_legacy_bodies()
    placeholders <- paste(rep("?", length(legacy_bodies)), collapse = ", ")

    dbExecute(
      con,
      paste0(
        "
        UPDATE email_templates
        SET body_template = ?
        WHERE template_name = 'project_creation'
          AND body_template IN (",
        placeholders,
        ")
      "
      ),
      params = c(
        list(project_creation_template_default_body()),
        as.list(legacy_bodies)
      )
    )

    invisible(NULL)
  }

  normalize_genome_size_bp <- function(value) {
    numeric_value <- suppressWarnings(as.numeric(value))
    if (
      length(numeric_value) == 0 || is.na(numeric_value) || numeric_value <= 0
    ) {
      return(NA_real_)
    }

    round(numeric_value)
  }

  genome_size_unit_multiplier <- function(unit) {
    switch(
      to_scalar_text(unit, "bp"),
      "Gb" = 1e9,
      "Mb" = 1e6,
      "bp" = 1,
      1
    )
  }

  convert_genome_size_to_bp <- function(value, unit) {
    numeric_value <- suppressWarnings(as.numeric(value))
    if (
      length(numeric_value) == 0 || is.na(numeric_value) || numeric_value <= 0
    ) {
      return(NA_real_)
    }

    normalize_genome_size_bp(numeric_value * genome_size_unit_multiplier(unit))
  }

  parse_optional_genome_size_input <- function(value, unit) {
    numeric_value <- suppressWarnings(as.numeric(value))
    if (length(numeric_value) == 0 || is.na(numeric_value)) {
      return(list(valid = TRUE, value = NA_real_, error = NULL))
    }

    if (numeric_value <= 0) {
      return(list(
        valid = FALSE,
        value = NA_real_,
        error = "Genome size must be greater than 0 when provided."
      ))
    }

    list(
      valid = TRUE,
      value = convert_genome_size_to_bp(numeric_value, unit),
      error = NULL
    )
  }

  convert_bp_to_genome_size_unit <- function(value, unit) {
    numeric_value <- suppressWarnings(as.numeric(value))
    if (
      length(numeric_value) == 0 || is.na(numeric_value) || numeric_value <= 0
    ) {
      return(NA_real_)
    }

    numeric_value / genome_size_unit_multiplier(unit)
  }

  preferred_genome_size_unit <- function(value) {
    numeric_value <- suppressWarnings(as.numeric(value))
    if (
      length(numeric_value) == 0 || is.na(numeric_value) || numeric_value <= 0
    ) {
      return("Mb")
    }

    if (numeric_value >= 1e9) {
      return("Gb")
    }
    if (numeric_value >= 1e6) {
      return("Mb")
    }
    "bp"
  }

  format_integer_value <- function(value) {
    numeric_value <- suppressWarnings(as.numeric(value))
    if (length(numeric_value) == 0 || is.na(numeric_value)) {
      return("")
    }

    prettyNum(
      format(round(numeric_value), scientific = FALSE, trim = TRUE),
      big.mark = ",",
      preserve.width = "none"
    )
  }

  read_count_input_multiplier <- function() {
    1e6
  }

  convert_millions_to_read_count <- function(value) {
    numeric_value <- suppressWarnings(as.numeric(value))
    if (
      length(numeric_value) == 0 || is.na(numeric_value) || numeric_value <= 0
    ) {
      return(NA_real_)
    }

    numeric_value * read_count_input_multiplier()
  }

  format_read_count_in_millions <- function(value, digits = 2) {
    numeric_value <- suppressWarnings(as.numeric(value))
    if (
      length(numeric_value) == 0 || is.na(numeric_value) || numeric_value < 0
    ) {
      return("")
    }

    paste0(
      format_trimmed_decimal(
        numeric_value / read_count_input_multiplier(),
        digits = digits
      ),
      " million"
    )
  }

  format_trimmed_decimal <- function(value, digits = 2) {
    numeric_value <- suppressWarnings(as.numeric(value))
    if (length(numeric_value) == 0 || is.na(numeric_value)) {
      return("")
    }

    formatted <- formatC(numeric_value, format = "f", digits = digits)
    sub("\\.?0+$", "", formatted)
  }

  format_genome_size_short <- function(value) {
    numeric_value <- suppressWarnings(as.numeric(value))
    if (
      length(numeric_value) == 0 || is.na(numeric_value) || numeric_value <= 0
    ) {
      return("Not set")
    }

    if (numeric_value >= 1e9) {
      return(paste0(
        format_trimmed_decimal(numeric_value / 1e9, digits = 2),
        " Gb"
      ))
    }

    if (numeric_value >= 1e6) {
      return(paste0(
        format_trimmed_decimal(numeric_value / 1e6, digits = 2),
        " Mb"
      ))
    }

    paste0(format_integer_value(numeric_value), " bp")
  }

  format_genome_size_with_bp <- function(value) {
    numeric_value <- suppressWarnings(as.numeric(value))
    if (
      length(numeric_value) == 0 || is.na(numeric_value) || numeric_value <= 0
    ) {
      return("Custom / not set")
    }

    paste0(
      format_genome_size_short(numeric_value),
      " (",
      format_integer_value(numeric_value),
      " bp)"
    )
  }

  reference_genome_choices <- function() {
    genomes <- admin_data$reference_genomes
    if (is.null(genomes) || nrow(genomes) == 0 || !"name" %in% names(genomes)) {
      return(c("No reference genomes available" = ""))
    }

    setNames(genomes$name, genomes$name)
  }

  reference_genome_choices_with_selected <- function(selected = NULL) {
    choices <- reference_genome_choices()
    selected_name <- to_scalar_text(selected, "")

    if (nzchar(selected_name) && !(selected_name %in% unname(choices))) {
      choices <- c(setNames(selected_name, selected_name), choices)
    }

    choices
  }

  id_choices_with_selected <- function(
    ids,
    labels,
    selected,
    missing_label,
    selected_label = NULL
  ) {
    choices <- setNames(as.character(ids), as.character(labels))
    selected_id <- to_scalar_text(selected, "")
    if (nzchar(selected_id) && !(selected_id %in% unname(choices))) {
      stored_label <- trimws(to_scalar_text(selected_label, ""))
      display_label <- if (
        nzchar(stored_label) && !grepl("^\\[Missing ", stored_label)
      ) {
        paste0(stored_label, " (archived)")
      } else {
        paste0("[Missing ", missing_label, " ID ", selected_id, "]")
      }
      choices <- c(
        setNames(
          selected_id,
          display_label
        ),
        choices
      )
    }
    choices
  }

  text_choices_with_selected <- function(values, selected) {
    values <- unique(as.character(values))
    values <- values[!is.na(values) & nzchar(trimws(values))]
    choices <- setNames(values, values)
    selected_value <- to_scalar_text(selected, "")
    if (nzchar(selected_value) && !(selected_value %in% unname(choices))) {
      choices <- c(
        setNames(
          selected_value,
          paste0(selected_value, " (archived or stored value)")
        ),
        choices
      )
    }
    choices
  }

  reference_genome_name_exists <- function(name, exclude_name = NULL) {
    genomes <- admin_data$reference_genomes
    if (is.null(genomes) || nrow(genomes) == 0 || !"name" %in% names(genomes)) {
      return(FALSE)
    }

    normalized_names <- normalize_key(genomes$name)
    target_name <- normalize_key(name)
    excluded_name <- normalize_key(exclude_name)

    matching_rows <- which(normalized_names == target_name)
    if (length(matching_rows) == 0) {
      return(FALSE)
    }

    if (!nzchar(excluded_name)) {
      return(TRUE)
    }

    any(normalized_names[matching_rows] != excluded_name)
  }

  find_reference_genome_row <- function(name) {
    genomes <- admin_data$reference_genomes
    if (is.null(genomes) || nrow(genomes) == 0 || !"name" %in% names(genomes)) {
      return(NULL)
    }

    matches <- which(normalize_key(genomes$name) == normalize_key(name))
    if (length(matches) == 0) {
      return(NULL)
    }

    genomes[matches[[1]], , drop = FALSE]
  }

  get_coverage_read_metrics <- function(input) {
    read_mode <- to_scalar_text(input$coverage_read_mode, "paired_same")

    if (identical(read_mode, "single")) {
      read_length <- suppressWarnings(as.numeric(
        input$coverage_single_read_length
      ))
      total_bases <- read_length

      return(list(
        read_mode = read_mode,
        read1_length = read_length,
        read2_length = NA_real_,
        total_bases = total_bases,
        count_label = "Reads / Clusters",
        bases_label = "Bases per read",
        input_description = "Single-end calculations use one read length per sequenced cluster."
      ))
    }

    if (identical(read_mode, "paired_custom")) {
      read1_length <- suppressWarnings(as.numeric(input$coverage_read1_length))
      read2_length <- suppressWarnings(as.numeric(input$coverage_read2_length))
      total_bases <- suppressWarnings(read1_length + read2_length)

      return(list(
        read_mode = read_mode,
        read1_length = read1_length,
        read2_length = read2_length,
        total_bases = total_bases,
        count_label = "Read Pairs / Clusters",
        bases_label = "Bases per read pair",
        input_description = "Custom paired-end calculations use Read 1 length + Read 2 length."
      ))
    }

    paired_read_length <- suppressWarnings(as.numeric(
      input$coverage_paired_read_length
    ))
    total_bases <- suppressWarnings(2 * paired_read_length)

    list(
      read_mode = "paired_same",
      read1_length = paired_read_length,
      read2_length = paired_read_length,
      total_bases = total_bases,
      count_label = "Read Pairs / Clusters",
      bases_label = "Bases per read pair",
      input_description = "Paired-end calculations use the same read length for both ends: 2 x read length."
    )
  }

  normalize_key <- function(x) {
    if (is.null(x) || length(x) == 0) {
      return(character(0))
    }
    values <- as.character(x)
    values[is.na(values)] <- ""
    tolower(trimws(values))
  }

  to_scalar_text <- function(x, default = "") {
    if (is.null(x) || length(x) == 0) {
      return(default)
    }
    values <- as.character(x)
    if (length(values) == 0) {
      return(default)
    }
    value <- values[[1]]
    if (is.na(value)) {
      return(default)
    }
    trimws(value)
  }

  format_responsible_label <- function(full_name, username) {
    username_clean <- to_scalar_text(username, "")
    if (!nzchar(username_clean)) {
      return("")
    }

    full_name_clean <- to_scalar_text(full_name, "")
    if (
      !nzchar(full_name_clean) ||
        normalize_key(full_name_clean) == normalize_key(username_clean)
    ) {
      return(username_clean)
    }

    paste0(full_name_clean, " (", username_clean, ")")
  }

  extract_username_from_label <- function(value) {
    label <- to_scalar_text(value, "")
    if (!nzchar(label)) {
      return(NULL)
    }

    match <- regexec("\\(([^()]+)\\)\\s*$", label, perl = TRUE)
    parsed <- regmatches(label, match)[[1]]
    if (length(parsed) < 2) {
      return(NULL)
    }

    username <- trimws(parsed[2])
    if (!nzchar(username)) {
      return(NULL)
    }
    username
  }

  get_responsible_users <- function(con) {
    ensure_users_full_name_column(con)
    users <- dbGetQuery(
      con,
      "SELECT username, full_name FROM users WHERE is_active = 1 ORDER BY username"
    )
    if (nrow(users) == 0) {
      return(data.frame(
        username = character(0),
        full_name = character(0),
        stringsAsFactors = FALSE
      ))
    }

    users$username <- trimws(as.character(users$username))
    users$full_name <- trimws(as.character(users$full_name))
    users$full_name[is.na(users$full_name)] <- ""
    users <- users[
      !is.na(users$username) & users$username != "",
      ,
      drop = FALSE
    ]
    if (nrow(users) == 0) {
      return(data.frame(
        username = character(0),
        full_name = character(0),
        stringsAsFactors = FALSE
      ))
    }

    users <- users[
      order(tolower(users$username), users$username),
      ,
      drop = FALSE
    ]
    users <- users[!duplicated(tolower(users$username)), , drop = FALSE]
    users
  }

  resolve_responsible_username <- function(value, users_df) {
    raw_value <- to_scalar_text(value, "")
    if (
      !nzchar(raw_value) ||
        nrow(users_df) == 0 ||
        !all(c("username", "full_name") %in% names(users_df))
    ) {
      return(NA_character_)
    }

    username_norm <- normalize_key(users_df$username)
    target_norm <- normalize_key(raw_value)

    idx_username <- which(username_norm == target_norm)
    if (length(idx_username) > 0) {
      return(users_df$username[idx_username[1]])
    }

    parsed_username <- extract_username_from_label(raw_value)
    if (!is.null(parsed_username)) {
      idx_parsed <- which(username_norm == normalize_key(parsed_username))
      if (length(idx_parsed) > 0) return(users_df$username[idx_parsed[1]])
    }

    full_name_norm <- normalize_key(users_df$full_name)
    idx_full_name <- which(
      full_name_norm == target_norm & users_df$full_name != ""
    )
    if (length(idx_full_name) == 1) {
      return(users_df$username[idx_full_name[1]])
    }

    NA_character_
  }

  resolve_responsible_for_storage <- function(value, con, fallback = "") {
    raw_value <- to_scalar_text(value, "")
    fallback_value <- to_scalar_text(fallback, "")
    if (!nzchar(raw_value)) {
      return(fallback_value)
    }

    users <- get_responsible_users(con)
    resolved <- resolve_responsible_username(raw_value, users)
    if (!is.na(resolved) && nzchar(resolved)) {
      return(resolved)
    }
    raw_value
  }

  is_responsible_for_user <- function(
    stored_value,
    username,
    full_name = NULL
  ) {
    stored <- to_scalar_text(stored_value, "")
    if (!nzchar(stored)) {
      return(FALSE)
    }

    username_clean <- to_scalar_text(username, "")
    full_name_clean <- to_scalar_text(full_name, "")

    if (
      nzchar(username_clean) &&
        normalize_key(stored) == normalize_key(username_clean)
    ) {
      return(TRUE)
    }
    if (
      nzchar(full_name_clean) &&
        normalize_key(stored) == normalize_key(full_name_clean)
    ) {
      return(TRUE)
    }

    label_value <- format_responsible_label(full_name_clean, username_clean)
    if (
      nzchar(label_value) && normalize_key(stored) == normalize_key(label_value)
    ) {
      return(TRUE)
    }

    parsed_username <- extract_username_from_label(stored)
    if (
      !is.null(parsed_username) &&
        nzchar(username_clean) &&
        normalize_key(parsed_username) == normalize_key(username_clean)
    ) {
      return(TRUE)
    }

    FALSE
  }

  # Database connection
  get_db_connection <- function() {
    con <- dbConnect(RSQLite::SQLite(), "sequencing_projects.db")
    tryCatch(
      {
        ensure_projects_additional_cost_column(con)
        ensure_ngs_cost_schema(con)
        ensure_archive_schema(con)
        ensure_sample_sheet_schema(con)
        ensure_project_status_history_schema(con)
        ensure_users_full_name_column(con)
        ensure_reference_genome_size_column(con)
        ensure_reference_integrity_guards(con)
        ensure_cost_snapshot_schema(con)
        backfill_released_cost_snapshots(con)
        ensure_project_creation_email_template_body(con)
      },
      error = function(e) {
        cat("DB MIGRATION ERROR:", e$message, "\n", file = stderr())
        flush.console()
      }
    )
    con
  }

  format_responsible_display <- function(value, con = NULL) {
    close_con <- FALSE
    if (is.null(con)) {
      con <- get_db_connection()
      close_con <- TRUE
    }
    on.exit(if (close_con) dbDisconnect(con), add = TRUE)

    raw_value <- to_scalar_text(value, "")
    if (!nzchar(raw_value)) {
      return("")
    }

    users <- get_responsible_users(con)
    resolved <- resolve_responsible_username(raw_value, users)
    if (!is.na(resolved) && nzchar(resolved)) {
      idx <- which(normalize_key(users$username) == normalize_key(resolved))
      if (length(idx) > 0) {
        row <- users[idx[1], , drop = FALSE]
        return(format_responsible_label(row$full_name[[1]], row$username[[1]]))
      }
    }

    raw_value
  }

  normalize_legacy_responsible_users <- function(con) {
    users <- get_responsible_users(con)
    result <- list(
      updated_rows = 0L,
      normalized_values = 0L,
      unresolved_values = character(0)
    )
    if (nrow(users) == 0) {
      return(result)
    }

    values <- dbGetQuery(
      con,
      "
      SELECT DISTINCT TRIM(responsible_user) AS responsible_user
      FROM projects
      WHERE responsible_user IS NOT NULL AND TRIM(responsible_user) <> ''
      "
    )
    if (nrow(values) == 0) {
      return(result)
    }

    unresolved <- character(0)
    normalized_values <- 0L
    updated_rows <- 0L

    for (value_raw in values$responsible_user) {
      value <- trimws(as.character(value_raw %||% ""))
      if (!nzchar(value)) {
        next
      }

      resolved <- resolve_responsible_username(value, users)
      if (is.na(resolved) || !nzchar(resolved)) {
        unresolved <- c(unresolved, value)
        next
      }

      if (identical(value, resolved)) {
        next
      }

      affected <- dbExecute(
        con,
        "
        UPDATE projects
        SET responsible_user = ?, updated_at = CURRENT_TIMESTAMP
        WHERE responsible_user = ? OR TRIM(responsible_user) = ?
        ",
        params = list(resolved, value, value)
      )
      if (!is.null(affected) && affected > 0) {
        updated_rows <- updated_rows + as.integer(affected)
        normalized_values <- normalized_values + 1L
      }
    }

    unresolved <- sort(unique(unresolved))
    cat(
      "RESPONSIBLE USER MIGRATION: normalized_values=",
      normalized_values,
      " updated_rows=",
      updated_rows,
      " unresolved_values=",
      length(unresolved),
      "\n",
      sep = ""
    )
    if (length(unresolved) > 0) {
      cat(
        "RESPONSIBLE USER MIGRATION unresolved entries:",
        paste(unresolved, collapse = " | "),
        "\n"
      )
    }

    result$updated_rows <- updated_rows
    result$normalized_values <- normalized_values
    result$unresolved_values <- unresolved
    result
  }

  refresh_announcements <- function() {
    announcement_refresh(announcement_refresh() + 1)
  }

  get_announcement_panels <- function(con = NULL, active_only = FALSE) {
    close_con <- FALSE
    if (is.null(con)) {
      con <- get_db_connection()
      close_con <- TRUE
    }
    on.exit(if (close_con) dbDisconnect(con), add = TRUE)

    ensure_announcement_tables(con)
    seed_announcement_defaults(con)

    query <- "
      SELECT id, panel_key, title, subtitle, display_order, is_active
      FROM announcement_panels
    "
    if (isTRUE(active_only)) {
      query <- paste(query, "WHERE is_active = 1")
    }
    query <- paste(query, "ORDER BY display_order, id")
    dbGetQuery(con, query)
  }

  get_announcement_items_for_panel <- function(
    panel_key,
    con = NULL,
    active_only = FALSE
  ) {
    close_con <- FALSE
    if (is.null(con)) {
      con <- get_db_connection()
      close_con <- TRUE
    }
    on.exit(if (close_con) dbDisconnect(con), add = TRUE)

    ensure_announcement_tables(con)
    seed_announcement_defaults(con)

    panel <- dbGetQuery(
      con,
      "SELECT id FROM announcement_panels WHERE panel_key = ?",
      params = list(panel_key)
    )
    if (nrow(panel) == 0) {
      return(data.frame())
    }

    query <- "
      SELECT id, panel_id, display_order, markdown_text, background_style, is_active
      FROM announcement_items
      WHERE panel_id = ?
    "
    if (isTRUE(active_only)) {
      query <- paste(query, "AND is_active = 1")
    }
    query <- paste(query, "ORDER BY display_order, id")
    dbGetQuery(con, query, params = list(panel$id[1]))
  }

  normalize_announcement_item_order <- function(con, panel_id) {
    rows <- dbGetQuery(
      con,
      "SELECT id FROM announcement_items WHERE panel_id = ? ORDER BY display_order, id",
      params = list(panel_id)
    )
    if (nrow(rows) == 0) {
      return(invisible(NULL))
    }

    for (idx in seq_len(nrow(rows))) {
      dbExecute(
        con,
        "UPDATE announcement_items SET display_order = ?, updated_at = CURRENT_TIMESTAMP WHERE id = ?",
        params = list(as.integer(idx), rows$id[idx])
      )
    }
    invisible(NULL)
  }

  validate_announcement_markdown <- function(markdown_text) {
    markdown_text <- as.character(markdown_text %||% "")
    if (trimws(markdown_text) == "") {
      return("Content cannot be empty.")
    }
    if (nchar(markdown_text) > max_announcement_chars) {
      return(paste0(
        "Content is too long (max ",
        max_announcement_chars,
        " characters)."
      ))
    }
    color_markup_remainder <- gsub(
      "\\[color=#[0-9A-Fa-f]{6}\\][^\\r\\n]*?\\[/color\\]",
      "",
      markdown_text,
      perl = TRUE
    )
    if (
      grepl("[color=", color_markup_remainder, fixed = TRUE) ||
        grepl("[/color]", color_markup_remainder, fixed = TRUE)
    ) {
      return(paste0(
        "Invalid foreground color syntax. Use ",
        "[color=#RRGGBB]text[/color] on a single line."
      ))
    }
    NULL
  }

  selected_announcement_item <- function() {
    selected_row <- input$announcement_items_table_admin_rows_selected
    items <- announcement_items_current()
    if (length(selected_row) == 0 || nrow(items) == 0) {
      return(NULL)
    }
    idx <- selected_row[1]
    if (idx < 1 || idx > nrow(items)) {
      return(NULL)
    }
    items[idx, , drop = FALSE]
  }

  tryCatch(
    {
      con_init <- get_db_connection()
      on.exit(dbDisconnect(con_init), add = TRUE)
      ensure_announcement_tables(con_init)
      seed_announcement_defaults(con_init)
    },
    error = function(e) {
      cat("ANNOUNCEMENT INIT ERROR:", e$message, "\n", file = stderr())
      flush.console()
    }
  )

  get_responsible_user_choices <- function(selected_legacy = NULL) {
    con <- get_db_connection()
    on.exit(dbDisconnect(con), add = TRUE)

    users <- get_responsible_users(con)
    if (nrow(users) > 0) {
      users$display_label <- mapply(
        format_responsible_label,
        users$full_name,
        users$username,
        USE.NAMES = FALSE
      )
      users <- users[
        order(
          tolower(users$display_label),
          tolower(users$username),
          users$username
        ),
        ,
        drop = FALSE
      ]
      users <- users[!duplicated(tolower(users$username)), , drop = FALSE]
      choices <- setNames(users$username, users$display_label)
    } else {
      choices <- character(0)
    }

    legacy_value <- to_scalar_text(selected_legacy, "")
    if (nzchar(legacy_value)) {
      resolved <- resolve_responsible_username(legacy_value, users)
      if (is.na(resolved) || !nzchar(resolved)) {
        if (!(legacy_value %in% unname(choices))) {
          choices <- c(
            choices,
            setNames(legacy_value, paste0("Legacy entry: ", legacy_value))
          )
        }
      }
    }

    choices
  }

  # Load budget holders from database
  load_budget_holders <- function() {
    con <- get_db_connection()
    on.exit(dbDisconnect(con))
    holders <- dbGetQuery(
      con,
      "SELECT id, name, surname, cost_center, email FROM budget_holders WHERE is_active = 1 ORDER BY name, surname"
    )
    return(holders)
  }

  # Load sample service types from database
  load_service_types <- function() {
    con <- get_db_connection()
    on.exit(dbDisconnect(con))
    service_types <- dbGetQuery(
      con,
      "SELECT id, service_type, kit, costs_per_sample FROM service_types WHERE is_active = 1 ORDER BY service_type"
    )
    return(service_types)
  }

  # Load sequencing depths from database
  load_sequencing_depths <- function() {
    con <- get_db_connection()
    on.exit(dbDisconnect(con))
    depths <- dbGetQuery(
      con,
      "SELECT id, depth_description, cost_upto_150_cycles, cost_upto_300_cycles FROM sequencing_depths WHERE is_active = 1 ORDER BY depth_description"
    )
    return(depths)
  }

  # Load sequencing cycles from database
  load_sequencing_cycles <- function() {
    con <- get_db_connection()
    on.exit(dbDisconnect(con))
    cycles <- dbGetQuery(
      con,
      "SELECT id, cycles_description, pricing_mode FROM sequencing_cycles WHERE is_active = 1 ORDER BY cycles_description"
    )
    return(cycles)
  }

  load_machine_cycles_options <- function() {
    con <- get_db_connection()
    on.exit(dbDisconnect(con))
    dbGetQuery(
      con,
      "SELECT id, label FROM machine_cycles_options WHERE is_active = 1 ORDER BY lower(label), label"
    )
  }

  # Load reference genomes from database
  load_reference_genomes <- function() {
    con <- get_db_connection()
    on.exit(dbDisconnect(con))

    genomes <- dbGetQuery(
      con,
      "SELECT id, name, genome_size_bp FROM reference_genomes WHERE is_active = 1 ORDER BY lower(name), name"
    )

    if (nrow(genomes) == 0) {
      return(data.frame(
        id = integer(0),
        name = character(0),
        genome_size_bp = numeric(0),
        stringsAsFactors = FALSE
      ))
    }

    genomes$name <- trimws(as.character(genomes$name))
    genomes$genome_size_bp <- suppressWarnings(as.numeric(
      genomes$genome_size_bp
    ))
    genomes
  }

  # Load types from database
  load_types <- function() {
    con <- get_db_connection()
    on.exit(dbDisconnect(con))
    types <- dbGetQuery(
      con,
      "SELECT id, name FROM types WHERE is_active = 1 ORDER BY name"
    )
    return(types)
  }

  # Load sequencing platforms from database
  load_sequencing_platforms <- function() {
    con <- get_db_connection()
    on.exit(dbDisconnect(con))
    platforms <- dbGetQuery(
      con,
      "SELECT id, name FROM sequencing_platforms WHERE is_active = 1 ORDER BY name"
    )
    return(platforms)
  }

  # Load admin data
  load_admin_data <- function() {
    con <- get_db_connection()
    on.exit(dbDisconnect(con))

    # Load users
    if (users_has_full_name(con)) {
      admin_data$users <- dbGetQuery(
        con,
        "SELECT id, username, full_name, email, phone, research_group, is_admin FROM users WHERE is_active = 1"
      )
    } else {
      admin_data$users <- dbGetQuery(
        con,
        "SELECT id, username, email, phone, research_group, is_admin FROM users WHERE is_active = 1"
      )
    }

    # Load all reference data from database
    admin_data$budget_holders <- load_budget_holders()
    admin_data$reference_genomes <- load_reference_genomes()
    admin_data$types <- load_types()
    admin_data$service_types <- load_service_types()
    admin_data$sequencing_depths <- load_sequencing_depths()
    admin_data$sequencing_cycles <- load_sequencing_cycles()
    admin_data$machine_cycles_options <- load_machine_cycles_options()
    admin_data$sequencing_platforms <- load_sequencing_platforms()
  }

  format_euro_amount <- function(value) {
    paste0("€", format_cost_amount(value))
  }

  pricing_mode_label <- function(pricing_mode) {
    switch(
      as.character(pricing_mode %||% "additional"),
      upto_150 = "Up to 150 cycles",
      upto_300 = "Up to 300 cycles",
      additional = "Manual / Additional cost",
      "Manual / Additional cost"
    )
  }

  calculate_cost_breakdown <- function(
    num_samples,
    service_type_id,
    sequencing_depth_id,
    sequencing_cycles_id,
    additional_cost = 0
  ) {
    sample_count <- suppressWarnings(as.numeric(num_samples))
    if (length(sample_count) == 0 || is.na(sample_count) || sample_count < 0) {
      sample_count <- 0
    }

    service_id <- suppressWarnings(as.numeric(service_type_id))
    depth_id <- suppressWarnings(as.numeric(sequencing_depth_id))
    cycles_id <- suppressWarnings(as.numeric(sequencing_cycles_id))
    service_id <- if (length(service_id) == 0) NA_real_ else service_id[[1]]
    depth_id <- if (length(depth_id) == 0) NA_real_ else depth_id[[1]]
    cycles_id <- if (length(cycles_id) == 0) NA_real_ else cycles_id[[1]]

    service_type <- admin_data$service_types[
      !is.na(service_id) & admin_data$service_types$id == service_id,
      ,
      drop = FALSE
    ]
    sequencing_depth <- admin_data$sequencing_depths[
      !is.na(depth_id) & admin_data$sequencing_depths$id == depth_id,
      ,
      drop = FALSE
    ]
    sequencing_cycles <- admin_data$sequencing_cycles[
      !is.na(cycles_id) & admin_data$sequencing_cycles$id == cycles_id,
      ,
      drop = FALSE
    ]

    # Archived lookup rows remain valid for existing projects. They are hidden
    # from new-project menus, but their stored prices must still be available
    # until the project reaches Data released and receives an immutable snapshot.
    if (
      (nrow(service_type) == 0 && !is.na(service_id)) ||
        (nrow(sequencing_depth) == 0 && !is.na(depth_id)) ||
        (nrow(sequencing_cycles) == 0 && !is.na(cycles_id))
    ) {
      con_lookup <- get_db_connection()
      on.exit(dbDisconnect(con_lookup), add = TRUE)
      if (nrow(service_type) == 0 && !is.na(service_id)) {
        service_type <- dbGetQuery(
          con_lookup,
          "SELECT id, service_type, kit, costs_per_sample FROM service_types WHERE id = ?",
          params = list(service_id)
        )
      }
      if (nrow(sequencing_depth) == 0 && !is.na(depth_id)) {
        sequencing_depth <- dbGetQuery(
          con_lookup,
          "SELECT id, depth_description, cost_upto_150_cycles, cost_upto_300_cycles FROM sequencing_depths WHERE id = ?",
          params = list(depth_id)
        )
      }
      if (nrow(sequencing_cycles) == 0 && !is.na(cycles_id)) {
        sequencing_cycles <- dbGetQuery(
          con_lookup,
          "SELECT id, cycles_description, pricing_mode FROM sequencing_cycles WHERE id = ?",
          params = list(cycles_id)
        )
      }
    }

    warnings <- character(0)
    service_label <- "Sample service"
    service_unit_cost <- 0
    if (nrow(service_type) > 0) {
      service_label <- trimws(as.character(service_type$service_type[[1]]))
      service_unit_cost <- suppressWarnings(as.numeric(
        service_type$costs_per_sample[[1]]
      ))
      if (is.na(service_unit_cost) || service_unit_cost < 0) {
        service_unit_cost <- 0
      }
    } else if (!is.na(service_id)) {
      warnings <- c(warnings, "The selected sample service no longer exists; its automatic cost is €0.00.")
    }
    preparation_cost <- sample_count * service_unit_cost

    depth_label <- "Data amount not selected"
    if (nrow(sequencing_depth) > 0) {
      depth_label <- trimws(as.character(
        sequencing_depth$depth_description[[1]]
      ))
    } else if (!is.na(depth_id)) {
      warnings <- c(warnings, "The selected data amount no longer exists; its automatic sequencing cost is €0.00.")
    }

    cycles_label <- "Read length not selected"
    pricing_mode <- "additional"
    if (nrow(sequencing_cycles) > 0) {
      cycles_label <- trimws(as.character(
        sequencing_cycles$cycles_description[[1]]
      ))
      pricing_mode <- as.character(
        sequencing_cycles$pricing_mode[[1]] %||% "additional"
      )
    } else if (!is.na(cycles_id)) {
      warnings <- c(warnings, "The selected read length no longer exists; its automatic sequencing cost is €0.00.")
    }

    sequencing_cost <- 0
    if (nrow(sequencing_depth) > 0 && nrow(sequencing_cycles) > 0) {
      if (identical(depth_label, "other")) {
        pricing_mode <- "additional"
        warnings <- c(warnings, "The 'other' data amount is charged through Additional cost.")
      } else if (identical(pricing_mode, "upto_150")) {
        sequencing_cost <- suppressWarnings(as.numeric(
          sequencing_depth$cost_upto_150_cycles[[1]]
        ))
      } else if (identical(pricing_mode, "upto_300")) {
        sequencing_cost <- suppressWarnings(as.numeric(
          sequencing_depth$cost_upto_300_cycles[[1]]
        ))
      } else {
        warnings <- c(
          warnings,
          paste0("", cycles_label, " is charged through Additional cost.")
        )
      }
    }
    if (length(sequencing_cost) == 0 || is.na(sequencing_cost) || sequencing_cost < 0) {
      sequencing_cost <- 0
    }

    additional <- suppressWarnings(as.numeric(additional_cost))
    if (length(additional) == 0 || is.na(additional) || additional < 0) {
      additional <- 0
    }
    base_cost <- preparation_cost + sequencing_cost

    list(
      num_samples = sample_count,
      service_label = service_label,
      service_unit_cost = service_unit_cost,
      preparation_cost = preparation_cost,
      depth_label = depth_label,
      cycles_label = cycles_label,
      pricing_mode = pricing_mode,
      pricing_mode_label = pricing_mode_label(pricing_mode),
      sequencing_cost = sequencing_cost,
      base_cost = base_cost,
      additional_cost = additional,
      total_cost = base_cost + additional,
      warnings = unique(warnings)
    )
  }

  cost_breakdown_ui <- function(breakdown) {
    sequencing_detail <- if (identical(
      breakdown$pricing_mode,
      "additional"
    )) {
      paste0(
        breakdown$cycles_label,
        " — charged through Additional cost"
      )
    } else {
      paste0(
        breakdown$cycles_label,
        " (",
        breakdown$pricing_mode_label,
        ") = ",
        format_euro_amount(breakdown$sequencing_cost)
      )
    }

    div(
      class = "cost-breakdown",
      h4("Cost breakdown"),
      tags$table(
        class = "table table-condensed",
        tags$tbody(
          tags$tr(
            tags$th("Number of samples"),
            tags$td(format(breakdown$num_samples, trim = TRUE))
          ),
          tags$tr(
            tags$th(breakdown$service_label),
            tags$td(paste0(
              format(breakdown$num_samples, trim = TRUE),
              " × ",
              format_euro_amount(breakdown$service_unit_cost),
              " = ",
              format_euro_amount(breakdown$preparation_cost)
            ))
          ),
          tags$tr(
            tags$th(breakdown$depth_label),
            tags$td(sequencing_detail)
          ),
          tags$tr(
            class = "cost-breakdown-subtotal",
            tags$th("Base cost"),
            tags$td(format_euro_amount(breakdown$base_cost))
          ),
          tags$tr(
            tags$th("Additional cost"),
            tags$td(format_euro_amount(breakdown$additional_cost))
          ),
          tags$tr(
            class = "cost-breakdown-total",
            tags$th("Total cost"),
            tags$td(format_euro_amount(breakdown$total_cost))
          )
        )
      ),
      div(
        class = "form-group",
        tags$label("Total cost"),
        tags$input(
          class = "form-control",
          type = "text",
          value = format_euro_amount(breakdown$total_cost),
          readonly = "readonly"
        )
      ),
      lapply(
        breakdown$warnings,
        function(message) p(class = "cost-warning", message)
      )
    )
  }

  load_project_cost_snapshot <- function(con, project_row_id) {
    dbGetQuery(
      con,
      "SELECT * FROM project_cost_snapshots WHERE project_row_id = ? LIMIT 1",
      params = list(project_row_id)
    )
  }

  cost_snapshot_ui <- function(snapshot) {
    if (is.null(snapshot) || nrow(snapshot) == 0) return(NULL)

    numeric_or_zero <- function(value) {
      value <- suppressWarnings(as.numeric(value[[1]]))
      if (length(value) == 0 || is.na(value)) 0 else value
    }
    text_or <- function(value, fallback) {
      if (length(value) == 0 || is.na(value[[1]]) || !nzchar(value[[1]])) {
        fallback
      } else {
        as.character(value[[1]])
      }
    }
    pricing_mode <- text_or(snapshot$pricing_mode, "additional")
    breakdown <- list(
      num_samples = numeric_or_zero(snapshot$num_samples),
      service_label = text_or(snapshot$service_type_label, "Sample service"),
      service_unit_cost = numeric_or_zero(snapshot$service_unit_cost),
      preparation_cost = numeric_or_zero(snapshot$service_subtotal),
      depth_label = text_or(snapshot$depth_label, "Data amount unavailable"),
      cycles_label = text_or(snapshot$cycles_label, "Read length unavailable"),
      pricing_mode = pricing_mode,
      pricing_mode_label = pricing_mode_label(pricing_mode),
      sequencing_cost = numeric_or_zero(snapshot$sequencing_cost),
      base_cost = numeric_or_zero(snapshot$base_cost),
      additional_cost = numeric_or_zero(snapshot$additional_cost),
      total_cost = numeric_or_zero(snapshot$locked_total),
      warnings = character(0)
    )

    status_class <- if (identical(snapshot$review_status[[1]], "needs_review")) {
      "alert alert-danger"
    } else {
      "alert alert-success"
    }
    status_text <- if (identical(snapshot$review_status[[1]], "needs_review")) {
      "Cost locked — administrator review required"
    } else if (identical(snapshot$review_status[[1]], "reviewed")) {
      "Cost locked — reviewed"
    } else {
      "Cost locked"
    }

    tagList(
      div(
        class = status_class,
        tags$strong(status_text),
        tags$br(),
        paste0("Locked total: ", format_euro_amount(snapshot$locked_total[[1]])),
        if (!is.na(snapshot$locked_at[[1]])) {
          tagList(tags$br(), paste0("Locked: ", snapshot$locked_at[[1]]))
        },
        if (
          !is.na(snapshot$review_reason[[1]]) &&
            nzchar(snapshot$review_reason[[1]])
        ) {
          tagList(tags$br(), snapshot$review_reason[[1]])
        },
        if (
          !is.na(snapshot$review_note[[1]]) &&
            nzchar(snapshot$review_note[[1]])
        ) {
          tagList(tags$br(), paste0("Review note: ", snapshot$review_note[[1]]))
        }
      ),
      cost_breakdown_ui(breakdown)
    )
  }

  # Calculate base sequencing cost (without admin-entered additional costs)
  calculate_base_cost <- function(
    num_samples,
    service_type_id,
    sequencing_depth_id,
    sequencing_cycles_id
  ) {
    calculate_cost_breakdown(
      num_samples,
      service_type_id,
      sequencing_depth_id,
      sequencing_cycles_id,
      additional_cost = 0
    )$base_cost
  }

  # Calculate total cost (base + optional additional costs)
  calculate_total_cost <- function(
    num_samples,
    service_type_id,
    sequencing_depth_id,
    sequencing_cycles_id,
    additional_cost = 0
  ) {
    calculate_cost_breakdown(
      num_samples,
      service_type_id,
      sequencing_depth_id,
      sequencing_cycles_id,
      additional_cost
    )$total_cost
  }

  # Send email notification
  send_project_creation_email <- function(
    project_data,
    budget_holder,
    user_email,
    attachment_path = NULL
  ) {
    tryCatch(
      {
        # Create ONE connection for the entire function
        con <- get_db_connection()
        on.exit(dbDisconnect(con))

        cat("DEBUG: Starting email function\n")
        cat("DEBUG: From: ngs@biochem.mpg.de\n")

        # Get email template (using the same connection)
        template <- dbGetQuery(
          con,
          "SELECT subject, body_template FROM email_templates WHERE template_name = 'project_creation' AND is_active = 1"
        )

        if (nrow(template) == 0) {
          cat("DEBUG: Template not found\n")
          return(list(success = FALSE, error = "Email template not found"))
        }

        cat("DEBUG: Template found, preparing content\n")

        # Fixed notification address for the facility
        facility_email <- "ngs@biochem.mpg.de"

        # NOTE: Admin notifications are currently disabled to avoid emailing all admins
        # for every new project. If you want to re-enable, uncomment the lines below
        # and include `admin_emails` in the `to =` list.
        # admin_emails <- dbGetQuery(con, "SELECT email FROM users WHERE is_admin = 1")$email

        cat("DEBUG: To:", facility_email, "\n")

        # Prepare cost warning
        sequencing_depth <- admin_data$sequencing_depths[
          admin_data$sequencing_depths$id == project_data$sequencing_depth_id,
        ]
        cost_warning <- ""
        if (sequencing_depth$depth_description == "other") {
          cost_warning <- "NOTE: The costs shown are preliminary. Please contact us to discuss your specific sequencing needs as the 'other' option was selected for sequencing depth."
        }

        # Replace placeholders in template
        responsible_user_display <- format_responsible_display(
          project_data$responsible_user,
          con = con
        )
        if (!nzchar(responsible_user_display)) {
          responsible_user_display <- trimws(as.character(
            project_data$responsible_user %||% ""
          ))
        }

        email_body <- template$body_template
        email_body <- gsub("\\{name\\}", budget_holder$name, email_body)
        email_body <- gsub("\\{surname\\}", budget_holder$surname, email_body)
        email_body <- gsub(
          "\\{cost_center\\}",
          budget_holder$cost_center,
          email_body
        )
        email_body <- gsub(
          "\\{project_name\\}",
          project_data$project_name,
          email_body
        )
        email_body <- gsub(
          "\\{responsible_user\\}",
          responsible_user_display,
          email_body
        )
        email_body <- gsub(
          "\\{num_samples\\}",
          project_data$num_samples,
          email_body
        )
        email_body <- gsub(
          "\\{service_type\\}",
          admin_data$service_types$service_type[
            admin_data$service_types$id == project_data$service_type_id
          ],
          email_body
        )
        email_body <- gsub(
          "(?m)^-\\s*Service\\s*Type:",
          "- Sample Service Type:",
          email_body,
          perl = TRUE
        )
        email_body <- gsub(
          "\\{total_cost\\}",
          "Total Project Costs will be provided soon after project assessment by the NGS core facility.",
          email_body
        )
        email_body <- gsub(
          "(?m)^-\\s*Total\\s*Estimated\\s*Cost:.*$",
          "- Total Project Costs will be provided soon after project assessment by the NGS core facility.",
          email_body,
          perl = TRUE
        )
        email_body <- gsub("\\{cost_warning\\}", cost_warning, email_body)

        # Append project description if provided
        project_description <- trimws(project_data$description %||% "")
        if (nzchar(project_description)) {
          email_body <- paste(
            email_body,
            "",
            "Project Description:",
            project_description,
            sep = "\n"
          )
        }

        cat("DEBUG: Attempting to send email...\n")

        # Build subject with project ID prefix (e.g., "P2 - Subject")
        subject_base <- template$subject
        subject <- subject_base
        if (
          !is.null(project_data$project_code) &&
            !is.na(project_data$project_code) &&
            nzchar(project_data$project_code)
        ) {
          subject <- paste(project_data$project_code, subject_base, sep = " - ")
        }

        # Send email. The stored copy is preferred; when both storage targets
        # failed, the Shiny upload remains available for this request.
        mail_args <- list(
          from = "ngs@biochem.mpg.de",
          # NOTE: Admin notifications are currently disabled; to re-enable,
          # include `admin_emails` below and uncomment the query above.
          to = c(facility_email),
          encoding = "utf-8",
          subject = subject,
          body = email_body,
          smtp = list(
            host.name = "msx.biochem.mpg.de",
            port = 25,
            ssl = FALSE,
            tls = FALSE,
            authenticate = FALSE
          ),
          send = TRUE
        )
        attachment_path <- ngs_scalar_text(attachment_path)
        if (nzchar(attachment_path) && file.exists(attachment_path)) {
          mail_args$attach.files <- attachment_path
        }
        do.call(send_app_mail, mail_args)

        cat("DEBUG: Email sent successfully\n")
        return(list(success = TRUE, message = "Email sent successfully"))
      },
      error = function(e) {
        cat("DEBUG: Error occurred:", e$message, "\n")
        return(list(success = FALSE, error = e$message))
      }
    )
  }

  send_sample_sheet_storage_alert <- function(project_code, username, storage) {
    recipient <- Sys.getenv(
      "NGS_POOL_ALERT_EMAIL",
      "omicsdesk@biochem.mpg.de"
    )
    status_text <- if (identical(storage$status, "fallback")) {
      "The NGS pool was unavailable. The sample sheet was stored in the local fallback."
    } else {
      "Neither the NGS pool nor the local fallback could store the sample sheet."
    }
    body <- paste(
      status_text,
      paste("Project:", project_code),
      paste("Authenticated submitter:", username),
      paste("Configured pool:", Sys.getenv(
        "NGS_UPLOAD_ROOT",
        "/fs/pool/pool-ngs-public"
      )),
      paste("Configured fallback:", Sys.getenv(
        "NGS_LOCAL_UPLOAD_FALLBACK",
        "/srv/ngs-app-data/uploads_pending_pool"
      )),
      paste("Storage status:", storage$status),
      paste("Storage errors:", ngs_sample_sheet_storage_error(storage)),
      if (identical(storage$status, "fallback")) {
        paste("Stored file:", storage$path)
      } else {
        "The temporary upload was attached to the NGS project-creation email."
      },
      sep = "\n"
    )

    tryCatch(
      {
        send_app_mail(
          from = "ngs@biochem.mpg.de",
          to = recipient,
          encoding = "utf-8",
          subject = paste(project_code, "sample sheet storage warning", sep = " - "),
          body = body,
          smtp = list(
            host.name = "msx.biochem.mpg.de",
            port = 25,
            ssl = FALSE,
            tls = FALSE,
            authenticate = FALSE
          ),
          send = TRUE
        )
        list(success = TRUE, message = "Storage warning sent")
      },
      error = function(e) {
        cat(
          "SAMPLE SHEET STORAGE ALERT ERROR:",
          conditionMessage(e),
          "\n",
          file = stderr()
        )
        list(success = FALSE, error = conditionMessage(e))
      }
    )
  }

  send_sample_sheet_upload_alert <- function(diagnostic_id, payload) {
    recipient <- Sys.getenv(
      "NGS_UPLOAD_DIAGNOSTIC_EMAIL",
      Sys.getenv("NGS_POOL_ALERT_EMAIL", "omicsdesk@biochem.mpg.de")
    )
    body <- paste(
      "A sample-sheet upload failed before workbook validation.",
      paste("Diagnostic ID:", diagnostic_id),
      paste("Authenticated user:", ngs_scalar_text(user$username)),
      paste("Browser message:", ngs_scalar_text(payload$raw_message)),
      paste("File name:", ngs_scalar_text(payload$file_name)),
      paste("File size (bytes):", ngs_scalar_text(payload$file_size)),
      paste("MIME type:", ngs_scalar_text(payload$mime_type)),
      paste("Application limit (bytes):", ngs_scalar_text(payload$max_bytes)),
      paste("Browser online:", ngs_scalar_text(payload$online)),
      paste("Client path:", ngs_scalar_text(payload$client_url)),
      paste("Occurred at:", ngs_scalar_text(payload$occurred_at)),
      paste("Replayed after reconnect:", ngs_scalar_text(payload$replayed)),
      paste("User agent:", ngs_scalar_text(payload$user_agent)),
      "No workbook content or attachment is included in this alert.",
      sep = "\n"
    )
    tryCatch(
      {
        send_app_mail(
          from = "ngs@biochem.mpg.de",
          to = recipient,
          encoding = "utf-8",
          subject = paste0(
            "Sample-sheet upload transport failure (diagnostic ",
            diagnostic_id,
            ")"
          ),
          body = body,
          smtp = list(
            host.name = "msx.biochem.mpg.de",
            port = 25,
            ssl = FALSE,
            tls = FALSE,
            authenticate = FALSE
          ),
          send = TRUE
        )
        list(success = TRUE, message = "Upload diagnostic alert sent")
      },
      error = function(e) {
        cat(
          "SAMPLE SHEET UPLOAD ALERT ERROR:",
          conditionMessage(e),
          "\n",
          file = stderr()
        )
        list(success = FALSE, error = conditionMessage(e))
      }
    )
  }

  send_sample_sheet_validation_runtime_alert <- function(
    diagnostic_id,
    upload_metadata,
    expected_rows,
    error_message
  ) {
    recipient <- Sys.getenv(
      "NGS_UPLOAD_DIAGNOSTIC_EMAIL",
      Sys.getenv("NGS_POOL_ALERT_EMAIL", "omicsdesk@biochem.mpg.de")
    )
    body <- paste(
      "Sample-sheet validation stopped because of an unexpected server-side error.",
      paste("Diagnostic ID:", diagnostic_id),
      paste("Authenticated user:", ngs_scalar_text(user$username)),
      paste("File name:", ngs_scalar_text(upload_metadata$file_name)),
      paste("File size (bytes):", ngs_scalar_text(upload_metadata$file_size)),
      paste("MIME type:", ngs_scalar_text(upload_metadata$mime_type)),
      paste("Expected sample rows:", ngs_scalar_text(expected_rows)),
      paste("Server error:", ngs_scalar_text(error_message)),
      "No workbook content or attachment is included in this alert.",
      sep = "\n"
    )
    tryCatch(
      {
        send_app_mail(
          from = "ngs@biochem.mpg.de",
          to = recipient,
          encoding = "utf-8",
          subject = paste0(
            "Sample-sheet validation runtime failure (diagnostic ",
            diagnostic_id,
            ")"
          ),
          body = body,
          smtp = list(
            host.name = "msx.biochem.mpg.de",
            port = 25,
            ssl = FALSE,
            tls = FALSE,
            authenticate = FALSE
          ),
          send = TRUE
        )
        list(success = TRUE, message = "Validation runtime alert sent")
      },
      error = function(e) {
        cat(
          "SAMPLE SHEET VALIDATION RUNTIME ALERT ERROR:",
          conditionMessage(e),
          "\n",
          file = stderr()
        )
        list(success = FALSE, error = conditionMessage(e))
      }
    )
  }

  # Send admin-triggered cost-estimation email notification
  send_project_cost_notification_email <- function(
    project_data,
    budget_holder,
    responsible_email
  ) {
    tryCatch(
      {
        con <- get_db_connection()
        on.exit(dbDisconnect(con), add = TRUE)

        facility_email <- "ngs@biochem.mpg.de"

        project_code <- trimws(project_data$project_code %||% "")
        if (
          !nzchar(project_code) &&
            !is.null(project_data$project_id) &&
            !is.na(project_data$project_id)
        ) {
          project_code <- paste0("P", as.character(project_data$project_id))
        }
        if (!nzchar(project_code)) {
          project_code <- "Project"
        }

        safe_total_cost <- suppressWarnings(as.numeric(project_data$total_cost))
        if (length(safe_total_cost) == 0 || is.na(safe_total_cost)) {
          safe_total_cost <- 0
        }

        budget_name <- trimws(paste(
          budget_holder$name[[1]] %||% "",
          budget_holder$surname[[1]] %||% ""
        ))
        if (!nzchar(budget_name)) {
          budget_name <- "Budget holder"
        }
        budget_center <- trimws(as.character(
          budget_holder$cost_center[[1]] %||% "N.A."
        ))

        service_type <- trimws(as.character(project_data$service_type %||% ""))
        if (!nzchar(service_type)) {
          service_type <- "N.A."
        }
        sequencing_platform <- trimws(as.character(
          project_data$sequencing_platform %||% ""
        ))
        if (!nzchar(sequencing_platform)) {
          sequencing_platform <- "N.A."
        }

        recipients <- unique(c(
          trimws(as.character(budget_holder$email[[1]] %||% "")),
          trimws(as.character(responsible_email %||% "")),
          facility_email
        ))
        recipients <- recipients[!is.na(recipients) & recipients != ""]
        if (length(recipients) == 0) {
          return(list(
            success = FALSE,
            error = "No valid recipients found for notification email."
          ))
        }

        project_description <- trimws(as.character(
          project_data$description %||% ""
        ))
        description_html <- ""
        if (nzchar(project_description)) {
          description_html <- paste0(
            "<p><strong>Project Description:</strong><br>",
            htmltools::htmlEscape(project_description),
            "</p>"
          )
        }

        cost_line <- paste0(
          "<strong><u>Total Estimated Cost: ",
          sprintf("%.2f", safe_total_cost),
          "€</u></strong>"
        )
        responsible_user_display <- format_responsible_display(
          project_data$responsible_user,
          con = con
        )
        if (!nzchar(responsible_user_display)) {
          responsible_user_display <- trimws(as.character(
            project_data$responsible_user %||% ""
          ))
        }

        email_body <- paste0(
          "<html><body style='font-family: Arial, sans-serif;'>",
          "<p>Dear ",
          htmltools::htmlEscape(budget_name),
          ",</p>",
          "<p>A new sequencing project has been created under your cost center ",
          htmltools::htmlEscape(budget_center),
          ".</p>",
          "<p><strong>Project Details:</strong><br>",
          "- Project Name: ",
          htmltools::htmlEscape(as.character(
            project_data$project_name %||% ""
          )),
          "<br>",
          "- Responsible User: ",
          htmltools::htmlEscape(responsible_user_display),
          "<br>",
          "- Number of Samples: ",
          htmltools::htmlEscape(as.character(project_data$num_samples %||% "")),
          "<br>",
          "<span style='color:#c00000;'>- Sample Service Type: ",
          htmltools::htmlEscape(service_type),
          "</span><br>",
          "<span style='color:#c00000;'>- Sequencing Platform: ",
          htmltools::htmlEscape(sequencing_platform),
          "</span><br>",
          "- ",
          cost_line,
          "</p>",
          description_html,
          "<p>Best regards,<br>Sequencing Facility Team</p>",
          "</body></html>"
        )

        send_app_mail(
          from = "ngs@biochem.mpg.de",
          to = recipients,
          encoding = "utf-8",
          subject = paste0(
            project_code,
            " - New Sequencing Project Created - cost estimation"
          ),
          body = email_body,
          html = TRUE,
          smtp = list(
            host.name = "msx.biochem.mpg.de",
            port = 25,
            ssl = FALSE,
            tls = FALSE,
            authenticate = FALSE
          ),
          send = TRUE
        )

        list(success = TRUE, recipients = recipients)
      },
      error = function(e) {
        cat("NOTIFICATION EMAIL ERROR:", e$message, "\n", file = stderr())
        list(success = FALSE, error = e$message)
      }
    )
  }

  # Send notification when a project status changes to "Data released"
  send_data_released_email <- function(project_data) {
    tryCatch(
      {
        con <- get_db_connection()
        on.exit(dbDisconnect(con))

        responsible_user <- trimws(project_data$responsible_user %||% "")
        users <- get_responsible_users(con)
        resolved_username <- resolve_responsible_username(
          responsible_user,
          users
        )
        user_row <- data.frame()

        if (!is.na(resolved_username) && nzchar(resolved_username)) {
          user_row <- dbGetQuery(
            con,
            "
          SELECT username, full_name, email
          FROM users
          WHERE lower(username) = lower(?)
          LIMIT 1
          ",
            params = list(resolved_username)
          )
        }

        if (nrow(user_row) == 0 && nzchar(responsible_user)) {
          full_name_matches <- dbGetQuery(
            con,
            "
          SELECT username, full_name, email
          FROM users
          WHERE lower(trim(full_name)) = lower(trim(?))
          ",
            params = list(responsible_user)
          )
          if (nrow(full_name_matches) == 1) {
            user_row <- full_name_matches[1, , drop = FALSE]
          }
        }

        if (
          nrow(user_row) == 0 &&
            !is.null(project_data$user_id) &&
            !is.na(project_data$user_id)
        ) {
          user_row <- dbGetQuery(
            con,
            "SELECT username, full_name, email FROM users WHERE id = ? LIMIT 1",
            params = list(as.numeric(project_data$user_id))
          )
        }

        full_name <- format_responsible_display(responsible_user, con = con)
        if (!nzchar(full_name)) {
          full_name <- responsible_user
        }
        responsible_email <- ""
        if (nrow(user_row) > 0) {
          resolved_name <- trimws(user_row$full_name[[1]] %||% "")
          if (!nzchar(resolved_name)) {
            resolved_name <- trimws(user_row$username[[1]] %||% "")
          }
          if (nzchar(resolved_name)) {
            full_name <- resolved_name
          }
          responsible_email <- trimws(user_row$email[[1]] %||% "")
        }

        if (!nzchar(full_name)) {
          full_name <- "User"
        }

        project_code <- trimws(project_data$project_code %||% "")
        if (
          !nzchar(project_code) &&
            !is.null(project_data$project_id) &&
            !is.na(project_data$project_id)
        ) {
          project_code <- paste0("P", as.character(project_data$project_id))
        }
        if (!nzchar(project_code)) {
          project_code <- as.character(project_data$project_id %||% "")
        }
        if (!nzchar(project_code)) {
          project_code <- "project"
        }

        recipients <- unique(c(responsible_email, "omicsdesk@biochem.mpg.de"))
        recipients <- recipients[!is.na(recipients) & recipients != ""]
        if (length(recipients) == 0) {
          return(list(
            success = FALSE,
            error = "No valid recipients found for status notification"
          ))
        }

        subject <- paste0(project_code, " - Final sequencing results available")
        email_body <- paste0(
          "Dear ",
          full_name,
          ",\n\n",
          "Please note that your final sequencing results (project ",
          project_code,
          ") are now available.\n\n",
          "You can access the NGS data in your personal pool folder:\n\n",
          "(Windows) \\\\samba-pool-ngs-public\\pool-ngs-public\\\n",
          "(Mac) smb://samba-pool-ngs-public/pool-ngs-public/\n\n",
          "or, via datashare - ask us for a link.\n\n",
          "Best regards,\n",
          "The NGS sequencing facility"
        )

        send_app_mail(
          from = "ngs@biochem.mpg.de",
          to = recipients,
          encoding = "utf-8",
          subject = subject,
          body = email_body,
          smtp = list(
            host.name = "msx.biochem.mpg.de",
            port = 25,
            ssl = FALSE,
            tls = FALSE,
            authenticate = FALSE
          ),
          send = TRUE
        )

        return(list(success = TRUE, recipients = recipients))
      },
      error = function(e) {
        cat("DATA RELEASE EMAIL ERROR:", e$message, "\n", file = stderr())
        return(list(success = FALSE, error = e$message))
      }
    )
  }

  # User registration modal
  observeEvent(input$show_register_btn, {
    # Load budget holders for group dropdown
    con <- get_db_connection()
    budget_holders <- dbGetQuery(
      con,
      "SELECT DISTINCT name, surname FROM budget_holders ORDER BY name, surname"
    )
    dbDisconnect(con)

    group_choices <- paste(budget_holders$name, budget_holders$surname)

    showModal(modalDialog(
      title = "User Registration",
      size = "m",
      footer = tagList(
        modalButton("Cancel"),
        actionButton("register_btn", "Register", class = "btn-primary")
      ),

      textInput(
        "reg_username",
        "Username *",
        placeholder = "Choose a username"
      ),
      textInput("reg_full_name", "Full Name", placeholder = "First Last"),
      textInput(
        "reg_email",
        "Email *",
        placeholder = "your.email@institute.org"
      ),
      passwordInput(
        "reg_password",
        "Password *",
        placeholder = "Choose a password"
      ),
      passwordInput(
        "reg_confirm_password",
        "Confirm Password *",
        placeholder = "Confirm your password"
      ),
      textInput("reg_phone", "Phone Number", placeholder = "+49 89 8578****"),
      selectInput(
        "reg_group",
        "Research Group *",
        # This makes choosing a research group compulsory!
        choices = c("Select your research group" = "", group_choices), # c("", group_choices),
        selected = ""
      ),
      tags$small("* Required fields")
    ))
  })

  # Registration logic
  observeEvent(input$register_btn, {
    req(
      input$reg_username,
      input$reg_email,
      input$reg_password,
      input$reg_confirm_password
    )

    if (input$reg_password != input$reg_confirm_password) {
      showNotification("Passwords do not match", type = "error")
      return()
    }

    if (nchar(input$reg_password) < 6) {
      showNotification("Password must be at least 6 characters", type = "error")
      return()
    }

    if (is.null(input$reg_group) || input$reg_group == "") {
      showNotification("Please select a research group", type = "error")
      return()
    }

    con <- get_db_connection()
    on.exit(dbDisconnect(con))

    # Check if username exists
    existing_user <- dbGetQuery(
      con,
      "SELECT id FROM users WHERE username = ?",
      params = list(input$reg_username)
    )

    if (nrow(existing_user) > 0) {
      showNotification("Username already exists", type = "error")
      return()
    }

    # Insert new user
    full_name_input <- trimws(input$reg_full_name %||% "")
    if (full_name_input == "") {
      full_name_input <- input$reg_username
    }

    if (users_has_full_name(con)) {
      dbExecute(
        con,
        "
      INSERT INTO users (username, full_name, password, email, phone, research_group, is_admin)
      VALUES (?, ?, ?, ?, ?, ?, 0)
      ",
        params = list(
          input$reg_username,
          full_name_input,
          digest(input$reg_password),
          input$reg_email,
          input$reg_phone,
          input$reg_group
        )
      )
    } else {
      dbExecute(
        con,
        "
      INSERT INTO users (username, password, email, phone, research_group, is_admin)
      VALUES (?, ?, ?, ?, ?, 0)
      ",
        params = list(
          input$reg_username,
          digest(input$reg_password),
          input$reg_email,
          input$reg_phone,
          input$reg_group
        )
      )
    }

    removeModal()
    showNotification(
      "Registration successful! You can now login.",
      type = "message"
    )
  })

  ##################################################################
  # LDAP AUTO-LOGIN + PROFILE COMPLETION
  ##################################################################

  observe({
    if (get_auth_mode() == "ldap") {
      header_user <- get_proxy_authenticated_user(session)
      if (user$logged_in) {
        shinyjs::hide("login_screen", anim = FALSE)
      } else if (
        !is.null(header_user) && header_user != "" && !ldap_login_blocked()
      ) {
        shinyjs::hide("login_screen", anim = FALSE)
      } else if (!is.null(dev_auth_user()) && dev_auth_user() != "") {
        shinyjs::hide("login_screen", anim = FALSE)
      } else {
        shinyjs::show("login_screen", anim = FALSE)
      }
    }
  })

  observe({
    if (get_auth_mode() != "ldap") {
      return()
    }
    if (ldap_login_blocked()) {
      return()
    }
    if (user$logged_in || pending_profile$active) {
      return()
    }

    username <- get_auth_username(session)
    if (is.null(username) || username == "") {
      if (!ldap_warned()) {
        showNotification(
          "LDAP mode enabled but no authenticated user found. For local dev, set DEV_REMOTE_USER.",
          type = "warning",
          duration = 10
        )
        ldap_warned(TRUE)
      }
      if (Sys.getenv("LDAP_DEBUG", "") == "1") {
        req <- session$request
        header_keys <- names(req)
        header_keys <- header_keys[grepl("^HTTP_|REMOTE_USER$", header_keys)]
        cat("LDAP DEBUG: headers when auth user missing\n", file = stderr())
        if (length(header_keys) == 0) {
          cat("  (no HTTP_* or REMOTE_USER headers found)\n", file = stderr())
        } else {
          for (k in header_keys) {
            val <- req[[k]]
            cat(
              "  ",
              k,
              "=",
              ifelse(is.null(val) || val == "", "<empty>", val),
              "\n",
              file = stderr()
            )
          }
        }
        cat(
          "LDAP DEBUG: resolved auth candidates when missing",
          "X_REMOTE_USER=",
          get_req_header(req, "x-remote-user") %||% "<missing>",
          "REMOTE_USER=",
          scalar_text(req$REMOTE_USER) %||% "<missing>",
          "X_FORWARDED_USER=",
          get_req_header(req, "x-forwarded-user") %||% "<missing>",
          "AUTHORIZATION=",
          ifelse(
            is.null(get_req_header(req, "authorization")),
            "<missing>",
            "<present>"
          ),
          "CLIENT_URL_SEARCH=",
          client_url_search() %||% "<missing>",
          "SESSION_URL_SEARCH=",
          scalar_text(session$clientData$url_search) %||% "<missing>",
          "REQ_QUERY_STRING=",
          scalar_text(req$QUERY_STRING) %||% "<missing>",
          "\n",
          file = stderr()
        )
        flush.console()
      }
      return()
    }

    tryCatch(
      {
        handle_ldap_login(username)
      },
      error = function(e) {
        cat("LDAP LOGIN ERROR:", e$message, "\n", file = stderr())
        showNotification(
          "Authentication failed due to a server-side error. Please try again or contact admin.",
          type = "error",
          duration = 10
        )
      }
    )
  })

  output$dev_tools_ui <- renderUI({
    if (!dev_mode) {
      return(NULL)
    }

    tagList(
      div(
        style = "margin-top: 1rem; padding: 0.75rem; border: 1px dashed #adb5bd; border-radius: 6px;",
        h4("Dev Tools"),
        radioButtons(
          "dev_auth_mode",
          "Auth Mode",
          choices = c("LDAP" = "ldap", "Local" = "local"),
          selected = get_auth_mode(),
          inline = TRUE
        )
      )
    )
  })

  observeEvent(input$dev_auth_mode, {
    req(input$dev_auth_mode)
    mode <- tolower(input$dev_auth_mode)
    if (!mode %in% c("ldap", "local")) {
      mode <- "local"
    }

    auth_mode_val(mode)
    Sys.setenv(AUTH_MODE = mode)

    user$logged_in <- FALSE
    user$username <- NULL
    user$full_name <- NULL
    user$user_id <- NULL
    user$is_admin <- FALSE

    if (mode == "local") {
      ldap_login_blocked(FALSE)
      dev_auth_user("")
      Sys.unsetenv("DEV_REMOTE_USER")
      show("login_screen")
      hide("main_app")
      updateTextInput(session, "login_username", value = "")
      updateTextInput(session, "login_password", value = "")
      hide("login_error")
    } else {
      show("login_screen")
      hide("main_app")
    }
  })

  output$dev_login_ui <- renderUI({
    if (!dev_mode) {
      return(NULL)
    }
    if (get_auth_mode() != "ldap") {
      return(NULL)
    }
    header_user <- get_proxy_authenticated_user(session)
    if (!is.null(header_user) && header_user != "") {
      return(NULL)
    }
    if (user$logged_in) {
      return(NULL)
    }

    tagList(
      div(
        style = "margin-top: 1rem; padding: 0.75rem; border: 1px solid #dee2e6; border-radius: 6px;",
        h4("Dev LDAP Simulation"),
        p(
          "Local login is disabled in LDAP mode. Enter a username to simulate LDAP."
        ),
        textInput(
          "dev_login_username",
          "Dev Username",
          value = dev_auth_user()
        ),
        actionButton(
          "dev_login_btn",
          "Login as Dev User",
          class = "btn-primary"
        )
      )
    )
  })

  output$dev_mode_badge <- renderUI({
    if (!dev_mode) {
      return(NULL)
    }
    mode_label <- toupper(get_auth_mode())
    badge_class <- if (get_auth_mode() == "ldap") {
      "dev-mode-badge dev-mode-ldap"
    } else {
      "dev-mode-badge dev-mode-local"
    }
    tags$span(paste("DEV ·", mode_label), class = badge_class)
  })

  output$budget_holder_notice <- renderUI({
    budget_holder_notice_ui(input$budget_id)
  })

  output$budget_holder_other_fields <- renderUI({
    if (input$budget_id != "other") {
      return(NULL)
    }
    tagList(
      budget_holder_other_fields_ui(),
      budget_holder_other_notice_ui(input$other_bh_cost_center)
    )
  })

  output$edit_budget_holder_notice <- renderUI({
    budget_holder_notice_ui(input$edit_budget_id)
  })

  output$edit_budget_holder_other_fields <- renderUI({
    if (input$edit_budget_id != "other") {
      return(NULL)
    }
    tagList(
      budget_holder_other_fields_ui(prefix = "edit_"),
      budget_holder_other_notice_ui(input$edit_other_bh_cost_center)
    )
  })

  observeEvent(input$dev_login_btn, {
    if (!dev_mode) {
      return()
    }
    req(input$dev_login_username)
    dev_auth_user(input$dev_login_username)
    Sys.setenv(DEV_REMOTE_USER = input$dev_login_username)
    handle_ldap_login(input$dev_login_username)
  })

  observeEvent(input$ldap_profile_save_btn, {
    req(pending_profile$active)

    if (is.null(input$ldap_profile_email) || input$ldap_profile_email == "") {
      showNotification("Email is required.", type = "error")
      return()
    }

    username <- pending_profile$username
    attrs <- pending_profile$attrs

    email <- input$ldap_profile_email
    phone <- input$ldap_profile_phone %||% attrs$phone %||% ""
    group <- input$ldap_profile_group %||% attrs$ou %||% ""

    if (is.null(group) || group == "") {
      showNotification("Research group is required.", type = "error")
      return()
    }

    con <- get_db_connection()
    on.exit(dbDisconnect(con))

    if (isTRUE(pending_profile$is_new)) {
      placeholder_pw <- digest::digest(paste0("ldap-", username))
      dbExecute(
        con,
        "
        INSERT INTO users (username, password, email, phone, research_group, is_admin)
        VALUES (?, ?, ?, ?, ?, 0)
      ",
        params = list(username, placeholder_pw, email, phone, group)
      )
    } else {
      dbExecute(
        con,
        "
        UPDATE users SET email = ?, phone = ?, research_group = ?
        WHERE username = ?
      ",
        params = list(email, phone, group, username)
      )
    }

    pending_profile$active <- FALSE
    pending_profile$username <- NULL
    pending_profile$attrs <- list()
    pending_profile$is_new <- FALSE
    removeModal()

    user_data <- dbGetQuery(
      con,
      "SELECT * FROM users WHERE username = ?",
      params = list(username)
    )
    if (nrow(user_data) == 1) {
      complete_login(user_data)
    }
  })

  observeEvent(input$ldap_profile_cancel_btn, {
    pending_profile$active <- FALSE
    pending_profile$username <- NULL
    pending_profile$attrs <- list()
    pending_profile$is_new <- FALSE
    removeModal()
    showNotification(
      "Profile completion canceled. Reload the page to try again.",
      type = "warning"
    )
  })

  observeEvent(input$ldap_relogin_btn, {
    ldap_login_blocked(FALSE)
    removeModal()
  })

  ##################################################################
  # END LDAP AUTO-LOGIN + PROFILE COMPLETION
  ##################################################################

  # Login functionality
  observeEvent(input$login_btn, {
    if (get_auth_mode() == "ldap") {
      showNotification(
        "Local login is disabled in LDAP mode.",
        type = "warning"
      )
      return()
    }

    req(input$login_username, input$login_password)

    con <- get_db_connection()
    on.exit(dbDisconnect(con))

    user_data <- dbGetQuery(
      con,
      "SELECT * FROM users WHERE username = ? AND is_active = 1",
      params = list(input$login_username)
    )

    if (
      nrow(user_data) == 1 && user_data$password == digest(input$login_password)
    ) {
      complete_login(user_data)
    } else {
      show("login_error")
      output$login_error <- renderText("Invalid username or password")
    }
  })

  # Logout functionality
  observeEvent(input$logout_btn, {
    if (get_auth_mode() == "ldap") {
      showModal(modalDialog(
        title = "End Session (LDAP)",
        tagList(
          p("LDAP authentication is managed by the web server."),
          p(
            "To fully log out or switch users, please close this tab/window or use a private window."
          )
        ),
        footer = modalButton("OK"),
        easyClose = TRUE
      ))
      return()
    }

    user$logged_in <- FALSE
    user$username <- NULL
    user$user_id <- NULL
    user$is_admin <- FALSE

    show("login_screen")
    hide("main_app")
    updateTextInput(session, "login_username", value = "")
    updateTextInput(session, "login_password", value = "")
    hide("login_error")
  })

  # Welcome message
  output$welcome_user <- renderText({
    if (user$logged_in) {
      paste("Welcome,", user$username, if (user$is_admin) "(Admin)" else "")
    }
  })

  output$announcement_blocks_ui <- renderUI({
    req(user$logged_in)
    announcement_refresh()

    con <- get_db_connection()
    on.exit(dbDisconnect(con))

    announcement_data <- load_announcement_content(
      con = con,
      active_only = TRUE
    )
    announcement_blocks(announcement_data)
  })

  output$coverage_calc_genome_size_ui <- renderUI({
    req(user$logged_in)

    selected_genome <- to_scalar_text(input$coverage_calc_genome, "")
    genome_row <- find_reference_genome_row(selected_genome)
    stored_size_bp <- if (!is.null(genome_row)) {
      normalize_genome_size_bp(genome_row$genome_size_bp[[1]])
    } else {
      NA_real_
    }

    if (!is.na(stored_size_bp)) {
      div(
        class = "coverage-supporting-text",
        tags$strong("Stored genome size: "),
        span(format_genome_size_with_bp(stored_size_bp))
      )
    } else {
      tagList(
        div(
          class = "coverage-help-text",
          "This genome does not have a stored size yet. Enter a genome size below."
        ),
        div(
          class = "coverage-inline-fields",
          div(
            class = "coverage-inline-field coverage-inline-field-wide",
            numericInput(
              "coverage_custom_genome_size",
              "Genome Size",
              value = NA,
              min = 0,
              step = 0.1
            )
          ),
          div(
            class = "coverage-inline-field coverage-inline-field-narrow",
            selectInput(
              "coverage_custom_genome_unit",
              "Unit",
              choices = c("bp", "Mb", "Gb"),
              selected = "Mb"
            )
          )
        )
      )
    }
  })

  output$coverage_calc_mode_input_ui <- renderUI({
    req(user$logged_in)

    mode <- to_scalar_text(input$coverage_calc_mode, "coverage")
    read_metrics <- get_coverage_read_metrics(input)

    if (identical(mode, "read_pairs")) {
      numericInput(
        "coverage_target_coverage",
        "Desired Coverage",
        value = NA,
        min = 0,
        step = 0.1
      )
    } else {
      numericInput(
        "coverage_read_pairs",
        paste0("Available ", read_metrics$count_label, " (millions)"),
        value = NA,
        min = 0,
        step = 0.1
      )
    }
  })

  output$coverage_calc_read_length_ui <- renderUI({
    req(user$logged_in)

    read_mode <- to_scalar_text(input$coverage_read_mode, "paired_same")

    if (identical(read_mode, "single")) {
      return(
        numericInput(
          "coverage_single_read_length",
          "Read Length",
          value = 150,
          min = 0,
          step = 1
        )
      )
    }

    if (identical(read_mode, "paired_custom")) {
      return(
        div(
          class = "coverage-inline-fields",
          div(
            class = "coverage-inline-field",
            numericInput(
              "coverage_read1_length",
              "Read 1 Length",
              value = 150,
              min = 0,
              step = 1
            )
          ),
          div(
            class = "coverage-inline-field",
            numericInput(
              "coverage_read2_length",
              "Read 2 Length",
              value = 150,
              min = 0,
              step = 1
            )
          )
        )
      )
    }

    numericInput(
      "coverage_paired_read_length",
      "Read Length For Both Reads",
      value = 150,
      min = 0,
      step = 1
    )
  })

  output$coverage_calc_read_mode_help_ui <- renderUI({
    req(user$logged_in)

    read_metrics <- get_coverage_read_metrics(input)

    div(
      class = "coverage-help-text",
      paste(
        read_metrics$input_description,
        "Enter read counts in millions, so 200 means 200,000,000."
      )
    )
  })

  output$coverage_calc_result_ui <- renderUI({
    req(user$logged_in)

    mode <- to_scalar_text(input$coverage_calc_mode, "coverage")
    selected_genome <- to_scalar_text(input$coverage_calc_genome, "")
    genome_row <- find_reference_genome_row(selected_genome)

    stored_size_bp <- if (!is.null(genome_row)) {
      normalize_genome_size_bp(genome_row$genome_size_bp[[1]])
    } else {
      NA_real_
    }

    genome_size_bp <- if (!is.na(stored_size_bp)) {
      stored_size_bp
    } else {
      convert_genome_size_to_bp(
        input$coverage_custom_genome_size,
        input$coverage_custom_genome_unit
      )
    }

    read_metrics <- get_coverage_read_metrics(input)
    read_mode <- read_metrics$read_mode
    read1_length <- read_metrics$read1_length
    read2_length <- read_metrics$read2_length
    total_bases <- read_metrics$total_bases
    count_label <- read_metrics$count_label
    bases_label <- read_metrics$bases_label

    if (!nzchar(selected_genome)) {
      return(div(
        class = "coverage-result-card coverage-result-muted",
        p(
          "Select an organism and enter your sequencing values to calculate the result."
        )
      ))
    }

    invalid_messages <- character()

    if (identical(read_mode, "single")) {
      if (!is.na(read1_length) && read1_length <= 0) {
        invalid_messages <- c(
          invalid_messages,
          "Read length must be greater than 0."
        )
      }
    } else if (identical(read_mode, "paired_same")) {
      if (!is.na(read1_length) && read1_length <= 0) {
        invalid_messages <- c(
          invalid_messages,
          "Paired-end read length must be greater than 0."
        )
      }
    } else {
      if (!is.na(read1_length) && read1_length <= 0) {
        invalid_messages <- c(
          invalid_messages,
          "Read 1 length must be greater than 0."
        )
      }
      if (!is.na(read2_length) && read2_length <= 0) {
        invalid_messages <- c(
          invalid_messages,
          "Read 2 length must be greater than 0."
        )
      }
    }
    if (!is.na(genome_size_bp) && genome_size_bp <= 0) {
      invalid_messages <- c(
        invalid_messages,
        "Genome size must be greater than 0."
      )
    }

    if (identical(mode, "read_pairs")) {
      desired_coverage <- suppressWarnings(as.numeric(
        input$coverage_target_coverage
      ))
      if (!is.na(desired_coverage) && desired_coverage <= 0) {
        invalid_messages <- c(
          invalid_messages,
          "Desired coverage must be greater than 0."
        )
      }
    } else {
      available_read_pairs_millions <- suppressWarnings(as.numeric(
        input$coverage_read_pairs
      ))
      if (
        !is.na(available_read_pairs_millions) &&
          available_read_pairs_millions <= 0
      ) {
        invalid_messages <- c(
          invalid_messages,
          paste0(
            "Available ",
            tolower(count_label),
            " in millions must be greater than 0."
          )
        )
      }
    }

    if (length(invalid_messages) > 0) {
      return(div(
        class = "coverage-result-card coverage-result-warning",
        tags$strong("Please correct the highlighted values."),
        tags$ul(lapply(invalid_messages, tags$li))
      ))
    }

    if (is.na(total_bases) || is.na(genome_size_bp) || total_bases <= 0) {
      return(div(
        class = "coverage-result-card coverage-result-muted",
        p(
          "Enter a genome size and read length information to see the calculation."
        )
      ))
    }

    if (identical(mode, "read_pairs")) {
      desired_coverage <- suppressWarnings(as.numeric(
        input$coverage_target_coverage
      ))
      if (is.na(desired_coverage)) {
        return(div(
          class = "coverage-result-card coverage-result-muted",
          p(paste0(
            "Enter the desired coverage to calculate the required ",
            tolower(count_label),
            "."
          ))
        ))
      }

      required_read_pairs <- ceiling(
        desired_coverage * genome_size_bp / total_bases
      )

      div(
        class = "coverage-result-card",
        div(
          class = "coverage-result-label",
          paste("Required", count_label, "(millions)")
        ),
        div(
          class = "coverage-result-value",
          format_read_count_in_millions(required_read_pairs, digits = 2)
        ),
        div(
          class = "coverage-supporting-text",
          paste0("Selected genome: ", selected_genome)
        ),
        div(
          class = "coverage-supporting-text",
          paste0("Genome size: ", format_genome_size_with_bp(genome_size_bp))
        ),
        div(
          class = "coverage-supporting-text",
          paste0(bases_label, ": ", format_integer_value(total_bases), " bp")
        ),
        div(
          class = "coverage-supporting-text",
          paste0(
            "Desired coverage: ",
            format_trimmed_decimal(desired_coverage, digits = 1),
            "x"
          )
        ),
        div(
          class = "coverage-supporting-text",
          paste0("Exact count: ", format_integer_value(required_read_pairs))
        )
      )
    } else {
      available_read_pairs_millions <- suppressWarnings(as.numeric(
        input$coverage_read_pairs
      ))
      if (is.na(available_read_pairs_millions)) {
        return(div(
          class = "coverage-result-card coverage-result-muted",
          p(paste0(
            "Enter available ",
            tolower(count_label),
            " in millions to calculate the estimated coverage."
          ))
        ))
      }

      available_read_pairs <- convert_millions_to_read_count(
        available_read_pairs_millions
      )
      estimated_coverage <- available_read_pairs * total_bases / genome_size_bp

      div(
        class = "coverage-result-card",
        div(class = "coverage-result-label", "Estimated Coverage"),
        div(
          class = "coverage-result-value",
          paste0(format_trimmed_decimal(estimated_coverage, digits = 1), "x")
        ),
        div(
          class = "coverage-supporting-text",
          paste0("Selected genome: ", selected_genome)
        ),
        div(
          class = "coverage-supporting-text",
          paste0("Genome size: ", format_genome_size_with_bp(genome_size_bp))
        ),
        div(
          class = "coverage-supporting-text",
          paste0(
            "Available ",
            tolower(count_label),
            ": ",
            format_read_count_in_millions(available_read_pairs, digits = 2)
          )
        ),
        div(
          class = "coverage-supporting-text",
          paste0("Exact count: ", format_integer_value(available_read_pairs))
        ),
        div(
          class = "coverage-supporting-text",
          paste0(bases_label, ": ", format_integer_value(total_bases), " bp")
        )
      )
    }
  })

  output$coverage_calculator_ui <- renderUI({
    req(user$logged_in)

    div(
      class = "coverage-calculator-layout",
      div(
        class = "coverage-panel coverage-panel-inputs",
        h3("Coverage Calculator", class = "coverage-panel-title"),
        p(
          class = "coverage-help-text",
          "Choose whether you want to estimate coverage from available sequencing or calculate how many read pairs / clusters you should aim for."
        ),
        radioButtons(
          "coverage_calc_mode",
          "What would you like to calculate?",
          choices = c(
            "Coverage from available read pairs / clusters" = "coverage",
            "Required read pairs / clusters" = "read_pairs"
          ),
          selected = "coverage"
        ),
        selectInput(
          "coverage_calc_genome",
          "Organism / Reference Genome",
          choices = reference_genome_choices()
        ),
        radioButtons(
          "coverage_read_mode",
          "Read Layout",
          choices = c(
            "Paired-end (same length for both reads)" = "paired_same",
            "Single-end" = "single",
            "Paired-end (custom Read 1 / Read 2)" = "paired_custom"
          ),
          selected = "paired_same"
        ),
        uiOutput("coverage_calc_genome_size_ui"),
        uiOutput("coverage_calc_read_length_ui"),
        uiOutput("coverage_calc_mode_input_ui"),
        uiOutput("coverage_calc_read_mode_help_ui"),
        uiOutput("coverage_calc_result_ui")
      ),
      div(
        class = "coverage-panel coverage-panel-info",
        h3("How To Use This Tool", class = "coverage-panel-title"),
        div(
          class = "coverage-info-section",
          h4("Definitions", class = "coverage-section-title"),
          tags$ul(
            tags$li(
              tags$strong("Reads / clusters or read pairs / clusters: "),
              "The sequenced units available for one library or project. Single-end runs use reads / clusters, while paired-end runs use read pairs / clusters."
            ),
            tags$li(
              tags$strong("Coverage: "),
              "How many times, on average, each base in the genome is represented by your sequencing reads."
            ),
            tags$li(
              tags$strong("Genome size: "),
              "The total size of the organism's genome, stored here in base pairs and shown as Mb or Gb for readability."
            )
          )
        ),
        div(
          class = "coverage-info-section",
          h4("Formulas", class = "coverage-section-title"),
          div(
            class = "coverage-formula-block",
            tags$strong("1. Calculate coverage"),
            div(
              class = "coverage-formula",
              "Single-end: coverage = (reads / clusters) x (read length) / genome size"
            ),
            div(
              class = "coverage-formula",
              "Paired-end, same length: coverage = (read pairs / clusters) x (2 x read length) / genome size"
            ),
            div(
              class = "coverage-formula",
              "Paired-end, custom: coverage = (read pairs / clusters) x (Read 1 length + Read 2 length) / genome size"
            )
          ),
          div(
            class = "coverage-formula-block",
            tags$strong("2. Calculate required read pairs / clusters"),
            div(
              class = "coverage-formula",
              "Single-end: required reads / clusters = (desired coverage x genome size) / read length"
            ),
            div(
              class = "coverage-formula",
              "Paired-end, same length: required read pairs / clusters = (desired coverage x genome size) / (2 x read length)"
            ),
            div(
              class = "coverage-formula",
              "Paired-end, custom: required read pairs / clusters = (desired coverage x genome size) / (Read 1 length + Read 2 length)"
            )
          )
        ),
        div(
          class = "coverage-info-section",
          h4("Notes", class = "coverage-section-title"),
          tags$ul(
            tags$li(
              "Stored genome sizes are reused automatically when available."
            ),
            tags$li(
              "For Custom or mixed references, enter a genome size manually."
            ),
            tags$li(
              "Read-count inputs use millions. Example: 200 means 200,000,000."
            ),
            tags$li(
              "Choose the read layout that matches your sequencing setup before entering the read length."
            ),
            tags$li(
              "Results are estimates and assume the sequencing output is usable for the target genome."
            )
          )
        )
      )
    )
  })

  # Main content with tabs for admins
  output$main_content <- renderUI({
    if (!user$logged_in) {
      return()
    }

    if (user$is_admin) {
      # Admin interface with tabs
      tabsetPanel(
        id = "admin_tabs",
        tabPanel(
          "Home",
          div(
            class = "home-page",
            h1(
              "Welcome to the Sequencing Project Application System",
              class = "home-title"
            ),
            div(
              class = "home-subtitle",
              p(
                "This platform facilitates the submission and management of sequencing project applications."
              ),
              p(
                "As an administrator, you have access to both project application and management tools."
              ),
              p(
                "Use the tabs above to navigate between different functionalities."
              )
            ),
            div(
              class = "home-features",
              div(
                class = "feature-card",
                div(icon("plus-circle", class = "feature-icon")),
                h3("Apply for Projects", class = "feature-title"),
                p(
                  "Submit new sequencing project applications for your research needs."
                )
              ),
              div(
                class = "feature-card",
                div(icon("cogs", class = "feature-icon")),
                h3("Administer Projects", class = "feature-title"),
                p(
                  "Manage existing projects, update statuses, and oversee system settings."
                )
              )
            )
          )
        ),
        tabPanel(
          "Apply for Projects",
          uiOutput("announcement_blocks_ui"),
          uiOutput("user_interface")
        ),
        tabPanel(
          "Coverage Calculator",
          uiOutput("coverage_calculator_ui")
        ),
        tabPanel(
          "Administer Projects",
          uiOutput("admin_interface")
        )
      )
    } else {
      tabsetPanel(
        id = "user_tabs",
        tabPanel(
          "Apply for Projects",
          uiOutput("announcement_blocks_ui"),
          uiOutput("user_interface")
        ),
        tabPanel(
          "Coverage Calculator",
          uiOutput("coverage_calculator_ui")
        )
      )
    }
  })

  # Load projects data
  load_projects <- function() {
    con <- get_db_connection()
    on.exit(dbDisconnect(con))

    created_by_expr <- if (users_has_full_name(con)) {
      "COALESCE(NULLIF(u.full_name, ''), u.username, NULLIF(p.responsible_user, ''), '[Missing user ID ' || p.user_id || ']')"
    } else {
      "COALESCE(u.username, NULLIF(p.responsible_user, ''), '[Missing user ID ' || p.user_id || ']')"
    }

    if (user$is_admin) {
      projects <- dbGetQuery(
        con,
        paste0(
          "
        SELECT p.*, ",
          created_by_expr,
          " as created_by,
               COALESCE(t.name, '[Missing sample type ID ' || p.type_id || ']') as type_name,
               COALESCE(bh.name, '[Missing budget holder ID ' || p.budget_id || ']') as budget_holder_name,
               bh.surname as budget_holder_surname, bh.cost_center,
               COALESCE(st.service_type, '[Missing service type ID ' || p.service_type_id || ']') as service_type,
               COALESCE(sd.depth_description, '[Missing depth ID ' || p.sequencing_depth_id || ']') as depth_description,
               COALESCE(sc.cycles_description, '[Missing cycles ID ' || p.sequencing_cycles_id || ']') as cycles_description,
               pcs.locked_total, pcs.completeness AS cost_completeness,
               pcs.review_status AS cost_review_status,
               pcs.review_reason AS cost_review_reason,
               pcs.review_note AS cost_review_note,
               pcs.locked_at AS cost_locked_at,
               pcul.unlocked_at AS cost_unlocked_at,
               pcul.unlocked_by AS cost_unlocked_by,
               pcul.unlock_reason AS cost_unlock_reason,
               CASE
                 WHEN pcs.id IS NULL AND pcul.id IS NOT NULL THEN 'Unlocked · Admin override'
                 WHEN pcs.id IS NULL THEN 'Unlocked'
                 WHEN pcs.review_status = 'needs_review' THEN 'Review required'
                 WHEN pcs.review_status = 'reviewed' THEN 'Locked · Reviewed'
                 ELSE 'Locked'
               END AS cost_status
        FROM projects p 
        LEFT JOIN users u ON p.user_id = u.id
        LEFT JOIN types t ON p.type_id = t.id
        LEFT JOIN budget_holders bh ON p.budget_id = bh.id
        LEFT JOIN service_types st ON p.service_type_id = st.id
        LEFT JOIN sequencing_depths sd ON p.sequencing_depth_id = sd.id
        LEFT JOIN sequencing_cycles sc ON p.sequencing_cycles_id = sc.id
        LEFT JOIN project_cost_snapshots pcs ON pcs.project_row_id = p.id
        LEFT JOIN project_cost_unlock_log pcul
          ON pcul.project_row_id = p.id AND pcul.relocked_at IS NULL
        ORDER BY p.project_id DESC
      "
        )
      )
    } else {
      current_full_name <- user$full_name
      if (is.null(current_full_name) || current_full_name == "") {
        current_full_name <- user$username
      }
      current_label <- format_responsible_label(
        current_full_name,
        user$username
      )
      projects <- dbGetQuery(
        con,
        paste0(
          "
        SELECT p.*, ",
          created_by_expr,
          " as created_by,
               COALESCE(t.name, '[Missing sample type ID ' || p.type_id || ']') as type_name,
               COALESCE(bh.name, '[Missing budget holder ID ' || p.budget_id || ']') as budget_holder_name,
               bh.surname as budget_holder_surname, bh.cost_center,
               COALESCE(st.service_type, '[Missing service type ID ' || p.service_type_id || ']') as service_type,
               COALESCE(sd.depth_description, '[Missing depth ID ' || p.sequencing_depth_id || ']') as depth_description,
               COALESCE(sc.cycles_description, '[Missing cycles ID ' || p.sequencing_cycles_id || ']') as cycles_description,
               pcs.locked_total, pcs.completeness AS cost_completeness,
               pcs.review_status AS cost_review_status,
               pcs.review_reason AS cost_review_reason,
               pcs.review_note AS cost_review_note,
               pcs.locked_at AS cost_locked_at,
               pcul.unlocked_at AS cost_unlocked_at,
               pcul.unlocked_by AS cost_unlocked_by,
               pcul.unlock_reason AS cost_unlock_reason,
               CASE
                 WHEN pcs.id IS NULL AND pcul.id IS NOT NULL THEN 'Unlocked · Admin override'
                 WHEN pcs.id IS NULL THEN 'Unlocked'
                 WHEN pcs.review_status = 'needs_review' THEN 'Review required'
                 WHEN pcs.review_status = 'reviewed' THEN 'Locked · Reviewed'
                 ELSE 'Locked'
               END AS cost_status
        FROM projects p 
        LEFT JOIN users u ON p.user_id = u.id
        LEFT JOIN types t ON p.type_id = t.id
        LEFT JOIN budget_holders bh ON p.budget_id = bh.id
        LEFT JOIN service_types st ON p.service_type_id = st.id
        LEFT JOIN sequencing_depths sd ON p.sequencing_depth_id = sd.id
        LEFT JOIN sequencing_cycles sc ON p.sequencing_cycles_id = sc.id
        LEFT JOIN project_cost_snapshots pcs ON pcs.project_row_id = p.id
        LEFT JOIN project_cost_unlock_log pcul
          ON pcul.project_row_id = p.id AND pcul.relocked_at IS NULL
        WHERE lower(trim(p.responsible_user)) = lower(trim(?))
           OR lower(trim(p.responsible_user)) = lower(trim(?))
           OR lower(trim(p.responsible_user)) = lower(trim(?))
           OR lower(trim(p.responsible_user)) LIKE ('%(' || lower(trim(?)) || ')')
           OR p.user_id = ?
        ORDER BY p.project_id DESC
      "
        ),
        params = list(
          user$username,
          current_full_name,
          current_label,
          user$username,
          user$user_id
        )
      )
    }

    projects_data(projects)
  }

  sample_sheet_download_handler <- function() {
    downloadHandler(
      filename = function() "NGS_sampleSheet_template.xlsx",
      contentType = "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet",
      content = function(file) {
        template_path <- ngs_sample_sheet_template_path()
        if (!file.exists(template_path)) {
          stop("The NGS sample-sheet template is not available on the server.")
        }
        if (!file.copy(template_path, file, overwrite = TRUE)) {
          stop("The NGS sample-sheet template could not be prepared for download.")
        }
      }
    )
  }

  output$download_sample_sheet_main <- sample_sheet_download_handler()
  output$download_sample_sheet_modal <- sample_sheet_download_handler()

  # Regular user interface (project application)
  output$user_interface <- renderUI({
    if (!user$logged_in) {
      return()
    }

    tagList(
      div(
        class = "action-buttons",
        actionButton(
          "new_project_btn",
          "Create New Project",
          class = "btn-primary",
          icon = icon("plus")
        ),
        actionButton(
          "edit_project_btn",
          "Edit Project",
          class = "btn-secondary",
          icon = icon("edit")
        ),
        if (user$is_admin) {
          actionButton(
            "delete_project_btn",
            "Delete Project",
            class = "btn-danger",
            icon = icon("trash")
          )
        }
      ),

      div(
        class = "action-buttons",
        if (user$is_admin) {
          actionButton(
            "update_status_btn",
            "Update Project Status",
            class = "btn-info",
            icon = icon("sync")
          )
        },
        downloadButton(
          "download_sample_sheet_main",
          "Download Sample Sheet Template",
          class = "sample-sheet-download",
          icon = icon("download")
        ),
        downloadButton(
          "download_project_search_results",
          "Export Search Results (CSV)",
          class = "btn-success",
          icon = icon("file-csv"),
          title = "Download every project matching the current table search"
        )
      ),

      div(
        class = "projects-table",
        DTOutput("projects_table")
      )
    )
  })

  # Admin interface (project administration)
  output$admin_interface <- renderUI({
    if (!user$logged_in || !user$is_admin) {
      return()
    }

    tagList(
      h3("Administrator Panel"),

      fluidRow(
        column(
          4,
          wellPanel(
            h4("User Management"),
            actionButton(
              "manage_users_btn",
              "Manage Users",
              class = "btn-primary"
            )
          )
        ),
        column(
          4,
          wellPanel(
            h4("Budget Holders"),
            actionButton(
              "manage_budget_holders_btn",
              "Manage Budget Holders",
              class = "btn-primary"
            )
          )
        ),
        column(
          4,
          wellPanel(
            h4("Reference Genomes"),
            actionButton(
              "manage_genomes_btn",
              "Manage Genomes",
              class = "btn-primary"
            )
          )
        ),
        column(
          4,
          wellPanel(
            h4("Sample Types"),
            actionButton(
              "manage_types_btn",
              "Manage Sample Types",
              class = "btn-primary"
            )
          )
        ),
        column(
          4,
          wellPanel(
            h4("Sample Service Types"),
            actionButton(
              "manage_service_types_btn",
              "Manage Sample Service Types",
              class = "btn-primary"
            )
          )
        ),
        column(
          4,
          wellPanel(
            h4("Sequencing Depths"),
            actionButton(
              "manage_sequencing_depths_btn",
              "Manage Depths",
              class = "btn-primary"
            )
          )
        ),
        column(
          4,
          wellPanel(
            h4("Sequencing Cycles"),
            actionButton(
              "manage_sequencing_cycles_btn",
              "Manage Cycles",
              class = "btn-primary"
            )
          )
        ),
        column(
          4,
          wellPanel(
            h4("Maschine / Cycles"),
            actionButton(
              "manage_machine_cycles_btn",
              "Manage Maschine / Cycles",
              class = "btn-primary"
            )
          )
        ),
        column(
          4,
          wellPanel(
            h4("Sequencing Platforms"),
            actionButton(
              "manage_sequencing_platforms_btn",
              "Manage Platforms",
              class = "btn-primary"
            )
          )
        ),
        column(
          4,
          wellPanel(
            h4("Landing Text"),
            actionButton(
              "manage_announcements_btn",
              "Manage Landing Text",
              class = "btn-primary"
            )
          )
        ),
        column(
          4,
          wellPanel(
            h4("Sample Sheet Requirement"),
            uiOutput("sample_sheet_requirement_admin_ui")
          )
        ),
        column(
          4,
          wellPanel(
            h4("Upload Diagnostics"),
            uiOutput("sample_sheet_diagnostics_admin_ui")
          )
        ),
        column(
          4,
          wellPanel(
            h4("Cost Review"),
            uiOutput("cost_review_summary_ui"),
            actionButton(
              "manage_cost_review_btn",
              "Review Flagged Projects",
              class = "btn-warning"
            )
          )
        ),
        column(
          4,
          wellPanel(
            h4("Archived Entries"),
            p("View or reactivate archived dropdown entries."),
            actionButton(
              "manage_archived_entries_btn",
              "Manage Archived Entries",
              class = "btn-default"
            )
          )
        )
      ),

      ##################################################################
      # DATABASE BACKUP/RESTORE FEATURES
      ##################################################################
      fluidRow(
        column(
          12,
          wellPanel(
            h4("Database Management"),
            p("Download a complete backup of the database for safekeeping."),
            downloadButton(
              "download_db_btn",
              "Download Database Backup",
              class = "btn-warning",
              style = "color: white;"
            ),
            fileInput("restore_db_btn", "Restore Backup", accept = ".sqlite"),
            actionButton(
              "validate_db_btn",
              "Validate Database",
              class = "btn-info"
            )
          )
        )
      ),
      ##################################################################
      # END DATABASE BACKUP/RESTORE FEATURES
      ##################################################################

      fluidRow(
        column(
          4,
          selectInput(
            "admin_cost_filter",
            "Project cost filter",
            choices = c(
              "All projects" = "all",
              "Locked" = "locked",
              "Review required" = "review",
              "Unlocked" = "unlocked"
            ),
            selected = "all"
          )
        )
      ),
      div(
        class = "projects-table",
        DTOutput("admin_projects_table")
      )
    )
  })

  output$sample_sheet_requirement_admin_ui <- renderUI({
    req(user$logged_in, user$is_admin)
    sample_sheet_settings_refresh()
    required <- sample_sheet_upload_required()
    tagList(
      checkboxInput(
        "admin_sample_sheet_required",
        "Require a completed sample sheet for new projects",
        value = required
      ),
      p(
        if (required) {
          "Current setting: required."
        } else {
          "Current setting: optional. Uploaded files are always validated."
        }
      ),
      actionButton(
        "save_sample_sheet_requirement_btn",
        "Save Requirement",
        class = "btn-success"
      )
    )
  })

  observeEvent(input$save_sample_sheet_requirement_btn, {
    req(user$logged_in, user$is_admin)
    con <- get_db_connection()
    on.exit(dbDisconnect(con), add = TRUE)
    set_sample_sheet_upload_required(
      con,
      isTRUE(input$admin_sample_sheet_required),
      user$username
    )
    sample_sheet_settings_refresh(sample_sheet_settings_refresh() + 1L)
    showNotification(
      paste0(
        "Sample sheet upload is now ",
        if (isTRUE(input$admin_sample_sheet_required)) "required." else "optional."
      ),
      type = "message"
    )
  })

  output$sample_sheet_diagnostics_admin_ui <- renderUI({
    req(user$logged_in, user$is_admin)
    sample_sheet_diagnostics_refresh()
    settings <- sample_sheet_diagnostics_settings()
    tagList(
      checkboxInput(
        "admin_sample_sheet_diagnostics_enabled",
        "Save sample-sheet upload and validation errors",
        value = settings$enabled
      ),
      checkboxInput(
        "admin_sample_sheet_diagnostic_email_enabled",
        "Email omicsdesk for upload or validation runtime failures",
        value = settings$email_enabled
      ),
      p(
        paste0(
          "Emails are not sent for wrong templates or invalid workbook data. ",
          "Equivalent transport or runtime alerts are limited to one every 30 minutes."
        )
      ),
      actionButton(
        "save_sample_sheet_diagnostics_btn",
        "Save Diagnostics Settings",
        class = "btn-success"
      ),
      actionButton(
        "view_sample_sheet_diagnostics_btn",
        "View Recent Errors",
        class = "btn-default"
      )
    )
  })

  observeEvent(input$save_sample_sheet_diagnostics_btn, {
    req(user$logged_in, user$is_admin)
    enabled <- isTRUE(input$admin_sample_sheet_diagnostics_enabled)
    email_enabled <- enabled &&
      isTRUE(input$admin_sample_sheet_diagnostic_email_enabled)
    con <- get_db_connection()
    on.exit(dbDisconnect(con), add = TRUE)
    set_sample_sheet_diagnostics_settings(
      con,
      enabled = enabled,
      email_enabled = email_enabled,
      updated_by = user$username
    )
    sample_sheet_diagnostics_refresh(sample_sheet_diagnostics_refresh() + 1L)
    showNotification(
      paste0(
        "Upload diagnostics are ",
        if (enabled) "enabled" else "disabled",
        if (email_enabled) "; omicsdesk alerts are enabled." else "."
      ),
      type = "message"
    )
  })

  output$sample_sheet_diagnostics_table <- renderDT({
    req(user$logged_in, user$is_admin)
    sample_sheet_diagnostics_refresh()
    con <- get_db_connection()
    on.exit(dbDisconnect(con), add = TRUE)
    diagnostics <- dbGetQuery(
      con,
      "
      SELECT
        id,
        created_at,
        event_type,
        severity,
        username,
        file_name,
        file_size,
        message,
        email_status,
        email_error
      FROM sample_sheet_diagnostics
      ORDER BY id DESC
      LIMIT 100
      "
    )
    names(diagnostics) <- c(
      "ID",
      "Time",
      "Type",
      "Severity",
      "User",
      "File",
      "Bytes",
      "Message",
      "Email",
      "Email error"
    )
    datatable(
      diagnostics,
      rownames = FALSE,
      class = "compact stripe hover",
      options = list(
        pageLength = 10,
        order = list(list(0, "desc")),
        autoWidth = FALSE,
        scrollX = TRUE,
        columnDefs = list(
          list(width = "42px", targets = 0),
          list(width = "125px", targets = 1),
          list(width = "140px", targets = 2),
          list(width = "75px", targets = 3),
          list(width = "100px", targets = 4),
          list(width = "210px", targets = 5),
          list(width = "75px", targets = 6),
          list(width = "430px", targets = 7),
          list(width = "85px", targets = 8),
          list(width = "250px", targets = 9),
          list(
            className = "ngs-diagnostics-nowrap",
            targets = c(0, 1, 2, 3, 4, 6, 8)
          )
        )
      )
    )
  })

  observeEvent(input$view_sample_sheet_diagnostics_btn, {
    req(user$logged_in, user$is_admin)
    sample_sheet_diagnostics_refresh(sample_sheet_diagnostics_refresh() + 1L)
    showModal(modalDialog(
      title = "Recent Sample-Sheet Diagnostics",
      tags$script(HTML(
        "$('#shiny-modal .modal-dialog').addClass('sample-sheet-diagnostics-modal');"
      )),
      DTOutput(
        "sample_sheet_diagnostics_table",
        height = "auto",
        fill = FALSE
      ),
      footer = modalButton("Close"),
      size = "xl",
      easyClose = TRUE
    ))
  })

  observeEvent(input$sample_sheet_upload_client_error, {
    payload <- input$sample_sheet_upload_client_error
    if (is.null(payload) || !nzchar(ngs_scalar_text(payload$event_key))) return()
    recorded <- tryCatch(
      record_sample_sheet_diagnostic(
        event_type = "upload_transport",
        severity = "error",
        message = ngs_scalar_text(payload$raw_message),
        file_name = ngs_scalar_text(payload$file_name),
        file_size = payload$file_size,
        mime_type = ngs_scalar_text(payload$mime_type),
        details = paste(
          paste("Application limit (bytes):", ngs_scalar_text(payload$max_bytes)),
          paste("Browser online:", ngs_scalar_text(payload$online)),
          paste("Occurred at:", ngs_scalar_text(payload$occurred_at)),
          paste("Replayed:", ngs_scalar_text(payload$replayed)),
          sep = "\n"
        ),
        client_url = ngs_scalar_text(payload$client_url),
        user_agent = ngs_scalar_text(payload$user_agent),
        event_key = ngs_scalar_text(payload$event_key)
      ),
      error = function(e) {
        cat(
          "SAMPLE SHEET DIAGNOSTIC WRITE ERROR:",
          conditionMessage(e),
          "\n",
          file = stderr()
        )
        NULL
      }
    )
    if (is.null(recorded)) return()

    if (
      isTRUE(recorded$enabled) &&
        isTRUE(recorded$email_enabled) &&
        is.finite(recorded$id)
    ) {
      con <- get_db_connection()
      on.exit(dbDisconnect(con), add = TRUE)
      alert_due <- ngs_upload_diagnostic_alert_due(
        con,
        recorded$id,
        "upload_transport",
        ngs_scalar_text(payload$raw_message),
        window_minutes = 30L
      )
      if (alert_due) {
        email_result <- send_sample_sheet_upload_alert(recorded$id, payload)
        if (isTRUE(email_result$success)) {
          ngs_mark_upload_diagnostic_email(con, recorded$id, "sent")
        } else {
          ngs_mark_upload_diagnostic_email(
            con,
            recorded$id,
            "failed",
            email_result$error
          )
        }
      } else {
        ngs_mark_upload_diagnostic_email(con, recorded$id, "rate_limited")
      }
    }

    session$sendCustomMessage(
      "ngs-upload-diagnostic-ack",
      list(event_key = recorded$event_key)
    )
  }, ignoreInit = TRUE)

  handle_sample_sheet_validation_runtime_error <- function(
    error,
    upload_metadata,
    expected_rows
  ) {
    error_message <- conditionMessage(error)
    event_key <- paste0(
      "validation-runtime-",
      digest::digest(
        paste(
          sample_sheet_session_id(),
          upload_metadata$file_name,
          upload_metadata$file_size,
          expected_rows,
          error_message,
          sep = "|"
        ),
        algo = "sha256",
        serialize = FALSE
      )
    )
    recorded <- tryCatch(
      record_sample_sheet_diagnostic(
        event_type = "validation_runtime",
        severity = "error",
        message = error_message,
        file_name = upload_metadata$file_name,
        file_size = upload_metadata$file_size,
        mime_type = upload_metadata$mime_type,
        details = paste("Expected sample rows:", expected_rows),
        event_key = event_key
      ),
      error = function(log_error) {
        cat(
          "SAMPLE SHEET VALIDATION RUNTIME LOG ERROR:",
          conditionMessage(log_error),
          "\n",
          file = stderr()
        )
        NULL
      }
    )

    diagnostic_id <- NA_integer_
    if (
      !is.null(recorded) &&
        !is.null(recorded$id) &&
        length(recorded$id) == 1L &&
        is.finite(recorded$id)
    ) {
      diagnostic_id <- as.integer(recorded$id)
    }

    if (
      !is.null(recorded) &&
        isTRUE(recorded$enabled) &&
        isTRUE(recorded$email_enabled) &&
        is.finite(diagnostic_id)
    ) {
      tryCatch(
        {
          con <- get_db_connection()
          on.exit(dbDisconnect(con), add = TRUE)
          alert_due <- ngs_upload_diagnostic_alert_due(
            con,
            diagnostic_id,
            "validation_runtime",
            error_message,
            window_minutes = 30L
          )
          if (alert_due) {
            email_result <- send_sample_sheet_validation_runtime_alert(
              diagnostic_id,
              upload_metadata,
              expected_rows,
              error_message
            )
            if (isTRUE(email_result$success)) {
              ngs_mark_upload_diagnostic_email(con, diagnostic_id, "sent")
            } else {
              ngs_mark_upload_diagnostic_email(
                con,
                diagnostic_id,
                "failed",
                email_result$error
              )
            }
          } else {
            ngs_mark_upload_diagnostic_email(
              con,
              diagnostic_id,
              "rate_limited"
            )
          }
        },
        error = function(alert_error) {
          cat(
            "SAMPLE SHEET VALIDATION RUNTIME EMAIL ERROR:",
            conditionMessage(alert_error),
            "\n",
            file = stderr()
          )
        }
      )
    }

    reference_text <- if (is.finite(diagnostic_id)) {
      paste0(" Diagnostic reference: ", diagnostic_id, ".")
    } else {
      ""
    }
    sample_sheet_validation_state(list(
      valid = FALSE,
      errors = paste0(
        "The server could not validate the sample sheet. Please retry once. ",
        "If the problem continues, contact omicsdesk.",
        reference_text
      ),
      rows = 0L,
      file_name = upload_metadata$file_name,
      file_size = upload_metadata$file_size
    ))
    invisible(NULL)
  }

  observe({
    upload <- input$sample_sheet_upload
    expected_rows <- input$num_samples
    if (is.null(upload) || nrow(upload) == 0) {
      sample_sheet_validation_state(NULL)
      return()
    }

    upload_metadata <- list(
      file_name = ngs_scalar_text(upload$name),
      file_size = if (length(upload$size) > 0) upload$size[[1]] else NA_real_,
      mime_type = ngs_scalar_text(upload$type)
    )

    tryCatch(
      {
        result <- ngs_validate_sample_sheet(
          upload$datapath[[1]],
          upload$name[[1]],
          expected_rows
        )
        sample_sheet_validation_state(list(
          valid = isTRUE(result$valid),
          errors = result$errors,
          rows = ngs_sample_sheet_row_count(result$data),
          file_name = upload_metadata$file_name,
          file_size = upload_metadata$file_size
        ))
        if (!isTRUE(result$valid)) {
          message_text <- paste(result$errors, collapse = " | ")
          event_key <- paste0(
            "validation-",
            digest::digest(
              paste(
                sample_sheet_session_id(),
                upload_metadata$file_name,
                upload_metadata$file_size,
                expected_rows,
                message_text,
                sep = "|"
              ),
              algo = "sha256",
              serialize = FALSE
            )
          )
          tryCatch(
            record_sample_sheet_diagnostic(
              event_type = "workbook_validation",
              severity = "warning",
              message = message_text,
              file_name = upload_metadata$file_name,
              file_size = upload_metadata$file_size,
              mime_type = upload_metadata$mime_type,
              details = paste("Expected sample rows:", expected_rows),
              event_key = event_key
            ),
            error = function(e) {
              cat(
                "SAMPLE SHEET VALIDATION LOG ERROR:",
                conditionMessage(e),
                "\n",
                file = stderr()
              )
            }
          )
        }
      },
      error = function(e) {
        handle_sample_sheet_validation_runtime_error(
          e,
          upload_metadata,
          expected_rows
        )
      }
    )
  })

  output$sample_sheet_upload_status <- renderUI({
    state <- sample_sheet_validation_state()
    if (is.null(state)) return(NULL)
    if (isTRUE(state$valid)) {
      return(div(
        class = "alert alert-success",
        paste0(
          "Sample sheet validated successfully: ",
          state$rows,
          " sample row",
          if (state$rows == 1L) "." else "s."
        )
      ))
    }
    div(
      class = "alert alert-danger",
      tags$strong("Sample sheet validation failed."),
      tags$ul(lapply(state$errors, tags$li))
    )
  })

  # New project modal with cost calculation
  observeEvent(input$new_project_btn, {
    sample_sheet_required_now <- sample_sheet_upload_required()
    showModal(modalDialog(
      title = "Create New Sequencing Project",
      size = "l",
      footer = tagList(
        modalButton("Cancel"),
        actionButton(
          "create_project_btn",
          "Create Project",
          class = "btn-primary"
        )
      ),

      fluidRow(
        column(
          6,
          textInput(
            "project_name",
            "Project Name *",
            placeholder = "Enter project name"
          ),
          numericInput(
            "num_samples",
            "Number of Samples *",
            value = 1,
            min = 1,
            max = 1000
          ),
          selectInput(
            "sequencing_platform",
            "Sequencing Platform *",
            choices = admin_data$sequencing_platforms$name
          ),
          selectInput(
            "type_id",
            "Sample Type *",
            choices = if (
              !is.null(admin_data$types) && nrow(admin_data$types) > 0
            ) {
              setNames(admin_data$types$id, admin_data$types$name)
            } else {
              c("No sample types available" = "")
            }
          ),
          selectInput(
            "service_type_id",
            "Sample Service Type *",
            choices = if (
              !is.null(admin_data$service_types) &&
                nrow(admin_data$service_types) > 0
            ) {
              setNames(
                admin_data$service_types$id,
                paste(
                  admin_data$service_types$service_type,
                  "- €",
                  admin_data$service_types$costs_per_sample,
                  "/sample"
                )
              )
            } else {
              c("No sample service types available" = "")
            }
          ),
          downloadButton(
            "download_sample_sheet_modal",
            "Download Sample Sheet Template",
            class = "sample-sheet-download",
            icon = icon("download")
          ),
          div(
            class = "sample-sheet-upload",
            fileInput(
              "sample_sheet_upload",
              if (isTRUE(sample_sheet_required_now)) {
                "Completed Sample Sheet *"
              } else {
                "Completed Sample Sheet (optional)"
              },
              accept = c(
                ".xlsx",
                "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet"
              )
            ),
            uiOutput("sample_sheet_upload_status"),
            helpText(
              if (isTRUE(sample_sheet_required_now)) {
                "A valid completed sample sheet is required to create this project."
              } else {
                "You may submit the project without a sample sheet. Any uploaded sheet must be valid."
              }
            )
          )
        ),
        column(
          6,
          selectInput(
            "reference_genome",
            "Reference Genome *",
            choices = reference_genome_choices()
          ),
          selectInput(
            "sequencing_depth_id",
            "Data Amount (Total Reads) *",
            choices = if (
              !is.null(admin_data$sequencing_depths) &&
                nrow(admin_data$sequencing_depths) > 0
            ) {
              setNames(
                admin_data$sequencing_depths$id,
                admin_data$sequencing_depths$depth_description
              )
            } else {
              c("No sequencing depths available" = "")
            }
          ),
          div(
            style = "font-size: 11px;",
            helpText(
              "Estimated total sequencing output for this project (e.g., up to 200M / 400M / 800M reads)."
            )
          ),
          selectInput(
            "sequencing_cycles_id",
            "Read Length (Cycles) *",
            choices = if (
              !is.null(admin_data$sequencing_cycles) &&
                nrow(admin_data$sequencing_cycles) > 0
            ) {
              setNames(
                admin_data$sequencing_cycles$id,
                admin_data$sequencing_cycles$cycles_description
              )
            } else {
              c("No sequencing cycles available" = "")
            }
          ),
          div(
            style = "font-size: 11px;",
            helpText(
              "Read setup, e.g., 2x75 (up to 150 cycles) or 2x150 (up to 300 cycles)."
            )
          ),
          selectInput(
            "budget_id",
            "Budget Holder *",
            choices = if (
              !is.null(admin_data$budget_holders) &&
                nrow(admin_data$budget_holders) > 0
            ) {
              c(
                setNames(
                  as.character(admin_data$budget_holders$id),
                  paste(
                    admin_data$budget_holders$name,
                    admin_data$budget_holders$surname,
                    "-",
                    admin_data$budget_holders$cost_center
                  )
                ),
                "Other / not listed" = "other"
              )
            } else {
              c("Other / not listed" = "other")
            }
          ),
          uiOutput("budget_holder_notice"),
          uiOutput("budget_holder_other_fields"),
          selectInput(
            "responsible_user",
            "Responsible User *",
            choices = get_responsible_user_choices(),
            selected = user$username %||% ""
          ),
          radioButtons(
            "kickoff_meeting",
            "Kick-off Meeting Required? *",
            choices = c("Yes" = 1, "No" = 0),
            selected = 0,
            inline = TRUE
          )
        )
      ),
      fluidRow(
        column(
          12,
          textAreaInput(
            "project_description",
            "Project Description",
            placeholder = "Describe your project objectives, samples, and any special requirements...",
            rows = 4
          )
        )
      ),

      # Cost calculation display
      fluidRow(
        column(
          12,
          uiOutput("cost_calculation_display")
        )
      ),
      tags$small("* Required fields")
    ))
    # Get current user's research group
    con <- get_db_connection()
    user_group <- dbGetQuery(
      con,
      "SELECT research_group FROM users WHERE id = ?",
      params = list(user$user_id)
    )$research_group
    dbDisconnect(con)

    # Safely find the budget holder ID that matches the user's group
    if (!is.null(user_group) && user_group != "" && !is.na(user_group)) {
      budget_holders <- admin_data$budget_holders

      # Check if budget_holders exists and has data
      if (!is.null(budget_holders) && nrow(budget_holders) > 0) {
        # Create full name for comparison
        budget_full_names <- paste(budget_holders$name, budget_holders$surname)

        # Find matching budget holder
        matching_index <- which(budget_full_names == user_group)
        if (length(matching_index) == 0) {
          # Fallback: partial match (e.g., "Cox" -> "Cox Juergen")
          matching_index <- which(grepl(
            user_group,
            budget_full_names,
            ignore.case = TRUE
          ))
        }

        if (length(matching_index) > 0) {
          # Auto-select the matching budget holder
          updateSelectInput(
            session,
            "budget_id",
            selected = budget_holders$id[matching_index[1]]
          )
          cat("Auto-selected budget holder:", user_group, "\n")
        } else {
          cat("No matching budget holder found for:", user_group, "\n")
        }
      } else {
        cat("Budget holders data is empty or NULL\n")
      }
    } else {
      cat("User group is null, empty, or NA:", user_group, "\n")
    }
  })

  # Dynamic cost calculation
  output$cost_calculation_display <- renderUI({
    breakdown <- calculate_cost_breakdown(
      input$num_samples,
      input$service_type_id,
      input$sequencing_depth_id,
      input$sequencing_cycles_id,
      additional_cost = 0
    )
    cost_breakdown_ui(breakdown)
  })

  get_or_create_budget_holder <- function(
    con,
    name,
    surname,
    cost_center,
    email
  ) {
    name <- trimws(name)
    surname <- trimws(surname)
    cost_center <- trimws(cost_center)
    email <- trimws(email)

    existing <- dbGetQuery(
      con,
      "SELECT id, is_active FROM budget_holders WHERE name = ? AND surname = ? AND cost_center = ? ORDER BY is_active DESC, id LIMIT 1",
      params = list(name, surname, cost_center)
    )
    if (nrow(existing) > 0) {
      if (!isTRUE(as.logical(existing$is_active[[1]]))) {
        dbExecute(
          con,
          "UPDATE budget_holders SET is_active = 1, archived_at = NULL, archived_by = NULL, email = ? WHERE id = ?",
          params = list(email, existing$id[[1]])
        )
        admin_data$budget_holders <- load_budget_holders()
      }
      return(existing$id[1])
    }

    dbExecute(
      con,
      "
      INSERT INTO budget_holders (name, surname, cost_center, email)
      VALUES (?, ?, ?, ?)
    ",
      params = list(name, surname, cost_center, email)
    )

    dbGetQuery(
      con,
      "SELECT id FROM budget_holders WHERE name = ? AND surname = ? AND cost_center = ?",
      params = list(name, surname, cost_center)
    )$id[1]
  }

  # Create project with email notification
  observeEvent(input$create_project_btn, {
    # Validate required fields
    required_fields <- c(
      "project_name",
      "num_samples",
      "sequencing_platform",
      "service_type_id",
      "reference_genome",
      "sequencing_depth_id",
      "sequencing_cycles_id",
      "budget_id",
      "responsible_user",
      "type_id"
    )

    missing_fields <- sapply(required_fields, function(field) {
      value <- input[[field]]
      is.null(value) || value == "" || (is.numeric(value) && is.na(value))
    })

    if (any(missing_fields)) {
      showNotification("Please fill in all required fields", type = "error")
      return()
    }

    if (input$budget_id == "other") {
      if (
        is.null(input$other_bh_name) ||
          input$other_bh_name == "" ||
          is.null(input$other_bh_surname) ||
          input$other_bh_surname == ""
      ) {
        showNotification(
          "Please enter PI name and surname for the new budget holder.",
          type = "error"
        )
        return()
      }
    }

    sample_sheet_required_now <- sample_sheet_upload_required()
    sample_sheet_upload <- input$sample_sheet_upload
    has_sample_sheet <- !is.null(sample_sheet_upload) &&
      nrow(sample_sheet_upload) > 0

    if (isTRUE(sample_sheet_required_now) && !has_sample_sheet) {
      showNotification(
        "A completed NGS sample sheet is required to create this project.",
        type = "error",
        duration = 10
      )
      return()
    }

    sample_sheet_result <- NULL
    if (has_sample_sheet) {
      sample_sheet_result <- ngs_validate_sample_sheet(
        sample_sheet_upload$datapath[[1]],
        sample_sheet_upload$name[[1]],
        input$num_samples
      )
      if (!isTRUE(sample_sheet_result$valid)) {
        showNotification(
          tagList(
            tags$strong("Sample sheet validation failed."),
            tags$ul(lapply(sample_sheet_result$errors, tags$li))
          ),
          type = "error",
          duration = NULL,
          closeButton = TRUE
        )
        return()
      }
    }

    # Calculate total cost
    total_cost <- calculate_total_cost(
      input$num_samples,
      input$service_type_id,
      input$sequencing_depth_id,
      input$sequencing_cycles_id
    )

    con <- get_db_connection()
    on.exit(dbDisconnect(con))

    # Resolve budget holder
    budget_id_value <- input$budget_id
    if (budget_id_value == "other") {
      bh_cost_center <- trimws(input$other_bh_cost_center %||% "")
      if (bh_cost_center == "") {
        bh_cost_center <- "N.A."
      }
      bh_email <- trimws(input$other_bh_email %||% "")
      if (bh_email == "") {
        bh_email <- "ngs@biochem.mpg.de"
      }

      budget_id_value <- get_or_create_budget_holder(
        con,
        input$other_bh_name,
        input$other_bh_surname,
        bh_cost_center,
        bh_email
      )
    }

    responsible_user_value <- resolve_responsible_for_storage(
      input$responsible_user,
      con,
      fallback = user$username
    )

    finalized_sample_sheet_path <- NULL
    on.exit({
      if (
        !is.null(finalized_sample_sheet_path) &&
          nzchar(finalized_sample_sheet_path)
      ) {
        unlink(finalized_sample_sheet_path, force = TRUE)
      }
    }, add = TRUE)

    # Insert the project and its initial status as one atomic change.
    created_project <- tryCatch(dbWithTransaction(con, {
      dbExecute(
        con,
        "
        INSERT INTO projects
        (project_name, user_id, responsible_user, reference_genome, service_type_id,
         budget_id, description, num_samples, sequencing_platform, sequencing_depth_id,
         sequencing_cycles_id, kickoff_meeting, type_id, total_cost, status)
        VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, 'Created')
        ",
        params = list(
          input$project_name,
          user$user_id,
          responsible_user_value,
          input$reference_genome,
          as.numeric(input$service_type_id),
          as.numeric(budget_id_value),
          input$project_description,
          input$num_samples,
          input$sequencing_platform,
          as.numeric(input$sequencing_depth_id),
          as.numeric(input$sequencing_cycles_id),
          as.numeric(input$kickoff_meeting),
          as.numeric(input$type_id),
          total_cost
        )
      )

      new_row_id <- dbGetQuery(
        con,
        "SELECT last_insert_rowid() AS id"
      )$id[[1]]
      project_id_value <- dbGetQuery(
        con,
        "SELECT project_id FROM projects WHERE id = ?",
        params = list(as.numeric(new_row_id))
      )$project_id[[1]]

      sample_sheet_storage <- NULL
      if (has_sample_sheet) {
        if (
          is.null(project_id_value) ||
            length(project_id_value) == 0L ||
            is.na(project_id_value)
        ) {
          stop("The project number could not be assigned to the sample sheet.")
        }
        project_code_for_storage <- paste0("P", project_id_value)
        finalized_sample_sheet_path <- ngs_assign_project_number(
          sample_sheet_upload$datapath[[1]],
          project_code_for_storage,
          sample_sheet_result$excel_rows
        )
        sample_sheet_storage <- ngs_store_sample_sheet(
          finalized_sample_sheet_path,
          project_code_for_storage,
          user$username
        )
        dbExecute(
          con,
          "
          INSERT INTO project_sample_sheets (
            project_row_id, original_name, stored_name, stored_path,
            storage_root, storage_status, storage_error, sha256,
            uploaded_by, updated_at
          ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, CURRENT_TIMESTAMP)
          ",
          params = list(
            new_row_id,
            sample_sheet_upload$name[[1]],
            sample_sheet_storage$stored_name,
            if (is.na(sample_sheet_storage$path)) {
              NA_character_
            } else {
              sample_sheet_storage$path
            },
            if (is.na(sample_sheet_storage$root)) {
              NA_character_
            } else {
              sample_sheet_storage$root
            },
            sample_sheet_storage$status,
            ngs_sample_sheet_storage_error(sample_sheet_storage),
            digest::digest(
              file = finalized_sample_sheet_path,
              algo = "sha256"
            ),
            user$username
          )
        )
      }
      dbExecute(
        con,
        "
        INSERT INTO project_status_history (
          project_id, status, changed_at, changed_by
        ) VALUES (?, 'Created', CURRENT_TIMESTAMP, ?)
        ",
        params = list(new_row_id, user$username)
      )
      list(
        row_id = new_row_id,
        project_id = project_id_value,
        sample_sheet_storage = sample_sheet_storage,
        finalized_sample_sheet_path = finalized_sample_sheet_path
      )
    }), error = function(e) {
      showNotification(
        paste0("Project creation failed: ", conditionMessage(e)),
        type = "error",
        duration = 15
      )
      NULL
    })
    if (is.null(created_project)) return()

    # Resolve the auto-generated project_id for email subject (P<number>)
    new_row_id <- created_project$row_id
    project_id_value <- created_project$project_id
    sample_sheet_storage <- created_project$sample_sheet_storage
    finalized_sample_sheet_path <- created_project$finalized_sample_sheet_path
    project_code <- if (
      !is.null(project_id_value) &&
        length(project_id_value) > 0 &&
        !is.na(project_id_value)
    ) {
      paste0("P", project_id_value)
    } else {
      ""
    }

    # Get the created project data for email
    project_data <- list(
      project_id = project_id_value,
      project_code = project_code,
      project_name = input$project_name,
      description = input$project_description,
      responsible_user = responsible_user_value,
      num_samples = input$num_samples,
      service_type_id = as.numeric(input$service_type_id),
      sequencing_depth_id = as.numeric(input$sequencing_depth_id),
      total_cost = total_cost
    )

    # Get budget holder and user email
    budget_holder <- dbGetQuery(
      con,
      "SELECT * FROM budget_holders WHERE id = ?",
      params = list(as.numeric(budget_id_value))
    )
    user_email <- dbGetQuery(
      con,
      "SELECT email FROM users WHERE id = ?",
      params = list(user$user_id)
    )$email

    removeModal()
    load_projects()

    attachment_path <- NULL
    if (has_sample_sheet) {
      attachment_path <- if (
        !is.null(sample_sheet_storage) &&
          sample_sheet_storage$status %in% c("pool", "fallback") &&
          file.exists(sample_sheet_storage$path)
      ) {
        sample_sheet_storage$path
      } else {
        finalized_sample_sheet_path
      }
    }

    email_result <- send_project_creation_email(
      project_data,
      budget_holder,
      user_email,
      attachment_path = attachment_path
    )

    storage_alert_result <- NULL
    if (
      has_sample_sheet &&
        !is.null(sample_sheet_storage) &&
        !identical(sample_sheet_storage$status, "pool")
    ) {
      storage_alert_result <- send_sample_sheet_storage_alert(
        project_code,
        user$username,
        sample_sheet_storage
      )
    }

    if (!isTRUE(email_result$success)) {
      showNotification(
        paste0(
          "Project created, but the NGS project-creation email failed: ",
          email_result$error %||% "unknown email error"
        ),
        type = "warning",
        duration = 15
      )
    } else if (
      has_sample_sheet &&
        !is.null(sample_sheet_storage) &&
        identical(sample_sheet_storage$status, "failed")
    ) {
      showNotification(
        paste(
          "Project created and the sample sheet was attached to the NGS email,",
          "but neither permanent storage location was available. Omicsdesk was notified."
        ),
        type = "warning",
        duration = 15
      )
    } else if (
      has_sample_sheet &&
        !is.null(sample_sheet_storage) &&
        identical(sample_sheet_storage$status, "fallback")
    ) {
      showNotification(
        paste(
          "Project created and the NGS team was notified.",
          "The sample sheet is in local fallback storage; omicsdesk was notified."
        ),
        type = "warning",
        duration = 12
      )
    } else {
      showNotification(
        "Project created successfully! NGS team notified.",
        type = "message"
      )
    }

    if (
      !is.null(storage_alert_result) &&
        !isTRUE(storage_alert_result$success)
    ) {
      showNotification(
        paste0(
          "The storage warning email to omicsdesk also failed: ",
          storage_alert_result$error %||% "unknown email error"
        ),
        type = "error",
        duration = 15
      )
    }
  })

  project_table_column_labels <- c(
    project_id = "Project ID",
    project_name = "Project Name",
    responsible_user = "Responsible User",
    created_at = "Created",
    status = "Status",
    type_name = "Sample Type",
    service_type = "Sample Service Type",
    num_samples = "Samples",
    sequencing_platform = "Platform",
    reference_genome = "Reference",
    depth_description = "Sequencing Depth",
    cycles_description = "Sequencing Cycles",
    budget_display = "Budget Holder",
    kickoff_meeting = "Kick-off Meeting",
    total_cost = "Total Cost",
    cost_status = "Cost Status",
    created_by = "Created By"
  )

  prepare_projects_display_data <- function(
    display_data,
    include_created_by = FALSE
  ) {
    if ("kickoff_meeting" %in% names(display_data)) {
      display_data$kickoff_meeting <- ifelse(
        display_data$kickoff_meeting == 1,
        "Yes, I would like to get a support.",
        "No, I am a self-sufficient user."
      )
    }

    if (all(c("budget_holder_name", "cost_center") %in% names(display_data))) {
      display_data$budget_display <- paste(
        display_data$budget_holder_name,
        "-",
        display_data$cost_center
      )
    }

    if ("responsible_user" %in% names(display_data)) {
      con_display <- get_db_connection()
      on.exit(dbDisconnect(con_display), add = TRUE)
      display_data$responsible_user <- vapply(
        display_data$responsible_user,
        function(x) format_responsible_display(x, con = con_display),
        FUN.VALUE = character(1)
      )
    }

    current_order <- c(
      "project_id",
      "project_name",
      "num_samples",
      "sequencing_platform",
      "reference_genome",
      "type_name",
      "service_type",
      "depth_description",
      "cycles_description",
      "budget_display",
      "responsible_user",
      "kickoff_meeting",
      "total_cost",
      "status"
    )
    if (isTRUE(include_created_by)) {
      current_order <- c(current_order, "cost_status", "created_by")
    }
    current_order <- c(current_order, "created_at")

    prioritized_order <- c(
      "project_id",
      "project_name",
      "responsible_user",
      "created_at",
      "status",
      "type_name",
      "service_type"
    )
    display_columns <- c(
      prioritized_order,
      setdiff(current_order, prioritized_order)
    )
    available_columns <- display_columns[
      display_columns %in% names(display_data)
    ]
    display_data[, available_columns, drop = FALSE]
  }

  build_projects_datatable <- function(
    display_data,
    include_created_by = FALSE,
    empty_message = "No projects found. Click 'Create New Project' to get started."
  ) {
    if (nrow(display_data) == 0) {
      return(datatable(
        data.frame(Message = empty_message),
        options = list(dom = 't'),
        rownames = FALSE,
        colnames = ""
      ))
    }

    display_data <- prepare_projects_display_data(
      display_data,
      include_created_by = include_created_by
    )
    available_columns <- names(display_data)

    column_widths <- c(
      project_id = "80px",
      project_name = "180px",
      responsible_user = "130px",
      created_at = "150px",
      status = "140px",
      type_name = "190px",
      service_type = "170px",
      num_samples = "70px",
      sequencing_platform = "110px",
      reference_genome = "140px",
      depth_description = "150px",
      cycles_description = "130px",
      budget_display = "180px",
      kickoff_meeting = "240px",
      total_cost = "90px",
      cost_status = "120px",
      created_by = "110px"
    )

    column_width_defs <- lapply(seq_along(available_columns), function(idx) {
      column_name <- available_columns[[idx]]
      column_def <- list(
        targets = idx - 1,
        width = unname(column_widths[[column_name]])
      )

      if (identical(column_name, "project_id")) {
        column_def$render <- JS(
          "function(data, type, row, meta) { if (type === 'display') return 'P' + data; return data; }"
        )
      }

      column_def
    })

    order_target <- if ("project_id" %in% available_columns) {
      match("project_id", available_columns) - 1
    } else {
      0
    }

    projects_table <- datatable(
      display_data,
      selection = 'single',
      options = list(
        pageLength = 10,
        autoWidth = FALSE,
        scrollX = TRUE,
        scrollCollapse = TRUE,
        columnDefs = column_width_defs,
        order = list(list(order_target, "desc"))
      ),
      rownames = FALSE,
      colnames = unname(project_table_column_labels[available_columns])
    )

    if ("status" %in% available_columns) {
      projects_table <- projects_table %>%
        formatStyle(
          'status',
          backgroundColor = styleEqual(
            names(status_colors),
            unname(status_colors)
          )
        )
    }

    if ("total_cost" %in% available_columns) {
      projects_table <- projects_table %>%
        formatCurrency('total_cost', currency = "€", digits = 2)
    }

    if ("cost_status" %in% available_columns) {
      projects_table <- projects_table %>%
        formatStyle(
          "cost_status",
          backgroundColor = styleEqual(
            c(
              "Unlocked",
              "Unlocked · Admin override",
              "Locked",
              "Locked · Reviewed",
              "Review required"
            ),
            c("#f3f4f6", "#fef3c7", "#d1fae5", "#dbeafe", "#fee2e2")
          ),
          fontWeight = styleEqual(
            c("Review required", "Unlocked · Admin override"),
            c("bold", "bold")
          ),
          color = styleEqual(
            c("Review required", "Unlocked · Admin override"),
            c("#991b1b", "#92400e")
          )
        )
    }

    projects_table
  }

  sanitize_project_csv <- function(export_data) {
    character_columns <- vapply(export_data, is.character, logical(1))
    export_data[character_columns] <- lapply(
      export_data[character_columns],
      function(values) {
        dangerous <- !is.na(values) & grepl(
          "^[[:space:]]*[=+@-]",
          values,
          perl = TRUE
        )
        values[dangerous] <- paste0("'", values[dangerous])
        values
      }
    )
    export_data
  }

  output$download_project_search_results <- downloadHandler(
    filename = function() {
      paste0(
        "project_search_results_",
        format(Sys.time(), "%Y%m%d_%H%M%S"),
        ".csv"
      )
    },
    content = function(file) {
      req(user$logged_in, projects_data())

      source_data <- projects_data()
      filtered_rows <- input$projects_table_rows_all
      if (is.null(filtered_rows)) {
        filtered_rows <- seq_len(nrow(source_data))
      }
      filtered_rows <- as.integer(filtered_rows)
      filtered_rows <- filtered_rows[
        !is.na(filtered_rows) &
          filtered_rows >= 1L &
          filtered_rows <= nrow(source_data)
      ]

      export_data <- source_data[filtered_rows, , drop = FALSE]
      export_data <- prepare_projects_display_data(
        export_data,
        include_created_by = isTRUE(user$is_admin)
      )

      if ("project_id" %in% names(export_data)) {
        export_data$project_id <- ifelse(
          is.na(export_data$project_id),
          "",
          paste0("P", export_data$project_id)
        )
      }

      names(export_data) <- unname(
        project_table_column_labels[names(export_data)]
      )
      export_data <- sanitize_project_csv(export_data)

      output_connection <- base::file(file, open = "wb")
      on.exit(close(output_connection), add = TRUE)
      writeBin(as.raw(c(0xef, 0xbb, 0xbf)), output_connection)
      write.table(
        export_data,
        output_connection,
        sep = ",",
        dec = ".",
        row.names = FALSE,
        col.names = TRUE,
        quote = TRUE,
        qmethod = "double",
        na = ""
      )
    },
    contentType = "text/csv; charset=utf-8"
  )

  # Projects table with updated columns - MODIFIED FOR PREFIXED PROJECT IDs
  output$projects_table <- renderDT({
    req(projects_data())

    cat("DEBUG: Projects data dimensions:", dim(projects_data()), "\n")
    cat("DEBUG: Projects data columns:", names(projects_data()), "\n")
    cat("DEBUG: Projects data row count:", nrow(projects_data()), "\n")

    build_projects_datatable(
      projects_data(),
      include_created_by = isTRUE(user$is_admin)
    )
  })

  output$admin_projects_table <- renderDT({
    req(projects_data())

    display_data <- projects_data()
    cost_filter <- input$admin_cost_filter %||% "all"
    if (identical(cost_filter, "locked")) {
      display_data <- display_data[display_data$cost_status != "Unlocked", , drop = FALSE]
    } else if (identical(cost_filter, "review")) {
      display_data <- display_data[display_data$cost_status == "Review required", , drop = FALSE]
    } else if (identical(cost_filter, "unlocked")) {
      display_data <- display_data[
        grepl("^Unlocked", display_data$cost_status),
        ,
        drop = FALSE
      ]
    }

    build_projects_datatable(
      display_data,
      include_created_by = TRUE,
      empty_message = "No projects found."
    )
  })

  load_cost_review_projects <- function() {
    con <- get_db_connection()
    on.exit(dbDisconnect(con))
    dbGetQuery(
      con,
      "
      SELECT
        pcs.id AS snapshot_id,
        p.id AS project_row_id,
        p.project_id,
        p.project_name,
        p.status,
        pcs.locked_total,
        pcs.completeness,
        pcs.review_reason,
        pcs.review_note,
        pcs.locked_at
      FROM project_cost_snapshots pcs
      JOIN projects p ON p.id = pcs.project_row_id
      WHERE pcs.review_status = 'needs_review'
      ORDER BY p.project_id DESC
      "
    )
  }

  output$cost_review_summary_ui <- renderUI({
    req(user$logged_in, user$is_admin)
    con <- get_db_connection()
    on.exit(dbDisconnect(con))
    count <- dbGetQuery(
      con,
      "SELECT COUNT(*) AS n FROM project_cost_snapshots WHERE review_status = 'needs_review'"
    )$n[[1]]
    if (count > 0) {
      tags$p(
        style = "color:#991b1b;font-weight:700;",
        paste(count, "project(s) require review")
      )
    } else {
      tags$p(style = "color:#166534;", "No flagged projects")
    }
  })

  observeEvent(input$manage_cost_review_btn, {
    cost_review_data(load_cost_review_projects())
    showModal(modalDialog(
      title = "Cost Review",
      size = "xl",
      footer = modalButton("Close"),
      tags$script(HTML(
        "$('#shiny-modal .modal-dialog').addClass('cost-review-modal');"
      )),
      p(
        "Locked totals are preserved. Marking a project reviewed records the note but does not recalculate its price."
      ),
      DTOutput(
        "cost_review_table_admin",
        height = "auto",
        fill = FALSE
      ),
      textAreaInput(
        "cost_review_note",
        "Review note (optional)",
        rows = 3,
        placeholder = "Document what was checked or why the stored total is accepted."
      ),
      actionButton(
        "mark_cost_reviewed_btn",
        "Mark Selected as Reviewed",
        class = "btn-success"
      )
    ))
  })

  output$cost_review_table_admin <- renderDT({
    review_df <- cost_review_data()
    if (is.null(review_df) || nrow(review_df) == 0) {
      return(datatable(
        data.frame(Message = "No projects require cost review."),
        options = list(dom = "t"),
        rownames = FALSE
      ))
    }
    display <- review_df[, c(
      "project_id",
      "project_name",
      "status",
      "locked_total",
      "completeness",
      "review_reason",
      "locked_at"
    ), drop = FALSE]
    datatable(
      display,
      selection = "single",
      class = "compact stripe hover",
      options = list(
        pageLength = 10,
        autoWidth = FALSE,
        scrollX = TRUE,
        columnDefs = list(
          list(width = "80px", targets = 0),
          list(width = "270px", targets = 1),
          list(width = "120px", targets = 2),
          list(width = "110px", targets = 3),
          list(width = "95px", targets = 4),
          list(width = "520px", targets = 5),
          list(width = "150px", targets = 6),
          list(
            className = "cost-review-nowrap",
            targets = c(0, 3, 4, 6)
          )
        )
      ),
      rownames = FALSE,
      colnames = c(
        "Project ID",
        "Project Name",
        "Status",
        "Locked Total",
        "Breakdown",
        "Reason",
        "Locked At"
      )
    ) %>% formatCurrency("locked_total", currency = "€", digits = 2)
  })

  observeEvent(input$mark_cost_reviewed_btn, {
    selected <- input$cost_review_table_admin_rows_selected
    review_df <- cost_review_data()
    if (length(selected) == 0 || nrow(review_df) < selected[1]) {
      showNotification("Select a flagged project first", type = "warning")
      return()
    }

    snapshot_id <- review_df$snapshot_id[[selected[1]]]
    note <- trimws(to_scalar_text(input$cost_review_note, ""))
    con <- get_db_connection()
    on.exit(dbDisconnect(con))
    dbExecute(
      con,
      "
      UPDATE project_cost_snapshots
      SET review_status = 'reviewed', review_note = ?,
          reviewed_at = CURRENT_TIMESTAMP, reviewed_by = ?
      WHERE id = ?
      ",
      params = list(note, user$username, snapshot_id)
    )
    cost_review_data(load_cost_review_projects())
    load_projects()
    showNotification("Cost review recorded; the locked total was unchanged.", type = "message")
  })

  archived_category_config <- list(
    users = list(
      table = "users",
      label_sql = "username || CASE WHEN COALESCE(full_name, '') = '' THEN '' ELSE ' — ' || full_name END"
    ),
    budget_holders = list(
      table = "budget_holders",
      label_sql = "name || ' ' || surname || ' — ' || cost_center"
    ),
    service_types = list(
      table = "service_types",
      label_sql = "service_type"
    ),
    sequencing_depths = list(
      table = "sequencing_depths",
      label_sql = "depth_description"
    ),
    sequencing_cycles = list(
      table = "sequencing_cycles",
      label_sql = "cycles_description"
    ),
    machine_cycles_options = list(
      table = "machine_cycles_options",
      label_sql = "label"
    ),
    reference_genomes = list(
      table = "reference_genomes",
      label_sql = "name"
    ),
    types = list(table = "types", label_sql = "name"),
    sequencing_platforms = list(
      table = "sequencing_platforms",
      label_sql = "name"
    )
  )

  archived_category_choices <- c(
    "Users" = "users",
    "Budget Holders" = "budget_holders",
    "Sample Service Types" = "service_types",
    "Sequencing Depths" = "sequencing_depths",
    "Read Lengths (Cycles)" = "sequencing_cycles",
    "Maschine / Cycles" = "machine_cycles_options",
    "Reference Genomes" = "reference_genomes",
    "Sample Types" = "types",
    "Sequencing Platforms" = "sequencing_platforms"
  )

  load_archived_entries <- function(category = "users") {
    config <- archived_category_config[[category]]
    if (is.null(config)) {
      return(data.frame())
    }
    con <- get_db_connection()
    on.exit(dbDisconnect(con))
    dbGetQuery(
      con,
      paste0(
        "SELECT id, ",
        config$label_sql,
        " AS label, archived_at, archived_by FROM ",
        config$table,
        " WHERE is_active = 0 ORDER BY archived_at DESC, id DESC"
      )
    )
  }

  archive_lookup_record <- function(con, table_name, id) {
    allowed_tables <- vapply(
      archived_category_config,
      function(config) config$table,
      character(1)
    )
    stopifnot(table_name %in% allowed_tables)
    dbExecute(
      con,
      paste0(
        "UPDATE ", table_name,
        " SET is_active = 0, archived_at = CURRENT_TIMESTAMP, archived_by = ?",
        " WHERE id = ? AND is_active = 1"
      ),
      params = list(user$username, id)
    )
  }

  archived_duplicate_exists <- function(
    con,
    table_name,
    column_name,
    value,
    item_label
  ) {
    allowed_pairs <- c(
      "service_types.service_type",
      "sequencing_depths.depth_description",
      "sequencing_cycles.cycles_description",
      "machine_cycles_options.label",
      "reference_genomes.name",
      "types.name",
      "sequencing_platforms.name"
    )
    stopifnot(paste(table_name, column_name, sep = ".") %in% allowed_pairs)
    archived <- dbGetQuery(
      con,
      paste0(
        "SELECT id FROM ", table_name,
        " WHERE is_active = 0 AND lower(trim(", column_name,
        ")) = lower(trim(?)) LIMIT 1"
      ),
      params = list(value)
    )
    if (nrow(archived) == 0) return(FALSE)

    showNotification(
      paste0(
        "This ", item_label,
        " is archived. Reactivate it from Archived Entries instead of creating a duplicate."
      ),
      type = "warning",
      duration = 10
    )
    TRUE
  }

  observeEvent(input$manage_archived_entries_btn, {
    archived_entries_data(load_archived_entries("users"))
    showModal(modalDialog(
      title = "Archived Entries",
      size = "l",
      footer = modalButton("Close"),
      p(
        "Archived entries are hidden from new-project dropdowns but remain attached to existing projects. Reactivating restores them to their original menu."
      ),
      selectInput(
        "archived_entry_category",
        "Category",
        choices = archived_category_choices,
        selected = "users"
      ),
      DTOutput("archived_entries_table_admin"),
      actionButton(
        "reactivate_archived_entry_btn",
        "Reactivate Selected Entry",
        class = "btn-success"
      )
    ))
  })

  observeEvent(input$archived_entry_category, {
    req(user$logged_in, user$is_admin)
    archived_entries_data(load_archived_entries(input$archived_entry_category))
  }, ignoreInit = TRUE)

  output$archived_entries_table_admin <- renderDT({
    archived_df <- archived_entries_data()
    if (is.null(archived_df) || nrow(archived_df) == 0) {
      return(datatable(
        data.frame(Message = "No archived entries in this category."),
        options = list(dom = "t"),
        rownames = FALSE
      ))
    }
    datatable(
      archived_df[, c("label", "archived_at", "archived_by"), drop = FALSE],
      selection = "single",
      options = list(pageLength = 10, scrollX = TRUE),
      rownames = FALSE,
      colnames = c("Entry", "Archived At", "Archived By")
    )
  })

  observeEvent(input$reactivate_archived_entry_btn, {
    category <- input$archived_entry_category
    config <- archived_category_config[[category]]
    archived_df <- archived_entries_data()
    selected <- input$archived_entries_table_admin_rows_selected
    if (is.null(config) || length(selected) == 0 || nrow(archived_df) < selected[[1]]) {
      showNotification("Select an archived entry first", type = "warning")
      return()
    }

    con <- get_db_connection()
    on.exit(dbDisconnect(con))
    dbExecute(
      con,
      paste0(
        "UPDATE ", config$table,
        " SET is_active = 1, archived_at = NULL, archived_by = NULL",
        " WHERE id = ?"
      ),
      params = list(archived_df$id[[selected[[1]]]])
    )
    load_admin_data()
    archived_entries_data(load_archived_entries(category))
    showNotification("Entry reactivated successfully", type = "message")
  })

  # Load projects when user logs in
  observeEvent(user$logged_in, {
    if (user$logged_in) {
      load_projects()
    }
  })

  # === ADMIN MANAGEMENT MODALS ===

  # Budget Holders Management Modal
  observeEvent(input$manage_budget_holders_btn, {
    showModal(modalDialog(
      title = "Budget Holders Management",
      size = "l",
      footer = modalButton("Close"),

      h4("Add New Budget Holder"),
      fluidRow(
        column(3, textInput("new_bh_name", "Name", placeholder = "Enter name")),
        column(
          3,
          textInput("new_bh_surname", "Surname", placeholder = "Enter surname")
        ),
        column(
          3,
          textInput(
            "new_bh_cost_center",
            "Cost Center",
            placeholder = "Enter cost center"
          )
        ),
        column(
          3,
          textInput("new_bh_email", "Email", placeholder = "Enter email")
        )
      ),
      fluidRow(
        column(
          12,
          actionButton(
            "add_budget_holder_btn",
            "Add Budget Holder",
            class = "btn-primary"
          )
        )
      ),

      hr(),
      h4("Existing Budget Holders"),
      DTOutput("budget_holders_table_admin"),
      div(
        actionButton(
          "edit_budget_holder_btn",
          "Edit Selected",
          class = "btn-warning"
        ),
        actionButton(
          "delete_budget_holder_btn",
          "Archive Selected Budget Holder",
          class = "btn-warning"
        )
      )
    ))
  })

  # Sample Service Types Management Modal
  observeEvent(input$manage_service_types_btn, {
    showModal(modalDialog(
      title = "Sample Service Types Management",
      size = "m",
      footer = modalButton("Close"),

      h4("Add New Sample Service Type"),
      fluidRow(
        column(
          4,
          textInput(
            "new_service_type",
            "Sample Service Type",
            placeholder = "Enter sample service type"
          )
        ),
        column(
          4,
          textInput("new_service_kit", "Kit", placeholder = "Enter kit name")
        ),
        column(
          4,
          numericInput(
            "new_service_cost",
            "Cost per Sample",
            value = 0,
            min = 0
          )
        )
      ),
      fluidRow(
        column(
          12,
          actionButton(
            "add_service_type_btn",
            "Add Sample Service Type",
            class = "btn-primary"
          )
        )
      ),

      hr(),
      h4("Current Sample Service Types"),
      DTOutput("service_types_table_admin"),
      div(
        # ADD Adding the edit button to the table
        actionButton(
          "edit_service_type_btn",
          "Edit Selected",
          class = "btn-warning"
        ),
        actionButton(
          "delete_service_type_btn",
          "Archive Selected Sample Service Type",
          class = "btn-warning"
        )
      )
    ))
  })

  # Sequencing Depths Management Modal
  observeEvent(input$manage_sequencing_depths_btn, {
    showModal(modalDialog(
      title = "Sequencing Depths Management",
      size = "m",
      footer = modalButton("Close"),

      h4("Add New Sequencing Depth"),
      fluidRow(
        column(
          3,
          textInput(
            "new_depth_description",
            "Depth Description",
            placeholder = "e.g., upto 200M"
          )
        ),
        column(
          3,
          numericInput(
            "new_depth_cost_150",
            "Cost up to 150 cycles",
            value = 0,
            min = 0
          )
        ),
        column(
          3,
          numericInput(
            "new_depth_cost_300",
            "Cost up to 300 cycles",
            value = 0,
            min = 0
          )
        ),
        column(
          3,
          actionButton(
            "add_sequencing_depth_btn",
            "Add Depth",
            class = "btn-primary",
            style = "margin-top: 25px;"
          )
        )
      ),

      hr(),
      h4("Current Sequencing Depths"),
      DTOutput("sequencing_depths_table_admin"),
      div(
        # ADD Adding the edit button to the table
        actionButton(
          "edit_sequencing_depth_btn",
          "Edit Selected",
          class = "btn-warning"
        ),
        actionButton(
          "delete_sequencing_depth_btn",
          "Archive Selected Depth",
          class = "btn-warning"
        )
      )
    ))
  })

  # Sequencing Cycles Management Modal
  observeEvent(input$manage_sequencing_cycles_btn, {
    showModal(modalDialog(
      title = "Sequencing Cycles Management",
      size = "m",
      footer = modalButton("Close"),

      h4("Add New Sequencing Cycle"),
      fluidRow(
        column(
          6,
          textInput(
            "new_cycles_description",
            "Cycles Description",
            placeholder = "e.g., upto 100/150 cycles (2x60 or 2x 75)"
          )
        ),
        column(
          3,
          selectInput(
            "new_cycles_pricing_mode",
            "Pricing",
            choices = c(
              "Up to 150 cycles" = "upto_150",
              "Up to 300 cycles" = "upto_300",
              "Additional cost only" = "additional"
            ),
            selected = "additional"
          )
        ),
        column(
          3,
          actionButton(
            "add_sequencing_cycles_btn",
            "Add Cycles",
            class = "btn-primary",
            style = "margin-top: 25px;"
          )
        )
      ),

      hr(),
      h4("Current Sequencing Cycles"),
      DTOutput("sequencing_cycles_table_admin"),
      actionButton(
        "delete_sequencing_cycles_btn",
        "Archive Selected Cycles",
        class = "btn-warning"
      )
    ))
  })

  observeEvent(input$manage_machine_cycles_btn, {
    showModal(modalDialog(
      title = "Maschine / Cycles Management",
      size = "m",
      footer = modalButton("Close"),

      h4("Add New Maschine / Cycles Option"),
      fluidRow(
        column(
          9,
          textInput(
            "new_machine_cycles_label",
            "Maschine / Cycles",
            placeholder = "e.g., 2×100bp NovaSeq"
          )
        ),
        column(
          3,
          actionButton(
            "add_machine_cycles_btn",
            "Add Option",
            class = "btn-primary",
            style = "margin-top: 25px;"
          )
        )
      ),

      hr(),
      h4("Current Maschine / Cycles Options"),
      DTOutput("machine_cycles_table_admin"),
      actionButton(
        "delete_machine_cycles_btn",
        "Archive Selected Option",
        class = "btn-warning"
      )
    ))
  })

  # Existing management modals (updated for new structure)
  observeEvent(input$manage_users_btn, {
    showModal(modalDialog(
      title = "User Management",
      size = "l",
      footer = modalButton("Close"),

      h4("Add New User"),
      fluidRow(
        column(
          6,
          textInput(
            "new_user_username",
            "Username",
            placeholder = "Enter username"
          )
        ),
        column(
          6,
          textInput("new_user_email", "Email", placeholder = "Enter email")
        )
      ),
      fluidRow(
        column(
          6,
          passwordInput(
            "new_user_password",
            "Password",
            placeholder = "Enter password"
          )
        ),
        column(
          6,
          passwordInput(
            "new_user_confirm_password",
            "Confirm Password",
            placeholder = "Confirm password"
          )
        )
      ),
      fluidRow(
        column(
          12,
          checkboxInput("new_user_admin", "Administrator", value = FALSE),
          actionButton("add_user_admin_btn", "Add User", class = "btn-primary")
        )
      ),

      hr(),
      h4("Existing Users"),
      DTOutput("users_table_admin"),
      div(
        actionButton(
          "edit_user_admin_btn",
          "Edit Selected",
          class = "btn-warning"
        ),
        actionButton(
          "delete_user_admin_btn",
          "Archive Selected User",
          class = "btn-warning"
        )
      )
    ))
  })

  observeEvent(input$manage_genomes_btn, {
    showModal(modalDialog(
      title = "Reference Genome Management",
      size = "l",
      footer = modalButton("Close"),

      h4("Add New Reference Genome"),
      fluidRow(
        column(
          6,
          textInput(
            "new_genome_name",
            "Genome Name",
            placeholder = "Enter genome name"
          )
        ),
        column(
          3,
          numericInput(
            "new_genome_size_value",
            "Genome Size",
            value = NA,
            min = 0,
            step = 0.1
          )
        ),
        column(
          3,
          selectInput(
            "new_genome_size_unit",
            "Unit",
            choices = c("bp", "Mb", "Gb"),
            selected = "Mb"
          )
        )
      ),
      div(
        style = "font-size: 11px;",
        helpText(
          "Optional. Leave blank for entries such as Custom or Others or Mixed."
        )
      ),
      actionButton("add_genome_btn", "Add Genome", class = "btn-primary"),

      hr(),
      h4("Current Reference Genomes"),
      DTOutput("genomes_table_admin"),
      div(
        actionButton("edit_genome_btn", "Edit Selected", class = "btn-warning"),
        actionButton(
          "delete_genome_btn",
          "Archive Selected Genome",
          class = "btn-warning"
        )
      )
    ))
  })

  observeEvent(input$manage_types_btn, {
    showModal(modalDialog(
      title = "Sample Types Management",
      size = "m",
      footer = modalButton("Close"),

      h4("Add New Sample Type"),
      fluidRow(
        column(
          8,
          textInput(
            "new_type_name",
            "Sample Type Name",
            placeholder = "Enter sample type name"
          )
        ),
        column(
          4,
          actionButton("add_type_btn", "Add Sample Type", class = "btn-primary")
        )
      ),

      hr(),
      h4("Current Sample Types"),
      DTOutput("types_table_admin"),
      div(
        actionButton("edit_type_btn", "Edit Selected", class = "btn-warning"),
        actionButton(
          "delete_type_btn",
          "Archive Selected Sample Type",
          class = "btn-warning"
        )
      )
    ))
  })

  observeEvent(input$manage_sequencing_platforms_btn, {
    showModal(modalDialog(
      title = "Sequencing Platforms Management",
      size = "m",
      footer = modalButton("Close"),

      h4("Add New Sequencing Platform"),
      fluidRow(
        column(
          8,
          textInput(
            "new_sequencing_platform_name",
            "Platform Name",
            placeholder = "Enter sequencing platform name"
          )
        ),
        column(
          4,
          actionButton(
            "add_sequencing_platform_btn",
            "Add Platform",
            class = "btn-primary"
          )
        )
      ),

      hr(),
      h4("Current Sequencing Platforms"),
      DTOutput("sequencing_platforms_table_admin"),
      div(
        actionButton(
          "edit_sequencing_platform_btn",
          "Edit Selected",
          class = "btn-warning"
        ),
        actionButton(
          "delete_sequencing_platform_btn",
          "Archive Selected Platform",
          class = "btn-warning"
        )
      )
    ))
  })

  observeEvent(input$manage_announcements_btn, {
    if (!isTRUE(user$is_admin)) {
      showNotification("Admin permissions required.", type = "error")
      return()
    }

    con <- get_db_connection()
    on.exit(dbDisconnect(con))
    panels <- get_announcement_panels(con = con, active_only = FALSE)

    if (nrow(panels) == 0) {
      showNotification("No announcement panels are configured.", type = "error")
      return()
    }

    panel_labels <- ifelse(
      is.na(panels$title) | trimws(panels$title) == "",
      panels$panel_key,
      panels$title
    )
    panel_choices <- setNames(panels$panel_key, panel_labels)

    showModal(modalDialog(
      title = "Landing Text Management",
      size = "l",
      footer = modalButton("Close"),
      selectInput(
        "announcement_panel_select",
        "Panel",
        choices = panel_choices,
        selected = panels$panel_key[1]
      ),
      tags$p(
        tags$strong("Markdown-lite syntax:"),
        " use **bold**, bullet lists (- item), numbered lists (1. item), links like [@NGS](mailto:ngs@biochem.mpg.de), and foreground colors like [color=#C62828]important text[/color]."
      ),
      DTOutput("announcement_items_table_admin"),
      div(
        class = "action-buttons",
        actionButton("announcement_add_btn", "Add Box", class = "btn-primary"),
        actionButton(
          "announcement_edit_btn",
          "Edit Selected",
          class = "btn-warning"
        ),
        actionButton("announcement_move_up_btn", "Move Up", class = "btn-info"),
        actionButton(
          "announcement_move_down_btn",
          "Move Down",
          class = "btn-info"
        ),
        actionButton(
          "announcement_delete_btn",
          "Delete Selected",
          class = "btn-danger"
        )
      )
    ))
  })

  # === ADMIN TABLES RENDERING ===

  output$announcement_items_table_admin <- renderDT({
    req(user$logged_in, user$is_admin, input$announcement_panel_select)
    announcement_refresh()

    con <- get_db_connection()
    on.exit(dbDisconnect(con))

    items <- get_announcement_items_for_panel(
      panel_key = input$announcement_panel_select,
      con = con,
      active_only = FALSE
    )
    announcement_items_current(items)

    if (nrow(items) == 0) {
      return(datatable(
        data.frame(Message = "No text boxes configured for this panel."),
        options = list(dom = "t"),
        rownames = FALSE
      ))
    }

    preview <- gsub("[\r\n]+", " ", items$markdown_text)
    preview <- trimws(gsub("\\s+", " ", preview))
    preview <- ifelse(
      nchar(preview) > 140,
      paste0(substr(preview, 1, 137), "..."),
      preview
    )

    display <- data.frame(
      Order = items$display_order,
      Active = ifelse(items$is_active == 1, "Yes", "No"),
      Background = vapply(
        items$background_style,
        announcement_box_background_label,
        character(1)
      ),
      Content = preview,
      stringsAsFactors = FALSE
    )

    datatable(
      display,
      selection = "single",
      options = list(pageLength = 10),
      rownames = FALSE
    )
  })

  output$budget_holders_table_admin <- renderDT({
    datatable(
      admin_data$budget_holders[, c("name", "surname", "cost_center", "email")],
      selection = 'single',
      options = list(pageLength = 10),
      rownames = FALSE,
      colnames = c("Name", "Surname", "Cost Center", "Email")
    )
  })

  output$service_types_table_admin <- renderDT({
    datatable(
      admin_data$service_types[, c("service_type", "kit", "costs_per_sample")],
      selection = 'single',
      options = list(pageLength = 10),
      rownames = FALSE,
      colnames = c("Sample Service Type", "Kit", "Cost per Sample")
    ) %>%
      formatCurrency('costs_per_sample', currency = "€", digits = 2)
  })

  output$sequencing_depths_table_admin <- renderDT({
    datatable(
      admin_data$sequencing_depths[, c(
        "depth_description",
        "cost_upto_150_cycles",
        "cost_upto_300_cycles"
      )],
      selection = 'single',
      options = list(pageLength = 10),
      rownames = FALSE,
      colnames = c(
        "Depth Description",
        "Cost up to 150 cycles",
        "Cost up to 300 cycles"
      )
    ) %>%
      formatCurrency(
        c('cost_upto_150_cycles', 'cost_upto_300_cycles'),
        currency = "€",
        digits = 2
      )
  })

  output$sequencing_cycles_table_admin <- renderDT({
    cycles_df <- admin_data$sequencing_cycles
    if (nrow(cycles_df) > 0) {
      cycles_df$pricing <- vapply(
        cycles_df$pricing_mode,
        pricing_mode_label,
        character(1)
      )
      cycles_df <- cycles_df[, c(
        "id",
        "cycles_description",
        "pricing"
      ), drop = FALSE]
    }
    datatable(
      cycles_df,
      selection = 'single',
      options = list(pageLength = 10),
      rownames = FALSE,
      colnames = c("ID", "Cycles Description", "Pricing")
    )
  })

  output$machine_cycles_table_admin <- renderDT({
    machine_df <- admin_data$machine_cycles_options
    if (nrow(machine_df) > 0) {
      machine_df <- machine_df[, c("id", "label"), drop = FALSE]
    }
    datatable(
      machine_df,
      selection = "single",
      options = list(pageLength = 10),
      rownames = FALSE,
      colnames = c("ID", "Maschine / Cycles")
    )
  })

  output$users_table_admin <- renderDT({
    # Check which columns actually exist
    available_cols <- names(admin_data$users)
    cat("Available user columns:", available_cols, "\n")

    # Select only columns that exist
    display_data <- admin_data$users[, available_cols, drop = FALSE]

    datatable(
      display_data,
      selection = 'single',
      options = list(pageLength = 10),
      rownames = FALSE
    )
  })

  output$genomes_table_admin <- renderDT({
    genomes_df <- admin_data$reference_genomes
    if (nrow(genomes_df) == 0) {
      genomes_df <- data.frame(
        name = character(0),
        genome_size = character(0),
        stringsAsFactors = FALSE
      )
    } else {
      genomes_df <- data.frame(
        name = genomes_df$name,
        genome_size = vapply(
          genomes_df$genome_size_bp,
          format_genome_size_with_bp,
          character(1)
        ),
        stringsAsFactors = FALSE
      )
    }

    datatable(
      genomes_df,
      selection = 'single',
      options = list(pageLength = 10),
      rownames = FALSE,
      colnames = c("Reference Genome Name", "Genome Size")
    )
  })

  output$types_table_admin <- renderDT({
    types_df <- admin_data$types
    if (nrow(types_df) > 0) {
      types_df <- types_df[, c("id", "name"), drop = FALSE]
    }
    datatable(
      types_df,
      selection = 'single',
      options = list(pageLength = 10),
      rownames = FALSE,
      colnames = c("ID", "Sample Type Name")
    )
  })

  output$sequencing_platforms_table_admin <- renderDT({
    platforms_df <- admin_data$sequencing_platforms
    if (nrow(platforms_df) > 0) {
      platforms_df <- platforms_df[, c("id", "name"), drop = FALSE]
    }
    datatable(
      platforms_df,
      selection = 'single',
      options = list(pageLength = 10),
      rownames = FALSE,
      colnames = c("ID", "Platform Name")
    )
  })

  observeEvent(input$announcement_add_btn, {
    if (!isTRUE(user$is_admin)) {
      showNotification("Admin permissions required.", type = "error")
      return()
    }

    req(input$announcement_panel_select)
    announcement_editing_item_id(NULL)

    showModal(modalDialog(
      title = "Add Text Box",
      size = "m",
      footer = tagList(
        modalButton("Cancel"),
        actionButton(
          "save_announcement_item_btn",
          "Save",
          class = "btn-primary"
        )
      ),
      checkboxInput("item_active", "Active", value = TRUE),
      selectInput(
        "item_background_style",
        "Box background",
        choices = announcement_box_background_choices,
        selected = "default"
      ),
      textAreaInput(
        "item_markdown_text",
        "Content (Markdown-lite)",
        value = "",
        rows = 10,
        placeholder = "Example:\n**QC submission**: Everyday **9:00 - 11:00**\n[color=#C62828]Important text[/color]\n- Ask us for a datashare link"
      ),
      tags$small(paste0(
        "Maximum length: ",
        max_announcement_chars,
        " characters. Foreground color: ",
        "[color=#RRGGBB]text[/color]."
      ))
    ))
  })

  observeEvent(input$save_announcement_item_btn, {
    if (!isTRUE(user$is_admin)) {
      showNotification("Admin permissions required.", type = "error")
      return()
    }

    req(input$announcement_panel_select)
    validation_error <- validate_announcement_markdown(input$item_markdown_text)
    if (!is.null(validation_error)) {
      showNotification(validation_error, type = "error")
      return()
    }

    con <- get_db_connection()
    on.exit(dbDisconnect(con))

    panel <- dbGetQuery(
      con,
      "SELECT id FROM announcement_panels WHERE panel_key = ?",
      params = list(input$announcement_panel_select)
    )
    if (nrow(panel) == 0) {
      showNotification("Selected panel does not exist.", type = "error")
      return()
    }

    next_order <- dbGetQuery(
      con,
      "SELECT COALESCE(MAX(display_order), 0) + 1 AS next_order FROM announcement_items WHERE panel_id = ?",
      params = list(panel$id[1])
    )$next_order[1]

    dbExecute(
      con,
      "
      INSERT INTO announcement_items (panel_id, display_order, markdown_text, background_style, is_active, updated_by)
      VALUES (?, ?, ?, ?, ?, ?)
    ",
      params = list(
        panel$id[1],
        as.integer(next_order),
        as.character(input$item_markdown_text),
        normalize_announcement_box_background(input$item_background_style),
        as.integer(isTRUE(input$item_active)),
        user$username %||% "admin"
      )
    )

    removeModal()
    refresh_announcements()
    showNotification("Landing text box added.", type = "message")
  })

  observeEvent(input$announcement_edit_btn, {
    if (!isTRUE(user$is_admin)) {
      showNotification("Admin permissions required.", type = "error")
      return()
    }

    item <- selected_announcement_item()
    if (is.null(item)) {
      showNotification("Please select a text box to edit.", type = "warning")
      return()
    }

    announcement_editing_item_id(item$id[1])

    showModal(modalDialog(
      title = "Edit Text Box",
      size = "m",
      footer = tagList(
        modalButton("Cancel"),
        actionButton(
          "update_announcement_item_btn",
          "Update",
          class = "btn-primary"
        )
      ),
      checkboxInput(
        "item_active",
        "Active",
        value = as.logical(item$is_active[1])
      ),
      selectInput(
        "item_background_style",
        "Box background",
        choices = announcement_box_background_choices,
        selected = normalize_announcement_box_background(
          item$background_style[1]
        )
      ),
      textAreaInput(
        "item_markdown_text",
        "Content (Markdown-lite)",
        value = item$markdown_text[1],
        rows = 10
      ),
      tags$small(paste0(
        "Maximum length: ",
        max_announcement_chars,
        " characters. Foreground color: ",
        "[color=#RRGGBB]text[/color]."
      ))
    ))
  })

  observeEvent(input$update_announcement_item_btn, {
    if (!isTRUE(user$is_admin)) {
      showNotification("Admin permissions required.", type = "error")
      return()
    }

    item_id <- announcement_editing_item_id()
    if (is.null(item_id)) {
      showNotification("No announcement item selected.", type = "error")
      return()
    }

    validation_error <- validate_announcement_markdown(input$item_markdown_text)
    if (!is.null(validation_error)) {
      showNotification(validation_error, type = "error")
      return()
    }

    con <- get_db_connection()
    on.exit(dbDisconnect(con))

    dbExecute(
      con,
      "
      UPDATE announcement_items
      SET markdown_text = ?, background_style = ?, is_active = ?, updated_at = CURRENT_TIMESTAMP, updated_by = ?
      WHERE id = ?
    ",
      params = list(
        as.character(input$item_markdown_text),
        normalize_announcement_box_background(input$item_background_style),
        as.integer(isTRUE(input$item_active)),
        user$username %||% "admin",
        as.integer(item_id)
      )
    )

    announcement_editing_item_id(NULL)
    removeModal()
    refresh_announcements()
    showNotification("Landing text box updated.", type = "message")
  })

  observeEvent(input$announcement_delete_btn, {
    if (!isTRUE(user$is_admin)) {
      showNotification("Admin permissions required.", type = "error")
      return()
    }

    item <- selected_announcement_item()
    if (is.null(item)) {
      showNotification("Please select a text box to delete.", type = "warning")
      return()
    }

    showModal(modalDialog(
      title = "Confirm Delete",
      paste("Delete selected text box (order", item$display_order[1], ")?"),
      footer = tagList(
        modalButton("Cancel"),
        actionButton(
          "confirm_delete_announcement_item_btn",
          "Delete",
          class = "btn-danger"
        )
      )
    ))
  })

  observeEvent(input$confirm_delete_announcement_item_btn, {
    if (!isTRUE(user$is_admin)) {
      showNotification("Admin permissions required.", type = "error")
      return()
    }

    item <- selected_announcement_item()
    if (is.null(item)) {
      showNotification("Please select a text box to delete.", type = "warning")
      return()
    }

    con <- get_db_connection()
    on.exit(dbDisconnect(con))

    dbExecute(
      con,
      "DELETE FROM announcement_items WHERE id = ?",
      params = list(as.integer(item$id[1]))
    )
    normalize_announcement_item_order(
      con,
      panel_id = as.integer(item$panel_id[1])
    )

    removeModal()
    refresh_announcements()
    showNotification("Landing text box deleted.", type = "message")
  })

  observeEvent(input$announcement_move_up_btn, {
    if (!isTRUE(user$is_admin)) {
      showNotification("Admin permissions required.", type = "error")
      return()
    }

    selected_row <- input$announcement_items_table_admin_rows_selected
    items <- announcement_items_current()
    if (length(selected_row) == 0 || nrow(items) == 0) {
      showNotification("Please select a text box to move.", type = "warning")
      return()
    }

    idx <- selected_row[1]
    if (idx <= 1) {
      showNotification(
        "Selected text box is already at the top.",
        type = "message"
      )
      return()
    }

    current_item <- items[idx, , drop = FALSE]
    previous_item <- items[idx - 1, , drop = FALSE]

    con <- get_db_connection()
    on.exit(dbDisconnect(con))

    dbExecute(
      con,
      "
      UPDATE announcement_items SET display_order = ?, updated_at = CURRENT_TIMESTAMP, updated_by = ?
      WHERE id = ?
    ",
      params = list(
        as.integer(previous_item$display_order[1]),
        user$username %||% "admin",
        as.integer(current_item$id[1])
      )
    )
    dbExecute(
      con,
      "
      UPDATE announcement_items SET display_order = ?, updated_at = CURRENT_TIMESTAMP, updated_by = ?
      WHERE id = ?
    ",
      params = list(
        as.integer(current_item$display_order[1]),
        user$username %||% "admin",
        as.integer(previous_item$id[1])
      )
    )

    refresh_announcements()
    showNotification("Text box moved up.", type = "message")
  })

  observeEvent(input$announcement_move_down_btn, {
    if (!isTRUE(user$is_admin)) {
      showNotification("Admin permissions required.", type = "error")
      return()
    }

    selected_row <- input$announcement_items_table_admin_rows_selected
    items <- announcement_items_current()
    if (length(selected_row) == 0 || nrow(items) == 0) {
      showNotification("Please select a text box to move.", type = "warning")
      return()
    }

    idx <- selected_row[1]
    if (idx >= nrow(items)) {
      showNotification(
        "Selected text box is already at the bottom.",
        type = "message"
      )
      return()
    }

    current_item <- items[idx, , drop = FALSE]
    next_item <- items[idx + 1, , drop = FALSE]

    con <- get_db_connection()
    on.exit(dbDisconnect(con))

    dbExecute(
      con,
      "
      UPDATE announcement_items SET display_order = ?, updated_at = CURRENT_TIMESTAMP, updated_by = ?
      WHERE id = ?
    ",
      params = list(
        as.integer(next_item$display_order[1]),
        user$username %||% "admin",
        as.integer(current_item$id[1])
      )
    )
    dbExecute(
      con,
      "
      UPDATE announcement_items SET display_order = ?, updated_at = CURRENT_TIMESTAMP, updated_by = ?
      WHERE id = ?
    ",
      params = list(
        as.integer(current_item$display_order[1]),
        user$username %||% "admin",
        as.integer(next_item$id[1])
      )
    )

    refresh_announcements()
    showNotification("Text box moved down.", type = "message")
  })

  # === ADD NEW ITEMS HANDLERS ===

  # Add new budget holder
  observeEvent(input$add_budget_holder_btn, {
    req(
      input$new_bh_name,
      input$new_bh_surname,
      input$new_bh_cost_center,
      input$new_bh_email
    )

    if (
      input$new_bh_name == "" ||
        input$new_bh_surname == "" ||
        input$new_bh_cost_center == "" ||
        input$new_bh_email == ""
    ) {
      showNotification(
        "Please fill in all budget holder fields",
        type = "error"
      )
      return()
    }

    con <- get_db_connection()
    on.exit(dbDisconnect(con))

    # Check if cost center already exists
    existing_bh <- dbGetQuery(
      con,
      "SELECT id FROM budget_holders WHERE cost_center = ?",
      params = list(input$new_bh_cost_center)
    )

    if (nrow(existing_bh) > 0) {
      showNotification("Cost center already exists", type = "error")
      return()
    }

    # Insert new budget holder
    dbExecute(
      con,
      "
      INSERT INTO budget_holders (name, surname, cost_center, email)
      VALUES (?, ?, ?, ?)
    ",
      params = list(
        input$new_bh_name,
        input$new_bh_surname,
        input$new_bh_cost_center,
        input$new_bh_email
      )
    )

    # Clear form
    updateTextInput(session, "new_bh_name", value = "")
    updateTextInput(session, "new_bh_surname", value = "")
    updateTextInput(session, "new_bh_cost_center", value = "")
    updateTextInput(session, "new_bh_email", value = "")

    # Reload admin data
    load_admin_data()

    showNotification("Budget holder added successfully!", type = "message")
  })

  # Add new sample service type
  observeEvent(input$add_service_type_btn, {
    req(input$new_service_type, input$new_service_kit, input$new_service_cost)

    if (input$new_service_type == "") {
      showNotification("Please enter a sample service type", type = "error")
      return()
    }

    if (input$new_service_type %in% admin_data$service_types$service_type) {
      showNotification(
        "This sample service type already exists",
        type = "error"
      )
      return()
    }

    con <- get_db_connection()
    on.exit(dbDisconnect(con))

    if (archived_duplicate_exists(
      con,
      "service_types",
      "service_type",
      input$new_service_type,
      "sample service type"
    )) return()

    dbExecute(
      con,
      "
      INSERT INTO service_types (service_type, kit, costs_per_sample)
      VALUES (?, ?, ?)
    ",
      params = list(
        input$new_service_type,
        input$new_service_kit,
        input$new_service_cost
      )
    )

    admin_data$service_types <- load_service_types()
    updateTextInput(session, "new_service_type", value = "")
    updateTextInput(session, "new_service_kit", value = "")
    updateNumericInput(session, "new_service_cost", value = 0)
    showNotification(
      "Sample service type added successfully!",
      type = "message"
    )
  })

  # Edit Sample Service Type
  observeEvent(input$edit_service_type_btn, {
    selected_row <- input$service_types_table_admin_rows_selected
    if (length(selected_row) == 0) {
      showNotification(
        "Please select a sample service type to edit",
        type = "warning"
      )
      return()
    }

    service_to_edit <- admin_data$service_types[selected_row, ]

    showModal(modalDialog(
      title = "Edit Sample Service Type",
      size = "m",
      footer = tagList(
        modalButton("Cancel"),
        actionButton(
          "update_service_type_btn",
          "Update Sample Service Type",
          class = "btn-primary"
        )
      ),

      textInput(
        "edit_service_type",
        "Sample Service Type",
        value = service_to_edit$service_type
      ),
      textInput("edit_service_kit", "Kit", value = service_to_edit$kit),
      numericInput(
        "edit_service_cost",
        "Cost per Sample",
        value = service_to_edit$costs_per_sample,
        min = 0
      )
    ))
  })

  # Edit Budget Holder
  observeEvent(input$edit_budget_holder_btn, {
    selected_row <- input$budget_holders_table_admin_rows_selected
    if (length(selected_row) == 0) {
      showNotification(
        "Please select a budget holder to edit",
        type = "warning"
      )
      return()
    }

    bh_to_edit <- admin_data$budget_holders[selected_row, ]

    showModal(modalDialog(
      title = "Edit Budget Holder",
      size = "m",
      footer = tagList(
        modalButton("Cancel"),
        actionButton(
          "update_budget_holder_btn",
          "Update Budget Holder",
          class = "btn-primary"
        )
      ),
      textInput("edit_bh_name", "Name", value = bh_to_edit$name),
      textInput("edit_bh_surname", "Surname", value = bh_to_edit$surname),
      textInput(
        "edit_bh_cost_center",
        "Cost Center",
        value = bh_to_edit$cost_center
      ),
      textInput("edit_bh_email", "Email", value = bh_to_edit$email)
    ))
  })

  observeEvent(input$update_budget_holder_btn, {
    selected_row <- input$budget_holders_table_admin_rows_selected
    if (length(selected_row) == 0) {
      return()
    }

    bh_to_edit <- admin_data$budget_holders[selected_row, ]
    req(
      input$edit_bh_name,
      input$edit_bh_surname,
      input$edit_bh_cost_center,
      input$edit_bh_email
    )

    if (
      trimws(input$edit_bh_name) == "" ||
        trimws(input$edit_bh_surname) == "" ||
        trimws(input$edit_bh_cost_center) == "" ||
        trimws(input$edit_bh_email) == ""
    ) {
      showNotification(
        "Please fill in all budget holder fields",
        type = "error"
      )
      return()
    }

    con <- get_db_connection()
    on.exit(dbDisconnect(con))

    existing_cc <- dbGetQuery(
      con,
      "SELECT id FROM budget_holders WHERE cost_center = ? AND id != ?",
      params = list(trimws(input$edit_bh_cost_center), bh_to_edit$id)
    )
    if (nrow(existing_cc) > 0) {
      showNotification("Cost center already exists", type = "error")
      return()
    }

    dbExecute(
      con,
      "
      UPDATE budget_holders
      SET name = ?, surname = ?, cost_center = ?, email = ?
      WHERE id = ?
    ",
      params = list(
        trimws(input$edit_bh_name),
        trimws(input$edit_bh_surname),
        trimws(input$edit_bh_cost_center),
        trimws(input$edit_bh_email),
        bh_to_edit$id
      )
    )

    removeModal()
    admin_data$budget_holders <- load_budget_holders()
    showNotification("Budget holder updated successfully!", type = "message")
  })

  # Edit Reference Genome
  observeEvent(input$edit_genome_btn, {
    selected_row <- input$genomes_table_admin_rows_selected
    if (length(selected_row) == 0) {
      showNotification(
        "Please select a reference genome to edit",
        type = "warning"
      )
      return()
    }

    genome_to_edit <- admin_data$reference_genomes[selected_row, , drop = FALSE]
    old_name <- genome_to_edit$name[[1]]
    existing_size_bp <- normalize_genome_size_bp(genome_to_edit$genome_size_bp[[
      1
    ]])
    existing_size_unit <- preferred_genome_size_unit(existing_size_bp)
    existing_size_value <- if (is.na(existing_size_bp)) {
      NA_real_
    } else {
      convert_bp_to_genome_size_unit(existing_size_bp, existing_size_unit)
    }

    showModal(modalDialog(
      title = "Edit Reference Genome",
      size = "l",
      footer = tagList(
        modalButton("Cancel"),
        actionButton(
          "update_genome_btn",
          "Update Genome",
          class = "btn-primary"
        )
      ),
      textInput("edit_genome_name", "Genome Name", value = old_name),
      fluidRow(
        column(
          8,
          numericInput(
            "edit_genome_size_value",
            "Genome Size",
            value = existing_size_value,
            min = 0,
            step = 0.1
          )
        ),
        column(
          4,
          selectInput(
            "edit_genome_size_unit",
            "Unit",
            choices = c("bp", "Mb", "Gb"),
            selected = existing_size_unit
          )
        )
      ),
      div(
        style = "font-size: 11px;",
        helpText(
          "Optional. Leave blank when the genome size is unknown or not applicable."
        )
      )
    ))
  })

  observeEvent(input$update_genome_btn, {
    selected_row <- input$genomes_table_admin_rows_selected
    if (length(selected_row) == 0) {
      return()
    }

    genome_to_edit <- admin_data$reference_genomes[selected_row, , drop = FALSE]
    old_name <- genome_to_edit$name[[1]]
    req(input$edit_genome_name)
    new_name <- trimws(input$edit_genome_name)
    parsed_genome_size <- parse_optional_genome_size_input(
      input$edit_genome_size_value,
      input$edit_genome_size_unit
    )

    if (new_name == "") {
      showNotification("Please enter a genome name", type = "error")
      return()
    }
    if (!parsed_genome_size$valid) {
      showNotification(parsed_genome_size$error, type = "error")
      return()
    }
    if (reference_genome_name_exists(new_name, exclude_name = old_name)) {
      showNotification("This genome already exists", type = "error")
      return()
    }

    con <- get_db_connection()
    on.exit(dbDisconnect(con))

    dbExecute(
      con,
      "UPDATE reference_genomes SET name = ?, genome_size_bp = ? WHERE name = ?",
      params = list(new_name, parsed_genome_size$value, old_name)
    )

    removeModal()
    admin_data$reference_genomes <- load_reference_genomes()
    showNotification("Reference genome updated successfully!", type = "message")
  })

  # Edit Sample Type
  observeEvent(input$edit_type_btn, {
    selected_row <- input$types_table_admin_rows_selected
    if (length(selected_row) == 0) {
      showNotification("Please select a sample type to edit", type = "warning")
      return()
    }

    type_to_edit <- admin_data$types[selected_row, ]

    showModal(modalDialog(
      title = "Edit Sample Type",
      size = "m",
      footer = tagList(
        modalButton("Cancel"),
        actionButton(
          "update_type_btn",
          "Update Sample Type",
          class = "btn-primary"
        )
      ),
      textInput("edit_type_name", "Sample Type Name", value = type_to_edit$name)
    ))
  })

  observeEvent(input$update_type_btn, {
    selected_row <- input$types_table_admin_rows_selected
    if (length(selected_row) == 0) {
      return()
    }

    type_to_edit <- admin_data$types[selected_row, ]
    req(input$edit_type_name)
    new_name <- trimws(input$edit_type_name)

    if (new_name == "") {
      showNotification("Please enter a sample type name", type = "error")
      return()
    }
    if (new_name %in% admin_data$types$name && new_name != type_to_edit$name) {
      showNotification("This type already exists", type = "error")
      return()
    }

    con <- get_db_connection()
    on.exit(dbDisconnect(con))
    dbExecute(
      con,
      "UPDATE types SET name = ? WHERE id = ?",
      params = list(new_name, type_to_edit$id)
    )

    removeModal()
    admin_data$types <- load_types()
    showNotification("Sample type updated successfully!", type = "message")
  })

  # Edit Sequencing Platform
  observeEvent(input$edit_sequencing_platform_btn, {
    selected_row <- input$sequencing_platforms_table_admin_rows_selected
    if (length(selected_row) == 0) {
      showNotification("Please select a platform to edit", type = "warning")
      return()
    }

    plat_to_edit <- admin_data$sequencing_platforms[selected_row, ]

    showModal(modalDialog(
      title = "Edit Sequencing Platform",
      size = "m",
      footer = tagList(
        modalButton("Cancel"),
        actionButton(
          "update_sequencing_platform_update_btn",
          "Update Platform",
          class = "btn-primary"
        )
      ),
      textInput(
        "edit_sequencing_platform_name2",
        "Platform Name",
        value = plat_to_edit$name
      )
    ))
  })

  observeEvent(input$update_sequencing_platform_update_btn, {
    selected_row <- input$sequencing_platforms_table_admin_rows_selected
    if (length(selected_row) == 0) {
      return()
    }

    plat_to_edit <- admin_data$sequencing_platforms[selected_row, ]
    req(input$edit_sequencing_platform_name2)
    new_name <- trimws(input$edit_sequencing_platform_name2)

    if (new_name == "") {
      showNotification("Please enter a platform name", type = "error")
      return()
    }
    if (
      new_name %in%
        admin_data$sequencing_platforms$name &&
        new_name != plat_to_edit$name
    ) {
      showNotification("This platform already exists", type = "error")
      return()
    }

    con <- get_db_connection()
    on.exit(dbDisconnect(con))
    dbExecute(
      con,
      "UPDATE sequencing_platforms SET name = ? WHERE id = ?",
      params = list(new_name, plat_to_edit$id)
    )

    removeModal()
    admin_data$sequencing_platforms <- load_sequencing_platforms()
    showNotification("Platform updated successfully!", type = "message")
  })

  # Update Sample Service Type
  observeEvent(input$update_service_type_btn, {
    selected_row <- input$service_types_table_admin_rows_selected
    service_to_edit <- admin_data$service_types[selected_row, ]

    con <- get_db_connection()
    on.exit(dbDisconnect(con))

    dbExecute(
      con,
      "
    UPDATE service_types 
    SET service_type = ?, kit = ?, costs_per_sample = ?
    WHERE id = ?
  ",
      params = list(
        input$edit_service_type,
        input$edit_service_kit,
        input$edit_service_cost,
        service_to_edit$id
      )
    )

    removeModal()
    admin_data$service_types <- load_service_types()
    showNotification(
      "Sample service type updated successfully!",
      type = "message"
    )
  })
  # Add new sequencing depth
  observeEvent(input$add_sequencing_depth_btn, {
    req(input$new_depth_description)

    if (input$new_depth_description == "") {
      showNotification("Please enter a depth description", type = "error")
      return()
    }

    if (
      input$new_depth_description %in%
        admin_data$sequencing_depths$depth_description
    ) {
      showNotification("This sequencing depth already exists", type = "error")
      return()
    }

    con <- get_db_connection()
    on.exit(dbDisconnect(con))

    if (archived_duplicate_exists(
      con,
      "sequencing_depths",
      "depth_description",
      input$new_depth_description,
      "sequencing depth"
    )) return()

    dbExecute(
      con,
      "
      INSERT INTO sequencing_depths (depth_description, cost_upto_150_cycles, cost_upto_300_cycles)
      VALUES (?, ?, ?)
    ",
      params = list(
        input$new_depth_description,
        ifelse(is.na(input$new_depth_cost_150), NULL, input$new_depth_cost_150),
        ifelse(is.na(input$new_depth_cost_300), NULL, input$new_depth_cost_300)
      )
    )

    admin_data$sequencing_depths <- load_sequencing_depths()
    updateTextInput(session, "new_depth_description", value = "")
    updateNumericInput(session, "new_depth_cost_150", value = 0)
    updateNumericInput(session, "new_depth_cost_300", value = 0)
    showNotification("Sequencing depth added successfully!", type = "message")
  })

  # Edit Sequencing Depth
  observeEvent(input$edit_sequencing_depth_btn, {
    selected_row <- input$sequencing_depths_table_admin_rows_selected
    if (length(selected_row) == 0) {
      showNotification(
        "Please select a sequencing depth to edit",
        type = "warning"
      )
      return()
    }

    depth_to_edit <- admin_data$sequencing_depths[selected_row, ]

    showModal(modalDialog(
      title = "Edit Sequencing Depth",
      size = "m",
      footer = tagList(
        modalButton("Cancel"),
        actionButton(
          "update_sequencing_depth_btn",
          "Update Depth",
          class = "btn-primary"
        )
      ),

      textInput(
        "edit_depth_description",
        "Depth Description",
        value = depth_to_edit$depth_description
      ),
      numericInput(
        "edit_depth_cost_150",
        "Cost up to 150 cycles",
        value = depth_to_edit$cost_upto_150_cycles,
        min = 0
      ),
      numericInput(
        "edit_depth_cost_300",
        "Cost up to 300 cycles",
        value = depth_to_edit$cost_upto_300_cycles,
        min = 0
      )
    ))
  })

  # Update Sequencing Depth
  observeEvent(input$update_sequencing_depth_btn, {
    selected_row <- input$sequencing_depths_table_admin_rows_selected
    depth_to_edit <- admin_data$sequencing_depths[selected_row, ]

    con <- get_db_connection()
    on.exit(dbDisconnect(con))

    dbExecute(
      con,
      "
    UPDATE sequencing_depths 
    SET depth_description = ?, cost_upto_150_cycles = ?, cost_upto_300_cycles = ?
    WHERE id = ?
  ",
      params = list(
        input$edit_depth_description,
        ifelse(
          is.na(input$edit_depth_cost_150),
          NULL,
          input$edit_depth_cost_150
        ),
        ifelse(
          is.na(input$edit_depth_cost_300),
          NULL,
          input$edit_depth_cost_300
        ),
        depth_to_edit$id
      )
    )

    removeModal()
    admin_data$sequencing_depths <- load_sequencing_depths()
    showNotification("Sequencing depth updated successfully!", type = "message")
  })

  # Add new sequencing cycles
  observeEvent(input$add_sequencing_cycles_btn, {
    req(input$new_cycles_description)

    if (input$new_cycles_description == "") {
      showNotification("Please enter a cycles description", type = "error")
      return()
    }

    if (
      input$new_cycles_description %in%
        admin_data$sequencing_cycles$cycles_description
    ) {
      showNotification("This sequencing cycle already exists", type = "error")
      return()
    }

    con <- get_db_connection()
    on.exit(dbDisconnect(con))

    if (archived_duplicate_exists(
      con,
      "sequencing_cycles",
      "cycles_description",
      input$new_cycles_description,
      "sequencing cycle"
    )) return()

    dbExecute(
      con,
      "
      INSERT INTO sequencing_cycles (cycles_description, pricing_mode)
      VALUES (?, ?)
    ",
      params = list(
        trimws(input$new_cycles_description),
        input$new_cycles_pricing_mode %||% "additional"
      )
    )

    admin_data$sequencing_cycles <- load_sequencing_cycles()
    updateTextInput(session, "new_cycles_description", value = "")
    updateSelectInput(
      session,
      "new_cycles_pricing_mode",
      selected = "additional"
    )
    showNotification("Sequencing cycles added successfully!", type = "message")
  })

  observeEvent(input$add_machine_cycles_btn, {
    new_label <- trimws(to_scalar_text(input$new_machine_cycles_label, ""))
    if (!nzchar(new_label)) {
      showNotification(
        "Please enter a Maschine / Cycles option",
        type = "error"
      )
      return()
    }

    existing_labels <- tolower(trimws(
      as.character(admin_data$machine_cycles_options$label)
    ))
    if (tolower(new_label) %in% existing_labels) {
      showNotification("This option already exists", type = "error")
      return()
    }

    con <- get_db_connection()
    on.exit(dbDisconnect(con))
    if (archived_duplicate_exists(
      con,
      "machine_cycles_options",
      "label",
      new_label,
      "Maschine / Cycles option"
    )) return()
    dbExecute(
      con,
      "INSERT INTO machine_cycles_options (label) VALUES (?)",
      params = list(new_label)
    )

    admin_data$machine_cycles_options <- load_machine_cycles_options()
    updateTextInput(session, "new_machine_cycles_label", value = "")
    showNotification("Maschine / Cycles option added", type = "message")
  })

  # Add new user (admin)
  observeEvent(input$add_user_admin_btn, {
    req(input$new_user_username, input$new_user_email, input$new_user_password)

    if (input$new_user_password != input$new_user_confirm_password) {
      showNotification("Passwords do not match", type = "error")
      return()
    }

    if (nchar(input$new_user_password) < 6) {
      showNotification("Password must be at least 6 characters", type = "error")
      return()
    }

    con <- get_db_connection()
    on.exit(dbDisconnect(con))

    existing_user <- dbGetQuery(
      con,
      "SELECT id FROM users WHERE username = ?",
      params = list(input$new_user_username)
    )

    if (nrow(existing_user) > 0) {
      showNotification("Username already exists", type = "error")
      return()
    }

    dbExecute(
      con,
      "
      INSERT INTO users (username, password, email, is_admin)
      VALUES (?, ?, ?, ?)
    ",
      params = list(
        input$new_user_username,
        digest(input$new_user_password),
        input$new_user_email,
        as.integer(input$new_user_admin)
      )
    )

    updateTextInput(session, "new_user_username", value = "")
    updateTextInput(session, "new_user_email", value = "")
    updateTextInput(session, "new_user_password", value = "")
    updateTextInput(session, "new_user_confirm_password", value = "")
    updateCheckboxInput(session, "new_user_admin", value = FALSE)

    load_admin_data()
    showNotification("User added successfully!", type = "message")
  })

  # Edit user
  observeEvent(input$edit_user_admin_btn, {
    selected_row <- input$users_table_admin_rows_selected
    if (length(selected_row) == 0) {
      showNotification("Please select a user to edit", type = "warning")
      return()
    }

    user_to_edit <- admin_data$users[selected_row, , drop = FALSE]
    full_name_value <- if ("full_name" %in% names(user_to_edit)) {
      to_scalar_text(user_to_edit$full_name, user_to_edit$username)
    } else {
      to_scalar_text(user_to_edit$username, "")
    }

    showModal(modalDialog(
      title = paste("Edit User:", to_scalar_text(user_to_edit$username, "")),
      size = "m",
      footer = tagList(
        modalButton("Cancel"),
        actionButton(
          "update_user_admin_btn",
          "Update User",
          class = "btn-primary"
        )
      ),
      shinyjs::disabled(
        textInput(
          "edit_user_username",
          "Username",
          value = to_scalar_text(user_to_edit$username, "")
        )
      ),
      tags$small("Username cannot be changed here."),
      textInput("edit_user_full_name", "Full Name", value = full_name_value),
      textInput(
        "edit_user_email",
        "Email *",
        value = to_scalar_text(user_to_edit$email, "")
      ),
      textInput(
        "edit_user_phone",
        "Phone",
        value = to_scalar_text(user_to_edit$phone, "")
      ),
      textInput(
        "edit_user_research_group",
        "Research Group",
        value = to_scalar_text(user_to_edit$research_group, "")
      ),
      checkboxInput(
        "edit_user_admin",
        "Administrator",
        value = isTRUE(as.logical(user_to_edit$is_admin[[1]]))
      ),
      passwordInput(
        "edit_user_password",
        "New Password (optional)",
        placeholder = "Leave blank to keep the current password"
      ),
      passwordInput(
        "edit_user_confirm_password",
        "Confirm New Password",
        placeholder = "Re-enter the new password"
      )
    ))
  })

  observeEvent(input$update_user_admin_btn, {
    selected_row <- input$users_table_admin_rows_selected
    if (length(selected_row) == 0) {
      return()
    }

    user_to_edit <- admin_data$users[selected_row, , drop = FALSE]
    email_value <- trimws(input$edit_user_email %||% "")

    if (email_value == "") {
      showNotification("Email is required", type = "error")
      return()
    }

    if (
      identical(
        to_scalar_text(user_to_edit$username, ""),
        to_scalar_text(user$username, "")
      ) &&
        !isTRUE(input$edit_user_admin)
    ) {
      showNotification(
        "You cannot remove your own administrator access",
        type = "error"
      )
      return()
    }

    new_password <- input$edit_user_password %||% ""
    confirm_password <- input$edit_user_confirm_password %||% ""

    if (nzchar(new_password) || nzchar(confirm_password)) {
      if (new_password != confirm_password) {
        showNotification("Passwords do not match", type = "error")
        return()
      }

      if (nchar(new_password) < 6) {
        showNotification(
          "Password must be at least 6 characters",
          type = "error"
        )
        return()
      }
    }

    full_name_value <- trimws(input$edit_user_full_name %||% "")
    if (full_name_value == "") {
      full_name_value <- to_scalar_text(user_to_edit$username, "")
    }

    con <- get_db_connection()
    on.exit(dbDisconnect(con))

    if (users_has_full_name(con)) {
      if (nzchar(new_password)) {
        dbExecute(
          con,
          "
          UPDATE users
          SET full_name = ?, email = ?, phone = ?, research_group = ?, is_admin = ?, password = ?
          WHERE id = ?
        ",
          params = list(
            full_name_value,
            email_value,
            trimws(input$edit_user_phone %||% ""),
            trimws(input$edit_user_research_group %||% ""),
            as.integer(isTRUE(input$edit_user_admin)),
            digest(new_password),
            user_to_edit$id[[1]]
          )
        )
      } else {
        dbExecute(
          con,
          "
          UPDATE users
          SET full_name = ?, email = ?, phone = ?, research_group = ?, is_admin = ?
          WHERE id = ?
        ",
          params = list(
            full_name_value,
            email_value,
            trimws(input$edit_user_phone %||% ""),
            trimws(input$edit_user_research_group %||% ""),
            as.integer(isTRUE(input$edit_user_admin)),
            user_to_edit$id[[1]]
          )
        )
      }
    } else {
      if (nzchar(new_password)) {
        dbExecute(
          con,
          "
          UPDATE users
          SET email = ?, phone = ?, research_group = ?, is_admin = ?, password = ?
          WHERE id = ?
        ",
          params = list(
            email_value,
            trimws(input$edit_user_phone %||% ""),
            trimws(input$edit_user_research_group %||% ""),
            as.integer(isTRUE(input$edit_user_admin)),
            digest(new_password),
            user_to_edit$id[[1]]
          )
        )
      } else {
        dbExecute(
          con,
          "
          UPDATE users
          SET email = ?, phone = ?, research_group = ?, is_admin = ?
          WHERE id = ?
        ",
          params = list(
            email_value,
            trimws(input$edit_user_phone %||% ""),
            trimws(input$edit_user_research_group %||% ""),
            as.integer(isTRUE(input$edit_user_admin)),
            user_to_edit$id[[1]]
          )
        )
      }
    }

    if (
      identical(
        to_scalar_text(user_to_edit$username, ""),
        to_scalar_text(user$username, "")
      )
    ) {
      user$full_name <- full_name_value
      user$is_admin <- isTRUE(input$edit_user_admin)
    }

    removeModal()
    load_admin_data()
    showNotification("User updated successfully!", type = "message")
  })

  # Add new reference genome
  observeEvent(input$add_genome_btn, {
    req(input$new_genome_name)
    new_name <- trimws(input$new_genome_name)
    parsed_genome_size <- parse_optional_genome_size_input(
      input$new_genome_size_value,
      input$new_genome_size_unit
    )

    if (new_name == "") {
      showNotification("Please enter a genome name", type = "error")
      return()
    }

    if (!parsed_genome_size$valid) {
      showNotification(parsed_genome_size$error, type = "error")
      return()
    }

    if (reference_genome_name_exists(new_name)) {
      showNotification("This genome already exists", type = "error")
      return()
    }

    con <- get_db_connection()
    on.exit(dbDisconnect(con))

    if (archived_duplicate_exists(
      con,
      "reference_genomes",
      "name",
      new_name,
      "reference genome"
    )) return()

    dbExecute(
      con,
      "
      INSERT INTO reference_genomes (name, genome_size_bp)
      VALUES (?, ?)
    ",
      params = list(new_name, parsed_genome_size$value)
    )

    admin_data$reference_genomes <- load_reference_genomes()
    updateTextInput(session, "new_genome_name", value = "")
    updateNumericInput(session, "new_genome_size_value", value = NA)
    updateSelectInput(session, "new_genome_size_unit", selected = "Mb")
    showNotification("Reference genome added successfully!", type = "message")
  })

  # Add new type
  observeEvent(input$add_type_btn, {
    req(input$new_type_name)

    if (input$new_type_name == "") {
      showNotification("Please enter a sample type name", type = "error")
      return()
    }

    if (input$new_type_name %in% admin_data$types$name) {
      showNotification("This type already exists", type = "error")
      return()
    }

    con <- get_db_connection()
    on.exit(dbDisconnect(con))

    if (archived_duplicate_exists(
      con,
      "types",
      "name",
      input$new_type_name,
      "sample type"
    )) return()

    dbExecute(
      con,
      "INSERT INTO types (name) VALUES (?)",
      params = list(input$new_type_name)
    )
    admin_data$types <- load_types()
    updateTextInput(session, "new_type_name", value = "")
    showNotification("Sample type added successfully!", type = "message")
  })

  # Add new sequencing platform
  observeEvent(input$add_sequencing_platform_btn, {
    req(input$new_sequencing_platform_name)

    if (input$new_sequencing_platform_name == "") {
      showNotification(
        "Please enter a sequencing platform name",
        type = "error"
      )
      return()
    }

    if (
      input$new_sequencing_platform_name %in%
        admin_data$sequencing_platforms$name
    ) {
      showNotification("This platform already exists", type = "error")
      return()
    }

    con <- get_db_connection()
    on.exit(dbDisconnect(con))

    if (archived_duplicate_exists(
      con,
      "sequencing_platforms",
      "name",
      input$new_sequencing_platform_name,
      "sequencing platform"
    )) return()

    dbExecute(
      con,
      "INSERT INTO sequencing_platforms (name) VALUES (?)",
      params = list(input$new_sequencing_platform_name)
    )
    admin_data$sequencing_platforms <- load_sequencing_platforms()
    updateTextInput(session, "new_sequencing_platform_name", value = "")
    showNotification(
      "Sequencing platform added successfully!",
      type = "message"
    )
  })

  # === ARCHIVE HANDLERS ===

  # Archive budget holder
  observeEvent(input$delete_budget_holder_btn, {
    selected_row <- input$budget_holders_table_admin_rows_selected
    if (length(selected_row) == 0) {
      showNotification(
        "Please select a budget holder to archive",
        type = "warning"
      )
      return()
    }

    bh_to_delete <- admin_data$budget_holders[selected_row, ]

    showModal(modalDialog(
      title = "Confirm Archive",
      paste(
        "Archive this budget holder so it is hidden from new projects:",
        bh_to_delete$name,
        bh_to_delete$surname,
        "?"
      ),
      footer = tagList(
        modalButton("Cancel"),
        actionButton(
          "confirm_delete_budget_holder_btn",
          "Archive",
          class = "btn-warning"
        )
      )
    ))
  })

  observeEvent(input$confirm_delete_budget_holder_btn, {
    selected_row <- input$budget_holders_table_admin_rows_selected
    bh_to_delete <- admin_data$budget_holders[selected_row, ]

    con <- get_db_connection()
    on.exit(dbDisconnect(con))

    archive_lookup_record(con, "budget_holders", bh_to_delete$id[[1]])

    removeModal()
    load_admin_data()
    showNotification("Budget holder archived successfully!", type = "message")
  })

  # Archive sample service type
  observeEvent(input$delete_service_type_btn, {
    selected_row <- input$service_types_table_admin_rows_selected
    if (length(selected_row) == 0) {
      showNotification(
        "Please select a sample service type to archive",
        type = "warning"
      )
      return()
    }

    service_to_delete <- admin_data$service_types[selected_row, "service_type"]

    showModal(modalDialog(
      title = "Confirm Archive",
      paste(
        "Archive this sample service type so it is hidden from new projects:",
        service_to_delete,
        "?"
      ),
      footer = tagList(
        modalButton("Cancel"),
        actionButton(
          "confirm_delete_service_type_btn",
          "Archive",
          class = "btn-warning"
        )
      )
    ))
  })

  observeEvent(input$confirm_delete_service_type_btn, {
    selected_row <- input$service_types_table_admin_rows_selected
    service_to_delete <- admin_data$service_types[selected_row, , drop = FALSE]

    con <- get_db_connection()
    on.exit(dbDisconnect(con))

    archive_lookup_record(con, "service_types", service_to_delete$id[[1]])

    removeModal()
    admin_data$service_types <- load_service_types()
    showNotification(
      "Sample service type archived successfully!",
      type = "message"
    )
  })

  # Archive sequencing depth
  observeEvent(input$delete_sequencing_depth_btn, {
    selected_row <- input$sequencing_depths_table_admin_rows_selected
    if (length(selected_row) == 0) {
      showNotification(
        "Please select a sequencing depth to archive",
        type = "warning"
      )
      return()
    }

    depth_to_delete <- admin_data$sequencing_depths[
      selected_row,
      "depth_description"
    ]

    showModal(modalDialog(
      title = "Confirm Archive",
      paste(
        "Archive this sequencing depth so it is hidden from new projects:",
        depth_to_delete,
        "?"
      ),
      footer = tagList(
        modalButton("Cancel"),
        actionButton(
          "confirm_delete_sequencing_depth_btn",
          "Archive",
          class = "btn-warning"
        )
      )
    ))
  })

  observeEvent(input$confirm_delete_sequencing_depth_btn, {
    selected_row <- input$sequencing_depths_table_admin_rows_selected
    depth_to_delete <- admin_data$sequencing_depths[selected_row, , drop = FALSE]

    con <- get_db_connection()
    on.exit(dbDisconnect(con))

    archive_lookup_record(con, "sequencing_depths", depth_to_delete$id[[1]])

    removeModal()
    admin_data$sequencing_depths <- load_sequencing_depths()
    showNotification("Sequencing depth archived successfully!", type = "message")
  })

  # Archive sequencing cycles
  observeEvent(input$delete_sequencing_cycles_btn, {
    selected_row <- input$sequencing_cycles_table_admin_rows_selected
    if (length(selected_row) == 0) {
      showNotification(
        "Please select a sequencing cycle to archive",
        type = "warning"
      )
      return()
    }

    cycles_to_delete <- admin_data$sequencing_cycles[
      selected_row,
      "cycles_description"
    ]

    showModal(modalDialog(
      title = "Confirm Archive",
      paste(
        "Archive this sequencing cycle so it is hidden from new projects:",
        cycles_to_delete,
        "?"
      ),
      footer = tagList(
        modalButton("Cancel"),
        actionButton(
          "confirm_delete_sequencing_cycles_btn",
          "Archive",
          class = "btn-warning"
        )
      )
    ))
  })

  observeEvent(input$confirm_delete_sequencing_cycles_btn, {
    selected_row <- input$sequencing_cycles_table_admin_rows_selected
    cycle_to_delete <- admin_data$sequencing_cycles[
      selected_row,
      ,
      drop = FALSE
    ]
    cycles_to_delete <- as.character(cycle_to_delete$cycles_description[[1]])
    cycle_id_to_delete <- as.integer(cycle_to_delete$id[[1]])

    con <- get_db_connection()
    on.exit(dbDisconnect(con))

    projects_using <- dbGetQuery(
      con,
      "SELECT COUNT(*) AS n FROM projects WHERE sequencing_cycles_id = ?",
      params = list(cycle_id_to_delete)
    )$n[[1]]

    replacement_id <- NA_integer_
    if (projects_using > 0 && cycles_to_delete %in% names(legacy_machine_cycles_map)) {
      replacement <- dbGetQuery(
        con,
        "
        SELECT id
        FROM sequencing_cycles
        WHERE pricing_mode = 'upto_150' AND is_active = 1 AND id <> ?
        ORDER BY CASE
          WHEN cycles_description = 'upto 100/150 cycles (2x60 or 2x 75)' THEN 0
          ELSE 1
        END, id
        LIMIT 1
        ",
        params = list(cycle_id_to_delete)
      )
      if (nrow(replacement) == 0) {
        showNotification(
          "Create an active 'Up to 150 cycles' pricing option before archiving this legacy entry.",
          type = "error",
          duration = 10
        )
        return()
      }
      replacement_id <- as.integer(replacement$id[[1]])
    }

    archive_result <- tryCatch(
      {
        dbWithTransaction(con, {
          if (!is.na(replacement_id)) {
            dbExecute(
              con,
              "
              UPDATE projects
              SET machine_cycles = CASE
                    WHEN machine_cycles IS NULL OR trim(machine_cycles) = '' THEN ?
                    ELSE machine_cycles
                  END,
                  sequencing_cycles_id = ?
              WHERE sequencing_cycles_id = ?
              ",
              params = list(
                unname(legacy_machine_cycles_map[[cycles_to_delete]]),
                replacement_id,
                cycle_id_to_delete
              )
            )
          }
          archive_lookup_record(con, "sequencing_cycles", cycle_id_to_delete)
        })
        TRUE
      },
      error = function(e) {
        showNotification(
          paste("Could not archive the cycle option:", conditionMessage(e)),
          type = "error",
          duration = 10
        )
        FALSE
      }
    )
    if (!isTRUE(archive_result)) {
      return()
    }

    removeModal()
    admin_data$sequencing_cycles <- load_sequencing_cycles()
    load_projects()
    showNotification(
      "Sequencing cycles archived successfully!",
      type = "message"
    )
  })

  observeEvent(input$delete_machine_cycles_btn, {
    selected_row <- input$machine_cycles_table_admin_rows_selected
    if (length(selected_row) == 0) {
      showNotification("Please select an option to archive", type = "warning")
      return()
    }

    option_to_delete <- admin_data$machine_cycles_options[
      selected_row[1],
      ,
      drop = FALSE
    ]
    showModal(modalDialog(
      title = "Confirm Archive",
      paste0(
        "Archive '",
        option_to_delete$label[[1]],
        "' from future dropdown choices? Existing project values will be preserved."
      ),
      footer = tagList(
        modalButton("Cancel"),
        actionButton(
          "confirm_delete_machine_cycles_btn",
          "Archive",
          class = "btn-warning"
        )
      )
    ))
  })

  observeEvent(input$confirm_delete_machine_cycles_btn, {
    selected_row <- input$machine_cycles_table_admin_rows_selected
    req(length(selected_row) > 0)
    option_to_delete <- admin_data$machine_cycles_options[
      selected_row[1],
      ,
      drop = FALSE
    ]

    con <- get_db_connection()
    on.exit(dbDisconnect(con))
    archive_lookup_record(
      con,
      "machine_cycles_options",
      option_to_delete$id[[1]]
    )

    removeModal()
    admin_data$machine_cycles_options <- load_machine_cycles_options()
    showNotification(
      "Option archived; existing project values were preserved.",
      type = "message"
    )
  })

  # Archive user
  observeEvent(input$delete_user_admin_btn, {
    selected_row <- input$users_table_admin_rows_selected
    if (length(selected_row) == 0) {
      showNotification("Please select a user to archive", type = "warning")
      return()
    }

    user_to_delete <- admin_data$users[selected_row, ]

    if (user_to_delete$username == user$username) {
      showNotification("You cannot archive your own account", type = "error")
      return()
    }

    showModal(modalDialog(
      title = "Confirm Archive",
      paste(
        "Archive this user and prevent future logins:",
        user_to_delete$username,
        "?"
      ),
      footer = tagList(
        modalButton("Cancel"),
        actionButton("confirm_delete_user_btn", "Archive", class = "btn-warning")
      )
    ))
  })

  observeEvent(input$confirm_delete_user_btn, {
    selected_row <- input$users_table_admin_rows_selected
    user_to_delete <- admin_data$users[selected_row, ]

    con <- get_db_connection()
    on.exit(dbDisconnect(con))

    if (identical(as.integer(user_to_delete$id[[1]]), as.integer(user$user_id))) {
      showNotification("You cannot archive your own account", type = "error")
      return()
    }
    if (isTRUE(as.logical(user_to_delete$is_admin[[1]]))) {
      active_admins <- dbGetQuery(
        con,
        "SELECT COUNT(*) AS n FROM users WHERE is_admin = 1 AND is_active = 1 AND id <> ?",
        params = list(user_to_delete$id[[1]])
      )$n[[1]]
      if (active_admins == 0) {
        showNotification("At least one active administrator is required", type = "error")
        return()
      }
    }
    archive_lookup_record(con, "users", user_to_delete$id[[1]])

    removeModal()
    load_admin_data()
    showNotification("User archived successfully!", type = "message")
  })

  # Archive reference genome
  observeEvent(input$delete_genome_btn, {
    selected_row <- input$genomes_table_admin_rows_selected
    if (length(selected_row) == 0) {
      showNotification(
        "Please select a reference genome to archive",
        type = "warning"
      )
      return()
    }

    genome_to_delete <- admin_data$reference_genomes$name[selected_row]

    showModal(modalDialog(
      title = "Confirm Archive",
      paste(
        "Archive this reference genome so it is hidden from new projects:",
        genome_to_delete,
        "?"
      ),
      footer = tagList(
        modalButton("Cancel"),
        actionButton(
          "confirm_delete_genome_btn",
          "Archive",
          class = "btn-warning"
        )
      )
    ))
  })

  observeEvent(input$confirm_delete_genome_btn, {
    selected_row <- input$genomes_table_admin_rows_selected
    genome_to_delete <- admin_data$reference_genomes[selected_row, , drop = FALSE]

    con <- get_db_connection()
    on.exit(dbDisconnect(con))

    archive_lookup_record(con, "reference_genomes", genome_to_delete$id[[1]])

    removeModal()
    admin_data$reference_genomes <- load_reference_genomes()
    showNotification("Reference genome archived successfully!", type = "message")
  })

  # Archive type
  observeEvent(input$delete_type_btn, {
    selected_row <- input$types_table_admin_rows_selected
    if (length(selected_row) == 0) {
      showNotification(
        "Please select a sample type to archive",
        type = "warning"
      )
      return()
    }

    type_to_delete <- admin_data$types[selected_row, "name"]

    showModal(modalDialog(
      title = "Confirm Archive",
      paste(
        "Archive this sample type so it is hidden from new projects:",
        type_to_delete,
        "?"
      ),
      footer = tagList(
        modalButton("Cancel"),
        actionButton("confirm_delete_type_btn", "Archive", class = "btn-warning")
      )
    ))
  })

  observeEvent(input$confirm_delete_type_btn, {
    selected_row <- input$types_table_admin_rows_selected
    type_to_delete <- admin_data$types[selected_row, , drop = FALSE]

    con <- get_db_connection()
    on.exit(dbDisconnect(con))

    archive_lookup_record(con, "types", type_to_delete$id[[1]])

    removeModal()
    admin_data$types <- load_types()
    showNotification("Sample type archived successfully!", type = "message")
  })

  # Archive sequencing platform
  observeEvent(input$delete_sequencing_platform_btn, {
    selected_row <- input$sequencing_platforms_table_admin_rows_selected
    if (length(selected_row) == 0) {
      showNotification(
        "Please select a sequencing platform to archive",
        type = "warning"
      )
      return()
    }

    platform_to_delete <- admin_data$sequencing_platforms[selected_row, "name"]

    showModal(modalDialog(
      title = "Confirm Archive",
      paste(
        "Archive this sequencing platform so it is hidden from new projects:",
        platform_to_delete,
        "?"
      ),
      footer = tagList(
        modalButton("Cancel"),
        actionButton(
          "confirm_delete_sequencing_platform_btn",
          "Archive",
          class = "btn-warning"
        )
      )
    ))
  })

  observeEvent(input$confirm_delete_sequencing_platform_btn, {
    selected_row <- input$sequencing_platforms_table_admin_rows_selected
    platform_to_delete <- admin_data$sequencing_platforms[selected_row, , drop = FALSE]

    con <- get_db_connection()
    on.exit(dbDisconnect(con))

    archive_lookup_record(
      con,
      "sequencing_platforms",
      platform_to_delete$id[[1]]
    )

    removeModal()
    admin_data$sequencing_platforms <- load_sequencing_platforms()
    showNotification(
      "Sequencing platform archived successfully!",
      type = "message"
    )
  })

  # === EDIT PROJECT FUNCTIONALITY ===

  # Edit project modal
  observeEvent(input$edit_project_btn, {
    selected_row <- input$projects_table_rows_selected
    if (length(selected_row) == 0) {
      showNotification("Please select a project to edit", type = "warning")
      return()
    }

    project <- projects_data()[selected_row, ]

    can_edit <- user$is_admin ||
      project$user_id == user$user_id ||
      is_responsible_for_user(
        project$responsible_user,
        user$username,
        user$full_name
      )

    if (!can_edit) {
      showNotification(
        "You don't have permission to edit this project",
        type = "error"
      )
      return()
    }

    project_additional <- suppressWarnings(as.numeric(project$additional_cost[[
      1
    ]]))
    if (length(project_additional) == 0 || is.na(project_additional)) {
      project_additional <- NA_real_
    }
    edit_existing_additional_cost(project_additional)

    con_snapshot <- get_db_connection()
    snapshot <- load_project_cost_snapshot(con_snapshot, project$id[[1]])
    status_history <- load_project_status_history(
      con_snapshot,
      project$id[[1]]
    )
    dbDisconnect(con_snapshot)
    edit_cost_snapshot(snapshot)
    cost_is_locked <- nrow(snapshot) > 0
    cost_override_open <- identical(
      to_scalar_text(project$cost_status, ""),
      "Unlocked · Admin override"
    )
    cost_fields_read_only <- cost_is_locked ||
      (cost_override_open && !isTRUE(user$is_admin))

    machine_cycles_value <- trimws(to_scalar_text(project$machine_cycles, ""))
    configured_machine_cycles <- admin_data$machine_cycles_options$label
    if (is.null(configured_machine_cycles)) {
      configured_machine_cycles <- character(0)
    }
    configured_machine_cycles <- trimws(as.character(configured_machine_cycles))
    configured_machine_cycles <- configured_machine_cycles[
      nzchar(configured_machine_cycles)
    ]
    machine_choices <- c(
      "Not specified" = "",
      setNames(configured_machine_cycles, configured_machine_cycles)
    )
    if (
      nzchar(machine_cycles_value) &&
        !(machine_cycles_value %in% unname(machine_choices))
    ) {
      machine_choices <- c(
        machine_choices,
        setNames(
          machine_cycles_value,
          paste0(machine_cycles_value, " (archived or custom)")
        )
      )
    }

    current_responsible <- trimws(as.character(
      project$responsible_user[[1]] %||% ""
    ))
    edit_responsible_choices <- get_responsible_user_choices(
      selected_legacy = current_responsible
    )
    edit_responsible_selected <- current_responsible

    if (nzchar(current_responsible)) {
      con_responsible <- get_db_connection()
      on.exit(dbDisconnect(con_responsible), add = TRUE)
      users_responsible <- get_responsible_users(con_responsible)
      resolved_current <- resolve_responsible_username(
        current_responsible,
        users_responsible
      )
      if (!is.na(resolved_current) && nzchar(resolved_current)) {
        edit_responsible_selected <- resolved_current
      }
    }

    showModal(modalDialog(
      title = "Edit Project",
      size = "l",
      footer = tagList(
        modalButton("Cancel"),
        if (user$is_admin && !cost_is_locked) {
          actionButton(
            "send_notification_btn",
            "Notifications",
            style = "background-color: #a1d99b; border-color: #8bcf84; color: #1b4332;"
          )
        },
        if (isTRUE(user$is_admin) && cost_is_locked) {
          actionButton(
            "unlock_project_cost_btn",
            "Unlock Costs",
            class = "btn-warning",
            icon = icon("unlock")
          )
        },
        actionButton(
          "update_project_btn",
          "Update Project",
          class = "btn-primary"
        )
      ),

      if (cost_is_locked) {
        div(
          class = if (
            identical(snapshot$review_status[[1]], "needs_review")
          ) "alert alert-danger" else "alert alert-success",
          tags$strong("Project cost is locked."),
          " Cost-related fields are read-only. The locked total will not change when lookup prices are edited or archived."
        )
      } else if (cost_override_open) {
        div(
          class = "alert alert-warning",
          tags$strong("Project costs are temporarily unlocked by an administrator."),
          tags$br(),
          paste0(
            "Unlocked by ",
            to_scalar_text(project$cost_unlocked_by, "administrator"),
            if (
              nzchar(to_scalar_text(project$cost_unlocked_at, ""))
            ) paste0(" on ", to_scalar_text(project$cost_unlocked_at, "")) else "",
            "."
          ),
          tags$br(),
          paste0("Reason: ", to_scalar_text(project$cost_unlock_reason, "Not provided")),
          tags$br(),
          if (isTRUE(user$is_admin)) {
            "Saving this Data released project will calculate the corrected total and lock a new snapshot."
          } else {
            "Only an administrator can change and relock the cost fields during this override."
          }
        )
      },

      fluidRow(
        column(
          6,
          textInput(
            "edit_project_name",
            "Project Name *",
            value = project$project_name
          ),
          numericInput(
            "edit_num_samples",
            "Number of Samples *",
            value = project$num_samples,
            min = 1
          ),
          selectInput(
            "edit_sequencing_platform",
            "Sequencing Platform *",
            choices = text_choices_with_selected(
              admin_data$sequencing_platforms$name,
              project$sequencing_platform
            ),
            selected = project$sequencing_platform
          ),
          selectInput(
            "edit_type_id",
            "Sample Type *",
            choices = id_choices_with_selected(
              admin_data$types$id,
              admin_data$types$name,
              project$type_id,
              "sample type",
              project$type_name
            ),
            selected = project$type_id
          ),
          selectInput(
            "edit_service_type_id",
            "Sample Service Type *",
            choices = id_choices_with_selected(
              admin_data$service_types$id,
              paste(
                admin_data$service_types$service_type,
                "- €",
                admin_data$service_types$costs_per_sample,
                "/sample"
              ),
              project$service_type_id,
              "service type",
              project$service_type
            ),
            selected = project$service_type_id
          ),
          if (isTRUE(user$is_admin)) {
            selectizeInput(
              "edit_machine_cycles",
              "Maschine / Cycles",
              choices = machine_choices,
              selected = machine_cycles_value,
              options = list(
                create = TRUE,
                persist = FALSE,
                placeholder = "Select an option or enter custom text"
              )
            )
          } else {
            div(
              class = "form-group",
              tags$label("Maschine / Cycles"),
              tags$input(
                class = "form-control",
                type = "text",
                value = if (nzchar(machine_cycles_value)) {
                  machine_cycles_value
                } else {
                  "Not specified"
                },
                readonly = "readonly"
              )
            )
          }
        ),
        column(
          6,
          selectInput(
            "edit_reference_genome",
            "Reference Genome *",
            choices = reference_genome_choices_with_selected(
              project$reference_genome
            ),
            selected = project$reference_genome
          ),
          selectInput(
            "edit_sequencing_depth_id",
            "Data Amount (Total Reads) *",
            choices = id_choices_with_selected(
              admin_data$sequencing_depths$id,
              admin_data$sequencing_depths$depth_description,
              project$sequencing_depth_id,
              "depth",
              project$depth_description
            ),
            selected = project$sequencing_depth_id
          ),
          div(
            style = "font-size: 11px;",
            helpText(
              "Estimated total sequencing output for this project (e.g., up to 200M / 400M / 800M reads)."
            )
          ),
          selectInput(
            "edit_sequencing_cycles_id",
            "Read Length (Cycles) *",
            choices = id_choices_with_selected(
              admin_data$sequencing_cycles$id,
              admin_data$sequencing_cycles$cycles_description,
              project$sequencing_cycles_id,
              "cycles",
              project$cycles_description
            ),
            selected = project$sequencing_cycles_id
          ),
          div(
            style = "font-size: 11px;",
            helpText(
              "Read setup, e.g., 2x75 (up to 150 cycles) or 2x150 (up to 300 cycles)."
            )
          ),
          selectInput(
            "edit_budget_id",
            "Budget Holder *",
            choices = c(
              id_choices_with_selected(
                admin_data$budget_holders$id,
                paste(
                  admin_data$budget_holders$name,
                  admin_data$budget_holders$surname,
                  "-",
                  admin_data$budget_holders$cost_center
                ),
                project$budget_id,
                "budget holder",
                paste(
                  project$budget_holder_name,
                  project$budget_holder_surname,
                  "-",
                  project$cost_center
                )
              ),
              "Other / not listed" = "other"
            ),
            selected = as.character(project$budget_id)
          ),
          uiOutput("edit_budget_holder_notice"),
          uiOutput("edit_budget_holder_other_fields"),
          selectInput(
            "edit_responsible_user",
            "Responsible User *",
            choices = edit_responsible_choices,
            selected = edit_responsible_selected
          ),
          radioButtons(
            "edit_kickoff_meeting",
            "Kick-off Meeting Required? *",
            choices = c("Yes" = 1, "No" = 0),
            selected = {
              kickoff_selected <- suppressWarnings(as.numeric(project$kickoff_meeting[[
                1
              ]]))
              if (
                length(kickoff_selected) == 0 ||
                  is.na(kickoff_selected) ||
                  !(kickoff_selected %in% c(0, 1))
              ) {
                "0"
              } else {
                as.character(kickoff_selected)
              }
            },
            inline = TRUE
          )
        )
      ),
      fluidRow(
        column(
          12,
          textAreaInput(
            "edit_project_description",
            "Project Description",
            value = project$description,
            rows = 4
          )
        )
      ),
      if (user$is_admin) {
        fluidRow(
          column(
            12,
            textInput(
              "edit_additional_cost",
              "Additional costs (€)",
              value = if (!is.na(project_additional)) {
                sprintf("%.2f", project_additional)
              } else {
                ""
              },
              placeholder = "Leave empty if no additional costs"
            )
          )
        )
      },
      # Cost calculation for edit
      fluidRow(
        column(
          12,
          uiOutput("edit_cost_calculation_display")
        )
      ),
      fluidRow(
        column(
          12,
          if (isTRUE(user$is_admin)) {
            selectInput(
              "edit_project_status",
              "Project Status *",
              choices = make_status_choices(project$status),
              selected = project$status
            )
          } else {
            div(
              class = "edit-status-current form-group",
              tags$label(
                class = "edit-status-readonly-label",
                "Project Status"
              ),
              edit_status_badge(project$status)
            )
          },
          project_status_history_ui(status_history, project$status)
        )
      )
    ))

    if (cost_fields_read_only) {
      session$onFlushed(function() {
        for (input_id in c(
          "edit_num_samples",
          "edit_service_type_id",
          "edit_sequencing_depth_id",
          "edit_sequencing_cycles_id",
          "edit_additional_cost"
        )) {
          shinyjs::disable(input_id)
        }
      }, once = TRUE)
    }
  })

  observeEvent(input$unlock_project_cost_btn, {
    if (!isTRUE(user$is_admin)) {
      showNotification("Only administrators can unlock project costs.", type = "error")
      return()
    }

    selected_row <- input$projects_table_rows_selected
    projects <- projects_data()
    if (
      is.null(selected_row) || length(selected_row) == 0 ||
        is.null(projects) || nrow(projects) < selected_row[[1]]
    ) {
      showNotification("Select the project again before unlocking costs.", type = "warning")
      return()
    }

    project <- projects[selected_row[[1]], , drop = FALSE]
    if (is.na(project$cost_locked_at[[1]])) {
      showNotification("This project cost is already unlocked.", type = "message")
      return()
    }

    showModal(modalDialog(
      title = "Unlock Project Costs",
      size = "m",
      p(
        paste0(
          "Project P", project$project_id[[1]], " — ", project$project_name[[1]]
        )
      ),
      div(
        class = "alert alert-warning",
        "Unlocking permits the cost-driving fields to be changed. The previous locked total remains in the audit log. When the Data released project is saved, its corrected total will be locked again."
      ),
      textAreaInput(
        "unlock_cost_reason",
        "Reason for unlocking *",
        rows = 4,
        placeholder = "Explain what must be corrected."
      ),
      footer = tagList(
        modalButton("Cancel"),
        actionButton(
          "confirm_unlock_project_cost_btn",
          "Unlock Costs",
          class = "btn-warning"
        )
      )
    ))
  })

  observeEvent(input$confirm_unlock_project_cost_btn, {
    if (!isTRUE(user$is_admin)) {
      showNotification("Only administrators can unlock project costs.", type = "error")
      return()
    }

    reason <- trimws(to_scalar_text(input$unlock_cost_reason, ""))
    if (!nzchar(reason)) {
      showNotification("A reason is required to unlock costs.", type = "error")
      return()
    }

    selected_row <- input$projects_table_rows_selected
    projects <- projects_data()
    if (
      is.null(selected_row) || length(selected_row) == 0 ||
        is.null(projects) || nrow(projects) < selected_row[[1]]
    ) {
      showNotification("The selected project is no longer available.", type = "warning")
      return()
    }
    project <- projects[selected_row[[1]], , drop = FALSE]
    project_row_id <- project$id[[1]]

    con <- get_db_connection()
    on.exit(dbDisconnect(con))
    unlocked <- tryCatch(
      {
        dbWithTransaction(con, {
          snapshot <- dbGetQuery(
            con,
            "SELECT id, locked_total FROM project_cost_snapshots WHERE project_row_id = ? LIMIT 1",
            params = list(project_row_id)
          )
          if (nrow(snapshot) == 0) {
            stop("The cost snapshot is no longer locked.")
          }
          dbExecute(
            con,
            "
            INSERT INTO project_cost_unlock_log (
              project_row_id, project_public_id, previous_snapshot_id,
              previous_locked_total, unlock_reason, unlocked_by
            ) VALUES (?, ?, ?, ?, ?, ?)
            ",
            params = list(
              project_row_id,
              project$project_id[[1]],
              snapshot$id[[1]],
              snapshot$locked_total[[1]],
              reason,
              user$username
            )
          )
          dbExecute(
            con,
            "DELETE FROM project_cost_snapshots WHERE project_row_id = ?",
            params = list(project_row_id)
          )
        })
        TRUE
      },
      error = function(e) {
        showNotification(
          paste("Could not unlock project costs:", conditionMessage(e)),
          type = "error",
          duration = 10
        )
        FALSE
      }
    )
    if (!isTRUE(unlocked)) return()

    edit_cost_snapshot(NULL)
    removeModal()
    load_projects()
    showNotification(
      "Costs unlocked. Reopen Edit Project, make the correction, and save to lock the new total.",
      type = "warning",
      duration = 12
    )
  })

  # Edit cost calculation
  output$edit_cost_calculation_display <- renderUI({
    snapshot <- edit_cost_snapshot()
    if (!is.null(snapshot) && nrow(snapshot) > 0) {
      return(cost_snapshot_ui(snapshot))
    }

    stored_additional <- edit_existing_additional_cost()
    additional_source <- if (isTRUE(user$is_admin)) {
      input$edit_additional_cost
    } else if (is.na(stored_additional)) {
      ""
    } else {
      as.character(stored_additional)
    }
    parsed_additional <- parse_additional_cost(additional_source)
    additional_cost <- if (
      parsed_additional$valid && !parsed_additional$empty
    ) {
      parsed_additional$value
    } else if (
      !isTRUE(user$is_admin) && !is.na(edit_existing_additional_cost())
    ) {
      edit_existing_additional_cost()
    } else {
      0
    }
    breakdown <- calculate_cost_breakdown(
      input$edit_num_samples,
      input$edit_service_type_id,
      input$edit_sequencing_depth_id,
      input$edit_sequencing_cycles_id,
      additional_cost
    )

    tagList(
      cost_breakdown_ui(breakdown),
      if (isTRUE(user$is_admin) && !parsed_additional$valid) {
        p(class = "cost-warning", parsed_additional$error)
      }
    )
  })

  # Update project
  observeEvent(input$update_project_btn, {
    selected_row <- input$projects_table_rows_selected
    if (is.null(selected_row) || length(selected_row) == 0) {
      showNotification("Please select a project to edit", type = "warning")
      return()
    }

    projects <- projects_data()
    if (is.null(projects) || nrow(projects) < selected_row[1]) {
      showNotification(
        "Selected project is no longer available. Please reload the table.",
        type = "warning"
      )
      return()
    }

    project <- projects[selected_row[1], , drop = FALSE]
    project_id <- project$id[[1]]
    cost_is_locked <-
      "cost_locked_at" %in% names(project) &&
      !is.na(project$cost_locked_at[[1]]) &&
      nzchar(as.character(project$cost_locked_at[[1]]))
    cost_override_open <- identical(
      to_scalar_text(project$cost_status, ""),
      "Unlocked · Admin override"
    )
    preserve_cost_fields <- cost_is_locked ||
      (cost_override_open && !isTRUE(user$is_admin))

    can_edit <- user$is_admin ||
      project$user_id == user$user_id ||
      is_responsible_for_user(
        project$responsible_user,
        user$username,
        user$full_name
      )

    if (!can_edit) {
      showNotification(
        "You don't have permission to edit this project",
        type = "error"
      )
      return()
    }

    if (input$edit_budget_id == "other") {
      if (
        is.null(input$edit_other_bh_name) ||
          input$edit_other_bh_name == "" ||
          is.null(input$edit_other_bh_surname) ||
          input$edit_other_bh_surname == ""
      ) {
        showNotification(
          "Please enter PI name and surname for the new budget holder.",
          type = "error"
        )
        return()
      }
    }

    # Normalize scalar values before DB bind (prevents length-0/length>1 parameter errors)
    scalar_text <- function(x, default = "") {
      if (is.null(x) || length(x) == 0) {
        return(default)
      }
      value <- as.character(x[[1]])
      if (is.na(value)) {
        return(default)
      }
      value
    }

    scalar_numeric <- function(x, default = NA_real_) {
      value <- suppressWarnings(as.numeric(scalar_text(x, "")))
      if (length(value) == 0 || is.na(value)) {
        return(default)
      }
      value[[1]]
    }

    old_status <- scalar_text(project$status, "")
    new_status_for_update <- scalar_text(
      input$edit_project_status,
      default = scalar_text(project$status, "Created")
    )
    should_send_data_released_email <- user$is_admin &&
      old_status != "Data released" &&
      new_status_for_update == "Data released"
    status_changed <- isTRUE(user$is_admin) &&
      !identical(new_status_for_update, old_status)
    status_changed_at <- if (status_changed) {
      format(Sys.time(), "%Y-%m-%d %H:%M:%S")
    } else {
      NULL
    }

    kickoff_default <- suppressWarnings(as.numeric(project$kickoff_meeting[[
      1
    ]]))
    if (
      length(kickoff_default) == 0 ||
        is.na(kickoff_default) ||
        !(kickoff_default %in% c(0, 1))
    ) {
      kickoff_default <- 0
    }
    kickoff_value <- scalar_numeric(input$edit_kickoff_meeting, kickoff_default)

    existing_additional_cost <- suppressWarnings(as.numeric(project$additional_cost[[
      1
    ]]))
    if (
      length(existing_additional_cost) == 0 || is.na(existing_additional_cost)
    ) {
      existing_additional_cost <- NA_real_
    }

    additional_cost_value <- existing_additional_cost
    if (user$is_admin && !cost_is_locked) {
      parsed_additional <- parse_additional_cost(input$edit_additional_cost)
      if (!parsed_additional$valid) {
        showNotification(parsed_additional$error, type = "error")
        return()
      }
      additional_cost_value <- if (parsed_additional$empty) {
        NA_real_
      } else {
        parsed_additional$value
      }
    }

    # Locked released-project costs always preserve their stored total and
    # cost-driving selections. Unlocked projects use the current lookup rates.
    if (preserve_cost_fields) {
      additional_cost_value <- existing_additional_cost
      total_cost <- suppressWarnings(as.numeric(project$total_cost[[1]]))
      num_samples_value <- project$num_samples[[1]]
      service_type_value <- project$service_type_id[[1]]
      sequencing_depth_value <- project$sequencing_depth_id[[1]]
      sequencing_cycles_value <- project$sequencing_cycles_id[[1]]
    } else {
      total_cost <- calculate_total_cost(
        input$edit_num_samples,
        input$edit_service_type_id,
        input$edit_sequencing_depth_id,
        input$edit_sequencing_cycles_id,
        additional_cost_value
      )
      num_samples_value <- input$edit_num_samples
      service_type_value <- input$edit_service_type_id
      sequencing_depth_value <- input$edit_sequencing_depth_id
      sequencing_cycles_value <- input$edit_sequencing_cycles_id
    }

    con <- get_db_connection()
    on.exit(dbDisconnect(con))

    budget_id_value <- input$edit_budget_id
    if (budget_id_value == "other") {
      bh_cost_center <- trimws(input$edit_other_bh_cost_center %||% "")
      if (bh_cost_center == "") {
        bh_cost_center <- "N.A."
      }
      bh_email <- trimws(input$edit_other_bh_email %||% "")
      if (bh_email == "") {
        bh_email <- "ngs@biochem.mpg.de"
      }

      budget_id_value <- get_or_create_budget_holder(
        con,
        input$edit_other_bh_name,
        input$edit_other_bh_surname,
        bh_cost_center,
        bh_email
      )
    }

    responsible_user_value <- resolve_responsible_for_storage(
      input$edit_responsible_user,
      con,
      fallback = scalar_text(project$responsible_user, "")
    )
    machine_cycles_value <- scalar_text(project$machine_cycles, "")
    if (isTRUE(user$is_admin)) {
      machine_cycles_value <- trimws(scalar_text(input$edit_machine_cycles, ""))
    }

    update_succeeded <- tryCatch(
      {
        dbWithTransaction(con, {
          if (user$is_admin) {
            dbExecute(
              con,
              "
              UPDATE projects
              SET project_name = ?, reference_genome = ?, service_type_id = ?,
                  budget_id = ?, responsible_user = ?, description = ?, updated_at = CURRENT_TIMESTAMP,
                  num_samples = ?, sequencing_platform = ?, machine_cycles = ?, sequencing_depth_id = ?,
                  sequencing_cycles_id = ?, kickoff_meeting = ?, status = ?,
                  type_id = ?, additional_cost = ?, total_cost = ?
              WHERE id = ?
              ",
              params = list(
                scalar_text(input$edit_project_name),
                scalar_text(input$edit_reference_genome),
                as.numeric(service_type_value),
                as.numeric(budget_id_value),
                responsible_user_value,
                scalar_text(input$edit_project_description),
                num_samples_value,
                scalar_text(input$edit_sequencing_platform),
                machine_cycles_value,
                as.numeric(sequencing_depth_value),
                as.numeric(sequencing_cycles_value),
                kickoff_value,
                new_status_for_update,
                as.numeric(input$edit_type_id),
                additional_cost_value,
                total_cost,
                project_id
              )
            )
          } else {
            dbExecute(
              con,
              "
              UPDATE projects
              SET project_name = ?, reference_genome = ?, service_type_id = ?,
                  budget_id = ?, responsible_user = ?, description = ?, updated_at = CURRENT_TIMESTAMP,
                  num_samples = ?, sequencing_platform = ?, sequencing_depth_id = ?,
                  sequencing_cycles_id = ?, kickoff_meeting = ?,
                  type_id = ?, total_cost = ?
              WHERE id = ?
              ",
              params = list(
                scalar_text(input$edit_project_name),
                scalar_text(input$edit_reference_genome),
                as.numeric(service_type_value),
                as.numeric(budget_id_value),
                responsible_user_value,
                scalar_text(input$edit_project_description),
                num_samples_value,
                scalar_text(input$edit_sequencing_platform),
                as.numeric(sequencing_depth_value),
                as.numeric(sequencing_cycles_value),
                kickoff_value,
                as.numeric(input$edit_type_id),
                total_cost,
                project_id
              )
            )
          }

          if (status_changed) {
            dbExecute(
              con,
              "
              INSERT INTO project_status_history (
                project_id, status, changed_at, changed_by
              ) VALUES (?, ?, ?, ?)
              ",
              params = list(
                project_id,
                new_status_for_update,
                status_changed_at,
                user$username
              )
            )
          }

          if (
            new_status_for_update == "Data released" &&
              (!cost_override_open || isTRUE(user$is_admin))
          ) {
            create_project_cost_snapshot(
              con,
              project_id,
              locked_by = user$username,
              source = if (cost_override_open) {
                "admin_relock"
              } else {
                "status_transition"
              }
            )
          }
        })
        TRUE
      },
      error = function(e) {
        showNotification(
          paste("Project update failed:", conditionMessage(e)),
          type = "error",
          duration = 12
        )
        FALSE
      }
    )
    if (!isTRUE(update_succeeded)) return()

    removeModal()
    load_projects()
    edit_existing_additional_cost(additional_cost_value)
    showNotification("Project updated successfully!", type = "message")

    if (should_send_data_released_email) {
      project_code <- ""
      if (
        !is.null(project$project_id[[1]]) && !is.na(project$project_id[[1]])
      ) {
        project_code <- paste0("P", as.character(project$project_id[[1]]))
      }

      email_result <- send_data_released_email(list(
        project_id = project$project_id[[1]],
        project_code = project_code,
        responsible_user = responsible_user_value,
        user_id = project$user_id[[1]]
      ))

      if (isTRUE(email_result$success)) {
        showNotification(
          "Data released email sent to responsible user and omicsdesk.",
          type = "message"
        )
      } else {
        showNotification(
          paste(
            "Status updated, but data released email failed:",
            email_result$error %||% "unknown error"
          ),
          type = "warning",
          duration = 10
        )
      }
    }
  })

  observeEvent(input$send_notification_btn, {
    if (!user$is_admin) {
      showNotification(
        "Only administrators can send cost notification emails.",
        type = "error"
      )
      return()
    }

    selected_row <- input$projects_table_rows_selected
    if (is.null(selected_row) || length(selected_row) == 0) {
      showNotification("Please select a project first.", type = "warning")
      return()
    }

    projects <- projects_data()
    if (is.null(projects) || nrow(projects) < selected_row[1]) {
      showNotification(
        "Selected project is no longer available. Please reload the table.",
        type = "warning"
      )
      return()
    }

    project <- projects[selected_row[1], , drop = FALSE]

    parsed_additional <- parse_additional_cost(input$edit_additional_cost)
    if (!parsed_additional$valid) {
      showNotification(parsed_additional$error, type = "error")
      return()
    }
    additional_cost_value <- if (parsed_additional$empty) {
      NA_real_
    } else {
      parsed_additional$value
    }

    total_cost <- calculate_total_cost(
      input$edit_num_samples,
      input$edit_service_type_id,
      input$edit_sequencing_depth_id,
      input$edit_sequencing_cycles_id,
      additional_cost_value
    )

    con <- get_db_connection()
    on.exit(dbDisconnect(con))

    budget_holder <- data.frame()

    selected_budget_id <- suppressWarnings(as.numeric(input$edit_budget_id))
    if (!is.na(selected_budget_id)) {
      bh_row <- dbGetQuery(
        con,
        "SELECT name, surname, cost_center, email FROM budget_holders WHERE id = ? LIMIT 1",
        params = list(selected_budget_id)
      )
      if (nrow(bh_row) > 0) budget_holder <- bh_row
    }

    if (
      nrow(budget_holder) == 0 &&
        !is.null(project$budget_id[[1]]) &&
        !is.na(project$budget_id[[1]])
    ) {
      bh_row <- dbGetQuery(
        con,
        "SELECT name, surname, cost_center, email FROM budget_holders WHERE id = ? LIMIT 1",
        params = list(as.numeric(project$budget_id[[1]]))
      )
      if (nrow(bh_row) > 0) budget_holder <- bh_row
    }

    if (nrow(budget_holder) == 0) {
      budget_holder <- data.frame(
        name = "NGS",
        surname = "Facility",
        cost_center = "N.A.",
        email = "ngs@biochem.mpg.de",
        stringsAsFactors = FALSE
      )
    }

    service_type_label <- admin_data$service_types$service_type[
      admin_data$service_types$id == as.numeric(input$edit_service_type_id)
    ]
    if (length(service_type_label) == 0) {
      service_type_label <- admin_data$service_types$service_type[
        admin_data$service_types$id == as.numeric(project$service_type_id[[1]])
      ]
    }
    if (length(service_type_label) == 0) {
      service_type_label <- "N.A."
    }

    project_id_value <- suppressWarnings(as.numeric(project$project_id[[1]]))
    project_code <- if (!is.na(project_id_value)) {
      paste0("P", as.integer(project_id_value))
    } else {
      "Project"
    }
    responsible_user_value <- resolve_responsible_for_storage(
      input$edit_responsible_user %||% project$responsible_user[[1]],
      con,
      fallback = project$responsible_user[[1]]
    )
    users_responsible <- get_responsible_users(con)
    resolved_username <- resolve_responsible_username(
      responsible_user_value,
      users_responsible
    )
    responsible_email <- ""

    if (!is.na(resolved_username) && nzchar(resolved_username)) {
      responsible_email_row <- dbGetQuery(
        con,
        "SELECT email FROM users WHERE lower(username) = lower(?) LIMIT 1",
        params = list(resolved_username)
      )
      if (nrow(responsible_email_row) > 0) {
        responsible_email <- trimws(as.character(
          responsible_email_row$email[[1]] %||% ""
        ))
      }
    }

    if (!nzchar(responsible_email) && nzchar(responsible_user_value)) {
      full_name_matches <- dbGetQuery(
        con,
        "
        SELECT email
        FROM users
        WHERE lower(trim(full_name)) = lower(trim(?))
        ",
        params = list(responsible_user_value)
      )
      if (nrow(full_name_matches) == 1) {
        responsible_email <- trimws(as.character(
          full_name_matches$email[[1]] %||% ""
        ))
      }
    }

    # If responsible_user is stored as a direct email (legacy/manual entry), use it.
    if (
      !nzchar(responsible_email) &&
        grepl("^[^@\\s]+@[^@\\s]+\\.[^@\\s]+$", responsible_user_value)
    ) {
      responsible_email <- responsible_user_value
    }

    notification_payload <- list(
      project_id = project_id_value,
      project_code = project_code,
      project_name = trimws(
        input$edit_project_name %||% project$project_name[[1]]
      ),
      description = trimws(
        input$edit_project_description %||% project$description[[1]]
      ),
      responsible_user = responsible_user_value,
      num_samples = input$edit_num_samples %||% project$num_samples[[1]],
      sequencing_platform = trimws(
        input$edit_sequencing_platform %||% project$sequencing_platform[[1]]
      ),
      service_type = service_type_label[[1]],
      total_cost = total_cost
    )

    email_result <- send_project_cost_notification_email(
      notification_payload,
      budget_holder,
      responsible_email
    )

    if (isTRUE(email_result$success)) {
      showNotification("Cost estimation notification sent.", type = "message")
    } else {
      showNotification(
        paste(
          "Could not send notification email:",
          email_result$error %||% "unknown error"
        ),
        type = "error",
        duration = 10
      )
    }
  })

  # === DELETE PROJECT ===

  observeEvent(input$delete_project_btn, {
    selected_row <- input$projects_table_rows_selected
    if (length(selected_row) == 0) {
      showNotification("Please select a project to delete", type = "warning")
      return()
    }

    project <- projects_data()[selected_row, ]

    can_delete <- user$is_admin

    if (!can_delete) {
      showNotification(
        "Only administrators can delete projects",
        type = "error"
      )
      return()
    }

    showModal(modalDialog(
      title = "Confirm Delete",
      paste(
        "Are you sure you want to delete project:",
        project$project_name,
        "?"
      ),
      footer = tagList(
        modalButton("Cancel"),
        actionButton("confirm_delete_btn", "Delete", class = "btn-danger")
      )
    ))
  })

  observeEvent(input$confirm_delete_btn, {
    selected_row <- input$projects_table_rows_selected
    project_id <- projects_data()[selected_row, "id"]

    con <- get_db_connection()
    on.exit(dbDisconnect(con))

    dbExecute(
      con,
      "DELETE FROM project_status_history WHERE project_id = ?",
      params = list(project_id)
    )
    dbExecute(
      con,
      "DELETE FROM project_cost_unlock_log WHERE project_row_id = ?",
      params = list(project_id)
    )
    dbExecute(
      con,
      "DELETE FROM project_cost_snapshots WHERE project_row_id = ?",
      params = list(project_id)
    )
    dbExecute(
      con,
      "DELETE FROM projects WHERE id = ?",
      params = list(project_id)
    )

    removeModal()
    load_projects()
    showNotification("Project deleted successfully!", type = "message")
  })

  # === UPDATE STATUS ===

  observeEvent(input$update_status_btn, {
    if (!user$is_admin) {
      showNotification(
        "Only administrators can update project status",
        type = "error"
      )
      return()
    }

    selected_row <- input$projects_table_rows_selected
    if (length(selected_row) == 0) {
      showNotification(
        "Please select a project to update status",
        type = "warning"
      )
      return()
    }

    project <- projects_data()[selected_row, ]

    showModal(modalDialog(
      title = "Update Project Status",
      size = "m",
      footer = tagList(
        modalButton("Cancel"),
        actionButton(
          "confirm_status_update_btn",
          "Update Status",
          class = "btn-primary"
        )
      ),

      h4(paste("Project:", project$project_name)),
      p(paste("Current Status:", project$status)),

      selectInput(
        "new_project_status",
        "New Status:",
        choices = make_status_choices(project$status),
        selected = project$status
      ),

      textAreaInput(
        "status_notes",
        "Status Notes (Optional):",
        placeholder = "Add any notes about this status change...",
        rows = 3
      )
    ))
  })

  observeEvent(input$confirm_status_update_btn, {
    selected_row <- input$projects_table_rows_selected
    if (is.null(selected_row) || length(selected_row) == 0) {
      showNotification(
        "Please select a project before updating status",
        type = "warning"
      )
      return()
    }

    projects <- projects_data()
    if (is.null(projects) || nrow(projects) < selected_row[1]) {
      showNotification(
        "Selected project is no longer available. Please reload the table.",
        type = "warning"
      )
      return()
    }

    project <- projects[selected_row[1], , drop = FALSE]
    project_id <- project$id[[1]]
    new_status <- input$new_project_status %||% ""
    old_status <- as.character(project$status[[1]] %||% "")

    if (is.null(new_status) || !nzchar(new_status)) {
      showNotification("Please choose a valid status", type = "warning")
      return()
    }

    con <- get_db_connection()
    on.exit(dbDisconnect(con), add = TRUE)

    tryCatch(
      {
        status_changed <- !identical(new_status, old_status)
        status_changed_at <- if (status_changed) {
          format(Sys.time(), "%Y-%m-%d %H:%M:%S")
        } else {
          NULL
        }

        dbWithTransaction(con, {
          dbExecute(
            con,
            "
            UPDATE projects
            SET status = ?, updated_at = CURRENT_TIMESTAMP
            WHERE id = ?
            ",
            params = list(new_status, project_id)
          )

          if (status_changed) {
            dbExecute(
              con,
              "
              INSERT INTO project_status_history (
                project_id, status, changed_at, changed_by
              ) VALUES (?, ?, ?, ?)
              ",
              params = list(
                project_id,
                new_status,
                status_changed_at,
                user$username
              )
            )
          }

          if (new_status == "Data released") {
            create_project_cost_snapshot(
              con,
              project_id,
              locked_by = user$username,
              source = "status_transition"
            )
          }
        })

        removeModal()
        load_projects()
        showNotification(
          "Project status updated successfully!",
          type = "message"
        )

        should_send_data_released_email <- old_status != "Data released" &&
          new_status == "Data released"
        if (should_send_data_released_email) {
          project_code <- ""
          if (
            !is.null(project$project_id[[1]]) && !is.na(project$project_id[[1]])
          ) {
            project_code <- paste0("P", as.character(project$project_id[[1]]))
          }

          email_result <- send_data_released_email(list(
            project_id = project$project_id[[1]],
            project_code = project_code,
            responsible_user = as.character(
              project$responsible_user[[1]] %||% ""
            ),
            user_id = project$user_id[[1]]
          ))

          if (isTRUE(email_result$success)) {
            showNotification(
              "Data released email sent to responsible user and omicsdesk.",
              type = "message"
            )
          } else {
            showNotification(
              paste(
                "Status updated, but data released email failed:",
                email_result$error %||% "unknown error"
              ),
              type = "warning",
              duration = 10
            )
          }
        }
      },
      error = function(e) {
        cat("STATUS UPDATE ERROR:", conditionMessage(e), "\n", file = stderr())
        showNotification(
          paste("Failed to update project status:", conditionMessage(e)),
          type = "error",
          duration = 10
        )
      }
    )
  })

  ##################################################################
  # DATABASE BACKUP/RESTORE HANDLERS
  ##################################################################

  # Database validation button
  observeEvent(input$validate_db_btn, {
    if (validate_and_repair_database()) {
      showNotification("Database validation successful!", type = "message")
    }
  })

  # Enhanced backup handler
  output$download_db_btn <- downloadHandler(
    filename = function() {
      paste0(
        "sequencing_db_backup_",
        format(Sys.time(), "%Y%m%d_%H%M%S"),
        ".sqlite"
      )
    },
    content = function(file) {
      showNotification(
        "Creating database backup...",
        type = "message",
        duration = NULL
      )

      tryCatch(
        {
          if (!file.exists("sequencing_projects.db")) {
            stop("Database file not found")
          }

          # Create backup
          file.copy("sequencing_projects.db", file)

          # Log the backup
          con <- get_db_connection()
          on.exit(dbDisconnect(con))

          file_info <- file.info("sequencing_projects.db")
          dbExecute(
            con,
            "
          INSERT INTO backup_logs (backup_timestamp, backup_size, backed_up_by)
          VALUES (?, ?, ?)
        ",
            params = list(
              format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
              file_info$size,
              user$username
            )
          )

          showNotification("Backup created successfully!", type = "message")
        },
        error = function(e) {
          showNotification(paste("Backup failed:", e$message), type = "error")
        }
      )
    },
    contentType = "application/x-sqlite3"
  )

  # Restore handler
  observeEvent(input$restore_db_btn, {
    req(input$restore_db_btn)

    showModal(modalDialog(
      title = "Confirm Database Restore",
      tagList(
        p(
          "WARNING: This will replace the current database with the backup file."
        ),
        p("All current data will be lost!"),
        p("Backup file:", input$restore_db_btn$name),
        br(),
        p("Are you sure you want to continue?")
      ),
      footer = tagList(
        modalButton("Cancel"),
        actionButton(
          "confirm_restore_btn",
          "Restore Database",
          class = "btn-danger"
        )
      )
    ))
  })

  observeEvent(input$confirm_restore_btn, {
    tryCatch(
      {
        # Backup current database first
        if (file.exists("sequencing_projects.db")) {
          backup_name <- paste0(
            "sequencing_projects_pre_restore_",
            format(Sys.time(), "%Y%m%d_%H%M%S"),
            ".db"
          )
          file.copy("sequencing_projects.db", backup_name)
        }

        # Restore from uploaded file
        file.copy(
          input$restore_db_btn$datapath,
          "sequencing_projects.db",
          overwrite = TRUE
        )

        removeModal()
        showNotification(
          "Database restored successfully! Previous database backed up.",
          type = "message"
        )

        # Reload app
        session$reload()
      },
      error = function(e) {
        showNotification(paste("Restore failed:", e$message), type = "error")
      }
    )
  })

  ##################################################################
  # END DATABASE BACKUP/RESTORE HANDLERS
  ##################################################################

  ##################################################################
  # AUTOMATIC BI-WEEKLY BACKUPS
  ##################################################################

  observe({
    invalidateLater(14 * 24 * 60 * 60 * 1000, session)

    backup_dir <- Sys.getenv(
      "DB_BACKUP_DIR",
      "/srv/shiny-server/DB_backup"
    )
    if (!dir.exists(backup_dir)) {
      dir.create(backup_dir, recursive = TRUE)
    }

    current_date <- Sys.Date()
    iso_week <- as.integer(format(current_date, "%V"))
    bi_week <- ((iso_week - 1L) %/% 2L) + 1L
    backup_file <- file.path(
      backup_dir,
      paste0(
        "backup_",
        format(current_date, "%G"),
        "_biweek_",
        sprintf("%02d", bi_week),
        ".sqlite"
      )
    )

    if (!file.exists(backup_file) && file.exists("sequencing_projects.db")) {
      source_con <- NULL
      backup_con <- NULL
      log_con <- NULL
      temporary_backup <- tempfile(
        pattern = "sequencing_backup_",
        tmpdir = backup_dir,
        fileext = ".tmp"
      )

      tryCatch(
        {
          source_con <- dbConnect(
            RSQLite::SQLite(),
            "sequencing_projects.db"
          )
          backup_con <- dbConnect(RSQLite::SQLite(), temporary_backup)
          RSQLite::sqliteCopyDatabase(source_con, backup_con)
          dbDisconnect(backup_con)
          backup_con <- NULL
          dbDisconnect(source_con)
          source_con <- NULL

          backup_created <- file.rename(temporary_backup, backup_file)
          if (!backup_created && !file.exists(backup_file)) {
            stop("Could not move the completed backup into place")
          }

          if (backup_created) {
            cat("Automatic bi-weekly backup created:", backup_file, "\n")
            log_con <- get_db_connection()
            file_info <- file.info(backup_file)
            dbExecute(
              log_con,
              "
              INSERT INTO backup_logs (backup_timestamp, backup_size, backed_up_by)
              VALUES (?, ?, ?)
              ",
              params = list(
                format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
                file_info$size,
                "auto_backup_system"
              )
            )
          }
        },
        error = function(e) {
          cat("Automatic bi-weekly backup failed:", e$message, "\n")
        },
        finally = {
          if (!is.null(backup_con) && dbIsValid(backup_con)) {
            dbDisconnect(backup_con)
          }
          if (!is.null(source_con) && dbIsValid(source_con)) {
            dbDisconnect(source_con)
          }
          if (!is.null(log_con) && dbIsValid(log_con)) {
            dbDisconnect(log_con)
          }
          if (file.exists(temporary_backup)) {
            unlink(temporary_backup)
          }
        }
      )
    }
  })

  ##################################################################
  # END AUTOMATIC BI-WEEKLY BACKUPS
  ##################################################################
}

# Run the application
shinyApp(ui = ui, server = server)
