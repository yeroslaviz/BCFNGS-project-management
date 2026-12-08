repo_prefix <- if (file.exists("sequencing-app/sample_sheet_helpers.R")) "." else "../.."
source(file.path(repo_prefix, "sequencing-app", "sample_sheet_helpers.R"))

sample_rows <- function() {
  data.frame(
    ProjectNumber = c("", ""),
    SampleName = c("sample-a", "sample-b"),
    SampleType = c("RNA", "DNA"),
    Volume = c("20", "10"),
    `Description_Condition (optional)` = c("treated", ""),
    `Concentration (optional)` = c("0.7", ""),
    `index1 (mandatory with final library)` = c("", ""),
    `index 2 (if dual indexed)` = c("", ""),
    SampleIndex = c("", ""),
    DataName = c("", ""),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
}

test_that("sample-sheet row counting handles absent and tabular data", {
  expect_identical(ngs_sample_sheet_row_count(NULL), 0L)
  expect_identical(ngs_sample_sheet_row_count(data.frame()), 0L)
  expect_identical(ngs_sample_sheet_row_count(sample_rows()), 2L)
  expect_error(
    ngs_sample_sheet_row_count(list()),
    "must be a data frame"
  )
})

test_that("the committed workbook matches the current template contract", {
  template_path <- file.path(
    repo_prefix,
    "sequencing-app",
    "NGS_sampleSheet_template.xlsx"
  )
  parsed <- ngs_read_sample_sheet(
    template_path
  )
  expect_identical(parsed$headers, NGS_SAMPLE_SHEET_HEADERS)
  expect_identical(
    parsed$headers[6:7],
    c(
      "index1 (mandatory with final library)",
      "index 2 (if dual indexed)"
    )
  )
  expect_equal(nrow(parsed$data), 0L)

  metadata <- suppressMessages(readxl::read_excel(
    template_path,
    sheet = "project_metadata",
    col_names = FALSE,
    col_types = "text",
    .name_repair = "minimal"
  ))
  expect_identical(
    ngs_cell_text(metadata[[6]][2:3]),
    c("index1 (mandatory with final library)", "i7")
  )
  expect_identical(
    ngs_cell_text(metadata[[7]][2:3]),
    c("index 2 (if dual indexed)", "i5")
  )

  example <- suppressMessages(readxl::read_excel(
    template_path,
    sheet = "Example",
    col_names = FALSE,
    col_types = "text",
    .name_repair = "minimal"
  ))
  expect_identical(
    ngs_cell_text(unlist(example[2, seq_along(NGS_SAMPLE_SHEET_HEADERS)])),
    NGS_SAMPLE_SHEET_HEADERS
  )
  expect_identical(ngs_cell_text(example[[7]][4:7]), rep("", 4L))
  expect_identical(ngs_cell_text(example[[8]][4:7]), rep("", 4L))

  xml_dir <- tempfile("ngs-template-xml-")
  dir.create(xml_dir, recursive = TRUE)
  on.exit(unlink(xml_dir, recursive = TRUE, force = TRUE), add = TRUE)
  utils::unzip(
    template_path,
    files = c(
      "xl/worksheets/sheet1.xml",
      "xl/worksheets/sheet2.xml"
    ),
    exdir = xml_dir
  )
  example_xml <- ngs_read_binary_text(file.path(
    xml_dir,
    "xl",
    "worksheets",
    "sheet1.xml"
  ))
  metadata_xml <- ngs_read_binary_text(file.path(
    xml_dir,
    "xl",
    "worksheets",
    "sheet2.xml"
  ))
  expect_match(example_xml, "<sheetProtection\\b")
  expect_match(example_xml, "TRIM\\(\\$B4\\)")
  expect_match(metadata_xml, "TRIM\\(\\$B4\\)")
  expect_match(metadata_xml, "sqref=\"F4:F1004\"")
  expect_false(grepl("\\$A[0-9]+", example_xml))
  expect_false(grepl("\\$A[0-9]+", metadata_xml))
})

test_that("valid user rows pass with optional fields empty", {
  checked <- ngs_validate_sample_sheet_data(sample_rows(), c(4L, 5L), 2L)
  expect_true(checked$valid)
  expect_length(checked$errors, 0L)
})

test_that("ProjectNumber must remain blank", {
  rows <- sample_rows()
  rows$ProjectNumber[[1]] <- "P1111"
  checked <- ngs_validate_sample_sheet_data(rows, c(4L, 5L), 2L)
  expect_false(checked$valid)
  expect_match(paste(checked$errors, collapse = " "), "ProjectNumber")
})

test_that("required user cells and sample count are checked", {
  rows <- sample_rows()
  rows$SampleType[[2]] <- ""
  checked <- ngs_validate_sample_sheet_data(rows, c(4L, 5L), 3L)
  expect_false(checked$valid)
  expect_match(paste(checked$errors, collapse = " "), "Number of Samples is 3")
  expect_match(paste(checked$errors, collapse = " "), "SampleType is required")
  expect_match(paste(checked$errors, collapse = " "), "Excel row 5")
})

test_that("facility-generated values must remain blank", {
  rows <- sample_rows()
  rows$SampleIndex[[1]] <- "custom-index"
  rows$DataName[[2]] <- "custom-name"
  checked <- ngs_validate_sample_sheet_data(rows, c(4L, 5L), 2L)
  expect_false(checked$valid)
  expect_match(paste(checked$errors, collapse = " "), "SampleIndex is reserved")
  expect_match(paste(checked$errors, collapse = " "), "DataName is reserved")
})

test_that("i7 is required and i5 is optional for final-library samples", {
  rows <- sample_rows()
  rows$SampleType[[1]] <- "final_library"
  checked <- ngs_validate_sample_sheet_data(rows, c(4L, 5L), 2L)
  expect_false(checked$valid)
  expect_match(paste(checked$errors, collapse = " "), "index1 \\(i7\\)")

  rows[["index 2 (if dual indexed)"]][[1]] <- "TGCATGCA"
  checked <- ngs_validate_sample_sheet_data(rows, c(4L, 5L), 2L)
  expect_false(checked$valid)
  expect_match(paste(checked$errors, collapse = " "), "index1 \\(i7\\)")

  rows[["index1 (mandatory with final library)"]][[1]] <- "ACGTACGT"
  checked <- ngs_validate_sample_sheet_data(rows, c(4L, 5L), 2L)
  expect_true(checked$valid)
})

test_that("i5 identifies dual indexing and cannot be supplied without i7", {
  rows <- sample_rows()
  rows[["index 2 (if dual indexed)"]][[2]] <- "TGCATGCA"
  checked <- ngs_validate_sample_sheet_data(rows, c(4L, 5L), 2L)
  expect_false(checked$valid)
  expect_match(
    paste(checked$errors, collapse = " "),
    "i5.*dual-indexed library"
  )
  expect_match(paste(checked$errors, collapse = " "), "Excel row 5")

  rows[["index1 (mandatory with final library)"]][[2]] <- "ACGTACGT"
  checked <- ngs_validate_sample_sheet_data(rows, c(4L, 5L), 2L)
  expect_true(checked$valid)
})

test_that("SampleType is limited to the types listed in the template", {
  rows <- sample_rows()
  rows$SampleType[[2]] <- "protein"
  checked <- ngs_validate_sample_sheet_data(rows, c(4L, 5L), 2L)
  expect_false(checked$valid)
  expect_match(paste(checked$errors, collapse = " "), "SampleType must be")
  expect_match(paste(checked$errors, collapse = " "), "Excel row 5")
})

test_that("upload diagnostics are durable, deduplicated, and rate limited", {
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbExecute(
    con,
    "
    CREATE TABLE app_settings (
      setting_key TEXT PRIMARY KEY,
      setting_value TEXT NOT NULL,
      updated_at DATETIME DEFAULT CURRENT_TIMESTAMP,
      updated_by TEXT
    )
    "
  )
  ngs_ensure_upload_diagnostic_schema(con)
  ngs_set_app_setting_flag(con, "sample_sheet_diagnostics_enabled", TRUE, "admin")
  expect_true(ngs_app_setting_flag(
    con,
    "sample_sheet_diagnostics_enabled",
    default = FALSE
  ))

  first_id <- ngs_record_upload_diagnostic(
    con,
    event_key = "event-1",
    event_type = "upload_transport",
    severity = "error",
    username = "tester",
    file_name = "sheet.xlsx",
    file_size = 13183,
    mime_type = "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet",
    message = "Maximum upload size exceeded"
  )
  duplicate_id <- ngs_record_upload_diagnostic(
    con,
    event_key = "event-1",
    event_type = "upload_transport",
    severity = "error",
    message = "Maximum upload size exceeded"
  )
  expect_identical(duplicate_id, first_id)
  expect_equal(DBI::dbGetQuery(
    con,
    "SELECT COUNT(*) AS n FROM sample_sheet_diagnostics"
  )$n[[1]], 1)
  expect_true(ngs_upload_diagnostic_alert_due(
    con,
    first_id,
    "upload_transport",
    "Maximum upload size exceeded",
    30L
  ))
  ngs_mark_upload_diagnostic_email(con, first_id, "sent")

  second_id <- ngs_record_upload_diagnostic(
    con,
    event_key = "event-2",
    event_type = "upload_transport",
    severity = "error",
    message = "Maximum upload size exceeded"
  )
  expect_false(ngs_upload_diagnostic_alert_due(
    con,
    second_id,
    "upload_transport",
    "Maximum upload size exceeded",
    30L
  ))
})

test_that("assigned project number is written to rows and worksheet name", {
  source_workbook <- file.path(
    repo_prefix,
    "sequencing-app",
    "NGS_sampleSheet_template.xlsx"
  )
  finalized <- ngs_assign_project_number(
    source_workbook,
    "P1111",
    4:7
  )
  on.exit(unlink(finalized, force = TRUE), add = TRUE)

  expect_true(file.exists(finalized))
  expect_identical(readxl::excel_sheets(finalized), c("Example", "P1111"))
  assigned <- suppressMessages(readxl::read_excel(
    finalized,
    sheet = "P1111",
    col_names = FALSE,
    col_types = "text",
    .name_repair = "minimal"
  ))
  expect_identical(ngs_cell_text(assigned[[6]][4:7]), rep("", 4L))
  expect_identical(ngs_cell_text(assigned[[7]][4:7]), rep("", 4L))
  expect_identical(assigned[[8]][4:7], rep("P1111", 4L))
  expect_identical(ngs_cell_text(assigned[[9]][4:7]), rep("", 4L))
  expect_identical(ngs_cell_text(assigned[[10]][4:7]), rep("", 4L))
  expect_identical(
    readxl::excel_sheets(source_workbook),
    c("Example", "project_metadata")
  )
})

test_that("storage uses pool, fallback, and failed statuses", {
  old_values <- Sys.getenv(c(
    "NGS_UPLOAD_ROOT",
    "NGS_LOCAL_UPLOAD_FALLBACK",
    "NGS_REQUIRE_POOL_MOUNT"
  ), unset = NA_character_)
  on.exit({
    for (name in names(old_values)) {
      if (is.na(old_values[[name]])) {
        Sys.unsetenv(name)
      } else {
        do.call(Sys.setenv, setNames(list(old_values[[name]]), name))
      }
    }
  }, add = TRUE)

  temp_root <- tempfile("ngs-storage-test-")
  dir.create(temp_root)
  source_file <- file.path(temp_root, "source.xlsx")
  writeBin(charToRaw("sample-sheet"), source_file)
  pool <- file.path(temp_root, "pool")
  fallback <- file.path(temp_root, "fallback")
  dir.create(pool)
  dir.create(fallback)
  Sys.setenv(
    NGS_UPLOAD_ROOT = pool,
    NGS_LOCAL_UPLOAD_FALLBACK = fallback,
    NGS_REQUIRE_POOL_MOUNT = "0"
  )

  stored_pool <- ngs_store_sample_sheet(source_file, "P1111", "tester")
  expect_identical(stored_pool$status, "pool")
  expect_true(file.exists(stored_pool$path))

  Sys.setenv(NGS_UPLOAD_ROOT = file.path(temp_root, "missing-pool"))
  stored_fallback <- ngs_store_sample_sheet(source_file, "P1112", "tester")
  expect_identical(stored_fallback$status, "fallback")
  expect_true(file.exists(stored_fallback$path))
  expect_match(stored_fallback$pool_error, "does not exist")

  blocked_fallback <- file.path(temp_root, "not-a-directory")
  writeBin(charToRaw("blocked"), blocked_fallback)
  Sys.setenv(NGS_LOCAL_UPLOAD_FALLBACK = blocked_fallback)
  stored_failed <- ngs_store_sample_sheet(source_file, "P1113", "tester")
  expect_identical(stored_failed$status, "failed")
  expect_true(nzchar(stored_failed$pool_error))
  expect_true(nzchar(stored_failed$fallback_error))
})
