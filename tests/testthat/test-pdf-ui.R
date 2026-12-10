testthat::test_that("service colours cover every service and keep inquiries distinct", {
  colours <- vapply(
    PPSV_SERVICE_MODULES$slug,
    function(slug) ppsv_service_color("service", slug),
    character(1L)
  )
  testthat::expect_equal(length(unique(c(colours, ppsv_service_color("inquiry")))), 9L)
  testthat::expect_equal(ppsv_service_color("inquiry", "protein-purification"), "#E3D7C8")
  testthat::expect_equal(ppsv_service_color("service", ""), "#D9E0E7")
  testthat::expect_equal(ppsv_service_row_color("service", "large-scale-production"), "#FCF7E3")
  testthat::expect_equal(ppsv_service_row_color("inquiry", "protein-purification"), "#F7F3EE")
})

testthat::test_that("edited report downloads use the last modification time", {
  ctx <- ppsv_test_context()
  owner <- ppsv_test_user(ctx, "alice")
  staff <- ppsv_test_user(ctx, "yeroslaviz")
  request <- create_request(ppsv_valid_service_payload(), user = owner, ctx = ctx)
  report_name <- ppsv_submission_report_name(request$request_code, request$owner_username)
  testthat::expect_equal(
    ppsv_download_submission_report_name(
      request$request_code, request$owner_username, request$content_edited_at, request$updated_at
    ), report_name
  )
  status_only <- update_status(request$request_code, "Under review", user = staff, ctx = ctx)
  testthat::expect_equal(
    ppsv_download_submission_report_name(
      status_only$request_code, status_only$owner_username,
      status_only$content_edited_at, status_only$updated_at
    ), report_name
  )
  edited <- update_request(
    request$request_code, list(protein_name = "Revised protein"), user = owner, ctx = ctx
  )
  testthat::expect_true(nzchar(edited$content_edited_at))
  stamp <- gsub("[-:]", "", edited$updated_at)
  testthat::expect_equal(
    ppsv_download_submission_report_name(
      edited$request_code, edited$owner_username, edited$content_edited_at, edited$updated_at
    ), sub("[.]pdf$", paste0("_", stamp, ".pdf"), report_name)
  )
  pdf_file <- file.path(attr(ctx, "test_root"), "edited-summary.pdf")
  render_request_pdf(request$request_code, owner, pdf_file, ctx)
  if (nzchar(Sys.which("pdftotext"))) {
    report_text <- paste(system2("pdftotext", c(pdf_file, "-"), stdout = TRUE), collapse = "\n")
    report_text <- iconv(report_text, from = "latin1", to = "UTF-8", sub = "")
    testthat::expect_match(report_text, "Modified", fixed = TRUE)
    testthat::expect_match(report_text, edited$updated_at, fixed = TRUE)
    testthat::expect_match(report_text, "Revised protein", fixed = TRUE)
  }
})

testthat::test_that("authorized PDF summaries contain compact request data and file manifest", {
  ctx <- ppsv_test_context()
  owner <- ppsv_test_user(ctx, "alice")
  other <- ppsv_test_user(ctx, "mallory")
  admin <- ppsv_test_user(ctx, "yeroslaviz")
  root <- attr(ctx, "test_root")
  request <- create_request(
    ppsv_valid_service_payload(),
    uploads = ppsv_test_upload(root, "construct α.txt", "sequence"),
    user = owner,
    ctx = ctx
  )
  update_status(request$request_code, "Under review", "Reviewed\ncarefully", user = admin, ctx = ctx)
  pdf_file <- file.path(root, "summary.pdf")
  testthat::expect_error(
    render_request_pdf(request$request_code, other, file.path(root, "forbidden.pdf"), ctx),
    class = "ppsv_authorization_error"
  )
  testthat::expect_equal(render_request_pdf(request$request_code, owner, pdf_file, ctx), normalizePath(pdf_file))
  testthat::expect_gt(file.info(pdf_file)$size, 1000)
  testthat::expect_equal(rawToChar(readBin(pdf_file, "raw", n = 4L)), "%PDF")
  if (nzchar(Sys.which("pdftotext"))) {
    text <- paste(system2("pdftotext", c("-layout", pdf_file, "-"), stdout = TRUE), collapse = "\n")
    text <- iconv(text, from = "latin1", to = "UTF-8", sub = "")
    testthat::expect_match(text, request$request_code, fixed = TRUE)
    testthat::expect_match(text, "Protein Purification", fixed = TRUE)
    testthat::expect_false(grepl("Project ID|Last updated|Request type|Status", text))
    testthat::expect_match(text, "Alice", fixed = TRUE)
    testthat::expect_match(text, "P12345", fixed = TRUE)
    testthat::expect_match(text, "Contact information", fixed = TRUE)
    testthat::expect_match(text, "Service: Protein Purification", fixed = TRUE)
    reference <- PPSV_SERVICE_MODULES$url[PPSV_SERVICE_MODULES$slug == "protein-purification"]
    testthat::expect_true(any(grepl(reference, strsplit(text, "\n", fixed = TRUE)[[1L]], fixed = TRUE)))
    testthat::expect_match(text, "construct", fixed = TRUE)
    testthat::expect_match(text, "SHA-256", fixed = TRUE)
    testthat::expect_match(text, substr(request$files$sha256[[1L]], 1L, 12L), fixed = TRUE)
    testthat::expect_false(grepl(
      "Cost breakdown|Invoice|Status history|Contact snapshot|LDAP|Service module",
      text, ignore.case = TRUE
    ))
  }
})

testthat::test_that("general-inquiry PDF excludes protein and billing sections", {
  ctx <- ppsv_test_context()
  owner <- ppsv_test_user(ctx, "alice")
  root <- attr(ctx, "test_root")
  request <- create_request(
    ppsv_valid_inquiry_payload(),
    uploads = ppsv_test_upload(root, "consultation-notes.txt", "notes"),
    user = owner,
    ctx = ctx
  )
  pdf_file <- file.path(attr(ctx, "test_root"), "inquiry.pdf")
  render_request_pdf(request$request_code, owner, pdf_file, ctx)
  if (nzchar(Sys.which("pdftotext"))) {
    text <- paste(system2("pdftotext", c(pdf_file, "-"), stdout = TRUE), collapse = "\n")
    text <- iconv(text, from = "latin1", to = "UTF-8", sub = "")
    testthat::expect_false(grepl("Request type|Last updated|Project ID|Status", text))
    testthat::expect_match(text, "Inquiry: Construct consultation", fixed = TRUE)
    testthat::expect_match(text, "Construct consultation", fixed = TRUE)
    testthat::expect_match(text, "Please advise", fixed = TRUE)
    testthat::expect_match(text, "Molecular cloning", fixed = TRUE)
    testthat::expect_match(text, "consultation-notes.txt", fixed = TRUE)
    testthat::expect_false(grepl("Protein name|Billing code", text, ignore.case = TRUE))
  }
})

testthat::test_that("Shiny test mode renders conditional service and inquiry forms", {
  testthat::skip_if_not_installed("shiny")
  root <- tempfile("ppsv-shiny-")
  dir.create(root)
  dir.create(file.path(root, "pool"))
  names <- c(
    "AUTH_MODE", "PPSV_TEST_USER", "PPSV_TEST_NAME", "PPSV_TEST_EMAIL",
    "PPSV_DB_FILE", "PPSV_POOL_ROOT", "PPSV_FALLBACK_ROOT", "PPSV_TICKET_MODE"
  )
  old <- Sys.getenv(names, unset = NA_character_)
  on.exit({
    for (index in seq_along(names)) {
      if (is.na(old[[index]])) {
        Sys.unsetenv(names[[index]])
      } else {
        do.call(Sys.setenv, setNames(list(old[[index]]), names[[index]]))
      }
    }
  }, add = TRUE)
  Sys.setenv(
    AUTH_MODE = "test", PPSV_TEST_USER = "yeroslaviz",
    PPSV_TEST_NAME = "Assa Yeroslaviz",
    PPSV_TEST_EMAIL = "yeroslaviz@biochem.mpg.de",
    PPSV_DB_FILE = file.path(root, "db.sqlite"),
    PPSV_POOL_ROOT = file.path(root, "pool"),
    PPSV_FALLBACK_ROOT = file.path(root, "fallback"),
    PPSV_TICKET_MODE = "disabled"
  )
  old_wd <- setwd(file.path(PPSV_TEST_REPO, "ppsvf-app"))
  on.exit(setwd(old_wd), add = TRUE)
  app_env <- new.env(parent = globalenv())
  sys.source("app.R", app_env)
  shiny::testServer(app_env$server, {
    session$flushReact()
    testthat::expect_match(output$app_root$html, "Project Management", fixed = TRUE)
    session$setInputs(nav_create = 1)
    session$flushReact()
    create_page <- output$active_page_ui$html
    ordered_labels <- c(
      "Molecular cloning",
      "Host repertoire for expression optimization",
      "Large Scale Production",
      "Protein Purification",
      "Protein Analysis",
      "Macromolecular Crystallisation",
      "X-Ray Crystallography",
      "Structure Modeling and Validation",
      "General inquiry / consultation"
    )
    positions <- vapply(
      ordered_labels,
      function(label) regexpr(label, create_page, fixed = TRUE)[[1L]],
      integer(1L)
    )
    testthat::expect_true(all(positions > 0L))
    testthat::expect_true(all(diff(positions) > 0L))
    initial <- output$new_request_branch$html
    testthat::expect_match(initial, "Choose a request type", fixed = TRUE)
    testthat::expect_false(grepl("Billing code|Protein name|Your question", initial))

    session$setInputs(
      service_choice = "protein-purification",
      new_billing_code = "STALE-BILLING",
      new_protein_name = "STALE-PROTEIN"
    )
    session$flushReact()
    service <- output$new_request_branch$html
    testthat::expect_match(service, "Protein name", fixed = TRUE)
    testthat::expect_match(service, "6- or 10-character UniProtKB accession", fixed = TRUE)
    testthat::expect_match(service, "Billing code", fixed = TRUE)
    testthat::expect_match(service, "8 optional fields", fixed = TRUE)
    service_info <- output$selected_service_info$html
    testthat::expect_match(service_info, "--service-color: #B8DFC6;", fixed = TRUE)
    testthat::expect_match(
      service_info,
      "https://max.mpg.de/sites/biochem/Forschungsservice/Protein-Production/Seiten/Protein-Purification.aspx",
      fixed = TRUE
    )
    testthat::expect_match(service_info, "noopener noreferrer", fixed = TRUE)

    session$setInputs(service_choice = "__inquiry__")
    session$flushReact()
    testthat::expect_match(output$selected_service_info$html, "--service-color: #E3D7C8;", fixed = TRUE)
    inquiry <- output$new_request_branch$html
    testthat::expect_match(inquiry, "Your question", fixed = TRUE)
    testthat::expect_match(inquiry, 'maxlength="50"', fixed = TRUE)
    testthat::expect_false(grepl("Billing code|Protein name", inquiry))
    session$setInputs(service_choice = "protein-purification")
    session$flushReact()
    testthat::expect_match(output$new_request_branch$html, "Protein name", fixed = TRUE)

    session$setInputs(
      service_choice = "__inquiry__",
      new_contact_name = "Assa Yeroslaviz",
      new_contact_email = "yeroslaviz@biochem.mpg.de",
      new_research_group = "Test research group",
      new_phone = "+49 000",
      new_related_service_module_slug = "",
      new_inquiry_subject = "Branch isolation",
      new_inquiry_message = "Unicode αβγ\nSecond line",
      submit_request = 1
    )
    session$flushReact()
    saved <- selected_request()
    testthat::expect_equal(app_env$field_value(saved, "request_kind"), "inquiry")
    testthat::expect_equal(app_env$field_value(saved, "inquiry_subject"), "Branch isolation")
    testthat::expect_equal(app_env$field_value(saved, "inquiry_message"), "Unicode αβγ\nSecond line")
    testthat::expect_false(nzchar(app_env$field_value(saved, "billing_code")))
    testthat::expect_false("protein_name" %in% names(saved))
    inquiry_detail <- output$request_overview$html
    testthat::expect_match(inquiry_detail, "Contact Information", fixed = TRUE)
    testthat::expect_match(inquiry_detail, "Scientific Details", fixed = TRUE)
    testthat::expect_match(inquiry_detail, "Branch isolation", fixed = TRUE)
    testthat::expect_false(grepl("Billing code|Service module", inquiry_detail))
    detail_layout <- output$active_page_ui$html
    position <- function(id) regexpr(paste0('id="', id, '"'), detail_layout, fixed = TRUE)[[1L]]
    testthat::expect_true(position("request_action_bar") < position("staff_controls"))
    testthat::expect_true(position("staff_controls") < position("activity_history_table"))
    refresh_requests()
    table <- request_table_view(requests_data())
    testthat::expect_equal(
      names(table),
      c("Project ID", "Customer", "Service", "Status", "Technician", "Created")
    )
    testthat::expect_equal(table$Customer, "Assa Yeroslaviz (yeroslaviz)")
    testthat::expect_equal(table$Service, "Branch isolation")
    testthat::expect_equal(table$Status, "Submitted")
    testthat::expect_equal(table$Technician, "Unassigned")
    testthat::expect_equal(table$Created, app_env$field_value(saved, "created_at"))
    testthat::expect_equal(request_row_colours(requests_data()), "#F7F3EE")
    update_request(
      saved$request_code, list(inquiry_subject = "Revised inquiry"),
      user = identity(), ctx = app_env$app_context
    )
    refresh_detail()
    session$flushReact()
    activity <- output$activity_history_table
    testthat::expect_match(activity, "Submitted", fixed = TRUE)
    testthat::expect_match(activity, "Request edited", fixed = TRUE)
    testthat::expect_match(activity, "Subject", fixed = TRUE)
    testthat::expect_true(
      regexpr("Submitted", activity, fixed = TRUE)[[1L]] <
        regexpr("Request edited", activity, fixed = TRUE)[[1L]]
    )
  })
})
