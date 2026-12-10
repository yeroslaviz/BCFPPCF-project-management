testthat::test_that("staff review and queue acceptance with a PDF while requesters cannot", {
  testthat::skip_if_not_installed("shiny")
  root <- tempfile("ppsv-acceptance-ui-")
  dir.create(root)
  dir.create(file.path(root, "pool"))
  catalogue <- file.path(root, "budget_holders.csv")
  utils::write.csv(data.frame(
    name = "Test research", surname = "group", cost_center = "BIO-123"
  ), catalogue, row.names = FALSE)
  withr::local_envvar(c(
    AUTH_MODE = "test", PPSV_TEST_USER = "yeroslaviz",
    PPSV_TEST_NAME = "Assa Yeroslaviz", PPSV_TEST_EMAIL = "yeroslaviz@biochem.mpg.de",
    PPSV_BUDGET_HOLDERS_FILE = catalogue,
    PPSV_DB_FILE = file.path(root, "db.sqlite"),
    PPSV_POOL_ROOT = file.path(root, "pool"), PPSV_ALLOW_LOCAL_POOL = "true",
    PPSV_FALLBACK_ROOT = file.path(root, "fallback"), PPSV_TICKET_MODE = "disabled"
  ))
  withr::local_dir(file.path(PPSV_TEST_REPO, "ppsvf-app"))
  app_env <- new.env(parent = globalenv())
  sys.source("app.R", app_env)
  ctx <- app_env$app_context
  ctx$config$ticket_mode <- "service_reply_to"
  ctx$config$service_identity_authorized <- TRUE
  ctx$config$ticket_e2e_test_ack <- TRUE
  ctx$config$smtp_host <- "smtp.example.org"
  app_env$app_context <- ctx
  owner <- ppsv_test_user(ctx, "alice", email = "alice@ldap.example.org")
  request <- create_request(ppsv_valid_service_payload(), user = owner, ctx = ctx)
  staff <- ppsv_test_user(ctx, "yeroslaviz")
  assign_request(request$request_code, "grzejszc", user = staff, ctx = ctx)
  update_status(request$request_code, "Accepted", user = staff, ctx = ctx)
  report_name <- ppsv_submission_report_name(request$request_code, request$owner_username)
  captured_modal <- NULL
  app_env$showModal <- function(ui, ...) captured_modal <<- as.character(ui)

  shiny::testServer(app_env$server, {
    selected_request_id(request$request_code)
    refresh_detail()
    session$flushReact()
    header <- output$request_header$html
    testthat::expect_match(header, "Protein Purification", fixed = TRUE)
    testthat::expect_false(grepl("β test protein", header, fixed = TRUE))
    overview <- output$request_overview$html
    testthat::expect_match(overview, "Contact Information", fixed = TRUE)
    testthat::expect_match(overview, "Scientific Details", fixed = TRUE)
    testthat::expect_false(grepl("Request details|Service module", overview))
    testthat::expect_true(regexpr("Contact Information", overview, fixed = TRUE)[[1L]] <
      regexpr("Scientific Details", overview, fixed = TRUE)[[1L]])
    testthat::expect_true(regexpr("Billing code", overview, fixed = TRUE)[[1L]] <
      regexpr("Scientific Details", overview, fixed = TRUE)[[1L]])
    testthat::expect_match(overview, "Protein name", fixed = TRUE)
    testthat::expect_false(grepl("Size uncleaved (Da)", overview, fixed = TRUE))
    testthat::expect_false(grepl("Size cleaved (Da)", overview, fixed = TRUE))
    testthat::expect_false(grepl("Sequence (cleaved)", overview, fixed = TRUE))
    controls <- output$staff_controls$html
    testthat::expect_match(controls, "Accept and send confirmation", fixed = TRUE)
    testthat::expect_match(controls, "Status updates alone do not send email.", fixed = TRUE)
    session$setInputs(review_acceptance = 1)
    session$flushReact()
    testthat::expect_match(captured_modal, "alice@ldap.example.org", fixed = TRUE)
    testthat::expect_match(captured_modal, "verified LDAP email", fixed = TRUE)
    testthat::expect_match(captured_modal, "pool folder", fixed = TRUE)
    testthat::expect_match(captured_modal, "A PDF report containing your project details is attached.", fixed = TRUE)
    testthat::expect_equal(acceptance_review()$recipient, "alice@ldap.example.org")

    session$setInputs(acceptance_message = "Dear Alice,\n\nWe have accepted your project.", confirm_acceptance = 1)
    session$flushReact()
    saved <- selected_request()
    testthat::expect_equal(saved$current_status, "Accepted")
    testthat::expect_equal(sum(saved$mail$message_kind == "acceptance"), 1L)
    testthat::expect_equal(saved$files$original_name, report_name)
    files_table <- output$files_table
    testthat::expect_match(files_table, report_name, fixed = TRUE)
    testthat::expect_false(grepl("_acceptance", files_table, fixed = TRUE))
    testthat::expect_false(grepl("sha256", files_table, ignore.case = TRUE))
    testthat::expect_false(grepl("size_bytes", files_table, ignore.case = TRUE))
    testthat::expect_false(grepl("archived_at", files_table, ignore.case = TRUE))
    testthat::expect_match(files_table, "Uploaded by", fixed = TRUE)
    testthat::expect_false(any(vapply(
      saved$files$sha256,
      function(checksum) grepl(checksum, files_table, fixed = TRUE),
      logical(1L)
    )))
    acceptance <- ppsv_db_query(ctx, "SELECT recipient,body FROM mail_outbox WHERE message_kind='acceptance'")
    testthat::expect_equal(acceptance$recipient, "alice@ldap.example.org")
    testthat::expect_equal(acceptance$body, "Dear Alice,\n\nWe have accepted your project.")
    testthat::expect_null(acceptance_review())
    testthat::expect_false(grepl("review_acceptance", output$staff_controls$html, fixed = TRUE))
    testthat::expect_match(output$staff_controls$html, "already been queued", fixed = TRUE)
  })

  Sys.setenv(PPSV_TEST_USER = "alice", PPSV_TEST_NAME = "Alice", PPSV_TEST_EMAIL = "alice@ldap.example.org")
  shiny::testServer(app_env$server, {
    selected_request_id(request$request_code)
    refresh_detail()
    session$flushReact()
    testthat::expect_true(is.null(output$staff_controls) || !nzchar(output$staff_controls$html %||% ""))
  })
})

testthat::test_that("primary action buttons keep a visible label before hover", {
  css <- paste(
    readLines(file.path(PPSV_TEST_REPO, "ppsvf-app", "styles.css"), warn = FALSE),
    collapse = "\n"
  )
  testthat::expect_match(css, "color: #fff !important;", fixed = TRUE)
  testthat::expect_match(css, "-webkit-text-fill-color: #fff;", fixed = TRUE)
})

testthat::test_that("provisioning preserves pool and mail routing for login-style Shiny workers", {
  provision <- paste(
    readLines(file.path(PPSV_TEST_REPO, "scripts", "provision.sh"), warn = FALSE),
    collapse = "\n"
  )
  verifier <- paste(
    readLines(file.path(PPSV_TEST_REPO, "scripts", "verify_deployment.sh"), warn = FALSE),
    collapse = "\n"
  )
  for (name in c(
    "PPSV_POOL_ROOT", "PPSV_POOL_EXPECTED_SOURCE",
    "PPSV_ALLOW_LOCAL_POOL", "PPSV_FALLBACK_ROOT"
  )) {
    testthat::expect_match(provision, paste0("printf '", name, "=%s"), fixed = TRUE)
    testthat::expect_match(verifier, paste0("grep -Fxq \"", name, "="), fixed = TRUE)
  }
  testthat::expect_match(
    verifier,
    'Sys.getenv(c("PPSV_POOL_ROOT","PPSV_POOL_EXPECTED_SOURCE","PPSV_ALLOW_LOCAL_POOL","PPSV_FALLBACK_ROOT"))',
    fixed = TRUE
  )
  for (name in c(
    "PPSV_TICKET_MODE", "PPSV_TICKET_TO", "PPSV_MAIL_FROM", "PPSV_DIRECT_ACK",
    "PPSV_SERVICE_IDENTITY_AUTHORIZED_ACK", "PPSV_TICKET_E2E_TEST_ACK",
    "PPSV_SMTP_HOST", "PPSV_SMTP_PORT", "PPSV_SMTP_SECURITY"
  )) {
    testthat::expect_match(provision, paste0("printf '", name, "=%s"), fixed = TRUE)
    testthat::expect_match(verifier, name, fixed = TRUE)
  }
  testthat::expect_false(grepl("printf 'PPSV_SMTP_PASSWORD=", provision, fixed = TRUE))
  testthat::expect_match(verifier, "login-style R worker receives the configured mail routing", fixed = TRUE)
})

testthat::test_that("acceptance review keeps the reviewed recipient if LDAP changes", {
  testthat::skip_if_not_installed("shiny")
  root <- tempfile("ppsv-acceptance-review-ui-")
  dir.create(root)
  dir.create(file.path(root, "pool"))
  withr::local_envvar(c(
    AUTH_MODE = "test", PPSV_TEST_USER = "yeroslaviz",
    PPSV_TEST_NAME = "Assa Yeroslaviz", PPSV_TEST_EMAIL = "yeroslaviz@biochem.mpg.de",
    PPSV_DB_FILE = file.path(root, "db.sqlite"),
    PPSV_POOL_ROOT = file.path(root, "pool"), PPSV_ALLOW_LOCAL_POOL = "true",
    PPSV_FALLBACK_ROOT = file.path(root, "fallback"), PPSV_TICKET_MODE = "disabled"
  ))
  withr::local_dir(file.path(PPSV_TEST_REPO, "ppsvf-app"))
  app_env <- new.env(parent = globalenv())
  sys.source("app.R", app_env)
  ctx <- app_env$app_context
  ctx$config$ticket_mode <- "service_reply_to"
  ctx$config$service_identity_authorized <- TRUE
  ctx$config$ticket_e2e_test_ack <- TRUE
  ctx$config$smtp_host <- "smtp.example.org"
  app_env$app_context <- ctx
  owner <- ppsv_test_user(ctx, "alice", email = "alice@ldap.example.org")
  request <- create_request(ppsv_valid_inquiry_payload(), user = owner, ctx = ctx)
  staff <- ppsv_test_user(ctx, "yeroslaviz")
  assign_request(request$request_code, "grzejszc", user = staff, ctx = ctx)
  update_status(request$request_code, "Accepted", user = staff, ctx = ctx)
  shiny::testServer(app_env$server, {
    selected_request_id(request$request_code)
    refresh_detail()
    session$setInputs(review_acceptance = 1)
    session$flushReact()
    ppsv_test_user(ctx, "alice", email = "new-alice@ldap.example.org")
    session$setInputs(acceptance_message = "Accepted.", confirm_acceptance = 1)
    session$flushReact()
    testthat::expect_match(flash_error(), "email changed", fixed = TRUE)
    testthat::expect_equal(selected_request()$current_status, "Accepted")
    testthat::expect_equal(sum(selected_request()$mail$message_kind == "acceptance"), 0L)
    testthat::expect_equal(acceptance_review()$recipient, "alice@ldap.example.org")
  })
})
