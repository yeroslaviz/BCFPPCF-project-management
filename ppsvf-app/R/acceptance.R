# Staff-reviewed project acceptance, with the stored submission PDF shared with the requester.

ppsv_format_acceptance <- function(request) {
  paste(c(
    paste0("Dear ", ppsv_mail_request_value(request, "submitter_name", "colleague"), ","),
    "",
    paste0("Your PPSV project ", request$request_code,
           " has been accepted. A PDF report containing your project details is attached."),
    "",
    "A member of our team will contact you to discuss the next steps.",
    "", "Yours sincerely,", "The PPSV Team"
  ), collapse = "\n")
}

accept_request <- function(id, message = NULL, recipient = NULL, user,
                           ctx = ppsv_default_context()) {
  con <- ppsv_db_connect(ctx$config)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  report_path <- tempfile("ppsv-accepted-report-", fileext = ".pdf")
  staged_report <- NULL
  prior_report_backup <- ""
  prior_report_path <- ""
  project_created <- FALSE
  project_code <- ""
  project_owner <- ""
  completed <- FALSE
  on.exit({
    if (!completed) {
      if (!is.null(staged_report)) ppsv_cleanup_staged_uploads(staged_report)
      if (nzchar(prior_report_backup) && file.exists(prior_report_backup) && nzchar(prior_report_path)) {
        file.copy(prior_report_backup, prior_report_path, overwrite = TRUE, copy.mode = FALSE)
        Sys.chmod(prior_report_path, mode = "0666", use_umask = FALSE)
      }
      if (project_created) {
        ppsv_cleanup_empty_project_directory(ctx$config$pool_root, project_code, project_owner)
      }
    }
    unlink(c(report_path, prior_report_backup)[nzchar(c(report_path, prior_report_backup))])
  }, add = TRUE)

  ppsv_db_transaction(con, {
    actor <- ppsv_actor_from_connection(con, user)
    row <- ppsv_resolve_request_row(con, id)
    ppsv_require(actor, "accept_request", row)
    if (!identical(row$current_status[[1L]], "Accepted")) {
      ppsv_abort("Set the project status to Accepted before sending the acceptance confirmation.", "ppsv_validation_error")
    }
    if (!nzchar(ppsv_trim(row$assignee_username[[1L]]))) {
      ppsv_abort("Assign a technician before sending the acceptance confirmation.", "ppsv_validation_error")
    }
    assigned <- DBI::dbGetQuery(
      con, "SELECT active FROM users WHERE username=?",
      params = list(row$assignee_username[[1L]])
    )
    if (!nrow(assigned) || assigned$active[[1L]] != 1L ||
        !identical(ppsv_role_for_username(row$assignee_username[[1L]]), "technician")) {
      ppsv_abort("The assigned technician must be an active PPSV technician.", "ppsv_validation_error")
    }
    settings <- ppsv_mail_settings(config = ctx$config)
    if (identical(settings$mode, "disabled")) {
      ppsv_abort("Mail delivery is disabled; acceptance confirmation cannot be queued.", "ppsv_validation_error")
    }
    errors <- ppsv_validate_mail_settings(settings)
    if (length(errors)) ppsv_abort(paste(errors, collapse = "; "), "ppsv_validation_error")

    request <- ppsv_request_detail_from_connection(con, row)
    verified_recipient <- request$acceptance_recipient
    if (!nzchar(verified_recipient)) {
      ppsv_abort("The requester has no verified LDAP email for the acceptance confirmation.", "ppsv_validation_error")
    }
    if (!is.null(recipient) && !identical(tolower(ppsv_trim(recipient)), verified_recipient)) {
      ppsv_abort("The verified requester email changed. Refresh and review the recipient again.", "ppsv_validation_error")
    }
    key <- paste0(request$request_code, ":acceptance")
    existing <- DBI::dbGetQuery(con, "SELECT id FROM mail_outbox WHERE dedupe_key=?", params = list(key))
    if (nrow(existing)) {
      ppsv_abort("An acceptance confirmation already exists. Check the delivery log; an administrator can retry failed delivery.", "ppsv_validation_error")
    }
    body <- if (is.null(message)) ppsv_format_acceptance(request) else ppsv_scalar(message)
    if (!nzchar(trimws(body))) {
      ppsv_abort("The acceptance message must not be empty.", "ppsv_validation_error")
    }
    if (file.exists(body)) {
      ppsv_abort("Enter acceptance message text rather than a server file path.", "ppsv_validation_error")
    }

    if (!ppsv_pool_root_usable(ctx$config)) {
      ppsv_abort("The project pool is unavailable; acceptance requires a stored pool report.", "ppsv_storage_error")
    }
    pending <- DBI::dbGetQuery(
      con,
      "SELECT count(*) AS n FROM request_files WHERE request_id=? AND storage_location='fallback' AND archived_at IS NULL",
      params = list(request$id)
    )$n[[1L]]
    if (pending > 0L) {
      ppsv_abort("Reconcile pending files into the project pool before acceptance.", "ppsv_storage_error")
    }
    project_code <- request$request_code
    project_owner <- request$owner_username
    project_dir <- file.path(ctx$config$pool_root, ppsv_project_folder_name(project_code, project_owner))
    project_created <- !dir.exists(project_dir)
    ppsv_prepare_project_directories(ctx$config$pool_root, project_code, project_owner)

    module_slug <- if (identical(request$request_kind, "service")) {
      request$service_module_slug
    } else request$related_service_module_slug
    module <- if (nzchar(ppsv_trim(module_slug))) DBI::dbGetQuery(
      con, "SELECT name,description,url FROM service_modules WHERE slug=?",
      params = list(module_slug)
    ) else NULL
    ppsv_write_request_pdf(
      request = request, details = request,
      files = request$files[request$files$category != "reports", , drop = FALSE],
      module = module, file = report_path,
      logo_path = ctx$config$logo_path,
      footer_logo_path = file.path(ctx$config$app_dir, "www", "bcf_footer_logo.png"),
      public_url = ctx$config$public_url
    )
    report_name <- ppsv_submission_report_name(
      request$request_code, request$owner_username
    )
    report <- DBI::dbGetQuery(
      con,
      paste(
        "SELECT id,absolute_path,storage_location,sha256 FROM request_files",
        "WHERE request_id=? AND category='reports' AND original_name=?",
        "AND archived_at IS NULL ORDER BY id"
      ),
      params = list(request$id, report_name)
    )
    if (nrow(report) > 1L) {
      ppsv_abort(
        "The stored submission PDF is ambiguous; acceptance cannot be queued.",
        "ppsv_storage_error"
      )
    }
    if (nrow(report)) {
      if (!identical(report$storage_location[[1L]], "pool")) {
        ppsv_abort("Reconcile the existing report into the project pool before acceptance.", "ppsv_storage_error")
      }
      prior_report_path <- ppsv_validate_stored_path(
        report$absolute_path[[1L]], "pool", ctx$config, report$sha256[[1L]]
      )
      prior_report_backup <- tempfile("ppsv-prior-report-", fileext = ".pdf")
      if (!file.copy(prior_report_path, prior_report_backup, overwrite = FALSE, copy.mode = FALSE)) {
        ppsv_abort("Could not preserve the previous report during acceptance.", "ppsv_storage_error")
      }
      if (!file.copy(report_path, prior_report_path, overwrite = TRUE, copy.mode = FALSE)) {
        ppsv_abort("Could not update the accepted project report.", "ppsv_storage_error")
      }
      Sys.chmod(prior_report_path, mode = "0666", use_umask = FALSE)
      DBI::dbExecute(
        con, "UPDATE request_files SET size_bytes=?,sha256=? WHERE id=?",
        params = list(as.numeric(file.info(prior_report_path)$size),
                      digest::digest(file = prior_report_path, algo = "sha256", serialize = FALSE),
                      report$id[[1L]])
      )
      file_id <- report$id[[1L]]
    } else {
      staged_report <- ppsv_store_uploads(
        project_code, project_owner,
        list(datapath = report_path, name = report_name, type = "application/pdf"),
        "reports", actor$username, ctx$config,
        stored_names = report_name, enforce_limit = FALSE
      )
      if (!identical(staged_report$storage_location[[1L]], "pool")) {
        ppsv_abort("The report could not be stored in the project pool.", "ppsv_storage_error")
      }
      ppsv_insert_file_records(con, request$id, staged_report)
      file_id <- DBI::dbGetQuery(con, "SELECT last_insert_rowid() AS id")$id[[1L]]
    }
    DBI::dbExecute(
      con, "UPDATE requests SET storage_state='pool',updated_at=? WHERE id=?",
      params = list(ppsv_now(), request$id)
    )

    now <- ppsv_now()
    # Record who approved the confirmation after staff explicitly selected
    # Accepted through the status control.
    DBI::dbExecute(
      con,
      paste("INSERT INTO status_history(request_id,old_status,new_status,note,changed_by,changed_at)",
            "VALUES (?,?,'Accepted',?,?,?)"),
      params = list(request$id, request$current_status,
                    "Project accepted; confirmation with PDF queued by staff.", actor$username, now)
    )
    mail <- ppsv_mail_message(
      settings$service_from, verified_recipient,
      paste(request$request_code, "PPSV project accepted", sep = " - "),
      body, reply_to = settings$ticket_to, kind = "acceptance"
    )
    ppsv_outbox_insert(con, request$id, "acceptance", mail, dedupe_key = key, now = now)
    outbox_id <- DBI::dbGetQuery(con, "SELECT last_insert_rowid() AS id")$id[[1L]]
    DBI::dbExecute(
      con, "INSERT INTO mail_attachments(outbox_id,file_id) VALUES (?,?)",
      params = list(outbox_id, file_id)
    )
  }, immediate = TRUE)
  completed <- TRUE
  get_request(id, user, ctx)
}
