# PPSV-branded PDF request summaries. The renderer uses only base graphics plus
# the optional png package, and Cairo when available for reliable Unicode text.

if (!exists("%||%", mode = "function")) {
  `%||%` <- function(x, y) if (is.null(x) || !length(x) || all(is.na(x))) y else x
}
if (!exists("PPSV_FACILITY_NAME")) {
  PPSV_FACILITY_NAME <- "Protein Production and Structural Validation Facility"
}
if (!exists("PPSV_FACILITY_EMAIL")) PPSV_FACILITY_EMAIL <- "ppsv-request@biochem.mpg.de"
if (!exists("PPSV_FACILITY_PHONE")) PPSV_FACILITY_PHONE <- "+49 89 8578-3629"

ppsv_pdf_scalar <- function(value, default = "") {
  if (is.null(value) || !length(value) || is.na(value[[1L]])) return(default)
  as.character(value[[1L]])
}

ppsv_pdf_value <- function(record, name, default = "") {
  if (is.null(record)) return(default)
  if (is.data.frame(record)) {
    if (!nrow(record) || !name %in% names(record)) return(default)
    return(ppsv_pdf_scalar(record[[name]][[1L]], default))
  }
  if (is.list(record) && name %in% names(record)) {
    return(ppsv_pdf_scalar(record[[name]], default))
  }
  default
}

ppsv_pdf_first <- function(record, names, default = "") {
  for (name in names) {
    value <- ppsv_pdf_value(record, name)
    if (nzchar(trimws(value))) return(value)
  }
  default
}

# Measure on the active PDF device so proportional fonts, long sequences, and
# URLs all stay inside their column. Unbroken words are split without losing
# characters; explicit paragraph breaks remain visible.
ppsv_pdf_wrap_text <- function(text, width, cex, font = 1L) {
  paragraphs <- strsplit(gsub("\r\n?", "\n", text), "\n", fixed = TRUE)[[1L]]
  if (!length(paragraphs)) return("")
  unlist(lapply(paragraphs, function(remaining) {
    if (!nzchar(remaining)) return("")
    lines <- character()
    while (nzchar(remaining)) {
      if (graphics::strwidth(remaining, units = "user", cex = cex, font = font) <= width) {
        lines <- c(lines, remaining)
        break
      }
      low <- 1L
      high <- nchar(remaining)
      # Find the longest prefix whose rendered width fits the column.
      while (low < high) {
        middle <- ceiling((low + high) / 2)
        measured <- graphics::strwidth(substr(remaining, 1L, middle), units = "user", cex = cex, font = font)
        if (measured <= width) low <- middle else high <- middle - 1L
      }
      count <- low
      prefix <- substr(remaining, 1L, count)
      spaces <- gregexpr("[[:space:]]", prefix)[[1L]]
      if (any(spaces > 1L)) count <- max(spaces[spaces > 1L])
      lines <- c(lines, sub("[[:space:]]+$", "", substr(remaining, 1L, count)))
      remaining <- sub("^[[:space:]]+", "", substring(remaining, count + 1L))
    }
    lines
  }), use.names = FALSE)
}

ppsv_pdf_open_device <- function(file) {
  directory <- dirname(file)
  if (!dir.exists(directory) && !dir.create(directory, recursive = TRUE)) {
    stop("Could not create PDF output directory: ", directory, call. = FALSE)
  }
  if (capabilities("cairo")) {
    grDevices::cairo_pdf(file, width = 8.27, height = 11.69, family = "Helvetica")
  } else {
    grDevices::pdf(
      file, width = 8.27, height = 11.69, paper = "special",
      family = "Helvetica", useDingbats = FALSE
    )
  }
}

ppsv_pdf_read_logo <- function(path) {
  if (!nzchar(ppsv_pdf_scalar(path)) || !file.exists(path) ||
      !requireNamespace("png", quietly = TRUE)) return(NULL)
  tryCatch(png::readPNG(path), error = function(error) NULL)
}

ppsv_pdf_label <- function(name) {
  labels <- c(
    contact_name = "Name", contact_email = "Email",
    research_group = "Research group", phone = "Phone",
    billing_code = "Billing code", protein_name = "Protein name",
    uniprot_id = "UniProt ID", source_organism = "Source organism",
    expression_construct = "Expression construct", tags = "Tags",
    expression_host = "Expression host",
    antibiotic_resistance = "Antibiotic resistance",
    storage_buffer = "Storage buffer",
    references_previous_experiments = "References / previous experiments",
    amount_required_mg = "Amount required (mg)",
    final_concentration_mg_ml = "Final concentration (mg/mL)",
    delivery_state = "Frozen / unfrozen delivery",
    aliquot_size = "Aliquot size (value and unit)",
    size_uncleaved_da = "Uncleaved size (Da)",
    size_cleaved_da = "Cleaved size (Da)",
    cleavage_size = "Cleavage Size (value and unit)",
    sequence_uncleaved = "Uncleaved sequence",
    sequence_cleaved = "Cleaved sequence",
    purification_strategy = "Purification strategy",
    tag_removal_required = "Tag removal", localisation = "Localisation",
    inquiry_subject = "Subject", inquiry_message = "Message",
    related_service_module_slug = "Related service"
  )
  unname(labels[[name]] %||% tools::toTitleCase(gsub("_", " ", name)))
}

ppsv_write_request_pdf <- function(request, details = list(), status_history = data.frame(),
                                   files = data.frame(), module = NULL, file,
                                   logo_path = "", footer_logo_path = "", public_url = "") {
  request <- if (is.data.frame(request)) as.list(request[1L, , drop = FALSE]) else request
  details <- if (is.data.frame(details)) as.list(details[1L, , drop = FALSE]) else details
  if (!is.list(request)) stop("request must be a list or one-row data frame", call. = FALSE)
  if (!is.list(details)) details <- list()
  if (!is.data.frame(status_history)) status_history <- as.data.frame(status_history, stringsAsFactors = FALSE)
  if (!is.data.frame(files)) files <- as.data.frame(files, stringsAsFactors = FALSE)

  navy <- "#243746"
  teal <- "#007E87"
  kind <- tolower(ppsv_pdf_value(request, "request_kind", "service"))
  service_color <- ppsv_service_color(kind, ppsv_pdf_value(request, "service_module_slug"))
  ink <- "#263238"
  muted <- "#607D8B"
  line <- "#CBD8DC"
  logo <- ppsv_pdf_read_logo(logo_path)
  footer_logo <- ppsv_pdf_read_logo(footer_logo_path)
  if (nzchar(ppsv_pdf_scalar(footer_logo_path)) && is.null(footer_logo)) {
    stop("The BCF footer logo could not be loaded.", call. = FALSE)
  }
  page <- 0L
  y <- 0.88
  ppsv_pdf_open_device(file)
  on.exit(try(grDevices::dev.off(), silent = TRUE), add = TRUE)
  graphics::par(mar = c(0, 0, 0, 0), xpd = NA)

  draw_page <- function() {
    graphics::plot.new()
    graphics::plot.window(xlim = c(0, 1), ylim = c(0, 1), xaxs = "i", yaxs = "i")
    grid::grid.rect(
      x = 0.5, y = 0.962, width = 1, height = 0.076,
      gp = grid::gpar(fill = navy, col = NA)
    )
    grid::grid.rect(
      x = 0.5, y = 0.921, width = 1, height = 0.006,
      gp = grid::gpar(fill = service_color, col = NA)
    )
    if (!is.null(logo)) {
      grid::grid.raster(logo, x = 0.11, y = 0.963, width = 0.11, height = 0.052)
    } else {
      grid::grid.text(
        "PPSV", x = 0.055, y = 0.963, just = c("left", "centre"),
        gp = grid::gpar(col = "white", fontsize = 14, fontface = "bold")
      )
    }
    grid::grid.text(
      PPSV_FACILITY_NAME, x = 0.945, y = 0.972, just = c("right", "centre"),
      gp = grid::gpar(col = "white", fontsize = 7.2, fontface = "bold")
    )
    grid::grid.text(
      paste(PPSV_FACILITY_EMAIL, PPSV_FACILITY_PHONE, sep = "  |  "),
      x = 0.945, y = 0.947, just = c("right", "centre"),
      gp = grid::gpar(col = "#DCEAED", fontsize = 6.1)
    )
    grid::grid.segments(
      0.055, 0.055, 0.945, 0.055,
      gp = grid::gpar(col = line, lwd = 0.8)
    )
    footer <- paste0("PPSV request report  |  Page ", page)
    if (nzchar(public_url)) footer <- paste(footer, sub("/+$", "", public_url), sep = "  |  ")
    grid::grid.text(
      footer, x = 0.055, y = 0.035, just = c("left", "centre"),
      gp = grid::gpar(col = muted, fontsize = 6.0)
    )
    if (!is.null(footer_logo)) {
      logo_height <- 0.032
      logo_width <- logo_height * (11.69 / 8.27) *
        (dim(footer_logo)[[2L]] / dim(footer_logo)[[1L]])
      grid::grid.raster(
        footer_logo, x = 0.945, y = 0.035,
        width = logo_width, height = logo_height,
        just = c("right", "centre"), interpolate = TRUE
      )
    }
    y <<- 0.895
  }

  new_page <- function() {
    page <<- page + 1L
    draw_page()
  }

  ensure_space <- function(height) {
    if (y - height < 0.075) new_page()
  }

  section <- function(title) {
    ensure_space(0.102)
    graphics::rect(0.055, y - 0.032, 0.945, y + 0.006, col = service_color, border = NA)
    graphics::rect(0.055, y - 0.032, 0.062, y + 0.006, col = navy, border = NA)
    graphics::text(0.075, y - 0.013, title, adj = c(0, 0.5), cex = 0.90, font = 2, col = navy)
    y <<- y - 0.050
  }

  field <- function(label, value, show_blank = FALSE) {
    value <- ppsv_pdf_scalar(value)
    if (!nzchar(trimws(value))) {
      if (!show_blank) return(invisible(NULL))
      value <- "Not provided"
    }
    wrapped <- ppsv_pdf_wrap_text(value, width = 0.63, cex = 0.78)
    label_lines <- ppsv_pdf_wrap_text(label, width = 0.215, cex = 0.72, font = 2L)
    first <- TRUE
    while (length(wrapped) || length(label_lines)) {
      if (!first && !length(label_lines) && length(wrapped)) {
        label_lines <- ppsv_pdf_wrap_text(paste(label, "(continued)"), width = 0.215, cex = 0.72, font = 2L)
      }
      height <- 0.026 + 0.021 * max(length(wrapped), length(label_lines))
      # Normal fields stay together. A field longer than a page is rendered in
      # bounded chunks with its label repeated on the following page.
      if (height <= 0.895 - 0.075) {
        ensure_space(height)
      } else {
        ensure_space(0.026 + 0.021 * min(max(length(label_lines), 1L), 2L))
      }
      capacity <- max(1L, floor((y - 0.075 - 0.026) / 0.021))
      count <- min(max(length(wrapped), length(label_lines)), capacity)
      value_count <- min(length(wrapped), count)
      label_count <- min(length(label_lines), count)
      if (label_count) {
        graphics::text(
          rep(0.065, label_count), y - (seq_len(label_count) - 1L) * 0.021,
          label_lines[seq_len(label_count)], adj = c(0, 1), cex = 0.72, font = 2, col = muted
        )
        label_lines <- label_lines[-seq_len(label_count)]
      }
      if (value_count) {
        graphics::text(
          rep(0.30, value_count), y - (seq_len(value_count) - 1L) * 0.021,
          wrapped[seq_len(value_count)], adj = c(0, 1), cex = 0.78, col = ink
        )
        wrapped <- wrapped[-seq_len(value_count)]
      }
      y <<- y - 0.026 - 0.021 * count
      first <- FALSE
      if (length(wrapped) || length(label_lines)) new_page()
    }
    invisible(NULL)
  }

  pdf_cell <- function(label, value, show_blank = FALSE) {
    value <- ppsv_pdf_scalar(value)
    if (!nzchar(trimws(value))) {
      if (!show_blank) return(NULL)
      value <- "Not provided"
    }
    list(label = label, value = value)
  }

  paired_row <- function(left = NULL, right = NULL) {
    if (is.null(left) && is.null(right)) return(invisible(NULL))
    cells <- list(left, right)
    x <- c(0.065, 0.515)
    remaining <- lapply(cells, function(cell) {
      if (is.null(cell)) character() else ppsv_pdf_wrap_text(cell$value, width = 0.405, cex = 0.78)
    })
    started <- c(FALSE, FALSE)
    repeat {
      active <- vapply(seq_along(cells), function(index) {
        !is.null(cells[[index]]) && length(remaining[[index]]) > 0L
      }, logical(1L))
      if (!any(active)) break
      labels <- lapply(seq_along(cells), function(index) {
        if (!active[[index]]) return(character())
        text <- if (started[[index]]) paste(cells[[index]]$label, "(continued)") else cells[[index]]$label
        ppsv_pdf_wrap_text(text, width = 0.405, cex = 0.72, font = 2L)
      })
      label_count <- max(vapply(labels, length, integer(1L)))
      total_lines <- max(vapply(remaining, length, integer(1L)))
      full_height <- 0.018 * label_count + 0.021 * total_lines + 0.022
      if (full_height <= 0.895 - 0.075) ensure_space(full_height)
      capacity <- floor((y - 0.075 - 0.018 * label_count - 0.022) / 0.021)
      if (capacity < 1L) {
        new_page()
        next
      }
      count <- min(total_lines, capacity)
      for (index in seq_along(cells)) {
        if (!active[[index]]) next
        if (length(labels[[index]])) {
          graphics::text(
            rep(x[[index]], length(labels[[index]])),
            y - (seq_along(labels[[index]]) - 1L) * 0.018,
            labels[[index]], adj = c(0, 1), cex = 0.72, font = 2, col = muted
          )
        }
        value_count <- min(length(remaining[[index]]), count)
        if (value_count) {
          graphics::text(
            rep(x[[index]], value_count),
            y - 0.018 * label_count - (seq_len(value_count) - 1L) * 0.021,
            remaining[[index]][seq_len(value_count)],
            adj = c(0, 1), cex = 0.78, col = ink
          )
          remaining[[index]] <- remaining[[index]][-seq_len(value_count)]
        }
        started[[index]] <- TRUE
      }
      y <<- y - 0.018 * label_count - 0.021 * count - 0.022
      if (any(vapply(remaining, length, integer(1L)) > 0L)) new_page()
    }
    invisible(NULL)
  }

  paired_fields <- function(fields) {
    fields <- Filter(Negate(is.null), fields)
    if (!length(fields)) return(invisible(NULL))
    for (index in seq(1L, length(fields), by = 2L)) {
      paired_row(fields[[index]], if (index + 1L <= length(fields)) fields[[index + 1L]] else NULL)
    }
    invisible(NULL)
  }

  reference_field <- function(url) {
    url <- trimws(ppsv_pdf_scalar(url))
    if (!nzchar(url)) return(invisible(NULL))
    ensure_space(0.064)
    graphics::text(0.065, y, "Reference", adj = c(0, 1), cex = 0.72, font = 2, col = muted)
    # Keep the complete URL on one line so PDF readers can recognize it as a
    # link and users can copy it without inserted line breaks.
    width <- graphics::strwidth(url, units = "user", cex = 0.78)
    url_cex <- if (width > 0.87) 0.78 * 0.87 / width else 0.78
    graphics::text(0.065, y - 0.020, url, adj = c(0, 1), cex = url_cex, col = teal)
    y <<- y - 0.064
    invisible(NULL)
  }

  note <- function(text) {
    wrapped <- ppsv_pdf_wrap_text(ppsv_pdf_scalar(text), width = 0.87, cex = 0.72)
    height <- max(0.035, length(wrapped) * 0.020 + 0.012)
    ensure_space(height)
    graphics::text(
      0.065, y, paste(wrapped, collapse = "\n"),
      adj = c(0, 1), cex = 0.72, col = muted
    )
    y <<- y - height
  }

  new_page()
  code <- ppsv_pdf_first(request, c("request_code", "code"), "PPSV request")
  graphics::text(0.055, y, code, adj = c(0, 1), cex = 1.38, font = 2, col = navy)
  y <- y - 0.052
  summary_title <- if (identical(kind, "inquiry")) {
    ppsv_pdf_first(details, c("subject", "inquiry_subject"), "General inquiry / consultation")
  } else {
    ppsv_pdf_first(module, c("name"), ppsv_pdf_first(request, c("service_module_name", "service_module_slug"), "PPSV service request"))
  }
  subtitle <- paste0(if (identical(kind, "inquiry")) "Inquiry: " else "Service: ", summary_title)
  graphics::text(0.055, y, subtitle, adj = c(0, 1), cex = 0.92, font = 2, col = teal)
  y <- y - 0.054

  section("Contact information")
  paired_row(
    pdf_cell("Name", ppsv_pdf_first(request, c("contact_name", "submitter_name")), TRUE),
    pdf_cell("E-mail", ppsv_pdf_first(request, c("contact_email", "submitter_email")), TRUE)
  )
  paired_row(
    pdf_cell("Phone", ppsv_pdf_value(request, "phone"), TRUE),
    if (!identical(kind, "inquiry")) pdf_cell("Billing code", ppsv_pdf_value(request, "billing_code"), TRUE)
  )
  paired_row(
    pdf_cell("Modified", ppsv_pdf_first(request, c("updated_at", "created_at")), TRUE),
    pdf_cell("Technician", ppsv_pdf_value(request, "assignee_username"), TRUE)
  )
  paired_row(
    pdf_cell("Owner", ppsv_pdf_value(request, "owner_username"), TRUE),
    pdf_cell("Research group", ppsv_pdf_value(request, "research_group"), TRUE)
  )

  if (identical(kind, "inquiry")) {
    section("Inquiry")
    related <- ppsv_pdf_first(module, c("name"), ppsv_pdf_first(details, c("related_service_name", "related_service_module_slug")))
    paired_fields(list(
      pdf_cell("Related service", related, TRUE),
      pdf_cell("Subject", ppsv_pdf_first(details, c("subject", "inquiry_subject"), ppsv_pdf_value(request, "inquiry_subject")), TRUE),
      pdf_cell("Message", ppsv_pdf_first(details, c("message", "inquiry_message"), ppsv_pdf_value(request, "inquiry_message")), TRUE)
    ))
    reference_field(ppsv_pdf_value(module, "url"))
  } else {
    section("Scientific request")
    service_fields <- c(
      "protein_name", "uniprot_id", "source_organism",
      "expression_construct", "tags", "expression_host", "antibiotic_resistance",
      "storage_buffer", "references_previous_experiments", "amount_required_mg",
      "final_concentration_mg_ml", "delivery_state", "aliquot_size",
      "size_uncleaved_da", "size_cleaved_da", "cleavage_size",
      "sequence_uncleaved", "sequence_cleaved", "purification_strategy",
      "tag_removal_required", "localisation"
    )
    scientific_fields <- list()
    for (name in service_fields) {
      value <- ppsv_pdf_value(details, name, ppsv_pdf_value(request, name))
      if (identical(name, "tag_removal_required") && nzchar(value)) {
        value <- switch(value, `1` = "Yes", `0` = "No", value)
      }
      scientific_fields[[length(scientific_fields) + 1L]] <- pdf_cell(ppsv_pdf_label(name), value)
    }
    paired_fields(scientific_fields)
    reference_field(ppsv_pdf_value(module, "url"))
  }

  section("File manifest")
  if (!nrow(files)) {
    note("No request files recorded at report generation.")
  } else {
    for (index in seq_len(nrow(files))) {
      row <- files[index, , drop = FALSE]
      name <- ppsv_pdf_first(row, c("original_name", "name"), "Unnamed file")
      category <- ppsv_pdf_first(row, c("category", "kind"), "file")
      size <- ppsv_pdf_first(row, c("size_bytes", "size"), "0")
      checksum <- ppsv_pdf_first(row, c("sha256", "checksum"))
      archive <- ppsv_pdf_value(row, "archived_at")
      manifest <- paste0(category, " | ", size, " bytes")
      if (nzchar(checksum)) manifest <- paste0(manifest, " | SHA-256 ", checksum)
      if (nzchar(archive)) manifest <- paste0(manifest, " | archived ", archive)
      field(name, manifest, show_blank = TRUE)
    }
  }

  note(paste("Generated by the PPSV Project Management System for", code))
  grDevices::dev.off()
  on.exit(NULL, add = FALSE)
  normalizePath(file, winslash = "/", mustWork = TRUE)
}

render_request_pdf <- function(id, user, path, ctx = ppsv_default_context()) {
  request <- get_request(id, user, ctx)
  ppsv_require(user, "download_pdf", request)
  modules <- list_service_modules(active_only = FALSE, ctx = ctx)
  module_slug <- if (identical(request$request_kind, "inquiry")) {
    request$related_service_module_slug %||% ""
  } else {
    request$service_module_slug %||% ""
  }
  module <- modules[modules$slug == module_slug, , drop = FALSE]
  if (!nrow(module)) module <- NULL
  ppsv_write_request_pdf(
    request = request,
    details = request,
    status_history = request$status_history,
    files = request$files,
    module = module,
    file = path,
    logo_path = ctx$config$logo_path,
    footer_logo_path = file.path(ctx$config$app_dir, "www", "bcf_footer_logo.png"),
    public_url = ctx$config$public_url
  )
}
