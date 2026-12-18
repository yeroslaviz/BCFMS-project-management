library(shiny)
library(DBI)
library(RSQLite)
library(digest)
library(tools)

source("db_schema.R")

options(shiny.maxRequestSize = as.numeric(Sys.getenv("MS_MAX_UPLOAD_MB", "75")) * 1024^2)

dt_available <- requireNamespace("DT", quietly = TRUE)
if (dt_available) {
  DTOutput <- DT::DTOutput
  renderDT <- DT::renderDT
  datatable <- DT::datatable
  formatStyle <- DT::formatStyle
  formatCurrency <- DT::formatCurrency
  styleEqual <- DT::styleEqual
} else {
  DTOutput <- tableOutput
  renderDT <- renderTable
  datatable <- function(data, ...) data
  formatStyle <- function(table, ...) table
  formatCurrency <- function(table, ...) table
  styleEqual <- function(...) NULL
}

startup_db_error <- NULL
tryCatch(
  ms_initialize_database(reset = FALSE),
  error = function(e) startup_db_error <<- conditionMessage(e)
)

mail_available <- requireNamespace("mailR", quietly = TRUE)

to_bool <- function(x) {
  tolower(trimws(x %||% "")) %in% c("1", "true", "yes", "on")
}

auth_mode <- function() {
  tolower(trimws(Sys.getenv("AUTH_MODE", "local")))
}

is_ldap_mode <- function() {
  identical(auth_mode(), "ldap")
}

trust_proxy_auth_user_query <- function() {
  to_bool(Sys.getenv("TRUST_PROXY_AUTH_USER_QUERY", "0"))
}

scalar_text <- function(x, default = "") {
  if (is.null(x) || length(x) == 0 || is.na(x[[1]])) return(default)
  as.character(x[[1]])
}

trim_scalar <- function(x, default = "") {
  trimws(scalar_text(x, default))
}

non_empty <- function(x) {
  !is.null(x) && length(x) > 0 && !is.na(x[[1]]) && nzchar(trimws(as.character(x[[1]])))
}

first_non_empty <- function(..., default = "") {
  values <- trimws(as.character(c(...)))
  values <- values[!is.na(values) & nzchar(values)]
  if (length(values) == 0) default else values[[1]]
}

is_email_like <- function(value) {
  grepl("^[^@[:space:]]+@[^@[:space:]]+\\.[^@[:space:]]+$", trim_scalar(value))
}

role_is_admin <- function(role) {
  identical(ms_normalize_user_role(role), "admin")
}

role_can_edit_projects <- function(role) {
  ms_normalize_user_role(role) %in% c("admin", "technician")
}

role_can_manage_project_costs <- function(role) {
  role_is_admin(role)
}

submitted_status_requires_acceptance <- function(current_status, requested_status) {
  identical(trim_scalar(current_status), "Submitted") &&
    !trim_scalar(requested_status) %in% c("Submitted", "Accepted")
}

status_missing_facility_fields <- function(status, column_type, ms_machine) {
  measurement_statuses <- c(
    "MS-Measurement", "Data Analysis", "Results sent",
    "Measurement in progress", "Data analysis", "Data released", "Completed"
  )
  if (!(trim_scalar(status) %in% measurement_statuses)) return(character())
  fields <- c(
    "Column Type" = trim_scalar(column_type),
    "MS Machine" = trim_scalar(ms_machine)
  )
  names(fields)[!nzchar(fields)]
}

status_requires_data_acquisition <- function(status) {
  trim_scalar(status) %in% c(
    "MS-Measurement", "Data Analysis", "Results sent",
    "Measurement in progress", "Data analysis", "Data released", "Completed"
  )
}

project_status_choices <- function(project_type, current_status = "") {
  project_type <- trim_scalar(project_type)
  current_status <- trim_scalar(current_status)
  choices <- ms_status_options
  labels <- choices

  if (identical(project_type, "intact_mass")) {
    keep <- choices != "Sample prep"
    choices <- choices[keep]
    labels <- labels[keep]
    if (identical(current_status, "Sample prep")) {
      insert_after <- match("Sample arrival", choices)
      choices <- append(choices, "Sample prep", after = insert_after)
      labels <- append(labels, "Sample prep (legacy current status)", after = insert_after)
    }
  }

  if (nzchar(current_status) && !(current_status %in% choices)) {
    choices <- c(choices, current_status)
    labels <- c(labels, current_status)
  }
  stats::setNames(choices, labels)
}

data_acquisition_is_informative <- function(value) {
  value <- trim_scalar(value)
  nzchar(value) && !identical(tolower(value), "discuss with facility")
}

join_values <- function(x) {
  x <- x %||% character()
  x <- trimws(as.character(x))
  paste(x[nzchar(x)], collapse = "; ")
}

split_joined_values <- function(x) {
  value <- trim_scalar(x)
  if (!nzchar(value)) return(character())
  values <- trimws(strsplit(value, ";", fixed = TRUE)[[1]])
  values[nzchar(values)]
}

normalize_metabolomics_sample_type <- function(value, allowed_types = character()) {
  value <- trim_scalar(value)
  if (!nzchar(value)) return("")
  allowed_types <- trimws(as.character(allowed_types %||% character()))
  allowed_types <- allowed_types[nzchar(allowed_types)]
  direct_match <- match(tolower(value), tolower(allowed_types))
  if (!is.na(direct_match)) return(allowed_types[[direct_match]])

  key <- gsub("[^a-z0-9]+", "", tolower(value))
  aliases <- c(
    pellet = "Cell Pellet",
    cell = "Cell Pellet",
    cells = "Cell Pellet",
    cellpellet = "Cell Pellet",
    supernatant = "Supernatant",
    supernatent = "Supernatant",
    tissue = "Tissue",
    blood = "Blood",
    serum = "Serum",
    csf = "CSF"
  )
  normalized <- unname(aliases[key])
  if (length(normalized) == 0 || is.na(normalized) || !nzchar(normalized)) normalized <- value
  normalized_match <- match(tolower(normalized), tolower(allowed_types))
  if (!is.na(normalized_match)) allowed_types[[normalized_match]] else normalized
}

sample_type_counts_from_samples <- function(samples, sample_types = character()) {
  if (is.null(samples) || nrow(samples) == 0 || !("sample_type" %in% names(samples))) return(integer())
  values <- trimws(as.character(samples$sample_type))
  values <- values[!is.na(values) & nzchar(values)]
  if (length(values) == 0) return(integer())
  counts <- table(values)
  sample_types <- trimws(as.character(sample_types %||% character()))
  sample_types <- sample_types[nzchar(sample_types)]
  if (length(sample_types) == 0) return(stats::setNames(as.integer(counts), names(counts)))
  stats::setNames(vapply(sample_types, function(value) {
    position <- match(value, names(counts))
    if (is.na(position)) 0L else as.integer(counts[[position]])
  }, integer(1)), sample_types)
}

metabolomics_sample_details <- function(project) {
  sample_types <- split_joined_values(project$metabolomics_sample_type)
  if (length(sample_types) == 0) {
    return(data.frame(
      sample_type = character(),
      value_label = character(),
      value = character(),
      unit = character(),
      stringsAsFactors = FALSE
    ))
  }

  liquid_types <- c(
    sample_types[sample_types == "Supernatant"],
    sample_types[!sample_types %in% c("Cell Pellet", "Supernatant", "Tissue")]
  )
  liquid_values <- split_joined_values(project$metabolomics_supernatant_volume)
  liquid_units <- split_joined_values(project$metabolomics_supernatant_volume_unit)

  liquid_value_for <- function(sample_type, values) {
    position <- match(sample_type, liquid_types)
    if (is.na(position) || position > length(values)) "" else values[[position]]
  }

  details <- lapply(sample_types, function(sample_type) {
    if (identical(sample_type, "Cell Pellet")) {
      list(
        value_label = "Cell number",
        value = trim_scalar(project$metabolomics_cell_number),
        unit = trim_scalar(project$metabolomics_cell_number_unit)
      )
    } else if (identical(sample_type, "Tissue")) {
      list(
        value_label = "Sample amount",
        value = trim_scalar(project$metabolomics_tissue_weight),
        unit = trim_scalar(project$metabolomics_tissue_weight_unit)
      )
    } else {
      list(
        value_label = "Volume submitted",
        value = liquid_value_for(sample_type, liquid_values),
        unit = liquid_value_for(sample_type, liquid_units)
      )
    }
  })

  data.frame(
    sample_type = sample_types,
    value_label = vapply(details, `[[`, character(1), "value_label"),
    value = vapply(details, `[[`, character(1), "value"),
    unit = vapply(details, `[[`, character(1), "unit"),
    stringsAsFactors = FALSE
  )
}

metabolomics_value_with_unit <- function(value, unit) {
  parts <- c(trim_scalar(value), trim_scalar(unit))
  parts <- parts[nzchar(parts)]
  if (length(parts) == 0) "Not entered" else paste(parts, collapse = " ")
}

metabolomics_read_only_details_ui <- function(project) {
  details <- metabolomics_sample_details(project)
  if (nrow(details) == 0) return(NULL)

  div(
    class = "read-only-sample-type-details",
    lapply(seq_len(nrow(details)), function(i) {
      div(
        class = "sample-type-detail-card",
        h5(details$sample_type[[i]]),
        div(
          class = "sample-type-static-row",
          span(class = "sample-type-static-label", details$value_label[[i]]),
          span(
            class = "sample-type-static-value",
            metabolomics_value_with_unit(details$value[[i]], details$unit[[i]])
          )
        )
      )
    })
  )
}

split_full_name <- function(full_name, fallback_username = "") {
  full_name <- trimws(full_name %||% "")
  if (!nzchar(full_name)) full_name <- fallback_username

  username_match <- regexec("\\s*\\(([^()]*)\\)\\s*$", full_name, perl = TRUE)
  username_parts <- regmatches(full_name, username_match)[[1]]
  if (length(username_parts) == 2 &&
      nzchar(trimws(fallback_username)) &&
      identical(tolower(trimws(username_parts[[2]])), tolower(trimws(fallback_username)))) {
    full_name <- trimws(sub("\\s*\\([^()]*\\)\\s*$", "", full_name, perl = TRUE))
  }

  comma_parts <- trimws(strsplit(full_name, ",", fixed = TRUE)[[1]])
  comma_parts <- comma_parts[nzchar(comma_parts)]
  if (length(comma_parts) >= 2) {
    return(list(
      first = paste(comma_parts[-1], collapse = " "),
      last = comma_parts[[1]]
    ))
  }

  full_name <- trimws(gsub(",", " ", full_name, fixed = TRUE))
  parts <- strsplit(full_name, "\\s+")[[1]]
  if (length(parts) <= 1) {
    list(first = full_name, last = "")
  } else {
    list(first = parts[1], last = paste(parts[-1], collapse = " "))
  }
}

normalize_person_full_name <- function(full_name, fallback_username = "") {
  parts <- split_full_name(full_name, fallback_username)
  trimws(paste(parts$first, parts$last))
}

customer_labels <- function(full_names, usernames, fallback_names = "") {
  row_count <- max(length(full_names), length(usernames), length(fallback_names))
  if (row_count == 0) return(character())

  full_names <- rep_len(full_names, row_count)
  usernames <- rep_len(usernames, row_count)
  fallback_names <- rep_len(fallback_names, row_count)

  vapply(seq_len(row_count), function(i) {
    full_name <- trim_scalar(full_names[[i]])
    username <- trim_scalar(usernames[[i]])
    fallback_name <- trim_scalar(fallback_names[[i]])

    if (!nzchar(full_name) || identical(tolower(full_name), tolower(username))) {
      full_name <- fallback_name
    }
    if (!nzchar(full_name)) full_name <- username

    if (nzchar(full_name) && nzchar(username)) {
      paste0(full_name, " (", username, ")")
    } else {
      first_non_empty(full_name, username)
    }
  }, character(1))
}

project_type_table_label <- function(selected_type, sample_type, approach = "", fallback_type = "") {
  selected_type <- first_non_empty(selected_type, fallback_type)
  sample_type <- trim_scalar(sample_type)
  approach <- tolower(trim_scalar(approach))
  if (nzchar(approach)) selected_type <- paste(selected_type, approach, sep = ", ")
  if (nzchar(sample_type)) paste0(selected_type, " (", sample_type, ")") else selected_type
}

sanitize_path_part <- function(x) {
  x <- gsub("[^A-Za-z0-9._-]+", "_", trimws(x %||% ""))
  x <- gsub("_+", "_", x)
  x <- gsub("^_|_$", "", x)
  if (!nzchar(x)) "project" else substr(x, 1, 120)
}

safe_file_ext <- function(path) {
  tolower(tools::file_ext(path %||% ""))
}

sample_template_files <- c(
  intact_mass = "intact_template.xlsx",
  proteomics = "proteomics_template.xlsx",
  metabolomics = "metabolomics_template.xlsx"
)

sample_table_schemas <- list(
  intact_mass = list(
    header_row = 2L,
    data_start_row = 4L,
    headers = c("Tube ID", "Sample Name", "Concentration", "Expected mass", "Sequence", "Volume"),
    required_count = 4L
  ),
  proteomics = list(
    header_row = 2L,
    data_start_row = 4L,
    headers = c(
      "Sample Number", "Sample Name", "Condition", "Replicate", "Project Type", "Sample Type",
      "Concentration", "Concentration Unit", "Sample amount", "Sample amount Unit", "Comments"
    ),
    required_count = 6L,
    project_types = c(
      "Protein ID", "Protein Coverage / PTM", "Interaction Proteomics", "Total Proteome",
      "PTMomics (global; enrichment)", "Crosslinking", "Crosslinking (enrichment)"
    ),
    sample_types = c(
      "In Solution", "Gel Band /Gel Lane", "On-beads", "Cell Pellet", "Protein Pellet",
      "Supernatant", "Tissue", "ready-to-load (digested)",
      "ready-to-load (digested+desalted)", "Enrichment (PTM)"
    )
  ),
  metabolomics = list(
    header_row = 2L,
    data_start_row = 3L,
    headers = c(
      "Sample Number", "Sample Name", "Condition", "Replicate", "Sample Type",
      "Sample amount", "Sample amount Unit", "Comments"
    ),
    required_count = 5L,
    sample_types = c("Cell Pellet", "Supernatant", "Blood", "Serum", "CSF", "Tissue")
  )
)

sample_table_schema <- function(project_type) {
  schema <- sample_table_schemas[[trim_scalar(project_type)]]
  if (is.null(schema)) sample_table_schemas$proteomics else schema
}

template_path_for_project_type <- function(project_type) {
  filename <- unname(sample_template_files[trim_scalar(project_type)])
  if (is.na(filename) || !nzchar(filename)) filename <- unname(sample_template_files["proteomics"])
  file.path(Sys.getenv("MS_TEMPLATE_DIR", "templates"), filename)
}

project_type_template_label <- function(project_type) {
  labels <- c(
    intact_mass = "Intact",
    proteomics = "Proteomics",
    metabolomics = "Metabolomics"
  )
  label <- unname(labels[trim_scalar(project_type)])
  if (is.na(label) || !nzchar(label)) "Template" else label
}

html_escape <- function(value) {
  value <- scalar_text(value)
  value <- gsub("&", "&amp;", value, fixed = TRUE)
  value <- gsub("<", "&lt;", value, fixed = TRUE)
  value <- gsub(">", "&gt;", value, fixed = TRUE)
  value <- gsub('"', "&quot;", value, fixed = TRUE)
  value
}

status_is_data_released <- function(status) {
  tolower(trim_scalar(status)) %in% c("data released", "data release", "result sent", "results sent")
}

parse_optional_nonnegative_number <- function(value, label) {
  text <- trim_scalar(value)
  if (!nzchar(text)) return(list(valid = TRUE, empty = TRUE, value = NA_real_))
  number <- suppressWarnings(as.numeric(text))
  if (length(number) == 0 || is.na(number) || number < 0) {
    return(list(
      valid = FALSE,
      empty = FALSE,
      value = NA_real_,
      error = paste0(label, " must be a non-negative number, for example 125 or 125.50.")
    ))
  }
  list(valid = TRUE, empty = FALSE, value = number)
}

format_cost_value <- function(value) {
  number <- suppressWarnings(as.numeric(value))
  if (length(number) == 0 || is.na(number)) "To be confirmed" else sprintf("EUR %.2f", number)
}

format_euro <- function(value) {
  number <- suppressWarnings(as.numeric(value))
  if (length(number) == 0 || is.na(number) || !is.finite(number)) "€0.00" else sprintf("€%.2f", number)
}

parse_optional_currency <- function(value, label) {
  text <- trim_scalar(value)
  if (!nzchar(text)) return(list(valid = TRUE, empty = TRUE, value = 0))
  normalized <- gsub("(?i)EUR", "", text, perl = TRUE)
  normalized <- gsub("€", "", normalized, fixed = TRUE)
  normalized <- gsub("\\s+", "", normalized)
  if (grepl(",", normalized, fixed = TRUE) && !grepl(".", normalized, fixed = TRUE)) {
    normalized <- sub(",", ".", normalized, fixed = TRUE)
  }
  if (!grepl("^[+]?[0-9]+([.][0-9]+)?$", normalized)) {
    return(list(
      valid = FALSE,
      empty = FALSE,
      value = NA_real_,
      error = paste0(label, " must be a non-negative number, optionally with € or EUR.")
    ))
  }
  number <- suppressWarnings(as.numeric(normalized))
  if (is.na(number) || !is.finite(number) || number < 0) {
    return(list(
      valid = FALSE,
      empty = FALSE,
      value = NA_real_,
      error = paste0(label, " must be a non-negative number, optionally with € or EUR.")
    ))
  }
  list(valid = TRUE, empty = FALSE, value = number)
}

project_pricing_options <- function(project) {
  switch(
    scalar_text(project$project_type),
    proteomics = list(
      project_group = "proteomics_project_type",
      project_value = scalar_text(project$proteomics_project_type),
      sample_group = "proteomics_sample_type",
      sample_value = scalar_text(project$proteomics_sample_type)
    ),
    metabolomics = list(
      project_group = "metabolomics_analysis_type",
      project_value = scalar_text(project$metabolomics_analysis_type),
      sample_group = "metabolomics_sample_type",
      sample_value = scalar_text(project$metabolomics_sample_type)
    ),
    intact_mass = list(
      project_group = "intact_project_type",
      project_value = scalar_text(project$intact_project_type),
      sample_group = "intact_sample_type",
      sample_value = scalar_text(project$intact_sample_type)
    ),
    list(project_group = "", project_value = "", sample_group = "", sample_value = "")
  )
}

load_option_unit_cost <- function(con, option_group, option_value, default = 1) {
  if (!nzchar(trim_scalar(option_group)) || !nzchar(trim_scalar(option_value))) return(as.numeric(default))
  row <- dbGetQuery(con, "
    SELECT oc.cost
    FROM controlled_options co
    JOIN option_costs oc ON oc.controlled_option_id = co.id
    WHERE co.option_group = ? AND co.value = ?
    LIMIT 1
  ", params = list(option_group, option_value))
  if (nrow(row) == 0) as.numeric(default) else as.numeric(row$cost[[1]])
}

calculate_project_cost <- function(
  con,
  project,
  additional_cost = NULL,
  technical_replicates = NULL,
  use_snapshot = TRUE,
  samples = NULL
) {
  options <- project_pricing_options(project)
  snapshot_project_cost <- suppressWarnings(as.numeric(project$project_type_unit_cost %||% NA_real_))
  snapshot_sample_cost <- suppressWarnings(as.numeric(project$sample_type_unit_cost %||% NA_real_))
  project_values <- split_joined_values(options$project_value)
  sample_values <- split_joined_values(options$sample_value)
  if (length(project_values) == 0 && nzchar(trim_scalar(options$project_value))) project_values <- trim_scalar(options$project_value)
  if (length(sample_values) == 0 && nzchar(trim_scalar(options$sample_value))) sample_values <- trim_scalar(options$sample_value)

  has_samples <- !is.null(samples) && is.data.frame(samples) && nrow(samples) > 0
  biological_samples <- if (has_samples) nrow(samples) else suppressWarnings(as.integer(project$num_samples %||% 1L))
  if (is.na(biological_samples) || biological_samples < 1) biological_samples <- 1L
  technical_count <- if (is.null(technical_replicates)) {
    suppressWarnings(as.integer(project$technical_replicates %||% 0L))
  } else {
    suppressWarnings(as.integer(technical_replicates))
  }
  if (is.na(technical_count) || technical_count < 1) technical_count <- 1L

  first_or_empty <- function(values) if (length(values) == 0) "" else values[[1]]
  sample_column <- function(column_name, fallback) {
    values <- if (has_samples && column_name %in% names(samples)) {
      trimws(as.character(samples[[column_name]]))
    } else {
      rep("", biological_samples)
    }
    values[is.na(values)] <- ""
    values[!nzchar(values)] <- fallback
    values
  }
  row_project_types <- sample_column("project_type", first_or_empty(project_values))
  row_sample_types <- sample_column("sample_type", first_or_empty(sample_values))

  rate_for_rows <- function(column_name, option_group, option_values, project_snapshot) {
    rates <- rep(NA_real_, biological_samples)
    if (has_samples && isTRUE(use_snapshot) && column_name %in% names(samples)) {
      rates <- suppressWarnings(as.numeric(samples[[column_name]]))
    }
    use_project_snapshot <- isTRUE(use_snapshot) && length(project_snapshot) > 0 &&
      !is.na(project_snapshot[[1]]) && length(unique(option_values[nzchar(option_values)])) <= 1
    if (use_project_snapshot) rates[is.na(rates)] <- project_snapshot[[1]]
    missing <- is.na(rates)
    if (any(missing)) {
      rates[missing] <- vapply(
        option_values[missing],
        function(value) load_option_unit_cost(con, option_group, value),
        numeric(1)
      )
    }
    rates
  }
  row_project_costs <- rate_for_rows(
    "project_type_unit_cost", options$project_group, row_project_types, snapshot_project_cost
  )
  row_sample_costs <- rate_for_rows(
    "sample_type_unit_cost", options$sample_group, row_sample_types, snapshot_sample_cost
  )

  pair_data <- data.frame(
    project_type = row_project_types,
    sample_type = row_sample_types,
    project_unit_cost = row_project_costs,
    sample_unit_cost = row_sample_costs,
    stringsAsFactors = FALSE
  )
  pair_key <- interaction(
    pair_data$project_type,
    pair_data$sample_type,
    pair_data$project_unit_cost,
    pair_data$sample_unit_cost,
    drop = TRUE,
    lex.order = TRUE
  )
  split_pairs <- split(pair_data, pair_key, drop = TRUE)
  pair_rows <- do.call(rbind, lapply(split_pairs, function(rows) {
    project_type <- rows$project_type[[1]]
    sample_type <- rows$sample_type[[1]]
    label_parts <- c(project_type, sample_type)
    label_parts <- label_parts[nzchar(label_parts)]
    quantity <- nrow(rows)
    project_unit_cost <- rows$project_unit_cost[[1]]
    sample_unit_cost <- rows$sample_unit_cost[[1]]
    data.frame(
      project_type = project_type,
      sample_type = sample_type,
      label = if (length(label_parts) == 0) "Samples" else paste(label_parts, collapse = " / "),
      biological_samples = quantity,
      quantity = quantity,
      project_unit_cost = project_unit_cost,
      sample_unit_cost = sample_unit_cost,
      unit_cost = project_unit_cost + sample_unit_cost,
      project_subtotal = quantity * project_unit_cost,
      sample_subtotal = quantity * sample_unit_cost,
      subtotal = quantity * (project_unit_cost + sample_unit_cost),
      stringsAsFactors = FALSE
    )
  }))
  rownames(pair_rows) <- NULL
  project_subtotal <- sum(pair_rows$project_subtotal)
  sample_subtotal <- sum(pair_rows$sample_subtotal)
  billable_units <- biological_samples
  project_unit_cost <- if (biological_samples > 0) project_subtotal / biological_samples else 0
  sample_unit_cost <- if (biological_samples > 0) sample_subtotal / biological_samples else 0
  base_cost <- project_subtotal + sample_subtotal
  additional <- if (is.null(additional_cost)) {
    suppressWarnings(as.numeric(project$additional_cost %||% 0))
  } else {
    suppressWarnings(as.numeric(additional_cost))
  }
  if (is.na(additional) || !is.finite(additional) || additional < 0) additional <- 0
  list(
    biological_samples = biological_samples,
    technical_replicates = technical_count,
    billable_units = billable_units,
    project_label = options$project_value,
    sample_label = options$sample_value,
    pair_rows = pair_rows,
    sample_rows = pair_rows,
    sample_costs = data.frame(
      row_index = if (has_samples && "row_index" %in% names(samples)) samples$row_index else seq_len(biological_samples),
      project_type = row_project_types,
      sample_type = row_sample_types,
      project_type_unit_cost = row_project_costs,
      sample_type_unit_cost = row_sample_costs,
      stringsAsFactors = FALSE
    ),
    project_unit_cost = project_unit_cost,
    sample_unit_cost = sample_unit_cost,
    project_subtotal = project_subtotal,
    sample_subtotal = sample_subtotal,
    base_cost = base_cost,
    additional_cost = additional,
    total_cost = base_cost + additional
  )
}

cost_breakdown_sample_rows <- function(breakdown) {
  rows <- breakdown$pair_rows %||% breakdown$sample_rows
  if (!is.null(rows) && is.data.frame(rows) && nrow(rows) > 0) return(rows)
  data.frame(
    label = paste(c(first_non_empty(breakdown$project_label), first_non_empty(breakdown$sample_label))[nzchar(c(first_non_empty(breakdown$project_label), first_non_empty(breakdown$sample_label)))], collapse = " / "),
    biological_samples = suppressWarnings(as.integer(breakdown$biological_samples %||% 0)),
    quantity = suppressWarnings(as.integer(breakdown$billable_units %||% 0)),
    unit_cost = suppressWarnings(as.numeric(breakdown$project_unit_cost %||% 0)) + suppressWarnings(as.numeric(breakdown$sample_unit_cost %||% 0)),
    subtotal = suppressWarnings(as.numeric(breakdown$base_cost %||% 0)),
    stringsAsFactors = FALSE
  )
}

project_cost_breakdown_ui <- function(project, breakdown, additional_comment = "") {
  is_intact <- identical(scalar_text(project$project_type), "intact_mass")
  rows <- list(
    tags$tr(tags$th(if (is_intact) "Samples" else "Biological samples"), tags$td(breakdown$biological_samples))
  )
  sample_rows <- cost_breakdown_sample_rows(breakdown)
  rows <- c(rows, lapply(seq_len(nrow(sample_rows)), function(i) {
    tags$tr(
      tags$th(sample_rows$label[[i]]),
      tags$td(paste0(
        sample_rows$quantity[[i]], " × ", format_euro(sample_rows$unit_cost[[i]]),
        " = ", format_euro(sample_rows$subtotal[[i]])
      ))
    )
  }), list(
    tags$tr(class = "cost-breakdown-subtotal", tags$th("Base cost"), tags$td(format_euro(breakdown$base_cost))),
    tags$tr(
      tags$th("Additional cost"),
      tags$td(tagList(
        format_euro(breakdown$additional_cost),
        if (nzchar(trim_scalar(additional_comment))) tags$small(paste0(" — ", trim_scalar(additional_comment)))
      ))
    ),
    tags$tr(class = "cost-breakdown-total", tags$th("Total cost"), tags$td(format_euro(breakdown$total_cost)))
  ))
  div(
    class = "cost-breakdown",
    h4("Cost breakdown"),
    tags$table(class = "table table-condensed", tags$tbody(rows)),
    readonly_text_input("edit_total_cost", "Total cost", format_euro(breakdown$total_cost))
  )
}

field_label <- function(text, help, example = NULL) {
  help_text <- help
  if (!is.null(example) && nzchar(example)) {
    help_text <- paste0(help, " Example: ", example)
  }
  tags$span(
    text,
    tags$span(
      class = "field-help",
      tabindex = "0",
      role = "button",
      `aria-label` = paste0("Help: ", help_text),
      `aria-controls` = "field-help-popover",
      `aria-expanded` = "false",
      `data-help` = help_text,
      "?"
    )
  )
}

readonly_numeric_input <- function(input_id, label, value, min = NULL, step = 1) {
  htmltools::tagQuery(numericInput(
    input_id,
    label,
    value = value,
    min = min,
    step = step
  ))$
    find("input")$
    addAttrs(readonly = "readonly", `aria-readonly` = "true")$
    allTags()
}

readonly_text_input <- function(input_id, label, value) {
  htmltools::tagQuery(textInput(input_id, label, value = value))$
    find("input")$
    addAttrs(readonly = "readonly", `aria-readonly` = "true")$
    allTags()
}

warning_banner <- function(compact = FALSE) {
  div(
    class = if (compact) "submission-warning compact" else "submission-warning",
    strong("Warning: "),
    MS_SUBMISSION_WARNING
  )
}

guideline_panel <- function() {
  tagList(
    div(
      class = "guideline-panel",
      h3("Mass Spectrometry Core Facility"),
      p("The facility supports intact/native mass, proteomics, crosslinking-MS, and metabolomics/lipidomics workflows."),
      tags$ul(
        tags$li("Discuss the experiment, goal, and expectations with the facility before sample submission."),
        tags$li("For in-gel samples, provide the entire gel and a gel image indicating the bands to analyze."),
        tags$li("For recombinant, tagged, mutated, or non-standard proteins, upload a FASTA file."),
        tags$li("For proteomics samples requiring preparation, avoid Friday submissions unless arranged with the facility."),
        tags$li("For XL-MS, amine-free buffers are important; avoid Tris and ammonium salts.")
      ),
      p(tags$a(href = "mailto:ms-service@biochem.mpg.de", "ms-service@biochem.mpg.de"))
    )
  )
}

load_landing_text_blocks <- function(con, include_inactive = FALSE) {
  sql <- "
    SELECT id, block_key, title, body, display_order, is_active
    FROM landing_text_blocks
  "
  if (!isTRUE(include_inactive)) {
    sql <- paste(sql, "WHERE is_active = 1")
  }
  sql <- paste(sql, "ORDER BY display_order, title")
  dbGetQuery(con, sql)
}

render_landing_text_blocks <- function(blocks) {
  if (is.null(blocks) || nrow(blocks) == 0) return(NULL)
  div(
    class = "landing-text-grid",
    lapply(seq_len(nrow(blocks)), function(i) {
      body_lines <- strsplit(blocks$body[i] %||% "", "\n", fixed = TRUE)[[1]]
      body_lines <- body_lines[nzchar(trimws(body_lines))]
      div(
        class = "landing-text-block",
        h4(blocks$title[i]),
        if (length(body_lines) == 0) NULL else lapply(body_lines, function(line) {
          if (grepl("@", line) && grepl("^[^[:space:]]+@[^[:space:]]+$", trimws(line))) {
            p(tags$a(href = paste0("mailto:", trimws(line)), trimws(line)))
          } else {
            p(line)
          }
        })
      )
    })
  )
}

status_color <- function(status) {
  colors <- c(
    "Submitted" = "#D73027",
    "Accepted" = "#F46D43",
    "Sample arrival" = "#FDAE61",
    "Sample prep" = "#FEE08B",
    "MS-Measurement" = "#D9EF8B",
    "Data Analysis" = "#91CF60",
    "Results sent" = "#1A9850",
    "Under review" = "#F46D43",
    "Awaiting samples" = "#FDAE61",
    "Samples received" = "#FDAE61",
    "Measurement in progress" = "#D9EF8B",
    "Data analysis" = "#91CF60",
    "Data released" = "#1A9850",
    "Completed" = "#1A9850",
    "On hold" = "#D8D8D8",
    "Cancelled" = "#CC6677",
    "Legacy project" = "#E9ECEF"
  )
  colors[[status]] %||% "#E9ECEF"
}

status_badge <- function(status) {
  status <- scalar_text(status, "Submitted")
  span(
    class = "status-badge",
    style = paste0("background-color:", status_color(status), ";"),
    status
  )
}

date_only <- function(value) {
  value <- trim_scalar(value)
  if (!nzchar(value)) return("")
  if (grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}", value)) {
    return(substr(value, 1, 10))
  }
  parsed <- suppressWarnings(as.POSIXct(value))
  if (is.na(parsed)) value else format(parsed, "%Y-%m-%d")
}

project_modification_date <- function(project) {
  created_at <- trim_scalar(project$created_at)
  updated_at <- trim_scalar(project$updated_at)
  if (!nzchar(created_at) || !nzchar(updated_at)) return("")

  created_time <- suppressWarnings(as.POSIXct(created_at, tz = "UTC"))
  updated_time <- suppressWarnings(as.POSIXct(updated_at, tz = "UTC"))
  was_modified <- if (!is.na(created_time) && !is.na(updated_time)) {
    updated_time > created_time
  } else {
    !identical(updated_at, created_at)
  }
  if (isTRUE(was_modified)) date_only(updated_at) else ""
}

status_with_date <- function(status, changed_at, class = "status-date") {
  div(
    class = class,
    status_badge(status),
    span(class = "status-date-value", date_only(changed_at))
  )
}

with_con <- function(expr) {
  con <- ms_db_connect()
  on.exit(dbDisconnect(con), add = TRUE)
  force(expr)
}

insert_record <- function(con, table, values) {
  values <- values[!vapply(values, is.null, logical(1))]
  cols <- names(values)
  placeholders <- paste(rep("?", length(cols)), collapse = ", ")
  sql <- paste0("INSERT INTO ", table, " (", paste(cols, collapse = ", "), ") VALUES (", placeholders, ")")
  dbExecute(con, sql, params = unname(values))
  dbGetQuery(con, "SELECT last_insert_rowid() AS id")$id[1]
}

update_record <- function(con, table, values, where_sql, where_params = list()) {
  values <- values[!vapply(values, is.null, logical(1))]
  if (length(values) == 0) return(invisible(0))
  assignments <- paste(paste0(names(values), " = ?"), collapse = ", ")
  sql <- paste0("UPDATE ", table, " SET ", assignments, ", updated_at = STRFTIME('%Y-%m-%d %H:%M:%f', 'now') WHERE ", where_sql)
  dbExecute(con, sql, params = c(unname(values), where_params))
}

project_values_changed <- function(project, values) {
  normalize_value <- function(value) {
    if (is.null(value) || length(value) == 0 || is.na(value[[1]])) return(NA_character_)
    as.character(value[[1]])
  }
  any(vapply(names(values), function(field) {
    !identical(normalize_value(project[[field]]), normalize_value(values[[field]]))
  }, logical(1)))
}

load_choice_values <- function(con, option_group, fallback = character()) {
  rows <- dbGetQuery(
    con,
    "SELECT value FROM controlled_options WHERE option_group = ? AND is_active = 1 ORDER BY display_order, value",
    params = list(option_group)
  )
  values <- rows$value
  if (length(values) == 0 && length(fallback) > 0) values <- fallback
  values
}

priced_option_group_labels <- c(
  proteomics_project_type = "Proteomics — Project Type",
  proteomics_sample_type = "Proteomics — Sample Type",
  metabolomics_analysis_type = "Metabolomics — Project Type",
  metabolomics_sample_type = "Metabolomics — Sample Type",
  intact_project_type = "Intact — Project Type",
  intact_sample_type = "Intact — Sample Type"
)

priced_option_groups_by_project_type <- list(
  proteomics = c("proteomics_project_type", "proteomics_sample_type"),
  metabolomics = c("metabolomics_analysis_type", "metabolomics_sample_type"),
  intact_mass = c("intact_project_type", "intact_sample_type")
)

dropdown_option_group_labels <- c(
  intact_project_type = "Project Type",
  intact_sample_type = "Sample Type",
  proteomics_project_type = "Project Type",
  proteomics_sample_type = "Sample Type",
  proteomics_acquisition_mode = "Acquisition Mode",
  proteomics_quantification_strategy = "Quantification Strategy",
  silac_amino_acids = "SILAC Amino Acids",
  digestion_enzyme = "Digestion Enzyme",
  ptm_variable_modifications = "PTMs / Variable Modifications",
  crosslinker = "Crosslinker",
  metabolomics_analysis_type = "Project Type",
  metabolomics_sample_type = "Sample Type",
  metabolomics_approach = "Acquisition Approach",
  metabolomics_acquisition_mode = "Acquisition Mode",
  concentration_determination = "Concentration Determination",
  concentration_method = "Concentration Method",
  volume_unit = "Volume Unit",
  column_type = "Column Type",
  ms_machine = "MS Machine"
)

dropdown_option_groups_by_project_type <- list(
  proteomics = c(
    "proteomics_project_type", "proteomics_sample_type",
    "proteomics_acquisition_mode", "proteomics_quantification_strategy",
    "silac_amino_acids", "digestion_enzyme", "ptm_variable_modifications",
    "crosslinker", "concentration_determination", "concentration_method",
    "volume_unit"
  ),
  metabolomics = c(
    "metabolomics_analysis_type", "metabolomics_sample_type",
    "metabolomics_approach", "metabolomics_acquisition_mode", "volume_unit"
  ),
  all = c("column_type", "ms_machine"),
  intact_mass = c(
    "intact_project_type", "intact_sample_type",
    "concentration_determination", "concentration_method", "volume_unit"
  )
)

dropdown_option_group_choices <- function(project_type, current = "") {
  groups <- if (identical(trim_scalar(project_type), "general")) {
    c("column_type", "ms_machine")
  } else {
    dropdown_option_groups_by_project_type[[trim_scalar(project_type)]]
  }
  if (is.null(groups)) groups <- character()
  current <- trim_scalar(current)
  if (nzchar(current) && !(current %in% groups)) groups <- c(groups, current)
  labels <- unname(dropdown_option_group_labels[groups])
  labels[is.na(labels) | !nzchar(labels)] <- groups[is.na(labels) | !nzchar(labels)]
  stats::setNames(groups, labels)
}

load_admin_option_costs <- function(con, project_type = "") {
  groups <- priced_option_groups_by_project_type[[trim_scalar(project_type)]]
  if (is.null(groups)) groups <- ms_priced_option_groups
  placeholders <- paste(rep("?", length(groups)), collapse = ", ")
  rows <- dbGetQuery(con, paste0("
    SELECT co.id AS controlled_option_id, co.option_group, co.value, oc.cost
    FROM controlled_options co
    JOIN option_costs oc ON oc.controlled_option_id = co.id
    WHERE co.option_group IN (", placeholders, ")
      AND co.is_active = 1
    ORDER BY co.option_group, co.display_order, co.value
  "), params = as.list(groups))
  rows$group <- unname(priced_option_group_labels[rows$option_group])
  rows[, c("controlled_option_id", "group", "value", "cost"), drop = FALSE]
}

choice_values_with_current <- function(con, option_group, current = "", fallback = character()) {
  values <- load_choice_values(con, option_group, fallback)
  current <- trim_scalar(current)
  if (nzchar(current) && !(current %in% values)) values <- c(values, current)
  values
}

limited_text_input <- function(input_id, label, value = "", max_length = 500L) {
  div(
    class = "form-group shiny-input-container",
    tags$label(`for` = input_id, label),
    tags$input(
      id = input_id,
      type = "text",
      class = "form-control",
      value = scalar_text(value),
      maxlength = as.integer(max_length)
    ),
    tags$small(class = "form-text text-muted", paste0("Maximum ", max_length, " characters."))
  )
}

project_option_display <- function(value, other_value) {
  value <- trim_scalar(value)
  other_value <- trim_scalar(other_value)
  if (identical(value, "Other") && nzchar(other_value)) paste0("Other: ", other_value) else value
}

load_reference_values <- function(con) {
  rows <- dbGetQuery(
    con,
    "SELECT name FROM reference_organisms WHERE is_active = 1 ORDER BY name"
  )
  rows$name
}

load_project_types <- function(con) {
  dbGetQuery(
    con,
    "SELECT slug, name, color, description FROM project_types WHERE is_active = 1 ORDER BY display_order"
  )
}

budget_holder_group_label <- function(holders) {
  if (is.null(holders) || nrow(holders) == 0) return(character())
  trimws(paste(holders$name %||% "", holders$surname %||% ""))
}

load_budget_holder_choices <- function(con) {
  holders <- dbGetQuery(
    con,
    "SELECT id, name, surname, cost_center, email FROM budget_holders ORDER BY surname, name, cost_center"
  )
  labels <- paste(holders$name, holders$surname, "-", holders$cost_center)
  list(values = holders, choices = setNames(as.character(holders$id), labels))
}

load_budget_holders <- function(con) {
  dbGetQuery(
    con,
    "SELECT id, name, surname, cost_center, email FROM budget_holders ORDER BY name, surname, cost_center"
  )
}

normalize_group_key <- function(value) {
  value <- trimws(as.character(value %||% ""))
  tolower(value)
}

extract_ldap_group_id <- function(ou_value) {
  ou_value <- trim_scalar(ou_value)
  if (!nzchar(ou_value)) return("")
  matches <- regmatches(ou_value, regexec("\\(([^\\)]+)\\)", ou_value))
  if (length(matches) > 0 && length(matches[[1]]) > 1) {
    ou_value <- trimws(matches[[1]][2])
  }
  ou_value <- sub("^[[:space:]]*(cn|ou)=([^,]+).*$", "\\2", ou_value, ignore.case = TRUE)
  trimws(ou_value)
}

extract_group_key_from_ou <- function(ou_value) {
  sub("^b[_-]", "", extract_ldap_group_id(ou_value), ignore.case = TRUE)
}

is_facility_ldap_group <- function(ou_value) {
  configured <- Sys.getenv("LDAP_FACILITY_GROUPS", "b_ms,b_ngs")
  facility_groups <- trimws(unlist(strsplit(configured, "[,;[:space:]]+")))
  facility_groups <- tolower(facility_groups[nzchar(facility_groups)])
  tolower(extract_ldap_group_id(ou_value)) %in% facility_groups
}

match_facility_billing_group <- function(holders, group_values) {
  if (is.null(holders) || nrow(holders) == 0) return(NULL)
  facility_values <- group_values[vapply(group_values, is_facility_ldap_group, logical(1))]
  group_ids <- unique(tolower(vapply(facility_values, extract_ldap_group_id, character(1))))
  mappings <- ms_facility_billing_groups[
    tolower(ms_facility_billing_groups$ldap_group) %in% group_ids,
    ,
    drop = FALSE
  ]
  if (nrow(mappings) != 1) return(NULL)

  group_label <- trimws(paste(mappings$name[[1]], mappings$surname[[1]]))
  rows <- holders[
    budget_holder_group_label(holders) == group_label &
      vapply(holders$cost_center, normalize_cost_center_key, character(1)) ==
        normalize_cost_center_key(mappings$cost_center[[1]]),
    ,
    drop = FALSE
  ]
  if (nrow(rows) != 1) return(NULL)
  list(group_label = group_label, cost_center = mappings$cost_center[[1]])
}

match_budget_holder_group <- function(holders, group_value) {
  if (is.null(holders) || nrow(holders) == 0) return("")
  full_names <- budget_holder_group_label(holders)
  name_norm <- normalize_group_key(holders$name)
  surname_norm <- normalize_group_key(holders$surname)
  full_norm <- normalize_group_key(full_names)

  group_values <- as.character(group_value %||% character())
  group_values <- group_values[!is.na(group_values) & nzchar(trimws(group_values))]
  for (value in group_values) {
    if (is_facility_ldap_group(value)) next
    key_norm <- normalize_group_key(extract_group_key_from_ou(value))
    if (!nzchar(key_norm)) next
    idx <- which(full_norm == key_norm)
    if (length(idx) == 0) idx <- which(name_norm == key_norm)
    if (length(idx) == 0) idx <- which(surname_norm == key_norm)
    if (length(idx) == 0) idx <- which(grepl(key_norm, full_norm, fixed = TRUE))
    if (length(idx) > 0) return(full_names[idx[1]])
  }
  facility <- match_facility_billing_group(holders, group_values)
  if (!is.null(facility)) return(facility$group_label)
  ""
}

map_group_from_ldap_ou <- function(ou_value, con) {
  holders <- tryCatch(load_budget_holders(con), error = function(e) data.frame())
  match_budget_holder_group(holders, ou_value)
}

budget_holder_group_choices <- function(holders) {
  labels <- unique(budget_holder_group_label(holders))
  labels <- labels[nzchar(labels)]
  setNames(labels, labels)
}

normalize_cost_center_key <- function(value) {
  toupper(gsub("[^A-Z0-9]", "", trim_scalar(value)))
}

match_budget_holder_id <- function(holders, group_value, cost_center = "") {
  if (is.null(holders) || nrow(holders) == 0) return("")
  group_label <- match_budget_holder_group(holders, group_value)
  rows <- budget_holders_for_group(holders, group_label)
  if (nrow(rows) == 0) return("")

  cost_key <- normalize_cost_center_key(cost_center)
  if (nzchar(cost_key)) {
    row_keys <- vapply(rows$cost_center, normalize_cost_center_key, character(1))
    idx <- which(row_keys == cost_key)
    if (length(idx) == 1) return(as.character(rows$id[[idx]]))
  }

  if (nrow(rows) == 1) as.character(rows$id[[1]]) else ""
}

budget_holders_for_group <- function(holders, group_label) {
  if (is.null(holders) || nrow(holders) == 0 || !nzchar(trim_scalar(group_label))) {
    return(holders[0, , drop = FALSE])
  }
  holders[budget_holder_group_label(holders) == trim_scalar(group_label), , drop = FALSE]
}

budget_holder_group_for_id <- function(con, budget_id) {
  budget_id <- suppressWarnings(as.integer(budget_id))
  if (is.na(budget_id)) return("")
  row <- dbGetQuery(
    con,
    "SELECT name, surname FROM budget_holders WHERE id = ? LIMIT 1",
    params = list(budget_id)
  )
  if (nrow(row) == 0) "" else budget_holder_group_label(row)
}

budget_holder_notice_ui <- function(holders, selected_group, selected_budget_id = NULL) {
  rows <- budget_holders_for_group(holders, selected_group)
  if (nrow(rows) == 0) return(NULL)

  notices <- list()
  cost_centers <- unique(trimws(as.character(rows$cost_center %||% "")))
  cost_centers <- cost_centers[nzchar(cost_centers)]
  if (length(cost_centers) > 1) {
    notices <- c(notices, list(
      div(class = "alert alert-info", "This PI / Group has multiple cost centers. Please verify the correct Billing Group.")
    ))
  }

  selected_id <- suppressWarnings(as.integer(selected_budget_id))
  if (length(selected_id) == 1 && !is.na(selected_id)) {
    selected <- rows[rows$id == selected_id, , drop = FALSE]
    if (nrow(selected) > 0) {
      cc <- trim_scalar(selected$cost_center[[1]])
      cc_norm <- toupper(gsub("[^A-Z0-9]", "", cc))
      if (!nzchar(cc) || identical(cc_norm, "NA")) {
        notices <- c(notices, list(
          div(class = "alert alert-warning", "No cost center is set for this Billing Group. Please notify the core facility.")
        ))
      }
    }
  }

  if (length(notices) == 0) NULL else tagList(notices)
}

load_staff_choices <- function(con, include_blank = TRUE) {
  staff <- dbGetQuery(con, "
    SELECT id, username, full_name, role
    FROM users
    WHERE (role IN ('admin', 'technician') OR COALESCE(is_admin, 0) = 1)
      AND lower(username) != 'admin'
    ORDER BY role DESC, full_name, username
  ")
  if (nrow(staff) == 0) {
    labels <- character()
  } else {
    full_names <- trimws(as.character(staff$full_name %||% ""))
    full_names[is.na(full_names)] <- ""
    display_names <- ifelse(nzchar(full_names), full_names, staff$username)
    labels <- paste0(display_names, " (", staff$role, ")")
  }
  choices <- setNames(as.character(staff$id), labels)
  if (isTRUE(include_blank)) choices <- c("Unassigned" = "", choices)
  choices
}

load_project_technicians <- function(con, project_id) {
  dbGetQuery(con, "
    SELECT pt.user_id, COALESCE(NULLIF(u.full_name, ''), u.username) AS display_name,
           pt.assigned_at, pt.assigned_by
    FROM project_technicians pt
    JOIN users u ON u.id = pt.user_id
    WHERE pt.project_id = ?
    ORDER BY lower(COALESCE(NULLIF(u.full_name, ''), u.username)), pt.user_id
  ", params = list(project_id))
}

project_technician_names_sql <- "
  COALESCE((
    SELECT group_concat(technician_name, ', ')
    FROM (
      SELECT COALESCE(NULLIF(u.full_name, ''), u.username) AS technician_name
      FROM project_technicians assigned
      JOIN users u ON u.id = assigned.user_id
      WHERE assigned.project_id = p.id
      ORDER BY lower(COALESCE(NULLIF(u.full_name, ''), u.username)), u.id
    )
  ), '')
"

parse_ldap_uris <- function(uri_string) {
  uri_string <- trim_scalar(uri_string)
  if (!nzchar(uri_string)) return(character())
  uris <- trimws(unlist(strsplit(uri_string, "[,[:space:]]+")))
  uris[nzchar(uris)]
}

ldap_escape_filter_value <- function(value) {
  value <- as.character(value %||% "")
  value <- gsub("\\\\", "\\\\5c", value)
  value <- gsub("\\*", "\\\\2a", value)
  value <- gsub("\\(", "\\\\28", value)
  value <- gsub("\\)", "\\\\29", value)
  value
}

normalize_ldap_lines <- function(lines) {
  if (is.null(lines) || length(lines) == 0) return(character())
  lines <- gsub("\r", "", lines, fixed = TRUE)
  out <- character()
  for (line in lines) {
    if (grepl("^[ \t]", line) && length(out) > 0) {
      out[length(out)] <- paste0(out[length(out)], sub("^[ \t]+", "", line))
    } else {
      out <- c(out, line)
    }
  }
  out
}

parse_ldapsearch_output <- function(lines, key, all = FALSE) {
  lines <- normalize_ldap_lines(lines)
  if (length(lines) == 0 || !nzchar(trim_scalar(key))) return(NULL)
  safe_key <- gsub("([\\^\\$\\.|\\?\\*\\+\\(\\)\\[\\]\\{\\}\\\\])", "\\\\\\1", key)
  pattern <- paste0("^", safe_key, "(;[^:]*)?::?[[:space:]]*(.*)$")
  matches <- regexec(pattern, lines, ignore.case = TRUE)
  match_list <- regmatches(lines, matches)
  values <- vapply(match_list, function(m) if (length(m) > 2) m[3] else NA_character_, character(1))
  values <- values[!is.na(values) & nzchar(values)]
  if (length(values) == 0) NULL else if (isTRUE(all)) unique(values) else values[1]
}

ldapsearch_lookup <- function(uri, base_dn, filter, attrs, bind_dn = "", bind_pw = "") {
  ldapsearch_cmd <- Sys.getenv("LDAPSEARCH_PATH", "ldapsearch")
  args <- c("-LLL", "-x", "-H", uri, "-b", base_dn)

  pw_file <- NULL
  if (nzchar(bind_dn) && nzchar(bind_pw)) {
    pw_file <- tempfile("ldap_pw_")
    writeLines(bind_pw, pw_file)
    Sys.chmod(pw_file, "600")
    args <- c(args, "-D", bind_dn, "-y", pw_file)
  }
  on.exit({
    if (!is.null(pw_file) && file.exists(pw_file)) unlink(pw_file)
  }, add = TRUE)

  args <- c(args, filter, attrs)
  shell_args <- shQuote(args)
  output <- tryCatch(
    system2(ldapsearch_cmd, args = shell_args, stdout = TRUE, stderr = TRUE),
    warning = function(w) {
      out <- conditionMessage(w)
      attr(out, "status") <- 1L
      out
    },
    error = function(e) {
      out <- conditionMessage(e)
      attr(out, "status") <- 1L
      out
    }
  )

  if (to_bool(Sys.getenv("LDAP_DEBUG", "0"))) {
    cat(
      "LDAP DEBUG: ldapsearch",
      "uri=", uri,
      "status=", attr(output, "status") %||% 0,
      "\n",
      file = stderr()
    )
    flush.console()
  }

  status <- attr(output, "status")
  if (!is.null(status) && status != 0) return(character())
  output
}

ldap_lookup_user <- function(username) {
  attrs <- list(email = NULL, phone = NULL, ou = NULL, cost_center = NULL, full_name = NULL)
  username <- trim_scalar(username)
  if (!nzchar(username)) return(attrs)

  default_uri <- paste(
    "ldaps://ldapserv1.biochem.mpg.de",
    "ldaps://ldapserv2.biochem.mpg.de",
    "ldaps://ldapserv3.biochem.mpg.de",
    sep = ","
  )
  ldap_uris <- parse_ldap_uris(Sys.getenv("LDAP_URI", default_uri))
  ldap_base_dn <- Sys.getenv("LDAP_BASE_DN", "dc=biochem,dc=mpg,dc=de")
  attr_uid <- Sys.getenv("LDAP_ATTR_UID", "uid")
  attr_mail <- Sys.getenv("LDAP_ATTR_MAIL", "mail")
  attr_phone <- Sys.getenv("LDAP_ATTR_PHONE", "telephoneNumber")
  attr_ou <- Sys.getenv("LDAP_ATTR_OU", "ou")
  attr_cost_center <- Sys.getenv("LDAP_ATTR_COST_CENTER", "departmentNumber")
  attr_cn <- Sys.getenv("LDAP_ATTR_CN", "cn")
  attr_given <- Sys.getenv("LDAP_ATTR_GIVENNAME", "givenName")
  attr_sn <- Sys.getenv("LDAP_ATTR_SN", "sn")
  bind_dn <- Sys.getenv("LDAP_BIND_DN", "")
  bind_pw <- Sys.getenv("LDAP_BIND_PW", "")

  if (length(ldap_uris) == 0 || !nzchar(ldap_base_dn)) return(attrs)

  filter <- sprintf("(&(%s=%s)(objectClass=posixAccount))", attr_uid, ldap_escape_filter_value(username))
  lookup_attrs <- unique(c(attr_mail, attr_phone, attr_ou, attr_cost_center, attr_cn, attr_given, attr_sn))
  lookup_attrs <- lookup_attrs[nzchar(lookup_attrs)]

  for (uri in ldap_uris) {
    lines <- ldapsearch_lookup(uri, ldap_base_dn, filter, lookup_attrs, bind_dn, bind_pw)
    if (length(lines) == 0) next

    attrs$email <- parse_ldapsearch_output(lines, attr_mail)
    attrs$phone <- parse_ldapsearch_output(lines, attr_phone)
    attrs$ou <- parse_ldapsearch_output(lines, attr_ou, all = TRUE)
    attrs$cost_center <- parse_ldapsearch_output(lines, attr_cost_center)
    attrs$full_name <- parse_ldapsearch_output(lines, attr_cn)
    if (!nzchar(trim_scalar(attrs$full_name))) {
      given <- parse_ldapsearch_output(lines, attr_given)
      sn <- parse_ldapsearch_output(lines, attr_sn)
      attrs$full_name <- trimws(paste(given %||% "", sn %||% ""))
      if (!nzchar(attrs$full_name)) attrs$full_name <- NULL
    }
    if (nzchar(trim_scalar(attrs$full_name))) {
      attrs$full_name <- normalize_person_full_name(attrs$full_name, username)
    }

    if (any(vapply(attrs, function(x) nzchar(trim_scalar(x)), logical(1)))) {
      break
    }
  }

  if (to_bool(Sys.getenv("LDAP_DEBUG", "0"))) {
    cat(
      "LDAP DEBUG: attrs",
      "user=", username,
      "email=", attrs$email %||% "<missing>",
      "phone=", attrs$phone %||% "<missing>",
      "ou=", paste(attrs$ou %||% "<missing>", collapse = ","),
      "cost_center=", attrs$cost_center %||% "<missing>",
      "full_name=", attrs$full_name %||% "<missing>",
      "\n",
      file = stderr()
    )
    flush.console()
  }

  attrs
}

ensure_user <- function(con, username, full_name = NULL, email = NULL, phone = NULL, group = NULL, cost_center = NULL) {
  username <- trimws(username)
  row <- dbGetQuery(con, "SELECT * FROM users WHERE lower(username) = lower(?) LIMIT 1", params = list(username))
  if (nrow(row) == 0) {
    insert_record(con, "users", list(
      username = username,
      full_name = full_name %||% username,
      password = ms_hash_password("ldap-only"),
      email = email %||% paste0(username, "@biochem.mpg.de"),
      phone = phone %||% "",
      research_group = group %||% "",
      cost_center = cost_center %||% "",
      role = "user",
      is_admin = 0L
    ))
    row <- dbGetQuery(con, "SELECT * FROM users WHERE lower(username) = lower(?) LIMIT 1", params = list(username))
  }
  row
}

should_fill_profile_value <- function(current, replacement, placeholder = "") {
  current <- trim_scalar(current)
  replacement <- trim_scalar(replacement)
  if (!nzchar(replacement)) return(FALSE)
  !nzchar(current) || (nzchar(placeholder) && identical(tolower(current), tolower(placeholder)))
}

ensure_ldap_user <- function(con, username) {
  username <- trim_scalar(username)
  attrs <- ldap_lookup_user(username)
  attrs$email <- trim_scalar(attrs$email)
  attrs$phone <- trim_scalar(attrs$phone)
  ldap_groups <- as.character(attrs$ou %||% character())
  ldap_groups <- ldap_groups[!is.na(ldap_groups) & nzchar(trimws(ldap_groups))]
  attrs$cost_center <- trim_scalar(attrs$cost_center)
  attrs$full_name <- trim_scalar(attrs$full_name)

  mapped_group <- map_group_from_ldap_ou(ldap_groups, con)
  holders <- tryCatch(load_budget_holders(con), error = function(e) data.frame())
  facility_billing <- match_facility_billing_group(holders, ldap_groups)
  if (!is.null(facility_billing) && identical(mapped_group, facility_billing$group_label)) {
    attrs$cost_center <- facility_billing$cost_center
  }
  attrs$ou <- if (nzchar(mapped_group)) mapped_group else trim_scalar(ldap_groups)

  row <- ensure_user(
    con,
    username,
    full_name = if (nzchar(attrs$full_name)) attrs$full_name else NULL,
    email = if (nzchar(attrs$email)) attrs$email else NULL,
    phone = if (nzchar(attrs$phone)) attrs$phone else NULL,
    group = if (nzchar(attrs$ou)) attrs$ou else NULL,
    cost_center = if (nzchar(attrs$cost_center)) attrs$cost_center else NULL
  )

  updates <- list()
  current_group <- trim_scalar(row$research_group[[1]])
  if (nzchar(attrs$ou) && !identical(current_group, attrs$ou)) {
    updates$research_group <- attrs$ou
  }

  if (nzchar(attrs$cost_center) && !identical(trim_scalar(row$cost_center[[1]]), attrs$cost_center)) {
    updates$cost_center <- attrs$cost_center
  }

  if (should_fill_profile_value(row$email[[1]], attrs$email, paste0(username, "@biochem.mpg.de"))) {
    updates$email <- attrs$email
  }
  if (should_fill_profile_value(row$phone[[1]], attrs$phone)) {
    updates$phone <- attrs$phone
  }
  current_full_name <- trim_scalar(row$full_name[[1]])
  current_full_name_is_legacy_ldap <- grepl(",", current_full_name, fixed = TRUE) ||
    grepl("\\([^()]+\\)\\s*$", current_full_name, perl = TRUE)
  if (should_fill_profile_value(current_full_name, attrs$full_name, username) ||
      (nzchar(attrs$full_name) && current_full_name_is_legacy_ldap)) {
    updates$full_name <- attrs$full_name
  }

  if (length(updates) > 0) {
    update_record(con, "users", updates, "id = ?", list(row$id[[1]]))
    row <- dbGetQuery(con, "SELECT * FROM users WHERE id = ? LIMIT 1", params = list(row$id[[1]]))
  }

  row
}

project_code_prefixes <- c(
  proteomics = "Pr",
  metabolomics = "Me",
  intact_mass = "In"
)

next_project_code <- function(con, project_type) {
  project_type <- trim_scalar(project_type)
  prefix <- unname(project_code_prefixes[project_type])
  if (is.na(prefix) || !nzchar(prefix)) {
    stop("Cannot generate a project code for unknown project type: ", project_type)
  }

  code_pattern <- paste0(prefix, "%")
  rows <- dbGetQuery(con, "
    SELECT project_code
    FROM projects
    WHERE project_code LIKE ?
  ", params = list(code_pattern))
  codes <- rows$project_code %||% character()
  code_regex <- paste0("^", prefix, "[0-9]+$")
  codes <- codes[grepl(code_regex, codes)]
  nums <- suppressWarnings(as.integer(sub(paste0("^", prefix), "", codes)))
  nums <- nums[!is.na(nums)]
  paste0(prefix, sprintf("%06d", max(c(0L, nums)) + 1L))
}

project_summary_text <- function(project, samples = NULL) {
  is_intact_project <- identical(scalar_text(project$project_type), "intact_mass")
  lines <- c(
    paste("Project code:", scalar_text(project$project_code)),
    paste("Project name:", scalar_text(project$project_name)),
    paste("Project type:", scalar_text(project$project_type_name, scalar_text(project$project_type))),
    paste("Responsible user:", scalar_text(project$responsible_user)),
    paste("Submitter:", scalar_text(project$submitter_name)),
    paste("Submitter email:", scalar_text(project$submitter_email)),
    paste("Submission date:", scalar_text(project$submission_date)),
    paste("Submission time:", scalar_text(project$submission_time)),
    if (!is_intact_project) c(
      paste("Biological samples:", scalar_text(project$num_samples)),
      paste("Technical replicates:", scalar_text(project$technical_replicates, "0"))
    ),
    paste("Buffer / solvent:", scalar_text(project$sample_buffer)),
    paste("Concentration determination:", paste(trim_scalar(project$concentration_determination), trim_scalar(project$concentration_method))),
    paste("Volume submitted:", paste(trim_scalar(project$sample_volume), trim_scalar(project$sample_volume_unit))),
    paste("Sample amount:", scalar_text(project$sample_amount)),
    paste("Biological question:", scalar_text(project$sample_notes)),
    paste("Special requirements:", scalar_text(project$special_requirements)),
    paste("Column type:", project_option_display(project$column_type, project$column_type_other)),
    paste("MS machine:", project_option_display(project$ms_machine, project$ms_machine_other)),
    paste("Data acquisition:", scalar_text(project$data_acquisition))
  )

  if (scalar_text(project$project_type) == "intact_mass") {
    lines <- c(lines,
      paste("Intact project type:", scalar_text(project$intact_project_type)),
      paste("Sample type:", scalar_text(project$intact_sample_type)),
      paste("Stoichiometry:", scalar_text(project$intact_stoichiometry)),
      paste("Sequence / name / structure:", scalar_text(project$intact_sequence_name_structure)),
      paste("Expected mass:", scalar_text(project$intact_expected_mass_da)),
      paste("Tags / modifications:", scalar_text(project$intact_tags_modifications))
    )
  }

  if (scalar_text(project$project_type) == "proteomics") {
    lines <- c(lines,
      paste("Proteomics project type:", scalar_text(project$proteomics_project_type)),
      paste("Proteomics sample type:", scalar_text(project$proteomics_sample_type)),
      paste("Acquisition mode:", scalar_text(project$proteomics_acquisition_mode)),
      paste("Quantification:", scalar_text(project$proteomics_quantification_strategy)),
      paste("SILAC amino acids:", scalar_text(project$proteomics_silac_amino_acids)),
      paste("Species:", scalar_text(project$proteomics_species)),
      paste("Expression host:", scalar_text(project$proteomics_expression_host)),
      paste("Digestion enzyme:", scalar_text(project$proteomics_digestion_enzyme)),
      paste("Other digestion description:", scalar_text(project$proteomics_digestion_enzyme_other)),
      paste("PTMs / variable modifications:", scalar_text(project$proteomics_ptms)),
      paste("Crosslinker:", scalar_text(project$proteomics_crosslinker))
    )
  }

  if (scalar_text(project$project_type) == "metabolomics") {
    lines <- c(lines,
      paste("Metabolomics analysis type:", scalar_text(project$metabolomics_analysis_type)),
      paste("Acquisition Approach:", scalar_text(project$metabolomics_approach)),
      paste("Sample type:", scalar_text(project$metabolomics_sample_type)),
      paste("Cell number:", paste(trim_scalar(project$metabolomics_cell_number), trim_scalar(project$metabolomics_cell_number_unit))),
      paste("Supernatant volume:", paste(trim_scalar(project$metabolomics_supernatant_volume), trim_scalar(project$metabolomics_supernatant_volume_unit))),
      paste("Tissue weight:", paste(trim_scalar(project$metabolomics_tissue_weight), trim_scalar(project$metabolomics_tissue_weight_unit))),
      paste("Species:", scalar_text(project$metabolomics_species)),
      paste("Targeted analyte text:", scalar_text(project$metabolomics_targeted_analyte_text))
    )
  }

  if (!is.null(samples) && nrow(samples) > 0) {
    lines <- c(lines, "", "Sample overview:")
    for (i in seq_len(nrow(samples))) {
      lines <- c(lines, paste(
        samples$tube_id[i] %||% "",
        samples$condition[i] %||% "",
        samples$replicate[i] %||% "",
        ifelse(as.integer(samples$is_control[i] %||% 0) == 1, "control", "sample"),
        samples$description[i] %||% "",
        sep = " | "
      ))
    }
  }

  paste(lines, collapse = "\n")
}

draw_pdf_lines <- function(lines, title, file) {
  grDevices::pdf(file, width = 8.27, height = 11.69)
  on.exit(grDevices::dev.off(), add = TRUE)

  new_page <- function() {
    graphics::plot.new()
    graphics::par(mar = c(0, 0, 0, 0))
    graphics::text(0.05, 0.96, title, adj = c(0, 1), cex = 1.25, font = 2)
    graphics::text(0.05, 0.925, format(Sys.time(), "%Y-%m-%d %H:%M"), adj = c(0, 1), cex = 0.75, col = "#555555")
    0.88
  }

  y <- new_page()
  for (line in lines) {
    wrapped <- if (nzchar(line)) strwrap(line, width = 92) else ""
    for (part in wrapped) {
      if (y < 0.06) y <- new_page()
      graphics::text(0.05, y, part, adj = c(0, 1), cex = 0.82)
      y <- y - 0.028
    }
    y <- y - 0.008
  }
}

project_cost_breakdown_snapshot <- function(project) {
  biological_samples <- suppressWarnings(as.integer(project$num_samples %||% 1L))
  if (is.na(biological_samples) || biological_samples < 1) biological_samples <- 1L
  is_intact <- identical(scalar_text(project$project_type), "intact_mass")
  technical_replicates <- if (is_intact) 1L else suppressWarnings(as.integer(project$technical_replicates %||% 0L))
  if (is.na(technical_replicates) || technical_replicates < 1) technical_replicates <- 1L
  billable_units <- biological_samples
  project_unit_cost <- suppressWarnings(as.numeric(project$project_type_unit_cost %||% 0))
  sample_unit_cost <- suppressWarnings(as.numeric(project$sample_type_unit_cost %||% 0))
  additional_cost <- suppressWarnings(as.numeric(project$additional_cost %||% 0))
  if (is.na(project_unit_cost)) project_unit_cost <- 0
  if (is.na(sample_unit_cost)) sample_unit_cost <- 0
  if (is.na(additional_cost)) additional_cost <- 0
  options <- project_pricing_options(project)
  project_subtotal <- billable_units * project_unit_cost
  sample_subtotal <- billable_units * sample_unit_cost
  pair_label <- c(options$project_value, options$sample_value)
  pair_label <- pair_label[nzchar(trimws(pair_label))]
  list(
    biological_samples = biological_samples,
    technical_replicates = technical_replicates,
    billable_units = billable_units,
    project_label = options$project_value,
    sample_label = options$sample_value,
    pair_rows = data.frame(
      label = if (length(pair_label) == 0) "Samples" else paste(pair_label, collapse = " / "),
      biological_samples = biological_samples,
      quantity = billable_units,
      project_unit_cost = project_unit_cost,
      sample_unit_cost = sample_unit_cost,
      unit_cost = project_unit_cost + sample_unit_cost,
      project_subtotal = project_subtotal,
      sample_subtotal = sample_subtotal,
      subtotal = project_subtotal + sample_subtotal,
      stringsAsFactors = FALSE
    ),
    project_unit_cost = project_unit_cost,
    sample_unit_cost = sample_unit_cost,
    project_subtotal = project_subtotal,
    sample_subtotal = sample_subtotal,
    base_cost = project_subtotal + sample_subtotal,
    additional_cost = additional_cost,
    total_cost = project_subtotal + sample_subtotal + additional_cost
  )
}

write_project_report_pdf <- function(
  project,
  samples,
  files,
  file,
  document_type = "report",
  cost_breakdown = NULL,
  include_costs = TRUE,
  include_samples = TRUE
) {
  accent <- trim_scalar(project$project_type_color, "#88CCEE")
  if (!grepl("^#[0-9A-Fa-f]{6}$", accent)) accent <- "#88CCEE"
  title <- switch(
    document_type,
    invoice = "Mass Spectrometry Project Invoice",
    cost_estimate = "Mass Spectrometry Cost Estimate",
    updated_report = "Updated Mass Spectrometry Project Report",
    "Sample submission sheet"
  )
  if (is.null(cost_breakdown)) cost_breakdown <- project_cost_breakdown_snapshot(project)
  is_project_report <- document_type %in% c("report", "updated_report")
  pdf_currency <- function(value) {
    number <- suppressWarnings(as.numeric(value))
    if (is.na(number) || !is.finite(number)) "EUR 0.00" else sprintf("EUR %.2f", number)
  }

  footer_logo_paths <- c(
    file.path("www", "bcf_footer_logo.png"),
    file.path("ms-app", "www", "bcf_footer_logo.png")
  )
  footer_logo_paths <- footer_logo_paths[file.exists(footer_logo_paths)]
  if (length(footer_logo_paths) == 0) {
    stop("The BCF report footer logo could not be found.")
  }
  if (!requireNamespace("png", quietly = TRUE)) {
    stop("The png package is required to render the BCF report footer logo.")
  }
  footer_logo <- tryCatch(
    png::readPNG(footer_logo_paths[[1]]),
    error = function(error) NULL
  )
  if (is.null(footer_logo)) {
    stop("The BCF report footer logo could not be loaded.")
  }

  grDevices::pdf(file, width = 8.27, height = 11.69, family = "Helvetica")
  on.exit(grDevices::dev.off(), add = TRUE)

  page_number <- 0L
  y <- 0
  navy <- "#243746"
  text_color <- "#263238"
  muted <- "#607D8B"
  footer_line <- "#CBD8DC"
  pale <- grDevices::adjustcolor(accent, alpha.f = 0.18)

  new_page <- function() {
    page_number <<- page_number + 1L
    graphics::plot.new()
    graphics::par(mar = c(0, 0, 0, 0), xpd = NA)
    graphics::rect(0, 0.885, 1, 1, col = navy, border = NA)
    graphics::rect(0, 0.875, 1, 0.885, col = accent, border = NA)
    graphics::text(0.055, 0.955, title, adj = c(0, 0.5), col = "white", cex = 1.35, font = 2)
    graphics::text(
      0.055, 0.91,
      paste(
        scalar_text(project$project_code, "Project"),
        scalar_text(project$project_type_name, scalar_text(project$project_type)),
        sep = "  |  "
      ),
      adj = c(0, 0.5), col = "#E8EEF2", cex = 0.82
    )
    graphics::segments(0.055, 0.055, 0.945, 0.055, col = footer_line, lwd = 0.8)
    graphics::text(
      0.055, 0.035,
      paste(
        "MSCF request report",
        paste("Page", page_number),
        "https://mscf-vm.biochem.mpg.de/mscf-app",
        sep = " | "
      ),
      adj = c(0, 0.5), col = muted, cex = 0.5
    )
    footer_logo_height <- 0.032
    footer_logo_width <- footer_logo_height * (11.69 / 8.27) *
      (dim(footer_logo)[[2]] / dim(footer_logo)[[1]])
    graphics::rasterImage(
      footer_logo,
      0.945 - footer_logo_width,
      0.035 - footer_logo_height / 2,
      0.945,
      0.035 + footer_logo_height / 2,
      interpolate = TRUE
    )
    y <<- 0.84
  }

  ensure_space <- function(height) {
    if (y - height < 0.07) new_page()
  }

  section <- function(label) {
    ensure_space(0.14)
    graphics::rect(0.05, y - 0.038, 0.95, y, col = pale, border = NA)
    graphics::rect(0.05, y - 0.038, 0.058, y, col = accent, border = NA)
    graphics::text(0.07, y - 0.019, label, adj = c(0, 0.5), col = navy, cex = 0.9, font = 2)
    y <<- y - 0.052
  }

  key_value <- function(label, value) {
    value <- trim_scalar(value)
    if (!nzchar(value) && (is_project_report || identical(document_type, "cost_estimate"))) return(invisible(NULL))
    if (!nzchar(value)) value <- "Not entered"
    wrapped <- strwrap(value, width = 72)
    if (length(wrapped) == 0) wrapped <- ""
    row_height <- max(0.031, length(wrapped) * 0.022 + 0.008)
    ensure_space(row_height)
    graphics::text(0.065, y - 0.012, label, adj = c(0, 1), col = muted, cex = 0.72, font = 2)
    for (i in seq_along(wrapped)) {
      graphics::text(0.31, y - 0.012 - (i - 1) * 0.022, wrapped[[i]], adj = c(0, 1), col = text_color, cex = 0.78)
    }
    y <<- y - row_height
  }

  paired_key_values <- function(left_label, left_value, right_label, right_value) {
    left_value <- trim_scalar(left_value, "Not entered")
    right_value <- trim_scalar(right_value, "Not entered")
    ensure_space(0.031)
    graphics::text(0.065, y - 0.012, left_label, adj = c(0, 1), col = muted, cex = 0.72, font = 2)
    graphics::text(0.25, y - 0.012, left_value, adj = c(0, 1), col = text_color, cex = 0.78)
    graphics::text(0.53, y - 0.012, right_label, adj = c(0, 1), col = muted, cex = 0.72, font = 2)
    graphics::text(0.78, y - 0.012, right_value, adj = c(0, 1), col = text_color, cex = 0.78)
    y <<- y - 0.031
  }

  cost_row <- function(label, calculation, amount, total = FALSE) {
    ensure_space(0.036)
    fill <- if (isTRUE(total)) accent else if ((round(y * 1000) %% 2) == 0) "#F6F8F9" else "white"
    graphics::rect(0.06, y - 0.032, 0.94, y, col = fill, border = "#E3E8EB")
    graphics::text(0.075, y - 0.016, label, adj = c(0, 0.5), col = text_color, cex = 0.74, font = if (total) 2 else 1)
    graphics::text(0.57, y - 0.016, calculation, adj = c(1, 0.5), col = text_color, cex = 0.7)
    graphics::text(0.925, y - 0.016, amount, adj = c(1, 0.5), col = text_color, cex = 0.76, font = if (total) 2 else 1)
    y <<- y - 0.032
  }

  has_report_values <- function(...) {
    values <- unlist(list(...), use.names = FALSE)
    any(nzchar(trimws(as.character(values[!is.na(values)]))))
  }

  volume_with_unit <- function(volume, unit) {
    volume <- trim_scalar(volume)
    unit <- trim_scalar(unit)
    if (!nzchar(volume)) return("")
    paste(volume, unit)
  }

  new_page()
  section("Project overview")
  key_value("Project ID", scalar_text(project$project_code))
  key_value("Project type", scalar_text(project$project_type_name, scalar_text(project$project_type)))
  key_value("Status", scalar_text(project$status))
  modification_date <- if (is_project_report) project_modification_date(project) else ""
  if (nzchar(modification_date)) {
    paired_key_values(
      "Submission date",
      scalar_text(project$submission_date),
      "Modified project",
      modification_date
    )
  } else {
    key_value("Submission date", scalar_text(project$submission_date))
  }

  section("Contact and billing")
  key_value("Submitter", scalar_text(project$submitter_name))
  key_value("Responsible user", scalar_text(project$responsible_user))
  key_value("Email", scalar_text(project$submitter_email))
  key_value("Telephone", scalar_text(project$submitter_phone, scalar_text(project$phone)))
  key_value("PI / Group", trimws(paste(trim_scalar(project$budget_name), trim_scalar(project$budget_surname))))
  key_value("Cost center", scalar_text(project$cost_center))

  section("Sample Information")
  key_value("Biological samples", scalar_text(project$num_samples))
  if (!identical(scalar_text(project$project_type), "intact_mass")) {
    key_value("Technical replicates", scalar_text(project$technical_replicates, "0"))
  }
  type_options <- project_pricing_options(project)
  key_value("Project type", type_options$project_value)
  is_metabolomics_report <- identical(scalar_text(project$project_type), "metabolomics") && is_project_report
  if (!is_metabolomics_report) {
    key_value("Sample type", type_options$sample_value)
  }
  if (is_project_report) {
    key_value("Buffer / solvent", scalar_text(project$sample_buffer))
    if (is_metabolomics_report) {
      metabolomics_details <- metabolomics_sample_details(project)
      metabolomics_counts <- sample_type_counts_from_samples(
        samples,
        metabolomics_details$sample_type
      )
      for (i in seq_len(nrow(metabolomics_details))) {
        sample_type <- metabolomics_details$sample_type[[i]]
        sample_count <- if (sample_type %in% names(metabolomics_counts)) {
          metabolomics_counts[[sample_type]]
        } else {
          0L
        }
        count_text <- if (sample_count == 1L) "1 sample" else paste(sample_count, "samples")
        key_value(
          sample_type,
          paste(
            paste0(count_text, ";"),
            metabolomics_details$value_label[[i]],
            metabolomics_value_with_unit(
              metabolomics_details$value[[i]],
              metabolomics_details$unit[[i]]
            )
          )
        )
      }
    } else {
      key_value("Sample amount", scalar_text(project$sample_amount))
      key_value("Volume", volume_with_unit(project$sample_volume, project$sample_volume_unit))
    }
  }

  if (is_project_report) {
    type_specific_values <- switch(
      scalar_text(project$project_type),
      intact_mass = c(project$intact_sequence_name_structure, project$intact_expected_mass_da, project$intact_stoichiometry, project$intact_tags_modifications),
      proteomics = c(project$proteomics_acquisition_mode, project$proteomics_quantification_strategy, project$proteomics_species, project$proteomics_expression_host, project$proteomics_digestion_enzyme, project$proteomics_digestion_enzyme_other, project$proteomics_ptms, project$proteomics_crosslinker),
      metabolomics = c(project$metabolomics_analysis_type, project$metabolomics_approach, project$metabolomics_species, project$metabolomics_targeted_analyte_text),
      character()
    )
    if (has_report_values(type_specific_values)) {
      section("Data Analysis")
      if (identical(scalar_text(project$project_type), "intact_mass")) {
        key_value("Sequence / name / structure", scalar_text(project$intact_sequence_name_structure))
        key_value("Expected mass [Da]", scalar_text(project$intact_expected_mass_da))
        key_value("Stoichiometry", scalar_text(project$intact_stoichiometry))
        key_value("Tags / modifications", scalar_text(project$intact_tags_modifications))
      } else if (identical(scalar_text(project$project_type), "proteomics")) {
        key_value("Acquisition mode", scalar_text(project$proteomics_acquisition_mode))
        key_value("Quantification strategy", scalar_text(project$proteomics_quantification_strategy))
        key_value("Species", scalar_text(project$proteomics_species))
        key_value("Expression host", scalar_text(project$proteomics_expression_host))
        key_value("Digestion enzyme", scalar_text(project$proteomics_digestion_enzyme))
        key_value("Other digestion description", scalar_text(project$proteomics_digestion_enzyme_other))
        key_value("PTMs / modifications", scalar_text(project$proteomics_ptms))
        key_value("Crosslinker", scalar_text(project$proteomics_crosslinker))
      } else if (identical(scalar_text(project$project_type), "metabolomics")) {
        key_value("Analysis type", scalar_text(project$metabolomics_analysis_type))
        key_value("Acquisition Approach", scalar_text(project$metabolomics_approach))
        key_value("Species", scalar_text(project$metabolomics_species))
        key_value("Targeted analytes", scalar_text(project$metabolomics_targeted_analyte_text))
      }
    }
  }

  if (is_project_report) {
    if (has_report_values(project$sample_notes, project$special_requirements, project$report_notes)) {
      section("Biological question and requirements")
      key_value("Biological question", scalar_text(project$sample_notes))
      key_value("Special requirements", scalar_text(project$special_requirements))
      key_value("Report notes", scalar_text(project$report_notes))
    }
  }

  if (isTRUE(include_costs)) {
  if (identical(document_type, "cost_estimate")) new_page()
  section("Cost breakdown")
  cost_row("Biological samples", "", as.character(cost_breakdown$biological_samples))
  sample_cost_rows <- cost_breakdown_sample_rows(cost_breakdown)
  for (i in seq_len(nrow(sample_cost_rows))) {
    cost_row(
      sample_cost_rows$label[[i]],
      paste(sample_cost_rows$quantity[[i]], "x", pdf_currency(sample_cost_rows$unit_cost[[i]])),
      pdf_currency(sample_cost_rows$subtotal[[i]])
    )
  }
  cost_row("Base cost", "", pdf_currency(cost_breakdown$base_cost))
  cost_row(
    "Additional cost",
    substr(trim_scalar(project$additional_cost_comment), 1, 45),
    pdf_currency(cost_breakdown$additional_cost)
  )
  cost_row("Total cost", "", pdf_currency(cost_breakdown$total_cost), total = TRUE)
  }

  if (identical(document_type, "invoice")) {
    section("Invoice addresses")
    key_value("Invoice recipient", scalar_text(project$invoice_recipient_address))
    key_value("Institute", scalar_text(project$invoice_institute_address, MS_INSTITUTE_ADDRESS))
  }

  if (isTRUE(include_samples) && !is.null(samples) && nrow(samples) > 0) {
    section("Sample overview")
    for (i in seq_len(nrow(samples))) {
      sample_label <- first_non_empty(samples$tube_id[[i]], paste("Sample", i))
      detail_parts <- c(
        if ("sample_type" %in% names(samples)) trim_scalar(samples$sample_type[[i]]) else "",
        trim_scalar(samples$condition[[i]]),
        if (nzchar(trim_scalar(samples$replicate[[i]]))) paste("replicate", trim_scalar(samples$replicate[[i]])) else "",
        if (as.integer(samples$is_control[[i]] %||% 0) == 1) "control" else "",
        trim_scalar(samples$description[[i]])
      )
      sample_detail <- paste(detail_parts[nzchar(detail_parts)], collapse = " | ")
      key_value(sample_label, sample_detail)
    }
  }

  if (identical(document_type, "invoice")) {
    section("Important information")
    ensure_space(0.06)
    graphics::text(0.065, y - 0.012, "Sample retention", adj = c(0, 1), col = "#C00000", cex = 0.72, font = 2)
    graphics::text(0.31, y - 0.012, strwrap(MS_SUBMISSION_WARNING, width = 72)[[1]], adj = c(0, 1), col = "#C00000", cex = 0.78)
    y <<- y - 0.04
  }
}

log_email <- function(con, project_id, recipients, subject, status, error_message = "") {
  dbExecute(con, "
    INSERT INTO email_logs (project_id, sent_to, subject, sent_at, status, error_message)
    VALUES (?, ?, ?, CURRENT_TIMESTAMP, ?, ?)
  ", params = list(
    project_id %||% NA,
    paste(recipients, collapse = ", "),
    subject,
    status,
    error_message
  ))
}

mail_smtp_config <- function() {
  host <- first_non_empty(
    Sys.getenv("SMTP_HOST", ""),
    Sys.getenv("MS_SMTP_HOST", ""),
    "msx.biochem.mpg.de"
  )
  port <- suppressWarnings(as.numeric(first_non_empty(
    Sys.getenv("SMTP_PORT", ""),
    Sys.getenv("MS_SMTP_PORT", ""),
    "25"
  )))
  if (is.na(port)) port <- 25
  username <- first_non_empty(Sys.getenv("SMTP_USER", ""), Sys.getenv("MS_SMTP_USER", ""))
  password <- first_non_empty(Sys.getenv("SMTP_PASSWORD", ""), Sys.getenv("MS_SMTP_PASSWORD", ""))

  smtp <- list(
    host.name = host,
    port = port,
    ssl = to_bool(first_non_empty(Sys.getenv("SMTP_SSL", ""), Sys.getenv("MS_SMTP_SSL", ""), "0")),
    tls = to_bool(first_non_empty(Sys.getenv("SMTP_TLS", ""), Sys.getenv("MS_SMTP_TLS", ""), "0"))
  )
  authenticate <- nzchar(username)
  if (authenticate) {
    smtp$user.name <- username
    smtp$passwd <- password
  }

  list(smtp = smtp, authenticate = authenticate)
}

normalize_recipients <- function(recipients) {
  recipients <- unique(trimws(as.character(recipients %||% character())))
  recipients <- recipients[!is.na(recipients) & nzchar(recipients)]
  recipients[vapply(recipients, is_email_like, logical(1))]
}

recipient_domain_allowed <- function(recipient) {
  allowed <- trimws(unlist(strsplit(Sys.getenv("MS_EMAIL_ALLOWED_DOMAINS", ""), ",")))
  allowed <- tolower(allowed[nzchar(allowed)])
  if (length(allowed) == 0) return(TRUE)
  domain <- sub("^.*@", "", tolower(trim_scalar(recipient)))
  domain %in% allowed
}

send_mail_safe <- function(con, project_id, recipients, subject, body, attachments = NULL, html = FALSE) {
  requested_recipients <- unique(trimws(as.character(recipients %||% character())))
  requested_recipients <- requested_recipients[!is.na(requested_recipients) & nzchar(requested_recipients)]
  invalid_recipients <- requested_recipients[!vapply(requested_recipients, is_email_like, logical(1))]
  recipients <- normalize_recipients(requested_recipients)
  blocked_recipients <- recipients[!vapply(recipients, recipient_domain_allowed, logical(1))]
  recipients <- recipients[vapply(recipients, recipient_domain_allowed, logical(1))]
  attachments <- as.character(attachments %||% character())
  attachments <- attachments[!is.na(attachments) & nzchar(attachments) & file.exists(attachments)]

  if (length(invalid_recipients) > 0) {
    log_email(con, project_id, invalid_recipients, subject, "skipped", "Invalid email address")
  }
  if (length(blocked_recipients) > 0) {
    log_email(con, project_id, blocked_recipients, subject, "skipped", "Recipient domain not allowed by MS_EMAIL_ALLOWED_DOMAINS")
  }

  if (length(recipients) == 0) {
    log_email(con, project_id, requested_recipients, subject, "skipped", "No valid recipients")
    return(list(success = FALSE, error = "No recipients"))
  }

  if (!isTRUE(mail_available) || Sys.getenv("MS_DISABLE_EMAIL", "0") == "1") {
    log_email(con, project_id, recipients, subject, "skipped", "mailR unavailable or email disabled")
    return(list(success = TRUE, skipped = TRUE))
  }

  smtp_config <- mail_smtp_config()

  results <- lapply(recipients, function(recipient) {
    tryCatch({
    mail_args <- list(
      from = MS_MAIL_FROM,
      to = recipient,
      subject = subject,
      body = body,
      smtp = smtp_config$smtp,
      authenticate = smtp_config$authenticate,
      send = TRUE,
      encoding = "utf-8",
      html = isTRUE(html)
    )
    if (length(attachments) > 0) mail_args$attach.files <- attachments
    do.call(mailR::send.mail, mail_args)
    log_email(con, project_id, recipient, subject, "sent", "")
    list(success = TRUE, recipient = recipient)
  }, error = function(e) {
    log_email(con, project_id, recipient, subject, "failed", conditionMessage(e))
    list(success = FALSE, recipient = recipient, error = conditionMessage(e))
  })
  })

  successes <- vapply(results, function(x) isTRUE(x$success), logical(1))
  if (any(successes)) {
    return(list(
      success = TRUE,
      partial = any(!successes) || length(invalid_recipients) > 0 || length(blocked_recipients) > 0,
      failed = results[!successes],
      skipped = c(invalid_recipients, blocked_recipients)
    ))
  }

  first_error <- results[[1]]$error %||% "Email sending failed for all recipients"
  list(success = FALSE, error = first_error, failed = results)
}

queue_mail_delivery <- function(con, project_id, delivery_type, recipients, subject, body, attachment_path = "", html = FALSE, error_message = "") {
  dbExecute(con, "INSERT OR IGNORE INTO mail_delivery_queue
    (project_id, delivery_type, recipients, subject, body, attachment_path, html, attempts, next_attempt_at, status, last_error)
    VALUES (?, ?, ?, ?, ?, ?, ?, 0, datetime('now', '+5 minutes'), 'pending', ?)",
    params = list(project_id, delivery_type, paste(recipients, collapse = ","), subject, body, attachment_path, as.integer(isTRUE(html)), error_message))
}

process_pending_mail_deliveries <- function(con) {
  rows <- dbGetQuery(con, "SELECT * FROM mail_delivery_queue WHERE status = 'pending' AND datetime(next_attempt_at) <= datetime('now') AND attempts < 10 ORDER BY id")
  for (i in seq_len(nrow(rows))) {
    row <- rows[i, ]
    dbExecute(con, "UPDATE mail_delivery_queue SET attempts = attempts + 1 WHERE id = ?", params = list(row$id))
    result <- send_mail_safe(con, row$project_id, strsplit(row$recipients, ",", fixed = TRUE)[[1]], row$subject, row$body,
      attachments = row$attachment_path, html = as.logical(row$html))
    if (isTRUE(result$success)) {
      dbExecute(con, "UPDATE mail_delivery_queue SET status = 'sent', sent_at = CURRENT_TIMESTAMP WHERE id = ?", params = list(row$id))
    } else if (row$attempts + 1 >= 10) {
      dbExecute(con, "UPDATE mail_delivery_queue SET status = 'failed', last_error = ? WHERE id = ?", params = list(result$error %||% "Email failed", row$id))
      alert <- unique(c(MS_POOL_FALLBACK_EMAIL, trim_scalar(MS_BIOINFORMATICS_ALERT_EMAIL)))
      alert <- alert[nzchar(alert)]
      if (length(alert) > 0) send_mail_safe(con, row$project_id, alert, paste("Mail delivery failed", row$project_id), paste("Delivery failed after 10 attempts:\n", result$error %||% "unknown error"))
    } else {
      dbExecute(con, "UPDATE mail_delivery_queue SET next_attempt_at = datetime('now', '+5 minutes'), last_error = ? WHERE id = ?", params = list(result$error %||% "Email failed", row$id))
    }
  }
  invisible(TRUE)
}

resolve_project_user_contact <- function(con, project) {
  user_id <- suppressWarnings(as.integer(project$user_id[[1]] %||% NA_integer_))
  owner <- data.frame()
  if (!is.na(user_id)) {
    owner <- dbGetQuery(
      con,
      "SELECT username, full_name, email, phone FROM users WHERE id = ? LIMIT 1",
      params = list(user_id)
    )
  }

  owner_name <- if (nrow(owner) > 0) trim_scalar(owner$full_name[[1]]) else ""
  owner_username <- if (nrow(owner) > 0) trim_scalar(owner$username[[1]]) else ""
  owner_email <- if (nrow(owner) > 0) trim_scalar(owner$email[[1]]) else ""
  owner_phone <- if (nrow(owner) > 0) trim_scalar(owner$phone[[1]]) else ""
  email_candidates <- normalize_recipients(c(
    scalar_text(project$submitter_email),
    owner_email,
    if (is_email_like(project$responsible_user)) trim_scalar(project$responsible_user) else ""
  ))

  list(
    name = first_non_empty(
      owner_name,
      scalar_text(project$submitter_name),
      owner_username,
      scalar_text(project$responsible_user),
      "user"
    ),
    email = if (length(email_candidates) > 0) email_candidates[[1]] else "",
    phone = owner_phone
  )
}

resolve_project_user_email <- function(con, project) {
  normalize_recipients(resolve_project_user_contact(con, project)$email)
}

project_type_sample_description <- function(project) {
  project_type <- scalar_text(project$project_type_name, scalar_text(project$project_type, "Project"))
  selected_project_type <- switch(
    scalar_text(project$project_type),
    intact_mass = scalar_text(project$intact_project_type),
    proteomics = scalar_text(project$proteomics_project_type),
    metabolomics = scalar_text(project$metabolomics_analysis_type),
    ""
  )
  sample_type <- switch(
    scalar_text(project$project_type),
    intact_mass = scalar_text(project$intact_sample_type),
    proteomics = scalar_text(project$proteomics_sample_type),
    metabolomics = scalar_text(project$metabolomics_sample_type),
    ""
  )

  details <- character()
  if (nzchar(trim_scalar(selected_project_type)) &&
      !identical(tolower(trim_scalar(selected_project_type)), tolower(trim_scalar(project_type)))) {
    details <- c(details, trim_scalar(selected_project_type))
  }
  if (nzchar(trim_scalar(sample_type))) {
    details <- c(details, paste("sample type:", trim_scalar(sample_type)))
  }
  if (length(details) == 0) project_type else paste0(project_type, ": ", paste(details, collapse = "; "))
}

project_public_locations <- function(project) {
  parent <- switch(scalar_text(project$project_type), proteomics = "Proteomics", metabolomics = "Metabolomics", intact_mass = "Intact", "Other")
  folder <- sanitize_path_part(basename(first_non_empty(
    project$public_project_folder,
    project$project_folder
  )))
  if (!nzchar(folder)) folder <- paste(sanitize_path_part(project$project_code), sanitize_path_part(project$responsible_user), sep = "_")
  list(
    windows = paste0("\\\\samba-pool-mscf-public\\pool-mscf-public\\", parent, "\\", folder),
    mac = paste0("smb://samba-pool-mscf-public/pool-mscf-public/", parent, "/", folder)
  )
}

project_private_locations <- function(project) {
  parent <- switch(scalar_text(project$project_type), proteomics = "Proteomics", metabolomics = "Metabolomics", intact_mass = "Intact", "Other")
  project_folder <- trim_scalar(project$project_folder)
  folder <- if (nzchar(project_folder)) sanitize_path_part(basename(project_folder)) else ""
  if (!nzchar(folder)) folder <- paste(sanitize_path_part(project$project_code), sanitize_path_part(project$responsible_user), sep = "_")
  list(
    windows = paste0("\\\\samba-pool-mscf-projects\\pool-mscf-projects\\", parent, "\\", folder),
    mac = paste0("smb://samba-pool-mscf-projectsc/pool-mscf-projects/", parent, "/", folder)
  )
}

send_ms_submission_email <- function(con, project, samples, sample_table_path) {
  recipients <- MS_FACILITY_EMAIL
  project_type <- scalar_text(project$project_type_name, scalar_text(project$project_type))
  subject <- paste(project$project_code, "MS project submitted", sep = " - ")
  private_paths <- project_private_locations(project)
  body <- paste(
    "Dear MS core facility members,",
    "",
    paste0("A new Mass Spectrometry Core Facility ", project_type, " project was submitted."),
    "",
    paste0("The Excel sample sheet and the submission form can be found in the project folder ", basename(project$project_folder[[1]]), "."),
    "",
    "Please check for further information:",
    paste0("(Windows) ", private_paths$windows),
    paste0("(Mac) ", private_paths$mac),
    sep = "\n"
  )
  send_mail_safe(con, project$id[[1]], recipients, subject, body)
}

send_ms_cost_estimation_email <- function(con, project, report_file = NULL) {
  contact <- resolve_project_user_contact(con, project)
  recipients <- contact$email
  cost_text <- format_cost_value(project$total_cost)
  breakdown <- calculate_project_cost(
    con,
    project,
    use_snapshot = TRUE,
    samples = load_project_samples(con, project$id[[1]])
  )
  sample_cost_rows <- cost_breakdown_sample_rows(breakdown)
  sample_cost_html <- paste(vapply(seq_len(nrow(sample_cost_rows)), function(i) {
    paste0(
      "<tr><td style='padding:5px 12px 5px 0;'>",
      html_escape(sample_cost_rows$label[[i]]),
      "</td><td style='padding:5px;text-align:right;'>",
      html_escape(format_euro(sample_cost_rows$subtotal[[i]])),
      "</td></tr>"
    )
  }, character(1)), collapse = "")
  subject <- paste(project$project_code, "MS project cost estimation", sep = " - ")
  project_description <- project_type_sample_description(project)
  budget_holder <- trimws(paste(trim_scalar(project$budget_name), trim_scalar(project$budget_surname)))

  body <- paste0(
    "<html><body style='font-family: Arial, sans-serif; color: #263238;'>",
    "<p>Dear ", html_escape(contact$name), ",</p>",
    "<p>The Mass Spectrometry Core Facility has reviewed and accepted your project submission.</p>",
    "<p><strong>Project:</strong> ", html_escape(project$project_code), " (", html_escape(project_description), ")<br>",
    "<strong>Budget holder:</strong> ", html_escape(budget_holder), "<br>",
    "<strong>Cost center:</strong> ", html_escape(project$cost_center), "</p>",
    "<table style='border-collapse:collapse; min-width:420px;'>",
    sample_cost_html,
    "<tr><td style='padding:5px 12px 5px 0;'>Additional cost</td><td style='padding:5px;text-align:right;'>", html_escape(format_euro(breakdown$additional_cost)), "</td></tr>",
    "</table>",
    "<p style='color:#c00000; font-weight:700;'>Total Cost: ", html_escape(cost_text), "</p>",
    "<p>The attached report contains the complete project and cost breakdown.</p>",
    "<p>Please let us know in advance when you plan to drop off your samples and note our opening hours. To prevent any confusion, kindly state your Project ID when submitting your samples. Do not hesitate to contact us if any additional questions arise.</p>",
    "<p>Best regards,<br>Mass Spectrometry Core Facility</p>",
    "</body></html>"
  )

  send_mail_safe(con, project$id[[1]], recipients, subject, body, attachments = report_file, html = TRUE)
}

build_ms_data_released_email <- function(con, project) {
  contact <- resolve_project_user_contact(con, project)
  recipients <- contact$email
  subject <- paste(project$project_code, "MS data released", sep = " - ")
  public_paths <- project_public_locations(project)
  release_note <- trim_scalar(project$data_release_note)
  body_lines <- c(
    paste0("Dear ", contact$name, ","),
    "",
    paste0("Data for Mass Spectrometry Core Facility project ", scalar_text(project$project_code), " are now available."),
    "",
    "You can find the data in the project folder:",
    paste0("(Windows) ", public_paths$windows),
    paste0("(Mac) ", public_paths$mac),
    "",
    if (nzchar(release_note)) c(release_note, ""),
    "Please contact the MS Core Facility if you have questions about the released data.",
    "",
    "Best regards,",
    "Mass Spectrometry Core Facility"
  )

  list(recipients = recipients, subject = subject, body = paste(body_lines, collapse = "\n"))
}

send_ms_data_released_email <- function(con, project) {
  mail <- build_ms_data_released_email(con, project)
  send_mail_safe(con, project$id[[1]], mail$recipients, mail$subject, mail$body)
}

validate_fasta_file <- function(path) {
  lines <- tryCatch(readLines(path, warn = FALSE, n = 500), error = function(e) character())
  lines <- trimws(lines)
  lines <- lines[nzchar(lines)]
  if (length(lines) == 0 || !any(startsWith(lines, ">"))) {
    return("FASTA files must contain at least one header line starting with '>'.")
  }
  seq_lines <- lines[!startsWith(lines, ">")]
  if (length(seq_lines) > 0 && any(!grepl("^[A-Za-z*.-]+$", gsub("\\s+", "", seq_lines)))) {
    return("FASTA sequence lines contain unexpected characters.")
  }
  NULL
}

validate_text_file <- function(path) {
  con <- file(path, "rb")
  on.exit(close(con), add = TRUE)
  bytes <- readBin(con, what = "raw", n = 4096)
  if (length(bytes) > 0 && any(bytes == as.raw(0))) {
    return("Text upload appears to contain binary data.")
  }
  NULL
}

validate_uploads <- function(upload, allowed_ext, max_mb, fasta = FALSE, text_only = FALSE) {
  if (is.null(upload) || nrow(upload) == 0) return(character())
  errors <- character()
  max_bytes <- max_mb * 1024^2
  for (i in seq_len(nrow(upload))) {
    original <- upload$name[i]
    ext <- safe_file_ext(original)
    if (!(ext %in% allowed_ext)) {
      errors <- c(errors, paste0(original, ": allowed extensions are .", paste(allowed_ext, collapse = ", .")))
      next
    }
    if (!is.na(upload$size[i]) && upload$size[i] > max_bytes) {
      errors <- c(errors, paste0(original, ": file is larger than ", max_mb, " MB."))
      next
    }
    if (isTRUE(fasta)) {
      fasta_error <- validate_fasta_file(upload$datapath[i])
      if (!is.null(fasta_error)) errors <- c(errors, paste(original, fasta_error))
    }
    if (isTRUE(text_only) && ext %in% c("txt", "csv", "tsv")) {
      text_error <- validate_text_file(upload$datapath[i])
      if (!is.null(text_error)) errors <- c(errors, paste(original, text_error))
    }
  }
  errors
}

sample_table_template_headers <- function(project_type) {
  sample_table_schema(project_type)$headers
}

detect_table_separator <- function(path) {
  first_line <- tryCatch(readLines(path, warn = FALSE, n = 1), error = function(e) "")
  if (length(first_line) == 0) first_line <- ""
  separators <- c("\t", ",", ";")
  counts <- vapply(
    separators,
    function(separator) lengths(regmatches(first_line, gregexpr(separator, first_line, fixed = TRUE))),
    integer(1)
  )
  separators[[which.max(counts)]]
}

normalize_sample_header <- function(value) {
  value <- trimws(as.character(value %||% ""))
  value <- sub("\\s*\\([^()]*(tube|analysis)[^()]*\\)\\s*$", "", value, ignore.case = TRUE)
  tolower(gsub("\\s+", " ", trimws(value)))
}

canonicalize_sheet_values <- function(values, allowed_values) {
  values <- trimws(as.character(values))
  allowed_values <- trimws(as.character(allowed_values))
  positions <- match(tolower(values), tolower(allowed_values))
  normalized <- values
  normalized[!is.na(positions)] <- allowed_values[positions[!is.na(positions)]]
  list(
    values = normalized,
    invalid = unique(values[is.na(positions) & nzchar(values)])
  )
}

sample_sheet_set_mismatch <- function(label, sheet_values, selected_values) {
  sheet_values <- unique(trimws(as.character(sheet_values)))
  selected_values <- unique(trimws(as.character(selected_values %||% character())))
  sheet_values <- sheet_values[nzchar(sheet_values)]
  selected_values <- selected_values[nzchar(selected_values)]
  if (length(selected_values) == 0) return(character())
  sheet_only <- sheet_values[!(tolower(sheet_values) %in% tolower(selected_values))]
  form_only <- selected_values[!(tolower(selected_values) %in% tolower(sheet_values))]
  if (length(sheet_only) == 0 && length(form_only) == 0) return(character())
  details <- c(
    if (length(sheet_only) > 0) paste0("only in the sample sheet: ", paste(sheet_only, collapse = ", ")) else character(),
    if (length(form_only) > 0) paste0("only in the submission form: ", paste(form_only, collapse = ", ")) else character()
  )
  paste0(label, " values do not match (", paste(details, collapse = "; "), ").")
}

read_sample_table_upload <- function(
  upload,
  project_type,
  num_samples = NULL,
  required = TRUE,
  selected_project_types = NULL,
  selected_sample_types = NULL
) {
  if (is.null(upload) || nrow(upload) == 0) {
    if (!isTRUE(required)) return(list(errors = character(), table = NULL))
    return(list(errors = "Sample overview workbook upload is required.", table = NULL, replicate_count = 0L))
  }

  original <- upload$name[[1]]
  ext <- safe_file_ext(original)
  max_mb <- as.numeric(Sys.getenv("MS_MAX_SAMPLE_SHEET_MB", Sys.getenv("MS_MAX_TEXT_MB", "20")))
  max_bytes <- max_mb * 1024^2
  errors <- character()

  if (!identical(ext, "xlsx")) {
    return(list(
      errors = paste0(original, ": only the provided .xlsx sample-sheet template is accepted."),
      table = NULL,
      replicate_count = 0L
    ))
  }
  if (!is.na(upload$size[[1]]) && upload$size[[1]] > max_bytes) {
    errors <- c(errors, paste0(original, ": file is larger than ", max_mb, " MB."))
  }
  if (length(errors) > 0) return(list(errors = errors, table = NULL, replicate_count = 0L))
  if (!requireNamespace("readxl", quietly = TRUE)) {
    return(list(
      errors = "The server is missing the readxl package required to read .xlsx sample sheets.",
      table = NULL,
      replicate_count = 0L
    ))
  }

  raw <- tryCatch(
    readxl::read_excel(
      upload$datapath[[1]],
      sheet = 1,
      col_names = FALSE,
      .name_repair = "minimal"
    ),
    error = function(e) e
  )
  if (inherits(raw, "error")) {
    return(list(
      errors = paste(original, "could not be read as an .xlsx workbook:", conditionMessage(raw)),
      table = NULL,
      replicate_count = 0L
    ))
  }

  schema <- sample_table_schema(project_type)
  expected <- schema$headers
  expected_columns <- length(expected)
  raw <- as.data.frame(raw, stringsAsFactors = FALSE, check.names = FALSE)
  if (nrow(raw) < schema$header_row || ncol(raw) < expected_columns) {
    return(list(
      errors = paste0(original, ": the first worksheet does not match the ", project_type_template_label(project_type), " template."),
      table = NULL,
      replicate_count = 0L
    ))
  }

  uploaded_headers <- vapply(
    raw[schema$header_row, seq_len(expected_columns), drop = FALSE],
    function(value) trim_scalar(value),
    character(1)
  )
  if (!identical(
    unname(vapply(uploaded_headers, normalize_sample_header, character(1))),
    unname(vapply(expected, normalize_sample_header, character(1)))
  )) {
    return(list(
      errors = paste0(
        "The first worksheet columns do not match the selected template. Expected: ",
        paste(expected, collapse = ", "), "."
      ),
      table = NULL,
      replicate_count = 0L
    ))
  }

  if (nrow(raw) < schema$data_start_row) {
    table <- as.data.frame(setNames(rep(list(character()), expected_columns), expected), check.names = FALSE)
  } else {
    table <- raw[seq.int(schema$data_start_row, nrow(raw)), seq_len(expected_columns), drop = FALSE]
    names(table) <- expected
    for (column_name in names(table)) {
      values <- trimws(as.character(table[[column_name]]))
      values[is.na(values)] <- ""
      table[[column_name]] <- values
    }
    populated <- apply(table, 1, function(row) any(nzchar(row)))
    table <- table[populated, , drop = FALSE]
    rownames(table) <- NULL
  }

  if (nrow(table) == 0) {
    errors <- c(errors, "The first worksheet must contain at least one sample row.")
  }
  required_headers <- expected[seq_len(schema$required_count)]
  for (column_name in required_headers) {
    if (nrow(table) > 0 && any(!nzchar(table[[column_name]]))) {
      errors <- c(errors, paste0("Every sample row needs a value in the mandatory '", column_name, "' column."))
    }
  }

  identifier_column <- expected[[1]]
  if (nrow(table) > 0) {
    identifiers <- table[[identifier_column]]
    duplicates <- unique(identifiers[duplicated(identifiers) & nzchar(identifiers)])
    if (length(duplicates) > 0) {
      errors <- c(errors, paste0(identifier_column, " values must be unique. Duplicates: ", paste(duplicates, collapse = ", "), "."))
    }
  }

  if (!is.null(schema$project_types) && "Project Type" %in% names(table)) {
    canonical <- canonicalize_sheet_values(table[["Project Type"]], schema$project_types)
    table[["Project Type"]] <- canonical$values
    if (length(canonical$invalid) > 0) {
      errors <- c(errors, paste0("Invalid Project Type value(s) in the sample sheet: ", paste(canonical$invalid, collapse = ", "), "."))
    }
    errors <- c(errors, sample_sheet_set_mismatch(
      "Project Type",
      table[["Project Type"]],
      selected_project_types
    ))
  }

  if (!is.null(schema$sample_types) && "Sample Type" %in% names(table)) {
    canonical <- canonicalize_sheet_values(table[["Sample Type"]], schema$sample_types)
    table[["Sample Type"]] <- canonical$values
    if (length(canonical$invalid) > 0) {
      errors <- c(errors, paste0("Invalid Sample Type value(s) in the sample sheet: ", paste(canonical$invalid, collapse = ", "), "."))
    }
    errors <- c(errors, sample_sheet_set_mismatch(
      "Sample Type",
      table[["Sample Type"]],
      selected_sample_types
    ))
  }

  replicate_count <- if ("Replicate" %in% names(table)) {
    length(unique(table[["Replicate"]][nzchar(table[["Replicate"]])]))
  } else {
    0L
  }

  list(
    errors = unique(errors[nzchar(errors)]),
    table = table,
    replicate_count = as.integer(replicate_count)
  )
}

sample_rows_from_table <- function(sample_table) {
  if (is.null(sample_table) || nrow(sample_table) == 0) {
    return(data.frame(
      row_index = integer(),
      tube_id = character(),
      condition = character(),
      replicate = character(),
      is_control = integer(),
      project_type = character(),
      sample_type = character(),
      project_type_unit_cost = numeric(),
      sample_type_unit_cost = numeric(),
      description = character(),
      stringsAsFactors = FALSE
    ))
  }

  descriptive_tube_column <- "Sample Number (clearly indicated on tube)"
  descriptive_name_column <- "Sample Name (used for data analysis)"
  tube_column <- if ("Tube ID" %in% names(sample_table)) {
    "Tube ID"
  } else if ("Sample Number" %in% names(sample_table)) {
    "Sample Number"
  } else if ("Tube_ID" %in% names(sample_table)) {
    "Tube_ID"
  } else if (descriptive_tube_column %in% names(sample_table)) {
    descriptive_tube_column
  } else {
    NULL
  }
  name_column <- if ("Sample Name" %in% names(sample_table)) "Sample Name" else if (descriptive_name_column %in% names(sample_table)) descriptive_name_column else NULL
  n <- nrow(sample_table)
  value_column <- function(column_name) {
    if (is.null(column_name) || !(column_name %in% names(sample_table))) {
      rep("", n)
    } else {
      trimws(as.character(sample_table[[column_name]]))
    }
  }
  tube_id <- value_column(tube_column)
  description <- value_column(name_column)
  if (all(!nzchar(description))) description <- value_column("Description")
  comments <- value_column("Comments")
  combined_description <- ifelse(
    nzchar(description) & nzchar(comments),
    paste(description, comments, sep = " | "),
    ifelse(nzchar(description), description, comments)
  )

  data.frame(
    row_index = seq_len(n),
    tube_id = tube_id,
    condition = value_column("Condition"),
    replicate = value_column("Replicate"),
    is_control = as.integer(tolower(value_column("Control?")) == "yes"),
    project_type = value_column("Project Type"),
    sample_type = value_column("Sample Type"),
    project_type_unit_cost = rep(NA_real_, n),
    sample_type_unit_cost = rep(NA_real_, n),
    description = combined_description,
    stringsAsFactors = FALSE
  )
}

copy_file_maybe_gzip <- function(source, destination, compress = FALSE) {
  if (!compress) {
    file.copy(source, destination, overwrite = TRUE)
    return(destination)
  }

  in_con <- file(source, "rb")
  out_con <- gzfile(destination, "wb")
  on.exit(close(in_con), add = TRUE)
  on.exit(close(out_con), add = TRUE)
  repeat {
    chunk <- readBin(in_con, what = "raw", n = 1024 * 1024)
    if (length(chunk) == 0) break
    writeBin(chunk, out_con)
  }
  destination
}

write_first_worksheet_xlsx <- function(source, destination) {
  if (!requireNamespace("openxlsx", quietly = TRUE)) {
    stop("The server is missing the openxlsx package required to store first-sheet-only .xlsx files.")
  }
  workbook <- openxlsx::loadWorkbook(source)
  worksheet_names <- names(workbook)
  if (length(worksheet_names) == 0) {
    stop("The uploaded .xlsx sample sheet does not contain a worksheet.")
  }
  if (length(worksheet_names) > 1) {
    for (worksheet_name in rev(worksheet_names[-1])) {
      openxlsx::removeWorksheet(workbook, worksheet_name)
    }
  }
  openxlsx::saveWorkbook(workbook, destination, overwrite = TRUE)
  if (!file.exists(destination)) {
    stop("Could not create the first-sheet-only .xlsx sample sheet.")
  }
  invisible(destination)
}

set_project_path_mode <- function(path, mode) {
  changed <- Sys.chmod(path, mode = mode, use_umask = FALSE)
  if (length(changed) != 1 || is.na(changed) || !changed) {
    stop("Could not set project-storage permissions on: ", path)
  }
  invisible(path)
}

prepare_project_folder <- function(project_code, username, submission_date = Sys.Date()) {
  folder_name <- paste(sanitize_path_part(project_code), sanitize_path_part(username), sep = "_")
  root <- MS_UPLOAD_ROOT
  status <- "pool"

  if (!dir.exists(root)) {
    root <- MS_LOCAL_UPLOAD_FALLBACK
    status <- "pool_missing_fallback"
  }

  parent <- switch(
    substr(sanitize_path_part(project_code), 1, 2),
    In = "Intact",
    Pr = "Proteomics",
    Me = "Metabolomics",
    "Other"
  )
  root <- file.path(root, parent)
  folder <- file.path(root, folder_name)
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(folder)) {
    folder <- file.path(MS_LOCAL_UPLOAD_FALLBACK, folder_name)
    dir.create(folder, recursive = TRUE, showWarnings = FALSE)
    status <- "fallback"
  }
  if (!dir.exists(folder)) {
    stop("Could not create the project upload folder: ", folder)
  }
  set_project_path_mode(folder, "0777")

  results_folder <- file.path(folder, "Results_for_customer")
  dir.create(results_folder, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(results_folder)) {
    stop("Could not create the customer-results folder: ", results_folder)
  }
  set_project_path_mode(results_folder, "0777")

  public_root <- MS_PUBLIC_ROOT
  public_status <- "pool"
  if (!dir.exists(public_root)) {
    public_root <- MS_LOCAL_PUBLIC_FALLBACK
    public_status <- "pool_missing_fallback"
  }

  public_root <- file.path(public_root, parent)
  public_folder <- file.path(public_root, folder_name)
  dir.create(public_folder, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(public_folder)) {
    public_root <- file.path(MS_LOCAL_PUBLIC_FALLBACK, parent)
    public_folder <- file.path(public_root, folder_name)
    dir.create(public_folder, recursive = TRUE, showWarnings = FALSE)
    public_status <- "fallback"
  }
  if (!dir.exists(public_folder)) {
    stop("Could not create the public project folder: ", public_folder)
  }
  set_project_path_mode(public_folder, "0777")

  list(
    root = root,
    folder = normalizePath(folder, mustWork = FALSE),
    status = status,
    public_root = public_root,
    public_folder = normalizePath(public_folder, mustWork = FALSE),
    public_status = public_status,
    results_folder = normalizePath(results_folder, mustWork = FALSE)
  )
}

copy_project_artifact <- function(source, destination_folder) {
  if (!file.exists(source)) {
    stop("Project artifact does not exist: ", source)
  }
  if (!dir.exists(destination_folder)) {
    stop("Project artifact destination does not exist: ", destination_folder)
  }

  destination <- file.path(destination_folder, basename(source))
  copied <- file.copy(source, destination, overwrite = TRUE, copy.mode = FALSE)
  if (length(copied) != 1 || is.na(copied) || !copied) {
    stop("Could not store the project artifact in: ", destination_folder)
  }
  set_project_path_mode(destination, "0666")
  normalizePath(destination, mustWork = FALSE)
}

project_public_folder <- function(project) {
  configured <- trim_scalar(project$public_project_folder)
  if (nzchar(configured)) return(configured)

  parent <- switch(
    scalar_text(project$project_type),
    intact_mass = "Intact",
    proteomics = "Proteomics",
    metabolomics = "Metabolomics",
    "Other"
  )
  folder_name <- sanitize_path_part(basename(trim_scalar(project$project_folder)))
  if (!nzchar(folder_name)) {
    folder_name <- paste(
      sanitize_path_part(project$project_code),
      sanitize_path_part(project$responsible_user),
      sep = "_"
    )
  }
  root <- if (dir.exists(MS_PUBLIC_ROOT)) MS_PUBLIC_ROOT else MS_LOCAL_PUBLIC_FALLBACK
  file.path(root, parent, folder_name)
}

stored_cost_estimation_path <- function(project) {
  folder <- project_public_folder(project)
  file.path(folder, paste0(basename(folder), "_Cost_estimation.pdf"))
}

stored_submission_report_paths <- function(project) {
  project_folder <- trim_scalar(project$project_folder)
  public_folder <- project_public_folder(project)
  project_stem <- if (nzchar(project_folder)) basename(project_folder) else ""
  public_stem <- if (nzchar(public_folder)) basename(public_folder) else ""
  filenames <- unique(c(
    if (nzchar(project_stem)) paste0(project_stem, "_Sample_submission.pdf") else character(),
    if (nzchar(public_stem)) paste0(public_stem, "_Sample_submission.pdf") else character()
  ))
  folders <- c(project_folder, public_folder)
  folders <- folders[nzchar(folders)]
  unique(unlist(lapply(folders, function(folder) file.path(folder, filenames)), use.names = FALSE))
}

stored_submission_report_path <- function(project) {
  candidates <- stored_submission_report_paths(project)
  existing <- candidates[file.exists(candidates)]
  if (length(existing) == 0) "" else existing[[1]]
}

project_has_been_accepted <- function(con, project) {
  if (identical(trim_scalar(project$status), "Accepted")) return(TRUE)
  project_id <- suppressWarnings(as.integer(scalar_text(project$id)))
  accepted_in_history <- if (is.na(project_id)) {
    FALSE
  } else {
    dbGetQuery(
      con,
      "SELECT COUNT(*) AS n FROM project_status_history WHERE project_id = ? AND status = 'Accepted'",
      params = list(project_id)
    )$n[[1]] > 0
  }
  isTRUE(accepted_in_history) || file.exists(stored_cost_estimation_path(project))
}

touch_project <- function(con, project_id) {
  dbExecute(
    con,
    "UPDATE projects SET updated_at = STRFTIME('%Y-%m-%d %H:%M:%f', 'now') WHERE id = ?",
    params = list(project_id)
  )
}

ensure_project_public_folder <- function(project) {
  folder <- project_public_folder(project)
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(folder)) {
    stop("Could not create the public project folder: ", folder)
  }
  set_project_path_mode(folder, "0777")
  normalizePath(folder, mustWork = FALSE)
}

write_public_cost_estimation <- function(project, samples, files, cost_breakdown) {
  folder <- ensure_project_public_folder(project)
  folder_stem <- basename(folder)
  destination <- file.path(folder, paste0(folder_stem, "_Cost_estimation.pdf"))
  write_project_report_pdf(
    project,
    samples,
    files,
    destination,
    document_type = "cost_estimate",
    cost_breakdown = cost_breakdown,
    include_samples = FALSE
  )
  set_project_path_mode(destination, "0666")
  normalizePath(destination, mustWork = FALSE)
}

store_upload_set <- function(con, project_id, upload, file_type, folder, username, compress = TRUE) {
  if (is.null(upload) || nrow(upload) == 0) return(character())
  saved <- character()
  for (i in seq_len(nrow(upload))) {
    original <- upload$name[i]
    ext <- safe_file_ext(original)
    stem <- sanitize_path_part(file_path_sans_ext(original))
    stored_name <- paste0(format(Sys.time(), "%Y%m%d%H%M%S"), "_", i, "_", stem, ".", ext)
    if (compress) stored_name <- paste0(stored_name, ".gz")
    destination <- file.path(folder, stored_name)
    copy_file_maybe_gzip(upload$datapath[i], destination, compress = compress)
    set_project_path_mode(destination, "0666")
    checksum <- digest::digest(file = destination, algo = "sha256")
    insert_record(con, "project_files", list(
      project_id = project_id,
      file_type = file_type,
      original_name = original,
      stored_name = stored_name,
      path = normalizePath(destination, mustWork = FALSE),
      size_bytes = file.info(destination)$size %||% upload$size[i],
      mime_type = upload$type[i] %||% "",
      checksum = checksum,
      uploaded_by = username
    ))
    saved <- c(saved, normalizePath(destination, mustWork = FALSE))
  }
  saved
}

store_sample_table_upload <- function(con, project_id, upload, sample_table, project_type, folder, username) {
  if (is.null(sample_table) || nrow(sample_table) == 0) return(character())
  if (is.null(upload) || nrow(upload) == 0 || !file.exists(upload$datapath[[1]])) {
    stop("The validated .xlsx sample sheet is no longer available for storage.")
  }
  if (!identical(safe_file_ext(upload$name[[1]]), "xlsx")) {
    stop("Only .xlsx sample sheets can be stored.")
  }

  original <- upload$name[[1]]
  stored_name <- paste0(
    format(Sys.time(), "%Y%m%d%H%M%S"),
    "_sample_sheet_",
    sanitize_path_part(project_type),
    ".xlsx"
  )
  destination <- file.path(folder, stored_name)
  write_first_worksheet_xlsx(upload$datapath[[1]], destination)
  set_project_path_mode(destination, "0666")
  checksum <- digest::digest(file = destination, algo = "sha256")

  insert_record(con, "project_files", list(
    project_id = project_id,
    file_type = "sample_table",
    original_name = original,
    stored_name = stored_name,
    path = normalizePath(destination, mustWork = FALSE),
    size_bytes = file.info(destination)$size,
    mime_type = "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet",
    checksum = checksum,
    uploaded_by = username
  ))

  normalizePath(destination, mustWork = FALSE)
}

load_project_detail <- function(con, project_id) {
  dbGetQuery(con, "
    SELECT p.*, pt.name AS project_type_name, pt.color AS project_type_color,
           bh.name AS budget_name, bh.surname AS budget_surname,
           bh.cost_center, bh.email AS budget_email
    FROM projects p
    LEFT JOIN project_types pt ON p.project_type = pt.slug
    LEFT JOIN budget_holders bh ON p.budget_id = bh.id
    WHERE p.id = ?
    LIMIT 1
  ", params = list(project_id))
}

load_project_status_history <- function(con, project_id) {
  dbGetQuery(con, "
    SELECT id, status, changed_at, changed_by
    FROM project_status_history
    WHERE project_id = ?
    ORDER BY changed_at, id
  ", params = list(project_id))
}

load_project_activity_history <- function(con, project_id) {
  status_rows <- load_project_status_history(con, project_id)
  status_events <- data.frame(
    when = character(), event = character(), details = character(), by = character(),
    event_type = character(), status = character(), previous_status = character(), sort_id = numeric(),
    stringsAsFactors = FALSE
  )
  if (nrow(status_rows) > 0) {
    previous_status <- c("", head(as.character(status_rows$status), -1L))
    status_events <- data.frame(
      when = as.character(status_rows$changed_at),
      event = ifelse(seq_len(nrow(status_rows)) == 1L, as.character(status_rows$status), "Status changed"),
      details = ifelse(
        seq_len(nrow(status_rows)) == 1L,
        "Request created",
        paste(previous_status, "\u2192", as.character(status_rows$status))
      ),
      by = as.character(status_rows$changed_by %||% ""),
      event_type = "status",
      status = as.character(status_rows$status),
      previous_status = previous_status,
      sort_id = as.numeric(status_rows$id),
      stringsAsFactors = FALSE
    )
  }

  activity_rows <- dbGetQuery(con, "
    SELECT created_at AS `when`, event_label AS event, details,
           COALESCE(created_by, '') AS `by`, event_type, '' AS status,
           '' AS previous_status,
           id + 1000000000 AS sort_id
    FROM project_activity_history
    WHERE project_id = ?
  ", params = list(project_id))

  combined <- rbind(status_events, activity_rows)
  if (nrow(combined) == 0) return(combined)
  combined[order(combined$when, combined$sort_id), , drop = FALSE]
}

backfill_project_sample_types <- function(con, project_id, samples) {
  if (nrow(samples) == 0 || any(nzchar(trimws(as.character(samples$sample_type))))) return(invisible(FALSE))
  project <- dbGetQuery(
    con,
    "SELECT project_type, metabolomics_sample_type FROM projects WHERE id = ? LIMIT 1",
    params = list(project_id)
  )
  if (nrow(project) == 0 || !identical(trim_scalar(project$project_type), "metabolomics")) return(invisible(FALSE))
  stored <- dbGetQuery(
    con,
    "SELECT path FROM project_files WHERE project_id = ? AND file_type = 'sample_table' ORDER BY id DESC LIMIT 1",
    params = list(project_id)
  )
  if (nrow(stored) == 0 || !file.exists(stored$path[[1]])) return(invisible(FALSE))
  separator <- detect_table_separator(stored$path[[1]])
  table <- tryCatch(
    utils::read.table(
      stored$path[[1]],
      header = TRUE,
      sep = separator,
      quote = "\"",
      comment.char = "",
      check.names = FALSE,
      stringsAsFactors = FALSE,
      na.strings = character(),
      strip.white = TRUE,
      fill = FALSE
    ),
    error = function(e) NULL
  )
  if (is.null(table) || nrow(table) != nrow(samples)) return(invisible(FALSE))
  sample_type_column <- names(table)[tolower(trimws(names(table))) == "sample type"]
  if (length(sample_type_column) != 1) return(invisible(FALSE))
  selected_types <- split_joined_values(project$metabolomics_sample_type)
  normalized <- vapply(
    table[[sample_type_column]],
    normalize_metabolomics_sample_type,
    character(1),
    allowed_types = selected_types
  )
  if (any(!nzchar(normalized)) || any(!(normalized %in% selected_types))) return(invisible(FALSE))
  dbWithTransaction(con, {
    for (i in seq_len(nrow(samples))) {
      dbExecute(
        con,
        "UPDATE project_samples SET sample_type = ? WHERE id = ?",
        params = list(normalized[[i]], samples$id[[i]])
      )
    }
  })
  invisible(TRUE)
}

load_project_samples <- function(con, project_id) {
  load_rows <- function() dbGetQuery(con, "
    SELECT id, row_index, tube_id, condition, replicate, is_control,
           project_type, sample_type, project_type_unit_cost, sample_type_unit_cost,
           description
    FROM project_samples
    WHERE project_id = ?
    ORDER BY row_index
  ", params = list(project_id))
  samples <- load_rows()
  if (isTRUE(backfill_project_sample_types(con, project_id, samples))) samples <- load_rows()
  samples
}

load_project_files <- function(con, project_id) {
  dbGetQuery(con, "
    SELECT id, file_type, original_name, stored_name, path, size_bytes, uploaded_by, created_at
    FROM project_files
    WHERE project_id = ?
    ORDER BY created_at DESC
  ", params = list(project_id))
}

ui <- fluidPage(
  tags$head(
    includeCSS("styles.css"),
    tags$script(HTML("
      function publishUrlSearch() {
        if (window.Shiny && Shiny.setInputValue) {
          Shiny.setInputValue('client_url_search', window.location.search || '', {priority: 'event'});
        }
      }

      if (window.Shiny) {
        Shiny.addCustomMessageHandler('reset-project-upload-inputs', function(message) {
          var ids = (message && message.ids) || [];
          window.setTimeout(function() {
            ids.forEach(function(id) {
              var input = document.getElementById(id);
              if (input) input.value = '';
              if (window.Shiny && Shiny.setInputValue) {
                Shiny.setInputValue(id, null, {priority: 'event'});
              }
            });
          }, 100);
        });
      }

      document.addEventListener('shiny:connected', publishUrlSearch);
      document.addEventListener('DOMContentLoaded', function() {
        window.setTimeout(publishUrlSearch, 0);
      });
      window.addEventListener('popstate', publishUrlSearch);

      (function() {
        var activeHelp = null;
        var helpPopover = null;

        function ensureHelpPopover() {
          if (helpPopover) return helpPopover;
          helpPopover = document.getElementById('field-help-popover');
          if (helpPopover) return helpPopover;
          helpPopover = document.createElement('div');
          helpPopover.id = 'field-help-popover';
          helpPopover.className = 'field-help-popover';
          helpPopover.setAttribute('role', 'tooltip');
          helpPopover.hidden = true;
          document.body.appendChild(helpPopover);
          return helpPopover;
        }

        function closeHelpPopover() {
          if (activeHelp) {
            activeHelp.classList.remove('is-open');
            activeHelp.setAttribute('aria-expanded', 'false');
          }
          if (helpPopover) helpPopover.hidden = true;
          activeHelp = null;
        }

        function positionHelpPopover(trigger) {
          var popover = ensureHelpPopover();
          var triggerRect = trigger.getBoundingClientRect();
          var popoverRect = popover.getBoundingClientRect();
          var gutter = 12;
          var left = triggerRect.left + (triggerRect.width - popoverRect.width) / 2;
          left = Math.max(gutter, Math.min(left, window.innerWidth - popoverRect.width - gutter));
          var top = triggerRect.top - popoverRect.height - 10;
          if (top < gutter) top = triggerRect.bottom + 10;
          popover.style.left = Math.round(left) + 'px';
          popover.style.top = Math.round(top) + 'px';
        }

        function openHelpPopover(trigger) {
          closeHelpPopover();
          var popover = ensureHelpPopover();
          popover.textContent = trigger.getAttribute('data-help') || '';
          popover.hidden = false;
          activeHelp = trigger;
          trigger.classList.add('is-open');
          trigger.setAttribute('aria-expanded', 'true');
          positionHelpPopover(trigger);
        }

        document.addEventListener('click', function(event) {
          var trigger = event.target && event.target.closest
            ? event.target.closest('.field-help')
            : null;
          if (!trigger) {
            closeHelpPopover();
            return;
          }
          event.preventDefault();
          event.stopPropagation();
          if (trigger === activeHelp) closeHelpPopover();
          else openHelpPopover(trigger);
        });

        document.addEventListener('keydown', function(event) {
          var trigger = event.target && event.target.closest
            ? event.target.closest('.field-help')
            : null;
          if (trigger && (event.key === 'Enter' || event.key === ' ')) {
            event.preventDefault();
            if (trigger === activeHelp) closeHelpPopover();
            else openHelpPopover(trigger);
          } else if (event.key === 'Escape' && activeHelp) {
            var previousHelp = activeHelp;
            closeHelpPopover();
            previousHelp.focus();
          }
        });

        window.addEventListener('resize', closeHelpPopover);
        document.addEventListener('scroll', closeHelpPopover, true);
      })();

      document.addEventListener('keyup', function(event) {
        var target = event.target;
        if (!target || (target.id !== 'login_username' && target.id !== 'login_password')) return;
        if (event.key === 'Enter' || event.keyCode === 13) {
          event.preventDefault();
          var username = document.getElementById('login_username');
          var password = document.getElementById('login_password');
          if (window.Shiny && username && password) {
            Shiny.setInputValue('login_username', username.value, {priority: 'event'});
            Shiny.setInputValue('login_password', password.value, {priority: 'event'});
          }
          window.setTimeout(function() {
            var loginButton = document.getElementById('login_btn');
            if (loginButton) loginButton.click();
          }, 25);
        }
      });

      (function() {
        var savedUploadScroll = null;
        var restoreUploadUntil = 0;

        function uploadAnchor() {
          return document.getElementById('sample_overview_section') || document.querySelector('.sample-upload-actions');
        }

        function scrollTargetsFor(target) {
          var targets = [];
          var add = function(element) {
            if (element && targets.indexOf(element) === -1) targets.push(element);
          };
          if (target && target.closest) {
            add(target.closest('.modal-body'));
            add(target.closest('.modal'));
          }
          add(document.scrollingElement);
          add(document.documentElement);
          add(document.body);
          return targets;
        }

        function currentScroll(target) {
          return {
            targets: scrollTargetsFor(target).map(function(element) {
              return {
                element: element,
                top: element.scrollTop || 0,
                left: element.scrollLeft || 0
              };
            })
          };
        }

        function isUploadTrigger(target) {
          if (!target || !target.closest) return false;
          if (target.matches && target.matches('input[type=\"file\"]')) return true;
          var uploadArea = target.closest('.sample-upload-actions');
          return !!(uploadArea && uploadArea.querySelector('input[type=\"file\"]'));
        }

        function rememberUploadScroll(target) {
          if (!isUploadTrigger(target)) return;
          savedUploadScroll = currentScroll(target);
          restoreUploadUntil = Date.now() + 3000;
        }

        function restoreUploadScroll() {
          if (!savedUploadScroll) return;
          var state = savedUploadScroll;
          var apply = function() {
            state.targets.forEach(function(item) {
              if (!item.element) return;
              item.element.scrollTop = item.top;
              item.element.scrollLeft = item.left;
            });
            var anchor = uploadAnchor();
            if (anchor && anchor.scrollIntoView) {
              anchor.scrollIntoView({block: 'center', inline: 'nearest'});
            }
          };
          apply();
          if (Date.now() < restoreUploadUntil) {
            window.setTimeout(function() {
              apply();
              if (Date.now() < restoreUploadUntil) restoreUploadScroll();
            }, 75);
          }
        }

        ['pointerdown', 'mousedown', 'click', 'focusin'].forEach(function(eventName) {
          document.addEventListener(eventName, function(event) {
            rememberUploadScroll(event.target);
          }, true);
        });

        document.addEventListener('change', function(event) {
          if (isUploadTrigger(event.target)) {
            restoreUploadUntil = Date.now() + 3000;
            restoreUploadScroll();
          }
        }, true);

        window.addEventListener('focus', function() {
          if (savedUploadScroll) {
            restoreUploadUntil = Date.now() + 1500;
            restoreUploadScroll();
          }
        });

        document.addEventListener('shiny:inputchanged', function(event) {
          if (event.name && event.name.indexOf('sample_table_upload') !== -1) {
            restoreUploadUntil = Date.now() + 3000;
            restoreUploadScroll();
          }
        });

        document.addEventListener('shiny:value', function(event) {
          if (event.name === 'sample_table_validation_preview') {
            restoreUploadUntil = Date.now() + 1500;
            restoreUploadScroll();
          }
        });

        ['pointerdown', 'mousedown', 'click'].forEach(function(eventName) {
          document.addEventListener(eventName, function(event) {
            if (event.target && event.target.closest && event.target.closest('.template-card-download')) {
              event.stopPropagation();
            }
          }, true);
        });
      })();
    "))
  ),
  uiOutput("app_ui"),
  tags$div(
    id = "field-help-popover",
    class = "field-help-popover",
    role = "tooltip",
    hidden = "hidden"
  )
)

server <- function(input, output, session) {
  observe({
    invalidateLater(300000, session)
    con_queue <- ms_db_connect()
    on.exit(dbDisconnect(con_queue), add = TRUE)
    process_pending_mail_deliveries(con_queue)
  })
  user <- reactiveValues(
    logged_in = FALSE,
    user_id = NULL,
    username = NULL,
    full_name = NULL,
    email = NULL,
    phone = NULL,
    research_group = NULL,
    cost_center = NULL,
    role = "user",
    is_admin = FALSE
  )

  projects_data <- reactiveVal(data.frame())
  admin_refresh <- reactiveVal(0)
  editing_project_id <- reactiveVal(NULL)
  project_status_refresh <- reactiveVal(0)
  admin_edit_user_id <- reactiveVal(NULL)
  admin_delete_user_id <- reactiveVal(NULL)
  admin_edit_bh_id <- reactiveVal(NULL)
  admin_edit_organism_id <- reactiveVal(NULL)
  admin_edit_option_id <- reactiveVal(NULL)
  admin_edit_cost_option_id <- reactiveVal(NULL)
  admin_edit_landing_id <- reactiveVal(NULL)
  client_url_search <- reactiveVal("")
  ldap_warned <- reactiveVal(FALSE)

  if (to_bool(Sys.getenv("LDAP_DEBUG", "0"))) {
    cat(
      "LDAP DEBUG: startup env",
      "AUTH_MODE=", Sys.getenv("AUTH_MODE", "<unset>"),
      "TRUST_PROXY_AUTH_USER_QUERY=", Sys.getenv("TRUST_PROXY_AUTH_USER_QUERY", "<unset>"),
      "\n",
      file = stderr()
    )
    flush.console()
  }

  observeEvent(input$client_url_search, {
    client_url_search(trim_scalar(input$client_url_search))
  }, ignoreInit = FALSE)

  get_req_header <- function(req, header_name) {
    if (is.null(req) || is.null(header_name) || !nzchar(header_name)) return("")

    key_upper <- toupper(gsub("-", "_", header_name))
    env_key <- paste0("HTTP_", key_upper)
    candidates <- c(req[[env_key]], req[[key_upper]])

    hdrs <- req$HEADERS
    if (is.null(hdrs) || !is.list(hdrs)) hdrs <- req$headers
    if (is.list(hdrs)) {
      candidates <- c(
        candidates,
        hdrs[[tolower(header_name)]],
        hdrs[[header_name]],
        hdrs[[key_upper]]
      )
    }

    for (value in candidates) {
      value <- trim_scalar(value)
      if (nzchar(value)) return(value)
    }
    ""
  }

  get_proxy_username <- function() {
    req <- session$request
    candidates <- c(
      get_req_header(req, "x-remote-user"),
      get_req_header(req, "remote-user"),
      scalar_text(req$REMOTE_USER, ""),
      get_req_header(req, "x-forwarded-user")
    )

    query_user <- ""
    query_candidates <- unique(c(
      client_url_search(),
      scalar_text(session$clientData$url_search, ""),
      scalar_text(req$QUERY_STRING, "")
    ))
    query_candidates <- query_candidates[nzchar(trimws(query_candidates))]
    if (trust_proxy_auth_user_query()) {
      for (query in query_candidates) {
        parsed <- parseQueryString(query)
        if (!is.null(parsed$auth_user) && nzchar(trim_scalar(parsed$auth_user))) {
          query_user <- trim_scalar(parsed$auth_user)
          break
        }
      }
    }
    if (nzchar(query_user)) {
      candidates <- c(candidates, query_user)
    }

    candidates <- trimws(candidates)
    candidates <- candidates[nzchar(candidates)]
    if (length(candidates) == 0) "" else candidates[1]
  }

  apply_user_row <- function(row) {
    role <- ms_normalize_user_role(row$role[[1]] %||% "", row$is_admin[[1]] %||% 0L)
    user$logged_in <- TRUE
    user$user_id <- row$id[[1]]
    user$username <- row$username[[1]]
    user$full_name <- row$full_name[[1]] %||% row$username[[1]]
    user$email <- row$email[[1]]
    user$phone <- row$phone[[1]] %||% ""
    user$research_group <- row$research_group[[1]] %||% ""
    user$cost_center <- row$cost_center[[1]] %||% ""
    user$role <- role
    user$is_admin <- role_is_admin(role)
    load_projects()
  }

  current_user_role <- function() {
    ms_normalize_user_role(user$role %||% "user", as.integer(isTRUE(user$is_admin)))
  }

  can_view_admin_panels <- function() {
    role_is_admin(current_user_role())
  }

  can_edit_all_projects <- function() {
    role_can_edit_projects(current_user_role())
  }

  can_manage_project_costs <- function() {
    role_can_manage_project_costs(current_user_role())
  }

  can_delete_projects <- function() {
    role_is_admin(current_user_role())
  }

  proxy_login_attempted <- reactiveVal(FALSE)
  observe({
    if (isTRUE(user$logged_in) || isTRUE(proxy_login_attempted())) return()
    if (!is_ldap_mode()) return()
    proxy_username <- get_proxy_username()
    if (!nzchar(proxy_username)) {
      if (!isTRUE(ldap_warned()) && to_bool(Sys.getenv("LDAP_DEBUG", "0"))) {
        req <- session$request
        cat(
          "LDAP DEBUG: LDAP mode active but no authenticated user found",
          "X_REMOTE_USER=", get_req_header(req, "x-remote-user") %||% "<missing>",
          "REMOTE_USER=", scalar_text(req$REMOTE_USER, "<missing>"),
          "X_FORWARDED_USER=", get_req_header(req, "x-forwarded-user") %||% "<missing>",
          "CLIENT_URL_SEARCH=", client_url_search() %||% "<missing>",
          "SESSION_URL_SEARCH=", scalar_text(session$clientData$url_search, "<missing>"),
          "REQ_QUERY_STRING=", scalar_text(req$QUERY_STRING, "<missing>"),
          "\n",
          file = stderr()
        )
        flush.console()
      }
      ldap_warned(TRUE)
      return()
    }

    proxy_login_attempted(TRUE)
    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    row <- ensure_ldap_user(con, proxy_username)
    apply_user_row(row)
  })

  login_panel <- function() {
    ldap_mode <- is_ldap_mode()
    div(
      class = "login-page",
      div(
        class = "login-box",
        h2(if (ldap_mode) "LDAP Authentication" else "Mass Spectrometry Project Submission"),
        guideline_panel(),
        if (!is.null(startup_db_error)) {
          div(class = "error-box", strong("Database issue detected: "), startup_db_error)
        },
        if (ldap_mode) {
          div(
            class = "auth-status-box",
            strong("LDAP proxy mode is active."),
            p("Waiting for Apache to pass the authenticated user to Shiny."),
            if (trust_proxy_auth_user_query()) {
              p("For local proxy simulation, reopen this app URL with ?auth_user=<username>.")
            },
            div(
              class = "auth-env",
              tags$span("AUTH_MODE=", tags$code(auth_mode())),
              tags$span("TRUST_PROXY_AUTH_USER_QUERY=", tags$code(Sys.getenv("TRUST_PROXY_AUTH_USER_QUERY", "0")))
            )
          )
        } else {
          tagList(
            textInput("login_username", "Username", placeholder = "Local test user or MPIB username"),
            passwordInput("login_password", "Password", placeholder = "Password"),
            actionButton("login_btn", "Login", class = "btn btn-primary login-button")
          )
        }
      )
    )
  }

  main_panel <- function() {
    tabs <- list(
      tabPanel(
        "Projects",
        uiOutput("project_landing_text"),
        warning_banner(compact = TRUE),
        div(
          class = "action-bar",
          actionButton("new_project_btn", "Create New Project", class = "btn btn-primary"),
          actionButton("edit_project_btn", "Edit Selected", class = "btn btn-secondary"),
          downloadButton("download_original_submission_btn", "Submission report"),
          uiOutput("invoice_download_ui", inline = TRUE),
          if (can_delete_projects()) actionButton("delete_project_btn", "Delete Selected", class = "btn btn-danger")
        ),
        uiOutput("project_type_filter_ui"),
        DTOutput("projects_table")
      )
    )

    if (can_view_admin_panels()) {
      tabs <- c(tabs, list(tabPanel("Admin", uiOutput("admin_interface"))))
    }

    div(
      id = "main_app",
      div(
        class = "app-header",
        div(class = "header-left", img(src = "logo.png", class = "header-logo"), "Mass Spectrometry Core Facility"),
        div(class = "header-title", "MS Project Management"),
        div(
          class = "header-right",
          span(paste("Signed in as", user$username)),
          if (role_is_admin(current_user_role())) span(class = "admin-chip", "Admin"),
          if (identical(current_user_role(), "technician")) span(class = "admin-chip", "Technician"),
          actionButton("logout_btn", "End Session", class = "btn btn-light")
        )
      ),
      div(class = "main-content", do.call(tabsetPanel, c(list(id = "main_tabs"), tabs))),
      div(class = "app-footer", img(src = "bioinfo_core_concept_01_lockup.svg", class = "footer-logo"))
    )
  }

  output$app_ui <- renderUI({
    if (!isTRUE(user$logged_in)) login_panel() else main_panel()
  })

  output$project_landing_text <- renderUI({
    admin_refresh()
    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    render_landing_text_blocks(load_landing_text_blocks(con))
  })

  observeEvent(input$login_btn, {
    if (is_ldap_mode()) {
      showNotification("Local password login is disabled in LDAP mode.", type = "warning")
      return()
    }
    req(input$login_username, input$login_password)
    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)

    row <- dbGetQuery(con, "SELECT * FROM users WHERE lower(username) = lower(?) LIMIT 1", params = list(trimws(input$login_username)))
    if (nrow(row) == 0 || row$password[[1]] != ms_hash_password(input$login_password)) {
      showNotification("Login failed.", type = "error")
      return()
    }
    apply_user_row(row)
  })

  observeEvent(input$logout_btn, {
    user$logged_in <- FALSE
    user$user_id <- NULL
    user$username <- NULL
    user$role <- "user"
    user$is_admin <- FALSE
    projects_data(data.frame())
  })

  load_projects <- function() {
    if (!isTRUE(user$logged_in)) return()
    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)

    if (can_edit_all_projects()) {
      projects <- dbGetQuery(con, paste0("
        SELECT p.id, p.project_code, p.project_name, pt.name AS project_type,
               p.responsible_user, p.submitter_name, p.submitter_email,
               p.column_type, p.column_type_other, p.ms_machine, p.ms_machine_other,
               COALESCE(
                 NULLIF(CASE
                   WHEN lower(trim(COALESCE(p.data_acquisition, ''))) = 'discuss with facility' THEN ''
                   ELSE trim(COALESCE(p.data_acquisition, ''))
                 END, ''),
                 CASE p.project_type
                   WHEN 'metabolomics' THEN NULLIF(CASE
                     WHEN lower(trim(COALESCE(p.metabolomics_acquisition_mode, ''))) = 'discuss with facility' THEN ''
                     ELSE trim(COALESCE(p.metabolomics_acquisition_mode, ''))
                   END, '')
                   ELSE ''
                 END,
                 ''
               ) AS data_acquisition_display,
               CASE p.project_type
                 WHEN 'intact_mass' THEN p.intact_project_type
                 WHEN 'proteomics' THEN p.proteomics_project_type
                 WHEN 'metabolomics' THEN p.metabolomics_analysis_type
               END AS selected_project_type,
               CASE p.project_type
                 WHEN 'intact_mass' THEN p.intact_sample_type
                 WHEN 'proteomics' THEN p.proteomics_sample_type
                 WHEN 'metabolomics' THEN p.metabolomics_sample_type
               END AS selected_sample_type,
               CASE p.project_type
                 WHEN 'metabolomics' THEN p.metabolomics_approach
               END AS selected_approach,
               COALESCE(NULLIF(owner.full_name, ''), NULLIF(p.submitter_name, ''), '') AS customer_full_name,
               COALESCE(NULLIF(p.responsible_user, ''), NULLIF(owner.username, ''), '') AS customer_username,
               COALESCE(p.last_status_update_at, p.created_at) AS last_status_update_at,
               ", project_technician_names_sql, " AS technician,
               trim(
                 COALESCE(bh.name, '') || ' ' ||
                 COALESCE(bh.surname, '') ||
                 CASE
                   WHEN bh.cost_center IS NOT NULL AND trim(bh.cost_center) != ''
                   THEN ' - ' || bh.cost_center
                   ELSE ''
                 END
               ) AS budget_holder,
               p.num_samples, p.technical_replicates, p.status, p.total_cost, p.created_at
        FROM projects p
        LEFT JOIN project_types pt ON p.project_type = pt.slug
        LEFT JOIN budget_holders bh ON p.budget_id = bh.id
        LEFT JOIN users owner ON p.user_id = owner.id
        ORDER BY p.created_at DESC, p.id DESC
      "))
    } else {
      projects <- dbGetQuery(con, paste0("
        SELECT p.id, p.project_code, p.project_name, pt.name AS project_type,
               p.responsible_user, p.submitter_name, p.submitter_email,
               COALESCE(
                 NULLIF(CASE
                   WHEN lower(trim(COALESCE(p.data_acquisition, ''))) = 'discuss with facility' THEN ''
                   ELSE trim(COALESCE(p.data_acquisition, ''))
                 END, ''),
                 CASE p.project_type
                   WHEN 'metabolomics' THEN NULLIF(CASE
                     WHEN lower(trim(COALESCE(p.metabolomics_acquisition_mode, ''))) = 'discuss with facility' THEN ''
                     ELSE trim(COALESCE(p.metabolomics_acquisition_mode, ''))
                   END, '')
                   ELSE ''
                 END,
                 ''
               ) AS data_acquisition_display,
               CASE p.project_type
                 WHEN 'intact_mass' THEN p.intact_project_type
                 WHEN 'proteomics' THEN p.proteomics_project_type
                 WHEN 'metabolomics' THEN p.metabolomics_analysis_type
               END AS selected_project_type,
               CASE p.project_type
                 WHEN 'intact_mass' THEN p.intact_sample_type
                 WHEN 'proteomics' THEN p.proteomics_sample_type
                 WHEN 'metabolomics' THEN p.metabolomics_sample_type
               END AS selected_sample_type,
               CASE p.project_type
                 WHEN 'metabolomics' THEN p.metabolomics_approach
               END AS selected_approach,
               COALESCE(NULLIF(owner.full_name, ''), NULLIF(p.submitter_name, ''), '') AS customer_full_name,
               COALESCE(NULLIF(p.responsible_user, ''), NULLIF(owner.username, ''), '') AS customer_username,
               COALESCE(p.last_status_update_at, p.created_at) AS last_status_update_at,
               ", project_technician_names_sql, " AS technician,
               trim(
                 COALESCE(bh.name, '') || ' ' ||
                 COALESCE(bh.surname, '') ||
                 CASE
                   WHEN bh.cost_center IS NOT NULL AND trim(bh.cost_center) != ''
                   THEN ' - ' || bh.cost_center
                   ELSE ''
                 END
               ) AS budget_holder,
               p.num_samples, p.technical_replicates, p.status, p.total_cost, p.created_at
        FROM projects p
        LEFT JOIN project_types pt ON p.project_type = pt.slug
        LEFT JOIN budget_holders bh ON p.budget_id = bh.id
        LEFT JOIN users owner ON p.user_id = owner.id
        WHERE p.user_id = ? OR lower(p.responsible_user) = lower(?)
        ORDER BY p.created_at DESC, p.id DESC
      "), params = list(user$user_id, user$username))
    }
    projects$customer <- customer_labels(
      projects$customer_full_name,
      projects$customer_username,
      projects$submitter_name
    )
    projects$project_type_display <- mapply(
      project_type_table_label,
      projects$selected_project_type,
      rep("", nrow(projects)),
      rep("", nrow(projects)),
      projects$project_type,
      USE.NAMES = FALSE
    )
    selected_sample_types <- projects$selected_sample_type %||% character(nrow(projects))
    projects$sample_type_display <- trimws(as.character(selected_sample_types))
    projects$sample_type_display[is.na(projects$sample_type_display)] <- ""
    projects_data(projects)
  }

  output$project_type_filter_ui <- renderUI({
    dat <- projects_data()
    if (is.null(dat) || nrow(dat) == 0 || !("project_type" %in% names(dat))) return(NULL)
    types <- sort(unique(trimws(as.character(dat$project_type %||% ""))))
    types <- types[nzchar(types)]
    if (length(types) <= 1) return(NULL)
    div(
      class = "project-table-filter",
      selectInput("project_type_filter", "Project Type", choices = c("All project types" = "", setNames(types, types)), selected = "")
    )
  })

  filtered_projects_data <- reactive({
    dat <- projects_data()
    if (is.null(dat) || nrow(dat) == 0) return(dat)
    selected_type <- trim_scalar(input$project_type_filter)
    if (nzchar(selected_type) && "project_type" %in% names(dat)) {
      dat <- dat[trimws(as.character(dat$project_type)) == selected_type, , drop = FALSE]
    }
    dat
  })

  output$projects_table <- renderDT({
    dat <- filtered_projects_data()
    if (is.null(dat) || nrow(dat) == 0) {
      return(datatable(data.frame(Message = "No projects yet."), rownames = FALSE, options = list(dom = "t")))
    }
    dat$status_update <- vapply(seq_len(nrow(dat)), function(i) {
      as.character(status_with_date(
        dat$status[[i]],
        dat$last_status_update_at[[i]],
        class = "status-date status-date-table"
      ))
    }, character(1))
    display_columns <- c(
      project_code = "Project ID",
      customer = "Customer",
      project_type_display = "Project Type",
      sample_type_display = "Sample Type",
      num_samples = "Biological Samples",
      technical_replicates = "Technical Replicates"
    )
    if (can_edit_all_projects()) {
      dat$column_type_display <- mapply(
        project_option_display,
        dat$column_type,
        dat$column_type_other,
        USE.NAMES = FALSE
      )
      dat$ms_machine_display <- mapply(
        project_option_display,
        dat$ms_machine,
        dat$ms_machine_other,
        USE.NAMES = FALSE
      )
      display_columns <- c(
        display_columns,
        status_update = "Status",
        technician = "Sample handler",
        column_type_display = "Column Type",
        ms_machine_display = "MS Machine",
        data_acquisition_display = "Data Acquisition"
      )
    } else {
      display_columns <- c(
        display_columns,
        data_acquisition_display = "Data Acquisition"
      )
    }
    display_columns <- c(
      display_columns,
      budget_holder = "Budget holder",
      total_cost = "Total Cost",
      created_at = "Created"
    )
    display <- dat[, names(display_columns), drop = FALSE]
    names(display) <- unname(display_columns)
    table <- datatable(
      display,
      escape = FALSE,
      selection = "single",
      rownames = FALSE,
      options = list(pageLength = 15, scrollX = TRUE)
    )
    table <- formatCurrency(table, "Total Cost", currency = "€", digits = 2)

    if (dt_available) {
      project_type_colors <- c(
        "Intact / Native Mass" = "rgba(221,204,119,0.16)",
        "Proteomics" = "rgba(136,204,238,0.16)",
        "Metabolomics" = "rgba(204,102,119,0.14)"
      )
      row_colors <- unname(project_type_colors[dat$project_type])
      unique_display <- !duplicated(dat$project_type_display)
      table <- formatStyle(
        table,
        "Project Type",
        target = "row",
        backgroundColor = styleEqual(
          dat$project_type_display[unique_display],
          row_colors[unique_display]
        )
      )
    }
    table
  })

  selected_project_row <- reactive({
    dat <- filtered_projects_data()
    selected <- input$projects_table_rows_selected
    if (is.null(selected) || length(selected) == 0 || nrow(dat) < selected[1]) return(NULL)
    dat[selected[1], , drop = FALSE]
  })

  measurement_selector <- function(types) {
    template_download_ids <- c(
      intact_mass = "download_intact_template",
      proteomics = "download_proteomics_template",
      metabolomics = "download_metabolomics_template"
    )
    div(
      class = "measurement-select",
      h4("Step 1 - Measurement Type Selection"),
      p("Choose one project type before the rest of the submission form is shown."),
      radioButtons(
        "project_type",
        label = NULL,
        selected = character(0),
        choiceNames = lapply(seq_len(nrow(types)), function(i) {
          download_id <- unname(template_download_ids[types$slug[i]])
          div(
            class = "measurement-choice",
            style = paste0("border-top-color:", types$color[i], ";"),
            strong(types$name[i]),
            span(types$description[i]),
            downloadButton(download_id, paste(types$name[i], "Template"), class = "btn btn-default btn-sm template-card-download")
          )
        }),
        choiceValues = types$slug,
        width = "100%"
      )
    )
  }

  template_download <- function(project_type) {
    downloadHandler(
      filename = function() {
        basename(template_path_for_project_type(project_type()))
      },
      content = function(file) {
        path <- template_path_for_project_type(project_type())
        if (file.exists(path)) {
          file.copy(path, file, overwrite = TRUE)
        } else {
          stop("The requested .xlsx sample-sheet template is unavailable.")
        }
      },
      contentType = "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet"
    )
  }

  output$download_intact_template <- template_download(function() "intact_mass")
  output$download_proteomics_template <- template_download(function() "proteomics")
  output$download_metabolomics_template <- template_download(function() "metabolomics")
  output$download_selected_template <- template_download(function() trim_scalar(input$project_type, "proteomics"))

  observeEvent(input$new_project_btn, {
    session$sendCustomMessage(
      "reset-project-upload-inputs",
      list(ids = c(
        "sample_table_upload",
        "intact_fasta",
        "proteomics_fasta",
        "metabolomics_library",
        "proteomics_additional_sample_files",
        "metabolomics_additional_sample_files"
      ))
    )
    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    types <- load_project_types(con)

    showModal(modalDialog(
      title = "New MS Project Submission",
      size = "l",
      easyClose = FALSE,
      footer = tagList(
        modalButton("Cancel"),
        actionButton("create_project_btn", "Submit Project", class = "btn btn-primary")
      ),
      warning_banner(),
      measurement_selector(types),
      uiOutput("new_project_form")
    ))
  })

  project_and_sample_type_ui <- function(project_type, con) {
    if (identical(project_type, "intact_mass")) {
      return(fluidRow(
        column(6, selectInput("intact_project_type", "Project Type *", choices = load_choice_values(con, "intact_project_type"))),
        column(6, selectInput("intact_sample_type", "Sample Type *", choices = load_choice_values(con, "intact_sample_type")))
      ))
    }
    if (identical(project_type, "proteomics")) {
      return(fluidRow(
        column(6, selectizeInput("proteomics_project_type", "Project Type *", choices = load_choice_values(con, "proteomics_project_type"), multiple = TRUE, options = list(placeholder = "Select one or more project types"))),
        column(6, selectizeInput("proteomics_sample_type", field_label("Sample Type *", "Selecting one or more sample types is allowed. Gel Band /Gel Lane shows the gel image upload and confirmation."), choices = load_choice_values(con, "proteomics_sample_type"), multiple = TRUE, options = list(placeholder = "Select one or more sample types")))
      ))
    }
    fluidRow(
      column(6, selectInput(
        "metabolomics_analysis_type",
        "Project Type *",
        choices = load_choice_values(con, "metabolomics_analysis_type"),
        selected = "Metabolomics"
      )),
      column(6, selectizeInput(
        "metabolomics_sample_type",
        field_label("Sample Type *", "multiple samples types allowed. Please add the amount information accordingly"),
        choices = unique(c(setdiff(load_choice_values(con, "metabolomics_sample_type"), "Protein Pellet"), "Tissue")),
        multiple = TRUE,
        options = list(placeholder = "Multiple sample types allowed")
      ))
    )
  }

  output$new_project_form <- renderUI({
    req(input$project_type)
    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    holders <- load_budget_holders(con)
    budget_groups <- c("Choose PI / Group" = "", budget_holder_group_choices(holders))
    selected_budget_group <- match_budget_holder_group(holders, user$research_group)
    refs <- load_reference_values(con)
    name_parts <- split_full_name(user$full_name, user$username)

    tagList(
      div(
        class = "form-section",
        h4("1. Contact and Billing"),
        fluidRow(
          column(6, textInput("submitter_first_name", field_label("First name *", "Auto-filled from the login session."), value = name_parts$first)),
          column(6, textInput("submitter_last_name", field_label("Last name *", "Auto-filled from the login session."), value = name_parts$last))
        ),
        fluidRow(
          column(6, textInput("submitter_email", field_label("E-mail *", "Used for confirmation and status notifications."), value = user$email)),
          column(6, textInput("responsible_user", field_label("Responsible user *", "Usually the logged-in user; admins may submit on behalf of someone else."), value = user$username))
        ),
        fluidRow(
          column(6, selectInput("budget_pi", field_label("PI / Group *", "First and last name of the PI."), choices = budget_groups, selected = selected_budget_group)),
          column(6, uiOutput("billing_group_ui"))
        ),
        uiOutput("budget_holder_notice")
      ),
      div(
        id = "sample_overview_section",
        class = "form-section",
        h4(if (input$project_type %in% c("proteomics", "metabolomics")) "2. Sample Overview" else "2. Sample Overview Table"),
        div(
          class = "info-note",
          if (identical(input$project_type, "intact_mass")) {
            "Required for Intact projects. Upload the completed .xlsx template; only its first worksheet is imported and stored as a tab-delimited text file."
          } else {
            "Required. Download and complete the .xlsx template. The first worksheet contains the sample list; locked example worksheets are for guidance and are not imported."
          }
        ),
        div(
          class = "sample-upload-actions",
          fileInput(
            "sample_table_upload",
            "Upload sample overview workbook (required) (.xlsx)",
            accept = ".xlsx"
          ),
          downloadButton("download_selected_template", paste("Download", project_type_template_label(input$project_type), "Template"))
        ),
        if (identical(input$project_type, "proteomics")) {
          fileInput(
            "proteomics_additional_sample_files",
            field_label(
              "Additional sample information (optional) (.jpg / .png / .pdf / .docx)",
              "For in-gel samples, please provide an image of the entire gel indicating which bands to analyze. Label each band with a sample number matching with the sample overview table."
            ),
            multiple = TRUE,
            accept = c(".jpg", ".png", ".pdf", ".docx")
          )
        },
        if (identical(input$project_type, "metabolomics")) {
          fileInput(
            "metabolomics_additional_sample_files",
            field_label(
              "Additional sample information (optional) (.jpg / .png / .pdf / .docx)",
              "Upload images or documents that provide additional sample information."
            ),
            multiple = TRUE,
            accept = c(".jpg", ".png", ".pdf", ".docx")
          )
        },
        uiOutput("sample_table_validation_preview"),
        div(
          class = "info-note",
          if (identical(input$project_type, "intact_mass")) {
            "Please label submitted tubes exactly as listed in the uploaded template."
          } else {
            MS_SAMPLE_TABLE_STATEMENT
          }
        )
      ),
      div(
        class = "form-section",
        h4("3. Sample Information"),
        project_and_sample_type_ui(input$project_type, con),
        if (identical(input$project_type, "intact_mass")) {
          textInput("submission_date", field_label("Date of project submission *", "Auto-set to today."), value = as.character(Sys.Date()))
        },
        if (input$project_type == "metabolomics") {
          fluidRow(
            column(
              6,
              textInput("submission_date", field_label("Date of project submission *", "Auto-set to today."), value = as.character(Sys.Date())),
              readonly_numeric_input("num_samples", field_label("Biological Samples", "Automatically calculated from the number of rows in the uploaded sample overview table."), value = 0, min = 0, step = 1),
              readonly_numeric_input("technical_replicates", field_label("Replicates", "Automatically calculated from the unique values in the Replicate column of the uploaded sample sheet."), value = 0, min = 0, step = 1),
              selectizeInput(
                "metabolomics_species",
                field_label("Species", "Human, mouse, rat, yeast, E. coli, other; multiple entries allowed."),
                choices = refs,
                multiple = TRUE
              )
            ),
            column(
              6,
              uiOutput("metabolomics_sample_type_details")
            )
          )
        } else if (input$project_type == "intact_mass") {
          tagList(
            textAreaInput("sample_buffer", field_label("Buffer / Solvent *", "List buffer type, salts, detergents, reducing agents, glycerol %, pH, and organic co-solvents."), rows = 3),
            selectInput(
              "concentration_method",
              "Method for Concentration",
              choices = c("Not selected" = "", load_choice_values(con, "concentration_method")),
              selected = ""
            )
          )
        } else if (input$project_type == "proteomics") {
          fluidRow(
            column(
              6,
              textInput("submission_date", field_label("Date of project submission *", "Auto-set to today."), value = as.character(Sys.Date())),
              readonly_numeric_input("num_samples", field_label("Biological Samples", "Automatically calculated from the number of rows in the uploaded sample overview table."), value = 0, min = 0, step = 1),
              readonly_numeric_input("technical_replicates", field_label("Replicates", "Automatically calculated from the unique values in the Replicate column of the uploaded sample sheet."), value = 0, min = 0, step = 1)
            ),
            column(
              6,
              conditionalPanel(
                condition = "/(solution|gel band|on-beads|supernatant|enrichment)/i.test(String(input.proteomics_sample_type || '')) || ['ready-to-load (digested)', 'ready-to-load (digested+desalted)'].indexOf(String(input.proteomics_sample_type || '').toLowerCase()) >= 0",
                conditionalPanel(
                  condition = "['ready-to-load (digested)', 'ready-to-load (digested+desalted)'].indexOf(String(input.proteomics_sample_type || '').toLowerCase()) < 0",
                  textAreaInput(
                    "sample_buffer",
                    field_label("Buffer / Solvent", "List buffer type, salts, detergents, reducing agents, glycerol %, pH, and organic co-solvents. PBS, HEPES, and Tris can interfere with ESI."),
                    rows = 3
                  )
                ),
                radioButtons(
                  "concentration_determination",
                  field_label("Concentration determination", "Indicate whether concentration was determined."),
                  choices = load_choice_values(con, "concentration_determination"),
                  selected = character(0),
                  inline = TRUE
                ),
                conditionalPanel(
                  condition = "['ready-to-load (digested)', 'ready-to-load (digested+desalted)'].indexOf(input.proteomics_sample_type) < 0",
                  selectInput("concentration_method", "Method", choices = c("", load_choice_values(con, "concentration_method"))),
                  fluidRow(
                    column(8, textInput("sample_volume", field_label("Volume submitted", "Numeric volume submitted.", "50"))),
                    column(4, selectInput("sample_volume_unit", "Unit", choices = load_choice_values(con, "volume_unit"), selected = "uL"))
                  )
                )
              ),
              conditionalPanel(
                condition = "['cell pellet', 'protein pellet', 'tissue'].indexOf(String(input.proteomics_sample_type || '').toLowerCase()) >= 0",
                textInput(
                  "sample_amount",
                  field_label("Sample amount", "Describe the total amount of submitted material.", "1 mg protein, 1e6 cells, 5 mg tissue")
                )
              )
            )
          )
        } else {
          tagList(
            textAreaInput("sample_buffer", field_label("Buffer / Solvent *", "List buffer type, salts, detergents, reducing agents, glycerol %, pH, and organic co-solvents. PBS, HEPES, and Tris can interfere with ESI."), rows = 3),
            fluidRow(
              column(6, radioButtons("concentration_determination", field_label("Concentration determination *", "Indicate whether concentration was determined."), choices = load_choice_values(con, "concentration_determination"), inline = TRUE)),
              column(6, selectInput("concentration_method", "Method", choices = c("", load_choice_values(con, "concentration_method"))))
            ),
            fluidRow(
              column(4, textInput("sample_volume", field_label("Volume submitted *", "Numeric volume submitted.", "50"))),
              column(2, selectInput("sample_volume_unit", "Unit", choices = load_choice_values(con, "volume_unit"), selected = "uL")),
              column(6, textInput("sample_amount", field_label("Sample amount *", "Describe the total submitted material.", "1e6 cells, 50 uL plasma, or 5 mg tissue")))
            )
          )
        }
      ),
      div(
        class = "form-section",
        h4("4. Biological Question"),
        fluidRow(
          column(6, textAreaInput(
            "sample_notes",
            field_label(
              "What do you want to know?",
              "Describe the biological question, hypothesis, and expected outcome."
            ),
            rows = 4
          )),
          column(6, textAreaInput("special_requirements", field_label("Special requirements", "Optional constraints, timing, safety notes, or facility discussion notes."), rows = 4))
        )
      ),
      type_specific_new_project_ui(input$project_type, con, refs),
      warning_banner(compact = TRUE)
    )
  })

  output$billing_group_ui <- renderUI({
    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    holders <- load_budget_holders(con)
    selected_group <- trim_scalar(input$budget_pi)
    if (!nzchar(selected_group)) {
      selected_group <- match_budget_holder_group(holders, user$research_group)
    }

    rows <- budget_holders_for_group(holders, selected_group)
    if (nrow(rows) == 0) {
      return(selectInput(
        "budget_id",
        field_label("Billing Group *", "Cost center for the selected PI / Group."),
        choices = c("Choose PI / Group first" = "")
      ))
    }

    labels <- trimws(as.character(rows$cost_center %||% ""))
    labels[!nzchar(labels)] <- "N.A."
    choices <- setNames(as.character(rows$id), labels)
    automatic_id <- match_budget_holder_id(holders, selected_group, user$cost_center)
    selected <- trim_scalar(input$budget_id)
    if (!(selected %in% unname(choices))) {
      selected <- automatic_id
    }
    if (nrow(rows) > 1 && !nzchar(selected)) {
      choices <- c("Choose cost center" = "", choices)
    }

    selectInput(
      "budget_id",
      field_label("Billing Group *", "Cost center for the selected PI / Group."),
      choices = choices,
      selected = selected
    )
  })

  output$budget_holder_notice <- renderUI({
    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    holders <- load_budget_holders(con)
    budget_holder_notice_ui(holders, input$budget_pi, input$budget_id)
  })

  output$metabolomics_sample_type_details <- renderUI({
    selected <- trimws(as.character(input$metabolomics_sample_type %||% character()))
    selected <- selected[nzchar(selected)]
    if (length(selected) == 0) return(NULL)

    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    volume_units <- load_choice_values(con, "volume_unit", c("uL", "mL", "other"))

    div(
      class = "sample-type-details",
      lapply(selected, function(sample_type) {
        suffix <- gsub("[^A-Za-z0-9]", "_", sample_type)
        if (identical(sample_type, "Cell Pellet")) {
          fluidRow(
            class = "sample-type-detail-row",
            column(6, textInput(paste0("metabolomics_cell_number_", suffix), field_label("Cell number", "Number of cells in the pellet."))),
            column(6, selectInput(paste0("metabolomics_cell_number_unit_", suffix), "Unit", choices = c("cells", "million cells", "other")))
          )
        } else if (identical(sample_type, "Supernatant")) {
          fluidRow(
            class = "sample-type-detail-row",
            column(6, textInput(paste0("metabolomics_supernatant_volume_", suffix), field_label("Volume submitted", "Submitted volume for supernatant samples."))),
            column(6, selectInput(paste0("metabolomics_supernatant_volume_unit_", suffix), "Unit", choices = volume_units, selected = "uL"))
          )
        } else if (identical(sample_type, "Tissue")) {
          fluidRow(
            class = "sample-type-detail-row",
            column(6, textInput(paste0("metabolomics_tissue_weight_", suffix), field_label("Sample amount", "Submitted tissue amount."))),
            column(6, selectInput(paste0("metabolomics_tissue_weight_unit_", suffix), "Unit", choices = c("ug", "mg", "g", "other"), selected = "mg"))
          )
        } else {
          fluidRow(
            class = "sample-type-detail-row",
            column(6, textInput(paste0("metabolomics_volume_", suffix), field_label(paste("Volume submitted -", sample_type), "Submitted volume for this sample type."))),
            column(6, selectInput(paste0("metabolomics_volume_unit_", suffix), "Unit", choices = volume_units, selected = "uL"))
          )
        }
      })
    )
  })

  output$sample_table_validation_preview <- renderUI({
    if (is.null(input$sample_table_upload) || nrow(input$sample_table_upload) == 0) return(NULL)
    result <- read_sample_table_upload(
      input$sample_table_upload,
      input$project_type,
      selected_project_types = if (identical(input$project_type, "proteomics")) input$proteomics_project_type else NULL,
      selected_sample_types = if (identical(input$project_type, "proteomics")) input$proteomics_sample_type else if (identical(input$project_type, "metabolomics")) input$metabolomics_sample_type else NULL
    )
    if (length(result$errors) > 0) {
      return(div(
        class = "error-box",
        tags$strong("Sample table needs attention"),
        tags$ul(lapply(result$errors, tags$li))
      ))
    }
    div(
      class = "info-note",
      paste0(
        "Sample sheet parsed successfully: ", nrow(result$table), " biological sample rows",
        if (result$replicate_count > 0) paste0(" and ", result$replicate_count, " unique replicate value", if (result$replicate_count == 1) "" else "s") else "",
        "."
      )
    )
  })

  observeEvent(list(
    input$sample_table_upload,
    input$project_type,
    input$proteomics_project_type,
    input$proteomics_sample_type,
    input$metabolomics_sample_type
  ), {
    if (is.null(input$sample_table_upload) || nrow(input$sample_table_upload) == 0) {
      updateNumericInput(session, "num_samples", value = 0)
      updateNumericInput(session, "technical_replicates", value = 0)
      return()
    }
    result <- read_sample_table_upload(
      input$sample_table_upload,
      input$project_type,
      selected_project_types = if (identical(input$project_type, "proteomics")) input$proteomics_project_type else NULL,
      selected_sample_types = if (identical(input$project_type, "proteomics")) input$proteomics_sample_type else if (identical(input$project_type, "metabolomics")) input$metabolomics_sample_type else NULL
    )
    row_count <- if (is.null(result$table)) 0L else nrow(result$table)
    updateNumericInput(session, "num_samples", value = row_count)
    updateNumericInput(session, "technical_replicates", value = result$replicate_count %||% 0L)
  }, ignoreInit = TRUE)

  type_specific_new_project_ui <- function(project_type, con, refs) {
    if (project_type == "intact_mass") {
      return(div(
      class = "form-section type-intact",
      h4("5. Intact / Native / QC"),
        conditionalPanel("input.intact_project_type == 'Native Protein Complex'", textInput("intact_stoichiometry", field_label("Stoichiometry", "Shown for native protein complexes.", "alpha-beta-gamma heterotrimer, 1:1:2"))),
        textAreaInput("intact_tags_modifications", field_label("Tags / Modifications", "Purification tags, fusion partners, known PTMs, disulfide bonds; write NA if not applicable.", "His6-SUMO, TEV site"), rows = 2),
        fileInput("intact_fasta", field_label("FASTA file upload", "Required for recombinant, tagged, mutated, or non-standard proteins. Allowed .fasta, .fa, .faa, .fna files."), accept = c(".fasta", ".fa", ".faa", ".fna")),
        tags$details(tags$summary("Show FASTA example"), pre(">protein_A His6 tagged construct\nMKWVTFISLLLLFSSAYSRGVFRRDAHKSEVAHRFKDLGE"))
      ))
    }

    if (project_type == "proteomics") {
      return(div(
      class = "form-section type-proteomics",
      h4("5. Proteomics – Data Analysis"),
        radioButtons("proteomics_acquisition_mode", field_label("Acquisition mode *", "Choose DDA, DIA, no preference, or discuss with facility."), choices = load_choice_values(con, "proteomics_acquisition_mode"), selected = "Discuss with facility", inline = TRUE),
        selectInput(
          "proteomics_quantification_strategy",
          field_label("Quantification strategy", "Optional. Label-free, SILAC, no quantification, or other."),
          choices = c("Not selected" = "", load_choice_values(con, "proteomics_quantification_strategy"))
        ),
        conditionalPanel(
          "input.proteomics_quantification_strategy == 'SILAC'",
          selectizeInput("proteomics_silac_amino_acids", "SILAC amino acids", choices = load_choice_values(con, "silac_amino_acids"), multiple = TRUE)
        ),
        selectizeInput(
          "proteomics_species",
          field_label(
            "Species *",
            "Default search database is the UniProt reference proteome for the selected species. For recombinant samples, select the expression host; choose Other when it is not listed. Multiple species or hosts are allowed."
          ),
          choices = refs,
          multiple = TRUE
        ),
        fileInput("proteomics_fasta", field_label("FASTA file upload", "Required for recombinant, tagged, mutated, or non-standard proteins. Allowed .fasta, .fa, .faa, .fna files."), accept = c(".fasta", ".fa", ".faa", ".fna"), multiple = TRUE),
        tags$details(tags$summary("Show FASTA example"), pre(">protein_A His6 tagged construct\nMKWVTFISLLLLFSSAYSRGVFRRDAHKSEVAHRFKDLGE")),
        div(class = "info-note", "FASTA upload is critical for correct database searching of non-standard constructs. Users with standard proteins leave it blank."),
        selectInput("proteomics_digestion_enzyme", field_label("Digestion enzyme", "Default is Trypsin, which cleaves C-terminally of K and R."), choices = load_choice_values(con, "digestion_enzyme"), selected = "Trypsin"),
        conditionalPanel(
          "input.proteomics_digestion_enzyme == 'Other'",
          textInput("proteomics_digestion_enzyme_other", "Other digestion description")
        ),
        selectizeInput("proteomics_ptms", field_label("PTMs / Variable modifications", "Select modifications to include in search."), choices = load_choice_values(con, "ptm_variable_modifications"), multiple = TRUE),
        conditionalPanel(
          "(input.proteomics_project_type || []).some(function(value) { return String(value).indexOf('Crosslinking') === 0; })",
          selectInput("proteomics_crosslinker", field_label("Crosslinker", "Shown for XL-MS.", "PhoX, DSS/BS3, DSSO, EDC"), choices = c("", load_choice_values(con, "crosslinker")))
        )
      ))
    }

    div(
      class = "form-section type-metabolomics",
      h4("5. Metabolomics – Data Analysis"),
      radioButtons(
        "metabolomics_approach",
        field_label("Acquisition Approach *", "Choose targeted, untargeted, both, or discuss with the facility."),
        choices = unique(c(
          load_choice_values(con, "metabolomics_approach", c("Targeted", "Untargeted", "both")),
          "Discuss with facility"
        )),
        selected = "Discuss with facility",
        inline = TRUE
      ),
      conditionalPanel(
        "input.metabolomics_approach == 'Targeted' || input.metabolomics_approach == 'both'",
        textAreaInput("metabolomics_targeted_analyte_text", field_label("Targeted analyte list", "List compound names, CAS numbers, or HMDB IDs."), rows = 3),
        fileInput("metabolomics_library", "Targeted analyte file (.xlsx / .csv / .txt / .tsv)", accept = c(".xlsx", ".csv", ".txt", ".tsv"))
      ),
      textAreaInput("metabolomics_notes", "Metabolomics notes", rows = 3)
    )
  }

  validate_project_form <- function() {
    errors <- character()
    selected_type <- trim_scalar(input$project_type)
    required <- c(
      submitter_first_name = "First name",
      submitter_last_name = "Last name",
      submitter_email = "E-mail",
      responsible_user = "Responsible user",
      budget_id = "Billing Group",
      budget_pi = "PI / Group"
    )
    for (id in names(required)) {
      if (!non_empty(input[[id]])) errors <- c(errors, paste(required[[id]], "is required."))
    }

    sample_table_result <- read_sample_table_upload(
      input$sample_table_upload,
      selected_type,
      required = TRUE,
      selected_project_types = if (identical(selected_type, "proteomics")) input$proteomics_project_type else NULL,
      selected_sample_types = if (identical(selected_type, "proteomics")) input$proteomics_sample_type else if (identical(selected_type, "metabolomics")) input$metabolomics_sample_type else NULL
    )
    errors <- c(errors, sample_table_result$errors)

    if (!(selected_type %in% c("intact_mass", "proteomics", "metabolomics"))) {
      errors <- c(errors, "Choose a measurement type.")
    }

    if (selected_type == "intact_mass") {
      intact_required <- c(
        intact_project_type = "Project Type",
        intact_sample_type = "Sample type",
        sample_buffer = "Buffer / Solvent"
      )
      for (id in names(intact_required)) {
        if (!non_empty(input[[id]])) errors <- c(errors, paste(intact_required[[id]], "is required."))
      }
      errors <- c(errors, validate_uploads(input$intact_fasta, c("fasta", "fa", "faa", "fna"), as.numeric(Sys.getenv("MS_MAX_FASTA_MB", "25")), fasta = TRUE))
    }

    if (selected_type == "proteomics") {
      proteomics_required <- c(
        proteomics_project_type = "Proteomics project type",
        proteomics_sample_type = "Proteomics sample type",
        proteomics_acquisition_mode = "Acquisition mode"
      )
      for (id in names(proteomics_required)) {
        selected_values <- trimws(as.character(input[[id]] %||% character()))
        if (length(selected_values) == 0 || !any(nzchar(selected_values))) errors <- c(errors, paste(proteomics_required[[id]], "is required."))
      }
      if (is.null(input$proteomics_species) || length(input$proteomics_species) == 0) {
        errors <- c(errors, "Species is required.")
      }
      if (identical(input$proteomics_digestion_enzyme, "Other") &&
          !non_empty(input$proteomics_digestion_enzyme_other)) {
        errors <- c(errors, "Other digestion description is required when Digestion enzyme is Other.")
      }
      errors <- c(errors, validate_uploads(input$proteomics_fasta, c("fasta", "fa", "faa", "fna"), as.numeric(Sys.getenv("MS_MAX_FASTA_MB", "25")), fasta = TRUE))
      errors <- c(errors, validate_uploads(
        input$proteomics_additional_sample_files,
        c("jpg", "png", "pdf", "docx"),
        as.numeric(Sys.getenv("MS_MAX_IMAGE_MB", "30"))
      ))
    }

    if (selected_type == "metabolomics") {
      metabolomics_required <- c(
        metabolomics_analysis_type = "Analysis type",
        metabolomics_approach = "Acquisition Approach"
      )
      for (id in names(metabolomics_required)) {
        if (!non_empty(input[[id]])) errors <- c(errors, paste(metabolomics_required[[id]], "is required."))
      }
      selected_sample_types <- trimws(as.character(input$metabolomics_sample_type %||% character()))
      selected_sample_types <- selected_sample_types[nzchar(selected_sample_types)]
      if (length(selected_sample_types) == 0) {
        errors <- c(errors, "Sample Type is required.")
      } else {
        suffix_for <- function(x) gsub("[^A-Za-z0-9]", "_", x)
        for (sample_type in selected_sample_types) {
          suffix <- suffix_for(sample_type)
          if (identical(sample_type, "Cell Pellet") && !non_empty(input[[paste0("metabolomics_cell_number_", suffix)]])) errors <- c(errors, "Cell number is required for Cell Pellet.")
          if (identical(sample_type, "Tissue") && !non_empty(input[[paste0("metabolomics_tissue_weight_", suffix)]])) errors <- c(errors, "Sample amount is required for Tissue.")
          volume_id <- if (identical(sample_type, "Supernatant")) paste0("metabolomics_supernatant_volume_", suffix) else paste0("metabolomics_volume_", suffix)
          if (!sample_type %in% c("Cell Pellet", "Tissue") && !non_empty(input[[volume_id]])) errors <- c(errors, paste("Volume submitted is required for", sample_type, "."))
        }
      }
      if (trim_scalar(input$metabolomics_approach) %in% c("Targeted", "both")) {
        errors <- c(errors, validate_uploads(input$metabolomics_library, c("xlsx", "csv", "txt", "tsv"), as.numeric(Sys.getenv("MS_MAX_TEXT_MB", "20")), text_only = TRUE))
      }
      errors <- c(errors, validate_uploads(
        input$metabolomics_additional_sample_files,
        c("jpg", "png", "pdf", "docx"),
        as.numeric(Sys.getenv("MS_MAX_IMAGE_MB", "30"))
      ))
    }

    errors[nzchar(errors)]
  }

  observeEvent(input$create_project_btn, {
    req(input$project_type)
    errors <- validate_project_form()
    if (length(errors) > 0) {
      showNotification(paste(errors, collapse = "\n"), type = "error", duration = 12)
      return()
    }

    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    dbExecute(con, "PRAGMA foreign_keys = ON")

    submitter_name <- paste(trim_scalar(input$submitter_first_name), trim_scalar(input$submitter_last_name))
    sample_table_result <- read_sample_table_upload(
      input$sample_table_upload,
      input$project_type,
      required = TRUE,
      selected_project_types = if (identical(input$project_type, "proteomics")) input$proteomics_project_type else NULL,
      selected_sample_types = if (identical(input$project_type, "proteomics")) input$proteomics_sample_type else if (identical(input$project_type, "metabolomics")) input$metabolomics_sample_type else NULL
    )
    if (length(sample_table_result$errors) > 0) {
      showNotification(paste(sample_table_result$errors, collapse = "\n"), type = "error", duration = 12)
      return()
    }
    samples <- sample_rows_from_table(sample_table_result$table)
    selected_budget_id <- as.integer(input$budget_id)
    selected_budget_group <- budget_holder_group_for_id(con, selected_budget_id)
    if (!nzchar(selected_budget_group) || !identical(selected_budget_group, trim_scalar(input$budget_pi))) {
      showNotification("The selected PI / Group and cost center do not match. Please select them again.", type = "error", duration = 12)
      return()
    }

    project_values <- list(
      project_name = "",
      project_type = input$project_type,
      user_id = user$user_id,
      responsible_user = trim_scalar(input$responsible_user),
      submitter_name = trimws(submitter_name),
      submitter_email = trim_scalar(input$submitter_email),
      submitter_phone = user$phone %||% "",
      submitter_group = selected_budget_group,
      budget_id = selected_budget_id,
      submission_date = trim_scalar(input$submission_date, as.character(Sys.Date())),
      submission_time = "",
      num_samples = as.integer(nrow(sample_table_result$table)),
      technical_replicates = if (identical(input$project_type, "intact_mass")) 0L else sample_table_result$replicate_count,
      sample_buffer = trim_scalar(input$sample_buffer),
      concentration_determination = trim_scalar(input$concentration_determination),
      concentration_method = trim_scalar(input$concentration_method),
      sample_volume = trim_scalar(input$sample_volume),
      sample_volume_unit = trim_scalar(input$sample_volume_unit),
      sample_amount = trim_scalar(input$sample_amount),
      sample_notes = trim_scalar(input$sample_notes),
      special_requirements = trim_scalar(input$special_requirements),
      status = "Submitted",
      invoice_institute_address = MS_INSTITUTE_ADDRESS
    )

    if (input$project_type == "intact_mass") {
      is_solution_sample <- trim_scalar(input$intact_sample_type) %in% c(
        "In-solution, Flow injection",
        "In-solution LC-MS"
      )
      project_values$sample_amount <- ""
      project_values$sample_volume <- ""
      project_values$sample_volume_unit <- ""
      project_values <- c(project_values, list(
        intact_project_type = trim_scalar(input$intact_project_type),
        intact_sample_type = trim_scalar(input$intact_sample_type),
        intact_sample_type_other = trim_scalar(input$intact_sample_type_other),
        intact_stoichiometry = trim_scalar(input$intact_stoichiometry),
        intact_sequence_name_structure = "",
        intact_expected_mass_da = "",
        intact_tags_modifications = trim_scalar(input$intact_tags_modifications)
      ))
    }

    if (input$project_type == "proteomics") {
      full_preparation_sample_types <- c(
        "In Solution",
        "Gel Band /Gel Lane",
        "On-beads",
        "Supernatant",
        "Enrichment (PTM)"
      )
      ready_to_load_sample_types <- c(
        "ready-to-load (digested)",
        "ready-to-load (digested+desalted)"
      )
      selected_proteomics_sample_types <- trimws(as.character(input$proteomics_sample_type %||% character()))
      selected_proteomics_sample_types <- selected_proteomics_sample_types[nzchar(selected_proteomics_sample_types)]
      if (any(selected_proteomics_sample_types %in% full_preparation_sample_types) ||
          any(grepl("solution|gel band|on-beads|supernatant|enrichment", selected_proteomics_sample_types, ignore.case = TRUE))) {
        project_values$sample_amount <- ""
      } else if (all(selected_proteomics_sample_types %in% ready_to_load_sample_types)) {
        project_values$sample_buffer <- ""
        project_values$concentration_method <- ""
        project_values$sample_volume <- ""
        project_values$sample_volume_unit <- ""
        project_values$sample_amount <- ""
      } else {
        project_values$sample_buffer <- ""
        project_values$concentration_determination <- ""
        project_values$concentration_method <- ""
        project_values$sample_volume <- ""
        project_values$sample_volume_unit <- ""
      }
      project_values <- c(project_values, list(
        proteomics_project_type = join_values(input$proteomics_project_type),
        proteomics_project_type_other = trim_scalar(input$proteomics_project_type_other),
        proteomics_sample_type = join_values(input$proteomics_sample_type),
        proteomics_sample_type_other = trim_scalar(input$proteomics_sample_type_other),
        gel_image_confirmation = 0L,
        proteomics_acquisition_mode = trim_scalar(input$proteomics_acquisition_mode),
        proteomics_quantification_strategy = trim_scalar(input$proteomics_quantification_strategy),
        proteomics_silac_amino_acids = join_values(input$proteomics_silac_amino_acids),
        proteomics_species = join_values(input$proteomics_species),
        proteomics_expression_host = "",
        proteomics_digestion_enzyme = trim_scalar(input$proteomics_digestion_enzyme),
        proteomics_digestion_enzyme_other = if (identical(input$proteomics_digestion_enzyme, "Other")) trim_scalar(input$proteomics_digestion_enzyme_other) else "",
        proteomics_ptms = join_values(input$proteomics_ptms),
        proteomics_crosslinker = trim_scalar(input$proteomics_crosslinker)
      ))
    }

    if (input$project_type == "metabolomics") {
      selected_metabolomics_types <- trimws(as.character(input$metabolomics_sample_type %||% character()))
      selected_metabolomics_types <- selected_metabolomics_types[nzchar(selected_metabolomics_types)]
      suffix_for <- function(x) gsub("[^A-Za-z0-9]", "_", x)
      values_for <- function(prefix, types) {
        vals <- vapply(types, function(x) trim_scalar(input[[paste0(prefix, "_", suffix_for(x))]]), character(1))
        paste(vals[nzchar(vals)], collapse = "; ")
      }
      units_for <- function(prefix, types) {
        vals <- vapply(types, function(x) trim_scalar(input[[paste0(prefix, "_", suffix_for(x))]]), character(1))
        paste(vals[nzchar(vals)], collapse = "; ")
      }
      is_dry_metabolomics_sample <- any(selected_metabolomics_types %in% c("Cell Pellet", "Tissue"))
      project_values$concentration_determination <- ""
      project_values$concentration_method <- ""
      project_values$sample_buffer <- ""
      project_values$sample_volume <- ""
      project_values$sample_volume_unit <- ""
      project_values$sample_amount <- if ("Tissue" %in% selected_metabolomics_types) values_for("metabolomics_tissue_weight", selected_metabolomics_types) else if ("Cell Pellet" %in% selected_metabolomics_types) values_for("metabolomics_cell_number", selected_metabolomics_types) else ""
      project_values <- c(project_values, list(
        metabolomics_analysis_type = trim_scalar(input$metabolomics_analysis_type),
        metabolomics_approach = trim_scalar(input$metabolomics_approach),
        metabolomics_approach_other = trim_scalar(input$metabolomics_approach_other),
        metabolomics_acquisition_mode = "",
        metabolomics_sample_type = paste(selected_metabolomics_types, collapse = "; "),
        metabolomics_cell_number = values_for("metabolomics_cell_number", selected_metabolomics_types),
        metabolomics_cell_number_unit = units_for("metabolomics_cell_number_unit", selected_metabolomics_types),
        metabolomics_supernatant_volume = paste(c(values_for("metabolomics_supernatant_volume", selected_metabolomics_types), values_for("metabolomics_volume", selected_metabolomics_types))[nzchar(c(values_for("metabolomics_supernatant_volume", selected_metabolomics_types), values_for("metabolomics_volume", selected_metabolomics_types)))], collapse = "; "),
        metabolomics_supernatant_volume_unit = paste(c(units_for("metabolomics_supernatant_volume_unit", selected_metabolomics_types), units_for("metabolomics_volume_unit", selected_metabolomics_types))[nzchar(c(units_for("metabolomics_supernatant_volume_unit", selected_metabolomics_types), units_for("metabolomics_volume_unit", selected_metabolomics_types)))], collapse = "; "),
        metabolomics_tissue_weight = values_for("metabolomics_tissue_weight", selected_metabolomics_types),
        metabolomics_tissue_weight_unit = units_for("metabolomics_tissue_weight_unit", selected_metabolomics_types),
        metabolomics_species = join_values(input$metabolomics_species),
        metabolomics_targeted_analyte_text = trim_scalar(input$metabolomics_targeted_analyte_text),
        metabolomics_notes = trim_scalar(input$metabolomics_notes)
      ))
    }

    initial_costs <- calculate_project_cost(
      con,
      project_values,
      additional_cost = 0,
      technical_replicates = project_values$technical_replicates,
      use_snapshot = FALSE,
      samples = samples
    )
    project_values$project_type_unit_cost <- initial_costs$project_unit_cost
    project_values$sample_type_unit_cost <- initial_costs$sample_unit_cost
    project_values$base_cost <- initial_costs$base_cost
    project_values$additional_cost <- 0
    project_values$additional_cost_comment <- ""
    project_values$total_cost <- initial_costs$total_cost
    samples$project_type <- initial_costs$sample_costs$project_type
    samples$sample_type <- initial_costs$sample_costs$sample_type
    samples$project_type_unit_cost <- initial_costs$sample_costs$project_type_unit_cost
    samples$sample_type_unit_cost <- initial_costs$sample_costs$sample_type_unit_cost

    tryCatch({
      dbBegin(con)
      project_code <- next_project_code(con, project_values$project_type)
      project_values$project_code <- project_code
      if (!nzchar(project_values$project_name)) {
        project_values$project_name <- project_code
      }
      project_values$last_status_update_at <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
      project_id <- insert_record(con, "projects", project_values)
      insert_record(con, "project_status_history", list(
        project_id = project_id,
        status = project_values$status,
        changed_at = project_values$last_status_update_at,
        changed_by = user$username
      ))
      storage <- prepare_project_folder(project_code, user$username)

      update_record(con, "projects", list(
        upload_root = storage$root,
        project_folder = storage$folder,
        upload_storage_status = storage$status,
        public_root = storage$public_root,
        public_project_folder = storage$public_folder,
        public_storage_status = storage$public_status
      ), "id = ?", list(project_id))

      for (i in seq_len(nrow(samples))) {
        insert_record(con, "project_samples", list(
          project_id = project_id,
          row_index = samples$row_index[i],
          tube_id = samples$tube_id[i],
          condition = samples$condition[i],
          replicate = samples$replicate[i],
          is_control = samples$is_control[i],
          project_type = samples$project_type[i],
          sample_type = samples$sample_type[i],
          project_type_unit_cost = samples$project_type_unit_cost[i],
          sample_type_unit_cost = samples$sample_type_unit_cost[i],
          description = samples$description[i]
        ))
      }

      stored_paths <- list()
      stored_paths$sample_table <- store_sample_table_upload(con, project_id, input$sample_table_upload, sample_table_result$table, input$project_type, storage$folder, user$username)
      if (input$project_type == "intact_mass") {
        stored_paths$intact_fasta_path <- store_upload_set(con, project_id, input$intact_fasta, "intact_fasta", storage$folder, user$username, compress = TRUE)
      }
      if (input$project_type == "proteomics") {
        stored_paths$proteomics_fasta_path <- store_upload_set(con, project_id, input$proteomics_fasta, "proteomics_fasta", storage$folder, user$username, compress = TRUE)
        stored_paths$proteomics_sample_information <- store_upload_set(
          con,
          project_id,
          input$proteomics_additional_sample_files,
          "proteomics_sample_information",
          storage$folder,
          user$username,
          compress = FALSE
        )
      }
      if (input$project_type == "metabolomics") {
        stored_paths$metabolomics_library_path <- store_upload_set(con, project_id, input$metabolomics_library, "metabolomics_target_list", storage$folder, user$username, compress = TRUE)
        stored_paths$metabolomics_sample_information <- store_upload_set(
          con,
          project_id,
          input$metabolomics_additional_sample_files,
          "metabolomics_sample_information",
          storage$folder,
          user$username,
          compress = FALSE
        )
      }

      update_values <- list()
      for (nm in names(stored_paths)) {
        if (length(stored_paths[[nm]]) > 0 && nm %in% c("intact_fasta_path", "proteomics_fasta_path", "metabolomics_library_path")) {
          update_values[[nm]] <- paste(stored_paths[[nm]], collapse = "; ")
        }
      }
      if (length(update_values) > 0) update_record(con, "projects", update_values, "id = ?", list(project_id))

      dbExecute(con, "UPDATE projects SET updated_at = created_at WHERE id = ?", params = list(project_id))
      dbCommit(con)

      project <- load_project_detail(con, project_id)
      saved_samples <- load_project_samples(con, project_id)
      folder_stem <- basename(project$project_folder[[1]])
      submission_pdf <- file.path(project$project_folder[[1]], paste0(folder_stem, "_Sample_submission.pdf"))
      write_project_report_pdf(project, saved_samples, load_project_files(con, project_id), submission_pdf,
        document_type = "report", include_costs = FALSE, include_samples = TRUE)
      set_project_path_mode(submission_pdf, "0666")
      copy_project_artifact(submission_pdf, project$public_project_folder[[1]])
      sample_path <- unlist(stored_paths$sample_table, use.names = FALSE)
      if (length(sample_path) > 0 && file.exists(sample_path)) {
        renamed_sample_path <- file.path(project$project_folder[[1]], paste0(folder_stem, "_Sample_sheet.xlsx"))
        if (!identical(normalizePath(sample_path, mustWork = FALSE), normalizePath(renamed_sample_path, mustWork = FALSE))) {
          renamed <- file.rename(sample_path, renamed_sample_path)
          if (length(renamed) != 1 || is.na(renamed) || !renamed) {
            stop("Could not rename the stored Excel sample sheet: ", sample_path)
          }
          set_project_path_mode(renamed_sample_path, "0666")
          dbExecute(con, "UPDATE project_files SET stored_name = ?, path = ? WHERE project_id = ? AND file_type = 'sample_table'",
            params = list(basename(renamed_sample_path), normalizePath(renamed_sample_path, mustWork = FALSE), project_id))
        }
        copy_project_artifact(renamed_sample_path, project$public_project_folder[[1]])
      }
      send_ms_submission_email(con, project, saved_samples, unlist(stored_paths$sample_table, use.names = FALSE))

      if (!identical(storage$status, "pool")) {
        send_mail_safe(
          con,
          project_id,
          MS_POOL_FALLBACK_EMAIL,
          paste(project$project_code, "upload pool fallback used", sep = " - "),
          paste(
            "The configured upload pool was not available.",
            paste("Pool root:", MS_UPLOAD_ROOT),
            paste("Fallback folder:", storage$folder),
            sep = "\n"
          )
        )
      }
      if (!identical(storage$public_status, "pool")) {
        send_mail_safe(
          con,
          project_id,
          MS_POOL_FALLBACK_EMAIL,
          paste(project$project_code, "public pool fallback used", sep = " - "),
          paste(
            "The configured public pool was not available.",
            paste("Pool root:", MS_PUBLIC_ROOT),
            paste("Fallback folder:", storage$public_folder),
            sep = "\n"
          )
        )
      }

      removeModal()
      load_projects()
      showNotification("Project submitted successfully.", type = "message")
    }, error = function(e) {
      if (dbIsValid(con)) try(dbRollback(con), silent = TRUE)
      showNotification(paste("Project submission failed:", conditionMessage(e)), type = "error", duration = 12)
    })
  })

  observeEvent(input$edit_project_btn, {
    row <- selected_project_row()
    if (is.null(row)) {
      showNotification("Please select a project first.", type = "warning")
      return()
    }
    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    project <- load_project_detail(con, row$id[[1]])
    if (nrow(project) == 0) return()
    staff_choices <- load_staff_choices(con, include_blank = FALSE)
    assigned_technicians <- load_project_technicians(con, project$id[[1]])
    column_type_choices <- choice_values_with_current(con, "column_type", project$column_type)
    ms_machine_choices <- choice_values_with_current(con, "ms_machine", project$ms_machine)
    actual_data_acquisition <- first_non_empty(
      project$data_acquisition,
      if (identical(scalar_text(project$project_type), "metabolomics")) project$metabolomics_acquisition_mode else ""
    )
    metabolomics_acquisition_choices <- choice_values_with_current(
      con,
      "proteomics_acquisition_mode",
      actual_data_acquisition,
      c(
        "DDA (Data-Dependent)",
        "DIA (Data-Independent)",
        "Targeted",
        "No preference",
        "Discuss with facility"
      )
    )
    proteomics_acquisition_choices <- choice_values_with_current(con, "proteomics_acquisition_mode", actual_data_acquisition)
    existing_additional_cost <- suppressWarnings(as.numeric(project$additional_cost[[1]] %||% 0))
    additional_cost_input <- if (!is.na(existing_additional_cost) && existing_additional_cost > 0) {
      format_euro(existing_additional_cost)
    } else {
      ""
    }
    editing_project_id(project$id[[1]])

    showModal(modalDialog(
      title = paste("Edit", project$project_code, "-", project$project_name),
      size = "l",
      easyClose = FALSE,
      footer = tagList(
        modalButton("Close"),
        actionButton("update_project_btn", "Save Changes", class = "btn btn-primary")
      ),
      tabsetPanel(
        tabPanel(
          "Project",
          warning_banner(compact = TRUE),
          div(
            class = "project-edit-summary-layout",
            div(
              class = "project-edit-summary-left",
              textInput("edit_project_name", "Sample/project name", value = project$project_name),
              textInput("edit_responsible_user", "Responsible user", value = project$responsible_user),
              textInput("edit_submitter_email", "Submitter email", value = project$submitter_email),
              if (can_edit_all_projects()) selectizeInput(
                "edit_technician_user_ids",
                "Assigned technicians",
                choices = staff_choices,
                selected = as.character(assigned_technicians$user_id),
                multiple = TRUE,
                options = list(placeholder = "Select one or more technicians")
              )
            ),
            div(
              class = "project-edit-summary-right",
              if (!identical(scalar_text(project$project_type), "intact_mass")) div(
                class = "project-edit-sample-counts",
                readonly_numeric_input("edit_num_samples", "Biological Samples", value = project$num_samples, min = 0, step = 1),
                readonly_numeric_input("edit_technical_replicates", "Replicates (from sample sheet)", value = project$technical_replicates %||% 0, min = 0, step = 1)
              ),
              uiOutput("edit_status_history")
            )
          ),
          if (can_edit_all_projects()) textAreaInput(
            "edit_data_release_note",
            "Additional text for the data release email",
            value = scalar_text(project$data_release_note),
            rows = 4,
            placeholder = "Optional information shown below the Windows and Mac project-folder paths."
          ),
          if (nzchar(trim_scalar(project$sample_buffer))) textAreaInput("edit_sample_buffer", "Buffer / Solvent", value = project$sample_buffer, rows = 3),
          fluidRow(
            if (nzchar(trim_scalar(project$sample_concentration))) column(4, textInput("edit_sample_concentration", "Concentration", value = project$sample_concentration)),
            if (nzchar(trim_scalar(project$sample_concentration_unit))) column(2, textInput("edit_sample_concentration_unit", "Unit", value = project$sample_concentration_unit)),
            if (nzchar(trim_scalar(project$sample_volume))) column(3, textInput("edit_sample_volume", "Volume", value = project$sample_volume)),
            if (!identical(scalar_text(project$project_type), "metabolomics") && nzchar(trim_scalar(project$sample_amount))) column(3, textInput("edit_sample_amount", "Sample amount", value = project$sample_amount))
          ),
          fluidRow(
            if (nzchar(trim_scalar(project$sample_notes))) column(6, textAreaInput("edit_sample_notes", "Biological question", value = project$sample_notes, rows = 4)),
            if (nzchar(trim_scalar(project$special_requirements))) column(6, textAreaInput("edit_special_requirements", "Special requirements", value = project$special_requirements, rows = 4))
          ),
          uiOutput("edit_type_specific_details"),
          if (can_edit_all_projects()) fluidRow(
            column(6, selectInput(
              "edit_column_type",
              "Column Type (required from MS-Measurement)",
              choices = c("Not set" = "", column_type_choices),
              selected = scalar_text(project$column_type)
            )),
            column(6, selectInput(
              "edit_ms_machine",
              "MS Machine (required from MS-Measurement)",
              choices = c("Not set" = "", ms_machine_choices),
              selected = scalar_text(project$ms_machine)
            ))
          ),
          if (can_edit_all_projects()) fluidRow(
            column(6, conditionalPanel(
              "input.edit_column_type == 'Other'",
              limited_text_input(
                "edit_column_type_other",
                "Other Column Type",
                project$column_type_other
              )
            )),
            column(6, conditionalPanel(
              "input.edit_ms_machine == 'Other'",
              limited_text_input(
                "edit_ms_machine_other",
                "Other MS Machine",
                project$ms_machine_other
              )
            ))
          ),
          if (can_edit_all_projects() && identical(scalar_text(project$project_type), "proteomics")) {
            selectInput(
              "edit_proteomics_acquisition_mode",
              "Proteomics acquisition mode (required from MS-Measurement)",
              choices = c("Not set" = "", proteomics_acquisition_choices),
              selected = actual_data_acquisition
            )
          },
          if (can_edit_all_projects() && identical(scalar_text(project$project_type), "metabolomics")) {
            selectInput(
              "edit_metabolomics_acquisition_mode",
              "Metabolomics acquisition mode (required from MS-Measurement)",
              choices = c("Not set" = "", metabolomics_acquisition_choices),
              selected = actual_data_acquisition
            )
          },
          if (can_edit_all_projects()) {
            current_status <- scalar_text(project$status, "Submitted")
            status_choices <- project_status_choices(project$project_type, current_status)
            selectInput("edit_status", "Project status", choices = status_choices, selected = current_status)
          },
          if (can_manage_project_costs()) tagList(
            textInput(
              "edit_additional_cost",
              field_label("Additional cost", "Enter a non-negative integer or decimal. € and EUR are accepted."),
              value = additional_cost_input
            ),
            conditionalPanel(
              "input.edit_additional_cost && input.edit_additional_cost.trim() !== ''",
              textAreaInput(
                "edit_additional_cost_comment",
                "Additional cost comment",
                value = scalar_text(project$additional_cost_comment),
                rows = 2,
                placeholder = "Explain what the additional charge covers."
              )
            )
          ),
          uiOutput("edit_cost_breakdown")
        ),
        tabPanel(
          "Samples",
          div(class = "info-note", "Double-click cells to edit sample handoff rows."),
          DTOutput("edit_samples_table")
        ),
        tabPanel(
          "Files",
          DTOutput("edit_files_table"),
          div(
            class = "action-bar",
            downloadButton("download_project_file_btn", "Download Selected File"),
            if (can_edit_all_projects()) actionButton("delete_project_file_btn", "Delete Selected File", class = "btn btn-danger")
          )
        ),
        tabPanel(
          "Report / Invoice",
          textAreaInput("edit_report_notes", "Report notes", value = project$report_notes, rows = 5),
          textAreaInput("edit_invoice_recipient_address", "Invoice recipient address", value = project$invoice_recipient_address, rows = 5),
          textAreaInput("edit_invoice_institute_address", "Institute address", value = project$invoice_institute_address %||% MS_INSTITUTE_ADDRESS, rows = 5)
        )
      )
    ))
  })

  output$edit_type_specific_details <- renderUI({
    project_id <- editing_project_id()
    req(project_id)
    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    project <- load_project_detail(con, project_id)
    if (nrow(project) == 0) return(NULL)
    p <- project[1, , drop = FALSE]
    if (identical(p$project_type, "metabolomics")) {
      values <- c(
        paste("Project type:", scalar_text(p$metabolomics_analysis_type)),
        paste("Acquisition Approach:", scalar_text(p$metabolomics_approach))
      )
      values <- values[grepl(":\\s*\\S", values)]
      details_ui <- metabolomics_read_only_details_ui(p)
      if (length(values) == 0 && is.null(details_ui)) return(NULL)

      return(div(
        class = "edit-type-specific-details",
        h4("Project-specific details"),
        if (length(values) > 0) tags$pre(paste(values, collapse = "\n")),
        details_ui
      ))
    }

    values <- if (identical(p$project_type, "proteomics")) {
      c(paste("Project type:", scalar_text(p$proteomics_project_type)), paste("Sample type:", scalar_text(p$proteomics_sample_type)), paste("Acquisition mode:", scalar_text(p$proteomics_acquisition_mode)))
    } else {
      c(paste("Project type:", scalar_text(p$intact_project_type)), paste("Sample type:", scalar_text(p$intact_sample_type)))
    }
    values <- values[grepl(":\\s*\\S", values)]
    if (length(values) == 0) return(NULL)
    div(class = "edit-type-specific-details", h4("Project-specific details"), tags$pre(paste(values, collapse = "\n")))
  })

  output$edit_cost_breakdown <- renderUI({
    project_id <- editing_project_id()
    req(project_id)
    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    project <- load_project_detail(con, project_id)
    if (nrow(project) == 0) return(NULL)

    technical_count <- project$technical_replicates[[1]] %||% 0L
    if (can_edit_all_projects() && !is.null(input$edit_technical_replicates)) {
      candidate <- suppressWarnings(as.numeric(input$edit_technical_replicates))
      if (!is.na(candidate) && is.finite(candidate) && candidate >= 0 && candidate == floor(candidate)) {
        technical_count <- as.integer(candidate)
      }
    }

    additional_value <- suppressWarnings(as.numeric(project$additional_cost[[1]] %||% 0))
    additional_comment <- scalar_text(project$additional_cost_comment)
    additional_error <- NULL
    if (can_manage_project_costs() && !is.null(input$edit_additional_cost)) {
      parsed <- parse_optional_currency(input$edit_additional_cost, "Additional cost")
      if (isTRUE(parsed$valid)) {
        additional_value <- parsed$value
        additional_comment <- trim_scalar(input$edit_additional_cost_comment)
      } else {
        additional_error <- parsed$error
      }
    }

    breakdown <- calculate_project_cost(
      con,
      project,
      additional_cost = additional_value,
      technical_replicates = technical_count,
      use_snapshot = TRUE,
      samples = load_project_samples(con, project_id)
    )
    tagList(
      if (!is.null(additional_error)) div(class = "alert alert-danger", additional_error),
      project_cost_breakdown_ui(project, breakdown, additional_comment)
    )
  })

  output$edit_status_history <- renderUI({
    project_status_refresh()
    project_id <- editing_project_id()
    req(project_id)
    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    history <- load_project_activity_history(con, project_id)
    if (nrow(history) == 0) return(NULL)

    div(
      class = "activity-history",
      h3("Activity history"),
      p(class = "activity-history-intro", "Status changes and technician assignments in chronological order."),
      tags$table(
        class = "activity-history-table",
        tags$thead(tags$tr(
          tags$th("WHEN"), tags$th("EVENT"), tags$th("DETAILS"), tags$th("BY")
        )),
        tags$tbody(lapply(seq_len(nrow(history)), function(i) {
          is_status <- identical(history$event_type[[i]], "status")
          is_status_change <- is_status && identical(history$event[[i]], "Status changed")
          tags$tr(
            tags$td(class = "activity-when", scalar_text(history$when[[i]])),
            tags$td(if (is_status && !is_status_change) status_badge(history$status[[i]]) else span(class = "activity-event", history$event[[i]])),
            tags$td(if (is_status_change) tagList(
              span(history$previous_status[[i]]),
              span(class = "activity-arrow", "\u2192"),
              status_badge(history$status[[i]])
            ) else scalar_text(history$details[[i]])),
            tags$td(scalar_text(history$by[[i]]))
          )
        }))
      )
    )
  })

  output$edit_samples_table <- renderDT({
    project_id <- editing_project_id()
    req(project_id)
    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    project <- load_project_detail(con, project_id)
    samples <- load_project_samples(con, project_id)
    is_metabolomics <- nrow(project) > 0 && identical(scalar_text(project$project_type), "metabolomics")
    columns <- c("id", "tube_id", "condition", "replicate", "is_control")
    labels <- c("id", "Tube / ID", "Condition", "Replicate", "Control")
    if (is_metabolomics) {
      columns <- c(columns, "sample_type")
      labels <- c(labels, "Sample Type")
    }
    columns <- c(columns, "description")
    labels <- c(labels, "Description / Comments")
    display <- samples[, columns, drop = FALSE]
    names(display) <- labels
    disabled_columns <- c(0, if (is_metabolomics) match("sample_type", columns) - 1L else integer())
    datatable(
      display,
      rownames = FALSE,
      selection = "none",
      editable = list(target = "cell", disable = list(columns = disabled_columns)),
      options = list(pageLength = 25, scrollX = TRUE)
    )
  })

  observeEvent(input$edit_samples_table_cell_edit, {
    info <- input$edit_samples_table_cell_edit
    project_id <- editing_project_id()
    req(project_id, info)
    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    project <- load_project_detail(con, project_id)
    samples <- load_project_samples(con, project_id)
    if (nrow(samples) < info$row) return()
    sample_id <- samples$id[info$row]
    columns <- c("id", "tube_id", "condition", "replicate", "is_control")
    if (nrow(project) > 0 && identical(scalar_text(project$project_type), "metabolomics")) {
      columns <- c(columns, "sample_type")
    }
    columns <- c(columns, "description")
    column_name <- columns[info$col + 1]
    if (column_name == "id") return()
    value <- info$value
    if (column_name == "is_control") value <- as.integer(tolower(value) %in% c("1", "true", "yes", "y"))
    if (column_name == "sample_type") {
      if (nrow(project) > 0 && identical(scalar_text(project$project_type), "metabolomics")) {
        selected_types <- split_joined_values(project$metabolomics_sample_type)
        value <- normalize_metabolomics_sample_type(value, selected_types)
        if (!nzchar(value) || !(value %in% selected_types)) {
          showNotification(
            paste0("Sample Type must be one of: ", paste(selected_types, collapse = ", "), "."),
            type = "error",
            duration = 10
          )
          return()
        }
      }
    }
    dbExecute(con, paste0("UPDATE project_samples SET ", column_name, " = ? WHERE id = ?"), params = list(value, sample_id))
    touch_project(con, project_id)
  })

  output$edit_files_table <- renderDT({
    project_id <- editing_project_id()
    req(project_id)
    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    files <- load_project_files(con, project_id)
    if (nrow(files) == 0) return(datatable(data.frame(Message = "No uploaded files."), rownames = FALSE, options = list(dom = "t")))
    datatable(files[, c("id", "file_type", "original_name", "size_bytes", "uploaded_by", "created_at"), drop = FALSE], rownames = FALSE, selection = "single", options = list(pageLength = 10))
  })

  output$download_project_file_btn <- downloadHandler(
    filename = function() {
      project_id <- editing_project_id()
      if (is.null(project_id)) return("project-file")
      con <- ms_db_connect()
      on.exit(dbDisconnect(con), add = TRUE)
      files <- load_project_files(con, project_id)
      selected <- input$edit_files_table_rows_selected
      if (is.null(selected) || length(selected) == 0 || nrow(files) < selected[1]) return("project-file")
      files$original_name[selected[1]]
    },
    content = function(file) {
      project_id <- editing_project_id()
      req(project_id)
      con <- ms_db_connect()
      on.exit(dbDisconnect(con), add = TRUE)
      files <- load_project_files(con, project_id)
      selected <- input$edit_files_table_rows_selected
      req(selected, nrow(files) >= selected[1])
      file.copy(files$path[selected[1]], file, overwrite = TRUE)
    }
  )

  observeEvent(input$delete_project_file_btn, {
    if (!can_edit_all_projects()) return()
    project_id <- editing_project_id()
    req(project_id)
    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    files <- load_project_files(con, project_id)
    selected <- input$edit_files_table_rows_selected
    if (is.null(selected) || nrow(files) < selected[1]) {
      showNotification("Select a file first.", type = "warning")
      return()
    }
    file_row <- files[selected[1], ]
    if (file.exists(file_row$path)) unlink(file_row$path)
    dbExecute(con, "DELETE FROM project_files WHERE id = ?", params = list(file_row$id))
    touch_project(con, project_id)
    showNotification("File deleted.", type = "message")
  })

  observeEvent(input$update_project_btn, {
    project_id <- editing_project_id()
    req(project_id)
    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    project_before <- load_project_detail(con, project_id)
    if (nrow(project_before) == 0) return()
    is_intact_project <- identical(scalar_text(project_before$project_type), "intact_mass")
    is_metabolomics_project <- identical(scalar_text(project_before$project_type), "metabolomics")
    if (!is_intact_project) {
      edit_technical_replicates <- suppressWarnings(as.numeric(input$edit_technical_replicates %||% NA_real_))
      if (is.na(edit_technical_replicates) || !is.finite(edit_technical_replicates) ||
          edit_technical_replicates < 0 ||
          edit_technical_replicates != floor(edit_technical_replicates)) {
        showNotification("Technical replicates must be a non-negative integer.", type = "error", duration = 10)
        return()
      }
    }
    parsed_additional <- list(valid = TRUE, empty = TRUE, value = 0)
    additional_cost_comment <- scalar_text(project_before$additional_cost_comment)
    if (can_manage_project_costs()) {
      parsed_additional <- parse_optional_currency(input$edit_additional_cost, "Additional cost")
      if (!parsed_additional$valid) {
        showNotification(parsed_additional$error, type = "error", duration = 10)
        return()
      }
      additional_cost_comment <- if (parsed_additional$value > 0) {
        trim_scalar(input$edit_additional_cost_comment)
      } else {
        ""
      }
    }
    requested_status <- if (can_edit_all_projects()) {
      trim_scalar(input$edit_status, scalar_text(project_before$status, "Submitted"))
    } else {
      scalar_text(project_before$status, "Submitted")
    }
    if (can_edit_all_projects() && submitted_status_requires_acceptance(project_before$status, requested_status)) {
      showNotification("Please first accept the project.", type = "error", duration = 10)
      return()
    }
    missing_facility_fields <- if (can_edit_all_projects()) {
      status_missing_facility_fields(
        requested_status,
        input$edit_column_type,
        input$edit_ms_machine
      )
    } else {
      character()
    }
    if (length(missing_facility_fields) > 0) {
      showNotification(
        paste0(
          paste(missing_facility_fields, collapse = " and "),
          if (length(missing_facility_fields) == 1) " is" else " are",
          " required before the project can move to MS-Measurement or a later status."
        ),
        type = "error",
        duration = 10
      )
      return()
    }
    requested_data_acquisition <- switch(
      scalar_text(project_before$project_type),
      proteomics = trim_scalar(input$edit_proteomics_acquisition_mode),
      metabolomics = trim_scalar(input$edit_metabolomics_acquisition_mode),
      ""
    )
    if (
      can_edit_all_projects() &&
        scalar_text(project_before$project_type) %in% c("proteomics", "metabolomics") &&
        status_requires_data_acquisition(requested_status) &&
        !data_acquisition_is_informative(requested_data_acquisition)
    ) {
      showNotification(
        "Please select the actual data acquisition mode (not 'Discuss with facility') before moving the project to MS-Measurement or a later status.",
        type = "error",
        duration = 10
      )
      return()
    }
    other_fields <- c(
      "Other Column Type" = trim_scalar(input$edit_column_type_other),
      "Other MS Machine" = trim_scalar(input$edit_ms_machine_other)
    )
    selected_other_fields <- c(
      "Other Column Type" = identical(trim_scalar(input$edit_column_type), "Other"),
      "Other MS Machine" = identical(trim_scalar(input$edit_ms_machine), "Other")
    )
    missing_other <- names(other_fields)[selected_other_fields & !nzchar(other_fields)]
    oversized_other <- names(other_fields)[nchar(other_fields, type = "chars") > 500]
    if (length(missing_other) > 0) {
      showNotification(
        paste(paste(missing_other, "is required when Other is selected."), collapse = "\n"),
        type = "error",
        duration = 10
      )
      return()
    }
    if (length(oversized_other) > 0) {
      showNotification(
        paste(paste(oversized_other, "must be 500 characters or shorter."), collapse = "\n"),
        type = "error",
        duration = 10
      )
      return()
    }

    current_technicians <- load_project_technicians(con, project_id)
    selected_technician_ids <- if (can_edit_all_projects()) {
      unique(stats::na.omit(suppressWarnings(as.integer(input$edit_technician_user_ids %||% character()))))
    } else {
      as.integer(current_technicians$user_id)
    }
    added_technician_ids <- setdiff(selected_technician_ids, as.integer(current_technicians$user_id))
    removed_technician_ids <- setdiff(as.integer(current_technicians$user_id), selected_technician_ids)
    technician_assignments_changed <- length(added_technician_ids) > 0 || length(removed_technician_ids) > 0
    all_users <- dbGetQuery(con, "SELECT id, COALESCE(NULLIF(full_name, ''), username) AS display_name FROM users")
    technician_name <- function(user_id) {
      matched <- all_users$display_name[all_users$id == user_id]
      if (length(matched) == 0) paste("User", user_id) else scalar_text(matched[[1]])
    }

    values <- list(
      project_name = trim_scalar(input$edit_project_name),
      responsible_user = trim_scalar(input$edit_responsible_user),
      submitter_email = trim_scalar(input$edit_submitter_email),
      sample_buffer = trim_scalar(input$edit_sample_buffer),
      sample_concentration = trim_scalar(input$edit_sample_concentration),
      sample_concentration_unit = trim_scalar(input$edit_sample_concentration_unit),
      sample_volume = trim_scalar(input$edit_sample_volume),
      sample_amount = if (is_metabolomics_project) trim_scalar(project_before$sample_amount) else trim_scalar(input$edit_sample_amount),
      sample_notes = trim_scalar(input$edit_sample_notes),
      special_requirements = trim_scalar(input$edit_special_requirements),
      column_type = if (can_edit_all_projects()) trim_scalar(input$edit_column_type) else trim_scalar(project_before$column_type),
      column_type_other = if (can_edit_all_projects()) {
        if (identical(trim_scalar(input$edit_column_type), "Other")) other_fields[["Other Column Type"]] else ""
      } else {
        trim_scalar(project_before$column_type_other)
      },
      ms_machine = if (can_edit_all_projects()) trim_scalar(input$edit_ms_machine) else trim_scalar(project_before$ms_machine),
      ms_machine_other = if (can_edit_all_projects()) {
        if (identical(trim_scalar(input$edit_ms_machine), "Other")) other_fields[["Other MS Machine"]] else ""
      } else {
        trim_scalar(project_before$ms_machine_other)
      },
      report_notes = trim_scalar(input$edit_report_notes),
      invoice_recipient_address = trim_scalar(input$edit_invoice_recipient_address),
      invoice_institute_address = trim_scalar(input$edit_invoice_institute_address, MS_INSTITUTE_ADDRESS)
    )
    if (!is_intact_project) {
      values$technical_replicates <- as.integer(edit_technical_replicates)
    }
    if (can_edit_all_projects()) {
      values$data_release_note <- trim_scalar(input$edit_data_release_note)
    }
    if (can_edit_all_projects() && identical(scalar_text(project_before$project_type), "proteomics")) {
      values$data_acquisition <- requested_data_acquisition
    }
    if (can_edit_all_projects() && identical(scalar_text(project_before$project_type), "metabolomics")) {
      values$data_acquisition <- requested_data_acquisition
      values$metabolomics_acquisition_mode <- requested_data_acquisition
    }
    status_changed <- FALSE
    status_changed_at <- NULL
    if (can_edit_all_projects()) {
      new_status <- requested_status
      values$status <- new_status
      should_send_acceptance <- identical(scalar_text(project_before$status), "Submitted") && identical(new_status, "Accepted")
      should_send_data_release <- !status_is_data_released(project_before$status) && status_is_data_released(new_status)
      status_changed <- !identical(new_status, scalar_text(project_before$status))
      if (status_changed) {
        status_changed_at <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
        values$last_status_update_at <- status_changed_at
      }
      # Keep the legacy column synchronized with the first assignment while the
      # many-to-many project_technicians table is the authoritative source.
      values$technician_user_id <- if (length(selected_technician_ids) == 0) NA_integer_ else selected_technician_ids[[1]]
      technical_for_cost <- if (is_intact_project) {
        project_before$technical_replicates[[1]] %||% 0L
      } else {
        as.integer(edit_technical_replicates)
      }
      additional_for_cost <- if (can_manage_project_costs()) {
        parsed_additional$value
      } else {
        suppressWarnings(as.numeric(project_before$additional_cost[[1]] %||% 0))
      }
      if (is.na(additional_for_cost)) additional_for_cost <- 0
      cost_breakdown <- calculate_project_cost(
        con,
        project_before,
        additional_cost = additional_for_cost,
        technical_replicates = technical_for_cost,
        use_snapshot = TRUE,
        samples = load_project_samples(con, project_id)
      )
      if (can_manage_project_costs()) {
        values$additional_cost <- parsed_additional$value
        values$additional_cost_comment <- additional_cost_comment
      }
      values$project_type_unit_cost <- cost_breakdown$project_unit_cost
      values$sample_type_unit_cost <- cost_breakdown$sample_unit_cost
      values$base_cost <- cost_breakdown$base_cost
      values$total_cost <- cost_breakdown$total_cost
    } else {
      should_send_data_release <- FALSE
      should_send_acceptance <- FALSE
    }
    project_changed <- project_values_changed(project_before, values)

    update_succeeded <- tryCatch({
      dbBegin(con)
      if (isTRUE(project_changed)) update_record(con, "projects", values, "id = ?", list(project_id))
      if (status_changed) {
        insert_record(con, "project_status_history", list(
          project_id = project_id,
          status = new_status,
          changed_at = status_changed_at,
          changed_by = user$username
        ))
      }
      if (technician_assignments_changed) {
        assignment_time <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
        for (technician_id in removed_technician_ids) {
          dbExecute(
            con,
            "DELETE FROM project_technicians WHERE project_id = ? AND user_id = ?",
            params = list(project_id, technician_id)
          )
          insert_record(con, "project_activity_history", list(
            project_id = project_id,
            event_type = "technician_removed",
            event_label = "Technician removed",
            details = technician_name(technician_id),
            created_at = assignment_time,
            created_by = user$username
          ))
        }
        for (technician_id in added_technician_ids) {
          dbExecute(
            con,
            "INSERT OR IGNORE INTO project_technicians (project_id, user_id, assigned_at, assigned_by) VALUES (?, ?, ?, ?)",
            params = list(project_id, technician_id, assignment_time, user$username)
          )
          insert_record(con, "project_activity_history", list(
            project_id = project_id,
            event_type = "technician_assigned",
            event_label = "Technician assigned",
            details = technician_name(technician_id),
            created_at = assignment_time,
            created_by = user$username
          ))
        }
      }
      dbCommit(con)
      TRUE
    }, error = function(e) {
      if (dbIsValid(con)) try(dbRollback(con), silent = TRUE)
      showNotification(paste("Project update failed:", conditionMessage(e)), type = "error", duration = 12)
      FALSE
    })
    if (!isTRUE(update_succeeded)) return()

    project_status_refresh(project_status_refresh() + 1)
    load_projects()
    showNotification("Project updated.", type = "message")

    if (isTRUE(should_send_data_release)) {
      project_after <- load_project_detail(con, project_id)
      res <- send_ms_data_released_email(con, project_after)
      if (isTRUE(res$success)) {
        showNotification("Data release email sent to the project user.", type = "message")
      } else {
        release_mail <- build_ms_data_released_email(con, project_after)
        queue_mail_delivery(con, project_id, "results_sent", release_mail$recipients,
          release_mail$subject,
          release_mail$body,
          error_message = res$error %||% "unknown error")
        showNotification(paste("Project updated, but data release email failed:", res$error %||% "unknown error"), type = "warning", duration = 10)
        alert_recipients <- unique(c(MS_POOL_FALLBACK_EMAIL, trim_scalar(MS_BIOINFORMATICS_ALERT_EMAIL)))
        alert_recipients <- alert_recipients[nzchar(alert_recipients)]
        if (length(alert_recipients) > 0) send_mail_safe(con, project_id, alert_recipients,
          paste(project_after$project_code[[1]], "data release email failed", sep = " - "),
          paste("Data release email failed:", res$error %||% "unknown error", "Project folder:", project_after$project_folder[[1]], sep = "\n"))
      }
    }
    if (isTRUE(should_send_acceptance)) {
      project_after <- load_project_detail(con, project_id)
      already_sent <- dbGetQuery(con, "SELECT COUNT(*) AS n FROM email_logs WHERE project_id = ? AND subject = ? AND status = 'sent'", params = list(project_id, paste(project_after$project_code[[1]], "MS project cost estimation", sep = " - ")))$n[[1]] > 0
      if (!already_sent) {
        samples_after <- load_project_samples(con, project_id)
        report_file <- write_public_cost_estimation(
          project_after,
          samples_after,
          load_project_files(con, project_id),
          calculate_project_cost(
            con,
            project_after,
            use_snapshot = TRUE,
            samples = samples_after
          )
        )
        res <- send_ms_cost_estimation_email(con, project_after, report_file)
        if (!isTRUE(res$success)) {
          queue_mail_delivery(con, project_id, "accepted", resolve_project_user_contact(con, project_after)$email,
            paste(project_after$project_code[[1]], "MS project cost estimation", sep = " - "),
            "The Mass Spectrometry Core Facility has reviewed and accepted your project submission.", report_file, html = TRUE,
            error_message = res$error %||% "unknown error")
          showNotification(paste("Accepted-project email failed; queued for retry:", res$error %||% "unknown error"), type = "warning", duration = 10)
        }
      }
    }
  })

  observeEvent(input$send_cost_email_btn, {
    if (!can_manage_project_costs()) {
      showNotification("Only administrators can send cost estimations.", type = "error")
      return()
    }
    project_id <- editing_project_id()
    req(project_id)
    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    project <- load_project_detail(con, project_id)
    if (nrow(project) == 0) return()

    parsed_additional <- parse_optional_currency(input$edit_additional_cost, "Additional cost")
    if (!parsed_additional$valid) {
      showNotification(parsed_additional$error, type = "error", duration = 10)
      return()
    }
    technical_for_cost <- project$technical_replicates[[1]] %||% 0L
    if (!identical(scalar_text(project$project_type), "intact_mass")) {
      technical_candidate <- suppressWarnings(as.numeric(input$edit_technical_replicates %||% NA_real_))
      if (is.na(technical_candidate) || !is.finite(technical_candidate) ||
          technical_candidate < 0 || technical_candidate != floor(technical_candidate)) {
        showNotification("Technical replicates must be a non-negative integer.", type = "error", duration = 10)
        return()
      }
      technical_for_cost <- as.integer(technical_candidate)
    }
    breakdown <- calculate_project_cost(
      con,
      project,
      additional_cost = parsed_additional$value,
      technical_replicates = technical_for_cost,
      use_snapshot = TRUE,
      samples = load_project_samples(con, project_id)
    )
    cost_values <- list(
      technical_replicates = technical_for_cost,
      additional_cost = parsed_additional$value,
      additional_cost_comment = if (parsed_additional$value > 0) trim_scalar(input$edit_additional_cost_comment) else "",
      project_type_unit_cost = breakdown$project_unit_cost,
      sample_type_unit_cost = breakdown$sample_unit_cost,
      base_cost = breakdown$base_cost,
      total_cost = breakdown$total_cost
    )
    if (project_values_changed(project, cost_values)) {
      update_record(con, "projects", cost_values, "id = ?", list(project_id))
    }

    project <- load_project_detail(con, project_id)
    samples <- load_project_samples(con, project_id)
    files <- load_project_files(con, project_id)
    cost_report <- write_public_cost_estimation(
      project,
      samples,
      files,
      breakdown
    )
    res <- send_ms_cost_estimation_email(con, project, cost_report)
    if (isTRUE(res$success)) {
      load_projects()
      showNotification("Cost estimation email sent to the project user.", type = "message")
    } else {
      showNotification(res$error %||% "Cost estimation email failed.", type = "error", duration = 10)
    }
  })

  observeEvent(input$delete_project_btn, {
    if (!can_delete_projects()) return()
    row <- selected_project_row()
    if (is.null(row)) {
      showNotification("Please select a project first.", type = "warning")
      return()
    }
    showModal(modalDialog(
      title = "Delete Project",
      paste("Delete", row$project_code, row$project_name, "?"),
      footer = tagList(modalButton("Cancel"), actionButton("confirm_delete_project_btn", "Delete", class = "btn btn-danger"))
    ))
  })

  observeEvent(input$confirm_delete_project_btn, {
    if (!can_delete_projects()) return()
    row <- selected_project_row()
    req(row)
    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    files <- load_project_files(con, row$id[[1]])
    if (nrow(files) > 0) {
      existing <- files$path[file.exists(files$path)]
      if (length(existing) > 0) unlink(existing)
    }
    dbExecute(con, "DELETE FROM projects WHERE id = ?", params = list(row$id[[1]]))
    removeModal()
    load_projects()
    showNotification("Project deleted.", type = "message")
  })

  output$invoice_download_ui <- renderUI({
    row <- selected_project_row()
    if (is.null(row)) return(actionButton("invoice_no_project_btn", "Invoice"))

    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    project <- load_project_detail(con, row$id[[1]])
    if (nrow(project) == 0) return(actionButton("invoice_no_project_btn", "Invoice"))
    if (!project_has_been_accepted(con, project)) {
      return(actionButton("invoice_requires_acceptance_btn", "Invoice"))
    }
    if (!file.exists(stored_cost_estimation_path(project))) {
      return(actionButton("invoice_missing_cost_estimate_btn", "Invoice"))
    }
    downloadButton("download_invoice_btn", "Invoice")
  })

  observeEvent(input$invoice_no_project_btn, {
    showNotification("Please select a project first.", type = "warning")
  })

  observeEvent(input$invoice_requires_acceptance_btn, {
    showNotification("The project needs to be accepted first.", type = "warning", duration = 8)
  })

  observeEvent(input$invoice_missing_cost_estimate_btn, {
    showNotification("The accepted cost estimation is not available in pool-mscf-public.", type = "error", duration = 10)
  })

  output$download_original_submission_btn <- downloadHandler(
    filename = function() {
      row <- selected_project_row()
      paste0(
        if (is.null(row)) "ms_project" else row$project_code[[1]],
        "_Sample_submission_",
        format(Sys.Date(), "%Y-%m-%d"),
        ".pdf"
      )
    },
    content = function(file) {
      row <- selected_project_row()
      req(row)
      con <- ms_db_connect()
      on.exit(dbDisconnect(con), add = TRUE)
      project <- load_project_detail(con, row$id[[1]])
      if (nzchar(project_modification_date(project))) {
        write_project_report_pdf(
          project,
          load_project_samples(con, row$id[[1]]),
          load_project_files(con, row$id[[1]]),
          file,
          document_type = "report",
          include_costs = FALSE,
          include_samples = TRUE
        )
      } else {
        original <- stored_submission_report_path(project)
        if (!nzchar(original)) stop("Submission report is not available for this project.")
        copied <- file.copy(original, file, overwrite = TRUE)
        if (length(copied) != 1 || is.na(copied) || !copied) stop("Submission report could not be copied.")
      }
    }
  )

  output$download_invoice_btn <- downloadHandler(
    filename = function() {
      row <- selected_project_row()
      if (is.null(row)) return("Cost_estimation.pdf")
      con <- ms_db_connect()
      on.exit(dbDisconnect(con), add = TRUE)
      project <- load_project_detail(con, row$id[[1]])
      basename(stored_cost_estimation_path(project))
    },
    content = function(file) {
      row <- selected_project_row()
      req(row)
      con <- ms_db_connect()
      on.exit(dbDisconnect(con), add = TRUE)
      project <- load_project_detail(con, row$id[[1]])
      if (!project_has_been_accepted(con, project)) stop("The project needs to be accepted first.")
      stored_cost_estimate <- stored_cost_estimation_path(project)
      if (!file.exists(stored_cost_estimate)) stop("The accepted cost estimation is not available in pool-mscf-public.")
      copied <- file.copy(stored_cost_estimate, file, overwrite = TRUE)
      if (length(copied) != 1 || is.na(copied) || !copied) stop("Cost estimation could not be copied.")
    }
  )

  admin_panel_card <- function(title, button_id, button_label) {
    div(
      class = "admin-panel-card",
      h4(title),
      actionButton(button_id, button_label, class = "btn btn-primary")
    )
  }

  admin_users_management_ui <- function() {
    div(
      class = "admin-management-modal",
      h3("Add New User"),
      div(class = "admin-form-row",
        textInput("admin_new_username", "Username", placeholder = "Enter username"),
        textInput("admin_new_email", "Email", placeholder = "Enter email"),
        passwordInput("admin_new_password", "Password", placeholder = "Enter password"),
        selectInput("admin_new_role", "Role", choices = c("User" = "user", "Technician" = "technician", "Admin" = "admin"), selected = "user"),
        actionButton("admin_add_user_btn", "Add User", class = "btn btn-primary")
      ),
      tags$hr(),
      h3("Existing Users"),
      DTOutput("admin_users_table"),
      div(
        class = "admin-management-actions",
        actionButton("admin_edit_user_btn", "Edit Selected", class = "btn btn-warning"),
        actionButton("admin_delete_user_btn", "Delete Selected User", class = "btn btn-danger")
      )
    )
  }

  admin_budget_management_ui <- function() {
    div(
      class = "admin-management-modal",
      h3("Add New Budget Holder"),
      div(class = "admin-form-row",
        textInput("admin_bh_name", "Name", placeholder = "Enter name"),
        textInput("admin_bh_surname", "Surname", placeholder = "Enter surname"),
        textInput("admin_bh_cost_center", "Cost center", placeholder = "Enter cost center"),
        textInput("admin_bh_email", "Email", placeholder = "Enter email"),
        actionButton("admin_add_bh_btn", "Add Budget Holder", class = "btn btn-primary")
      ),
      tags$hr(),
      h3("Existing Budget Holders"),
      DTOutput("admin_budget_table"),
      div(
        class = "admin-management-actions",
        actionButton("admin_edit_bh_btn", "Edit Selected", class = "btn btn-warning"),
        actionButton("admin_delete_bh_btn", "Delete Selected Budget Holder", class = "btn btn-danger")
      )
    )
  }

  admin_organisms_management_ui <- function() {
    div(
      class = "admin-management-modal",
      h3("Add New Reference Organism"),
      div(class = "admin-form-row",
        textInput("admin_new_organism", "Reference organism", placeholder = "Enter organism"),
        actionButton("admin_add_organism_btn", "Add Organism", class = "btn btn-primary")
      ),
      tags$hr(),
      h3("Existing Reference Organisms"),
      DTOutput("admin_organisms_table"),
      div(
        class = "admin-management-actions",
        actionButton("admin_edit_organism_btn", "Edit Selected", class = "btn btn-warning"),
        actionButton("admin_delete_organism_btn", "Delete Selected Organism", class = "btn btn-danger")
      )
    )
  }

  admin_options_management_ui <- function() {
    div(
      class = "admin-management-modal",
      radioButtons(
        "admin_option_project_type",
        "Project type",
        choices = c(
          "Proteomics" = "proteomics",
          "Metabolomics" = "metabolomics",
          "Intact / Native / QC" = "intact_mass",
          "General" = "general"
        ),
        selected = "proteomics",
        inline = TRUE
      ),
      div(
        class = "info-note",
        paste(
          "Dropdown terms can be added, edited, deactivated, or deleted here.",
          "New project and sample type terms receive an initial cost of €0;",
          "renaming a term keeps its existing cost."
        )
      ),
      h3("Add New Dropdown Option"),
      div(class = "admin-form-row",
        uiOutput("admin_option_group_ui"),
        textInput("admin_option_value", "Value", placeholder = "Enter option value"),
        actionButton("admin_add_option_btn", "Add Option", class = "btn btn-primary")
      ),
      tags$hr(),
      h3("Existing Dropdown Options"),
      DTOutput("admin_options_table"),
      div(
        class = "admin-management-actions",
        actionButton("admin_edit_option_btn", "Edit Selected", class = "btn btn-warning"),
        actionButton("admin_delete_option_btn", "Delete Selected Option", class = "btn btn-danger")
      )
    )
  }

  admin_costs_management_ui <- function() {
    div(
      class = "admin-management-modal",
      radioButtons(
        "admin_cost_project_type",
        "Project type",
        choices = c(
          "Proteomics" = "proteomics",
          "Metabolomics" = "metabolomics",
          "Intact / Native / QC" = "intact_mass"
        ),
        selected = "proteomics",
        inline = TRUE
      ),
      div(
        class = "info-note",
        "Costs can be edited here, but rows are created from active Project Type and Sample Type dropdown options. Add a new option under Dropdown Options first; its initial cost will be €0."
      ),
      DTOutput("admin_costs_table"),
      div(
        class = "admin-management-actions",
        actionButton("admin_edit_cost_btn", "Edit Selected Cost", class = "btn btn-warning"),
        span(
          class = "cost-delete-note",
          "Costs can be only deleted by deleting a project or sample type of the corresponding project type."
        )
      )
    )
  }

  admin_email_log_ui <- function() {
    div(
      class = "admin-management-modal",
      h3("Email Log"),
      DTOutput("admin_email_log_table")
    )
  }

  admin_landing_text_management_ui <- function() {
    div(
      class = "admin-management-modal",
      h3("Add New Project Page Text Block"),
      div(class = "admin-form-row admin-form-row-wide",
        textInput("admin_landing_key", "Block key", placeholder = "unique_block_key"),
        textInput("admin_landing_title", "Title", placeholder = "Section title"),
        numericInput("admin_landing_order", "Display order", value = 10, min = 1, step = 1),
        checkboxInput("admin_landing_active", "Active", value = TRUE),
        textAreaInput("admin_landing_body", "Body", rows = 4, placeholder = "Text shown on the Project page"),
        actionButton("admin_add_landing_btn", "Add Text Block", class = "btn btn-primary")
      ),
      tags$hr(),
      h3("Existing Project Page Text Blocks"),
      DTOutput("admin_landing_table"),
      div(
        class = "admin-management-actions",
        actionButton("admin_edit_landing_btn", "Edit Selected", class = "btn btn-warning"),
        actionButton("admin_delete_landing_btn", "Delete Selected Text Block", class = "btn btn-danger")
      )
    )
  }

  output$admin_interface <- renderUI({
    req(can_view_admin_panels())
    div(
      class = "admin-dashboard",
      h2("Administrator Panel"),
      div(
        class = "admin-panel-grid",
        admin_panel_card("User Management", "open_admin_users_btn", "Manage Users"),
        admin_panel_card("Budget Holders", "open_admin_budget_btn", "Manage Budget Holders"),
        admin_panel_card("Reference Organisms", "open_admin_organisms_btn", "Manage Organisms"),
        admin_panel_card("Dropdown Options", "open_admin_options_btn", "Manage Dropdown Options"),
        admin_panel_card("Project Costs", "open_admin_costs_btn", "Manage Costs"),
        admin_panel_card("Landing Text", "open_admin_landing_btn", "Manage Landing Text"),
        admin_panel_card("Email Log", "open_admin_email_log_btn", "View Email Log")
      ),
      div(
        class = "admin-database-panel",
        h4("Database Management"),
        p("Download a complete backup of the database for safekeeping."),
        downloadButton("admin_download_db_btn", "Download Database Backup", class = "btn btn-warning"),
        actionButton("admin_validate_db_btn", "Validate Database", class = "btn btn-info")
      )
    )
  })

  observeEvent(input$open_admin_users_btn, {
    showModal(modalDialog(
      title = "User Management",
      size = "l",
      easyClose = TRUE,
      footer = modalButton("Close"),
      admin_users_management_ui()
    ))
  })

  observeEvent(input$open_admin_budget_btn, {
    showModal(modalDialog(
      title = "Budget Holders Management",
      size = "l",
      easyClose = TRUE,
      footer = modalButton("Close"),
      admin_budget_management_ui()
    ))
  })

  observeEvent(input$open_admin_organisms_btn, {
    showModal(modalDialog(
      title = "Reference Organisms Management",
      size = "l",
      easyClose = TRUE,
      footer = modalButton("Close"),
      admin_organisms_management_ui()
    ))
  })

  observeEvent(input$open_admin_options_btn, {
    showModal(modalDialog(
      title = "Dropdown Options Management",
      size = "l",
      easyClose = TRUE,
      footer = modalButton("Close"),
      admin_options_management_ui()
    ))
  })

  observeEvent(input$open_admin_costs_btn, {
    showModal(modalDialog(
      title = "Project and Sample Type Costs",
      size = "l",
      easyClose = TRUE,
      footer = modalButton("Close"),
      admin_costs_management_ui()
    ))
  })

  observeEvent(input$open_admin_email_log_btn, {
    showModal(modalDialog(
      title = "Email Log",
      size = "l",
      easyClose = TRUE,
      footer = modalButton("Close"),
      admin_email_log_ui()
    ))
  })

  observeEvent(input$open_admin_landing_btn, {
    showModal(modalDialog(
      title = "Landing Text Management",
      size = "l",
      easyClose = TRUE,
      footer = modalButton("Close"),
      admin_landing_text_management_ui()
    ))
  })

  output$admin_download_db_btn <- downloadHandler(
    filename = function() {
      paste0("ms_projects_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".sqlite")
    },
    content = function(file) {
      if (file.exists(file)) unlink(file)
      source_con <- ms_db_connect()
      on.exit(dbDisconnect(source_con), add = TRUE)
      backup_con <- dbConnect(SQLite(), file)
      on.exit(dbDisconnect(backup_con), add = TRUE)
      RSQLite::sqliteCopyDatabase(source_con, backup_con)
      integrity <- dbGetQuery(backup_con, "PRAGMA integrity_check")[[1]][[1]]
      if (!identical(integrity, "ok")) stop("Database backup integrity check failed.")
      dbExecute(source_con, "
        INSERT INTO backup_logs (backup_timestamp, backup_size, backed_up_by)
        VALUES (?, ?, ?)
      ", params = list(
        format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
        file.info(file)$size %||% 0,
        user$username %||% "unknown"
      ))
    }
  )

  observeEvent(input$admin_validate_db_btn, {
    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    integrity <- dbGetQuery(con, "PRAGMA integrity_check")[[1]][1]
    foreign_key_violations <- dbGetQuery(con, "PRAGMA foreign_key_check")
    required_tables <- c(
      "users", "budget_holders", "project_types", "reference_organisms",
      "controlled_options", "option_costs", "landing_text_blocks", "projects", "project_samples", "project_files",
      "project_status_history", "project_technicians", "project_activity_history",
      "email_templates", "email_logs", "project_documents", "backup_logs",
      "mail_delivery_queue"
    )
    missing_tables <- setdiff(required_tables, dbListTables(con))
    if (
      identical(integrity, "ok") &&
        length(missing_tables) == 0 &&
        nrow(foreign_key_violations) == 0
    ) {
      showNotification("Database validation passed.", type = "message")
    } else {
      showNotification(
        paste(c(
          paste("Integrity:", integrity),
          if (length(missing_tables)) paste("Missing tables:", paste(missing_tables, collapse = ", ")),
          if (nrow(foreign_key_violations) > 0) {
            paste("Foreign-key violations:", nrow(foreign_key_violations))
          }
        ), collapse = "\n"),
        type = "error",
        duration = 12
      )
    }
  })

  output$admin_users_table <- renderDT({
    admin_refresh()
    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    datatable(dbGetQuery(con, "SELECT id, username, full_name, email, research_group, role, created_at FROM users WHERE username NOT LIKE '__deleted_user_%' ORDER BY username"), rownames = FALSE, selection = "single")
  })

  output$admin_budget_table <- renderDT({
    admin_refresh()
    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    datatable(dbGetQuery(con, "SELECT id, name, surname, cost_center, email FROM budget_holders ORDER BY surname, name"), rownames = FALSE, selection = "single")
  })

  output$admin_organisms_table <- renderDT({
    admin_refresh()
    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    datatable(dbGetQuery(con, "SELECT id, name, is_active FROM reference_organisms ORDER BY name"), rownames = FALSE, selection = "single")
  })

  output$admin_option_group_ui <- renderUI({
    req(input$admin_option_project_type)
    choices <- dropdown_option_group_choices(input$admin_option_project_type)
    selectInput("admin_option_group", "Option group", choices = choices)
  })

  output$admin_options_table <- renderDT({
    admin_refresh()
    req(input$admin_option_group)
    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    datatable(dbGetQuery(con, "SELECT id, option_group, value, display_order, is_active FROM controlled_options WHERE option_group = ? ORDER BY display_order, value", params = list(input$admin_option_group)), rownames = FALSE, selection = "single")
  })

  output$admin_costs_table <- renderDT({
    admin_refresh()
    req(input$admin_cost_project_type)
    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    costs <- load_admin_option_costs(con, input$admin_cost_project_type)
    display <- costs[, c("group", "value", "cost"), drop = FALSE]
    names(display) <- c("Category", "Option", "Cost (€)")
    table <- datatable(
      display,
      rownames = FALSE,
      selection = "single",
      options = list(pageLength = 25, scrollX = TRUE)
    )
    formatCurrency(table, "Cost (€)", currency = "€", digits = 2)
  })

  output$admin_email_log_table <- renderDT({
    admin_refresh()
    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    logs <- dbGetQuery(con, "
      SELECT el.id,
             COALESCE(p.project_code, CAST(el.project_id AS TEXT), '') AS project_code,
             el.sent_to, el.subject, el.sent_at, el.status, el.error_message
      FROM email_logs el
      LEFT JOIN projects p ON el.project_id = p.id
      ORDER BY el.id DESC
      LIMIT 200
    ")
    names(logs) <- c("id", "Project ID", "Sent to", "Subject", "Sent at", "Status", "Error message")
    datatable(logs, rownames = FALSE, options = list(pageLength = 20, scrollX = TRUE))
  })

  output$admin_landing_table <- renderDT({
    admin_refresh()
    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    datatable(load_landing_text_blocks(con, include_inactive = TRUE), rownames = FALSE, selection = "single", options = list(pageLength = 10, scrollX = TRUE))
  })

  observeEvent(input$admin_add_user_btn, {
    req(input$admin_new_username, input$admin_new_email, input$admin_new_password)
    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    insert_record(con, "users", list(
      username = trim_scalar(input$admin_new_username),
      full_name = trim_scalar(input$admin_new_username),
      password = ms_hash_password(input$admin_new_password),
      email = trim_scalar(input$admin_new_email),
      role = ms_normalize_user_role(input$admin_new_role),
      is_admin = as.integer(role_is_admin(input$admin_new_role))
    ))
    admin_refresh(admin_refresh() + 1)
  })

  observeEvent(input$admin_delete_user_btn, {
    selected <- input$admin_users_table_rows_selected
    req(selected)
    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    users <- dbGetQuery(con, "SELECT id, username FROM users WHERE username NOT LIKE '__deleted_user_%' ORDER BY username")
    if (nrow(users) < selected[1]) return()
    target_id <- users$id[selected[1]]
    target_username <- users$username[selected[1]]
    if (identical(target_username, user$username)) {
      showNotification("You cannot delete the currently logged-in user.", type = "error")
      return()
    }
    references <- dbGetQuery(con, "SELECT (SELECT COUNT(*) FROM projects WHERE user_id = ?) AS submitted_projects, (SELECT COUNT(*) FROM project_technicians WHERE user_id = ?) AS technician_projects", params = list(target_id, target_id))
    admin_delete_user_id(target_id)
    showModal(modalDialog(
      title = paste("Delete user", target_username, "?"),
      if (sum(as.integer(references[1, ])) > 0) {
        tags$div(
          class = "alert alert-warning",
          tags$strong("This user is connected to existing projects."),
          tags$p("Deleting the account will preserve the project records and historical user text, but remove the account link. A later account with the same username will not be automatically connected to these projects."),
          tags$p(paste0(references$submitted_projects[[1]], " submitted project(s); ", references$technician_projects[[1]], " technician assignment(s)."))
        )
      } else {
        tags$p("This user is not currently connected to any project.")
      },
      footer = tagList(modalButton("Cancel"), actionButton("confirm_delete_user_btn", "Delete User", class = "btn btn-danger")),
      easyClose = FALSE
    ))
  })

  observeEvent(input$confirm_delete_user_btn, {
    target_id <- admin_delete_user_id()
    req(target_id)
    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    target_username <- dbGetQuery(con, "SELECT username FROM users WHERE id = ?", params = list(target_id))$username[[1]]
    deletion_result <- tryCatch({
      dbBegin(con)
      # projects.user_id is non-nullable in existing SQLite databases. Move
      # references to a tombstone account while preserving the immutable
      # submitter/responsible-user text stored on each project.
      references <- dbGetQuery(con, "SELECT (SELECT COUNT(*) FROM projects WHERE user_id = ?) AS submitted_projects, (SELECT COUNT(*) FROM project_technicians WHERE user_id = ?) AS technician_projects", params = list(target_id, target_id))
      if (sum(as.integer(references[1, ])) > 0) {
        tombstone_username <- paste0("__deleted_user_", target_id, "_", as.integer(Sys.time()))
        tombstone_id <- insert_record(con, "users", list(
          username = tombstone_username,
          full_name = "",
          password = ms_hash_password("deleted-account"),
          email = "",
          phone = "",
          role = "user",
          is_admin = 0L
        ))
        dbExecute(con, "UPDATE projects SET user_id = ? WHERE user_id = ?", params = list(tombstone_id, target_id))
        dbExecute(con, "UPDATE projects SET technician_user_id = ? WHERE technician_user_id = ?", params = list(tombstone_id, target_id))
        dbExecute(con, "DELETE FROM project_technicians WHERE user_id = ?", params = list(target_id))
      }
      result <- dbExecute(con, "DELETE FROM users WHERE id = ?", params = list(target_id))
      dbCommit(con)
      result
    }, error = function(e) {
      if (dbIsValid(con)) try(dbRollback(con), silent = TRUE)
      e
    })
    if (inherits(deletion_result, "error")) {
      showNotification(paste("User could not be deleted:", conditionMessage(deletion_result)), type = "error", duration = 12)
      return()
    }
    admin_delete_user_id(NULL)
    removeModal()
    admin_refresh(admin_refresh() + 1)
    showNotification(paste("User", target_username, "was deleted."), type = "message")
  })

  observeEvent(input$admin_edit_user_btn, {
    selected <- input$admin_users_table_rows_selected
    req(selected)
    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    users <- dbGetQuery(con, "SELECT id, username, full_name, email, phone, research_group, role, is_admin FROM users WHERE username NOT LIKE '__deleted_user_%' ORDER BY username")
    req(nrow(users) >= selected[1])
    row <- users[selected[1], , drop = FALSE]
    admin_edit_user_id(row$id[[1]])
    showModal(modalDialog(
      title = "Edit User",
      size = "l",
      easyClose = TRUE,
      footer = tagList(
        modalButton("Cancel"),
        actionButton("admin_save_user_btn", "Save User", class = "btn btn-primary")
      ),
      div(class = "admin-form-row",
        textInput("admin_edit_username", "Username", value = row$username[[1]]),
        textInput("admin_edit_full_name", "Full name", value = row$full_name[[1]] %||% ""),
        textInput("admin_edit_email", "Email", value = row$email[[1]] %||% ""),
        textInput("admin_edit_phone", "Phone", value = row$phone[[1]] %||% ""),
        textInput("admin_edit_research_group", "Research group", value = row$research_group[[1]] %||% ""),
        passwordInput("admin_edit_password", "New password", placeholder = "Leave blank to keep current password"),
        selectInput(
          "admin_edit_role",
          "Role",
          choices = c("User" = "user", "Technician" = "technician", "Admin" = "admin"),
          selected = ms_normalize_user_role(row$role[[1]] %||% "", row$is_admin[[1]] %||% 0L)
        )
      )
    ))
  })

  observeEvent(input$admin_save_user_btn, {
    req(admin_edit_user_id(), input$admin_edit_username, input$admin_edit_email)
    new_role <- ms_normalize_user_role(input$admin_edit_role)
    if (identical(as.integer(admin_edit_user_id()), as.integer(user$user_id))) {
      new_role <- "admin"
    }
    values <- list(
      username = trim_scalar(input$admin_edit_username),
      full_name = trim_scalar(input$admin_edit_full_name),
      email = trim_scalar(input$admin_edit_email),
      phone = trim_scalar(input$admin_edit_phone),
      research_group = trim_scalar(input$admin_edit_research_group),
      role = new_role,
      is_admin = as.integer(role_is_admin(new_role))
    )
    if (non_empty(input$admin_edit_password)) {
      values$password <- ms_hash_password(trim_scalar(input$admin_edit_password))
    }
    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    update_record(con, "users", values, "id = ?", list(admin_edit_user_id()))
    removeModal()
    admin_refresh(admin_refresh() + 1)
    showNotification("User updated.", type = "message")
  })

  observeEvent(input$admin_add_bh_btn, {
    req(input$admin_bh_name, input$admin_bh_surname, input$admin_bh_cost_center, input$admin_bh_email)
    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    insert_record(con, "budget_holders", list(
      name = trim_scalar(input$admin_bh_name),
      surname = trim_scalar(input$admin_bh_surname),
      cost_center = trim_scalar(input$admin_bh_cost_center),
      email = trim_scalar(input$admin_bh_email)
    ))
    admin_refresh(admin_refresh() + 1)
  })

  observeEvent(input$admin_delete_bh_btn, {
    selected <- input$admin_budget_table_rows_selected
    req(selected)
    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    rows <- dbGetQuery(con, "SELECT id FROM budget_holders ORDER BY surname, name")
    if (nrow(rows) >= selected[1]) {
      dbExecute(con, "DELETE FROM budget_holders WHERE id = ?", params = list(rows$id[selected[1]]))
      admin_refresh(admin_refresh() + 1)
    }
  })

  observeEvent(input$admin_edit_bh_btn, {
    selected <- input$admin_budget_table_rows_selected
    req(selected)
    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    rows <- dbGetQuery(con, "SELECT id, name, surname, cost_center, email FROM budget_holders ORDER BY surname, name")
    req(nrow(rows) >= selected[1])
    row <- rows[selected[1], , drop = FALSE]
    admin_edit_bh_id(row$id[[1]])
    showModal(modalDialog(
      title = "Edit Budget Holder",
      size = "l",
      easyClose = TRUE,
      footer = tagList(
        modalButton("Cancel"),
        actionButton("admin_save_bh_btn", "Save Budget Holder", class = "btn btn-primary")
      ),
      div(class = "admin-form-row",
        textInput("admin_edit_bh_name", "Name", value = row$name[[1]]),
        textInput("admin_edit_bh_surname", "Surname", value = row$surname[[1]]),
        textInput("admin_edit_bh_cost_center", "Cost center", value = row$cost_center[[1]]),
        textInput("admin_edit_bh_email", "Email", value = row$email[[1]])
      )
    ))
  })

  observeEvent(input$admin_save_bh_btn, {
    req(admin_edit_bh_id(), input$admin_edit_bh_name, input$admin_edit_bh_surname, input$admin_edit_bh_cost_center, input$admin_edit_bh_email)
    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    dbExecute(con, "
      UPDATE budget_holders
      SET name = ?, surname = ?, cost_center = ?, email = ?
      WHERE id = ?
    ", params = list(
      trim_scalar(input$admin_edit_bh_name),
      trim_scalar(input$admin_edit_bh_surname),
      trim_scalar(input$admin_edit_bh_cost_center),
      trim_scalar(input$admin_edit_bh_email),
      admin_edit_bh_id()
    ))
    removeModal()
    admin_refresh(admin_refresh() + 1)
    showNotification("Budget holder updated.", type = "message")
  })

  observeEvent(input$admin_add_organism_btn, {
    req(input$admin_new_organism)
    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    dbExecute(con, "INSERT OR IGNORE INTO reference_organisms (name) VALUES (?)", params = list(trim_scalar(input$admin_new_organism)))
    admin_refresh(admin_refresh() + 1)
  })

  observeEvent(input$admin_delete_organism_btn, {
    selected <- input$admin_organisms_table_rows_selected
    req(selected)
    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    rows <- dbGetQuery(con, "SELECT id FROM reference_organisms ORDER BY name")
    if (nrow(rows) >= selected[1]) {
      dbExecute(con, "DELETE FROM reference_organisms WHERE id = ?", params = list(rows$id[selected[1]]))
      admin_refresh(admin_refresh() + 1)
    }
  })

  observeEvent(input$admin_edit_organism_btn, {
    selected <- input$admin_organisms_table_rows_selected
    req(selected)
    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    rows <- dbGetQuery(con, "SELECT id, name, is_active FROM reference_organisms ORDER BY name")
    req(nrow(rows) >= selected[1])
    row <- rows[selected[1], , drop = FALSE]
    admin_edit_organism_id(row$id[[1]])
    showModal(modalDialog(
      title = "Edit Reference Organism",
      size = "l",
      easyClose = TRUE,
      footer = tagList(
        modalButton("Cancel"),
        actionButton("admin_save_organism_btn", "Save Organism", class = "btn btn-primary")
      ),
      div(class = "admin-form-row",
        textInput("admin_edit_organism_name", "Reference organism", value = row$name[[1]]),
        checkboxInput("admin_edit_organism_active", "Active", value = as.integer(row$is_active[[1]] %||% 1) == 1)
      )
    ))
  })

  observeEvent(input$admin_save_organism_btn, {
    req(admin_edit_organism_id(), input$admin_edit_organism_name)
    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    dbExecute(con, "
      UPDATE reference_organisms
      SET name = ?, is_active = ?
      WHERE id = ?
    ", params = list(
      trim_scalar(input$admin_edit_organism_name),
      as.integer(isTRUE(input$admin_edit_organism_active)),
      admin_edit_organism_id()
    ))
    removeModal()
    admin_refresh(admin_refresh() + 1)
    showNotification("Reference organism updated.", type = "message")
  })

  observeEvent(input$admin_add_option_btn, {
    req(input$admin_option_group, input$admin_option_value)
    option_group <- trim_scalar(input$admin_option_group)
    option_value <- trim_scalar(input$admin_option_value)
    if (!nzchar(option_value)) {
      showNotification("Please enter a dropdown value.", type = "warning")
      return()
    }
    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    duplicate_count <- dbGetQuery(con, "
      SELECT COUNT(*) AS n
      FROM controlled_options
      WHERE option_group = ? AND lower(trim(value)) = lower(trim(?))
    ", params = list(option_group, option_value))$n[[1]]
    if (duplicate_count > 0) {
      showNotification("That dropdown option already exists.", type = "warning")
      return()
    }
    next_order <- dbGetQuery(con, "SELECT COALESCE(MAX(display_order), 0) + 1 AS n FROM controlled_options WHERE option_group = ?", params = list(option_group))$n[1]
    inserted <- dbExecute(con, "INSERT OR IGNORE INTO controlled_options (option_group, value, display_order) VALUES (?, ?, ?)", params = list(option_group, option_value, next_order))
    if (inserted == 0) {
      showNotification("That dropdown option already exists.", type = "warning")
      return()
    }
    admin_refresh(admin_refresh() + 1)
    showNotification("Dropdown option added.", type = "message")
  })

  observeEvent(input$admin_delete_option_btn, {
    selected <- input$admin_options_table_rows_selected
    req(selected, input$admin_option_group)
    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    rows <- dbGetQuery(con, "SELECT id FROM controlled_options WHERE option_group = ? ORDER BY display_order, value", params = list(input$admin_option_group))
    if (nrow(rows) >= selected[1]) {
      dbExecute(con, "DELETE FROM controlled_options WHERE id = ?", params = list(rows$id[selected[1]]))
      admin_refresh(admin_refresh() + 1)
      showNotification("Dropdown option and its linked cost were deleted.", type = "message")
    }
  })

  observeEvent(input$admin_edit_option_btn, {
    selected <- input$admin_options_table_rows_selected
    req(selected, input$admin_option_group)
    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    rows <- dbGetQuery(con, "SELECT id, option_group, value, display_order, is_active FROM controlled_options WHERE option_group = ? ORDER BY display_order, value", params = list(input$admin_option_group))
    req(nrow(rows) >= selected[1])
    row <- rows[selected[1], , drop = FALSE]
    admin_edit_option_id(row$id[[1]])
    showModal(modalDialog(
      title = "Edit Dropdown Option",
      size = "l",
      easyClose = TRUE,
      footer = tagList(
        modalButton("Cancel"),
        actionButton("admin_save_option_btn", "Save Option", class = "btn btn-primary")
      ),
      div(class = "admin-form-row",
        selectInput(
          "admin_edit_option_group",
          "Option group",
          choices = dropdown_option_group_choices(input$admin_option_project_type, row$option_group[[1]]),
          selected = row$option_group[[1]]
        ),
        textInput("admin_edit_option_value", "Value", value = row$value[[1]]),
        numericInput("admin_edit_option_order", "Display order", value = as.integer(row$display_order[[1]] %||% 1), min = 1, step = 1),
        checkboxInput("admin_edit_option_active", "Active", value = as.integer(row$is_active[[1]] %||% 1) == 1)
      )
    ))
  })

  observeEvent(input$admin_save_option_btn, {
    req(admin_edit_option_id(), input$admin_edit_option_group, input$admin_edit_option_value)
    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    current_group <- dbGetQuery(
      con,
      "SELECT option_group FROM controlled_options WHERE id = ?",
      params = list(admin_edit_option_id())
    )
    requested_group <- trim_scalar(input$admin_edit_option_group)
    requested_value <- trim_scalar(input$admin_edit_option_value)
    if (nrow(current_group) == 0 || !nzchar(requested_value)) {
      showNotification("Please enter a valid dropdown value.", type = "warning")
      return()
    }
    duplicate_count <- dbGetQuery(con, "
      SELECT COUNT(*) AS n
      FROM controlled_options
      WHERE option_group = ?
        AND lower(trim(value)) = lower(trim(?))
        AND id <> ?
    ", params = list(
      requested_group,
      requested_value,
      admin_edit_option_id()
    ))$n[[1]]
    if (duplicate_count > 0) {
      showNotification(
        "That dropdown option already exists in the selected group.",
        type = "warning"
      )
      return()
    }
    update_succeeded <- tryCatch({
      dbWithTransaction(con, {
        dbExecute(con, "
          UPDATE controlled_options
          SET option_group = ?, value = ?, display_order = ?, is_active = ?
          WHERE id = ?
        ", params = list(
          requested_group,
          requested_value,
          as.integer(input$admin_edit_option_order %||% 1),
          as.integer(isTRUE(input$admin_edit_option_active)),
          admin_edit_option_id()
        ))

        if (requested_group %in% ms_priced_option_groups) {
          dbExecute(con, "
            INSERT OR IGNORE INTO option_costs (controlled_option_id, cost)
            VALUES (?, 0)
          ", params = list(admin_edit_option_id()))
        } else if (current_group$option_group[[1]] %in% ms_priced_option_groups) {
          dbExecute(con, "
            DELETE FROM option_costs WHERE controlled_option_id = ?
          ", params = list(admin_edit_option_id()))
        }
      })
      TRUE
    }, error = function(e) {
      showNotification(
        paste("The dropdown option could not be updated:", conditionMessage(e)),
        type = "error"
      )
      FALSE
    })
    if (!update_succeeded) {
      return()
    }
    removeModal()
    admin_refresh(admin_refresh() + 1)
    showNotification("Dropdown option updated.", type = "message")
  })

  observeEvent(input$admin_edit_cost_btn, {
    selected <- input$admin_costs_table_rows_selected
    req(selected, input$admin_cost_project_type)
    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    costs <- load_admin_option_costs(con, input$admin_cost_project_type)
    req(nrow(costs) >= selected[1])
    row <- costs[selected[1], , drop = FALSE]
    admin_edit_cost_option_id(row$controlled_option_id[[1]])
    showModal(modalDialog(
      title = paste("Edit Cost —", row$value[[1]]),
      easyClose = TRUE,
      footer = tagList(
        modalButton("Cancel"),
        actionButton("admin_save_cost_btn", "Save Cost", class = "btn btn-primary")
      ),
      p(row$group[[1]]),
      numericInput(
        "admin_edit_cost_value",
        "Cost (€)",
        value = as.numeric(row$cost[[1]]),
        min = 0,
        step = 0.01
      )
    ))
  })

  observeEvent(input$admin_save_cost_btn, {
    req(admin_edit_cost_option_id())
    cost <- suppressWarnings(as.numeric(input$admin_edit_cost_value))
    if (is.na(cost) || !is.finite(cost) || cost < 0) {
      showNotification("Cost must be a non-negative integer or decimal.", type = "error", duration = 10)
      return()
    }
    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    dbExecute(con, "
      UPDATE option_costs
      SET cost = ?, is_custom = 1, updated_at = CURRENT_TIMESTAMP
      WHERE controlled_option_id = ?
    ", params = list(cost, admin_edit_cost_option_id()))
    removeModal()
    admin_refresh(admin_refresh() + 1)
    showNotification("Cost updated.", type = "message")
  })

  observeEvent(input$admin_add_landing_btn, {
    req(input$admin_landing_key, input$admin_landing_title, input$admin_landing_body)
    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    dbExecute(con, "
      INSERT OR IGNORE INTO landing_text_blocks (block_key, title, body, display_order, is_active)
      VALUES (?, ?, ?, ?, ?)
    ", params = list(
      trim_scalar(input$admin_landing_key),
      trim_scalar(input$admin_landing_title),
      trim_scalar(input$admin_landing_body),
      as.integer(input$admin_landing_order %||% 10),
      as.integer(isTRUE(input$admin_landing_active))
    ))
    admin_refresh(admin_refresh() + 1)
    showNotification("Project page text block added.", type = "message")
  })

  observeEvent(input$admin_delete_landing_btn, {
    selected <- input$admin_landing_table_rows_selected
    req(selected)
    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    rows <- dbGetQuery(con, "SELECT id FROM landing_text_blocks ORDER BY display_order, title")
    if (nrow(rows) >= selected[1]) {
      dbExecute(con, "DELETE FROM landing_text_blocks WHERE id = ?", params = list(rows$id[selected[1]]))
      admin_refresh(admin_refresh() + 1)
      showNotification("Project page text block deleted.", type = "message")
    }
  })

  observeEvent(input$admin_edit_landing_btn, {
    selected <- input$admin_landing_table_rows_selected
    req(selected)
    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    rows <- dbGetQuery(con, "SELECT id, block_key, title, body, display_order, is_active FROM landing_text_blocks ORDER BY display_order, title")
    req(nrow(rows) >= selected[1])
    row <- rows[selected[1], , drop = FALSE]
    admin_edit_landing_id(row$id[[1]])
    showModal(modalDialog(
      title = "Edit Project Page Text Block",
      size = "l",
      easyClose = TRUE,
      footer = tagList(
        modalButton("Cancel"),
        actionButton("admin_save_landing_btn", "Save Text Block", class = "btn btn-primary")
      ),
      div(class = "admin-form-row admin-form-row-wide",
        textInput("admin_edit_landing_key", "Block key", value = row$block_key[[1]]),
        textInput("admin_edit_landing_title", "Title", value = row$title[[1]]),
        numericInput("admin_edit_landing_order", "Display order", value = as.integer(row$display_order[[1]] %||% 1), min = 1, step = 1),
        checkboxInput("admin_edit_landing_active", "Active", value = as.integer(row$is_active[[1]] %||% 1) == 1),
        textAreaInput("admin_edit_landing_body", "Body", value = row$body[[1]], rows = 5)
      )
    ))
  })

  observeEvent(input$admin_save_landing_btn, {
    req(admin_edit_landing_id(), input$admin_edit_landing_key, input$admin_edit_landing_title, input$admin_edit_landing_body)
    con <- ms_db_connect()
    on.exit(dbDisconnect(con), add = TRUE)
    update_record(con, "landing_text_blocks", list(
      block_key = trim_scalar(input$admin_edit_landing_key),
      title = trim_scalar(input$admin_edit_landing_title),
      body = trim_scalar(input$admin_edit_landing_body),
      display_order = as.integer(input$admin_edit_landing_order %||% 1),
      is_active = as.integer(isTRUE(input$admin_edit_landing_active))
    ), "id = ?", list(admin_edit_landing_id()))
    removeModal()
    admin_refresh(admin_refresh() + 1)
    showNotification("Project page text block updated.", type = "message")
  })
}

shinyApp(ui = ui, server = server)
