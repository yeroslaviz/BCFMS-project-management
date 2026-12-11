library(DBI)
library(RSQLite)
library(digest)

`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0 || all(is.na(x))) y else x
}

MS_DB_FILE <- Sys.getenv("MS_DB_FILE", "ms_projects.db")
MS_FACILITY_EMAIL <- Sys.getenv(
  "MS_FACILITY_EMAIL",
  "ms-service@biochem.mpg.de"
)
MS_MAIL_FROM <- Sys.getenv("MS_MAIL_FROM", MS_FACILITY_EMAIL)
MS_POOL_FALLBACK_EMAIL <- Sys.getenv(
  "MS_POOL_FALLBACK_EMAIL",
  "omicsdesk@biochem.mpg.de"
)
MS_BIOINFORMATICS_ALERT_EMAIL <- Sys.getenv("BIOINFORMATICS_ALERT_EMAIL", "")
MS_UPLOAD_ROOT <- Sys.getenv("MS_UPLOAD_ROOT", "/fs/pool/pool-mscf-projects")
MS_LOCAL_UPLOAD_FALLBACK <- Sys.getenv(
  "MS_LOCAL_UPLOAD_FALLBACK",
  "/srv/ms-app-data/uploads_pending_pool"
)
MS_PUBLIC_ROOT <- Sys.getenv("MS_PUBLIC_ROOT", "/fs/pool/pool-mscf-public")
MS_LOCAL_PUBLIC_FALLBACK <- Sys.getenv(
  "MS_LOCAL_PUBLIC_FALLBACK",
  "/srv/ms-app-data/public_pending_pool"
)
MS_INSTITUTE_ADDRESS <- paste(
  "Max Planck Institute of Biochemistry",
  "Am Klopferspitz 18",
  "82152 Martinsried",
  "Germany",
  sep = "\n"
)

MS_SUBMISSION_WARNING <- paste(
  "Samples are stored for a maximum of 2 months after analysis is completed,",
  "then discarded without further notice."
)

MS_SAMPLE_TABLE_STATEMENT <- paste(
  "The sample table above is part of the submitted project request. Please label",
  "submitted samples exactly as listed here and inform the facility before making",
  "changes after submission."
)

ms_project_types <- data.frame(
  slug = c("intact_mass", "proteomics", "metabolomics"),
  name = c("Intact / Native Mass", "Proteomics", "Metabolomics"),
  color = c("#DDCC77", "#88CCEE", "#CC6677"),
  description = c(
    "Intact mass measurements for proteins or other biomolecules.",
    "Protein identification, quantification, PTM, AP-MS, XL-MS, or related proteomics work.",
    "Metabolomics submissions with species/sample metadata and optional target lists."
  ),
  display_order = c(1L, 2L, 3L),
  stringsAsFactors = FALSE
)

ms_status_options <- c(
  "Submitted",
  "Accepted",
  "Sample arrival",
  "Sample prep",
  "MS-Measurement",
  "Data Analysis",
  "Results sent"
)

ms_controlled_options <- list(
  intact_project_type = c(
    "Protein (QC)",
    "Small Molecule (QC)",
    "Peptide (QC)",
    "Oligonucleotide (QC)",
    "Protein (high resolution)",
    "Native Protein Complex"
  ),
  intact_sample_type = c(
    "In-solution, Flow injection",
    "In-solution LC-MS",
    "Powder"
  ),
  proteomics_project_type = c(
    "Protein ID",
    "Protein Coverage / PTM",
    "Interaction Proteomics",
    "Total Proteome",
    "PTMomics (global; enrichment)",
    "Crosslinking",
    "Crosslinking (enrichment)"
  ),
  proteomics_sample_type = c(
    "In Solution",
    "Gel Band /Gel Lane",
    "On-beads",
    "Cell Pellet",
    "Protein Pellet",
    "Supernatant",
    "Tissue",
    "ready-to-load (digested)",
    "ready-to-load (digested+desalted)",
    "Enrichment (PTM)"
  ),
  proteomics_acquisition_mode = c(
    "DDA (Data-Dependent)",
    "DIA (Data-Independent)",
    "Targeted",
    "No preference",
    "Discuss with facility"
  ),
  proteomics_quantification_strategy = c(
    "Label-free (LFQ)",
    "SILAC",
    "No quantification",
    "Other"
  ),
  silac_amino_acids = c("Arg6", "Arg10", "Lys4", "Lys6", "Lys8", "Other"),
  digestion_enzyme = c(
    "Trypsin",
    "LysC",
    "GluC",
    "AspN",
    "Chymotrypsin",
    "Trypsin+LysC",
    "Other"
  ),
  ptm_variable_modifications = c(
    "Phospho (Ser/Thr/Tyr)",
    "Acetylation (Lys/N-term)",
    "GlyGly (Lys, ubiquitin)",
    "Methylation",
    "Other"
  ),
  crosslinker = c("PhoX", "DSS/BS3", "DSSO", "DMTMM/EDC", "Other"),
  metabolomics_approach = c("Targeted", "Untargeted", "both", "Discuss with facility"),
  metabolomics_acquisition_mode = c("DDA", "Targeted"),
  metabolomics_analysis_type = c("Metabolomics", "Lipidomics"),
  metabolomics_sample_type = c(
    "Cell Pellet", "Supernatant", "Protein Pellet", "Blood", "Serum", "CSF", "Tissue"
  ),
  concentration_determination = c("Yes", "No", "Not applicable"),
  concentration_method = c(
    "UV A280",
    "BCA",
    "Bradford",
    "NanoDrop",
    "Estimated",
    "Other"
  ),
  sample_amount_unit = c(
    "ug",
    "mg",
    "pmol",
    "nmol",
    "cells",
    "uL",
    "mL",
    "other"
  ),
  concentration_unit = c(
    "ng/uL",
    "ug/uL",
    "mg/mL",
    "uM",
    "mM",
    "cells/mL",
    "other"
  ),
  volume_unit = c("uL", "mL", "other"),
  column_type = c(
    "PepSep15",
    "PepSep8",
    "Aurora15",
    "Aurora25",
    "F5",
    "C8",
    "C18 Polar",
    "C18",
    "NativePac_OBE",
    "MAbPac-RP",
    "C4",
    "Other"
  ),
  ms_machine = c(
    "Expl01",
    "QHF2",
    "TimstofHT",
    "Tims2_Mann",
    "Tims3",
    "Zeno1_Mann",
    "Microtof",
    "Other"
  ),
  data_acquisition = c("DDA", "DIA", "DIA and DDA")
)

ms_priced_option_groups <- c(
  "intact_project_type",
  "intact_sample_type",
  "proteomics_project_type",
  "proteomics_sample_type",
  "metabolomics_analysis_type",
  "metabolomics_sample_type"
)

ms_default_option_costs <- list(
  proteomics_project_type = c(
    "Protein ID" = 25,
    "Protein Coverage / PTM" = 25,
    "Interaction Proteomics" = 25,
    "Total Proteome" = 40,
    "PTMomics (global; enrichment)" = 40,
    "Crosslinking" = 25,
    "Crosslinking (enrichment)" = 25
  ),
  proteomics_sample_type = c(
    "In Solution" = 10,
    "Gel Band /Gel Lane" = 10,
    "On-beads" = 10,
    "Cell Pellet" = 10,
    "Protein Pellet" = 10,
    "Supernatant" = 10,
    "Tissue" = 10,
    "ready-to-load (digested)" = 0,
    "ready-to-load (digested+desalted)" = 0,
    "Enrichment (PTM)" = 70
  ),
  metabolomics_analysis_type = c(
    "Metabolomics" = 20,
    "Lipidomics" = 20
  ),
  metabolomics_sample_type = c(
    "Cell Pellet" = 5,
    "Supernatant" = 5,
    "Protein Pellet" = 5,
    "Blood" = 1,
    "Serum" = 1,
    "CSF" = 1,
    "Tissue" = 1
  ),
  intact_project_type = c(
    "Protein (QC)" = 2,
    "Small Molecule (QC)" = 3,
    "Peptide (QC)" = 2,
    "Oligonucleotide (QC)" = 2,
    "Protein (high resolution)" = 10,
    "Native Protein Complex" = 18
  ),
  intact_sample_type = c(
    "In-solution, Flow injection" = 1,
    "In-solution LC-MS" = 2,
    "Powder" = 2
  )
)

ms_reference_organisms <- c(
  "Homo sapiens",
  "Mus musculus",
  "Rattus norvegicus",
  "Drosophila melanogaster",
  "Caenorhabditis elegans",
  "Saccharomyces cerevisiae",
  "Escherichia coli",
  "Danio rerio",
  "Arabidopsis thaliana",
  "Other",
  "Mixed species"
)

ms_user_roles <- c("user", "technician", "admin")

ms_facility_billing_groups <- data.frame(
  ldap_group = c("b_ms", "b_ngs"),
  name = c("MS Facility", "NGS Facility"),
  surname = c("Core", "Core"),
  email = c("ms-service@biochem.mpg.de", "ngs@biochem.mpg.de"),
  cost_center = c("K350B", "K350F"),
  stringsAsFactors = FALSE
)

ms_normalize_user_role <- function(role, is_admin = 0L) {
  role <- tolower(trimws(as.character(role %||% "")))
  if (role %in% ms_user_roles) {
    return(role)
  }
  if (as.integer(is_admin %||% 0L) == 1L) "admin" else "user"
}

ms_landing_text_defaults <- data.frame(
  block_key = c(
    "facility_scope",
    "experiment_planning",
    "gel_samples",
    "fasta_uploads",
    "sample_timing",
    "xl_ms_buffer",
    "facility_contact"
  ),
  title = c(
    "Mass Spectrometry Core Facility",
    "Experiment Planning",
    "Gel Samples",
    "FASTA Uploads",
    "Sample Timing",
    "XL-MS Buffers",
    "Contact"
  ),
  body = c(
    "The facility supports intact/native mass, proteomics, PTM enrichments, crosslinking-MS, and metabolomics/lipidomics workflows.",
    "Discuss the experiment, goal, and expectations with the facility before sample submission.",
    "For in-gel samples, provide the entire gel and a gel image indicating the bands to analyze.",
    "For recombinant, tagged, mutated, or non-standard proteins, upload a FASTA file. Allowed .fasta, .fa, .faa, fna files",
    "Our opening hours are: Monday - Thursday 9:00-17:00 and Friday 9:00-15:00. Please do not submit samples before your project was accepted by the facility.",
    "For XL-MS, amine-free buffers are important; avoid Tris and ammonium salts.",
    "ms-service@biochem.mpg.de"
  ),
  display_order = seq_len(7),
  stringsAsFactors = FALSE
)

ms_sync_landing_text_defaults <- function(con) {
  if (!dbExistsTable(con, "landing_text_blocks")) {
    stop("The landing_text_blocks table does not exist. Initialize the database first.")
  }

  dbWithTransaction(con, {
    for (i in seq_len(nrow(ms_landing_text_defaults))) {
      affected <- dbExecute(con, "
        UPDATE landing_text_blocks
        SET title = ?, body = ?, display_order = ?, updated_at = CURRENT_TIMESTAMP
        WHERE block_key = ?
      ", params = list(
        ms_landing_text_defaults$title[i],
        ms_landing_text_defaults$body[i],
        ms_landing_text_defaults$display_order[i],
        ms_landing_text_defaults$block_key[i]
      ))

      if (affected == 0) {
        dbExecute(con, "
          INSERT INTO landing_text_blocks (block_key, title, body, display_order)
          VALUES (?, ?, ?, ?)
        ", params = list(
          ms_landing_text_defaults$block_key[i],
          ms_landing_text_defaults$title[i],
          ms_landing_text_defaults$body[i],
          ms_landing_text_defaults$display_order[i]
        ))
      }
    }
  })

  invisible(nrow(ms_landing_text_defaults))
}

ms_db_path <- function() {
  MS_DB_FILE
}

ms_db_connect <- function() {
  con <- dbConnect(RSQLite::SQLite(), ms_db_path())
  dbExecute(con, "PRAGMA foreign_keys = ON")
  con
}

ms_hash_password <- function(password) {
  digest::digest(password, algo = "sha256")
}

ms_table_exists <- function(con, table_name) {
  dbExistsTable(con, table_name)
}

ms_column_exists <- function(con, table_name, column_name) {
  if (!ms_table_exists(con, table_name)) {
    return(FALSE)
  }
  column_name %in%
    dbGetQuery(con, paste0("PRAGMA table_info(", table_name, ")"))$name
}

ms_add_column_if_missing <- function(con, table_name, column_sql) {
  column_name <- strsplit(trimws(column_sql), "\\s+")[[1]][1]
  if (!ms_column_exists(con, table_name, column_name)) {
    dbExecute(con, paste("ALTER TABLE", table_name, "ADD COLUMN", column_sql))
  }
}

ms_budget_holder_exists <- function(con, name, surname, cost_center, email) {
  count <- dbGetQuery(
    con,
    "
    SELECT COUNT(*) AS n
    FROM budget_holders
    WHERE lower(name) = lower(?)
      AND lower(surname) = lower(?)
      AND lower(cost_center) = lower(?)
      AND lower(email) = lower(?)
  ",
    params = list(name, surname, cost_center, email)
  )$n[1]
  isTRUE(count > 0)
}

ms_insert_budget_holder_if_missing <- function(
  con,
  name,
  surname,
  cost_center,
  email
) {
  if (!ms_budget_holder_exists(con, name, surname, cost_center, email)) {
    dbExecute(
      con,
      "
      INSERT INTO budget_holders (name, surname, cost_center, email)
      VALUES (?, ?, ?, ?)
    ",
      params = list(name, surname, cost_center, email)
    )
  }
}

ms_upsert_facility_billing_holder <- function(
  con,
  name,
  surname,
  cost_center,
  email
) {
  existing <- dbGetQuery(
    con,
    "
    SELECT id, cost_center
    FROM budget_holders
    WHERE lower(name) = lower(?) AND lower(surname) = lower(?)
    ORDER BY id
  ",
    params = list(name, surname)
  )

  desired_key <- toupper(gsub("[^A-Z0-9]", "", cost_center))
  existing_keys <- toupper(gsub(
    "[^A-Z0-9]",
    "",
    existing$cost_center %||% character()
  ))
  if (desired_key %in% existing_keys) {
    dbExecute(
      con,
      "
      UPDATE budget_holders SET email = ?
      WHERE id = ?
    ",
      params = list(
        email,
        existing$id[[which(existing_keys == desired_key)[1]]]
      )
    )
    return(invisible(TRUE))
  }

  placeholder <- which(existing_keys %in% c("", "NA"))
  if (length(placeholder) > 0) {
    dbExecute(
      con,
      "
      UPDATE budget_holders SET cost_center = ?, email = ?
      WHERE id = ?
    ",
      params = list(cost_center, email, existing$id[[placeholder[1]]])
    )
  } else {
    ms_insert_budget_holder_if_missing(con, name, surname, cost_center, email)
  }
  invisible(TRUE)
}

ms_cleanup_budget_holders <- function(con) {
  if (!ms_table_exists(con, "budget_holders")) {
    return(invisible(FALSE))
  }

  dbExecute(
    con,
    "
    DELETE FROM budget_holders
    WHERE lower(name) IN ('administrator', 'unknown')
       OR lower(surname) IN ('surname', 'user')
  "
  )

  dbExecute(
    con,
    "
    DELETE FROM budget_holders
    WHERE id NOT IN (
      SELECT MIN(id)
      FROM budget_holders
      GROUP BY lower(name), lower(surname), lower(cost_center), lower(email)
    )
  "
  )

  invisible(TRUE)
}

ms_create_schema <- function(con) {
  dbExecute(
    con,
    "
    CREATE TABLE IF NOT EXISTS users (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      username TEXT UNIQUE NOT NULL,
      full_name TEXT,
      password TEXT NOT NULL,
      email TEXT NOT NULL,
      phone TEXT,
      research_group TEXT,
      cost_center TEXT,
      role TEXT NOT NULL DEFAULT 'user',
      is_admin INTEGER DEFAULT 0,
      created_at DATETIME DEFAULT CURRENT_TIMESTAMP,
      updated_at DATETIME DEFAULT CURRENT_TIMESTAMP
    )
  "
  )
  dbExecute(
    con,
    "
    CREATE TABLE IF NOT EXISTS budget_holders (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      name TEXT NOT NULL,
      surname TEXT NOT NULL,
      cost_center TEXT NOT NULL,
      email TEXT NOT NULL,
      created_at DATETIME DEFAULT CURRENT_TIMESTAMP
    )
  "
  )

  dbExecute(
    con,
    "
    CREATE TABLE IF NOT EXISTS project_types (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      slug TEXT UNIQUE NOT NULL,
      name TEXT UNIQUE NOT NULL,
      color TEXT NOT NULL,
      description TEXT,
      display_order INTEGER NOT NULL,
      is_active INTEGER NOT NULL DEFAULT 1,
      created_at DATETIME DEFAULT CURRENT_TIMESTAMP
    )
  "
  )

  dbExecute(
    con,
    "
    CREATE TABLE IF NOT EXISTS reference_organisms (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      name TEXT UNIQUE NOT NULL,
      is_active INTEGER NOT NULL DEFAULT 1,
      created_at DATETIME DEFAULT CURRENT_TIMESTAMP
    )
  "
  )

  dbExecute(
    con,
    "
    CREATE TABLE IF NOT EXISTS controlled_options (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      option_group TEXT NOT NULL,
      value TEXT NOT NULL,
      display_order INTEGER NOT NULL DEFAULT 1,
      is_active INTEGER NOT NULL DEFAULT 1,
      created_at DATETIME DEFAULT CURRENT_TIMESTAMP,
      UNIQUE(option_group, value)
    )
  "
  )

  dbExecute(
    con,
    "
    CREATE TABLE IF NOT EXISTS option_costs (
      controlled_option_id INTEGER PRIMARY KEY,
      cost REAL NOT NULL DEFAULT 0
        CHECK (cost >= 0 AND typeof(cost) IN ('integer', 'real')),
      is_custom INTEGER NOT NULL DEFAULT 0,
      updated_at DATETIME DEFAULT CURRENT_TIMESTAMP,
      FOREIGN KEY (controlled_option_id) REFERENCES controlled_options (id) ON DELETE CASCADE
    )
  "
  )

  priced_groups_sql <- paste(
    paste0("'", gsub("'", "''", ms_priced_option_groups), "'"),
    collapse = ", "
  )
  dbExecute(con, "DROP TRIGGER IF EXISTS trg_controlled_option_cost_insert")
  dbExecute(con, "DROP TRIGGER IF EXISTS trg_controlled_option_cost_group_update")
  dbExecute(
    con,
    paste0(
      "
    CREATE TRIGGER IF NOT EXISTS trg_controlled_option_cost_insert
    AFTER INSERT ON controlled_options
    WHEN NEW.option_group IN (",
      priced_groups_sql,
      ")
    BEGIN
      INSERT OR IGNORE INTO option_costs (controlled_option_id, cost)
      VALUES (NEW.id, 0);
    END
  "
    )
  )
  dbExecute(
    con,
    paste0(
      "
    CREATE TRIGGER IF NOT EXISTS trg_controlled_option_cost_group_update
    AFTER UPDATE OF option_group ON controlled_options
    WHEN NEW.option_group IN (",
      priced_groups_sql,
      ")
    BEGIN
      INSERT OR IGNORE INTO option_costs (controlled_option_id, cost)
      VALUES (NEW.id, 0);
    END
  "
    )
  )

  dbExecute(
    con,
    "
    CREATE TABLE IF NOT EXISTS landing_text_blocks (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      block_key TEXT UNIQUE NOT NULL,
      title TEXT NOT NULL,
      body TEXT NOT NULL,
      display_order INTEGER NOT NULL DEFAULT 1,
      is_active INTEGER NOT NULL DEFAULT 1,
      created_at DATETIME DEFAULT CURRENT_TIMESTAMP,
      updated_at DATETIME DEFAULT CURRENT_TIMESTAMP
    )
  "
  )

  dbExecute(
    con,
    paste0(
      "
    CREATE TABLE IF NOT EXISTS projects (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      project_code TEXT UNIQUE,
      project_name TEXT NOT NULL,
      project_type TEXT NOT NULL,
      user_id INTEGER NOT NULL,
      responsible_user TEXT NOT NULL,
      submitter_name TEXT,
      submitter_email TEXT,
      submitter_phone TEXT,
      submitter_group TEXT,
      budget_id INTEGER NOT NULL,
      submission_date TEXT NOT NULL,
      submission_time TEXT,
      num_samples INTEGER NOT NULL,
      technical_replicates INTEGER NOT NULL DEFAULT 0
        CHECK (technical_replicates >= 0 AND typeof(technical_replicates) = 'integer'),
      sample_material TEXT,
      sample_buffer TEXT,
      sample_amount TEXT,
      sample_amount_unit TEXT,
      sample_concentration TEXT,
      sample_concentration_unit TEXT,
      concentration_determination TEXT,
      concentration_method TEXT,
      sample_volume TEXT,
      sample_volume_unit TEXT,
      sample_notes TEXT,
      sample_delivery_notes TEXT,
      special_requirements TEXT,
      column_type TEXT,
      column_type_other TEXT,
      ms_machine TEXT,
      ms_machine_other TEXT,
      data_acquisition TEXT,
      intact_project_type TEXT,
      intact_sample_type TEXT,
      intact_sample_type_other TEXT,
      intact_stoichiometry TEXT,
      intact_sequence_name_structure TEXT,
      intact_expected_mass_da TEXT,
      intact_tags_modifications TEXT,
      intact_analysis_goal TEXT,
      intact_analysis_goal_other TEXT,
      intact_measurement_conditions TEXT,
      intact_expected_mass TEXT,
      intact_modifications TEXT,
      intact_fasta_path TEXT,
      proteomics_project_type TEXT,
      proteomics_project_type_other TEXT,
      proteomics_sample_type TEXT,
      proteomics_sample_type_other TEXT,
      gel_image_confirmation INTEGER DEFAULT 0,
      proteomics_acquisition_mode TEXT,
      proteomics_quantification_strategy TEXT,
      proteomics_silac_amino_acids TEXT,
      proteomics_species TEXT,
      proteomics_expression_host TEXT,
      proteomics_digestion_enzyme TEXT,
      proteomics_digestion_enzyme_other TEXT,
      proteomics_ptms TEXT,
      proteomics_crosslinker TEXT,
      proteomics_strategy TEXT,
      proteomics_strategy_other TEXT,
      proteomics_sample_processing TEXT,
      proteomics_processing_other TEXT,
      proteomics_quantification TEXT,
      proteomics_labeling TEXT,
      proteomics_silac_details TEXT,
      proteomics_organisms TEXT,
      proteomics_organism_notes TEXT,
      proteomics_fasta_path TEXT,
      proteomics_experiment_type TEXT,
      proteomics_enrichments TEXT,
      proteomics_specific_details TEXT,
      metabolomics_analysis_type TEXT,
      metabolomics_analysis_type_other TEXT,
      metabolomics_analysis_family TEXT,
      metabolomics_approach TEXT,
      metabolomics_approach_other TEXT,
      metabolomics_acquisition_mode TEXT,
      metabolomics_sample_type TEXT,
      metabolomics_sample_type_other TEXT,
      metabolomics_cell_number TEXT,
      metabolomics_cell_number_unit TEXT,
      metabolomics_supernatant_volume TEXT,
      metabolomics_supernatant_volume_unit TEXT,
      metabolomics_tissue_weight TEXT,
      metabolomics_tissue_weight_unit TEXT,
      metabolomics_species TEXT,
      metabolomics_targeted_analyte_text TEXT,
      metabolomics_library_path TEXT,
      metabolomics_notes TEXT,
      upload_root TEXT,
      project_folder TEXT,
      upload_storage_status TEXT DEFAULT 'not_checked',
      public_root TEXT,
      public_project_folder TEXT,
      public_storage_status TEXT DEFAULT 'not_checked',
      invoice_recipient_address TEXT,
      invoice_institute_address TEXT DEFAULT '",
      gsub("'", "''", MS_INSTITUTE_ADDRESS),
      "',
      report_notes TEXT,
      data_release_note TEXT,
      additional_cost REAL,
      additional_cost_comment TEXT,
      project_type_unit_cost REAL,
      sample_type_unit_cost REAL,
      base_cost REAL,
      total_cost REAL,
      technician_user_id INTEGER,
      status TEXT DEFAULT 'Submitted',
      last_status_update_at DATETIME DEFAULT CURRENT_TIMESTAMP,
      created_at DATETIME DEFAULT CURRENT_TIMESTAMP,
      updated_at DATETIME DEFAULT CURRENT_TIMESTAMP,
      FOREIGN KEY (user_id) REFERENCES users (id),
      FOREIGN KEY (budget_id) REFERENCES budget_holders (id),
      FOREIGN KEY (technician_user_id) REFERENCES users (id)
    )
  "
    )
  )

  dbExecute(
    con,
    "
    CREATE TABLE IF NOT EXISTS project_samples (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      project_id INTEGER NOT NULL,
      row_index INTEGER NOT NULL,
      tube_id TEXT,
      condition TEXT,
      replicate TEXT,
      is_control INTEGER DEFAULT 0,
      project_type TEXT,
      sample_type TEXT,
      project_type_unit_cost REAL,
      sample_type_unit_cost REAL,
      description TEXT,
      created_at DATETIME DEFAULT CURRENT_TIMESTAMP,
      FOREIGN KEY (project_id) REFERENCES projects (id) ON DELETE CASCADE
    )
  "
  )

  dbExecute(
    con,
    "
    CREATE TABLE IF NOT EXISTS project_files (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      project_id INTEGER NOT NULL,
      file_type TEXT NOT NULL,
      original_name TEXT NOT NULL,
      stored_name TEXT NOT NULL,
      path TEXT NOT NULL,
      size_bytes INTEGER,
      mime_type TEXT,
      checksum TEXT,
      uploaded_by TEXT,
      created_at DATETIME DEFAULT CURRENT_TIMESTAMP,
      FOREIGN KEY (project_id) REFERENCES projects (id) ON DELETE CASCADE
    )
  "
  )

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
    CREATE TABLE IF NOT EXISTS project_technicians (
      project_id INTEGER NOT NULL,
      user_id INTEGER NOT NULL,
      assigned_at DATETIME NOT NULL DEFAULT CURRENT_TIMESTAMP,
      assigned_by TEXT,
      PRIMARY KEY (project_id, user_id),
      FOREIGN KEY (project_id) REFERENCES projects (id) ON DELETE CASCADE,
      FOREIGN KEY (user_id) REFERENCES users (id)
    )
  "
  )

  dbExecute(
    con,
    "
    CREATE TABLE IF NOT EXISTS project_activity_history (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      project_id INTEGER NOT NULL,
      event_type TEXT NOT NULL,
      event_label TEXT NOT NULL,
      details TEXT,
      created_at DATETIME NOT NULL DEFAULT CURRENT_TIMESTAMP,
      created_by TEXT,
      FOREIGN KEY (project_id) REFERENCES projects (id) ON DELETE CASCADE
    )
  "
  )

  dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_project_technicians_project_id ON project_technicians (project_id, user_id)")
  dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_project_activity_history_project_id ON project_activity_history (project_id, created_at, id)")

  dbExecute(
    con,
    "
    CREATE TABLE IF NOT EXISTS email_templates (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      template_name TEXT UNIQUE NOT NULL,
      subject TEXT NOT NULL,
      body_template TEXT NOT NULL,
      is_active INTEGER DEFAULT 1,
      created_at DATETIME DEFAULT CURRENT_TIMESTAMP
    )
  "
  )

  dbExecute(
    con,
    "
    CREATE TABLE IF NOT EXISTS email_logs (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      project_id INTEGER,
      sent_to TEXT,
      subject TEXT,
      sent_at DATETIME,
      status TEXT,
      error_message TEXT,
      created_at DATETIME DEFAULT CURRENT_TIMESTAMP,
      FOREIGN KEY (project_id) REFERENCES projects (id)
    )
  "
  )

  dbExecute(
    con,
    "
    CREATE TABLE IF NOT EXISTS project_documents (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      project_id INTEGER NOT NULL,
      document_type TEXT NOT NULL,
      path TEXT NOT NULL,
      created_by TEXT,
      created_at DATETIME DEFAULT CURRENT_TIMESTAMP,
      FOREIGN KEY (project_id) REFERENCES projects (id) ON DELETE CASCADE
    )
  "
  )

  dbExecute(
    con,
    "
    CREATE TABLE IF NOT EXISTS backup_logs (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      backup_timestamp TEXT NOT NULL,
      backup_size INTEGER NOT NULL,
      backed_up_by TEXT NOT NULL,
      created_at DATETIME DEFAULT CURRENT_TIMESTAMP
    )
  "
  )

  dbExecute(
    con,
    "
    CREATE TABLE IF NOT EXISTS mail_delivery_queue (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      project_id INTEGER NOT NULL,
      delivery_type TEXT NOT NULL,
      recipients TEXT NOT NULL,
      subject TEXT NOT NULL,
      body TEXT NOT NULL,
      attachment_path TEXT,
      html INTEGER NOT NULL DEFAULT 0,
      attempts INTEGER NOT NULL DEFAULT 0,
      next_attempt_at DATETIME NOT NULL DEFAULT CURRENT_TIMESTAMP,
      status TEXT NOT NULL DEFAULT 'pending',
      last_error TEXT,
      created_at DATETIME DEFAULT CURRENT_TIMESTAMP,
      sent_at DATETIME,
      UNIQUE(project_id, delivery_type),
      FOREIGN KEY (project_id) REFERENCES projects (id) ON DELETE CASCADE
    )
  "
  )
}

ms_migrate_schema <- function(con) {
  if (ms_table_exists(con, "option_costs")) {
    ms_add_column_if_missing(
      con,
      "option_costs",
      "is_custom INTEGER NOT NULL DEFAULT 0"
    )
  }

  if (ms_table_exists(con, "users")) {
    ms_add_column_if_missing(con, "users", "role TEXT NOT NULL DEFAULT 'user'")
    ms_add_column_if_missing(con, "users", "cost_center TEXT")
    dbExecute(
      con,
      "
      UPDATE users
      SET role = CASE
        WHEN lower(COALESCE(role, '')) IN ('admin', 'technician') THEN lower(role)
        WHEN COALESCE(is_admin, 0) = 1 THEN 'admin'
        ELSE 'user'
      END
    "
    )
    dbExecute(
      con,
      "
      UPDATE users
      SET is_admin = CASE WHEN role = 'admin' THEN 1 ELSE 0 END
    "
    )
  }

  controlled_option_count <- 0L
  if (ms_table_exists(con, "controlled_options")) {
    controlled_option_count <- dbGetQuery(
      con,
      "SELECT COUNT(*) AS n FROM controlled_options"
    )$n[[1]]
    if (controlled_option_count > 0) {
      dbExecute(con, "UPDATE controlled_options SET value = 'In-solution LC-MS' WHERE option_group = 'intact_sample_type' AND value = 'In-solution'")
      dbExecute(
        con,
        "
        INSERT OR IGNORE INTO controlled_options (option_group, value, display_order)
        SELECT 'ms_machine', 'Microtof', COALESCE(MAX(display_order), 0) + 1
        FROM controlled_options
        WHERE option_group = 'ms_machine'
        "
      )
      dbExecute(
        con,
        "
        INSERT OR IGNORE INTO controlled_options (option_group, value, display_order)
        SELECT 'proteomics_acquisition_mode', 'Targeted',
               COALESCE(MAX(display_order), 0) + 1
        FROM controlled_options
        WHERE option_group = 'proteomics_acquisition_mode'
      "
      )
      for (group_name in c("proteomics_sample_type", "metabolomics_sample_type")) {
        dbExecute(
          con,
          "
          UPDATE controlled_options
          SET value = 'Supernatant'
          WHERE option_group = ?
            AND value = 'Supernatent'
            AND NOT EXISTS (
              SELECT 1 FROM controlled_options existing
              WHERE existing.option_group = ?
                AND existing.value = 'Supernatant'
            )
        ",
          params = list(group_name, group_name)
        )
        dbExecute(
          con,
          "
          UPDATE controlled_options
          SET is_active = 0
          WHERE option_group = ? AND value = 'Supernatent'
        ",
          params = list(group_name)
        )
      }
      option_renames <- list(
        c("proteomics_project_type", "PTMomics (global, enrichment)", "PTMomics (global; enrichment)"),
        c("proteomics_sample_type", "In-solution", "In Solution"),
        c("proteomics_sample_type", "Enrichement (PTM)", "Enrichment (PTM)")
      )
      for (rename in option_renames) {
        dbExecute(
          con,
          "
          UPDATE controlled_options
          SET value = ?
          WHERE option_group = ? AND value = ?
            AND NOT EXISTS (
              SELECT 1 FROM controlled_options existing
              WHERE existing.option_group = ? AND existing.value = ?
            )
          ",
          params = list(rename[[3]], rename[[1]], rename[[2]], rename[[1]], rename[[3]])
        )
        dbExecute(
          con,
          "
          UPDATE option_costs
          SET cost = (
                SELECT old_cost.cost
                FROM controlled_options old_option
                JOIN option_costs old_cost ON old_cost.controlled_option_id = old_option.id
                WHERE old_option.option_group = ? AND old_option.value = ?
              ),
              is_custom = 1,
              updated_at = CURRENT_TIMESTAMP
          WHERE controlled_option_id = (
                  SELECT id FROM controlled_options
                  WHERE option_group = ? AND value = ?
                )
            AND EXISTS (
              SELECT 1
              FROM controlled_options old_option
              JOIN option_costs old_cost ON old_cost.controlled_option_id = old_option.id
              WHERE old_option.option_group = ? AND old_option.value = ?
                AND COALESCE(old_cost.is_custom, 0) = 1
            )
          ",
          params = list(
            rename[[1]], rename[[2]],
            rename[[1]], rename[[3]],
            rename[[1]], rename[[2]]
          )
        )
        dbExecute(
          con,
          "UPDATE controlled_options SET is_active = 0 WHERE option_group = ? AND value = ?",
          params = list(rename[[1]], rename[[2]])
        )
      }
      new_priced_options <- data.frame(
        option_group = c("proteomics_project_type", "metabolomics_sample_type"),
        value = c("Crosslinking (enrichment)", "Tissue"),
        cost = c(25, 1),
        stringsAsFactors = FALSE
      )
      for (i in seq_len(nrow(new_priced_options))) {
        dbExecute(
          con,
          "
          INSERT OR IGNORE INTO controlled_options (option_group, value, display_order)
          SELECT ?, ?, COALESCE(MAX(display_order), 0) + 1
          FROM controlled_options
          WHERE option_group = ?
          ",
          params = list(
            new_priced_options$option_group[[i]],
            new_priced_options$value[[i]],
            new_priced_options$option_group[[i]]
          )
        )
        dbExecute(
          con,
          "
          INSERT OR IGNORE INTO option_costs (controlled_option_id, cost)
          SELECT id, ? FROM controlled_options
          WHERE option_group = ? AND value = ?
          ",
          params = list(
            new_priced_options$cost[[i]],
            new_priced_options$option_group[[i]],
            new_priced_options$value[[i]]
          )
        )
        dbExecute(
          con,
          "
          UPDATE option_costs
          SET cost = ?, updated_at = CURRENT_TIMESTAMP
          WHERE COALESCE(is_custom, 0) = 0
            AND controlled_option_id = (
              SELECT id FROM controlled_options
              WHERE option_group = ? AND value = ?
            )
          ",
          params = list(
            new_priced_options$cost[[i]],
            new_priced_options$option_group[[i]],
            new_priced_options$value[[i]]
          )
        )
      }
      for (option_value in c("Blood", "Serum", "CSF")) {
        dbExecute(
          con,
          "
          INSERT OR IGNORE INTO controlled_options (option_group, value, display_order)
          SELECT 'metabolomics_sample_type', ?, COALESCE(MAX(display_order), 0) + 1
          FROM controlled_options
          WHERE option_group = 'metabolomics_sample_type'
        ",
          params = list(option_value)
        )
      }
      for (option_value in c("DDA", "Targeted")) {
        dbExecute(
          con,
          "
          INSERT OR IGNORE INTO controlled_options (option_group, value, display_order)
          SELECT 'metabolomics_acquisition_mode', ?, COALESCE(MAX(display_order), 0) + 1
          FROM controlled_options
          WHERE option_group = 'metabolomics_acquisition_mode'
        ",
          params = list(option_value)
        )
      }
      dbExecute(
        con,
        "
        UPDATE option_costs
        SET cost = 1, updated_at = CURRENT_TIMESTAMP
        WHERE COALESCE(is_custom, 0) = 0
          AND controlled_option_id IN (
            SELECT id FROM controlled_options
            WHERE option_group = 'metabolomics_sample_type'
              AND value IN ('Blood', 'Serum', 'CSF')
          )
      "
      )
      dbExecute(
        con,
        "
        UPDATE controlled_options
        SET is_active = 0
        WHERE option_group = 'digestion_enzyme'
          AND value = 'Performed by user'
      "
      )
    }
  }

  if (!ms_table_exists(con, "projects")) {
    return(invisible(TRUE))
  }

  project_fields_before_migration <- dbListFields(con, "projects")
  migrate_metabolomics_semantics <- !("metabolomics_approach" %in%
    project_fields_before_migration)

  project_columns <- c(
    "project_code TEXT",
    "project_type TEXT DEFAULT 'proteomics'",
    "technical_replicates INTEGER NOT NULL DEFAULT 0 CHECK (technical_replicates >= 0 AND typeof(technical_replicates) = 'integer')",
    "submitter_name TEXT",
    "submitter_email TEXT",
    "submitter_phone TEXT",
    "submitter_group TEXT",
    "submission_date TEXT",
    "submission_time TEXT",
    "sample_material TEXT",
    "sample_buffer TEXT",
    "sample_amount TEXT",
    "sample_amount_unit TEXT",
    "sample_concentration TEXT",
    "sample_concentration_unit TEXT",
    "concentration_determination TEXT",
    "concentration_method TEXT",
    "sample_volume TEXT",
    "sample_volume_unit TEXT",
    "sample_notes TEXT",
    "sample_delivery_notes TEXT",
    "special_requirements TEXT",
    "column_type TEXT",
    "column_type_other TEXT",
    "ms_machine TEXT",
    "ms_machine_other TEXT",
    "data_acquisition TEXT",
    "intact_project_type TEXT",
    "intact_sample_type TEXT",
    "intact_sample_type_other TEXT",
    "intact_stoichiometry TEXT",
    "intact_sequence_name_structure TEXT",
    "intact_expected_mass_da TEXT",
    "intact_tags_modifications TEXT",
    "intact_analysis_goal TEXT",
    "intact_analysis_goal_other TEXT",
    "intact_measurement_conditions TEXT",
    "intact_expected_mass TEXT",
    "intact_modifications TEXT",
    "intact_fasta_path TEXT",
    "proteomics_project_type TEXT",
    "proteomics_project_type_other TEXT",
    "proteomics_sample_type TEXT",
    "proteomics_sample_type_other TEXT",
    "gel_image_confirmation INTEGER DEFAULT 0",
    "proteomics_acquisition_mode TEXT",
    "proteomics_quantification_strategy TEXT",
    "proteomics_silac_amino_acids TEXT",
    "proteomics_species TEXT",
    "proteomics_expression_host TEXT",
    "proteomics_digestion_enzyme TEXT",
    "proteomics_digestion_enzyme_other TEXT",
    "proteomics_ptms TEXT",
    "proteomics_crosslinker TEXT",
    "proteomics_strategy TEXT",
    "proteomics_strategy_other TEXT",
    "proteomics_sample_processing TEXT",
    "proteomics_processing_other TEXT",
    "proteomics_quantification TEXT",
    "proteomics_labeling TEXT",
    "proteomics_silac_details TEXT",
    "proteomics_organisms TEXT",
    "proteomics_organism_notes TEXT",
    "proteomics_fasta_path TEXT",
    "proteomics_experiment_type TEXT",
    "proteomics_enrichments TEXT",
    "proteomics_specific_details TEXT",
    "metabolomics_analysis_type TEXT",
    "metabolomics_analysis_type_other TEXT",
    "metabolomics_analysis_family TEXT",
    "metabolomics_approach TEXT",
    "metabolomics_approach_other TEXT",
    "metabolomics_acquisition_mode TEXT",
    "metabolomics_sample_type TEXT",
    "metabolomics_sample_type_other TEXT",
    "metabolomics_cell_number TEXT",
    "metabolomics_cell_number_unit TEXT",
    "metabolomics_supernatant_volume TEXT",
    "metabolomics_supernatant_volume_unit TEXT",
    "metabolomics_tissue_weight TEXT",
    "metabolomics_tissue_weight_unit TEXT",
    "metabolomics_species TEXT",
    "metabolomics_targeted_analyte_text TEXT",
    "metabolomics_library_path TEXT",
    "metabolomics_notes TEXT",
    "upload_root TEXT",
    "project_folder TEXT",
    "upload_storage_status TEXT DEFAULT 'not_checked'",
    "public_root TEXT",
    "public_project_folder TEXT",
    "public_storage_status TEXT DEFAULT 'not_checked'",
    "invoice_recipient_address TEXT",
    paste0(
      "invoice_institute_address TEXT DEFAULT '",
      gsub("'", "''", MS_INSTITUTE_ADDRESS),
      "'"
    ),
    "report_notes TEXT",
    "data_release_note TEXT",
    "additional_cost REAL",
    "additional_cost_comment TEXT",
    "project_type_unit_cost REAL",
    "sample_type_unit_cost REAL",
    "base_cost REAL",
    "total_cost REAL",
    "technician_user_id INTEGER",
    "last_status_update_at DATETIME"
  )

  for (column_sql in project_columns) {
    ms_add_column_if_missing(con, "projects", column_sql)
  }
  ms_add_column_if_missing(con, "project_samples", "project_type TEXT")
  ms_add_column_if_missing(con, "project_samples", "sample_type TEXT")
  ms_add_column_if_missing(con, "project_samples", "project_type_unit_cost REAL")
  ms_add_column_if_missing(con, "project_samples", "sample_type_unit_cost REAL")

  dbExecute(
    con,
    "
    INSERT OR IGNORE INTO project_technicians (project_id, user_id, assigned_at, assigned_by)
    SELECT id, technician_user_id, COALESCE(updated_at, created_at, CURRENT_TIMESTAMP), 'migration'
    FROM projects
    WHERE technician_user_id IS NOT NULL
  "
  )

  dbExecute(
    con,
    "
    INSERT INTO project_activity_history
      (project_id, event_type, event_label, details, created_at, created_by)
    SELECT pt.project_id, 'technician_assigned', 'Technician assigned',
           COALESCE(NULLIF(u.full_name, ''), u.username), pt.assigned_at, pt.assigned_by
    FROM project_technicians pt
    JOIN users u ON u.id = pt.user_id
    WHERE pt.assigned_by = 'migration'
      AND NOT EXISTS (
        SELECT 1
        FROM project_activity_history ah
        WHERE ah.project_id = pt.project_id
          AND ah.event_type = 'technician_assigned'
          AND ah.details = COALESCE(NULLIF(u.full_name, ''), u.username)
      )
  "
  )

  dbExecute(
    con,
    "
    UPDATE projects
    SET proteomics_sample_type = 'Supernatant'
    WHERE proteomics_sample_type = 'Supernatent'
  "
  )
  dbExecute(
    con,
    "
    UPDATE projects
    SET metabolomics_sample_type = 'Supernatant'
    WHERE metabolomics_sample_type = 'Supernatent'
  "
  )
  dbExecute(
    con,
    "
    UPDATE projects
    SET proteomics_project_type = replace(
          proteomics_project_type,
          'PTMomics (global, enrichment)',
          'PTMomics (global; enrichment)'
        ),
        proteomics_sample_type = replace(
          replace(proteomics_sample_type, 'Enrichement (PTM)', 'Enrichment (PTM)'),
          'In-solution',
          'In Solution'
        )
    WHERE project_type = 'proteomics'
    "
  )
  dbExecute(
    con,
    "
    UPDATE project_samples
    SET project_type = replace(
          project_type,
          'PTMomics (global, enrichment)',
          'PTMomics (global; enrichment)'
        ),
        sample_type = replace(
          replace(sample_type, 'Enrichement (PTM)', 'Enrichment (PTM)'),
          'In-solution',
          'In Solution'
        )
    "
  )

  if (isTRUE(migrate_metabolomics_semantics)) {
    dbExecute(
      con,
      "
      UPDATE projects
      SET metabolomics_approach = metabolomics_analysis_type,
          metabolomics_approach_other = metabolomics_analysis_type_other,
          metabolomics_analysis_type = COALESCE(
            NULLIF(trim(metabolomics_analysis_family), ''),
            metabolomics_analysis_type
          )
      WHERE project_type = 'metabolomics'
    "
    )
  }

  legacy_family_count <- dbGetQuery(
    con,
    "
    SELECT COUNT(*) AS n
    FROM controlled_options
    WHERE option_group = 'metabolomics_analysis_family'
  "
  )$n[[1]]
  new_approach_count <- dbGetQuery(
    con,
    "
    SELECT COUNT(*) AS n
    FROM controlled_options
    WHERE option_group = 'metabolomics_approach'
  "
  )$n[[1]]
  if (legacy_family_count > 0 && new_approach_count == 0) {
    dbExecute(
      con,
      "
      UPDATE controlled_options
      SET option_group = 'metabolomics_approach'
      WHERE option_group = 'metabolomics_analysis_type'
    "
    )
    dbExecute(
      con,
      "
      UPDATE controlled_options
      SET option_group = 'metabolomics_analysis_type'
      WHERE option_group = 'metabolomics_analysis_family'
    "
    )
    dbExecute(
      con,
      "
      UPDATE controlled_options
      SET value = CASE value
        WHEN 'Targeted (specific panel)' THEN 'Targeted'
        WHEN 'Untargeted (global profiling)' THEN 'Untargeted'
        ELSE value
      END
      WHERE option_group = 'metabolomics_approach'
    "
    )
    dbExecute(
      con,
      "
      UPDATE controlled_options
      SET is_active = 0
      WHERE option_group = 'metabolomics_approach'
        AND value = 'Lipidomics'
    "
    )
  }

  # Only migrate an existing option catalogue. On a fresh database this table
  # must remain empty until ms_seed_defaults() inserts the complete catalogue.
  if (controlled_option_count > 0) {
    dbExecute(
      con,
      "
      INSERT OR IGNORE INTO controlled_options (option_group, value, display_order)
      VALUES (
        'metabolomics_approach',
        'Discuss with facility',
        COALESCE((
          SELECT MAX(display_order)
          FROM controlled_options
          WHERE option_group = 'metabolomics_approach'
        ), 0) + 1
      )
    "
    )

    dbExecute(
      con,
      "
      UPDATE controlled_options
      SET is_active = 1
      WHERE option_group = 'metabolomics_approach'
        AND value = 'Discuss with facility'
    "
    )
  }

  dbExecute(
    con,
    "
    UPDATE projects
    SET last_status_update_at = COALESCE(last_status_update_at, created_at, updated_at, CURRENT_TIMESTAMP)
    WHERE last_status_update_at IS NULL OR last_status_update_at = ''
  "
  )

  dbExecute(
    con,
    "
    INSERT INTO project_status_history (project_id, status, changed_at, changed_by)
    SELECT p.id,
           COALESCE(NULLIF(trim(p.status), ''), 'Submitted'),
           COALESCE(p.last_status_update_at, p.created_at, p.updated_at, CURRENT_TIMESTAMP),
           'migration'
    FROM projects p
    WHERE NOT EXISTS (
      SELECT 1
      FROM project_status_history h
      WHERE h.project_id = p.id
    )
  "
  )
}

ms_seed_defaults <- function(con) {
  seed_controlled_option_defaults <-
    dbGetQuery(con, "SELECT COUNT(*) AS n FROM controlled_options")$n[[1]] == 0

  for (i in seq_len(nrow(ms_project_types))) {
    dbExecute(
      con,
      "
      INSERT OR IGNORE INTO project_types (slug, name, color, description, display_order)
      VALUES (?, ?, ?, ?, ?)
    ",
      params = list(
        ms_project_types$slug[i],
        ms_project_types$name[i],
        ms_project_types$color[i],
        ms_project_types$description[i],
        ms_project_types$display_order[i]
      )
    )
    dbExecute(
      con,
      "
      UPDATE project_types
      SET name = ?, color = ?, description = ?, display_order = ?
      WHERE slug = ?
    ",
      params = list(
        ms_project_types$name[i],
        ms_project_types$color[i],
        ms_project_types$description[i],
        ms_project_types$display_order[i],
        ms_project_types$slug[i]
      )
    )
  }

  if (seed_controlled_option_defaults) {
    for (i in seq_along(ms_status_options)) {
      dbExecute(
        con,
        "
        INSERT OR IGNORE INTO controlled_options (option_group, value, display_order)
        VALUES ('status', ?, ?)
      ",
        params = list(ms_status_options[i], i)
      )
    }
  }

  for (organism in ms_reference_organisms) {
    dbExecute(
      con,
      "
      INSERT OR IGNORE INTO reference_organisms (name)
      VALUES (?)
    ",
      params = list(organism)
    )
  }

  for (i in seq_len(nrow(ms_landing_text_defaults))) {
    dbExecute(
      con,
      "
      INSERT OR IGNORE INTO landing_text_blocks (block_key, title, body, display_order)
      VALUES (?, ?, ?, ?)
    ",
      params = list(
        ms_landing_text_defaults$block_key[i],
        ms_landing_text_defaults$title[i],
        ms_landing_text_defaults$body[i],
        ms_landing_text_defaults$display_order[i]
      )
    )
  }

  if (seed_controlled_option_defaults) {
    for (group_name in names(ms_controlled_options)) {
      values <- ms_controlled_options[[group_name]]
      for (i in seq_along(values)) {
        dbExecute(
          con,
          "
          INSERT OR IGNORE INTO controlled_options (option_group, value, display_order)
          VALUES (?, ?, ?)
        ",
          params = list(group_name, trimws(values[i]), i)
        )
      }
    }

    for (group_name in ms_priced_option_groups) {
      dbExecute(
        con,
        "
        INSERT OR IGNORE INTO option_costs (controlled_option_id, cost)
        SELECT id, 0
        FROM controlled_options
        WHERE option_group = ?
      ",
        params = list(group_name)
      )
    }

    for (group_name in names(ms_default_option_costs)) {
      group_costs <- ms_default_option_costs[[group_name]]
      for (option_value in names(group_costs)) {
        dbExecute(
          con,
          "
          UPDATE option_costs
          SET cost = ?, updated_at = CURRENT_TIMESTAMP
          WHERE controlled_option_id = (
            SELECT id
            FROM controlled_options
            WHERE option_group = ? AND value = ?
          )
        ",
          params = list(
            as.numeric(group_costs[[option_value]]),
            group_name,
            option_value
          )
        )
      }
    }
  }

  normalized_duplicates <- dbGetQuery(
    con,
    paste(
      "SELECT option_group, lower(trim(value)) AS normalized_value,",
      "COUNT(*) AS n FROM controlled_options",
      "GROUP BY option_group, lower(trim(value)) HAVING COUNT(*) > 1"
    )
  )
  if (nrow(normalized_duplicates) == 0) {
    dbExecute(
      con,
      paste(
        "CREATE UNIQUE INDEX IF NOT EXISTS",
        "idx_controlled_options_group_value_normalized",
        "ON controlled_options (option_group, lower(trim(value)))"
      )
    )
  }

  default_password <- ms_hash_password(Sys.getenv(
    "MS_LOCAL_ADMIN_PASSWORD",
    "admin123"
  ))
  dbExecute(
    con,
    "
    INSERT OR IGNORE INTO users (username, full_name, password, email, role, is_admin, research_group)
    VALUES ('admin', 'Local MS Admin', ?, ?, 'admin', 1, 'Mass Spectrometry Core Facility')
  ",
    params = list(default_password, MS_FACILITY_EMAIL)
  )

  dbExecute(
    con,
    "
    INSERT OR IGNORE INTO users (username, full_name, password, email, role, is_admin, research_group)
    VALUES ('yeroslaviz', 'Yeroslaviz', ?, 'yeroslaviz@biochem.mpg.de', 'admin', 1, 'Cox')
  ",
    params = list(ms_hash_password("ldap-only"))
  )

  ms_cleanup_budget_holders(con)
  for (i in seq_len(nrow(ms_facility_billing_groups))) {
    ms_upsert_facility_billing_holder(
      con,
      ms_facility_billing_groups$name[[i]],
      ms_facility_billing_groups$surname[[i]],
      ms_facility_billing_groups$cost_center[[i]],
      ms_facility_billing_groups$email[[i]]
    )
  }

  budget_holders_file <- "budget_holders.csv"
  if (file.exists(budget_holders_file)) {
    budget_holders_df <- read.csv(budget_holders_file, stringsAsFactors = FALSE)
    required_cols <- c("name", "surname", "email", "cost_center")
    if (all(required_cols %in% names(budget_holders_df))) {
      for (col in required_cols) {
        budget_holders_df[[col]] <- trimws(as.character(budget_holders_df[[
          col
        ]]))
      }
      for (i in seq_len(nrow(budget_holders_df))) {
        if (
          !nzchar(budget_holders_df$name[i]) ||
            !nzchar(budget_holders_df$surname[i])
        ) {
          next
        }
        ms_insert_budget_holder_if_missing(
          con,
          budget_holders_df$name[i],
          budget_holders_df$surname[i],
          budget_holders_df$cost_center[i],
          budget_holders_df$email[i]
        )
      }
    }
  }

  ms_cleanup_budget_holders(con)

  project_creation_body <- paste(
    "Dear user,",
    "",
    "A new Mass Spectrometry Core Facility project has been submitted.",
    "",
    "{warning}",
    "",
    "Project summary:",
    "- Project code: {project_code}",
    "- Project name: {project_name}",
    "- Project type: {project_type}",
    "- Responsible user: {responsible_user}",
    "- Biological samples: {num_samples}",
    "- Technical replicates: {technical_replicates}",
    "- Submission date: {submission_date}",
    "",
    "{field_summary}",
    "",
    MS_SAMPLE_TABLE_STATEMENT,
    "",
    "Best regards,",
    "Mass Spectrometry Core Facility",
    sep = "\n"
  )

  dbExecute(
    con,
    "
    INSERT OR IGNORE INTO email_templates (template_name, subject, body_template)
    VALUES ('project_creation', 'New MS project submitted', ?)
  ",
    params = list(project_creation_body)
  )

  data_release_body <- paste(
    "Dear {responsible_user},",
    "",
    "Results for Mass Spectrometry Core Facility project {project_code} ({project_name}) are now available.",
    "",
    "Data path:",
    "{data_path}",
    "",
    "{data_release_note}",
    "",
    "Please contact the MS Core Facility if you have questions about the released data.",
    "",
    "Best regards,",
    "Mass Spectrometry Core Facility",
    sep = "\n"
  )

  dbExecute(
    con,
    "
    INSERT OR IGNORE INTO email_templates (template_name, subject, body_template)
    VALUES ('data_release', 'MS project data released', ?)
  ",
    params = list(data_release_body)
  )

  cost_body <- paste(
    "Dear {budget_holder},",
    "",
    "The Mass Spectrometry Core Facility has reviewed project {project_code} ({project_name}).",
    "",
    "Current estimated project cost: {total_cost}",
    "",
    "Please contact the facility if the estimate does not match the planned work.",
    "",
    "Best regards,",
    "Mass Spectrometry Core Facility",
    sep = "\n"
  )

  dbExecute(
    con,
    "
    INSERT OR IGNORE INTO email_templates (template_name, subject, body_template)
    VALUES ('cost_estimation', 'MS project cost estimation', ?)
  ",
    params = list(cost_body)
  )
}

ms_backfill_project_costs <- function(con) {
  if (
    !ms_table_exists(con, "projects") || !ms_table_exists(con, "option_costs")
  ) {
    return(invisible(TRUE))
  }

  dbExecute(
    con,
    "
    UPDATE projects
    SET project_type_unit_cost = COALESCE(
      project_type_unit_cost,
      (
        SELECT oc.cost
        FROM controlled_options co
        JOIN option_costs oc ON oc.controlled_option_id = co.id
        WHERE co.option_group = CASE projects.project_type
          WHEN 'proteomics' THEN 'proteomics_project_type'
          WHEN 'metabolomics' THEN 'metabolomics_analysis_type'
          WHEN 'intact_mass' THEN 'intact_project_type'
        END
          AND co.value = CASE projects.project_type
            WHEN 'proteomics' THEN projects.proteomics_project_type
            WHEN 'metabolomics' THEN projects.metabolomics_analysis_type
            WHEN 'intact_mass' THEN projects.intact_project_type
          END
        LIMIT 1
      ),
      1
    ),
    sample_type_unit_cost = COALESCE(
      sample_type_unit_cost,
      (
        SELECT oc.cost
        FROM controlled_options co
        JOIN option_costs oc ON oc.controlled_option_id = co.id
        WHERE co.option_group = CASE projects.project_type
          WHEN 'proteomics' THEN 'proteomics_sample_type'
          WHEN 'metabolomics' THEN 'metabolomics_sample_type'
          WHEN 'intact_mass' THEN 'intact_sample_type'
        END
          AND co.value = CASE projects.project_type
            WHEN 'proteomics' THEN projects.proteomics_sample_type
            WHEN 'metabolomics' THEN projects.metabolomics_sample_type
            WHEN 'intact_mass' THEN projects.intact_sample_type
          END
        LIMIT 1
      ),
      1
    )
  "
  )

  dbExecute(
    con,
    "
    UPDATE projects
    SET base_cost =
      COALESCE(num_samples, 1) *
      CASE
        WHEN COALESCE(technical_replicates, 0) > 0 THEN technical_replicates
        ELSE 1
      END *
      (COALESCE(project_type_unit_cost, 0) + COALESCE(sample_type_unit_cost, 0))
    WHERE base_cost IS NULL
  "
  )

  dbExecute(
    con,
    "
    UPDATE projects
    SET total_cost = COALESCE(base_cost, 0) + COALESCE(additional_cost, 0)
    WHERE total_cost IS NULL
  "
  )

  invisible(TRUE)
}

ms_initialize_database <- function(reset = FALSE) {
  if (reset && file.exists(ms_db_path())) {
    file.remove(ms_db_path())
  }

  con <- ms_db_connect()
  on.exit(dbDisconnect(con), add = TRUE)

  dbExecute(con, "PRAGMA foreign_keys = ON")
  ms_create_schema(con)
  ms_migrate_schema(con)
  ms_seed_defaults(con)
  ms_backfill_project_costs(con)

  invisible(ms_db_path())
}
