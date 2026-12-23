# ============================================================================
# NCA Assistant — Data Quality Check Engine
# ============================================================================
# Runs a comprehensive check on imported PK data and returns structured
# findings with severity levels and actionable guidance.
#
# Severity levels:
#   ERROR   — Must fix before proceeding (NCA will fail or produce wrong results)
#   WARNING — Should investigate (may affect results)
#   INFO    — Informational (good to know)
#   OK      — Check passed
# ============================================================================

#' Run comprehensive data quality checks on PK data
#'
#' @param data Data frame (raw, before BLQ processing)
#' @param col_map Named list with subject, time, conc, and optional columns
#' @param lloq Numeric LLOQ value (0 = not set)
#' @param dec Decimal mark chosen at upload ("." or ",")
#' @return List with $findings (data frame), $n_errors, $n_warnings, $n_info,
#'         $pass (logical: TRUE if no errors)
run_data_quality_check <- function(data, col_map, lloq = 0, dec = ".") {
  
  findings <- list()
  add <- function(severity, category, message, detail = "", action = "") {
    findings[[length(findings) + 1]] <<- data.frame(
      Severity = severity,
      Category = category,
      Message  = message,
      Detail   = detail,
      Action   = action,
      stringsAsFactors = FALSE
    )
  }
  
  # An empty or invalid LLOQ field is reported instead of stopping the check
  lloq_num <- suppressWarnings(as.numeric(lloq))
  if (length(lloq_num) != 1 || is.na(lloq_num) || lloq_num < 0) {
    add("ERROR", "Concentration", "LLOQ value is empty or invalid",
        paste0("LLOQ entered: ", if (length(lloq) == 0 || all(is.na(lloq))) "(empty)" else paste(lloq, collapse = " ")),
        "Enter 0 if no BLQ handling is needed, otherwise the LLOQ, then click Process Data again.")
    lloq_num <- 0
  }
  lloq <- lloq_num

  n_rows <- nrow(data)
  n_cols <- ncol(data)
  raw_data <- data
  # Decimal-comma numbers stored as text are read exactly as the pipeline will
  # read them (see normalise_decimal_comma() in R/pipeline.R)
  for (cc in unique(c(col_map$time, col_map$conc, col_map$dose, col_map$dose_weight))) {
    if (is.null(cc) || !cc %in% names(data)) next
    pts <- comma_file_point_values(data[[cc]], dec)
    if (length(pts) > 0)
      add("ERROR", "Decimal mark",
          paste0("Column '", cc, "' has ", length(pts), " value(s) written with a decimal point, ",
                 "but the file was read with a decimal comma"),
          paste0("Examples: ", paste(head(pts, 5), collapse = ", ")),
          paste0("In a decimal-comma file a point can only separate thousands (12.500 = 12500). ",
                 "Correct these values, or read the file with a decimal point."))
    data[[cc]] <- normalise_decimal_comma(data[[cc]], dec)
  }
  # IDs and design labels are trimmed as in prepare_pk_dataset()
  for (cc in unique(c(col_map$subject, col_map$treatment, col_map$period, col_map$sequence))) {
    if (!is.null(cc) && cc %in% names(data) && (is.character(data[[cc]]) || is.factor(data[[cc]])))
      data[[cc]] <- trimws(as.character(data[[cc]]))
  }
  
  # ===========================================================================
  # 1. BASIC STRUCTURE CHECKS
  # ===========================================================================
  
  if (n_rows == 0) {
    add("ERROR", "Structure", "Dataset has 0 rows",
        "The uploaded file contains no data rows.",
        "Check file format, delimiter, and header settings.")
    return(compile_findings(findings))
  }
  
  if (n_rows < 3) {
    add("WARNING", "Structure",
        paste("Dataset has only", n_rows, "rows"),
        "NCA requires at least 3 time points per subject for lambda_z estimation.",
        "Verify this is the correct file.")
  } else {
    add("OK", "Structure", paste(n_rows, "rows ×", n_cols, "columns loaded"))
  }

  # Direct-identifier PII column check (GDPR data minimisation before archiving
  # raw uploads into Analysis Records or Controlled Mode bundles)
  pii_norm <- gsub("^_+|_+$", "", tolower(gsub("[^a-zA-Z0-9]+", "_", names(data))))
  pii_tokens <- c("name", "first_name", "last_name", "full_name", "patient_name",
                  "subject_name", "dob", "date_of_birth", "birth_date", "birthdate",
                  "ssn", "bsn", "mrn", "nhs_number", "hospital_id",
                  "email", "e_mail", "phone", "telephone", "mobile", "address",
                  "street", "postal_code", "zip_code")
  pii_cols <- names(data)[pii_norm %in% pii_tokens]
  if (length(pii_cols) > 0) {
    add("WARNING", "Privacy",
        paste0("Possible direct-identifier (PII) column(s) detected: ", paste(pii_cols, collapse = ", ")),
        "Uploaded files are copied verbatim into Analysis Records and Controlled Mode archives.",
        "Pseudonymise the dataset and remove direct personal identifiers before uploading.")
  }

  # Interlocks that need no column mapping (file shape, units): R/interlocks.R
  add_interlocks <- function(f) {
    for (i in seq_len(nrow(f))) findings[[length(findings) + 1]] <<- f[i, , drop = FALSE]
  }
  add_interlocks(run_interlocks(data, col_map, scope = "file"))
  
  # ===========================================================================
  # 2. COLUMN EXISTENCE & TYPE CHECKS
  # ===========================================================================
  
  # One file column cannot play two roles (this happens when a file has no
  # Subject column and the suggestion is accepted): every value would become
  # its own subject, or the times would be read as concentrations
  roles <- mapped_roles(col_map)
  for (cc in unique(roles[duplicated(roles)])) {
    add("ERROR", "Columns",
        paste0("Column '", cc, "' is mapped to more than one role"),
        paste0("'", cc, "' is used for ", paste(names(roles)[roles == cc], collapse = " and "), "."),
        "Map a different column to each role. For a single profile, add a Subject column with one value on every row.")
  }

  # Check mapped columns actually exist
  for (field in c("subject", "time", "conc")) {
    col_name <- col_map[[field]]
    if (is.null(col_name) || col_name == "" || !col_name %in% names(data)) {
      add("ERROR", "Columns",
          paste0("Required column '", field, "' not found in data"),
          paste0("Mapped to '", col_name, "' but this column does not exist."),
          "Check column mapping in the sidebar.")
    }
  }
  
  # If required columns missing, stop here
  subj_col <- col_map$subject
  time_col <- col_map$time
  conc_col <- col_map$conc
  
  if (!all(c(subj_col, time_col, conc_col) %in% names(data))) {
    return(compile_findings(findings))
  }
  
  # ===========================================================================
  # 3. TIME COLUMN CHECKS
  # ===========================================================================
  
  time_raw <- data[[time_col]]
  time_num <- suppressWarnings(as.numeric(time_raw))
  n_time_na <- sum(is.na(time_num) & !is.na(time_raw))
  
  if (n_time_na > 0) {
    bad_vals <- unique(time_raw[is.na(time_num) & !is.na(time_raw)])
    add("ERROR", "Time",
        paste(n_time_na, "non-numeric values in Time column"),
        paste0("Examples: ", paste(head(bad_vals, 5), collapse = ", ")),
        "Remove or fix non-numeric time entries before analysis.")
  }
  
  n_time_missing <- sum(is.na(time_raw))
  if (n_time_missing > 0) {
    add("WARNING", "Time",
        paste(n_time_missing, "missing (NA/blank) time values"),
        paste0(round(n_time_missing/n_rows*100, 1), "% of rows"),
        "These rows will be excluded from analysis.")
  }
  
  # Negative times
  time_valid <- time_num[!is.na(time_num)]
  # One pre-dose sample per profile at a small negative time is analysed at
  # time 0 (predose_to_zero() in R/pipeline.R); only the others are refused
  shifted <- tryCatch(predose_to_zero(time_num, profile_key(data, col_map)$key),
                      error = function(e) rep(FALSE, length(time_num)))
  if (any(shifted)) {
    add("WARNING", "Time",
        paste(sum(shifted), "pre-dose sample(s) at a negative time are analysed at time 0"),
        paste("Uploaded times:", paste(head(sort(unique(time_num[shifted])), 5), collapse = ", ")),
        "The uploaded time is kept in the column 'Pre-dose time as uploaded' and in the Analysis Record.")
  }
  n_neg_time <- sum(time_num < 0 & !shifted, na.rm = TRUE)
  if (n_neg_time > 0) {
    # NCA starts the curve at the first sample time: a pre-dose sample at a
    # negative time adds area before the dose and gives a negative lag time.
    # The ADNCA upload refuses them too.
    add("ERROR", "Time",
        paste(n_neg_time, "negative time values detected"),
        paste("Range:", min(time_valid), "to", max(time_valid)),
        paste0("Only one pre-dose sample per profile, no earlier than 10% of the profile's duration before the dose, ",
               "is analysed at time 0. Other negative times add area before the dose to AUC and give a negative lag ",
               "time: check whether time counts from the dose of each period."))
  }
  
  if (length(time_valid) > 0 && all(!is.na(time_valid))) {
    add("OK", "Time",
        paste0("Time range: ", min(time_valid), " to ", max(time_valid),
               " (", length(unique(time_valid)), " unique time points)"))
  }
  
  # Large time gap check - per profile (Subject x Treatment x Period) so
  # replicate periods of the same treatment stay separate. Gaps > 24 h within a
  # profile may indicate missed samples or data entry errors.
  if (!is.null(col_map$subject) && col_map$subject %in% names(data)) {
    pk_tg <- profile_key(data, col_map)
    gap_subjects <- c()
    max_gap_seen <- 0
    for (k in unique(pk_tg$key)) {
      k_idx <- which(pk_tg$key == k)
      t_sorted <- sort(time_num[k_idx], na.last = NA)
      if (length(t_sorted) >= 2) {
        gaps <- diff(t_sorted)
        gaps <- gaps[gaps > 0]   # ignore duplicate times (caught separately)
        # Adaptive threshold: multi-day studies (max time > 48 h) use daily
        # trough sampling with ~24 h intervals. Exact times can be 24.0x h,
        # triggering a fixed 24 h threshold as a false positive.
        gap_threshold <- if (max(t_sorted, na.rm = TRUE) > 48) 48 else 24
        if (any(gaps > gap_threshold, na.rm = TRUE)) {
          gap_subjects <- c(gap_subjects, as.character(data[[subj_col]][k_idx[1]]))
          max_gap_seen <- max(max_gap_seen, max(gaps, na.rm = TRUE))
        }
      }
    }
    gap_subjects <- unique(gap_subjects)
    if (length(gap_subjects) > 0) {
      add("WARNING", "Time",
          paste0("Large sampling gap (> 24 h / > 48 h for multi-day studies) in ",
                 length(gap_subjects), " subject(s)"),
          paste0("Affected: ", paste(head(gap_subjects, 5), collapse = ", "),
                 if (length(gap_subjects) > 5) " ..." else "",
                 ". Largest gap: ", round(max_gap_seen, 1), " h"),
          "Verify no samples were missed. Large gaps can increase AUC extrapolation error. If longer intervals are expected for your study design (e.g. long-acting formulations), this warning can be disregarded.")
    }
  }
  
  # ===========================================================================
  # 4. CONCENTRATION COLUMN CHECKS
  # ===========================================================================
  
  conc_raw <- data[[conc_col]]
  
  # Check for BLQ strings
  if (is.character(conc_raw) || is.factor(conc_raw)) {
    conc_char <- as.character(conc_raw)
    # BLQ text as defined in R/pipeline.R (is_blq_text): "<x", BLQ, BQL, BLOQ,
    # ND, NQ. "No sample" text stays missing and is reported separately.
    blq_pattern <- is_blq_text(conc_char)
    missing_pattern <- !blq_pattern & grepl("^\\s*(NS|N/?A|MISSING|NOT DONE|NR)\\s*$", conc_char,
                                            ignore.case = TRUE)
    uloq_pattern <- !blq_pattern & !missing_pattern &
      grepl("^\\s*(>\\s*[0-9.,]+|ULOQ|ALQ|AQL|ABOVE\\s*ULOQ)\\s*$", conc_char, ignore.case = TRUE)
    if (any(missing_pattern)) {
      add("INFO", "Concentration",
          paste(sum(missing_pattern), "entries marked as no sample / missing"),
          paste0("Values found: ", paste(head(unique(conc_char[missing_pattern]), 5), collapse = ", ")),
          "These are treated as missing values, not as BLQ.")
    }
    if (any(uloq_pattern)) {
      uloq_ex <- unique(conc_char[uloq_pattern])
      add("ERROR", "Concentration",
          paste(sum(uloq_pattern), "above-ULOQ text entries detected (e.g. >ULOQ / ALQ)"),
          paste0("Values found: ", paste(head(uloq_ex, 5), collapse = ", ")),
          paste0("Samples above the upper limit of quantification cannot be treated as missing without ",
                 "underestimating Cmax and AUC (ICH M10). Replace with the validated dilution re-assay ",
                 "result or handle per the study protocol before analysis."))
    }
    n_blq_str <- sum(blq_pattern)
    n_other_str <- sum(!blq_pattern & !missing_pattern & !uloq_pattern &
                         is.na(suppressWarnings(as.numeric(conc_char))) &
                         !is.na(conc_char) & conc_char != "")
    
    if (n_blq_str > 0) {
      blq_examples <- unique(conc_char[blq_pattern])
      
      if (lloq <= 0) {
        # BLQ entries found but LLOQ not set — this is an error, not a warning
        add("ERROR", "Concentration",
            paste(n_blq_str, "BLQ/text entries detected but LLOQ is not set"),
            paste0("Values found: ", paste(head(blq_examples, 5), collapse = ", "),
                   " (", round(n_blq_str/n_rows*100, 1), "% of data)"),
            "Set LLOQ to a value greater than 0, then click Process Data again.")
      } else {
        add("WARNING", "Concentration",
            paste(n_blq_str, "BLQ/text entries detected"),
            paste0("Values found: ", paste(head(blq_examples, 5), collapse = ", "),
                   " (", round(n_blq_str/n_rows*100, 1), "% of data). ",
                   "These will be processed using the selected BLQ rule (LLOQ = ", lloq, ")."),
            "")
      }
      
      # Try to auto-detect LLOQ from "<X" patterns
      lt_vals <- conc_char[grepl("^<", conc_char)]
      lt_nums <- blq_text_summary(lt_vals)$lloq_candidates
      if (length(lt_nums) == 1) {
        add("INFO", "Concentration",
            paste0("Auto-detected LLOQ candidate: ", lt_nums),
            paste("From '<' entries:", paste(head(unique(lt_vals), 3), collapse=", ")),
            "Verify and set this value in the LLOQ field.")
      } else if (length(lt_nums) > 1) {
        add("WARNING", "Concentration",
            paste0("The '<' entries give different limits: ", paste(lt_nums, collapse = ", ")),
            paste("From '<' entries:", paste(head(unique(lt_vals), 5), collapse=", ")),
            "Check the assay report and enter the LLOQ. Different limits usually mean a data-entry error or a mixed export.")
      }
    }
    
    if (n_other_str > 0) {
      bad_conc <- unique(conc_char[!blq_pattern & !missing_pattern & !uloq_pattern &
                                     is.na(suppressWarnings(as.numeric(conc_char))) &
                                     !is.na(conc_char) & conc_char != ""])
      add("ERROR", "Concentration",
          paste(n_other_str, "unrecognized text values in Concentration column"),
          paste0("Examples: ", paste(head(bad_conc, 5), collapse = ", ")),
          "These are not recognised as BLQ. Fix or remove before analysis.")
    }
  }
  
  conc_num <- suppressWarnings(as.numeric(as.character(conc_raw)))
  n_conc_na <- sum(is.na(conc_num))
  
  # Infinite concentrations ("Inf", "1e999") give an infinite Cmax and no AUC
  n_inf_conc <- sum(is.infinite(conc_num))
  if (n_inf_conc > 0) {
    inf_subj <- unique(as.character(data[[subj_col]][is.infinite(conc_num)]))
    add("ERROR", "Concentration", paste(n_inf_conc, "infinite concentration values"),
        paste0("Subjects: ", paste(head(inf_subj, 5), collapse = ", "), if (length(inf_subj) > 5) ", ..." else ""),
        "Correct these values in the file. An infinite concentration cannot be analysed.")
  }

  # Negative concentrations
  n_neg_conc <- sum(conc_num < 0 & is.finite(conc_num), na.rm = TRUE)
  if (n_neg_conc > 0) {
    neg_subj <- unique(as.character(data[[subj_col]][!is.na(conc_num) & is.finite(conc_num) & conc_num < 0]))
    detail <- paste0("Min value: ", min(conc_num[is.finite(conc_num)], na.rm = TRUE), ". Subjects: ",
                     paste(head(neg_subj, 5), collapse = ", "), if (length(neg_subj) > 5) ", ..." else "")
    # NonCompart returns no parameters at all for a profile with a negative
    # value, so without an LLOQ the analysis cannot go ahead
    if (lloq > 0) {
      add("WARNING", "Concentration", paste(n_neg_conc, "negative concentration values"), detail,
          "They are below the LLOQ, so the selected BLQ rule handles them. Check the assay results.")
    } else {
      add("ERROR", "Concentration", paste(n_neg_conc, "negative concentration values"), detail,
          paste0("A profile with a negative concentration gets no NCA parameters at all. Enter the LLOQ so ",
                 "the BLQ rule handles these values, or correct them in the file."))
    }
  }
  
  # All concentrations missing
  conc_valid <- conc_num[!is.na(conc_num)]
  if (length(conc_valid) == 0) {
    add("ERROR", "Concentration",
        "No valid numeric concentration values",
        "All values are NA, text, or blank.",
        "Check column mapping — is this the correct concentration column?")
  } else {
    # Concentration range plausibility
    conc_range <- range(conc_valid)
    add("OK", "Concentration",
        paste0("Concentration range: ", signif(conc_range[1], 4), " to ",
               signif(conc_range[2], 4),
               " (", sum(!is.na(conc_num)), " valid values, ",
               n_conc_na, " missing)"))
    
    # Suspicious unit check: all values extremely small or extremely large
    if (max(conc_valid) < 0.001) {
      add("INFO", "Concentration",
          "All concentrations < 0.001",
          paste("Max:", signif(max(conc_valid), 3)),
          "Verify concentration units. Did you mean µg/L instead of mg/L?")
    }
    if (any(conc_valid > 0) && min(conc_valid[conc_valid > 0]) > 10000) {
      add("INFO", "Concentration",
          "All non-zero concentrations > 10,000",
          paste("Min non-zero:", signif(min(conc_valid[conc_valid > 0]), 3)),
          "Verify concentration units. Did you mean ng/mL instead of pg/mL?")
    }
  }
  
  # LLOQ check
  if (lloq > 0 && length(conc_valid) > 0) {
    n_below <- sum(conc_valid < lloq & conc_valid > 0)
    pct_below <- round(n_below / length(conc_valid) * 100, 1)
    if (pct_below > 30) {
      add("WARNING", "Concentration",
          paste0(pct_below, "% of non-zero values are below LLOQ (", lloq, ")"),
          paste(n_below, "values between 0 and LLOQ"),
          "High BLQ rate may indicate insufficient sensitivity or late sampling.")
    }
  }
  
  # ===========================================================================
  # 5. SUBJECT-LEVEL CHECKS
  # ===========================================================================
  
  subjects <- unique(data[[subj_col]])
  n_subj <- length(subjects)
  
  if (n_subj == 0) {
    add("ERROR", "Subjects", "No subjects found",
        "The Subject column contains no valid identifiers.",
        "Check column mapping.")
  } else {
    add("OK", "Subjects", paste(n_subj, "unique subjects detected"))
  }
  
  # Missing subject IDs
  n_missing_subj <- sum(is.na(data[[subj_col]]) | data[[subj_col]] == "")
  if (n_missing_subj > 0) {
    add("ERROR", "Subjects",
        paste(n_missing_subj, "rows with missing Subject ID"),
        paste0(round(n_missing_subj/n_rows*100, 1), "% of rows"),
        "Remove or fill in missing subject identifiers.")
  }
  
  # Observations per profile (Subject x Treatment x Period when mapped; Subject
  # otherwise). Grouping by Subject alone in crossover/replicate studies hid
  # sparse individual periods (e.g. 3 samples x 4 periods = 12 rows/subject).
  pk_s <- profile_key(data, col_map)
  multi_prof <- length(pk_s$cols) > 1
  prof_lbl_of <- function(keys) {
    idx <- match(keys, pk_s$key)
    if (multi_prof) profile_labels(pk_s$parts[idx, , drop = FALSE]) else as.character(keys)
  }
  obs_per_prof <- table(pk_s$key)
  min_obs <- min(obs_per_prof)
  max_obs <- max(obs_per_prof)

  sparse_lt3 <- names(obs_per_prof[obs_per_prof < 3])
  if (length(sparse_lt3) > 0) {
    sl <- prof_lbl_of(sparse_lt3)
    add("WARNING", "Subjects",
        paste(length(sparse_lt3), if (multi_prof) "profile(s) with < 3 observations" else "subjects with < 3 observations"),
        paste0(if (multi_prof) "Profiles: " else "Subjects: ", paste(head(sl, 5), collapse = ", "),
               if (length(sl) > 5) paste0(" (+ ", length(sl) - 5, " more)")),
        "Lambda_z cannot be estimated with fewer than 3 points. These profiles will have incomplete NCA results.")
  }

  sparse_3_4 <- names(obs_per_prof[obs_per_prof >= 3 & obs_per_prof < 5])
  if (length(sparse_3_4) > 0) {
    sl5 <- prof_lbl_of(sparse_3_4)
    add("WARNING", "Subjects",
        paste(length(sparse_3_4), if (multi_prof) "profile(s) with < 5 observations (3-4 samples)" else "subject(s) with < 5 observations (3-4 samples)"),
        paste0(if (multi_prof) "Profiles: " else "Subjects: ", paste(head(sl5, 5), collapse = ", "),
               if (length(sl5) > 5) paste0(" (+ ", length(sl5) - 5, " more)")),
        "Extravascular terminal slope (lambda_z) needs at least 3 measurable points strictly after Cmax, so profiles with 3-4 samples often cannot estimate half-life or AUCinf.")
  }

  if (min_obs != max_obs) {
    add("INFO", "Subjects",
        paste0("Unequal observations per ", if (multi_prof) "profile: " else "subject: ", min_obs, " to ", max_obs),
        paste("Median:", median(obs_per_prof)),
        "Normal for real-world data. Missing samples will be handled automatically.")
  }

  # Profiles/subjects with all-zero or all-NA concentrations, and Tmax = 0 check
  tmax_zero_profiles <- c()
  for (k in unique(pk_s$key)) {
    k_idx  <- pk_s$key == k
    s_conc <- conc_num[k_idx]
    s_time <- time_num[k_idx]
    lab    <- prof_lbl_of(k)
    who    <- if (multi_prof) paste0("Profile '", lab, "' (Subject '", data[[subj_col]][which(k_idx)[1]], "')") else paste0("Subject '", lab, "'")
    if (all(is.na(s_conc))) {
      add("WARNING", "Subjects",
          paste0(who, " has no measurable concentrations"),
          "All values are NA/missing.",
          "This profile will have empty NCA results. Consider excluding.")
    } else if (all(s_conc == 0, na.rm = TRUE)) {
      add("WARNING", "Subjects",
          paste0(who, " has all-zero concentrations"),
          "No drug detected in any sample.",
          "May indicate non-compliance or dosing failure. Review source data.")
    } else {
      # Check if peak concentration occurs at time = 0.
      # For extravascular dosing this is pharmacokinetically implausible and
      # usually signals a mislabelled pre-dose sample or data entry error.
      cmax_idx  <- which.max(s_conc)
      if (length(cmax_idx) > 0) {
        tmax_val <- s_time[cmax_idx]
        if (!is.na(tmax_val) && tmax_val == 0) {
          tmax_zero_profiles <- c(tmax_zero_profiles, lab)
        }
      }
    }
  }
  if (length(tmax_zero_profiles) > 0) {
    add("WARNING", "Subjects",
        paste0("Tmax = 0 in ", length(tmax_zero_profiles), if (multi_prof) " profile(s)" else " subject(s)"),
        paste0(if (multi_prof) "Profiles: " else "Subjects: ", paste(head(tmax_zero_profiles, 5), collapse = ", "),
               if (length(tmax_zero_profiles) > 5) " ..." else ""),
        paste0("Peak concentration at time = 0 is unusual for extravascular dosing ",
               "and may indicate a mislabelled pre-dose sample or that the first ",
               "sample was collected before absorption began. Verify the raw data."))
  }
  
  # ===========================================================================
  # 6. TIME ORDERING & DUPLICATES
  # ===========================================================================
  
  # Duplicate times within a profile (stacked profiles) are checked by
  # interlock_stacked_profiles() in R/interlocks.R, run at the end.
  has_trt <- !is.null(col_map$treatment) && col_map$treatment %in% names(data)
  has_per <- !is.null(col_map$period) && col_map$period %in% names(data)

  # ===========================================================================
  # 7. CROSSOVER DESIGN CHECKS (if treatment column mapped)
  # ===========================================================================
  
  if (!is.null(col_map$treatment) && col_map$treatment %in% names(data)) {
    trt_col <- col_map$treatment
    not_blank <- function(v) v[!is.na(v) & nzchar(trimws(as.character(v)))]
    treatments <- unique(not_blank(data[[trt_col]]))
    n_trt <- length(treatments)
    
    add("OK", "Design",
        paste(n_trt, "treatments:", paste(treatments, collapse = ", ")))
    
    if (n_trt < 2) {
      add("WARNING", "Design",
          "Only 1 treatment level found",
          paste("Value:", treatments[1]),
          "BE analysis requires at least 2 treatments. Check column mapping.")
    }
    
    # Check each subject has data for each treatment (crossover completeness)
    if (n_trt >= 2) {
      incomplete <- c()
      for (s in subjects) {
        s_trts <- unique(not_blank(data[[trt_col]][data[[subj_col]] == s]))
        if (length(s_trts) < n_trt) {
          incomplete <- c(incomplete, s)
        }
      }
      # In a parallel design every subject has one treatment: that is not a dropout
      parallel_like <- length(incomplete) == length(subjects)
      if (parallel_like) {
        add("INFO", "Design",
            "Each subject received one treatment (parallel-group layout)",
            "",
            "Select 'Parallel groups' as the design in Bioequivalence. If this is a crossover, check the Treatment column.")
      } else if (length(incomplete) > 0) {
        add("WARNING", "Design",
            paste(length(incomplete), "subjects missing data for one or more treatments"),
            paste0("Subjects: ", paste(head(incomplete, 5), collapse = ", "),
                   if (length(incomplete) > 5) paste0(" (+ ", length(incomplete)-5, " more)")),
            paste0("Dropouts or incomplete crossover. In a 2\u00D72 crossover these subjects leave both models; ",
                   "in a replicate design the mixed model uses their remaining periods ",
                   "(and fixed effects retain subjects with at least two observations)."))
      } else {
        add("OK", "Design",
            "All subjects have data for all treatments (complete crossover)")
      }
      if (identical(detect_study_design(data, col_map)$type, "crossover_no_period"))
        add("WARNING", "Design",
            "Subjects have more than one treatment, but no Period column is mapped",
            "This is a crossover without its periods, or a parallel-group study in which subject IDs were used twice.",
            paste0("Map the Period column for a crossover, or give every subject a unique ID in a parallel-group study. ",
                   "Bioequivalence Testing gives no verdict for these data as they are."))
    }
  }
  
  # Period/Sequence checks
  if (!is.null(col_map$period) && col_map$period %in% names(data)) {
    periods <- unique(data[[col_map$period]])
    periods <- periods[!is.na(periods) & nzchar(trimws(as.character(periods)))]
    add("OK", "Design",
        paste(length(periods), "periods:", paste(sort(periods), collapse = ", ")))
  }
  
  if (!is.null(col_map$sequence) && col_map$sequence %in% names(data)) {
    seqs <- unique(data[[col_map$sequence]])
    seqs <- seqs[!is.na(seqs) & nzchar(trimws(as.character(seqs)))]
    subj_per_seq <- table(
      unique(data[data[[col_map$sequence]] %in% seqs, c(subj_col, col_map$sequence)])[[ col_map$sequence ]]
    )
    add("OK", "Design",
        paste0(length(seqs), " sequences: ",
               paste0(names(subj_per_seq), " (", as.integer(subj_per_seq), " subjects)", collapse = ", ")))
    
    # Check balanced sequences
    if (length(unique(subj_per_seq)) > 1) {
      add("INFO", "Design",
          "Unbalanced sequences",
          paste("Subjects per sequence:",
                paste(names(subj_per_seq), "=", subj_per_seq, collapse = ", ")),
          "Unbalanced designs are handled but may reduce power.")
    }
  }

  # Labels that differ only in case or spacing ("Test" and "test") become
  # separate treatments, periods or sequences
  for (k in c("treatment", "period", "sequence")) {
    cc <- col_map[[k]]
    if (is.null(cc) || !cc %in% names(data)) next
    v <- unique(as.character(data[[cc]])); v <- v[!is.na(v)]
    key <- tolower(gsub("\\s+", "", v))
    dup <- v[key %in% key[duplicated(key)]]
    if (length(dup) > 0)
      add("WARNING", "Design", paste0("The ", cc, " column has labels that differ only in case or spacing"),
          paste0("Labels: ", paste(dup, collapse = ", ")),
          "These are analysed as different groups. Correct the spelling in the file if they are the same.")
  }

  # One subject ID must mean one person. Subjects numbered 1..n within each
  # sequence give two people the same ID, and the bioequivalence model then
  # treats them as one subject: the confidence interval is wrong.
  for (issue in design_identity_issues(data, col_map)) add("ERROR", "Design", issue$message, issue$detail, issue$action)
  
  # ===========================================================================
  # 8. DOSE CHECKS
  # ===========================================================================
  
  if (!is.null(col_map$dose) && col_map$dose %in% names(data)) {
    dose_vals <- suppressWarnings(as.numeric(data[[col_map$dose]]))
    
    if (all(is.na(dose_vals))) {
      add("ERROR", "Dose",
          "Dose column contains no valid numeric values",
          "All values are NA or non-numeric.",
          "Check dose column mapping or enter dose manually in the NCA settings.")
    } else {
      doses <- unique(dose_vals[!is.na(dose_vals)])
      if (any(dose_vals <= 0, na.rm = TRUE)) {
        add("ERROR", "Dose",
            "Zero or negative dose values detected",
            paste("Values:", paste(head(unique(dose_vals[dose_vals <= 0]), 3), collapse=", ")),
            "Dose must be positive for NCA calculations (CL, Vz).")
      }
      add("OK", "Dose",
          paste("Dose values:", paste(sort(doses), collapse = ", ")))
      # The NCA uses one dose per profile (the highest value in it)
      pk <- profile_key(data, col_map)
      n_dose <- tapply(dose_vals, pk$key, function(v) length(unique(v[!is.na(v)])))
      varying <- names(n_dose)[n_dose > 1]
      if (length(varying) > 0)
        add("WARNING", "Dose", paste(length(varying), "profile(s) have more than one dose value"),
            paste0("Profiles: ", paste(head(profile_labels(pk$parts[match(varying, pk$key), , drop = FALSE]), 5),
                                       collapse = "; ")),
            "The NCA uses the highest dose of each profile. Check the Dose column, or map a Period column if these are separate administrations.")
    }
  }

  if (!is.null(col_map$dose_weight) && col_map$dose_weight %in% names(data)) {
    wt_vals <- suppressWarnings(as.numeric(data[[col_map$dose_weight]]))
    if (all(is.na(wt_vals)) || any(is.na(wt_vals) | wt_vals <= 0)) {
      add("ERROR", "Dose",
          paste0("Body-weight / BSA column '", col_map$dose_weight, "' has missing, zero or negative values"),
          paste0("Invalid rows: ", sum(is.na(wt_vals) | wt_vals <= 0)),
          "Weight-normalised dosing (e.g. mg/kg) multiplies Dose by this column; every row needs a positive value.")
    }
  }
  
  # Interlocks that need the column mapping (time format, profile start,
  # stacked profiles): R/interlocks.R
  add_interlocks(run_interlocks(data, col_map, scope = "mapped"))

  compile_findings(findings)
}


#' Compile findings list into a structured result object
compile_findings <- function(findings) {
  if (length(findings) == 0) {
    df <- data.frame(
      Severity = character(0), Category = character(0),
      Message = character(0), Detail = character(0),
      Action = character(0), stringsAsFactors = FALSE
    )
  } else {
    df <- do.call(rbind, findings)
  }
  
  list(
    findings   = df,
    n_errors   = sum(df$Severity == "ERROR"),
    n_warnings = sum(df$Severity == "WARNING"),
    n_info     = sum(df$Severity == "INFO"),
    n_ok       = sum(df$Severity == "OK"),
    pass       = sum(df$Severity == "ERROR") == 0
  )
}


#' Render data quality findings as HTML
#' @param qc_result Output from run_data_quality_check()
#' @return Shiny HTML tags
render_quality_report <- function(qc_result) {
  
  if (nrow(qc_result$findings) == 0) {
    return(tags$p(class = "text-muted", "No checks performed yet."))
  }
  
  # Header with summary counts
  severity_badge <- function(sev, n) {
    cls <- switch(sev,
                  "ERROR" = "bg-danger",
                  "WARNING" = "bg-warning text-white",
                  "INFO" = "bg-info",
                  "OK" = "bg-success")
    if (n > 0 || sev == "OK") {
      tags$span(class = paste("badge", cls, "me-2"),
                paste(n, sev))
    }
  }
  
  summary_bar <- tags$div(
    class = "d-flex align-items-center mb-3",
    if (qc_result$pass) {
      tags$span(class = "text-success fw-bold me-3",
                icon("circle-check"), " Data ready for analysis")
    } else {
      tags$span(class = "text-danger fw-bold me-3",
                icon("circle-xmark"), " Issues must be fixed before analysis")
    },
    severity_badge("ERROR", qc_result$n_errors),
    severity_badge("WARNING", qc_result$n_warnings),
    severity_badge("INFO", qc_result$n_info),
    severity_badge("OK", qc_result$n_ok)
  )
  
  # Build findings list grouped by severity
  finding_items <- lapply(seq_len(nrow(qc_result$findings)), function(i) {
    f <- qc_result$findings[i, ]
    
    icon_name <- switch(f$Severity,
                       "ERROR"   = "circle-xmark",
                       "WARNING" = "triangle-exclamation",
                       "INFO"    = "circle-info",
                       "OK"      = "circle-check")
    
    icon_class <- switch(f$Severity,
                       "ERROR"   = "text-danger",
                       "WARNING" = "text-warning",
                       "INFO"    = "text-info",
                       "OK"      = "text-success")
    
    border_cls <- switch(f$Severity,
                         "ERROR"   = "border-danger",
                         "WARNING" = "border-warning",
                         "INFO"    = "border-info",
                         "OK"      = "border-success")
    
    tags$div(
      class = paste("d-flex align-items-start mb-2 p-2 rounded border-start border-3",
                    border_cls),
      style = "background: rgba(0,0,0,0.02);",
      tags$div(
        class = "me-2 mt-1",
        style = "min-width: 20px;",
        icon(icon_name, class = icon_class)
      ),
      tags$div(
        class = "flex-grow-1",
        tags$div(
          class = "fw-semibold",
          style = "font-size: 0.9rem;",
          tags$span(class = "text-muted small me-2",
                    paste0("[", f$Category, "]")),
          f$Message
        ),
        if (f$Detail != "") {
          tags$div(class = "text-muted small", f$Detail)
        },
        if (f$Action != "") {
          tags$div(class = "small mt-1",
                   icon("lightbulb", class = "text-warning me-1"),
                   tags$em(f$Action))
        }
      )
    )
  })
  
  tags$div(summary_bar, tags$div(finding_items))
}
