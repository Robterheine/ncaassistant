# ============================================================================
# NCA Assistant — Complete Analysis Record Export
# ============================================================================
# Generates a self-contained zip with results, settings, reproducibility
# script, data integrity hash, and summary document.

# Schema version for analysis_settings.json / figure_settings.json. Increment
# when the settings structure changes so downstream tooling can branch on it.
RECORD_SCHEMA_VERSION <- "1.5.0"

#' Zip the contents of a directory into output_path without changing the global
#' working directory (session-safe in multi-session Shiny deployments).
#'
#' Primary: system2("zip", "-j") with absolute paths (junk paths, no setwd).
#' Fallback: withr::with_dir() if available, else a scoped setwd with guaranteed
#' on.exit restore.
#'
#' @param rec_dir Directory whose files should be zipped (non-recursive)
#' @param output_path Destination zip path
#' @return invisibly, output_path
zip_record_dir <- function(rec_dir, output_path) {
  files_to_zip <- list.files(rec_dir, full.names = TRUE)
  abs_output   <- normalizePath(output_path, mustWork = FALSE)

  tryCatch({
    res <- system2("zip",
                   args   = c("-j", shQuote(abs_output), "--", shQuote(files_to_zip)),
                   stdout = FALSE, stderr = FALSE)
    if (!is.null(res) && res != 0) stop("system zip returned non-zero exit")
    res
  }, error = function(e) {
    tryCatch({
      rc <- if (requireNamespace("withr", quietly = TRUE)) {
        withr::with_dir(rec_dir, {
          utils::zip(abs_output, files = basename(files_to_zip), flags = "-j")
        })
      } else {
        old_wd <- setwd(rec_dir)
        on.exit(setwd(old_wd), add = TRUE)
        utils::zip(abs_output, files = basename(files_to_zip), flags = "-j")
      }
      if (!is.null(rc) && rc != 0) stop("utils::zip returned non-zero exit")
    }, error = function(e2) {
      stop("Could not create zip archive: ", conditionMessage(e2), call. = FALSE)
    })
  })
  if (!file.exists(abs_output))
    stop("Could not create zip archive: output file was not written.", call. = FALSE)

  invisible(output_path)
}

#' The name under which the uploaded data file is stored in a record
#'
#' A record has files of its own. A data file with one of their names would be
#' overwritten by them, so it is stored as source_data_<name>; the settings and
#' the summary keep the name of the upload.
record_data_name <- function(name) {
  own <- c("results.xlsx", "app_results_reference.csv", "app_be_reference.csv", "app_be_sensitivity_reference.csv",
           "reproduced_results.csv", "reproduced_be_results.csv", "manual_entry.csv", "data_integrity.txt",
           "reproduction_check.txt", "adnca_conversion_log.txt")
  # Case is ignored: Windows and macOS treat Results.xlsx and results.xlsx as one file
  if (tolower(name) %in% own) paste0("source_data_", name) else name
}

#' SHA-256 hash of a file, or a placeholder when it can't be computed.
sha256_or_na <- function(path) {
  if (!is.null(path) && file.exists(path) &&
      requireNamespace("digest", quietly = TRUE)) {
    digest::digest(file = path, algo = "sha256")
  } else {
    "not computed"
  }
}

#' Write a three-way data-integrity manifest (data_integrity.txt)
#'
#' Records a SHA-256 hash for each artefact in the record (source data, analysis
#' settings, and results — plus the figure for visualisation records) so the
#' whole package is independently verifiable. This is the traceability anchor:
#' recompute any hash and confirm it matches, linking source data → settings →
#' results.
#'
#' @param rec_dir Record directory to write data_integrity.txt into
#' @param artifacts Named list: label -> absolute file path (order preserved)
#' @return invisibly, a named character vector of label -> hash
write_integrity_manifest <- function(rec_dir, artifacts) {
  hashes <- character(0)
  lines <- c(
    "Data Integrity Verification (SHA-256)",
    "=====================================",
    "",
    "This manifest fingerprints every artefact in this analysis record so the",
    "package is independently verifiable and traceable end to end:",
    "source data → analysis settings → results.",
    "Recompute any hash below and confirm it matches; a match shows that file is",
    "the one hashed when this record was created. The manifest itself is unsigned:",
    "store the record, or this file's hash, in a controlled system to detect later",
    if (exists("gxp_enabled", mode = "function") && gxp_enabled()) c(
      "changes. On this controlled installation the record is also stored on the server,",
      paste0("and its creation and any review signature are in the audit trail of ", gxp_config()$org, ","),
      "under the SHA-256 of the record zip. Signatures are not written into the zip itself.")
    else c(
      "changes. This record documents how the result was produced; it is not an",
      "audit trail or electronic signature in the sense of 21 CFR Part 11 or EU GMP Annex 11."),
    "")
  for (lab in names(artifacts)) {
    p <- artifacts[[lab]]
    h <- sha256_or_na(p)
    hashes[[lab]] <- h
    sz <- if (!is.null(p) && file.exists(p)) as.character(file.info(p)$size) else "NA"
    lines <- c(lines,
               paste0(lab, ":"),
               paste0("  file:    ", if (!is.null(p)) basename(p) else "(none)"),
               paste0("  size:    ", sz, " bytes"),
               paste0("  SHA-256: ", h),
               "")
  }
  lines <- c(lines,
             "To verify any file, in R run:",
             "  digest::digest(file = \"<filename>\", algo = \"sha256\")",
             "and confirm the result matches the hash above.",
             "",
             paste0("Computed at: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")))
  writeLines(lines, file.path(rec_dir, "data_integrity.txt"))
  invisible(hashes)
}






#' Generate the analysis summary HTML document
#' @return Character string containing HTML
#' The checks a user saw with the results, as one table for the record
#'
#' Data quality findings from the upload and the notes of the analysis (ICH
#' M13A checks, Welch interval, excluded profiles, partial AUC notes), so the
#' record carries them and not only the screen.
#' @param qc_result run_data_quality_check() result, or NULL
#' @param notes character vector of analysis notes
#' @return data.frame(Source, Severity, Message, Detail)
record_checks <- function(qc_result = NULL, notes = character(0)) {
  out <- data.frame(Source = character(0), Severity = character(0), Message = character(0),
                    Detail = character(0), stringsAsFactors = FALSE)
  f <- qc_result$findings
  if (is.data.frame(f) && nrow(f) > 0)
    out <- rbind(out, data.frame(Source = "Data quality check", Severity = as.character(f$Severity),
                                 Message = as.character(f$Message),
                                 Detail = if ("Detail" %in% names(f)) as.character(f$Detail) else "",
                                 stringsAsFactors = FALSE))
  notes <- unique(as.character(notes[!is.na(notes) & nzchar(notes)]))
  if (length(notes) > 0)
    out <- rbind(out, data.frame(Source = "Analysis", Severity = "NOTE", Message = notes, Detail = "",
                                 stringsAsFactors = FALSE))
  out
}

generate_summary_html <- function(settings, col_map, file_name, file_hash,
                                   blq_rule, lloq, analyst, study_name,
                                   n_subjects, n_obs, analysis_type = "NCA",
                                   lz_overrides = NULL, reproduction = NULL, checks = NULL,
                                   data_source = NULL, exclusions = NULL, be_recomputed = FALSE,
                                   uploaded_name = file_name) {
  
  ver <- tryCatch(get("APP_VERSION", envir = globalenv()), error = function(e) "?")
  r_ver <- tryCatch(R.version.string, error = function(e) "R")
  # Column names, units and subject IDs come from the uploaded file: escaped,
  # so the record's HTML cannot carry markup or script from the data
  esc <- function(x) htmltools::htmlEscape(as.character(x))
  
  pkg_ver <- function(pkg) {
    tryCatch(as.character(packageVersion(pkg)), error = function(e) "?")
  }
  
  blq_desc <- switch(blq_rule,
    "rule1" = "Rule 1 (Standard): Pre-first-quantifiable = 0, post-last-quantifiable = missing",
    "rule2" = "Rule 2: All BLQ = 0",
    "rule3" = "Rule 3: All BLQ excluded",
    "rule4" = "Rule 4: Pre-dose = 0; before/between quantifiable = LLOQ/2; post-last-quantifiable = missing",
    "rule5" = "Rule 5: Pre-Cmax = 0, post-Cmax = missing",
    "rule6" = "Rule 6: BLQ before first quantifiable = LLOQ/2, other BLQ = 0",
    blq_rule
  )
  
  route_desc <- switch(settings$admin_route,
    "extravascular" = "Extravascular (oral / IM / SC)",
    "iv_bolus" = "Intravenous bolus",
    "iv_infusion" = "Intravenous infusion",
    settings$admin_route
  )
  
  trap_desc <- if (settings$trap_method == "log") "Linear-up / Log-down" else "Linear"
  pauc <- partial_auc_spec(settings$partial_aucs)
  
  paste0('<!DOCTYPE html>
<html lang="en">
<head>
<meta charset="UTF-8">
<title>Analysis Record - ', htmltools::htmlEscape(study_name), '</title>
<style>
  body { font-family: "Segoe UI", Calibri, Arial, sans-serif; max-width: 800px;
         margin: 2rem auto; padding: 0 1rem; color: #2C3E50; font-size: 14px; line-height: 1.6; }
  h1 { color: #2C3E50; border-bottom: 3px solid #3498DB; padding-bottom: 0.5rem; }
  h2 { color: #3498DB; margin-top: 2rem; }
  h3 { color: #2C3E50; }
  table { border-collapse: collapse; width: 100%; margin: 1rem 0; }
  th, td { border: 1px solid #ddd; padding: 6px 10px; text-align: left; }
  th { background: #f5f5f5; }
  .info-box { background: #EBF5FB; border-left: 4px solid #3498DB;
              padding: 12px 16px; margin: 1rem 0; border-radius: 4px; }
  .hash { font-family: monospace; background: #f5f5f5; padding: 2px 6px; border-radius: 3px; word-break: break-all; }
  .footer { margin-top: 3rem; padding-top: 1rem; border-top: 1px solid #ddd;
            font-size: 12px; color: #7f8c8d; }
</style>
</head>
<body>

<h1>Complete Analysis Record</h1>

<div class="info-box">
<strong>What is this document?</strong><br>
This package contains everything needed to reproduce the pharmacokinetic analysis
without the NCA Assistant app. <code>reproduce_analysis.R</code> runs the app\'s own
pipeline code (<code>nca_pipeline.R</code>, shipped in this package) with the settings in
<code>analysis_settings.json</code> and compares the result with the app\'s. SHA-256 hashes
verify that the data file and the pipeline code are the ones used.
', if (!is.null(reproduction)) paste0('<br><br>\n<strong>Reproduction check at export:</strong> ',
  htmltools::htmlEscape(reproduction), ' (details in <code>reproduction_check.txt</code>). ',
  'This demonstrates reproducibility, not independent verification: the same algorithms and ',
  'packages are re-executed.') else '', '
<br><br>
<strong>CDISC parameter codes:</strong> ', htmltools::htmlEscape(cdisc_ct_statement()),
' The codes are listed in the sheet <code>CDISC_Parameter_Codes</code> of <code>results.xlsx</code>.
This is a code lookup only; the results are not an SDTM PP dataset and no claim of conformance to
CDISC standards is made.

', if (identical(analysis_type, "Bioequivalence")) paste0('<br><br>
<strong>Scope:</strong> ', if (be_recomputed) 'the script recomputes the NCA parameters and then the
bioequivalence statistics (confidence intervals and verdict) from the settings in
<code>analysis_settings.json</code>, and compares both with the app\'s results.' else
'the script recomputes the NCA parameters. The bioequivalence statistics (ANOVA, confidence intervals
and verdict) are recorded in <code>results.xlsx</code> and <code>analysis_settings.json</code> but are not
recomputed by the script.', '
') else '', '
</div>

<h2>1. Study Information</h2>
<table>
<tr><th>Study name</th><td>', htmltools::htmlEscape(study_name), '</td></tr>
<tr><th>Analyst</th><td>', htmltools::htmlEscape(analyst), '</td></tr>
<tr><th>Analysis type</th><td>', esc(analysis_type), '</td></tr>
<tr><th>Date &amp; time</th><td>', format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"), '</td></tr>
<tr><th>Subjects</th><td>', n_subjects, '</td></tr>
<tr><th>Observations</th><td>', n_obs, '</td></tr>
</table>

<h2>2. Data File</h2>
<table>
<tr><th>File name</th><td><code>', htmltools::htmlEscape(file_name), '</code>',
  if (!identical(uploaded_name, file_name))
    paste0(' (uploaded as <code>', htmltools::htmlEscape(uploaded_name), '</code>)') else '',
  if (identical(data_source, "example")) ' (bundled example dataset)' else '', '</td></tr>
<tr><th>SHA-256 hash</th><td><span class="hash">', file_hash, '</span></td></tr>
</table>
<p style="font-size:12px; color:#7f8c8d;">
The SHA-256 hash is a digital fingerprint of the data file. If you recalculate the hash
of your data file and it matches the value above, the file has not been modified since
this analysis was performed.
</p>

<h2>3. Analysis Settings</h2>
<table>
<tr><th>Route of administration</th><td>', esc(route_desc), '</td></tr>',
if (settings$admin_route == "iv_infusion")
  paste0('<tr><th>Infusion duration</th><td>', settings$infusion_duration, ' ', esc(settings$time_unit), '</td></tr>') else "",
'<tr><th>Dose</th><td>', if (length(settings$dose) > 1) paste(unique(settings$dose), collapse=", ") else settings$dose,
  ' ', esc(settings$dose_unit), if (length(settings$dose) > 1) " (per profile, from the Dose column)" else "", '</td></tr>
<tr><th>Steady state</th><td>', if (settings$is_steady_state) "Yes" else "No", '</td></tr>',
if (!is.null(pauc)) paste0('<tr><th>Partial AUC intervals</th><td>',
  paste(htmltools::htmlEscape(paste0(.pauc_num(pauc$start), "\u2013", pauc$end, " ", settings$time_unit,
    ifelse(pauc$cmax, " (with Cmax and Tmax)", ""),
    if (identical(analysis_type, "Bioequivalence")) paste0(", ", pauc$role) else "")), collapse = "<br>"),
  '</td></tr>') else "", ' 
<tr><th>Trapezoidal method</th><td>', trap_desc, '</td></tr>
<tr><th>Min R&sup2; for half-life</th><td>', settings$r2adj_threshold, '</td></tr>
<tr><th>BLQ handling</th><td>', esc(blq_desc), '</td></tr>
<tr><th>LLOQ</th><td>', lloq, ' ', esc(settings$conc_unit), '</td></tr>
<tr><th>Units</th><td>Dose: ', esc(settings$dose_unit), ' | Time: ', esc(settings$time_unit),
  ' | Conc: ', esc(settings$conc_unit), '</td></tr>
</table>

<h2>4. Column Mapping</h2>
<table>
<tr><th>Subject</th><td>', esc(col_map$subject), '</td></tr>
<tr><th>Time</th><td>', esc(col_map$time), '</td></tr>
<tr><th>Concentration</th><td>', esc(col_map$conc), '</td></tr>',
if (!is.null(col_map$treatment)) paste0('<tr><th>Treatment</th><td>', esc(col_map$treatment), '</td></tr>') else "",
if (!is.null(col_map$period)) paste0('<tr><th>Period</th><td>', esc(col_map$period), '</td></tr>') else "",
if (!is.null(col_map$sequence)) paste0('<tr><th>Sequence</th><td>', esc(col_map$sequence), '</td></tr>') else "",
if (!is.null(col_map$dose)) paste0('<tr><th>Dose</th><td>', esc(col_map$dose), '</td></tr>') else "",
'</table>

<h2>5. Statistical Methods</h2>
<h3>Non-Compartmental Analysis</h3>
<p>Pharmacokinetic parameters were estimated by non-compartmental analysis
using the NonCompart R package (version ', pkg_ver("NonCompart"),
'; Kim et al., 2018). The area under the concentration&ndash;time curve
(AUC<sub>0&ndash;t</sub>) was calculated using the ', tolower(trap_desc),
' trapezoidal method. The terminal elimination rate constant (&lambda;<sub>z</sub>)
was estimated by log-linear regression of the terminal phase, selecting the
combination of points with the highest adjusted R&sup2; (&ge; ',
settings$r2adj_threshold, '). The terminal half-life was calculated as
ln(2)/&lambda;<sub>z</sub>. C<sub>max</sub> and T<sub>max</sub> were obtained
directly from the observed data.</p>',
if (isTRUE(settings$is_steady_state))
paste0('<p>Steady-state analysis with a dosing interval &tau; = ', settings$tau, ' ', esc(settings$time_unit),
'. AUC<sub>&tau;</sub> is the AUC from 0 to &tau; (interpolated between samples, extrapolated with
&lambda;<sub>z</sub> beyond the last sample). Clearance and volume were calculated from AUC<sub>&tau;</sub>;
C<sub>avg</sub> = AUC<sub>&tau;</sub>/&tau;.</p>') else "",
if (!is.null(pauc)) paste0('<p>Partial AUCs were calculated over the intervals in section 3, with the
same trapezoidal method as AUC<sub>0&ndash;t</sub>. An interval ending at t ended at the last measurable
concentration of each profile; its partial AUC was AUC<sub>0&ndash;t</sub> minus the AUC from 0 to the
start. At a cutoff between two samples the concentration was interpolated. Partial AUCs were not
extrapolated: when an interval reached beyond the last measurable concentration, no value was reported.',
if (identical(analysis_type, "Bioequivalence")) ' In the bioequivalence analysis partial AUCs were
analysed with the same model as the other metrics. Pivotal intervals received a verdict, supportive
intervals only a ratio and confidence interval. A metric with a value of zero in any profile received no
estimate and no verdict, because zero cannot be log-transformed.' else "",
' The intervals are recorded as entered; the app cannot check that they were pre-specified in the
protocol.</p>') else "",
if (lloq > 0) paste0('<p>Concentrations below the LLOQ (', lloq, ' ', esc(settings$conc_unit),
  ') were handled using ', esc(blq_desc), '.</p>') else "",
'

<h2>6. Software Environment</h2>
<table>
<tr><th>NCA Assistant</th><td>v', ver, '</td></tr>
<tr><th>R</th><td>', r_ver, '</td></tr>
<tr><th>NonCompart</th><td>', pkg_ver("NonCompart"), '</td></tr>
<tr><th>nlme</th><td>', pkg_ver("nlme"), '</td></tr>
<tr><th>PowerTOST</th><td>', pkg_ver("PowerTOST"), '</td></tr>
<tr><th>Operating system</th><td>', sessionInfo()$running, '</td></tr>
</table>

<h2>7. How to Reproduce</h2>
<div class="info-box">
<strong>Instructions:</strong>
<ol>
<li>Place <code>reproduce_analysis.R</code> and <code>', htmltools::htmlEscape(file_name),
'</code> in the same folder.</li>
<li>Open R or RStudio.</li>
<li>Set the working directory to that folder:<br>
<code>setwd("path/to/your/folder")</code></li>
<li>Run the script:<br>
<code>source("reproduce_analysis.R")</code></li>
<li>The script checks that required packages are installed, produces
<code>reproduced_results.csv</code>, and <strong>automatically compares</strong> its
output against the app\'s results (<code>app_results_reference.csv</code>, included),
printing a <code>MATCH</code> / <code>DIFFERENT</code> verdict. It also re-checks the
data file\'s SHA-256 against the recorded value, and says whether R and the packages are
the versions the record was made with.</li>
</ol>
<p style="font-size:12px; color:#7f8c8d; margin-bottom:0;">
Independent integrity: <code>data_integrity.txt</code> lists SHA-256 hashes for the
source data, the analysis settings, and the results, so every artefact in this
package can be verified separately.</p>
</div>

<h2>8. References</h2>
<p>Kim H, Han S, Cho YS, Yoon SK, Bae KS. Development of R packages: &lsquo;NonCompart&rsquo; and &lsquo;ncar&rsquo;
for noncompartmental analysis (NCA). <em>Transl Clin Pharmacol</em>. 2018;26(1):10&ndash;15.</p>
<p>R Core Team. R: A Language and Environment for Statistical Computing.
R Foundation for Statistical Computing, Vienna, Austria.</p>

', if (!is.null(lz_overrides) && length(lz_overrides) > 0) {
  rows <- sapply(lz_overrides, function(ov) {
    paste0('<tr><td>', esc(ov$profile), '</td>',
           '<td>', if (!is.na(ov$original_lambda_z)) signif(ov$original_lambda_z, 5) else "N/A", '</td>',
           '<td>', signif(ov$adjusted_lambda_z, 5), '</td>',
           '<td>', if (!is.na(ov$original_r2adj)) signif(ov$original_r2adj, 4) else "N/A", '</td>',
           '<td>', if (!is.na(ov$adjusted_r2adj)) signif(ov$adjusted_r2adj, 4) else "N/A", '</td>',
           '<td>', ov$points_used, '</td></tr>')
  })
  paste0('<h2>9. Manual Lambda-z Overrides</h2>\n',
         '<p>', length(lz_overrides), ' profile(s) had manual terminal phase adjustments:</p>\n',
         '<table border="1" cellpadding="4" style="border-collapse: collapse; font-size: 13px;">\n',
         '<tr style="background:#eee;"><th>Profile</th><th>Original &lambda;z</th>',
         '<th>Adjusted &lambda;z</th><th>Original R&sup2;</th>',
         '<th>Adjusted R&sup2;</th><th>Points</th></tr>\n',
         paste(rows, collapse = '\n'), '\n</table>\n',
         '<p style="font-size:12px;color:#666;">These adjustments are reflected in the results Excel ',
         'and are applied by the reproducibility script (reproduce_analysis.R).</p>\n')
} else '', if (!is.null(checks)) {
  paste0('<h2>10. Checks and Notes</h2>\n',
         if (nrow(checks) == 0) '<p>No data quality findings and no notes from the analysis.</p>\n' else paste0(
           '<p>The data quality findings of the upload and the notes shown with the results ',
           '(also in results.xlsx, sheet Checks):</p>\n',
           '<table border="1" cellpadding="4" style="border-collapse: collapse; font-size: 13px;">\n',
           '<tr style="background:#eee;"><th>Source</th><th>Severity</th><th>Message</th><th>Detail</th></tr>\n',
           paste0('<tr><td>', esc(checks$Source), '</td><td>', esc(checks$Severity), '</td><td>',
                  esc(checks$Message), '</td><td>', esc(checks$Detail), '</td></tr>', collapse = '\n'),
           '\n</table>\n'))
} else '', {
  ex <- exclusion_sheet(exclusions)
  if (is.null(ex)) '' else paste0('<h2>11. Exclusions</h2>\n',
    '<p>Exclusions made by the analyst. A sample exclusion removes the sample before the BLQ rule; ',
    'a profile exclusion keeps the NCA but leaves the profile out of summaries, mean curves and ',
    'bioequivalence. Restored exclusions are listed for completeness.</p>\n',
    '<table border="1" cellpadding="4" style="border-collapse: collapse; font-size: 13px;">\n<tr style="background:#eee;">',
    paste0('<th>', esc(names(ex)), '</th>', collapse = ''), '</tr>\n',
    paste(apply(ex, 1, function(r) paste0('<tr>', paste0('<td>', esc(ifelse(is.na(r), "", r)), '</td>', collapse = ''), '</tr>')),
          collapse = '\n'), '\n</table>\n')
}, '

<div class="footer">
Generated by NCA Assistant v', ver, ' on ', format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
'<br>This document is part of the Complete Analysis Record and should be kept
together with the other files in this package.
</div>

</body>
</html>')
}


#' Create the complete analysis record zip file
#' @param output_path Path to write the zip file
#' @param results Data frame of NCA results
#' @param settings List of analysis settings
#' @param col_map Column mapping
#' @param original_file_path Path to the original uploaded data file
#' @param original_file_name Name of the original file
#' @param blq_rule BLQ rule used
#' @param lloq LLOQ value
#' @param analyst Analyst name
#' @param study_name Study name
#' @param summary_stats Optional summary statistics data frame
#' @param be_results Optional BE results list
#' @param be_settings Optional list of the BE settings used (design, model,
#'   CI level, limits, point-estimate constraint, parameters)
#' @param be_record Optional list(inputs, raw): everything run_be_analysis() was
#'   given from the settings, and the unrounded estimates of the run. With it
#'   the reproduction script recomputes the bioequivalence statistics too.
create_analysis_record <- function(output_path, results, settings, col_map,
                                    original_file_path, original_file_name,
                                    blq_rule = "none", lloq = 0, analyst = "Analyst",
                                    study_name = "Untitled Study",
                                    summary_stats = NULL,
                                    be_results = NULL,
                                    be_settings = NULL,
                                    be_record = NULL,
                                    lz_overrides = NULL,
                                    viz_settings = NULL,
                                    read_args = NULL,
                                    adnca = NULL,
                                    checks = NULL,
                                    data_copy_note = NULL,
                                    data_source = NULL) {
  
  # The name comes from the browser: keep only the file name, never a path
  uploaded_name <- basename(original_file_name)
  original_file_name <- record_data_name(uploaded_name)

  # Create temp directory
  # A folder of its own: sessions share one R process (and its tempdir()),
  # so a fixed name could mix one user's files into another user's record
  rec_dir <- tempfile("analysis_record_")
  if (dir.exists(rec_dir)) unlink(rec_dir, recursive = TRUE)
  dir.create(rec_dir, recursive = TRUE)
  # Removed however the function ends, also after an error part-way
  on.exit(unlink(rec_dir, recursive = TRUE), add = TRUE)
  
  n_subjects <- if ("Subject" %in% names(results)) length(unique(results$Subject))
                else nrow(results)
  n_obs <- if (!is.null(settings$n_obs)) settings$n_obs else "?"
  analysis_type <- if (!is.null(be_results)) "Bioequivalence" else "Non-Compartmental Analysis"

  # SHA-256 of the source data file — recorded in the settings (so the
  # reproduction can confirm the data is unchanged) and in the manifest.
  data_sha256 <- sha256_or_na(original_file_path)

  # The data file and the pipeline code travel with the record
  tryCatch({
    file.copy(original_file_path, file.path(rec_dir, original_file_name), overwrite = TRUE)
  }, error = function(e) warning("Could not copy data file: ", e$message))
  pipeline_sha256 <- .ship_pipeline(rec_dir)
  shipped_adnca <- .ship_adnca(rec_dir, adnca, original_file_path)
  shipped_be <- if (!is.null(be_record)) .ship_be_code(rec_dir) else list(sha256 = NULL, manifest = list())

  # 1. Results Excel
  tryCatch({
    wb <- openxlsx::createWorkbook()
    openxlsx::addWorksheet(wb, "Individual_Parameters")
    openxlsx::writeData(wb, "Individual_Parameters", rename_nca_columns(add_flag_text(results, lz_rules(settings)),
      units = list(dose = settings$dose_unit, time = settings$time_unit, conc = settings$conc_unit)))
    if (!is.null(summary_stats)) {
      openxlsx::addWorksheet(wb, "Summary_Statistics")
      openxlsx::writeData(wb, "Summary_Statistics", rename_summary_columns(summary_stats))
    } else if (!is.null(be_results) && exists("be_pk_summary_sheet")) {
      s_pk <- be_pk_summary_sheet(results, params = be_results$ci_table$Parameter,
                                  units = list(dose = settings$dose_unit, time = settings$time_unit, conc = settings$conc_unit))
      if (!is.null(s_pk)) {
        openxlsx::addWorksheet(wb, "Summary_Statistics")
        openxlsx::writeData(wb, "Summary_Statistics", rename_summary_columns(s_pk))
      }
    }
    if (!is.null(be_results)) {
      openxlsx::addWorksheet(wb, "BE_Confidence_Intervals")
      openxlsx::writeData(wb, "BE_Confidence_Intervals", rename_be_columns(be_results$ci_table, ci_level = if (is.null(be_settings$ci_level)) 90 else be_settings$ci_level))
      if (!is.null(be_results$sensitivity)) {
        openxlsx::addWorksheet(wb, "BE_Without_Exclusions")
        openxlsx::writeData(wb, "BE_Without_Exclusions", rename_be_columns(be_results$sensitivity,
                            ci_level = if (is.null(be_settings$ci_level)) 90 else be_settings$ci_level))
      }
      if (!is.null(be_results$cv_table)) {
        openxlsx::addWorksheet(wb, "Within_Subject_Variability")
        openxlsx::writeData(wb, "Within_Subject_Variability", be_results$cv_table)
      }
      for (p in names(be_results$anova)) {
        sn <- safe_excel_sheet_name(paste0("ANOVA_", friendly_name(p)), names(wb))
        openxlsx::addWorksheet(wb, sn)
        df <- as.data.frame(be_results$anova[[p]])
        df$Source <- rownames(df)
        openxlsx::writeData(wb, sn, df)
      }
      sheets <- Filter(Negate(is.null), c(be_covariate_sheets(be_results), list(BE_Scaled = be_scaled_sheet(be_results))))
      for (sn in names(sheets)) { openxlsx::addWorksheet(wb, sn); openxlsx::writeData(wb, sn, sheets[[sn]]) }
    }
    add_cdisc_code_sheet(wb, names(results)[vapply(results, is.numeric, logical(1))],
                         settings$admin_route, isTRUE(settings$is_steady_state))
    .add_checks_and_exclusions(wb, checks, settings$exclusions)
    openxlsx::saveWorkbook(wb, file.path(rec_dir, "results.xlsx"), overwrite = TRUE)
  }, error = function(e) stop("Could not create results.xlsx: ", conditionMessage(e), call. = FALSE))

  # 1b. Machine-readable reference results (raw NonCompart columns) so the
  #     reproduce script can compare its output against the app automatically.
  tryCatch({
    write.csv(results, file.path(rec_dir, "app_results_reference.csv"),
              row.names = FALSE)
  }, error = function(e) stop("Could not write app_results_reference.csv: ", conditionMessage(e), call. = FALSE))

  # 1c. The app's bioequivalence table with the unrounded estimates, for the
  #     bioequivalence part of the reproduction
  be_ref_files <- list()
  if (!is.null(be_record)) tryCatch({
    write.csv(be_reference_table(be_results$ci_table, be_record$raw$main),
              file.path(rec_dir, "app_be_reference.csv"), row.names = FALSE)
    be_ref_files[["BE reference results"]] <- file.path(rec_dir, "app_be_reference.csv")
    if (!is.null(be_results$sensitivity) && !is.null(be_record$raw$sensitivity)) {
      write.csv(be_reference_table(be_results$sensitivity, be_record$raw$sensitivity),
                file.path(rec_dir, "app_be_sensitivity_reference.csv"), row.names = FALSE)
      be_ref_files[["BE sensitivity reference results"]] <- file.path(rec_dir, "app_be_sensitivity_reference.csv")
    }
  }, error = function(e) warning("Could not write the BE reference results: ", e$message))

  # 2. Settings JSON
  tryCatch({
    settings_export <- list(
      schema_version  = RECORD_SCHEMA_VERSION,
      app_version     = tryCatch(get("APP_VERSION", envir = globalenv()), error = function(e) "?"),
      r_version       = R.version.string,
      timestamp       = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
      analyst         = analyst,
      study_name      = study_name,
      analysis_type   = analysis_type,
      input_file      = original_file_name,
      uploaded_file_name = uploaded_name,
      data_sha256     = data_sha256,
      data_copy       = if (is.null(data_copy_note)) "the uploaded file" else data_copy_note,
      pipeline_sha256 = pipeline_sha256,
      read_args       = if (is.null(read_args)) list() else read_args,
      column_mapping  = col_map,
      nca_profile_key = c("Subject",
                          if (!is.null(col_map$treatment)) "Treatment",
                          if (!is.null(col_map$period)) "Period"),
      admin_route     = settings$admin_route,
      analyte_role    = settings$analyte_role %||% "parent",
      dose            = settings$dose,
      dose_source     = if (!is.null(settings$dose_source)) settings$dose_source else
                          if (length(settings$dose) > 1) "per_subject" else "single",
      dose_unit       = settings$dose_unit,
      time_unit       = settings$time_unit,
      conc_unit       = settings$conc_unit,
      infusion_dur    = settings$infusion_duration,
      steady_state    = settings$is_steady_state,
      tau             = settings$tau,
      ctau_window     = if (isTRUE(settings$is_steady_state)) ctau_window(settings, steady_state_tau(settings)) else NULL,
      trap_method     = settings$trap_method,
      r2adj_threshold = settings$r2adj_threshold,
      lz_rules        = lz_rules(settings),
      mw              = if (is.null(settings$mw)) 0 else settings$mw,
      dose_normalised = isTRUE(settings$dose_normalised),
      blq_rule        = blq_rule,
      lloq            = lloq,
      # The exclusion register, restored entries included (they show what was undone)
      exclusions      = as_exclusions(settings$exclusions),
      packages = list(
        NonCompart = tryCatch(as.character(packageVersion("NonCompart")), error = function(e) "?"),
        nlme       = tryCatch(as.character(packageVersion("nlme")), error = function(e) "?"),
        PowerTOST  = tryCatch(as.character(packageVersion("PowerTOST")), error = function(e) "?")
      )
    )
    settings_export <- c(settings_export, shipped_adnca$json,
                         list(cdisc_terminology = .cdisc_json()))
    pauc <- partial_auc_spec(settings$partial_aucs)
    if (!is.null(pauc)) {
      settings_export$partial_aucs <- pauc
      settings_export$partial_auc_blq_fraction <- partial_auc_blq_fraction(settings)
    }
    if (!is.null(be_results)) {
      settings_export$bioequivalence <- be_settings
      if (!is.null(be_record)) {
        # Everything run_be_analysis() is given, so the script repeats the run
        settings_export$be_run <- be_record$inputs
        settings_export$be_code_sha256 <- shipped_be$sha256
      }
    }
    if (!is.null(lz_overrides) && length(lz_overrides) > 0) {
      settings_export$lz_overrides <- lz_overrides
    }
    if (!is.null(viz_settings) && length(viz_settings) > 0) {
      settings_export$visualization <- viz_settings
    }
    .write_json(settings_export, file.path(rec_dir, "analysis_settings.json"))
  }, error = function(e) warning("Could not create settings JSON: ", e$message))
  
  # 3. Reproducibility R script (generic: sources nca_pipeline.R, reads the JSON)
  tryCatch({
    writeLines(if (is.null(be_record)) generate_nca_script() else generate_be_script(),
               file.path(rec_dir, "reproduce_analysis.R"))
  }, error = function(e) warning("Could not create R script: ", e$message))

  # 4. Data integrity manifest (source data, settings, results, pipeline code)
  tryCatch({
    write_integrity_manifest(rec_dir, c(list(
      "Source data"       = file.path(rec_dir, original_file_name),
      "Analysis settings" = file.path(rec_dir, "analysis_settings.json"),
      "Results (Excel)"   = file.path(rec_dir, "results.xlsx"),
      "Reference results" = file.path(rec_dir, "app_results_reference.csv"),
      "Pipeline code"     = file.path(rec_dir, "nca_pipeline.R"),
      "Reproduction script" = file.path(rec_dir, "reproduce_analysis.R")
    ), be_ref_files, shipped_be$manifest, shipped_adnca$manifest))
  }, error = function(e) warning("Could not create integrity file: ", e$message))

  # 5. Run the reproduction now, so the user knows before download
  verdict <- run_reproduction_check(rec_dir, "reproduce_analysis.R",
                                    outputs = c("reproduced_results.csv", "reproduced_be_results.csv"))

  # 6. Summary HTML
  tryCatch({
    html <- generate_summary_html(settings, col_map, original_file_name,
                                   data_sha256, blq_rule, lloq, analyst,
                                   study_name, n_subjects, n_obs, analysis_type,
                                   lz_overrides, reproduction = verdict, checks = checks,
                                   data_source = data_source, exclusions = settings$exclusions,
                                   be_recomputed = !is.null(be_record), uploaded_name = uploaded_name)
    writeLines(html, file.path(rec_dir, "analysis_summary.html"))
  }, error = function(e) warning("Could not create summary HTML: ", e$message))

  # Create zip — session-safe, no global setwd (see zip_record_dir).
  zip_record_dir(rec_dir, output_path)

  attr(output_path, "reproduction") <- verdict
  invisible(output_path)
}


#' Create the Complete Analysis Record zip for a single-subject NCA
#'
#' Single-subject results are a named vector from NonCompart::sNCA rather than
#' a per-subject data frame, so this is a dedicated entry point. It produces the
#' same six-file record as create_analysis_record() and reuses the shared script,
#' HTML, and zip helpers, so the single-subject record is now on par with the
#' batch and BE records (full package list, BLQ rule, LLOQ, schema version, and
#' lambda-z override capture).
#'
#' @param output_path Path to write the zip file
#' @param result Named vector of NCA parameters (from sNCA, override applied)
#' @param settings List of NCA settings (admin_route, dose, units, trap_method,
#'   r2adj_threshold, infusion_duration, is_steady_state, n_obs)
#' @param time_vec,conc_vec The analysed profile (for the reproducibility script)
#' @param subject_label Label for the subject / profile
#' @param original_file_path,original_file_name Source data file (NULL = manual)
#' @param blq_rule,lloq BLQ handling actually applied ("none"/0 for manual entry)
#' @param analyst,study_name Free-text metadata
#' @param lz_override Optional single override entry with $time_used plus the
#'   audit fields (profile, original_lambda_z, adjusted_lambda_z, original_r2adj,
#'   adjusted_r2adj, points_used); NULL when no manual adjustment was made
create_single_analysis_record <- function(output_path, result, settings,
                                           time_vec, conc_vec,
                                           subject_label = "Subject",
                                           original_file_path = NULL,
                                           original_file_name = "manual_entry.csv",
                                           blq_rule = "none", lloq = 0,
                                           analyst = "Analyst",
                                           study_name = "Untitled Study",
                                           lz_override = NULL,
                                           col_map = NULL,
                                           read_args = NULL,
                                           adnca = NULL,
                                           data_source = NULL,
                                           is_blq = NULL,
                                           checks = NULL) {

  uploaded_name <- basename(original_file_name)
  original_file_name <- record_data_name(uploaded_name)
  # A folder of its own: sessions share one R process (and its tempdir()),
  # so a fixed name could mix one user's files into another user's record
  rec_dir <- tempfile("analysis_record_")
  if (dir.exists(rec_dir)) unlink(rec_dir, recursive = TRUE)
  dir.create(rec_dir, recursive = TRUE)
  # Removed however the function ends, also after an error part-way
  on.exit(unlink(rec_dir, recursive = TRUE), add = TRUE)

  has_file <- !is.null(original_file_path) && file.exists(original_file_path) && !is.null(col_map)

  # Wrap the single override entry into the named-list shape that the shared
  # HTML/JSON helpers expect (keyed by the profile label).
  lz_overrides <- if (!is.null(lz_override)) {
    stats::setNames(list(lz_override), subject_label)
  } else NULL

  # 0. The data travel with the record: the uploaded file, or the typed values
  if (has_file) {
    input_file <- original_file_name
    file.copy(original_file_path, file.path(rec_dir, input_file), overwrite = TRUE)
  } else {
    input_file <- uploaded_name <- "manual_entry.csv"
    man_df <- data.frame(
      Time = suppressWarnings(as.numeric(as.character(time_vec))),
      Concentration = suppressWarnings(as.numeric(as.character(conc_vec)))
    )
    if (!is.null(is_blq) && length(is_blq) == length(time_vec) && any(is_blq %in% TRUE)) {
      man_df$Is_BLQ <- as.logical(is_blq)
    }
    write.csv(man_df, file.path(rec_dir, input_file), row.names = FALSE)
  }
  source_path <- file.path(rec_dir, input_file)
  data_sha256 <- sha256_or_na(source_path)
  pipeline_sha256 <- .ship_pipeline(rec_dir)
  shipped_adnca <- .ship_adnca(rec_dir, if (has_file) adnca else NULL, source_path)

  exclusions <- if (has_file) as_exclusions(settings$exclusions) else as_exclusions(NULL)

  # 1. Results Excel (friendly Parameter / Abbreviation / Value / Unit layout)
  tryCatch({
    units_col <- if (exists("parameter_unit")) {
      parameter_unit(names(result),
                     dose_unit = settings$dose_unit %||% "mg",
                     time_unit = settings$time_unit %||% "h",
                     conc_unit = settings$conc_unit %||% "ng/mL")
    } else rep("", length(result))
    df <- data.frame(
      Parameter    = vapply(names(result), friendly_name, character(1)),
      Abbreviation = names(result),
      Value        = suppressWarnings(as.numeric(result)),
      Unit         = unname(units_col),
      stringsAsFactors = FALSE
    )
    wb <- openxlsx::createWorkbook()
    openxlsx::addWorksheet(wb, "NCA_Parameters")
    openxlsx::writeData(wb, 1, df)
    add_cdisc_code_sheet(wb, names(result), settings$admin_route, isTRUE(settings$is_steady_state))
    .add_checks_and_exclusions(wb, checks, exclusions)
    openxlsx::saveWorkbook(wb, file.path(rec_dir, "results.xlsx"), overwrite = TRUE)
  }, error = function(e) warning("Could not create results.xlsx: ", e$message))

  # 1b. Machine-readable reference results for the automatic comparison
  tryCatch({
    write.csv(data.frame(Parameter = names(result), Value = as.character(result),
                         stringsAsFactors = FALSE),
              file.path(rec_dir, "app_results_reference.csv"), row.names = FALSE)
  }, error = function(e) warning("Could not write app_results_reference.csv: ", e$message))

  # 2. Settings JSON — the single source of parameters for the reproduction
  tryCatch({
    settings_export <- list(
      schema_version  = RECORD_SCHEMA_VERSION,
      app_version     = tryCatch(get("APP_VERSION", envir = globalenv()), error = function(e) "?"),
      r_version       = R.version.string,
      timestamp       = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
      analyst         = analyst,
      study_name      = study_name,
      analysis_type   = "Single-Subject NCA",
      subject         = subject_label,
      input_file      = input_file,
      uploaded_file_name = uploaded_name,
      data_source     = if (has_file) "uploaded_file" else "manual_entry",
      data_sha256     = data_sha256,
      pipeline_sha256 = pipeline_sha256,
      read_args       = if (is.null(read_args)) list() else read_args,
      column_mapping  = if (has_file) col_map else list(),
      admin_route     = settings$admin_route,
      analyte_role    = settings$analyte_role %||% "parent",
      dose            = settings$dose,
      dose_unit       = settings$dose_unit,
      time_unit       = settings$time_unit,
      conc_unit       = settings$conc_unit,
      infusion_dur    = if (is.null(settings$infusion_duration)) 0 else settings$infusion_duration,
      steady_state    = isTRUE(settings$is_steady_state),
      tau             = settings$tau,
      ctau_window     = if (isTRUE(settings$is_steady_state)) ctau_window(settings, steady_state_tau(settings)) else NULL,
      trap_method     = settings$trap_method,
      r2adj_threshold = if (is.null(settings$r2adj_threshold)) 0.7 else settings$r2adj_threshold,
      lz_rules        = lz_rules(settings),
      mw              = if (is.null(settings$mw)) 0 else settings$mw,
      blq_rule        = if (has_file || lloq > 0) blq_rule else "none",
      exclusions      = exclusions,
      lloq            = if (has_file || lloq > 0) lloq else 0,
      packages = list(
        NonCompart = tryCatch(as.character(packageVersion("NonCompart")), error = function(e) "?"),
        nlme       = tryCatch(as.character(packageVersion("nlme")), error = function(e) "?"),
        PowerTOST  = tryCatch(as.character(packageVersion("PowerTOST")), error = function(e) "?")
      )
    )
    settings_export <- c(settings_export, shipped_adnca$json,
                         list(cdisc_terminology = .cdisc_json()))
    pauc <- partial_auc_spec(settings$partial_aucs)
    if (!is.null(pauc)) {
      settings_export$partial_aucs <- pauc
      settings_export$partial_auc_blq_fraction <- partial_auc_blq_fraction(settings)
    }
    if (!is.null(lz_overrides)) settings_export$lz_overrides <- lz_overrides
    .write_json(settings_export, file.path(rec_dir, "analysis_settings.json"))
  }, error = function(e) warning("Could not create settings JSON: ", e$message))

  # 3. Reproducibility R script (generic)
  tryCatch({
    writeLines(generate_single_nca_script(), file.path(rec_dir, "reproduce_analysis.R"))
  }, error = function(e) warning("Could not create R script: ", e$message))

  # 4. Integrity manifest
  tryCatch({
    write_integrity_manifest(rec_dir, c(list(
      "Source data"       = source_path,
      "Analysis settings" = file.path(rec_dir, "analysis_settings.json"),
      "Results (Excel)"   = file.path(rec_dir, "results.xlsx"),
      "Reference results" = file.path(rec_dir, "app_results_reference.csv"),
      "Pipeline code"     = file.path(rec_dir, "nca_pipeline.R"),
      "Reproduction script" = file.path(rec_dir, "reproduce_analysis.R")
    ), shipped_adnca$manifest))
  }, error = function(e) warning("Could not create integrity file: ", e$message))

  # 5. Run the reproduction now, so the user knows before download
  verdict <- run_reproduction_check(rec_dir, "reproduce_analysis.R")

  # 6. Summary HTML
  tryCatch({
    cm <- list(subject = "Subject", time = "Time", conc = "Concentration")
    html <- generate_summary_html(settings, cm, input_file,
                                   data_sha256, blq_rule, lloq, analyst,
                                   study_name, 1, length(time_vec),
                                   "Single-Subject NCA", lz_overrides, reproduction = verdict,
                                   checks = checks, exclusions = exclusions,
                                   data_source = if (has_file) data_source, uploaded_name = uploaded_name)
    writeLines(html, file.path(rec_dir, "analysis_summary.html"))
  }, error = function(e) warning("Could not create summary HTML: ", e$message))

  zip_record_dir(rec_dir, output_path)
  attr(output_path, "reproduction") <- verdict
  invisible(output_path)
}




#' Generate the figure-provenance HTML document for a Visualize-tab record
generate_viz_html <- function(viz_settings, col_map, file_name, file_hash,
                              analyst, study_name, n_subjects, n_obs, data_source = NULL,
                              uploaded_name = file_name) {
  ver   <- tryCatch(get("APP_VERSION", envir = globalenv()), error = function(e) "?")
  r_ver <- tryCatch(R.version.string, error = function(e) "R")
  pkg_ver <- function(pkg) tryCatch(as.character(packageVersion(pkg)), error = function(e) "?")
  vs <- viz_settings
  yn <- function(x) if (isTRUE(x)) "Yes" else "No"
  esc <- function(x) htmltools::htmlEscape(as.character(x))

  paste0('<!DOCTYPE html>
<html lang="en"><head><meta charset="UTF-8">
<title>Figure Record - ', htmltools::htmlEscape(study_name), '</title>
<style>
  body { font-family: "Segoe UI", Calibri, Arial, sans-serif; max-width: 800px;
         margin: 2rem auto; padding: 0 1rem; color: #2C3E50; font-size: 14px; line-height: 1.6; }
  h1 { color: #2C3E50; border-bottom: 3px solid #8E44AD; padding-bottom: 0.5rem; }
  h2 { color: #8E44AD; margin-top: 2rem; }
  table { border-collapse: collapse; width: 100%; margin: 1rem 0; }
  th, td { border: 1px solid #ddd; padding: 6px 10px; text-align: left; }
  th { background: #f5f5f5; }
  .info-box { background: #F4ECF7; border-left: 4px solid #8E44AD;
              padding: 12px 16px; margin: 1rem 0; border-radius: 4px; }
  .hash { font-family: monospace; background: #f5f5f5; padding: 2px 6px; border-radius: 3px; word-break: break-all; }
  .footer { margin-top: 3rem; padding-top: 1rem; border-top: 1px solid #ddd; font-size: 12px; color: #7f8c8d; }
</style></head><body>

<h1>Figure Record</h1>
<div class="info-box"><strong>What is this document?</strong><br>
This package contains everything needed to independently reproduce the
concentration&ndash;time figure. The R script (<code>reproduce_figure.R</code>)
rebuilds the figure from the original data using the settings below, without the
NCA Assistant app. The SHA-256 hash verifies the data file is unchanged.</div>

<h2>1. Study Information</h2>
<table>
<tr><th>Study name</th><td>', htmltools::htmlEscape(study_name), '</td></tr>
<tr><th>Analyst</th><td>', htmltools::htmlEscape(analyst), '</td></tr>
<tr><th>Analysis type</th><td>Figure / Visualization</td></tr>
<tr><th>Date &amp; time</th><td>', format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"), '</td></tr>
<tr><th>Subjects</th><td>', esc(n_subjects), '</td></tr>
<tr><th>Observations</th><td>', esc(n_obs), '</td></tr>
</table>

<h2>2. Data File</h2>
<table>
<tr><th>File name</th><td><code>', htmltools::htmlEscape(file_name), '</code>',
  if (!identical(uploaded_name, file_name))
    paste0(' (uploaded as <code>', htmltools::htmlEscape(uploaded_name), '</code>)') else '',
  if (identical(data_source, "example")) ' (bundled example dataset)' else '', '</td></tr>
<tr><th>SHA-256 hash</th><td><span class="hash">', esc(file_hash), '</span></td></tr>
</table>

<h2>3. Figure Settings</h2>
<table>
<tr><th>Plot type</th><td>', esc(vs$plot_type %||% "spaghetti"), '</td></tr>
<tr><th>Y-axis scale</th><td>', esc(vs$y_scale %||% "linear"), '</td></tr>
<tr><th>Colour by</th><td>', esc(vs$color_by %||% "subject"), '</td></tr>
<tr><th>Summary statistic</th><td>', esc(vs$summary_statistic %||% "geomean"), '</td></tr>
<tr><th>Dose-normalized</th><td>', yn(vs$dose_normalized), '</td></tr>
<tr><th>Colour palette</th><td>', esc(vs$colour_palette %||% "default"), '</td></tr>
<tr><th>Figure size</th><td>', esc(vs$figure_width_in %||% 7), ' &times; ',
  esc(vs$figure_height_in %||% 5), ' in @ ', esc(vs$dpi %||% 300), ' DPI</td></tr>
<tr><th>Export format</th><td>', esc(toupper(vs$export_format %||% "png")), '</td></tr>
<tr><th>Zero/BLQ excluded from geometric mean</th><td>', esc(vs$blq_excluded_n %||% 0), ' observation(s)</td></tr>
</table>

<h2>4. Software Environment</h2>
<table>
<tr><th>NCA Assistant</th><td>v', esc(ver), '</td></tr>
<tr><th>R</th><td>', esc(r_ver), '</td></tr>
<tr><th>ggplot2</th><td>', esc(pkg_ver("ggplot2")), '</td></tr>
<tr><th>dplyr</th><td>', esc(pkg_ver("dplyr")), '</td></tr>
<tr><th>Operating system</th><td>', esc(sessionInfo()$running), '</td></tr>
</table>

<h2>5. How to Reproduce</h2>
<div class="info-box"><ol>
<li>Place <code>reproduce_figure.R</code> and <code>', htmltools::htmlEscape(file_name), '</code> in the same folder.</li>
<li>Open R or RStudio and <code>setwd()</code> to that folder.</li>
<li>Run <code>source("reproduce_figure.R")</code>.</li>
<li>Compare the generated figure with the one in this package.</li>
</ol></div>

<div class="footer">Generated by NCA Assistant v', esc(ver), ' on ',
  format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"), '<br>
Part of the Figure Record - keep these files together.</div>
</body></html>')
}


#' Create the Complete Analysis Record zip for a Visualize-tab figure
#'
#' @param output_path Path to write the zip file
#' @param plot_obj A ggplot object (the figure to export)
#' @param viz_settings The shared$viz_settings list
#' @param col_map Column mapping
#' @param original_file_path,original_file_name Source data file
#' @param blq_rule,lloq BLQ handling applied upstream (for provenance)
#' @param analyst,study_name Free-text metadata
#' @param n_subjects,n_obs Counts for the summary
create_viz_record <- function(output_path, plot_obj, viz_settings, col_map,
                              original_file_path, original_file_name,
                              blq_rule = "none", lloq = 0,
                              analyst = "Analyst", study_name = "Untitled Study",
                              n_subjects = NA, n_obs = NA, read_args = NULL, adnca = NULL,
                              data_source = NULL) {

  uploaded_name <- basename(original_file_name)
  original_file_name <- record_data_name(uploaded_name)
  rec_dir <- tempfile("figure_record_")
  if (dir.exists(rec_dir)) unlink(rec_dir, recursive = TRUE)
  dir.create(rec_dir, recursive = TRUE)
  # Removed however the function ends, also after an error part-way
  on.exit(unlink(rec_dir, recursive = TRUE), add = TRUE)

  fmt_raw <- tolower(trimws(as.character(viz_settings$export_format %||% "png")[1]))
  fmt <- if (fmt_raw %in% c("png", "pdf", "svg")) fmt_raw else
    stop("Unsupported figure export format: ", fmt_raw, call. = FALSE)
  w_raw <- suppressWarnings(as.numeric(viz_settings$figure_width_in %||% 7)[1])
  h_raw <- suppressWarnings(as.numeric(viz_settings$figure_height_in %||% 5)[1])
  dpi_raw <- suppressWarnings(as.numeric(viz_settings$dpi %||% 300)[1])
  w   <- if (is.na(w_raw)) 7 else min(20, max(2, w_raw))
  h   <- if (is.na(h_raw)) 5 else min(20, max(2, h_raw))
  dpi <- as.integer(if (is.na(dpi_raw)) 300L else min(600, max(72, round(dpi_raw))))
  viz_settings$export_format    <- fmt
  viz_settings$figure_width_in  <- w
  viz_settings$figure_height_in <- h
  viz_settings$dpi              <- dpi

  # 1. Figure file
  tryCatch({
    ggplot2::ggsave(filename = file.path(rec_dir, paste0("figure.", fmt)),
                    plot = plot_obj, device = fmt,
                    width = w, height = h, dpi = dpi, units = "in")
  }, error = function(e) warning("Could not save figure: ", e$message))

  # Data file and pipeline code travel with the record
  file_hash <- sha256_or_na(original_file_path)
  if (!is.null(original_file_path) && file.exists(original_file_path)) {
    file.copy(original_file_path, file.path(rec_dir, original_file_name), overwrite = TRUE)
  }
  pipeline_sha256 <- .ship_pipeline(rec_dir)
  shipped_adnca <- .ship_adnca(rec_dir, adnca, original_file_path)

  # 2. Figure settings JSON
  tryCatch({
    settings_export <- list(
      schema_version = RECORD_SCHEMA_VERSION,
      app_version    = tryCatch(get("APP_VERSION", envir = globalenv()), error = function(e) "?"),
      r_version      = R.version.string,
      timestamp      = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
      analyst        = analyst,
      study_name     = study_name,
      analysis_type  = "Figure / Visualization",
      input_file     = original_file_name,
      uploaded_file_name = uploaded_name,
      data_sha256    = file_hash,
      pipeline_sha256 = pipeline_sha256,
      read_args      = if (is.null(read_args)) list() else read_args,
      column_mapping = col_map,
      blq_rule       = blq_rule,
      exclusions     = as_exclusions(viz_settings$exclusions),
      lloq           = lloq,
      visualization  = viz_settings,
      packages = list(
        ggplot2 = tryCatch(as.character(packageVersion("ggplot2")), error = function(e) "?"),
        dplyr   = tryCatch(as.character(packageVersion("dplyr")), error = function(e) "?")
      )
    )
    settings_export <- c(settings_export, shipped_adnca$json)
    .write_json(settings_export, file.path(rec_dir, "figure_settings.json"))
  }, error = function(e) warning("Could not create figure settings JSON: ", e$message))

  # 3. Reproducibility R script
  tryCatch({
    script <- generate_viz_script(viz_settings, col_map)
    writeLines(script, file.path(rec_dir, "reproduce_figure.R"))
  }, error = function(e) warning("Could not create figure R script: ", e$message))

  # 4. Integrity manifest (source data, figure settings, figure, pipeline code)
  tryCatch({
    write_integrity_manifest(rec_dir, c(list(
      "Source data"     = file.path(rec_dir, original_file_name),
      "Figure settings" = file.path(rec_dir, "figure_settings.json"),
      "Figure"          = file.path(rec_dir, paste0("figure.", fmt)),
      "Pipeline code"   = file.path(rec_dir, "nca_pipeline.R"),
      "Reproduction script" = file.path(rec_dir, "reproduce_figure.R")
    ), shipped_adnca$manifest))
  }, error = function(e) warning("Could not create integrity file: ", e$message))

  # 5. Rebuild the figure now, so the user knows before download that it works
  verdict <- run_reproduction_check(rec_dir, "reproduce_figure.R", outputs = character(0),
                                    figure = paste0("reproduced_figure.", fmt))

  # 5. Provenance HTML
  tryCatch({
    html <- generate_viz_html(viz_settings, col_map, original_file_name,
                              file_hash, analyst, study_name, n_subjects, n_obs, data_source = data_source,
                              uploaded_name = uploaded_name)
    writeLines(html, file.path(rec_dir, "figure_provenance.html"))
  }, error = function(e) warning("Could not create provenance HTML: ", e$message))

  zip_record_dir(rec_dir, output_path)
  attr(output_path, "reproduction") <- verdict
  invisible(output_path)
}


# ============================================================================
# Reproduction scripts
# ============================================================================
# Every record ships nca_pipeline.R (an exact copy of R/pipeline.R) and a
# settings JSON. The scripts below contain no analysis logic of their own:
# they verify hashes, source the pipeline and call the same functions the
# app called, with the recorded settings. There is therefore nothing to
# transcribe and nothing that can drift from the app.

.script_header <- function(title, what, script_name) {
  paste0(
'# ============================================================================
# ', title, '
# ============================================================================
# Generated by NCA Assistant ', tryCatch(get("APP_VERSION", envir = globalenv()), error = function(e) ""),
' on ', format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"), '
#
# ', what, '
# All analysis code is in nca_pipeline.R, the app\'s own pipeline, shipped
# with this record; all settings are read from the JSON file.
#
# To run: unzip the record, set the working directory to that folder, then
#   source("', script_name, '")
# ============================================================================
')
}

#' The part of the batch and bioequivalence reproduction scripts that reads
#' the data and reruns the NCA (shared, so the two scripts cannot differ)
.nca_script_prefix <- function() r"---(
for (pkg in c("NonCompart", "jsonlite", "digest", "readxl")) {
  if (!requireNamespace(pkg, quietly = TRUE))
    stop("Required package '", pkg, "' is not installed.", call. = FALSE)
}
library(NonCompart)

rec <- jsonlite::fromJSON("analysis_settings.json", simplifyDataFrame = FALSE)

# 1. Integrity: the pipeline code and the data file must be the ones analysed
integrity <- c("Pipeline code" = if (identical(digest::digest(file = "nca_pipeline.R", algo = "sha256"),
                                             rec$pipeline_sha256)) "MATCH" else "MISMATCH")
cat("Pipeline code:", integrity[["Pipeline code"]], "\n")
source("nca_pipeline.R")
integrity[["Data file"]] <- verify_file_hash(rec$input_file, rec$data_sha256, "Data file")
verify_versions(rec)

# 2. Read and prepare the data exactly as the app did
if (identical(rec$door, "adnca")) {
  # CDISC ADNCA import: convert again with the recorded choices (adnca_import.R)
  integrity[["ADNCA import code"]] <- if (identical(digest::digest(file = "adnca_import.R", algo = "sha256"),
                                                  rec$adnca_import_sha256)) "MATCH" else "MISMATCH"
  cat("ADNCA import code:", integrity[["ADNCA import code"]], "\n")
  source("adnca_import.R")
}
inp <- read_record_input(rec)
ds  <- prepare_pk_dataset(inp$raw, rec$column_mapping,
                          list(lloq = rec$lloq, blq_rule = rec$blq_rule, read_args = inp$read_args,
                               exclusions = rec$exclusions))

# 3. NCA with the recorded settings and half-life overrides
nca_st <- record_nca_settings(rec, ds$data, ds$col_map)
result <- run_nca(ds$data, ds$col_map, nca_st,
                  lz_overrides = rec$lz_overrides)
if (isTRUE(rec$dose_normalised) && !is.null(result)) {
  result <- add_dose_normalized(as.data.frame(result), nca_st$dose)
}
write.csv(result, "reproduced_results.csv", row.names = FALSE)
cat("Profiles analysed:", nrow(result), "\n")
)---"

#' Reproduction script for batch NCA records
generate_nca_script <- function() {
  paste0(.script_header("NCA Analysis Reproducibility Script",
                        "Re-runs the NCA and compares every parameter with the app's results.",
                        "reproduce_analysis.R"), .nca_script_prefix(), r"---(
# 4. Compare with the app's results shipped in this record
compare_with_reference(result, "app_results_reference.csv", integrity = integrity)
)---")
}


#' Reproduction script for bioequivalence records
#'
#' The NCA part is the same as in generate_nca_script(). Then it calls
#' run_be_analysis(), the function the app called, with the recorded settings,
#' and compares the table with the app's. The last line is the verdict of both.
generate_be_script <- function() {
  paste0(.script_header("Bioequivalence Reproducibility Script",
                        "Re-runs the NCA and the bioequivalence analysis and compares both with the app's results.",
                        "reproduce_analysis.R"), .nca_script_prefix(), r"---(
for (pkg in c("nlme", "PowerTOST")) {
  if (!requireNamespace(pkg, quietly = TRUE))
    stop("Required package '", pkg, "' is not installed.", call. = FALSE)
}

# 4. Compare the NCA with the app's results shipped in this record
nca_verdict <- compare_with_reference(result, "app_results_reference.csv", integrity = integrity)

# 5. The bioequivalence code must be the code the app ran
for (f in c("utils.R", "designs.R", "be_analysis.R", "be_scaled.R")) {
  nm <- paste0("BE code (", f, ")")
  integrity[[nm]] <- if (identical(digest::digest(file = f, algo = "sha256"), rec$be_code_sha256[[f]])) "MATCH" else "MISMATCH"
  cat(nm, ": ", integrity[[nm]], "\n", sep = "")
  source(f)
}

# 6. Run the bioequivalence analysis with the recorded settings: the app's own function
has_excl <- nrow(active_exclusions(rec$exclusions)) > 0
ds_all <- if (has_excl) prepare_pk_dataset(inp$raw, rec$column_mapping,
                                           list(lloq = rec$lloq, blq_rule = rec$blq_rule, read_args = inp$read_args)) else NULL
nca_settings <- record_nca_settings(rec, ds$data, ds$col_map)
nca_settings$dose_source <- rec$dose_source
be_run <- tryCatch(
  run_be_analysis(result, ds$data, ds$col_map, be_inputs_from_record(rec), nca_settings,
                  detected_design = ds$design, exclusions = as_exclusions(rec$exclusions),
                  data_unexcluded = if (has_excl) ds_all$data else NULL, lz_overrides = rec$lz_overrides),
  error = function(e) { cat("The bioequivalence analysis failed:", conditionMessage(e), "\n"); NULL })

# 7. Compare with the app's bioequivalence results shipped in this record
if (is.null(be_run) || !is.null(be_run$stop)) {
  if (!is.null(be_run)) cat("The bioequivalence analysis stopped:", be_run$stop$text, "\n")
  be_verdict <- "FAILED"
} else {
  be_table <- be_reference_table(be_run$result$ci_table, be_run$raw$main)
  write.csv(be_table, "reproduced_be_results.csv", row.names = FALSE)
  be_verdict <- compare_be_with_reference(be_table, "app_be_reference.csv", integrity = integrity)
  if (!is.null(be_run$result$sensitivity) || file.exists("app_be_sensitivity_reference.csv")) {
    sens_table <- if (is.null(be_run$result$sensitivity)) NULL else
      be_reference_table(be_run$result$sensitivity, be_run$raw$sensitivity)
    be_verdict <- combine_verdicts(be_verdict, compare_be_with_reference(
      sens_table, "app_be_sensitivity_reference.csv", integrity = integrity, label = "BE sensitivity result"))
  }
}
cat("Result: ", combine_verdicts(nca_verdict, be_verdict), "\n", sep = "")
)---")
}

#' Reproduction script for single-subject NCA records
generate_single_nca_script <- function() {
  paste0(.script_header("Single-Subject NCA Reproducibility Script",
                        "Re-runs the single-profile NCA and compares it with the app's result.",
                        "reproduce_analysis.R"), r"---(
for (pkg in c("NonCompart", "jsonlite", "digest", "readxl")) {
  if (!requireNamespace(pkg, quietly = TRUE))
    stop("Required package '", pkg, "' is not installed.", call. = FALSE)
}
library(NonCompart)

rec <- jsonlite::fromJSON("analysis_settings.json", simplifyDataFrame = FALSE)

integrity <- c("Pipeline code" = if (identical(digest::digest(file = "nca_pipeline.R", algo = "sha256"),
                                             rec$pipeline_sha256)) "MATCH" else "MISMATCH")
cat("Pipeline code:", integrity[["Pipeline code"]], "\n")
source("nca_pipeline.R")
integrity[["Data file"]] <- verify_file_hash(rec$input_file, rec$data_sha256, "Data file")
verify_versions(rec)

# The profile: from the uploaded file (prepared as in the app) or manual entry
if (identical(rec$data_source, "uploaded_file")) {
  if (identical(rec$door, "adnca")) {
    integrity[["ADNCA import code"]] <- if (identical(digest::digest(file = "adnca_import.R", algo = "sha256"),
                                                    rec$adnca_import_sha256)) "MATCH" else "MISMATCH"
    cat("ADNCA import code:", integrity[["ADNCA import code"]], "\n")
    source("adnca_import.R")
  }
  inp  <- read_record_input(rec)
  ds   <- prepare_pk_dataset(inp$raw, rec$column_mapping,
                             list(lloq = rec$lloq, blq_rule = rec$blq_rule, read_args = inp$read_args,
                                  exclusions = rec$exclusions))
  rows <- profile_data_rows(ds$data, ds$col_map, rec$subject)
  time <- ds$data[[ds$col_map$time]][rows]
  conc <- ds$data[[ds$col_map$conc]][rows]
  is_blq <- if (BLQ_FLAG_COLUMN %in% names(ds$data)) ds$data[[BLQ_FLAG_COLUMN]][rows] else NULL
} else {
  manual <- read.csv(rec$input_file)
  time <- manual$Time
  conc <- manual$Concentration
  is_blq <- if ("Is_BLQ" %in% names(manual)) as.logical(manual$Is_BLQ) else NULL
}
time <- suppressWarnings(as.numeric(as.character(time)))
conc <- suppressWarnings(as.numeric(as.character(conc)))
ord <- order(time)
time <- time[ord]
conc <- conc[ord]
if (!is.null(is_blq)) is_blq <- is_blq[ord]
cat("Profile:", rec$subject, "-", length(time), "time points\n")

settings <- list(admin_route = rec$admin_route, analyte_role = if (is.null(rec$analyte_role)) "parent" else rec$analyte_role,
                 dose = rec$dose, infusion_duration = rec$infusion_dur,
                 is_steady_state = isTRUE(rec$steady_state), tau = rec$tau, ctau_window = rec$ctau_window, dose_unit = rec$dose_unit,
                 time_unit = rec$time_unit, conc_unit = rec$conc_unit,
                 trap_method = rec$trap_method, mw = rec$mw,
                 r2adj_threshold = rec$r2adj_threshold, lz_rules = rec$lz_rules,
                 partial_aucs = partial_auc_spec(rec$partial_aucs),
                 partial_auc_blq_fraction = rec$partial_auc_blq_fraction)
time_used <- if (length(rec$lz_overrides) > 0) rec$lz_overrides[[1]]$time_used else NULL
result <- run_single_nca(time, conc, settings, time_used = time_used, is_blq = is_blq)
write.csv(data.frame(Parameter = names(result), Value = as.character(result)),
          "reproduced_results.csv", row.names = FALSE)

compare_with_reference(result, "app_results_reference.csv", integrity = integrity)
)---")
}

#' Run a record's reproduction script and store the outcome in the record
#'
#' Executed at export time so the user learns before download whether the
#' record reproduces. The script runs in a separate R process, in the record
#' folder, without changing the parent R process's working directory; its output
#' is written to reproduction_check.txt and its own output files are removed again.
#'
#' @return verdict: "MATCH", "CLOSE", "DIFFERENT", "NOT COMPARED",
#'   "FIGURE CREATED" or "FAILED"
run_reproduction_check <- function(rec_dir, script, outputs = "reproduced_results.csv",
                                   figure = NULL) {
  rscript <- file.path(R.home("bin"), "Rscript")
  out <- tryCatch({
    rec_abs <- normalizePath(rec_dir, winslash = "/", mustWork = TRUE)
    suppressWarnings(system2(
      rscript,
      c("-e", shQuote("a <- commandArgs(TRUE); setwd(a[1]); source(a[2])"),
        shQuote(rec_abs), shQuote(script)),
      stdout = TRUE, stderr = TRUE, timeout = 300
    ))
  }, error = function(e) paste("Could not run the script:", conditionMessage(e)))
  verdict <- if (!is.null(figure)) {
    if (file.exists(file.path(rec_dir, figure))) "FIGURE CREATED" else "FAILED"
  } else {
    v <- regmatches(out, regexpr("(?<=^Result: )[A-Z ]+", out, perl = TRUE))
    if (length(v) > 0) trimws(tail(v, 1)) else "FAILED"
  }
  lines <- c("Reproduction check", "==================", "",
             paste0("Performed: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
                    ", by the app at export, running ", script, " in a separate R process."),
             paste0("Result: ", verdict), "",
             "This shows that the record reproduces the analysis with the shipped pipeline",
             "code and the recorded settings. It demonstrates reproducibility, not",
             "independent verification: the same algorithms and packages are re-executed.", "",
             "Script output:", "--------------", out)
  writeLines(lines, file.path(rec_dir, "reproduction_check.txt"))
  unlink(file.path(rec_dir, c(outputs, figure)))
  verdict
}

#' What the record says when it holds a rewritten copy instead of the upload
#'
#' Its name and SHA-256 differ from the uploaded file's, so a reader must be
#' told; the record states it in settings and in its Checks.
fallback_copy_note <- function(uploaded_name) {
  paste0("The uploaded file (", basename(uploaded_name), ") was no longer available when the record was ",
         "made, so the record holds the table as the app read it, written as CSV. Its name and SHA-256 differ ",
         "from the uploaded file's: keep the original source file with the record.")
}

#' Path for a fallback copy of the uploaded data, in a folder of its own
#'
#' Delete the folder (dirname of the path) once the record is built.
fallback_copy_path <- function(file_name) {
  d <- tempfile("upload_copy_"); dir.create(d)
  # The copy is a CSV (write_record_fallback), so it gets a .csv name: an
  # .xlsx name would make the reproduction read it as Excel
  file.path(d, paste0(tools::file_path_sans_ext(basename(file_name)), ".csv"))
}

#' Write the uploaded table when the original upload file is no longer available
#'
#' The copy is a standard CSV (comma separator, point decimal mark). When the
#' upload used a decimal comma, decimal-comma numbers stored as text are
#' rewritten with a point first, so the copy reads back to the same values.
#' @return read arguments for the copy (always the defaults)
write_record_fallback <- function(raw, path, read_args = list()) {
  if (identical(read_args$dec, ",")) {
    for (cc in names(raw)) {
      v <- normalise_decimal_comma(raw[[cc]], ",")
      # A value the pipeline refuses (a decimal point) is copied unchanged
      if (is.character(v)) v[is.na(v)] <- as.character(raw[[cc]])[is.na(v)]
      raw[[cc]] <- v
    }
  }
  utils::write.csv(raw, path, row.names = FALSE)
  list()
}

#' Add the Checks and Exclusions sheets of a record to its workbook
.add_checks_and_exclusions <- function(wb, checks, exclusions) {
  if (!is.null(checks)) {
    openxlsx::addWorksheet(wb, "Checks")
    openxlsx::writeData(wb, "Checks", if (nrow(checks) > 0) checks else
      data.frame(Source = "", Severity = "", Message = "No data quality findings and no notes from the analysis.",
                 Detail = ""))
  }
  ex_sheet <- exclusion_sheet(exclusions)
  if (!is.null(ex_sheet)) {
    openxlsx::addWorksheet(wb, "Exclusions")
    openxlsx::writeData(wb, "Exclusions", ex_sheet)
  }
}

#' Copy the pipeline code into a record folder as nca_pipeline.R
#' @return SHA-256 of the copy
.ship_pipeline <- function(rec_dir) {
  src <- "R/pipeline.R"
  if (!file.exists(src)) stop("R/pipeline.R not found; the record cannot be made reproducible.")
  file.copy(src, file.path(rec_dir, "nca_pipeline.R"), overwrite = TRUE)
  sha256_or_na(file.path(rec_dir, "nca_pipeline.R"))
}

#' Copy the code of the bioequivalence run into a record folder
#'
#' The files run_be_analysis() needs, each an exact copy, with their SHA-256 so
#' the script can refuse code that is not the code the app ran.
#' @return list(sha256 = named list of hashes, manifest = entries for the integrity file)
.ship_be_code <- function(rec_dir) {
  files <- c("be_analysis.R", "be_scaled.R", "designs.R", "utils.R")
  src <- file.path("R", files)
  if (!all(file.exists(src))) stop("The BE code files in R/ were not found; the record cannot be made reproducible.")
  file.copy(src, file.path(rec_dir, files), overwrite = TRUE)
  paths <- file.path(rec_dir, files)
  list(sha256 = as.list(stats::setNames(vapply(paths, sha256_or_na, ""), files)),
       manifest = as.list(stats::setNames(paths, paste0("BE code (", files, ")"))))
}

#' Ship the ADNCA import with a record: code, choices and conversion log
#'
#' @param adnca list(options, notes, sources, lloq) from the app's ADNCA upload,
#'   or NULL for a flat upload
#' @return list of JSON fields (door, adnca, adnca_import_sha256) and the
#'   manifest entries to add
.ship_adnca <- function(rec_dir, adnca, input_path) {
  if (is.null(adnca)) return(list(json = list(door = "flat"), manifest = list()))
  src <- "R/adnca_import.R"
  if (!file.exists(src)) stop("R/adnca_import.R not found; the ADNCA import cannot be reproduced.")
  file.copy(src, file.path(rec_dir, "adnca_import.R"), overwrite = TRUE)
  log_path <- file.path(rec_dir, "adnca_conversion_log.txt")
  writeLines(adnca_log_lines(adnca, input_path, adnca$n_records), log_path)
  list(json = list(door = "adnca", adnca = adnca$options,
                   adnca_import_sha256 = sha256_or_na(file.path(rec_dir, "adnca_import.R"))),
       manifest = list("ADNCA import code" = file.path(rec_dir, "adnca_import.R"),
                       "ADNCA conversion log" = log_path))
}

#' Add a sheet with the official CDISC code and name of each parameter
#'
#' The first rows state the Controlled Terminology release used and that this
#' is a code lookup, not an SDTM PP dataset.
add_cdisc_code_sheet <- function(wb, params, admin_route, is_ss, sheet = "CDISC_Parameter_Codes") {
  codes <- cdisc_pk_codes(params, admin_route, is_ss)
  openxlsx::addWorksheet(wb, sheet)
  openxlsx::writeData(wb, sheet, cdisc_ct_statement(), startRow = 1)
  openxlsx::writeData(wb, sheet, paste("Code lookup only: these results are not an SDTM PP dataset and",
                                       "no claim of conformance to CDISC standards is made. Units are the",
                                       "app's labels, not CDISC PKUNIT terms."), startRow = 2)
  openxlsx::writeData(wb, sheet, codes, startRow = 4)
  invisible(codes)
}

#' The pinned CDISC release, for settings JSON
.cdisc_json <- function() {
  r <- cdisc_ct_release()
  r[c("Standard", "Release", "Codelists", "Source", "Source_SHA256")]
}

#' Write a settings JSON; digits = NA keeps full precision (doses, LLOQ,
#' half-life override times), which the reproduction needs
.write_json <- function(x, path) {
  writeLines(jsonlite::toJSON(x, pretty = TRUE, auto_unbox = TRUE, digits = NA, null = "null"), path)
}

#' Generate a standalone static R script that reproduces a Visualize-tab figure
#'
#' Rebuilds the concentration-time figure with ggplot2 from the original data
#' file, processed by the shipped copy of the app's pipeline (nca_pipeline.R)
#' with all settings read at runtime from figure_settings.json (no user strings
#' or column names are interpolated into R code).
#'
#' @param viz_settings Kept for API compatibility; settings are read from JSON
#' @param col_map Kept for API compatibility; column mapping is read from JSON
#' @return Character string containing the complete static R script
generate_viz_script <- function(viz_settings = list(), col_map = list()) {
  paste0(.script_header("Figure Reproducibility Script",
                        "Re-builds the concentration-time figure from figure_settings.json and the original data file.",
                        "reproduce_figure.R"), r"---(
`%||%` <- function(x, y) {
  if (!is.null(x) && length(x) > 0 && !is.na(x[1])) x else y
}

palette_colours <- function(n, palette_name) {
  base_cols <- switch(as.character(palette_name %||% "default"),
    "okabe" = c("#E69F00", "#56B4E9", "#009E73", "#F0E442",
                "#0072B2", "#D55E00", "#CC79A7", "#000000"),
    "gray"  = return(grDevices::gray.colors(max(n, 2L), start = 0.15, end = 0.70)),
    c("#2C3E50", "#E74C3C", "#3498DB", "#18BC9C",
      "#F39C12", "#8E44AD", "#1ABC9C", "#E67E22")
  )
  if (n <= length(base_cols)) base_cols[seq_len(n)] else grDevices::colorRampPalette(base_cols)(n)
}

# --- Step 1: Packages -------------------------------------------------------
for (pkg in c("ggplot2", "dplyr", "jsonlite", "digest", "readxl")) {
  if (!requireNamespace(pkg, quietly = TRUE))
    stop("Required package '", pkg, "' is not installed.", call. = FALSE)
}

# --- Step 2: Read and process the data with the app's own pipeline ----------
rec <- jsonlite::fromJSON("figure_settings.json", simplifyDataFrame = FALSE)
cat("Pipeline code:", if (identical(digest::digest(file = "nca_pipeline.R", algo = "sha256"),
                                    rec$pipeline_sha256)) "MATCH" else "MISMATCH", "\n")
source("nca_pipeline.R")
verify_file_hash(rec$input_file, rec$data_sha256, "Data file")
verify_versions(rec)
if (identical(rec$door, "adnca")) {
  cat("ADNCA import code:", if (identical(digest::digest(file = "adnca_import.R", algo = "sha256"),
                                        rec$adnca_import_sha256)) "MATCH" else "MISMATCH", "\n")
  source("adnca_import.R")
}
inp <- read_record_input(rec)
ds  <- prepare_pk_dataset(inp$raw, rec$column_mapping,
                          list(lloq = rec$lloq, blq_rule = rec$blq_rule, read_args = inp$read_args,
                               exclusions = rec$exclusions))

vs <- rec$visualization %||% list()
cm <- ds$col_map
fmt_raw <- tolower(trimws(as.character(vs$export_format %||% "png")[1]))
fmt <- if (fmt_raw %in% c("png", "pdf", "svg")) fmt_raw else
  stop("Unsupported figure export format: ", fmt_raw, call. = FALSE)
if (identical(fmt, "svg") && !requireNamespace("svglite", quietly = TRUE))
  stop("Required package 'svglite' is not installed.", call. = FALSE)

plot_type     <- as.character(vs$plot_type %||% "spaghetti")[1]
eff_plot      <- if (identical(plot_type, "both")) as.character(vs$export_which %||% "spaghetti")[1] else plot_type
if (!eff_plot %in% c("spaghetti", "summary")) eff_plot <- "spaghetti"
y_scale       <- if (identical(vs$y_scale, "log")) "log" else "linear"
color_by      <- as.character(vs$color_by %||% "subject")[1]
summary_st    <- if (identical(vs$summary_statistic, "arithmean")) "arithmean" else "geomean"
do_norm       <- isTRUE(vs$dose_normalized)
palette_name  <- as.character(vs$colour_palette %||% "default")[1]
theme_name    <- as.character(vs$theme %||% "bw")[1]
base_sz_raw   <- suppressWarnings(as.integer(vs$base_size %||% 11L)[1])
base_sz       <- if (is.na(base_sz_raw)) 11L else max(8L, min(18L, base_sz_raw))
w_raw         <- suppressWarnings(as.numeric(vs$figure_width_in %||% 7)[1])
h_raw         <- suppressWarnings(as.numeric(vs$figure_height_in %||% 5)[1])
dpi_raw       <- suppressWarnings(as.numeric(vs$dpi %||% 300)[1])
width_in      <- if (is.na(w_raw)) 7 else min(20, max(2, w_raw))
height_in     <- if (is.na(h_raw)) 5 else min(20, max(2, h_raw))
dpi           <- as.integer(if (is.na(dpi_raw)) 300L else min(600, max(72, round(dpi_raw))))
x_lab         <- if (nzchar(as.character(vs$x_label %||% "")[1])) as.character(vs$x_label)[1] else "Time"
y_custom      <- as.character(vs$y_label %||% "")[1]
title_txt     <- as.character(vs$plot_title %||% "")[1]
x_tick_val    <- suppressWarnings(as.numeric(vs$x_tick %||% NA)[1])
show_pts_spag <- if (is.null(vs$show_points_spaghetti)) TRUE else isTRUE(vs$show_points_spaghetti)
show_pts_summ <- isTRUE(vs$show_points_summary)

has_treat <- !is.null(cm$treatment) && cm$treatment %in% names(ds$data)
has_dose  <- !is.null(cm$dose)      && cm$dose      %in% names(ds$data)

# --- Step 3: Assemble plotting frame ----------------------------------------
d <- ds$data
d$.time <- suppressWarnings(as.numeric(d[[cm$time]]))
d$.conc <- suppressWarnings(as.numeric(d[[cm$conc]]))
if (do_norm && has_dose) {
  dose_vals <- suppressWarnings(as.numeric(d[[cm$dose]]))
  dose_vals[is.na(dose_vals) | dose_vals <= 0] <- NA_real_
  d$.conc <- d$.conc / dose_vals
  y_default <- "Dose-normalised concentration (C/Dose)"
} else {
  y_default <- "Concentration"
}
y_label <- if (nzchar(y_custom)) y_custom else y_default
d <- d[!is.na(d$.time), , drop = FALSE]
# Profiles excluded by the analyst stay in the individual profiles, not in the means
d$.excl <- profile_key(d, ds$col_map)$key %in% ds$excluded$profiles

# --- Step 4: Build the figure -----------------------------------------------
if (identical(eff_plot, "summary")) {
  grp_cols <- if (has_treat) c(".time", cm$treatment) else c(".time")
  if (identical(summary_st, "geomean")) {
    # Geometric mean multiplied/divided by geometric SD (positive concentrations
    # only). A time point where more than half of the values are <= 0 is not plotted.
    summ <- d[!is.na(d$.conc) & !d$.excl, , drop = FALSE]
    summ$.pos <- summ$.conc > 0
    summ <- summ |>
      dplyr::group_by(dplyr::across(dplyr::all_of(grp_cols))) |>
      dplyr::filter(sum(.pos) >= dplyr::n() / 2, .pos) |>
      dplyr::summarise(
        .gm  = exp(mean(log(.conc))),
        .gcv = sqrt(exp(stats::var(log(.conc))) - 1) * 100,
        .y   = exp(mean(log(.conc))),
        .lo  = exp(mean(log(.conc)) - stats::sd(log(.conc))),
        .hi  = exp(mean(log(.conc)) + stats::sd(log(.conc))),
        .groups = "drop")
  } else {
    summ <- d[!is.na(d$.conc) & !d$.excl, , drop = FALSE] |>
      dplyr::group_by(dplyr::across(dplyr::all_of(grp_cols))) |>
      dplyr::summarise(
        .y  = mean(.conc),
        .lo = mean(.conc) - stats::sd(.conc),
        .hi = mean(.conc) + stats::sd(.conc),
        .groups = "drop")
  }
  if (identical(y_scale, "log")) {
    low <- !is.na(summ$.lo) & summ$.lo <= 0
    summ$.lo[low] <- summ$.y[low]
  }
  if (has_treat) {
    trt_col <- cm$treatment
    summ[[trt_col]] <- factor(summ[[trt_col]])
    cols <- palette_colours(nlevels(summ[[trt_col]]), palette_name)
    p <- ggplot2::ggplot(summ, ggplot2::aes(x = .time, y = .y,
                                            colour = .data[[trt_col]],
                                            group  = .data[[trt_col]]))
    if (show_pts_summ) {
      keep_ind <- !d$.excl & !is.na(d$.conc) &
        (if (identical(y_scale, "log") || identical(summary_st, "geomean")) d$.conc > 0 else TRUE)
      d_pos <- d[keep_ind, , drop = FALSE]
      d_pos[[trt_col]] <- factor(d_pos[[trt_col]], levels = levels(summ[[trt_col]]))
      p <- p + ggplot2::geom_point(data = d_pos,
                                   ggplot2::aes(x = .time, y = .conc, colour = .data[[trt_col]]),
                                   alpha = 0.18, size = 0.9, inherit.aes = FALSE)
    }
    p <- p +
      ggplot2::geom_errorbar(ggplot2::aes(ymin = .lo, ymax = .hi), width = 0.40, linewidth = 0.95, alpha = 0.90) +
      ggplot2::geom_line(linewidth = 1.0) +
      ggplot2::geom_point(shape = 21, size = 2.0, stroke = 1.1, fill = "white") +
      ggplot2::scale_color_manual(values = cols, name = "Treatment", guide = ggplot2::guide_legend(
        override.aes = list(shape = 22, fill = cols, colour = cols, size = 4, linetype = 0)))
  } else {
    col1 <- palette_colours(1L, palette_name)[1]
    p <- ggplot2::ggplot(summ, ggplot2::aes(x = .time, y = .y))
    if (show_pts_summ) {
      keep_ind <- !d$.excl & !is.na(d$.conc) &
        (if (identical(y_scale, "log") || identical(summary_st, "geomean")) d$.conc > 0 else TRUE)
      p <- p + ggplot2::geom_point(data = d[keep_ind, , drop = FALSE],
                                   ggplot2::aes(x = .time, y = .conc),
                                   colour = col1, alpha = 0.18, size = 0.9, inherit.aes = FALSE)
    }
    p <- p +
      ggplot2::geom_errorbar(ggplot2::aes(ymin = .lo, ymax = .hi), colour = col1, width = 0.40, linewidth = 0.95, alpha = 0.90) +
      ggplot2::geom_line(colour = col1, linewidth = 1.0) +
      ggplot2::geom_point(shape = 21, size = 2.0, stroke = 1.1, colour = col1, fill = "white")
  }
  if (!is.null(partial_auc_spec(rec$visualization$shade_partial_aucs))) {
    iv <- partial_auc_shading(rec$visualization$shade_partial_aucs, max(summ$.time, na.rm = TRUE),
                              c(summ$.lo, summ$.hi, summ$.y), log = identical(y_scale, "log"))
    if (!is.null(iv)) {
      p$layers <- c(ggplot2::annotate("rect", xmin = iv$xmin, xmax = iv$xmax, ymin = iv$ymin, ymax = iv$ymax,
                                      fill = "grey50", alpha = 0.15), p$layers)
    }
  }
  max_t_plot <- max(summ$.time, na.rm = TRUE)
} else {
  color_col <- switch(color_by,
    "subject"   = cm$subject,
    "treatment" = cm$treatment %||% cm$subject,
    "period"    = cm$period    %||% cm$subject,
    "sequence"  = cm$sequence  %||% cm$subject,
    "none"      = NULL,
    cm$subject)
  if (!is.null(color_col) && color_col %in% names(d)) {
    d$.col_grp <- factor(d[[color_col]])
    cols <- palette_colours(nlevels(d$.col_grp), palette_name)
    legend_nm <- switch(color_by,
      "subject" = "Subject", "treatment" = "Treatment",
      "period" = "Period", "sequence" = "Sequence", color_by)
    p <- ggplot2::ggplot(d, ggplot2::aes(x = .time, y = .conc,
           group = profile_group(d, ds$col_map), colour = .col_grp)) +
      ggplot2::geom_line(alpha = 0.65, linewidth = 0.55) +
      ggplot2::scale_color_manual(values = cols, name = legend_nm)
    if (show_pts_spag) p <- p + ggplot2::geom_point(alpha = 0.80, size = 1.6)
  } else {
    p <- ggplot2::ggplot(d, ggplot2::aes(x = .time, y = .conc,
           group = profile_group(d, ds$col_map))) +
      ggplot2::geom_line(colour = "#2C3E50", alpha = 0.45, linewidth = 0.55)
    if (show_pts_spag) p <- p + ggplot2::geom_point(colour = "#2C3E50", alpha = 0.70, size = 1.6)
  }
  max_t_plot <- max(d$.time, na.rm = TRUE)
}

p <- p + ggplot2::labs(x = x_lab, y = y_label,
                       title = if (nzchar(title_txt)) title_txt else NULL,
                       caption = if (!identical(eff_plot, "summary")) NULL else
                         if (identical(summary_st, "geomean")) "Error bars: geometric mean \u00d7\u00f7 geometric SD" else
                           "Error bars: mean \u00b1 SD")
if (identical(y_scale, "log")) p <- p + ggplot2::scale_y_log10()
if (!is.na(x_tick_val) && x_tick_val > 0 && is.finite(max_t_plot)) {
  p <- p + ggplot2::scale_x_continuous(breaks = seq(0, ceiling(max_t_plot / x_tick_val) * x_tick_val, by = x_tick_val))
}
p <- switch(theme_name,
  "classic" = p + ggplot2::theme_classic(base_size = base_sz),
  "minimal" = p + ggplot2::theme_minimal(base_size = base_sz),
  p + ggplot2::theme_bw(base_size = base_sz)
)

# --- Step 5: Save -----------------------------------------------------------
out_fig <- paste0("reproduced_figure.", fmt)
ref_fig <- paste0("figure.", fmt)
ggplot2::ggsave(out_fig, plot = p, device = fmt,
                width = width_in, height = height_in, dpi = dpi, units = "in")
cat("Saved ", out_fig, "\n", sep = "")
if (file.exists(ref_fig)) {
  cat("Compare ", out_fig, " with ", ref_fig, " (bundled) - they should match.\n", sep = "")
} else {
  cat("Bundled ", ref_fig, " not found alongside the script; compare against the record copy.\n", sep = "")
}
)---")
}


#' The exclusion register as a readable table for the record (NULL when empty)
exclusion_sheet <- function(x) {
  ex <- as_exclusions(x)
  if (nrow(ex) == 0) return(NULL)
  data.frame(Level = ex$level, Subject = ex$subject, Treatment = ex$treatment, Period = ex$period,
             Time = ex$time, Reason = ex$category, Detail = ex$detail,
             `Protocol section` = ex$protocol_section,
             `After bioequivalence results` = ifelse(ex$after_be, "yes", "no"),
             `By` = ex$created_by, `When (UTC)` = ex$created_utc,
             Status = ifelse(is.na(ex$restored_utc) | !nzchar(ex$restored_utc), "in force",
                             paste0("restored ", ex$restored_utc,
                                    ifelse(is.na(ex$restore_reason), "", paste0(": ", ex$restore_reason)))),
             `Loaded from a file (UTC)` = ex$imported_utc,
             check.names = FALSE, stringsAsFactors = FALSE)
}
