#!/usr/bin/env Rscript
# ============================================================================
# NCA Assistant - Setup & Launch Script
# ============================================================================
# Run this script once to install all dependencies, then launch the app.
# Usage: Rscript install_and_run.R
#    or: source("install_and_run.R") from within R/RStudio
# For a qualified installation, install the package versions the release was
# validated with (validation/renv.lock) instead of the latest CRAN versions:
#        Rscript install_and_run.R --validated
#    or: NCA_VALIDATED <- TRUE; source("install_and_run.R")
# To verify installed packages without starting the Shiny server:
#        Rscript install_and_run.R --check-only

cat("
======================================================
  Non-Compartmental Analysis Assistant
  Radboud Applied Pharmacometrics - Radboudumc
======================================================
\n")

# --- Check R version --------------------------------------------------------
if (getRversion() < "4.1.0") {
  stop("NCA Assistant requires R >= 4.1.0. You have ", getRversion())
}

# --- Required packages -------------------------------------------------------
required_packages <- c(
  # Core Shiny and session scheduling / seed isolation
  "shiny", "bslib", "htmltools", "sass", "later", "withr",
  # UI components
  "shinyWidgets", "DT", "plotly",
  # Data handling
  "readxl", "openxlsx", "dplyr", "tidyr",
  # Plotting
  "ggplot2", "scales",
  # PK analysis engines
  "NonCompart", "PowerTOST",
  # Mixed effects for BE
  "nlme",
  # Export / reproducibility
  "jsonlite", "digest",
  # Controlled mode (login, password hashing, audit trail); optional in open mode
  "shinymanager", "scrypt", "openssl", "DBI", "RSQLite"
)
optional_packages <- c(
  # Optional vector SVG figure export device
  "svglite"
)

args_trailing <- commandArgs(trailingOnly = TRUE)
check_only <- "--check-only" %in% args_trailing ||
  isTRUE(get0("NCA_CHECK_ONLY", envir = globalenv()))

# --- Validated package versions (optional) ----------------------------------
use_validated <- "--validated" %in% args_trailing ||
  isTRUE(get0("NCA_VALIDATED", envir = globalenv()))
if (use_validated && !check_only) {
  lock <- file.path("validation", "renv.lock")
  if (!file.exists(lock))
    stop("validation/renv.lock not found. Run this script from the root folder of a tagged release.")
  if (!requireNamespace("renv", quietly = TRUE))
    install.packages("renv", repos = "https://cloud.r-project.org")
  cat("Installing the validated package versions from", lock, "into", .libPaths()[1], "\n",
      "(packages already installed in other versions are replaced there).\n\n")
  renv::restore(lockfile = lock, library = .libPaths()[1])
}

# --- Install or verify packages ---------------------------------------------
cat("Checking package dependencies...\n")

installed_names <- installed.packages()[, "Package"]
missing <- required_packages[!required_packages %in% installed_names]

if (check_only) {
  if (length(missing) > 0) {
    stop("Missing required packages: ", paste(missing, collapse = ", "), call. = FALSE)
  }
  cat("All", length(required_packages), "required packages are installed.\n\n")
} else if (use_validated) {
  if (length(missing) > 0) {
    stop("Qualified restore from validation/renv.lock is incomplete; missing: ",
         paste(missing, collapse = ", "),
         "\nRefusing to install unvalidated versions from CRAN.", call. = FALSE)
  }
  cat("All", length(required_packages), "validated packages verified.\n\n")
} else {
  to_install <- c(missing, optional_packages[!optional_packages %in% installed_names])
  if (length(to_install) > 0) {
    cat("Installing", length(to_install), "package(s):\n")
    cat("  ", paste(to_install, collapse = ", "), "\n\n")
    install.packages(to_install, repos = "https://cloud.r-project.org",
                     dependencies = TRUE, quiet = FALSE)
    still_missing <- required_packages[!required_packages %in% installed.packages()[, "Package"]]
    if (length(still_missing) > 0) {
      stop("Failed to install required packages: ", paste(still_missing, collapse = ", "),
           "\nTry installing them manually.")
    }
    cat("\nAll required packages installed successfully.\n\n")
  } else {
    cat("All", length(required_packages), "required packages already installed.\n\n")
  }
}

# --- Print version info ------------------------------------------------------
# NonCompart compatibility: 0.8.0 added strict input-type checks. The app coerces
# defensively so older/newer versions both work; we flag versions below the tested
# floor so problems surface here rather than as a runtime "NCA failed".
NONCOMPART_MIN_VERSION    <- "0.7.0"
NONCOMPART_TESTED_VERSION <- "0.8.0"

cat("--- Engine Versions ---\n")
cat("R:          ", R.version.string, "\n")
nc_v <- packageVersion("NonCompart")
cat("NonCompart: ", as.character(nc_v),
    if (nc_v < package_version(NONCOMPART_MIN_VERSION)) {
      paste0("  [!] older than tested floor ", NONCOMPART_MIN_VERSION,
             " - consider: install.packages(\"NonCompart\")")
    } else if (nc_v == package_version(NONCOMPART_TESTED_VERSION)) {
      "  [validated]"
    } else {
      paste0("  [compatible; validated against ", NONCOMPART_TESTED_VERSION, "]")
    }, "\n")
cat("PowerTOST:  ", as.character(packageVersion("PowerTOST")), "\n")
cat("Shiny:      ", as.character(packageVersion("shiny")), "\n")
cat("bslib:      ", as.character(packageVersion("bslib")), "\n")
cat("\n")

if (check_only) {
  cat("Dependency check passed (--check-only).\n")
  if (!interactive()) quit(status = 0, save = "no")
} else {
  # --- Launch ----------------------------------------------------------------
  cat("Launching NCA Assistant...\n")
  cat("The app will open in your default browser.\n")
  cat("Press Ctrl+C (or Esc in RStudio) to stop the server.\n\n")

  app_dir <- if (interactive()) {
    tryCatch(
      dirname(rstudioapi::getSourceEditorContext()$path),
      error = function(e) getwd()
    )
  } else {
    args <- commandArgs(trailingOnly = FALSE)
    file_arg <- grep("--file=", args, value = TRUE)
    if (length(file_arg) > 0) {
      dirname(normalizePath(sub("--file=", "", file_arg)))
    } else {
      getwd()
    }
  }

  shiny::runApp(app_dir, launch.browser = TRUE)
}
