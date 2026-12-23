# ============================================================================
# Non-Compartmental Analysis Assistant v2.1.0
# ============================================================================
# Radboud Applied Pharmacometrics, Radboudumc, Nijmegen
# Designed by Rob ter Heine
# https://www.radboudumc.nl/en/research/research-groups/radboud-applied-pharmacometrics
#
# Copyright (C) 2026 Rob ter Heine
# This program is free software: you can redistribute it and/or modify it
# under the terms of the GNU General Public License as published by the Free
# Software Foundation, either version 3 of the License, or (at your option)
# any later version. It is distributed WITHOUT ANY WARRANTY; see the GNU
# General Public License (file LICENSE) for details.
#
# 6 workflow paths:
#   1. Plan a Study (Power & Sample Size)
#   2. Upload & Check Data
#   3. Visualize Data (NEW in v1.2)
#   4. Analyze One Subject at a Time (Single-Subject NCA)
#   5. Analyze All Subjects (Batch NCA)
#   6. Bioequivalence Testing
# ============================================================================

APP_VERSION <- "2.1.0"
APP_NAME    <- "Non-Compartmental Analysis Assistant"

# Mirror APP_VERSION into the global environment. When RStudio runs a single-file
# app via runApp(), app.R is evaluated in its own environment, so APP_VERSION is
# NOT in globalenv — but the record/export helpers (sourced into globalenv) look
# it up there. This makes the version resolve correctly in the analysis-record
# HTML summary and settings JSON instead of falling back to a placeholder.
assign("APP_VERSION", APP_VERSION, envir = globalenv())

# Allow uploads up to 50 MB (Shiny default is 5 MB)
options(shiny.maxRequestSize = 50 * 1024^2)

library(shiny)
library(bslib)
library(NonCompart)
library(PowerTOST)
library(plotly)
library(DT)
library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(shinyWidgets)
library(htmltools)
library(openxlsx)
library(nlme)

# --- Source all modules ------------------------------------------------------
source("R/pipeline.R")
source("R/adnca_import.R")
# Fingerprint of the pipeline code, recorded with every dataset and record
PIPELINE_SHA256 <- if (requireNamespace("digest", quietly = TRUE))
  digest::digest(file = "R/pipeline.R", algo = "sha256") else NA_character_
# Modules are sourced into the global environment (see APP_VERSION above)
assign("PIPELINE_SHA256", PIPELINE_SHA256, envir = globalenv())
source("R/utils.R")
source("R/cdisc_terms.R")
source("R/nca_helpers.R")
source("R/interlocks.R")
source("R/data_quality.R")
source("R/export_record.R")
source("R/designs.R")
source("R/be_analysis.R")
source("R/be_scaled.R")
source("R/help_system.R")
source("R/mod_partial_auc.R")
source("R/mod_lz_rules.R")
source("R/mod_exclusions.R")
source("R/mod_data_upload.R")
source("R/mod_path_power.R")
source("R/mod_path_data.R")
source("R/mod_path_single_nca.R")
source("R/mod_path_multi_nca.R")
source("R/mod_path_be.R")
source("R/mod_path_viz.R")
source("R/mod_data_guide.R")
source("R/mod_methods.R")
# Controlled mode (audit trail, login, signatures): no-ops unless NCA_GXP_DIR is set
source("R/gxp_audit.R")
source("R/gxp_access.R")
source("R/gxp_sign.R")
gxp_check_startup()

# --- Theme -------------------------------------------------------------------
# Colours chosen for at least 4.5:1 contrast with white text (WCAG AA)
pharma_theme <- bs_theme(
  version    = 5,
  bootswatch = "flatly",
  primary    = "#2C3E50",
  secondary  = "#5F6B6D",
  success    = "#0E7C66",
  info       = "#1F6FAE",
  warning    = "#A85B00",
  danger     = "#C0392B",
  # The fonts are served from www/fonts (ui below), not downloaded from Google:
  # an offline server could not build the theme, and browsers contact no one
  base_font  = c("Source Sans Pro", "sans-serif"),
  heading_font = c("Source Sans Pro", "sans-serif"),
  code_font  = c("Fira Code", "monospace"),
  "navbar-bg" = "#2C3E50",
  font_scale = 0.95
)

# --- UI ----------------------------------------------------------------------
ui <- page_fluid(
  title = "NCA Assistant",
  lang  = "en",
  theme = pharma_theme,
  tags$head(tags$link(rel = "stylesheet", href = "fonts/source-sans-pro/font.css"),
            tags$link(rel = "stylesheet", href = "fonts/fira-code/font.css"),
            # Header on a phone: the buttons wrap onto a second line instead of
            # widening the page (www/custom.css is not linked into the app)
            tags$style(HTML(paste(
              "nav.navbar > .container-fluid { flex-wrap: wrap; row-gap: 6px; }",
              "nav.navbar > .container-fluid > .d-flex { flex-wrap: wrap; row-gap: 6px; }",
              "@media (max-width: 576px) { nav.navbar > .container-fluid > .d-flex .btn.ms-2,",
              "nav.navbar > .container-fluid > .d-flex .btn.ms-3 { margin-left: 0 !important; margin-right: 6px; } }")))),
  if (gxp_enabled()) tags$script(src = "gxp_activity.js", `data-timeout` = GXP_TIMEOUT_MIN),
  
  # Global header
  tags$nav(
    class = "navbar navbar-dark bg-primary px-3 py-2 mb-0",
    tags$div(
      class = "container-fluid",
      tags$a(
        class = "navbar-brand d-flex align-items-center",
        href = "#", onclick = "Shiny.setInputValue('nav_path', 'home', {priority: 'event'}); return false;",
        tags$img(src = "logo.svg", height = "26px", class = "me-2"),
        tags$span("NCA Assistant", style = "font-weight: 700;")
      ),
      tags$div(
        class = "d-flex align-items-center",
        uiOutput("global_data_badge"),
        tags$a(
          href = "#",
          onclick = "Shiny.setInputValue('nav_path', 'methods', {priority: 'event'}); return false;",
          class = "btn btn-outline-light btn-sm ms-3",
          style = "font-size: 0.7rem; padding: 2px 8px; color: #fff;",
          icon("flask-vial", class = "me-1"), "Statistical Methods"
        ),
        tags$a(
          href = "#",
          onclick = "Shiny.setInputValue('nav_path', 'guide', {priority: 'event'}); return false;",
          class = "btn btn-outline-light btn-sm ms-2",
          style = "font-size: 0.7rem; padding: 2px 8px;",
          icon("book-open", class = "me-1"), "Data Guide"
        ),
        tags$a(
          href = "#",
          onclick = "Shiny.setInputValue('nav_path', 'about', {priority: 'event'}); return false;",
          class = "btn btn-outline-light btn-sm ms-2",
          style = "font-size: 0.7rem; padding: 2px 8px;",
          icon("circle-info", class = "me-1"), "About"
        ),
        tags$a(
          href = "NCA_Assistant_User_Manual_v2.1.pdf",
          target = "_blank",
          class = "btn btn-outline-light btn-sm ms-2",
          style = "font-size: 0.7rem; padding: 2px 8px;",
          icon("file-pdf", class = "me-1"), "User Manual"
        ),
        if (gxp_enabled()) uiOutput("gxp_header", inline = TRUE),
        tags$span(class = "text-light ms-2", style = "font-size: 0.7rem;",
                  paste0("v", APP_VERSION))
      )
    )
  ),
  
  # Back-to-home breadcrumb (hidden on home page)
  uiOutput("breadcrumb"),
  
  # Popover initialization
  help_init_js(),
  # Shiny's notification panel is not a live region (and is removed when
  # empty), so each notification's text is copied into these two: screen
  # readers announce errors at once and other notifications politely
  tags$div(id = "nca-live-polite", class = "visually-hidden", role = "status", `aria-live` = "polite"),
  tags$div(id = "nca-live-assertive", class = "visually-hidden", role = "alert", `aria-live` = "assertive"),
  tags$script(HTML("
    new MutationObserver(function(ms) { ms.forEach(function(m) { m.addedNodes.forEach(function(n) {
      if (n.nodeType !== 1 || !n.classList.contains('shiny-notification')) return;
      setTimeout(function() {
        var t = n.querySelector('.shiny-notification-content');
        var l = document.getElementById(n.classList.contains('shiny-notification-error') ? 'nca-live-assertive' : 'nca-live-polite');
        if (!t || !l) return;
        l.textContent = '';
        setTimeout(function() { l.textContent = t.textContent.trim(); }, 50);
      }, 50);
    }); }); }).observe(document.body, { childList: true, subtree: true });")),
  
  # Main content area. Every path is built once and shown or hidden, so the
  # inputs of a path keep their values when the user leaves it and comes
  # back (a rebuilt path came back with default settings next to old results).
  navset_hidden(
    id = "main_nav",
    nav_panel_hidden("home", uiOutput("hub_page")),
    nav_panel_hidden("power", path_power_ui("path_power")),
    nav_panel_hidden("data", path_data_ui("path_data")),
    nav_panel_hidden("viz", path_viz_ui("path_viz")),
    nav_panel_hidden("single_nca", path_single_nca_ui("path_single_nca")),
    nav_panel_hidden("multi_nca", path_multi_nca_ui("path_multi_nca")),
    nav_panel_hidden("be", path_be_ui("path_be")),
    nav_panel_hidden("about", uiOutput("about_page")),
    nav_panel_hidden("guide", data_guide_ui()),
    nav_panel_hidden("methods", methods_ui()),
    if (gxp_enabled()) nav_panel_hidden("records", uiOutput("gxp_records_page")),
    if (gxp_enabled()) nav_panel_hidden("audit", uiOutput("gxp_audit_page"))
  )
)

# --- Server ------------------------------------------------------------------
server <- function(input, output, session) {
  
  # === GLOBAL STATE ==========================================================
  # Shared across all paths
  shared <- reactiveValues(
    # Navigation
    current_path = "home",
    
    # Data (shared gateway)
    raw_data     = NULL,
    pk_data      = NULL,
    col_map      = NULL,
    study_info   = NULL,
    qc_result    = NULL,
    data_ready   = FALSE,
    
    # NCA results (from batch or single-subject)
    nca_results  = NULL,
    nca_settings = NULL,
    # Partial AUC intervals of the last analysis (shaded in Visualize Data)
    partial_aucs = NULL,

    # BE results
    be_results   = NULL,
    
    # Visualization settings (written by viz module, read by export_record)
    viz_settings = NULL,

    # Exclusions made by the analyst (R/mod_exclusions.R), the options Process
    # Data used (to prepare the data again when sample exclusions change), a
    # counter that changes only when Process Data runs, and the half-life rules
    exclusions   = NULL,
    prepare_opts = NULL,
    data_id      = 0,
    lz_rules     = NULL,
    exclusion_request = NULL
  )

  # === NCA ENGINE CHECK ======================================================
  # Detect the installed NonCompart version once per session and surface a clear
  # message for an old/missing engine, instead of a cryptic "NCA failed" later.
  local({
    nc <- noncompart_compat()
    if (nc$level %in% c("warn", "error")) {
      showNotification(
        tagList(icon("triangle-exclamation"), " ", nc$message),
        type = "warning", duration = NULL, id = "noncompart_compat")
    }
  })

  # === NAVIGATION ============================================================
  observeEvent(input$nav_path, {
    shared$current_path <- input$nav_path
  })
  
  # Breadcrumb / back button
  output$breadcrumb <- renderUI({
    if (shared$current_path == "home") return(NULL)
    
    path_names <- c(
      power      = "Plan a Study (Power & Sample Size)",
      data       = "Upload & Check Data",
      viz        = "Visualize Data",
      single_nca = "Analyze One Subject at a Time",
      multi_nca  = "Analyze All Subjects",
      be         = "Bioequivalence Testing",
      about      = "About & R Packages",
      guide      = "Data Preparation Guide",
      methods    = "Statistical Methods",
      records    = "Records",       # controlled mode only
      audit      = "Audit trail"    # controlled mode only
    )
    
    tags$div(
      class = "bg-light border-bottom px-3 py-2 d-flex align-items-center",
      tags$a(
        href = "#",
        onclick = "Shiny.setInputValue('nav_path', 'home', {priority: 'event'}); return false;",
        class = "text-decoration-none me-2",
        icon("house"), " Home"
      ),
      tags$span(class = "text-muted mx-2", "/"),
      tags$span(class = "fw-semibold",
                path_names[shared$current_path])
    )
  })
  
  # Global data badge
  output$global_data_badge <- renderUI({
    if (!shared$data_ready) return(NULL)
    
    n_subj <- shared$study_info$design$n_subjects
    n_obs  <- nrow(shared$pk_data)
    
    tags$span(
      class = "badge bg-success ms-2",
      style = "font-size: 0.75rem;",
      icon("database", class = "me-1"),
      paste0(n_subj, " subjects, ", n_obs, " obs")
    )
  })
  
  # === MAIN CONTENT ROUTER ===================================================
  # Home and About depend on no reactive value, so each renders once
  output$hub_page <- renderUI(hub_ui())
  output$about_page <- renderUI(about_ui())
  outputOptions(output, "hub_page", suspendWhenHidden = FALSE)
  observeEvent(shared$current_path, {
    known <- c("home", "power", "data", "viz", "single_nca", "multi_nca", "be", "about", "guide", "methods",
               if (gxp_enabled()) c("records", "audit"))
    nav_select("main_nav", if (shared$current_path %in% known) shared$current_path else "home")
  })
  
  # === HUB (HOME) UI =========================================================
  hub_ui <- function() {
    tags$div(
      class = "container-fluid py-4",
      style = "max-width: 1100px; margin: 0 auto;",
      
      # Welcome header
      tags$div(
        class = "text-center mb-4",
        style = "background: linear-gradient(135deg, #2C3E50 0%, #3498DB 100%); border-radius: 12px; padding: 2.5rem;",
        tags$h2(class = "text-white fw-bold mb-2",
                "Non-Compartmental Analysis Assistant"),
        tags$p(class = "text-white opacity-75 mb-1",
               "Pharmacokinetic analysis made accessible."),
        tags$p(class = "text-white-50 mb-0", style = "font-size: 0.8rem;",
               "Rob ter Heine, Radboud Applied Pharmacometrics"),
        tags$p(class = "text-white-50 mb-0", style = "font-size: 0.7rem;",
               "How to cite: ter Heine R. ", tags$em("AAPS J"), ". 2026;28(6):163. ",
               tags$a(href = "https://doi.org/10.1208/s12248-026-01316-w", target = "_blank",
                      class = "text-white-50", "doi:10.1208/s12248-026-01316-w"))
      ),
      if (gxp_enabled()) gxp_hub_line(),
      
      # ---- Row 1: Plan | Upload | Visualize --------------------------------
      tags$div(
        class = "row g-3 mt-2",
        
        # --- Card 1: Power & Sample Size ---
        tags$div(
          class = "col-md-4",
          tags$div(
            class = "card h-100 border-0 shadow-sm hub-card",
            style = "cursor: pointer; transition: transform 0.15s;",
            onclick = "Shiny.setInputValue('nav_path', 'power', {priority: 'event'});",
            role = "button", tabindex = "0",
            onkeydown = "if (event.key === 'Enter' || event.key === ' ') { event.preventDefault(); this.click(); }",
            tags$div(
              class = "card-body p-4",
              tags$div(
                class = "d-flex align-items-center mb-3",
                tags$div(
                  class = "rounded-circle bg-info bg-opacity-10 d-flex align-items-center justify-content-center me-3",
                  style = "width: 52px; height: 52px;",
                  icon("calculator", class = "fa-lg text-info")
                ),
                tags$div(
                  tags$h5(class = "fw-bold mb-1", "1. Plan a Study"),
                  tags$span(class = "badge bg-info", "No data needed")
                )
              ),
              tags$p(class = "text-muted mb-2",
                     "Calculate how many subjects you need for a bioequivalence ",
                     "or pharmacokinetic study, and estimate the probability of ",
                     "success (power)."),
              tags$p(class = "small text-muted mb-0",
                     icon("check-circle", class = "text-success me-1"),
                     "Standard bioequivalence and the EMA and FDA scaled methods, for crossover, parallel and replicate designs.")
            )
          )
        ),
        
        # --- Card 2: Upload & Check Data ---
        tags$div(
          class = "col-md-4",
          tags$div(
            class = "card h-100 border-0 shadow-sm hub-card",
            style = "cursor: pointer; transition: transform 0.15s;",
            onclick = "Shiny.setInputValue('nav_path', 'data', {priority: 'event'});",
            role = "button", tabindex = "0",
            onkeydown = "if (event.key === 'Enter' || event.key === ' ') { event.preventDefault(); this.click(); }",
            tags$div(
              class = "card-body p-4",
              tags$div(
                class = "d-flex align-items-center mb-3",
                tags$div(
                  class = "rounded-circle bg-success bg-opacity-10 d-flex align-items-center justify-content-center me-3",
                  style = "width: 52px; height: 52px;",
                  icon("file-import", class = "fa-lg text-success")
                ),
                tags$div(
                  tags$h5(class = "fw-bold mb-1", "2. Upload & Check Data"),
                  tags$span(class = "badge bg-success", "Start here if you have data")
                )
              ),
              tags$p(class = "text-muted mb-2",
                     "Upload your concentration-time data (CSV or Excel), ",
                     "map the columns, handle values below the limit of quantification, ",
                     "and run an automatic quality check."),
              tags$p(class = "small text-muted mb-0",
                     icon("check-circle", class = "text-success me-1"),
                     "Auto-detects column names, study design, and data problems.")
            )
          )
        ),
        
        # --- Card 3: Visualize Data (NEW v1.2) ---
        tags$div(
          class = "col-md-4",
          tags$div(
            class = "card h-100 border-0 shadow-sm hub-card viz-hub-card",
            style = "cursor: pointer; transition: transform 0.15s;",
            onclick = "Shiny.setInputValue('nav_path', 'viz', {priority: 'event'});",
            role = "button", tabindex = "0",
            onkeydown = "if (event.key === 'Enter' || event.key === ' ') { event.preventDefault(); this.click(); }",
            tags$div(
              class = "card-body p-4",
              tags$div(
                class = "d-flex align-items-center mb-3",
                tags$div(
                  class = "rounded-circle d-flex align-items-center justify-content-center me-3",
                  style = "width: 52px; height: 52px; background: rgba(142,68,173,0.1);",
                  icon("chart-line", class = "fa-lg", style = "color: #8E44AD;")
                ),
                tags$div(
                  tags$h5(class = "fw-bold mb-1", "3. Visualize Data"),
                  tags$span(class = "badge", style = "background: #8E44AD;", "Explore your data")
                )
              ),
              tags$p(class = "text-muted mb-2",
                     "Create publication-ready concentration-time plots: ",
                     "individual spaghetti plots and geometric mean summary curves ",
                     "with error bars."),
              tags$p(class = "small text-muted mb-0",
                     icon("check-circle", class = "text-success me-1"),
                     "Export to PNG, PDF, or SVG at journal-submission resolution.")
            )
          )
        )
      ),
      
      # ---- Row 2: Single NCA | Batch NCA | BE ------------------------------
      tags$div(
        class = "row g-3 mt-1",
        
        # --- Card 4: Single Subject NCA ---
        tags$div(
          class = "col-md-4",
          tags$div(
            class = "card h-100 border-0 shadow-sm hub-card",
            style = "cursor: pointer; transition: transform 0.15s;",
            onclick = "Shiny.setInputValue('nav_path', 'single_nca', {priority: 'event'});",
            role = "button", tabindex = "0",
            onkeydown = "if (event.key === 'Enter' || event.key === ' ') { event.preventDefault(); this.click(); }",
            tags$div(
              class = "card-body p-4",
              tags$div(
                class = "d-flex align-items-center mb-3",
                tags$div(
                  class = "rounded-circle bg-warning bg-opacity-10 d-flex align-items-center justify-content-center me-3",
                  style = "width: 48px; height: 48px;",
                  icon("user", class = "fa-lg text-warning")
                ),
                tags$h5(class = "fw-bold mb-0", "4. One Subject at a Time")
              ),
              tags$p(class = "text-muted mb-2",
                     "Inspect and analyse PK profiles subject by subject. ",
                     "Ideal for dose-escalation studies and quality review."),
              tags$p(class = "small text-muted mb-0",
                     "Interactive half-life adjustment for each profile.")
            )
          )
        ),
        
        # --- Card 5: Batch NCA ---
        tags$div(
          class = "col-md-4",
          tags$div(
            class = "card h-100 border-0 shadow-sm hub-card",
            style = "cursor: pointer; transition: transform 0.15s;",
            onclick = "Shiny.setInputValue('nav_path', 'multi_nca', {priority: 'event'});",
            role = "button", tabindex = "0",
            onkeydown = "if (event.key === 'Enter' || event.key === ' ') { event.preventDefault(); this.click(); }",
            tags$div(
              class = "card-body p-4",
              tags$div(
                class = "d-flex align-items-center mb-3",
                tags$div(
                  class = "rounded-circle bg-primary bg-opacity-10 d-flex align-items-center justify-content-center me-3",
                  style = "width: 48px; height: 48px;",
                  icon("users", class = "fa-lg text-primary")
                ),
                tags$h5(class = "fw-bold mb-0", "5. All Subjects (Batch)")
              ),
              tags$p(class = "text-muted mb-2",
                     "Run PK analysis on all subjects at once. ",
                     "Get summary statistics, parameter tables, and export results."),
              tags$p(class = "small text-muted mb-0",
                     "Includes population summary and individual review.")
            )
          )
        ),
        
        # --- Card 6: Bioequivalence ---
        tags$div(
          class = "col-md-4",
          tags$div(
            class = "card h-100 border-0 shadow-sm hub-card",
            style = "cursor: pointer; transition: transform 0.15s;",
            onclick = "Shiny.setInputValue('nav_path', 'be', {priority: 'event'});",
            role = "button", tabindex = "0",
            onkeydown = "if (event.key === 'Enter' || event.key === ' ') { event.preventDefault(); this.click(); }",
            tags$div(
              class = "card-body p-4",
              tags$div(
                class = "d-flex align-items-center mb-3",
                tags$div(
                  class = "rounded-circle bg-danger bg-opacity-10 d-flex align-items-center justify-content-center me-3",
                  style = "width: 48px; height: 48px;",
                  icon("arrows-left-right", class = "fa-lg text-danger")
                ),
                tags$h5(class = "fw-bold mb-0", "6. Bioequivalence")
              ),
              tags$p(class = "text-muted mb-2",
                     "Compare two formulations (Test vs. Reference). ",
                     "Runs NCA, computes 90% confidence intervals, and concludes equivalence."),
              tags$p(class = "small text-muted mb-0",
                     "Complete BE workflow from data to confidence intervals and forest plot.")
            )
          )
        )
      ),
      
      # Quick help
      tags$div(
        class = "text-center mt-4 text-muted small",
        tags$p(
          icon("circle-info", class = "me-1"),
          "New to PK analysis? Check the ",
          tags$a(href = "#", onclick = "Shiny.setInputValue('nav_path', 'guide', {priority: 'event'}); return false;",
                 style = "text-decoration: underline; cursor: pointer;",
                 "Data Preparation Guide"),
          " first, then start with ",
          tags$strong("Upload & Check Data"),
          "."
        ),
        tags$p(
          "Look for the ",
          icon("circle-info", class = "text-info"),
          " buttons throughout the app \u2014 they explain every setting in plain language."
        )
      )
    )
  }
  
  # === ABOUT SCREEN ==========================================================
  about_ui <- function() {
    
    # Collect package versions dynamically
    pkg_info <- list(
      list(
        name    = "NonCompart",
        version = as.character(packageVersion("NonCompart")),
        role    = "Non-compartmental analysis engine. Calculates Cmax, AUC, half-life, clearance, and all standard NCA parameters.",
        url     = "https://cran.r-project.org/package=NonCompart",
        ref     = "Kim H, Han S, Cho YS, Yoon SK, Bae KS. Transl Clin Pharmacol. 2018;26(1):10-15"
      ),
      list(
        name    = "PowerTOST",
        version = as.character(packageVersion("PowerTOST")),
        role    = "Power analysis and sample size estimation for bioequivalence studies. Plan a Study uses it for average bioequivalence, ABEL, RSABE and NTID.",
        url     = "https://cran.r-project.org/package=PowerTOST",
        ref     = "Labes D, Sch\u00FCtz H, Lang B. PowerTOST: Power and Sample Size for (Bio)Equivalence Studies."
      ),
      list(
        name    = "nlme",
        version = as.character(packageVersion("nlme")),
        role    = "Linear and nonlinear mixed-effects models. Used for the optional mixed-effects model in bioequivalence analysis.",
        url     = "https://cran.r-project.org/package=nlme",
        ref     = "Pinheiro J, Bates D. Mixed-Effects Models in S and S-PLUS. Springer, 2000."
      ),
      list(
        name    = "shiny",
        version = as.character(packageVersion("shiny")),
        role    = "Web application framework. Provides the interactive user interface.",
        url     = "https://cran.r-project.org/package=shiny",
        ref     = "Chang W et al. shiny: Web Application Framework for R."
      ),
      list(
        name    = "bslib",
        version = as.character(packageVersion("bslib")),
        role    = "Bootstrap 5 theming for Shiny. Provides the modern visual design of the interface.",
        url     = "https://cran.r-project.org/package=bslib",
        ref     = "Sievert C, Cheng J. bslib: Custom Bootstrap Sass Themes for shiny and rmarkdown."
      ),
      list(
        name    = "plotly",
        version = as.character(packageVersion("plotly")),
        role    = "Interactive plots with zoom, hover, and pan. Used for all concentration-time profiles and forest plots.",
        url     = "https://cran.r-project.org/package=plotly",
        ref     = "Sievert C. Interactive Web-Based Data Visualization with R, plotly, and shiny. CRC Press, 2020."
      ),
      list(
        name    = "ggplot2",
        version = as.character(packageVersion("ggplot2")),
        role    = "Grammar of graphics plotting engine. Creates all static and publication-quality figures.",
        url     = "https://cran.r-project.org/package=ggplot2",
        ref     = "Wickham H. ggplot2: Elegant Graphics for Data Analysis. Springer, 2016."
      ),
      list(
        name    = "DT",
        version = as.character(packageVersion("DT")),
        role    = "Interactive data tables with sorting, filtering, and pagination.",
        url     = "https://cran.r-project.org/package=DT",
        ref     = "Xie Y et al. DT: A Wrapper of the JavaScript Library DataTables."
      ),
      list(
        name    = "readxl",
        version = as.character(packageVersion("readxl")),
        role    = "Reading Excel files (.xlsx, .xls) for data import.",
        url     = "https://cran.r-project.org/package=readxl",
        ref     = "Wickham H, Bryan J. readxl: Read Excel Files."
      ),
      list(
        name    = "openxlsx",
        version = as.character(packageVersion("openxlsx")),
        role    = "Writing Excel files for result export (multi-sheet workbooks).",
        url     = "https://cran.r-project.org/package=openxlsx",
        ref     = "Schauberger P, Walker A. openxlsx: Read, Write and Edit xlsx Files."
      ),
      list(
        name    = "dplyr",
        version = as.character(packageVersion("dplyr")),
        role    = "Data manipulation: filtering, grouping, summarizing concentration data.",
        url     = "https://cran.r-project.org/package=dplyr",
        ref     = "Wickham H et al. dplyr: A Grammar of Data Manipulation."
      ),
      list(
        name    = "tidyr",
        version = as.character(packageVersion("tidyr")),
        role    = "Data reshaping for summary statistics and plot preparation.",
        url     = "https://cran.r-project.org/package=tidyr",
        ref     = "Wickham H, Girlich M. tidyr: Tidy Messy Data."
      ),
      list(
        name    = "shinyWidgets",
        version = as.character(packageVersion("shinyWidgets")),
        role    = "Extended UI components for improved interactivity.",
        url     = "https://cran.r-project.org/package=shinyWidgets",
        ref     = "Perrier V, Meyer F, Granjon D. shinyWidgets: Custom Inputs Widgets for Shiny."
      ),
      list(
        name    = "digest",
        role    = "SHA-256 fingerprints of data files, code and records, used in the Analysis Record and the release checks.",
        ref     = "Eddelbuettel D et al. digest: Create Compact Hash Digests of R Objects."
      ),
      list(
        name    = "jsonlite",
        role    = "Reading and writing JSON: the Analysis Record, the exclusion register and the audit trail.",
        ref     = "Ooms J. The jsonlite package: a practical and consistent mapping between JSON data and R objects. arXiv:1403.2805, 2014."
      ),
      list(
        name    = "htmltools",
        role    = "Escapes text from your data file before it enters the HTML of a record.",
        ref     = "Cheng J et al. htmltools: Tools for HTML."
      ),
      list(
        name    = "withr",
        role    = "Builds the Analysis Record archive in a temporary folder.",
        ref     = "Hester J et al. withr: Run Code 'With' Temporarily Modified Global State."
      ),
      list(
        name    = "scales",
        role    = "Percentage axes in the Plan a Study plots.",
        ref     = "Wickham H, Pedersen TL, Seidel D. scales: Scale Functions for Visualization."
      ),
      list(
        name    = "shinymanager",
        role    = "Controlled mode only. Sign-in, accounts and the idle sign-out.",
        ref     = "Thieurmel B, Perrier V. shinymanager: Authentication Management for 'shiny' Applications."
      ),
      list(
        name    = "DBI",
        role    = "Controlled mode only. Database interface for the audit trail and the user store.",
        ref     = "R Special Interest Group on Databases (R-SIG-DB), Wickham H, M\u00FCller K. DBI: R Database Interface."
      ),
      list(
        name    = "RSQLite",
        role    = "Controlled mode only. The SQLite database behind the audit trail and the user store.",
        ref     = "M\u00FCller K et al. RSQLite: SQLite Interface for R."
      ),
      list(
        name    = "later",
        role    = "Controlled mode only. Closes the session shortly after a sign-out.",
        ref     = "Chang W et al. later: Utilities for Scheduling Functions to Execute Later with Event Loops."
      )
    )
    # Version and licence come from the installed package; the controlled-mode
    # packages may be absent on a standard installation
    pkg_version <- function(pkg) tryCatch(as.character(packageVersion(pkg)), error = function(e) "not installed")
    for (i in seq_along(pkg_info)) if (is.null(pkg_info[[i]]$url))
      pkg_info[[i]]$url <- paste0("https://cran.r-project.org/package=", pkg_info[[i]]$name)
    
    # Build the package table rows
    pkg_rows <- lapply(pkg_info, function(pkg) {
      tags$tr(
        tags$td(tags$a(href = pkg$url, target = "_blank",
                       class = "fw-bold text-decoration-none",
                       pkg$name)),
        tags$td(tags$code(if (is.null(pkg$version)) pkg_version(pkg$name) else pkg$version)),
        # Each package keeps its own licence (read from the installed package)
        tags$td(class = "small", {
          lic <- suppressWarnings(tryCatch(utils::packageDescription(pkg$name)$License, error = function(e) ""))
          if (is.null(lic) || length(lic) != 1 || is.na(lic)) "" else lic
        }),
        tags$td(class = "small", pkg$role),
        tags$td(class = "small text-muted", pkg$ref)
      )
    })
    
    tags$div(
      class = "container-fluid py-4",
      style = "max-width: 1100px; margin: 0 auto;",
      
      # App info card
      card(
        card_body(
          class = "text-center py-4",
          style = "background: linear-gradient(135deg, #2C3E50 0%, #3498DB 100%); border-radius: 8px;",
          tags$h3(class = "text-white fw-bold", APP_NAME),
          tags$p(class = "text-white opacity-75 mb-1",
                 paste0("Version ", APP_VERSION)),
          tags$p(class = "text-white-50 small mb-2",
                 "A freely available, open-source tool for pharmacokinetic ",
                 "non-compartmental analysis, bioequivalence testing, and ",
                 "study planning."),
          tags$a(
            href = "https://www.radboudumc.nl/en/research/research-groups/radboud-applied-pharmacometrics",
            target = "_blank",
            class = "btn btn-outline-light btn-sm",
            "Radboud Applied Pharmacometrics — Radboudumc, Nijmegen"
          )
        )
      ),
      
      # R packages table
      card(
        card_header(
          icon("box-open"), " R Packages Used in This Application"
        ),
        card_body(
          tags$p(class = "text-muted small",
                 "This application is built entirely in R. The statistical computations rest on ",
                 "the packages listed below, apart from the reference-scaled methods described under Runtime Environment. Click a package name to ",
                 "visit its CRAN page. Packages marked controlled mode only are used on a controlled ",
                 "installation, and may be absent from a standard one."),
          
          tags$table(
            class = "table table-sm table-hover",
            tags$thead(
              class = "table-light",
              tags$tr(
                tags$th(style = "width: 12%;", "Package"),
                tags$th(style = "width: 8%;", "Version"),
                tags$th(style = "width: 10%;", "Licence"),
                tags$th(style = "width: 38%;", "Role in this application"),
                tags$th(style = "width: 32%;", "Reference")
              )
            ),
            tags$tbody(pkg_rows)
          )
        )
      ),
      
      # Study designs (rendered from the shared registry in R/designs.R)
      card(
        card_header(icon("sitemap"), " Study Designs"),
        card_body(
          tags$p(class = "text-muted small",
                 "Designs offered by Plan a Study and accepted by Bioequivalence Testing. ",
                 BE_SCOPE_STATEMENT),
          tags$table(
            class = "table table-sm table-hover small",
            tags$thead(class = "table-light", tags$tr(
              tags$th("Design"), tags$th("Plan: ABE"), tags$th("Plan: ABEL/RSABE"),
              tags$th("Plan: NTID"), tags$th("Analysis"))),
            tags$tbody(lapply(seq_len(nrow(BE_DESIGNS)), function(i) {
              d <- BE_DESIGNS[i, ]
              yn <- function(x) if (isTRUE(x)) "\u2713" else "-"
              scaled_cell <- if (isTRUE(d$plan_rsabe)) "\u2713" else if (isTRUE(d$plan_scaled)) "ABEL only" else "-"
              tags$tr(tags$td(d$label), tags$td(yn(d$plan_abe)), tags$td(scaled_cell),
                      tags$td(yn(d$plan_ntid)), tags$td(d$analysis_note))
            }))
          )
        )
      ),

      # Technical details
      card(
        card_header(icon("microchip"), " Runtime Environment"),
        card_body(
          tags$table(
            class = "table table-sm table-borderless small",
            tags$tr(tags$td(class = "fw-bold", "R version:"),
                    tags$td(R.version.string)),
            tags$tr(tags$td(class = "fw-bold", "Platform:"),
                    tags$td(R.version$platform)),
            tags$tr(tags$td(class = "fw-bold", "OS:"),
                    tags$td(sessionInfo()$running)),
            # Lets a user check that this instance runs the released code: the
            # value is listed in validation/release_manifest.csv of each release
            tags$tr(tags$td(class = "fw-bold", "Pipeline code SHA-256:"),
                    tags$td(tags$code(if (is.na(PIPELINE_SHA256)) "not available" else PIPELINE_SHA256))),
            local({
              nc <- noncompart_compat()
              badge_class <- switch(nc$level,
                                    ok = "bg-success", info = "bg-info",
                                    warn = "bg-warning text-white", error = "bg-danger",
                                    "bg-secondary")
              tags$tr(tags$td(class = "fw-bold", "NCA engine:"),
                      tags$td(
                        "NonCompart ", tags$code(nc$version), " ",
                        tags$span(class = paste("badge", badge_class), nc$label),
                        tags$div(class = "text-muted", style = "font-size: 0.85em;",
                                 "Kim et al. 2018; ",
                                 "app tested with NonCompart ", NONCOMPART_TESTED_VERSION, ".")
                      ))
            }),
            tags$tr(tags$td(class = "fw-bold", "BE engine:"),
                    tags$td("Base R lm() / nlme::lme() with ANOVA-based ",
                            "90% confidence intervals. The FDA RSABE contrasts and the EMA ABEL limits are the ",
                            "app's own code (R/be_scaled.R), tested against reference calculations in the validation package.")),
            tags$tr(tags$td(class = "fw-bold", "Power engine:"),
                    tags$td("PowerTOST (exact method via Owen's Q for average bioequivalence; simulation for the scaled methods)"))
          )
        )
      ),
      
      # License & credits
      card(
        card_header(icon("tags"), " Standards and Terminology"),
        card_body(
          tags$p(class = "small", cdisc_ct_statement()),
          tags$table(class = "table table-sm small",
            tags$tbody(
              tags$tr(tags$th("Standard"), tags$td(cdisc_ct_release()$Standard)),
              tags$tr(tags$th("Release"), tags$td(cdisc_ct_release()$Release)),
              tags$tr(tags$th("Codelists"), tags$td(cdisc_ct_release()$Codelists)),
              tags$tr(tags$th("Source"), tags$td(cdisc_ct_release()$Source)),
              tags$tr(tags$th("Terms used"), tags$td(cdisc_ct_release()$Terms)))),
          tags$p(class = "small",
                 "The app shows these codes next to its results and includes them in exports and ",
                 "Analysis Records. It accepts ADNCA-shaped datasets (Upload page, 'CDISC ADNCA ",
                 "dataset'). Results are not SDTM PP datasets, and no claim of conformance to CDISC ",
                 "standards is made."),
          tags$p(class = "small text-muted mb-0",
                 "NCA Assistant is not affiliated with, endorsed by, or certified by CDISC. CDISC, ",
                 "SDTM and ADaM are trademarks of the Clinical Data Interchange Standards Consortium.")
        )
      ),

      card(
        card_header(icon("scale-balanced"), " License & Credits"),
        card_body(
          tags$p(
            "This application was designed and developed by ",
            tags$strong("Rob ter Heine"),
            " (hospital pharmacist-clinical pharmacologist, Radboudumc) and the ",
            tags$a(href = "https://www.radboudumc.nl/en/research/research-groups/radboud-applied-pharmacometrics",
                   target = "_blank",
                   "Radboud Applied Pharmacometrics"),
            " research group at Radboudumc, Nijmegen, The Netherlands."
          ),
          tags$p("The application and its source code are provided under the ",
                 tags$strong("GNU General Public License, version 3 or later"),
                 " (copyright \u00A9 2026 Rob ter Heine). All R packages used retain ",
                 "their original licenses. Source code and documentation are available on ",
                 tags$a(href = "https://github.com/robterheine/ncaassistant",
                        target = "_blank", "GitHub"), "."),
          tags$h6(class = "fw-bold mt-3", "Citing NCA Assistant"),
          tags$p(class = "small",
                 "If NCA Assistant helped with your work, please cite the article that describes it. ",
                 "The NCA engine underneath is NonCompart; its reference is in the package list below."),
          tags$p(class = "small",
                 "ter Heine R. NCA Assistant: An Open-source R/Shiny Interface for Non-compartmental ",
                 "Pharmacokinetic Analysis, Bioequivalence Testing and Study Planning. ",
                 tags$em("The AAPS Journal"), ". 2026;28(6):163. ",
                 tags$a(href = "https://doi.org/10.1208/s12248-026-01316-w", target = "_blank",
                        "doi:10.1208/s12248-026-01316-w")),
          tags$h6(class = "fw-bold mt-3", "Intended use"),
          tags$p(class = "small",
                 "NCA Assistant is for pharmacokineticists doing non-compartmental analysis, bioequivalence ",
                 "testing and study planning. ", BE_SCOPE_STATEMENT, " On the public app and in a standard installation it has no audit trail, ",
                 "electronic signature or access control; a controlled installation adds them (see the user manual). ",
                 "The public instance on shinyapps.io is for evaluation and training, with synthetic or ",
                 "pseudonymised data. For regulated work, install a tagged release on your own system and ",
                 "qualify it there with the validation package. Responsibility for the analysis and its ",
                 "conclusions stays with the user. Not for dosing decisions for individual patients."),
          tags$h6(class = "fw-bold mt-3", "Your data"),
          tags$p(class = "small", data_protection_notice()),
          if (gxp_enabled()) tags$p(class = "small",
                 tags$strong("Controlled installation: "), gxp_config()$org, " \u00B7 ",
                 Sys.info()[["nodename"]], " \u00B7 controlled directory ", tags$code(gxp_config()$dir)),
          tags$p(class = "text-muted small",
                 "This is version ", APP_VERSION, ". The software is provided as-is, without warranty.")
        )
      ),
      
      # Version history
      card(
        card_header(icon("clock-rotate-left"), " Version History"),
        card_body(
          class = "small",
          
          tags$div(
            class = "border-start border-3 border-primary ps-3 mb-3",
            tags$h6(class = "fw-bold mb-1", "v2.1.0",
                    tags$span(class = "badge bg-primary ms-2", "current")),
            tags$p(class = "text-muted mb-1", "December 2026"),
            tags$p(class = "mb-1", tags$strong("Results can differ from v2.0.1"),
                   paste0(" in three cases. A bioequivalence run that used to give a verdict is refused when a subject ID ",
                          "has data for both treatments under Parallel groups, for example a crossover without its Period ",
                          "column, when a Period, Treatment or Sequence cell is blank, and under FDA RSABE when a sequence label ",
                          "does not fit the treatments received. The dose-proportionality table uses a random subject ",
                          "effect when subjects have several profiles, which can narrow the interval and change its ",
                          "assessment. AUC\u03C4, and the values calculated from it, no longer depend on the BLQ rule when values ",
                          "below the LLOQ follow the last measurable concentration before the end of the interval. All other ",
                          "results are unchanged.")),
            tags$ul(class = "mb-0",
              tags$li(tags$strong("Bioequivalence: "),
                      paste0("the results say when the treatments were given in different doses, with the median dose of each, ",
                             "and name the subjects whose sequence label does not fit their treatments. The data quality check ",
                             "warns about a crossover without a Period column")),
              tags$li(tags$strong("Analysis Records: "),
                      paste0("the record of one subject shows its exclusions and checks in the summary and in results.xlsx, as ",
                             "the batch record already did. A data file named like a file of the record is stored as ",
                             "source_data_<name>, so neither overwrites the other. The figure script writes the same ",
                             "caption as the app. Record settings have schema version 1.5.0; older records still reproduce ",
                             "with the script they contain")),
              tags$li(tags$strong("Controlled mode: "),
                      paste0("the audit trail is read inside the database, so sign-in, signatures and the Records page stay ",
                             "fast with thousands of entries")),
              tags$li(tags$strong("Dose panel: "),
                      paste0("lists the dose of every profile. It showed only the highest dose of each subject")),
              tags$li(tags$strong("Statistical Methods: "),
                      paste0("states the type I error of EMA ABEL near a CV of 30% and when the fixed-effects and mixed-effects ",
                             "models give different intervals")),
              tags$li(tags$strong("Small fixes: "),
                      paste0("file extensions in capitals (.CSV, .XLSX) are accepted, the page has a title and a language for ",
                             "screen readers, and a file with only zero concentrations no longer gets a message about very ",
                             "high values")),
              tags$li("Validation: 690 automated and 82 manual tests (was 676 and 82), with a new section of 14 tests (AUD3-01 to AUD3-14)")
            )
          ),

          tags$div(
            class = "border-start border-3 border-secondary ps-3 mb-3",
            tags$h6(class = "fw-bold mb-1", "v2.0.1"),
            tags$p(class = "text-muted mb-1", "December 2026"),
            tags$p(class = "mb-1", tags$strong("Results do not change from v2.0.0.")),
            tags$ul(class = "mb-0",
              tags$li(tags$strong("New validation benchmarks: "),
                      paste0("added section XO2 comparing 2\u00D72\u00D72 crossover bioequivalence against the eight ",
                             "published reference datasets (A to H) of Sch\u00FCtz, Labes & Fuglsang (The AAPS Journal, ",
                             "2014;16:1292-1297), covering sequence imbalance (4 vs 9 and 429 vs 288), 10^6\u00D7 data ",
                             "ranges, within-subject outliers, non-Gaussian residuals and N = 1,000 subjects")),
              tags$li(paste0("Validation: 676 automated and 82 manual tests (was 671 and 82), completing published ",
                             "multi-software benchmark coverage across 2\u00D72\u00D72 crossover (8 sets), parallel-group ",
                             "(11 sets) and replicate (30 sets) designs"))
            )
          ),

          tags$div(
            class = "border-start border-3 border-secondary ps-3 mb-3",
            tags$h6(class = "fw-bold mb-1", "v2.0.0"),
            tags$p(class = "text-muted mb-1", "December 2026"),
            tags$p(class = "mb-1", tags$strong("Results can differ from v1.9.1"),
                   paste0(" for FDA RSABE when a subject has both Reference periods but misses Test (that subject now ",
                          "contributes D = R1 - R2 to s_WR while leaving I, matching SAS PROC GLM in FDA Appendix G) or ",
                          "when a replicate sequence has zero observations (now refused as non-estimable), for the ",
                          "Sequence row of the fixed-effects ANOVA table on unbalanced crossovers (now Type III ",
                          "SS(Sequence | Period, Treatment) instead of sequential Type I), for a user-entered ",
                          "bioequivalence acceptance limit with more than two decimals at a boundary (limits are now ",
                          "rounded half-up to two decimals like the CI), for 2\u00D73\u00D73 sample-size planning under ",
                          "FDA RSABE (only Reference CV is used because Test is not replicated, and 2\u00D72\u00D73 is no ",
                          "longer offered for RSABE planning), when a sample at t = 0 is excluded in a file with a Dose ",
                          "column (the profile's Dose is now preserved from the unexcluded rows), for ADNCA files where ",
                          "actual treatment TRTA/TRTSEQA differs from planned TRTP/TRTSEQP or dosing rows have EVID != 0 ",
                          "(actual treatment is preferred, non-observation EVID rows are dropped, and DTYPE = 'COPY' is ",
                          "allowed), when Analyte type is set to Metabolite (CL and V columns are blanked as NA because ",
                          "the fraction metabolised is unknown), when a partial-AUC interval contains both measurable ",
                          "concentrations and an imputed LLOQ/2 value higher than them (interval Cmax and Tmax now prefer ",
                          "measurable samples), and for bundled examples example_be_parallel.csv and ",
                          "example_be_replicate_2x2x4.csv (tail values stored as '<0.5' rather than 0.4) and ",
                          "example_adnca.csv (PCLLOQ corrected to 0.1). Standard average bioequivalence and EMA ABEL runs ",
                          "on complete data are unchanged.")),
            tags$ul(class = "mb-0",
              tags$li(tags$strong("New: "), paste0("Metabolite mode in Single-Subject and Batch NCA blanks apparent clearance and volume parameters ",
                             "that require an unknown fraction metabolised, while reporting Cmax, Tmax, AUCs, half-life and ",
                             "MRT cleanly")),
              tags$li(tags$strong("New: "), paste0("Dose Proportionality (Smith et al., 2000 power model) in Batch NCA fits ln(PK) = alpha + beta * ",
                             "ln(Dose) across three or more dose levels with 90% confidence intervals and Hummel critical ",
                             "dose-ratio bounds")),
              tags$li(tags$strong("New: "), paste0("Bioequivalence Testing supports intravenous infusion studies, adds a non-parametric Tmax ",
                             "summary (median, range, paired Hodges-Lehmann shift and Wilcoxon signed-rank or Mann-Whitney ",
                             "p-value), and includes a Summary_Statistics sheet in the Excel report")),
              tags$li(tags$strong("New: "), paste0("Analyze One Subject at a Time adds a Reset to Automatic button for terminal-slope points, a ",
                             "Unit column in the parameter table and CSV export, and a step-by-step trapezoid table showing ",
                             "how each interval contributes to AUC")),
              tags$li(tags$strong("New: "), paste0("Data quality checks scan column names for direct-identifier PII under GDPR, refuse unparsed ",
                             "above-ULOQ text such as '>1000' or 'ALQ' per ICH M10, check sparse sampling and all-BLQ ",
                             "profiles per administration rather than per subject, and add Rscript install_and_run.R ",
                             "--check-only plus NonCompart >= 0.8.5 steady-state compatibility")),
              tags$li(tags$strong("Security & reproducibility: "), paste0("Figure Record scripts read figure_settings.json directly with zero string interpolation of plot ",
                             "labels or tick settings, reproduction scripts never install packages at runtime or alter the ",
                             "caller's working directory, and Analysis Records verify dose-normalised columns, metabolite ",
                             "mode and unsorted or BLQ-flagged single-subject entries")),
              tags$li(tags$strong("Controlled mode: "), paste0("every analyst write action verifies an active, unlocked analyst role on the server in real ",
                             "time, review signatures re-check inside the SQLite transaction that the record has not already ",
                             "been signed concurrently, five wrong current-password attempts lock the account and emit a ",
                             "security alert, audit-trail CSV exports neutralize spreadsheet formula prefixes, trail-review ",
                             "dialogs snapshot the head sequence number when opened, and manual-entry SHA-256 hashes match ",
                             "the stored record bytes")),
              tags$li("Validation: 671 automated and 82 manual tests (was 646 and 82), with a new section of 25 tests (AUD2-01 to AUD2-25) covering every requirement of the URS by automated checks")
            )
          ),

          tags$div(
            class = "border-start border-3 border-secondary ps-3 mb-3",
            tags$h6(class = "fw-bold mb-1", "v1.9.1"),
            tags$p(class = "text-muted mb-1", "November 2026"),
            tags$p(class = "mb-1", tags$strong("Results can differ from v1.9.0"),
                   paste0(" when a single-subject run uses a Dose column whose first profile is not 100 or a manual ",
                          "half-life fit over points that include a BLQ-imputed zero, for N_Ref and N_Test in the ",
                          "fixed-effects replicate table when a subject has only one observation on a treatment, for the ",
                          "supplementary Welch or unadjusted confidence limits when a boundary lies exactly halfway at the ",
                          "third decimal, and when a degenerate log-down profile has zero area (MRT is now NA instead of ",
                          "NaN). Standard batch and bioequivalence runs on valid data are unchanged, and the nine stored ",
                          "v1.8.0 runs still match.")),
            tags$ul(class = "mb-0",
              tags$li(tags$strong("Correctness fix: "), paste0("in Analyze One Subject at a Time, the dose is filled in from the data as soon as the first ",
                             "profile loads or a new dataset replaces the previous one, and manual half-life fits leave out ",
                             "BLQ-imputed zeros in both the app and its Analysis Record")),
              tags$li(tags$strong("Correctness fix: "), paste0("in Bioequivalence Testing, the Excel download with exclusions keeps its Without_Exclusions ",
                             "sheet instead of overwriting it, the parallel-group Welch note applies exclusions, widened ",
                             "limits, point-estimate rules and SAS-style rounding, pre-exclusion ICH M13A checks run on ",
                             "unexcluded rows only, and fixed-effects replicate tables count subjects with at least two ",
                             "observations per treatment")),
              tags$li(tags$strong("Changed: "), paste0("the Figure Record script reproduces custom labels, tick steps, themes, point visibility, export ",
                             "choice and columns whose names contain spaces or symbols; excluded profiles are left out of ",
                             "batch mean and box plots and of Visualize Data summary curves and sample counts; the Upload ",
                             "exclusion dialog opens with sample-level categories; the RSABE and ABEL power curve uses a ",
                             "smaller simulation grid with a progress indicator; Data Preparation Guide item 11 points to ",
                             "built-in Exclusions")),
              tags$li(tags$strong("Controlled mode: "), paste0("sign-in fails closed if the user database or audit trail cannot be read or written, failed ",
                             "review signatures count towards the five-failure lockout across sessions, Figure Record HTML ",
                             "summaries open on the Records page, signed-bundle temporary folders are cleaned up, and ",
                             "work-hours checks honour minutes such as 08:30-17:30")),
              tags$li("Validation: 646 automated and 82 manual tests (was 629 and 82), with a new section of 17 regression tests (AUD-01 to AUD-17) from a statistical, code and stability audit")
            )
          ),

          tags$div(
            class = "border-start border-3 border-secondary ps-3 mb-3",
            tags$h6(class = "fw-bold mb-1", "v1.9.0"),
            tags$p(class = "text-muted mb-1", "October 2026"),
            tags$p(class = "mb-1", tags$strong("Results of runs that proceed are unchanged from v1.8.0,"),
                   " and tests prove it. One thing changes: a bioequivalence run now stops when the selected design does not fit the data. Version 1.8.0 showed a warning and analysed anyway."),
            tags$ul(class = "mb-0",
              tags$li(tags$strong("New: "), paste0("the Analysis Record of a bioequivalence run recomputes the confidence intervals and the ",
                             "verdict. The script runs the app's own bioequivalence code with the recorded settings. The code ",
                             "ships with the record, and its SHA-256 is checked. The script compares the table, using the ",
                             "unrounded estimates, with the app's. The last line says MATCH only when the NCA part and the ",
                             "bioequivalence part both match")),
              tags$li(tags$strong("Changed: "), paste0("a design that does not fit the data is refused. The message says what the data have, what the ",
                             "design expects and what to do. This stops, for example, a 2\u00D72\u00D72 model on a study run ",
                             "in several groups, with sequence labels such as TR-G1 and TR-G2. A subject who misses a period ",
                             "is not refused, and a 2\u00D72\u00D74 replicate with four sequences is accepted")),
              tags$li(tags$strong("Changed: "), "the bioequivalence run is one function that the app and the record script both call. Nine runs from v1.8.0 give identical results"),
              tags$li(paste0("Validation: 629 automated and 82 manual tests (was 596 and 77), with tests that rebuild each ",
                             "record, change a value, a setting, the Reference treatment or the code, and run the script ",
                             "again, plus a section that compares nine bioequivalence runs with their v1.8.0 results"))
            )
          ),

          tags$div(
            class = "border-start border-3 border-secondary ps-3 mb-3",
            tags$h6(class = "fw-bold mb-1", "v1.8.0"),
            tags$p(class = "text-muted mb-1", "October 2026"),
            tags$p(class = "mb-1", tags$strong("Results can differ from v1.7.0"),
                   paste0(" for fluctuation and swing at steady state when the highest concentration lies after \u03C4, ",
                          "for a manual half-life fit that included values set by a BLQ rule, for a profile with a single ",
                          "measurable concentration (now analysed), for partial AUCs in bioequivalence that pass a ",
                          "profile's last measurable concentration (now no verdict), for C\u03C4 when the trough was not ",
                          "drawn at exactly \u03C4, for Method B when a 2\u00D72 subject lacks one treatment, for files ",
                          "with a pre-dose sample at a negative time, for a Dose column per kg once a body-weight column ",
                          "is mapped, for an infinite or negative value in the bioequivalence data (now no verdict), for ",
                          "an RSABE point estimate between 125.005 and 125.05% (now outside the limits), and for a ",
                          "confidence limit or point estimate exactly halfway at the third decimal (now rounded up, as SAS ",
                          "does). The release adds an optional controlled mode for installations under GxP. Without it, ",
                          "the app works as before.")),
            tags$ul(class = "mb-0",
              tags$li(tags$strong("New: "), paste0("controlled mode on a server: sign-in with personal accounts and roles (analyst, reviewer, ",
                             "inspector), a tamper-evident audit trail of every data load, analysis, download and record, and ",
                             "review signatures on stored records")),
              tags$li(tags$strong("New: "), "Records page with the data history of each record, approval or rejection with user ID and password, signature sheets and a check for copies of a record"),
              tags$li(tags$strong("New: "), "Audit trail page with exceptions, filters, chain verification, export, a users overview and a signed review; gxp/manage_users.R for accounts and archives"),
              tags$li(tags$strong("Correctness fix: "), paste0("at steady state, fluctuation and swing use the highest concentration within 0\u2013\u03C4, with ",
                             "a note when the highest value lies after \u03C4; the half-life review no longer offers or fits ",
                             "values set by a BLQ rule; a profile without a dose stops the analysis")),
              tags$li(tags$strong("Changed: "), paste0("'<x' entries with different limits are listed instead of the lowest being suggested as the ",
                             "LLOQ; reproduction scripts say whether R and the packages match the record; names from the data ",
                             "file are escaped in record summaries; the fonts are served by the app itself")),
              tags$li("These fixes come from an external adversarial audit of this release"),
              tags$li(tags$strong("Correctness fix: "), paste0("a profile with one measurable concentration gets Cmax, Tmax and AUClast and stays in a ",
                             "bioequivalence comparison; a partial AUC past a profile's last measurable concentration gives ",
                             "no verdict, like a zero; in a decimal-comma file 0.250 is refused instead of read as 250; an ",
                             "ADNCA dataset without APERIOD converts")),
              tags$li(tags$strong("Changed: "), paste0("negative pre-dose times and several analytes in one flat file stop the analysis; the mean ",
                             "profile leaves out time points that are mostly BLQ and says when sampling times differ; ",
                             "AUC\u03C4, Cavg, Cmin and C\u03C4 are dose-normalised; a byte-order mark in a CSV is ignored. ",
                             "From a review of data processing and statistics")),
              tags$li(tags$strong("New: "), paste0("exclusions with a reason: leave out a sample or a whole profile from the Upload page or the ",
                             "Half-Life Review, restore it later, and see it in every path, the downloads and the Analysis ",
                             "Record. Bioequivalence then adds a sensitivity analysis without the exclusions")),
              tags$li(tags$strong("New: "), "half-life flags for the span of the fitted points and the % of AUC extrapolated or back-extrapolated. The rules can be edited, only flag a fit and never change a value"),
              tags$li(tags$strong("New: "), "load an example dataset with one click, or download it to see how the file is laid out"),
              tags$li(tags$strong("New: "), "the About page and the home screen say how to cite the NCA Assistant article (The AAPS Journal, 2026)"),
              tags$li(tags$strong("New: "), paste0("parallel-group bioequivalence shows the unequal-variance (Welch) interval and its degrees of ",
                             "freedom next to the pooled interval, as supplementary information; the verdict stays with the ",
                             "pooled interval. Both intervals match the 11 published reference datasets of Fuglsang et al. ",
                             "(2015)")),
              tags$li(tags$strong("Correctness fix: "), paste0("a Dose column per kg can be multiplied by a body-weight column; the Dose panel says which unit ",
                             "it assumes and warns when doses look per kg (read as mg, theophylline's CL/F came out about 80 ",
                             "times too low)")),
              tags$li(tags$strong("Correctness fix: "), paste0("C\u03C4 is the sample nearest to \u03C4 within a trough window, with its time; AUC\u03C4 ",
                             "extrapolated past the last sample is reported, noted and flagged; in a 2\u00D72 crossover a ",
                             "subject without both treatments leaves Method B as it leaves Method A")),
              tags$li(tags$strong("Changed: "), paste0("one pre-dose sample at a small negative time is analysed at 0; the exclusion register can be ",
                             "downloaded and loaded again, and keeps its evidence of timing; errors stay on screen until ",
                             "closed and are read out by screen readers; the Half-Life Flags column is never empty; numeric ",
                             "subject IDs are shown without decimals, and the dose setting follows newly loaded data. From an ",
                             "adversarial review of the app")),
              tags$li(tags$strong("New: "), paste0("covariate adjustment for parallel-group bioequivalence: choose baseline characteristics before ",
                             "the run, read the adjusted interval with the unadjusted one beside it, and see the balance of ",
                             "the groups. The covariates are in the Analysis Record and the audit trail")),
              tags$li(tags$strong("New: "), paste0("EMA ABEL and FDA RSABE for replicate designs, under Acceptance approach. The choice is a ",
                             "declaration before the run; the results show the route, s_WR, the limits and, for RSABE, the ",
                             "criterion bound, and the record keeps the approach and its constants. The FDA scaled test for ",
                             "narrow therapeutic index drugs stays in Plan a Study only")),
              tags$li(tags$strong("New: "), paste0("two example datasets (a highly variable replicate study and a parallel study with covariates), ",
                             "Tutorials 4b and 4c in the manual, and matching text in the Statistical Methods page, the help ",
                             "and the Data Guide")),
              tags$li(tags$strong("Correctness fix: "), "an infinite or negative value in the bioequivalence data gives no verdict and names the profile. Before, it was dropped without being counted"),
              tags$li(tags$strong("Changed: "), paste0("infinite concentrations are refused, and so is one file column mapped to two roles (before, ",
                             "only a warning for Subject). A study with no residual degrees of freedom, such as 2 subjects in ",
                             "a crossover, gives a reason instead of an error. An unexpected error in a bioequivalence run ",
                             "shows a message and the session stays open. RSABE refuses a study with one sequence, and the ",
                             "header wraps on a phone. From a stress test of the app")),
              tags$li(tags$strong("Correctness fix: "), paste0("the RSABE and ABEL point-estimate check rounds to two decimals at both limits, so 125.049% no ",
                             "longer passes, and confidence limits and point estimates round halves up, as SAS does (125.005 ",
                             "becomes 125.01). An ADNCA dataset with ANL01FL in lower case converts, and one without any ",
                             "ANL01FL = Y record is refused with the values found. The warnings about the design, a missing ",
                             "Sequence column and Tmax reach the checks and the Analysis Record, and below the RSABE switch ",
                             "the results say which model the ordinary test used. The BLQ rule texts on the Upload page, in ",
                             "the help and on the Methods page match the pipeline, and the scope statement says that studies ",
                             "run in several groups are not modelled. From an adversarial review of 7 October 2026")),
              tags$li("Results without covariates and with the standard approach are unchanged, and tests prove it"),
              tags$li(paste0("Validation: 596 automated and 77 manual tests (was 431 and 49), with sections for controlled ",
                             "mode, the three reviews, exclusions, half-life flags, the example data, covariates, RSABE, ",
                             "ABEL, the text checks and a stress test of the app"))
            )
          ),

          tags$div(
            class = "border-start border-3 border-secondary ps-3 mb-3",
            tags$h6(class = "fw-bold mb-1", "v1.7.0"),
            tags$p(class = "text-muted mb-1", "September 2026"),
            tags$p(class = "mb-1", tags$strong("Results can differ from v1.6.0"),
                   paste0(" for the lag time under Rules 3, 4 and 6, for a profile without measurable values under Rule 6, ",
                          "for a bioequivalence study in which a period has no measurable concentrations, and at steady ",
                          "state. The changes come from a review of the user manual by a tutor, a clinical pharmacologist ",
                          "and a regulatory compliance officer.")),
            tags$ul(class = "mb-0",
              tags$li(tags$strong("Correctness fix: "), paste0("under Rules 3, 4 and 6 a value set by the BLQ rule ended the lag time, so Tlag came out 0. ",
                             "Under Rule 6 a profile without any measurable value became a flat LLOQ/2 profile with a Cmax, ",
                             "and entered the NCA and bioequivalence as data")),
              tags$li(tags$strong("Correctness fix: "), paste0("a subject whose period had no measurable concentrations left the bioequivalence comparison ",
                             "without being counted. It is now counted under Profiles missing and named, and periods with AUC ",
                             "below 5% of the geometric mean are flagged (ICH M13A)")),
              tags$li(tags$strong("Changed: "), paste0("at steady state, AUC to infinity, its % extrapolated and the other single-dose parameters are ",
                             "left empty. A new column gives the concentration at \u03C4 (C\u03C4) next to Cmin, which is now ",
                             "labelled Minimum Concentration")),
              tags$li(tags$strong("Changed: "), paste0("when the data include a period that ICH M13A excludes, the note says the verdict is not the ",
                             "M13A primary analysis, and the batch analysis checks pre-dose values too. The Analysis Record ",
                             "holds the quality findings and the notes, and says when it holds a rewritten copy of the data")),
              tags$li(tags$strong("New: "), paste0("widened limits for Cmax and partial AUCs only; a label and unit for every output column; an ",
                             "example file with BLQ results; install_and_run.R --validated for the validated package ",
                             "versions. The data notice asks for anonymised data, and the LLOQ message describes the button ",
                             "as it works")),
              tags$li("User manual 1.8, restructured: getting started, seven tutorials, study types, reading your results and regulated use"),
              tags$li("Validation: 431 automated and 49 manual tests (was 421 and 49), with a section of regression tests for the manual review")
            )
          ),

          tags$div(
            class = "border-start border-3 border-secondary ps-3 mb-3",
            tags$h6(class = "fw-bold mb-1", "v1.6.0"),
            tags$p(class = "text-muted mb-1", "September 2026"),
            tags$p(class = "mb-1", tags$strong("Results can differ from v1.5.0"),
                   " where the correctness fixes below apply. They came from a review of the whole app."),
            tags$ul(class = "mb-0",
              tags$li(tags$strong("Correctness fix: "), "with the default linear-up/log-down method, a BLQ value ",
                      "set to 0 between measurable samples removed the area of the fall before it, so AUClast, ",
                      "AUC\u221E, CL/F, Vz/F, MRT and late partial AUCs were wrong"),
              tags$li(tags$strong("Correctness fix: "), "for an IV bolus with a pre-dose sample at time 0, C",
                      tags$sub("0"), " was not back-extrapolated and AUC was about 8% too low. Samples at or ",
                      "before time 0 are now set aside for an IV bolus"),
              tags$li(tags$strong("Correctness fix: "), "in a decimal-comma file, 12.500 was read as 12.5. A ",
                      "point now separates thousands there, and any other point is refused"),
              tags$li(tags$strong("Correctness fix: "), "subject IDs that restart in each sequence were merged ",
                      "into one subject, and a crossover without a Period column was analysed without a period ",
                      "term. The first is refused; the second gets no verdict"),
              tags$li(tags$strong("Correctness fix: "), "values set by a BLQ rule are no longer used for the ",
                      "half-life (ICH M13A). Rule 4 no longer imputes after the last measurable concentration, ",
                      "and a BLQ pre-dose sample is 0 under Rules 4 and 6"),
              tags$li(tags$strong("Correctness fix: "), "widened acceptance limits apply to Cmax only, unless ",
                      "you choose all metrics. A verdict is given only for the 90% confidence interval, and not ",
                      "when the pre-specified mixed model cannot be fitted"),
              tags$li(tags$strong("Correctness fix: "), "predicted Clast with chosen half-life points, Tlag with ",
                      "a zero inside the profile, Excel text after row 1000, units stated in the file, the CV ",
                      "the planner takes from a bioequivalence analysis, and Vss and MRT at steady state"),
              tags$li(tags$strong("Changed: "), "ICH M13A is cited; Cmax and AUC", tags$sub("0\u2013t"),
                      " are compared by default. New checks for a pre-dose value above 5% of Cmax, fewer than ",
                      "12 subjects and low AUC coverage, a Welch interval for parallel designs, and the trough at ",
                      "steady state as a metric"),
              tags$li(tags$strong("Changed: "), "settings stay when you leave a page, and results are cleared ",
                      "when a setting changes. Plots draw one line per profile, exports carry units, and the ",
                      "record's verdict includes file integrity"),
              tags$li(tags$strong("New: "), "an intended-use statement, a note on where uploaded data go, and ",
                      "the pipeline fingerprint on the About page. Better contrast, keyboard access and phone layout"),
              tags$li("Validation: 421 automated and 49 manual tests (was 361 and 49), with a section of regression tests for the ",
                      "review; 69 user requirements (was 63) with a risk assessment of real hazards; release files ",
                      "to check an installation against. User manual 1.7")
            )
          ),

          tags$div(
            class = "border-start border-3 border-secondary ps-3 mb-3",
            tags$h6(class = "fw-bold mb-1", "v1.5.0"),
            tags$p(class = "text-muted mb-1", "September 2026"),
            tags$p(class = "mb-1", tags$strong("Results do not change"),
                   " for analyses that do not use partial AUCs."),
            tags$ul(class = "mb-0",
              tags$li(tags$strong("New: partial AUCs. "),
                      "One Subject at a Time, All Subjects and Bioequivalence take intervals from your protocol, ",
                      "with an end at a time or at the last measurable concentration (t). They use the trapezoidal ",
                      "method of the analysis and are never extrapolated: an interval reaching past the last ",
                      "measurable concentration of a profile is left empty, with a note naming that profile. ",
                      "A cutoff between two samples is interpolated, which the app also reports"),
              tags$li(tags$strong("New: Cmax and Tmax within an interval. "),
                      "Both are observed values, without interpolation, and Cmax can be compared in ",
                      "Bioequivalence when the protocol asks for the peak inside a window"),
              tags$li(tags$strong("New: pivotal and supportive metrics. "),
                      "A pivotal interval receives a bioequivalence verdict, a supportive interval only its ratio ",
                      "and confidence interval. A metric with a value of zero in any profile receives no estimate ",
                      "and no verdict, because zero cannot be log-transformed and the profiles that would drop out ",
                      "are the low-exposure ones. The results table and the forest plot keep that metric, with the ",
                      "reason and the number of zero and missing profiles per treatment"),
              tags$li(tags$strong("New: "), "notes when an interval rests mainly on concentrations set by the BLQ ",
                      "rule, or on fewer than three measurable concentrations. At steady state an interval must lie ",
                      "within 0 to \u03C4; AUC\u03C4 itself is unchanged and is still completed to \u03C4 with \u03BBz"),
              tags$li(tags$strong("New: "), "Visualize Data can shade the intervals of the last analysis on the ",
                      "summary plot, and the Figure Record reproduces the shading"),
              tags$li(tags$strong("Analysis Record: "), "the intervals and their roles are recorded and recalculated ",
                      "by the reproduction script; a changed interval is reported as DIFFERENT. Partial AUCs are ",
                      "listed with the CDISC code AUCINT"),
              tags$li(tags$strong("Fix: "), "the reproduction script of a Figure Record for a summary plot stopped ",
                      "with an error, so that figure was never rebuilt"),
              tags$li("Validation: 361 automated and 49 manual tests (was 338 and 44), with a new section for ",
                      "partial AUCs; 63 user requirements (was 58)")
            )
          ),

          tags$div(
            class = "border-start border-3 border-secondary ps-3 mb-3",
            tags$h6(class = "fw-bold mb-1", "v1.4.0"),
            tags$p(class = "text-muted mb-1", "September 2026"),
            tags$p(class = "mb-1", tags$strong("Results can differ from v1.3.0"),
                   " for files with different doses per period, with BLQ text such as \"BLQ\" or \"ND\" when an LLOQ is set, ",
                   paste0("with profiles whose terminal fit is below the minimum R\u00b2 (half-life and derived parameters ",
                          "are now missing), with a replicate design, with treatments not named \"Reference\" and ",
                          "\"Test\", or with a confidence limit that rounds onto an acceptance limit, and for sample sizes ",
                          "of scaled methods. See the fixes below.")),
            tags$ul(class = "mb-0",
              tags$li(tags$strong("Correctness fix: "), paste0("when a subject received different doses in different periods (for example a ",
                             "dose-proportionality crossover), every period was analysed with the subject's highest dose, so ",
                             "clearance, volume and dose-normalised values of the lower-dose periods were wrong. Doses are ",
                             "now taken per profile")),
              tags$li(tags$strong("Correctness fix: "), paste0("BLQ text other than \"<x\" (for example \"BLQ\" or \"ND\") became a missing value instead of ",
                             "being handled by the selected BLQ rule. It is now handled as BLQ; \"NS\" (no sample) stays ",
                             "missing")),
              tags$li(tags$strong("Correctness fix: "), paste0("steady state: the dosing interval \u03C4 was guessed as last minus first sampling time, and ",
                             "AUC\u03C4 was AUC to the last sample. With a missing concentration at \u03C4 (for example BLQ) ",
                             "average concentration was too low, and without a pre-dose sample \u03C4 was wrong. You now ",
                             "enter \u03C4; AUC\u03C4 runs from 0 to \u03C4 (extrapolated when needed), CL/F and Vz/F use ",
                             "AUC\u03C4, and average concentration, trough, fluctuation and swing are reported in all paths, ",
                             "with AUC\u03C4 compared in Bioequivalence")),
              tags$li(tags$strong("Correctness fix: "), paste0("Plan a Study used an expected ratio of 95% for every method; the default now follows the method ",
                             "as in PowerTOST (90% for highly variable drugs, 97.5% for narrow therapeutic index drugs), ",
                             "which changes sample sizes considerably, and parallel designs ask for the total CV")),
              tags$li(tags$strong("Correctness fix: "), paste0("the minimum R\u00b2 for half-life was not applied to the results: half-life, AUC to infinity, ",
                             "CL/F, Vz/F and MRT were reported from any automatic fit, however poor, although the Methods and ",
                             "the Analysis Record said such fits were rejected. They are now left empty, with a note, unless ",
                             "the points were selected by hand")),
              tags$li(tags$strong("Correctness fix: "), "the Half-Life Review could show a different automatic fit (other points and half-life) than the one used in the results. It now shows NonCompart's own fit"),
              tags$li(tags$strong("Correctness fix: "), paste0("in One Subject at a Time, switching to another profile kept the previous result, so the result ",
                             "card, CSV and Analysis Record could combine one subject's parameters with another subject's ",
                             "data. Results are now cleared when the profile or the data change; batch and bioequivalence ",
                             "results are also cleared when new data are processed")),
              tags$li(tags$strong("Correctness fix: "), paste0("the bioequivalence analysis took the alphabetically first treatment as the Reference unless it ",
                             "was named \"Reference\", so with names such as New/Old or A/B the ratio and confidence interval ",
                             "could be inverted. You now choose the Reference treatment (it is suggested only for unambiguous ",
                             "names such as R or Ref), and the results table shows which treatments were compared")),
              tags$li(tags$strong("Correctness fix: "), paste0("Plan a Study ignored the Test product's variability for the EMA and FDA scaled methods and for ",
                             "narrow therapeutic index drugs, and used the Reference CV for both; sample sizes could be ",
                             "several times too small or too large. Both CVs are now used")),
              tags$li(tags$strong("Correctness fix: "), paste0("\"Use CV from my PK analysis\" filled the within-subject CV with the spread of Cmax across ",
                             "subjects, which includes the differences between subjects and inflates the sample size. It now ",
                             "offers the within-subject CV from the bioequivalence analysis")),
              tags$li(tags$strong("Correctness fix: "), "in the batch analysis of crossover data, dose-normalised parameters (for example Cmax/Dose) were divided by other subjects' doses. Each profile now uses its own subject's dose"),
              tags$li(tags$strong("Correctness fix: "), paste0("after a manual half-life adjustment, clearance and volume were recalculated without the unit ",
                             "conversion (for example 1000\u00d7 too small for mg with ng/mL), IV clearance and volume were ",
                             "not updated, and some related parameters kept old values. Adjustments are now recalculated by ",
                             "NonCompart itself, and they are kept when the analysis is run again")),
              tags$li(tags$strong("Correctness fix: "), paste0("the bioequivalence comparison accepted widened acceptance limits without checking that the ",
                             "point estimate lies within 80.00\u2013125.00%. This is now required by default for limits wider ",
                             "than 80\u2013125%; untick it only for comparisons that have no such rule, such as ",
                             "drug-interaction no-effect boundaries")),
              tags$li(tags$strong("Correctness fix: "), paste0("Tmax and untransformed parameters received a bioequivalence verdict based on a difference ",
                             "compared with percentage limits. They are now reported as a difference in their own units, ",
                             "without a verdict")),
              tags$li(tags$strong("Correctness fix: "), "Period and Sequence entered the statistical model as numbers instead of categories, which changes the result for designs with more than two periods"),
              tags$li(tags$strong("Correctness fix: "), "the acceptance verdict now uses the confidence limits rounded to two decimals, as shown in the table (FDA, Statistical Approaches to Establishing Bioequivalence, May 2026)"),
              tags$li(tags$strong("New: replicate designs. "), paste0("2\u00d72\u00d73, 2\u00d73\u00d73 and 2\u00d72\u00d74 studies are analysed correctly: each ",
                             "administration is its own profile. Results show the within-subject variability of the Reference ",
                             "and the EMA expanded limits it would imply, for information only; the app does not give a ",
                             "scaled verdict. Results agree with the replicateBE package on its 30 reference data sets")),
              tags$li(tags$strong("New: "), paste0("Plan a Study and Bioequivalence Testing now offer the same designs under the same names. A ",
                             "study where all subjects received the treatments in the same order is analysed as a paired ",
                             "comparison, without a bioequivalence verdict. The app warns when the selected design does not ",
                             "match the data")),
              tags$li(tags$strong("New: CDISC ADNCA datasets. "), paste0("The Upload page asks what kind of file you have. For a CDISC ADNCA dataset the app shows a ",
                             "summary, asks which time and analyte to use, applies the analysis flags and refuses datasets it ",
                             "cannot use safely. A standalone converter (converters/adnca_to_flat.R) does the same outside ",
                             "the app")),
              tags$li(tags$strong("New: CDISC parameter codes. "), paste0("Results, downloads and Analysis Records list the official CDISC code of each parameter, from ",
                             "CDISC SDTM Controlled Terminology release 2026-03-27. This is a code lookup only; results are ",
                             "not SDTM PP datasets")),
              tags$li(tags$strong("New: safety checks on upload. "), paste0("The app refuses CDISC-style files in the simple upload, mixed units, dates or clock times in ",
                             "the Time column, time measured from the first dose instead of the dose of each profile, and ",
                             "stacked profiles. Files with a decimal comma and BLQ text are now read correctly")),
              tags$li(tags$strong("Analysis Record: "), paste0("every record now contains the app's own data-processing code, and the app runs the reproduction ",
                             "script when the record is created and reports whether it matches. Records state the settings ",
                             "actually used (including per-profile doses and bioequivalence settings) and which model was ",
                             "fitted. Previously, the reproduction script failed for files with a semicolon separator or ",
                             "decimal comma, and for molar units it reported a match while clearance and volume were missing")),
              tags$li(paste0("Data Preparation Guide revised: corrected statements on the Sequence column, BLQ rules and data ",
                             "quality messages, consistent advice on actual and nominal times, new tabs for drug interaction ",
                             "studies and CDISC ADNCA datasets, sorted replicate examples, and three more example files ",
                             "(parallel groups, 2\u00d72\u00d74 replicate, ADNCA). User manual 1.5 updated to match. ",
                             "Half-life compared in Bioequivalence is now reported as a ratio with its confidence interval, ",
                             "without a YES/NO verdict, because it is not a bioequivalence endpoint. Smaller fixes: a warning ",
                             "when no Subject column is recognised (the app would otherwise pre-select another column as ",
                             "Subject); the warning for a missing Sequence column no longer claims the confidence interval is ",
                             "affected; an empty LLOQ field no longer closes the app; the figure legend now describes the ",
                             "error bars as geometric SD (not geometric CV%); help texts no longer mention regulatory ",
                             "submissions; the Statistical Methods page describes the slope selection, R\u00b2 rule, widened ",
                             "limits, rounding and simulations as implemented; exported batch summary statistics and the ",
                             "Analysis Record now give crossover summaries per treatment, as on screen; confidence interval ",
                             "columns are labelled with the chosen level instead of always 90%; the About page no longer ",
                             "lists the unused ncar package; the batch results table left out Cmax, AUC, half-life, CL/F and ",
                             "Vz/F in its default view; spaces around subject or treatment names created extra levels; ",
                             "subject counts in crossovers now include only subjects with both treatments; a failed mixed ",
                             "model is reported instead of silently replaced")),
              tags$li("Validation: 338 automated and 44 manual tests (was 191 and 32), including comparisons with replicateBE and PowerTOST and a check that every record reproduces")
            )
          ),

          tags$div(
            class = "border-start border-3 border-secondary ps-3 mb-3",
            tags$h6(class = "fw-bold mb-1", "v1.3.0"),
            tags$p(class = "text-muted mb-1", "September 2026"),
            tags$ul(class = "mb-0",
              tags$li(tags$strong("Correctness fix: "), paste0("when a Dose column was mapped and a Treatment column was present, doses were matched to ",
                             "profiles by position rather than by subject. With ten or more subjects the ordering diverged ",
                             "and each subject could be assigned another subject's dose, giving wrong CL/F, Vz/F and ",
                             "dose-normalised parameters while Cmax, AUC and half-life appeared normal. Doses are now matched ",
                             "by subject ID")),
              tags$li(tags$strong("Correctness fix: "), "per-subject dosing from a Dose column now works in crossover designs, where it previously stopped with a generic \"NCA failed\" message"),
              tags$li(tags$strong("Correctness fix: "), paste0("the reproducibility script shipped in the Complete Analysis Record did not reproduce the app ",
                             "for two cases: per-subject doses (every subject received the highest dose in the file) and text ",
                             "entries below the limit of quantification such as \"<0.5\" (silently dropped instead of ",
                             "imputed). Both are corrected, and a validation test now executes the shipped script and ",
                             "compares it against the app")),
              tags$li(tags$strong("Correctness fix: "), paste0("the BLQ rules that depend on sample order (rules 1, 5 and 6) grouped by subject only, so in a ",
                             "crossover they ran across a subject's Test and Reference periods at once. They now apply to ",
                             "each profile separately, and always in time order rather than file order")),
              tags$li(tags$strong("Units are now selected, not typed: "), paste0("the concentration and dose units drive a real conversion factor for clearance and volume inside ",
                             "the NCA engine. Free-text entry allowed unsupported spellings such as \u00b5g/mL or mcg/mL, ",
                             "which failed with an unhelpful \"NCA failed\" message. Units are chosen from validated lists, ",
                             "mixed molar and mass units are checked, and a molecular weight can now be entered so molar ",
                             "assays return clearance and volume")),
              tags$li("Data-quality advice for duplicate time points no longer suggests averaging replicate samples, which would be wrong for a file containing more than one analyte"),
              tags$li("Ten regression tests added (191 automated tests in total), each reproducing one of the defects above")
            )
          ),

          tags$div(
            class = "border-start border-3 border-secondary ps-3 mb-3",
            tags$h6(class = "fw-bold mb-1", "v1.2.8"),
            tags$p(class = "text-muted mb-1", "August 2026"),
            tags$ul(class = "mb-0",
              tags$li(paste0("Replaced “conservative” with “conventional” in the Expected Test/Reference ratio help ",
                             "text: assuming a 95% ratio is not universally conservative, since a larger true difference from ",
                             "100% still needs a larger sample size regardless of what was assumed for planning")),
              tags$li(paste0("Renamed the Plan a Study design labelled “Williams design (3-sequence, 3-period)” to ",
                             "“3-sequence partial replicate (2x3x3)”: a true Williams design needs at least 3 treatments ",
                             "and, for 3 treatments, 6 sequences (PowerTOST's 3x6x3), not the 2-treatment, 3-sequence design ",
                             "(PowerTOST's 2x3x3) this option actually runs"))
            )
          ),

          tags$div(
            class = "border-start border-3 border-secondary ps-3 mb-3",
            tags$h6(class = "fw-bold mb-1", "v1.2.7"),
            tags$p(class = "text-muted mb-1", "June 2026"),
            tags$ul(class = "mb-0",
              tags$li(paste0("Corrected the Plan a Study note for narrow therapeutic index (NTID) drugs: the FDA method is ",
                             "reference-scaled, not fixed. The acceptance limits are computed from the Reference product's ",
                             "within-subject variability, equalling 90.00–111.11% only at a Reference CV of about 10% (σwR ",
                             "= 0.10), tightening below and widening above, capped at 80.00–125.00%")),
              tags$li("Removed two disabled input fields that displayed 0.90 and 1.111 as if they were fixed NTID limits, which reinforced the incorrect impression"),
              tags$li("No change to any calculation: sample size and power already used PowerTOST's reference-scaled NTID method; only the explanatory text was wrong"),
              tags$li(paste0("Removed the unsupported “(FDA recommended)” attribution from the Expected Test/Reference ",
                             "ratio help text; no FDA guidance document could be located that specifically recommends this ",
                             "default"))
            )
          ),

          tags$div(
            class = "border-start border-3 border-secondary ps-3 mb-3",
            tags$h6(class = "fw-bold mb-1", "v1.2.6"),
            tags$p(class = "text-muted mb-1", "June 2026"),
            tags$ul(class = "mb-0",
              tags$li(paste0("Critical fix: the app could hang on launch or during analysis when run from an interactive R ",
                             "session (e.g. RStudio) — NonCompart's automatic terminal-slope routine falls into an ",
                             "interactive base-graphics picker (“Choose points for terminal slope”) for poor-fit ",
                             "profiles, which blocks the app. NCA calls now pass R²adj = 0 so this interactive picker is ",
                             "never invoked; the automatic best-adjusted-R² slope is used and the user's R² threshold is ",
                             "applied by the app's own half-life review. Verified identical results for well-behaved profiles")),
              tags$li(paste0("The startup engine self-test no longer executes an NCA (which could itself trigger the ",
                             "interactive picker); it now verifies the engine's lazy-load database loads, without running any ",
                             "analysis")),
              tags$li("Reproducibility scripts updated to match (R²adj = 0) so a downloaded script also never opens the interactive picker"),
              tags$li("No change to NCA, bioequivalence, or power results for valid data")
            )
          ),

          tags$div(
            class = "border-start border-3 border-secondary ps-3 mb-3",
            tags$h6(class = "fw-bold mb-1", "v1.2.5"),
            tags$p(class = "text-muted mb-1", "June 2026"),
            tags$ul(class = "mb-0",
              tags$li(paste0("Engine self-test at startup: the app now actually runs the NCA engine (not just reads its ",
                             "version), so a corrupt or stale NonCompart install — e.g. a “lazy-load database is ",
                             "corrupt” error after the package was updated mid-session — is caught immediately with a ",
                             "clear ‘restart R’ message instead of a confusing mid-analysis failure")),
              tags$li(paste0("Clearer NCA errors: a lazy-load/engine failure in Batch and Bioequivalence now shows the real ",
                             "cause and fix (restart R — in RStudio, Session → Restart R) instead of the misleading ",
                             "‘NCA failed. Check settings.’")),
              tags$li("No change to NCA, bioequivalence, or power calculations")
            )
          ),

          tags$div(
            class = "border-start border-3 border-secondary ps-3 mb-3",
            tags$h6(class = "fw-bold mb-1", "v1.2.4"),
            tags$p(class = "text-muted mb-1", "June 2026"),
            tags$ul(class = "mb-0",
              tags$li(paste0("New: the app now detects the installed NonCompart engine version at startup and reports a clear ",
                             "compatibility status (Validated / Compatible / Update recommended / Not installed) in the About ",
                             "→ Runtime Environment panel")),
              tags$li(paste0("An old or missing NonCompart engine now triggers a plain-language warning with the fix ",
                             "(install.packages(\"NonCompart\")) instead of a cryptic NCA error; the launch script prints the ",
                             "same compatibility note")),
              tags$li("No change to NCA, bioequivalence, or power calculations")
            )
          ),

          tags$div(
            class = "border-start border-3 border-secondary ps-3 mb-3",
            tags$h6(class = "fw-bold mb-1", "v1.2.3"),
            tags$p(class = "text-muted mb-1", "June 2026"),
            tags$ul(class = "mb-0",
              tags$li(paste0("Bug fix: NCA no longer fails (“NCA failed” / “Check input types!”) under NonCompart ",
                             "0.8.0, which strictly rejects non-numeric input. run_nca (batch + bioequivalence) and the ",
                             "single-subject NCA now coerce time, concentration, dose, duration, and MW to numeric — and ",
                             "sort by numeric time — before calling NonCompart, so analysis is robust to character-typed ",
                             "columns from any upload path, locale, or package version")),
              tags$li(paste0("Single-subject (uploaded mode): profile time/concentration are coerced and numerically sorted ",
                             "at the source, fixing a lexicographic-ordering hazard (“12” before “2”) on character ",
                             "columns")),
              tags$li(paste0("Validation: added regression test NCA-ED-07 (run_nca on character-typed time/concentration must ",
                             "match the numeric result) — the gap that let this reach release, since all prior NCA fixtures ",
                             "were numeric")),
              tags$li("No change to NCA, bioequivalence, or power results for valid numeric data")
            )
          ),

          tags$div(
            class = "border-start border-3 border-secondary ps-3 mb-3",
            tags$h6(class = "fw-bold mb-1", "v1.2.2"),
            tags$p(class = "text-muted mb-1", "June 2026"),
            tags$ul(class = "mb-0",
              tags$li(paste0("Analysis records now carry a three-way SHA-256 integrity manifest (data_integrity.txt) ",
                             "fingerprinting the source data, the analysis settings, and the results — every artefact ",
                             "independently verifiable for traceability")),
              tags$li(paste0("Reproducibility scripts now self-verify: they re-check the source-data SHA-256 against the ",
                             "recorded value and automatically compare their output against the app's results ",
                             "(app_results_reference.csv), printing a MATCH / DIFFERENT verdict")),
              tags$li("Figure Records gained a matching three-way manifest (source data, figure settings, figure) and a visual-comparison instruction in reproduce_figure.R"),
              tags$li(paste0("Validation: NCA all-zero / single-point edge tests now assert graceful handling (degenerate ",
                             "profile → NULL, no crash); version-display check made robust to line breaks; suite passes ",
                             "with no failures")),
              tags$li("Documentation: README Complete Analysis Record section updated to cover all four analysis paths, the Figure Record, the three-way manifest, and the automated comparison")
            )
          ),

          tags$div(
            class = "border-start border-3 border-secondary ps-3 mb-3",
            tags$h6(class = "fw-bold mb-1", "v1.2.1"),
            tags$p(class = "text-muted mb-1", "June 2026"),
            tags$ul(class = "mb-0",
              tags$li("Complete Analysis Record now available consistently across all four analysis paths (Visualize, One Subject, All Subjects, Bioequivalence)"),
              tags$li(paste0("New: Visualize Data path generates a full Figure Record — the exported figure, figure ",
                             "settings (JSON), a standalone R script that reproduces the plot from the data, a SHA-256 ",
                             "data-integrity hash, an HTML provenance summary, and a copy of the original data")),
              tags$li(paste0("Discoverability: the ‘Generate Analysis Record’ action is now a clearly visible, ",
                             "consistently placed panel (with an info tooltip) on every analysis tab — no longer hidden ",
                             "inside a collapsed menu or sub-tab, while remaining visually secondary to each tab’s primary ",
                             "action")),
              tags$li(paste0("One Subject at a Time: analysis record unified onto the shared export engine — the settings ",
                             "JSON now records the BLQ rule, LLOQ, full package list, and schema version (previously a ",
                             "reduced subset)")),
              tags$li(paste0("Reproducibility fix: the single-subject reproduction script now uses the analyst’s chosen ",
                             "minimum R² threshold for half-life (previously hardcoded to 0.70) and reproduces any manual ",
                             "lambda-z (terminal phase) adjustment")),
              tags$li("Internal: shared record-zip helper and schema_version (1.2.1) used by all record generators; no change to NCA, bioequivalence, or power calculations")
            )
          ),

          tags$div(
            class = "border-start border-3 border-secondary ps-3 mb-3",
            tags$h6(class = "fw-bold mb-1", "v1.2"),
            tags$p(class = "text-muted mb-1", "April 2026"),
            tags$ul(class = "mb-0",
              tags$li("New workflow path: Visualize Data (path 3) \u2014 publication-ready concentration-time plots"),
              tags$li("Spaghetti plot: individual PK profiles with flexible colour-by options (Subject, Treatment, Period, Sequence)"),
              tags$li("Summary plot: geometric mean \u00b1 geometric CV% with optional arithmetic mean \u00b1 SD; treatment overlay for crossover/BE data"),
              tags$li("Export to PNG, PDF, or SVG with user-defined dimensions (2\u201320 inches) and resolution (150/300/600 DPI)"),
              tags$li("Log\u2081\u2080 Y-axis toggle on all plots; zero/BLQ observations excluded from geometric mean with visible count note"),
              tags$li("Dose-normalized display (C/Dose) when a Dose column is mapped"),
              tags$li("Three colour palettes: default (app palette), Okabe-Ito colorblind-safe, grayscale"),
              tags$li("Visualization settings appended to Complete Analysis Record JSON when downloaded in the same session"),
              tags$li("Hub restructured from 2+3 to 3+3 card grid; workflow paths renumbered 1\u20136"),
              tags$li("App designed by Rob ter Heine, Radboud Applied Pharmacometrics"),
              tags$li("Version bump to 1.2; validation suite updated with URS-VIZ-01 through URS-VIZ-08 (supportive class)"),
              tags$li(tags$em(class = "text-muted", "Post-launch maintenance updates:")),
              tags$li(paste0("Bug fixes: BLQ Rule 5 crash when all concentrations are NA (which.max guard); LLOQ hard-stop ",
                             "when BLQ text present and LLOQ = 0; degenerate profile filter in run_nca (<3 positive values ",
                             "excluded with persistent amber note); R\u00B2adj division-by-zero in 2-point lambda-z; BLQ Rule ",
                             "6 label corrected to \u2018before first quantifiable\u2019 throughout")),
              tags$li(paste0("Export fixes: composite key column names wrapped in deparse() in generated R script; zip ",
                             "archive no longer calls setwd() globally (system2 primary, withr::with_dir fallback); ",
                             "schema_version field added to analysis_settings.json")),
              tags$li(paste0("Lambda-z refactor: shared recalculate_lambda_z() helper in nca_helpers.R; all three modules ",
                             "(single NCA, batch NCA, BE) use identical regression, R\u00B2adj, and validation logic; R\u00B2 ",
                             "threshold slider now wired to all estimate_lambda_z() calls in the half-life review inspector")),
              tags$li("Data quality: large sampling gap warning (>24 h within a profile, crossover-aware); time gap check per subject and per treatment period"),
              tags$li("Upload: one-click \u2018Apply LLOQ = X and process\u2019 button when LLOQ is auto-detected from BLQ text entries; reformulate() replaces as.formula(paste()) for safe column name handling"),
              tags$li("Batch NCA: AUCPEO >20% flagged in amber in parameter table; excluded profiles displayed as persistent amber note above results tabs"),
              tags$li(paste0("Bioequivalence: steady-state checkbox added (AUC\u03C4 as primary parameter); balanced design ",
                             "pre-check with persistent amber warning; design summary card after NCA run; warnings from ",
                             "run_nca surfaced via withCallingHandlers")),
              tags$li("Plan a Study: 3-step guided flow; CV, GMR, and power entered as percentages; valid design list prevents invalid combinations; NTID locked to 4-period replicate"),
              tags$li("UI: User Manual PDF downloadable from navigation bar; PharmaKinEx references removed from codebase")
            )
          ),
          
          tags$div(
            class = "border-start border-3 border-secondary ps-3 mb-3",
            tags$h6(class = "fw-bold mb-1", "v1.1"),
            tags$p(class = "text-muted mb-1", "April 2026"),
            tags$ul(class = "mb-0",
              tags$li("Bioequivalence module: configurable R\u00B2 threshold for half-life estimation (was hardcoded to 0.70)"),
              tags$li("Bioequivalence module: half-life review with interactive point selection, \u03BBz plot, and recalculation"),
              tags$li("Bioequivalence module: individual profiles tab (per-subject panels with Test vs Reference overlay, paginated)"),
              tags$li("Lambda-z override log in Complete Analysis Record (both batch NCA and BE): overrides logged in settings JSON, applied in reproducibility script, and displayed in HTML summary"),
              tags$li("Design mismatch detection: warns when single-sequence data is used with a multi-sequence crossover design"),
              tags$li("Defensive fixes: log-scale plot crash with zero concentrations, R\u00B2adj division by zero with 2 points, negative \u03BBz rejection, infusion duration validation"),
              tags$li("Forest plot rendering fix (overlapping axis labels)"),
              tags$li("Crossover-aware duplicate time check (no longer flags time = 0 across periods)"),
              tags$li("Three original test suites (249 tests) replaced by consolidated validation script (183 tests) aligned with IQ/OQ/PQ protocol"),
              tags$li("Draft validation package available on GitHub: URS, IQ/OQ/PQ protocol, automated validation script, package risk assessment per pharmaR framework")
            )
          ),
          
          tags$div(
            class = "border-start border-3 border-secondary ps-3 mb-3",
            tags$h6(class = "fw-bold mb-1", "v1.0 \u2014 First Stable Release"),
            tags$p(class = "text-muted mb-1", "April 2026"),
            tags$ul(class = "mb-0",
              tags$li(paste0("Complete Analysis Record export in all three analysis paths: self-contained zip with results, ",
                             "standalone R reproducibility script, data integrity hash (SHA-256), analysis settings (JSON), ",
                             "and HTML summary document")),
              tags$li("BLQ Rule 6 added (first BLQ \u2192 LLOQ/2, rest \u2192 zero) for drugs with absorption lag"),
              tags$li("Fixed-order crossover design (all subjects same sequence) with paired analysis"),
              tags$li("Steady-state display: AUC\u03C4 as primary parameter, AUC\u221E hidden, CL/F correctly derived from AUC\u03C4"),
              tags$li("Drug\u2013drug interaction studies: analysable via the BE path with customisable acceptance limits"),
              tags$li("Individual profiles grid converted to interactive plotly with pagination (12 subjects per page)"),
              tags$li("Example datasets (theophylline PK, crossover BE) downloadable from the Data Preparation Guide"),
              tags$li("Clear button for manual data entry in single-subject analysis"),
              tags$li("Data Guide discoverability: nudge on hub screen and in the upload tab"),
              tags$li("BLQ text entries with LLOQ=0 now block processing with auto-detection of LLOQ from '<X' entries"),
              tags$li("Duplicate time points upgraded from warning to error"),
              tags$li("Input validation: dose > 0 in all paths, CV/GMR/alpha guards in power module, treatment must have exactly 2 levels for BE"),
              tags$li("State reset on new file upload; memory cleanup (gc) after NCA"),
              tags$li("Platform-independent file handling (no hardcoded upload paths)"),
              tags$li("Data guide expanded: 10 scenario tabs covering all supported study designs"),
              tags$li("Expert-reviewed statistical methods page (medical writer, biostatistician, pharmacokineticist)"),
              tags$li("User manual v1.2 with theoretical background, statistical methods, DDI guidance, and regulatory references"),
              tags$li("249 automated tests across 3 validation suites")
            )
          ),
          
          tags$div(
            class = "border-start border-3 border-secondary ps-3 mb-3",
            tags$h6(class = "fw-bold mb-1", "v0.9 \u2014 Feature Complete"),
            tags$p(class = "text-muted mb-1", "March 2026"),
            tags$ul(class = "mb-0",
              tags$li("Built-in Data Preparation Guide with 8 scenario tabs and example datasets"),
              tags$li("BE parameter checkboxes with friendly names and pre-populated defaults"),
              tags$li("Improved half-life plot: clean tooltips, inline colour legend, no label overlap"),
              tags$li("Fixed startup crash caused by NULL input in module server evaluation"),
              tags$li("Fixed conditionalPanel double-namespacing across all modules"),
              tags$li("Fixed manual data entry using proper Shiny textAreaInput binding"),
              tags$li("Summary statistics table now grouped by Treatment for crossover studies; added Q1 (25%) and Q3 (75%) columns"),
              tags$li("Boxplot now faceted by Treatment for crossover data"),
              tags$li("Elimination rate constant (\u03BBz) and points used added to default parameter table"),
              tags$li("Parameter table headers now include units (e.g., Cmax (ng/mL), Half-Life (h))"),
              tags$li("BE confidence interval table now shows values to 2 decimal places"),
              tags$li("Visualization: configurable x-axis tick spacing; BLQ exclusion note adapts to selected summary statistic")
            )
          ),
          
          tags$div(
            class = "border-start border-3 border-secondary ps-3 mb-3",
            tags$h6(class = "fw-bold mb-1", "v0.5 \u2014 Hub Architecture"),
            tags$p(class = "text-muted mb-1", "March 2026"),
            tags$ul(class = "mb-0",
              tags$li("Redesigned from linear 6-tab layout to 5 independent workflow paths with central hub"),
              tags$li("Path 1: Plan a Study (Power & Sample Size) \u2014 standalone, no data needed"),
              tags$li("Path 2: Upload & Check Data \u2014 shared data gateway with 20+ quality checks"),
              tags$li("Path 3: Analyze One Subject at a Time \u2014 with manual data entry and Previous/Next navigation"),
              tags$li("Path 4: Analyze All Subjects (Batch NCA) \u2014 summary statistics, individual grid, half-life review"),
              tags$li("Path 5: Bioequivalence Testing \u2014 complete workflow from NCA to 90% CI to conclusion"),
              tags$li("About & Packages page with runtime environment and all R package references")
            )
          ),
          
          tags$div(
            class = "border-start border-3 border-secondary ps-3 mb-3",
            tags$h6(class = "fw-bold mb-1", "v0.1 \u2014 Initial Release"),
            tags$p(class = "text-muted mb-1", "March 2026"),
            tags$ul(class = "mb-0",
              tags$li("Non-compartmental analysis engine (NonCompart)"),
              tags$li("5 BLQ handling rules"),
              tags$li("Bioequivalence ANOVA with fixed and mixed-effects models"),
              tags$li("PowerTOST integration for sample size and power"),
              tags$li("Crossover data handling with composite Subject||Treatment key"),
              tags$li("Contextual help system with 25+ plain-language popovers"),
              tags$li("153 automated validation tests")
            )
          )
        )
      )
    )
  }
  
  # === EXAMPLE DATASET DOWNLOADS ================================================
  output$dl_example_theoph <- downloadHandler(
    filename = function() "example_theoph.csv",
    content = function(file) file.copy("data/example_theoph.csv", file)
  )
  output$dl_example_be <- downloadHandler(
    filename = function() "example_be_crossover.csv",
    content = function(file) file.copy("data/example_be_crossover.csv", file)
  )
  output$dl_example_parallel <- downloadHandler(
    filename = function() "example_be_parallel.csv",
    content = function(file) file.copy("data/example_be_parallel.csv", file)
  )
  output$dl_example_blq <- downloadHandler(
    filename = function() "example_blq.csv",
    content = function(file) file.copy("data/example_blq.csv", file)
  )
  output$dl_example_parallel_cov <- downloadHandler(
    filename = function() "example_be_parallel_covariates.csv",
    content = function(file) file.copy("data/example_be_parallel_covariates.csv", file)
  )
  output$dl_example_replicate_hvd <- downloadHandler(
    filename = function() "example_be_replicate_hvd.csv",
    content = function(file) file.copy("data/example_be_replicate_hvd.csv", file)
  )
  output$dl_example_replicate <- downloadHandler(
    filename = function() "example_be_replicate_2x2x4.csv",
    content = function(file) file.copy("data/example_be_replicate_2x2x4.csv", file)
  )
  output$dl_example_adnca <- downloadHandler(
    filename = function() "example_adnca.csv",
    content = function(file) file.copy("data/example_adnca.csv", file)
  )
  
  # === MODULE SERVERS ========================================================
  path_power_server("path_power", shared)
  path_data_server("path_data", shared)
  path_single_nca_server("path_single_nca", shared)
  path_multi_nca_server("path_multi_nca", shared)
  path_be_server("path_be", shared)
  path_viz_server("path_viz", shared)
}

if (gxp_enabled()) {
  shinyApp(ui = gxp_secure_ui(ui), server = gxp_server(server),
           onStart = function() { gxp_app_started(); onStop(gxp_app_stopped) })
} else {
  shinyApp(ui = ui, server = server)
}
