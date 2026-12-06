# ============================================================================
# NCA Assistant — Path 1: Plan a Study (Power & Sample Size)  v1.2
# ============================================================================
# Redesigned with a guided three-step flow.
# Study type embeds regulatory agency context (no separate agency selector).
# CV is entered as a percentage (e.g., 20 for 20%) — converted internally.
# Invalid design/type combinations are prevented, not caught after the fact.
# Dose-proportionality and non-inferiority removed (out of scope).

path_power_ui <- function(id) {
  ns <- NS(id)

  tags$div(
    class = "container-fluid py-3",
    style = "max-width: 1200px; margin: 0 auto;",

    tags$h4(class = "fw-bold mb-1",
            icon("calculator", class = "text-info me-2"),
            "Plan a Study \u2014 Power & Sample Size"),
    tags$p(class = "text-muted mb-3",
           "Calculate how many subjects you need, or check the probability of ",
           "success for a planned study. No data upload required."),

    layout_sidebar(
      fillable = FALSE,

      # ======= SIDEBAR =======================================================
      sidebar = sidebar(
        title = tagList("Settings", help_what_is_power),
        width = 420,
        open  = TRUE,

        # ---------------------------------------------------------------
        # STEP 1: What do you want to calculate?
        # ---------------------------------------------------------------
        card(
          card_header(class = "bg-primary text-white",
                      "Step 1: What do you want to calculate?"),
          card_body(
            radioButtons(
              ns("calc_mode"), label = NULL,
              choices = c(
                "How many subjects do I need? (find sample size)" = "sample_size",
                "What is the chance of success for my planned study? (calculate power)" = "power"
              ),
              selected = "sample_size"
            )
          )
        ),

        # ---------------------------------------------------------------
        # STEP 2: What kind of study?
        # ---------------------------------------------------------------
        card(
          card_header(class = "bg-primary text-white",
                      "Step 2: What kind of study?"),
          card_body(
            radioButtons(
              ns("analysis_type"), label = NULL,
              # choiceNames, not vector names: a name with a non-ASCII
              # character cannot be translated in a C locale
              choiceNames = list(
                "Standard bioequivalence  (80\u2013125% limits, any region)",
                "Highly variable drug \u2014 EMA / WHO  (widened limits, replicate design)",
                "Highly variable drug \u2014 US FDA  (scaled approach, replicate design)",
                "Narrow therapeutic index drug \u2014 US FDA  (tighter limits, 4-period replicate)"),
              choiceValues = list("abe", "abel", "rsabe", "ntid"),
              selected = "abe"
            ),
            uiOutput(ns("type_desc"))
          )
        ),

        # ---------------------------------------------------------------
        # STEP 3: Study design (filtered to valid options)
        # ---------------------------------------------------------------
        card(
          card_header(class = "bg-primary text-white",
                      "Step 3: Study design"),
          card_body(
            uiOutput(ns("design_ui"))
          )
        ),

        # ---------------------------------------------------------------
        # Parameters
        # ---------------------------------------------------------------
        card(
          card_header(class = "bg-primary text-white", "Parameters"),
          card_body(

            # Sample size mode: target power
            conditionalPanel(
              condition = sprintf("input['%s'] == 'sample_size'", ns("calc_mode")),
              numericInput(ns("target_power"),
                           "Target power — e.g., 80 means 80% chance of success (%)",
                           value = 80, min = 50, max = 99.9, step = 1)
            ),

            # Power mode: number of subjects
            conditionalPanel(
              condition = sprintf("input['%s'] == 'power'", ns("calc_mode")),
              numericInput(ns("n_subjects"),
                           "Total number of subjects in your study",
                           value = 24, min = 4, step = 2)
            ),

            # Expected T/R ratio
            numericInput(ns("theta0"),
                         tagList("Expected Test/Reference ratio (%)",
                                 help_theta0),
                         value = 95, min = 50, max = 200, step = 1),
            tags$p(class = "text-muted small mt-n2 mb-2",
                   "95 means you expect the Test to be 95% of the Reference. ",
                   "The default follows the method: 95 for standard bioequivalence, 90 for highly ",
                   "variable drugs, 97.5 for narrow therapeutic index drugs (as in PowerTOST)."),

            # Main CV
            numericInput(ns("cv"),
                         tagList("Within-subject variability (CV %)", help_cv),
                         value = 20, min = 1, max = 200, step = 1),
            tags$p(class = "text-muted small mt-n2 mb-2",
                   "Enter as a percentage: 20 means 20% variability. ",
                   "Find this from a pilot study, literature, or your NCA results."),

            # CV from NCA bridge
            uiOutput(ns("cv_from_nca")),

            # CVwr — only for HVD/NTID
            conditionalPanel(
              condition = sprintf(
                "['abel','rsabe','ntid'].includes(input['%s'])",
                ns("analysis_type")),
              numericInput(ns("cv_wr"),
                           tagList("Within-subject CV of the Reference product (%)",
                                   help_cv_wr),
                           value = 30, min = 1, max = 200, step = 1),
              tags$p(class = "text-muted small mt-n2 mb-2",
                     "For scaled approaches, you also need the variability of the ",
                     "Reference formulation specifically. ",
                     "If unknown, use the same value as CV above.")
            ),

            # Advanced: limits + alpha — content adapts to study type
            tags$details(
              tags$summary(
                class  = "fw-semibold small mb-1",
                style  = "cursor: pointer;",
                icon("sliders", class = "me-1"),
                "Advanced: acceptance limits & significance level"
              ),
              uiOutput(ns("limits_ui"))
            )
          )
        ),

        # Calculate button
        actionButton(ns("btn_calc"), "Calculate",
                     class = "btn-success btn-lg w-100",
                     icon  = icon("calculator"))
      ),

      # ======= RESULTS =======================================================
      tagList(
        uiOutput(ns("result_cards")),

        navset_card_tab(
          title = "Detailed Results",

          nav_panel(
            "Power vs. Number of Subjects",
            icon = icon("chart-line"),
            tags$p(class = "text-muted small",
                   "Shows how the probability of concluding bioequivalence ",
                   "increases with more subjects. The red dashed line is your target power."),
            plotlyOutput(ns("power_curve"), height = "420px")
          ),

          nav_panel(
            "Sample Size vs. Variability",
            icon = icon("table-cells"),
            tags$p(class = "text-muted small",
                   "Shows how the required number of subjects changes across ",
                   "different variability levels. A wider CV requires more subjects."),
            plotlyOutput(ns("sensitivity_plot"), height = "420px")
          ),

          nav_panel(
            "Calculation Summary",
            icon = icon("info-circle"),
            verbatimTextOutput(ns("result_text"))
          )
        )
      )
    )
  )
}


# =============================================================================
# SERVER
# =============================================================================

path_power_server <- function(id, shared) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ---- Resolve NTID function names (renamed between PowerTOST versions) ---
    # Older versions: sampleN.NTIDFDA / power.NTIDFDA
    # Newer versions: sampleN.NTID   / power.NTID
    ntid_sampleN <- if (existsFunction("sampleN.NTIDFDA")) sampleN.NTIDFDA
                    else if (existsFunction("sampleN.NTID")) sampleN.NTID
                    else NULL
    ntid_power   <- if (existsFunction("power.NTIDFDA"))  power.NTIDFDA
                    else if (existsFunction("power.NTID"))  power.NTID
                    else NULL

    # ---- Valid designs per analysis type ------------------------------------
    # Built from the shared design registry (R/designs.R), so the planner and
    # the BE analysis always offer the same designs under the same names.
    valid_designs <- list(
      abe   = planner_designs("abe"),
      abel  = planner_designs("abel"),
      rsabe = planner_designs("rsabe"),
      ntid  = planner_designs("ntid")
    )

    default_design <- list(
      abe  = "2x2",
      abel = "2x2x4",
      rsabe = "2x2x4",
      ntid = "2x2x4"
    )

    # ---- Design selector (filtered to valid options) ------------------------
    output$design_ui <- renderUI({
      atype   <- input$analysis_type %||% "abe"
      choices <- valid_designs[[atype]]
      def     <- default_design[[atype]]
      tagList(
        selectizeInput(ns("design"), label = NULL,
                       choices  = setNames(names(choices), choices),
                       selected = def,
                       options  = list(dropdownParent = "body")),
        if (atype == "ntid") {
          tags$p(class = "text-muted small fst-italic",
                 "The FDA NTID method requires a 4-period replicate design.")
        } else if (atype == "rsabe") {
          tags$p(class = "text-muted small fst-italic",
                 "FDA RSABE covers the 3-period partial replicate (2x3x3) and 4-period full replicate (2x2x4) designs.")
        } else if (atype == "abel") {
          tags$p(class = "text-muted small fst-italic",
                 "EMA ABEL requires a replicate design (2x2x3, 2x3x3 or 2x2x4) so that ",
                 "within-subject variability of the Reference can be estimated.")
        } else {
          tags$p(class = "text-muted small fst-italic",
                 "For standard bioequivalence, all designs are available. ",
                 "The standard 2-period crossover is the most commonly used.")
        }
      )
    })

    # ---- Study type description (with limits) --------------------------------
    output$type_desc <- renderUI({
      atype <- input$analysis_type %||% "abe"
      switch(atype,
        "abe" = tagList(
          tags$p(class = "text-muted small fst-italic mt-1 mb-1",
                 "The standard approach used by all regulatory agencies. ",
                 "Tests whether the 90% confidence interval of the Test/Reference ",
                 "ratio falls entirely within fixed limits."),
          tags$div(
            class = "alert alert-light py-2 small mb-0",
            style = "border-left: 3px solid #3498DB;",
            icon("info-circle", class = "text-info me-1"),
            tags$strong("Acceptance limits: "), "80\u2013125%",
            tags$span(class = "text-muted ms-2",
                      "(both the lower and upper CI bound must fall within this range)")
          )
        ),
        "abel" = tagList(
          tags$p(class = "text-muted small fst-italic mt-1 mb-1",
                 "For drugs whose Reference has a within-subject CV above 30%. ",
                 "The EMA and WHO allow the acceptance limits to widen based on ",
                 "the measured variability of the Reference product. ",
                 "Requires a replicate or 3-period design."),
          tags$div(
            class = "alert alert-light py-2 small mb-0",
            style = "border-left: 3px solid #F39C12;",
            icon("info-circle", class = "text-warning me-1"),
            tags$strong("Acceptance limits: "), "variable, widen with Reference CV",
            tags$br(),
            tags$span(class = "text-muted",
                      "At CVwR \u2264 30%: 80.00\u2013125.00% \u2022 ",
                      "At CVwR = 40%: 74.62\u2013134.02% \u2022 ",
                      "At CVwR \u2265 50%: maximum 69.84\u2013143.19%"),
            tags$br(),
            tags$span(class = "text-muted",
                      "Computed automatically from your Reference CV input. ",
                      "You do not set these manually.")
          )
        ),
        "rsabe" = tagList(
          tags$p(class = "text-muted small fst-italic mt-1 mb-1",
                 "The US FDA\u2019s approach for highly variable drugs (Reference within-subject CV above 30%). ",
                 "Uses a reference-scaling criterion rather than fixed limits. ",
                 "Covers the 2x3x3 partial replicate and 2x2x4 full replicate designs."),
          tags$div(
            class = "alert alert-light py-2 small mb-0",
            style = "border-left: 3px solid #F39C12;",
            icon("info-circle", class = "text-warning me-1"),
            tags$strong("Acceptance limits: "), "reference-scaled, no fixed bounds",
            tags$br(),
            tags$span(class = "text-muted",
                      "The FDA uses a scaled criterion: the 95% upper confidence bound of the squared log ",
                      "difference of the means minus \u03b8 \u00D7 the Reference within-subject variance must be \u2264 0, with ",
                      "\u03b8 = (ln 1.25 / 0.25)\u00B2 \u2248 0.797. Additionally, the point estimate must fall ",
                      "within 80\u2013125%. The criterion is evaluated in the simulation.")
          )
        ),
        "ntid" = tagList(
          tags$p(class = "text-muted small fst-italic mt-1 mb-1",
                 "For drugs with a narrow margin between therapeutic and toxic doses ",
                 "(e.g., warfarin, cyclosporine, tacrolimus). ",
                 "The FDA requires tighter limits and a 4-period replicate design."),
          tags$div(
            class = "alert alert-light py-2 small mb-0",
            style = "border-left: 3px solid #E74C3C;",
            icon("info-circle", class = "text-danger me-1"),
            tags$strong("Acceptance limits: "),
            "reference-scaled (90\u2013111.11% at CV", tags$sub("wR"), " \u2248 10%)",
            tags$br(),
            tags$span(class = "text-muted",
                      "The limits are computed from the within-subject variability of the ",
                      "Reference product: 90\u2013111.11% at a Reference CV of about 10% ",
                      "(\u03c3", tags$sub("wR"), " = 0.10), tighter below and wider above, ",
                      "but never beyond the conventional 80\u2013125%, which must also be met. ",
                      "The FDA also requires the upper 90% confidence limit of \u03c3wT/\u03c3wR ",
                      "to be at most 2.5. All criteria are evaluated together in the simulation.")
          )
        )
      )
    })

    # ---- Limits UI (adapts to study type) ------------------------------------
    # ABE: editable limits (user may have a protocol with different limits)
    # ABEL/RSABE/NTID: explanation only — limits are computed, not set manually
    output$limits_ui <- renderUI({
      atype <- input$analysis_type %||% "abe"
      tags$div(
        class = "mt-2",
        if (atype == "abe") {
          tagList(
            tags$p(class = "text-muted small",
                   "Standard limits are 80\u2013125% (0.80\u20131.25). ",
                   "Only change if your protocol specifies different limits."),
            layout_columns(
              col_widths = c(6, 6),
              numericInput(ns("theta1"), "Lower limit", value = 0.80,
                           min = 0.5, max = 1.0, step = 0.01),
              numericInput(ns("theta2"), "Upper limit", value = 1.25,
                           min = 1.0, max = 2.0, step = 0.01)
            )
          )
        } else if (atype == "ntid") {
          tagList(
            tags$p(class = "text-muted small",
                   "The FDA NTID method is reference-scaled: the acceptance limits are ",
                   "computed from the within-subject variability of the Reference product ",
                   "(CV", tags$sub("wR"), "). They equal 90.00\u2013111.11% at a Reference CV of ",
                   "about 10% (\u03c3", tags$sub("wR"), " = 0.10), tighten below that value and ",
                   "widen above it, but never beyond the conventional 80.00\u2013125.00%. ",
                   "The limits are calculated during the simulation, not set manually."),
            # Hidden theta1/theta2 kept in the DOM for server validation only; the
            # NTID calculation is reference-scaled and does not use these values.
            tags$div(style = "display:none;",
                     numericInput(ns("theta1"), NULL, value = 0.90),
                     numericInput(ns("theta2"), NULL, value = 1.111))
          )
        } else {
          # ABEL / RSABE: limits are dynamic / reference-scaled
          tags$p(class = "text-muted small",
                 "For this study type the acceptance limits are computed during ",
                 "the simulation from your Reference CV. They are not set manually. ",
                 "See the description above for typical ranges.",
                 tags$br(),
                 # Hidden inputs with ABE defaults so server validation
                 # doesn't trip on missing theta1/theta2
                 tags$div(style = "display:none;",
                          numericInput(ns("theta1"), NULL, value = 0.80),
                          numericInput(ns("theta2"), NULL, value = 1.25)))
        },
        # Significance level always shown
        tags$div(
          class = "mt-2",
          numericInput(ns("alpha"),
                       "Significance level (almost always 0.05)",
                       value = 0.05, min = 0.001, max = 0.2, step = 0.005)
        )
      )
    })

    # ---- CV bridge from NCA results -----------------------------------------
    # The within-subject CV comes from the residual variance of the
    # bioequivalence model. The spread of Cmax across subjects (batch results)
    # also contains the differences between subjects and would inflate the
    # sample size, so it is not offered.
    output$cv_from_nca <- renderUI({
      ci <- if (!is.null(shared$be_results)) shared$be_results$ci_table else NULL
      metrics <- if (is.null(ci)) character(0) else
        ci$Parameter[grepl("^Ratio", ci$Scale) & is.finite(ci$MSE) & !ci$Parameter %in% BE_NO_VERDICT_PARAMS]
      if (length(metrics) == 0) {
        if (is.null(shared$nca_results)) return(NULL)
        return(tags$p(class = "text-muted small mb-2",
          "To use the within-subject CV from your own data, run the Bioequivalence analysis ",
          "(log-transformed). The spread of Cmax across subjects in batch results is not a ",
          "within-subject CV."))
      }
      m <- if (isTRUE(input$cv_metric %in% metrics)) input$cv_metric else metrics[1]
      offer <- planner_cv_offer(shared$be_results, input$analysis_type, input$design, m)
      tagList(
        if (length(metrics) > 1)
          selectInput(ns("cv_metric"), "Metric from the BE analysis",
                      choices = stats::setNames(metrics, vapply(metrics, friendly_name, character(1))),
                      selected = m),
        if (!is.null(offer$note)) tags$p(class = "text-muted small mb-2", offer$note)
        else if (!is.null(offer)) actionButton(ns("use_nca_cv"), offer$label,
                                               class = "btn-outline-info btn-sm w-100 mt-1",
                                               icon = icon("arrow-right")),
        if (is.null(offer$note) && !is.null(offer$adjusted))
          tagList(actionButton(ns("use_nca_cv_adj"), offer$adjusted$label,
                               class = "btn-outline-info btn-sm w-100 mt-1", icon = icon("arrow-right")),
                  tags$p(class = "text-muted small mb-2",
                         "The planner assumes an analysis without covariates. Use the adjusted CV only if you plan to adjust for the same characteristics.")))
    })

    observeEvent(input$use_nca_cv, {
      ci <- shared$be_results$ci_table
      m <- if (!is.null(input$cv_metric)) input$cv_metric else
        ci$Parameter[grepl("^Ratio", ci$Scale) & is.finite(ci$MSE) & !ci$Parameter %in% BE_NO_VERDICT_PARAMS][1]
      offer <- planner_cv_offer(shared$be_results, input$analysis_type, input$design, m)
      if (is.null(offer) || !is.null(offer$note)) return()
      updateNumericInput(session, "cv", value = round(offer$cv, 1))
      if (!is.na(offer$cv_wr)) updateNumericInput(session, "cv_wr", value = round(offer$cv_wr, 1))
    })

    observeEvent(input$use_nca_cv_adj, {
      ci <- shared$be_results$ci_table
      m <- if (!is.null(input$cv_metric)) input$cv_metric else
        ci$Parameter[grepl("^Ratio", ci$Scale) & is.finite(ci$MSE) & !ci$Parameter %in% BE_NO_VERDICT_PARAMS][1]
      offer <- planner_cv_offer(shared$be_results, input$analysis_type, input$design, m)
      if (is.null(offer) || is.null(offer$adjusted)) return()
      updateNumericInput(session, "cv", value = round(offer$adjusted$cv, 1))
    })

    # The first CV is the Test CV for scaled methods and the total CV for a
    # parallel design (planner_cv_label in R/designs.R)
    observe({
      updateNumericInput(session, "cv", label = planner_cv_label(input$analysis_type, input$design))
    })
    # The expected ratio follows the method (PowerTOST defaults); the user can change it
    observeEvent(input$analysis_type, {
      updateNumericInput(session, "theta0", value = planner_default_theta0(input$analysis_type))
    }, ignoreInit = TRUE)

    # ---- Input validation helper --------------------------------------------
    validate_inputs <- function() {
      # CV
      cv_pct <- input$cv
      if (is.null(cv_pct) || is.na(cv_pct) || cv_pct <= 0) {
        showNotification("CV must be greater than 0%.", type = "error", duration = NULL)
        return(FALSE)
      }
      if (cv_pct > 150) {
        showNotification(
          paste0("CV of ", cv_pct, "% is unusually high. ",
                 "Please check — CV is entered as a percentage (e.g., 20 for 20%)."),
          type = "warning", duration = 8)
        # Allow but warn — don't block
      }

      # CVwr
      atype <- input$analysis_type %||% "abe"
      if (atype %in% c("abel", "rsabe", "ntid")) {
        cv_wr_pct <- input$cv_wr
        if (is.null(cv_wr_pct) || is.na(cv_wr_pct) || cv_wr_pct <= 0) {
          showNotification("Reference CV must be greater than 0%.",
                           type = "error", duration = NULL)
          return(FALSE)
        }
      }

      # theta0 (entered as %)
      t0 <- input$theta0
      if (is.null(t0) || is.na(t0) || t0 <= 0) {
        showNotification("Expected T/R ratio must be greater than 0%.",
                         type = "error", duration = NULL)
        return(FALSE)
      }

      # alpha
      alp <- input$alpha
      if (is.null(alp) || is.na(alp) || alp <= 0 || alp >= 1) {
        showNotification("Significance level must be between 0 and 1.",
                         type = "error", duration = NULL)
        return(FALSE)
      }

      # Limits
      t1 <- input$theta1; t2 <- input$theta2
      if (is.null(t1) || is.null(t2) || is.na(t1) || is.na(t2)) {
        showNotification("Please set both acceptance limits.",
                         type = "error", duration = NULL)
        return(FALSE)
      }
      if (t1 >= t2) {
        showNotification("Lower limit must be less than upper limit.",
                         type = "error", duration = NULL)
        return(FALSE)
      }

      # Power mode: N
      if (input$calc_mode == "power") {
        n <- input$n_subjects
        if (is.null(n) || is.na(n) || n < 4) {
          showNotification("At least 4 subjects are needed.",
                           type = "error", duration = NULL)
          return(FALSE)
        }
      }

      # Sample size mode: target power
      if (input$calc_mode == "sample_size") {
        tp <- input$target_power
        if (is.null(tp) || is.na(tp) || tp <= 50 || tp >= 100) {
          showNotification("Target power must be between 50% and 100%.",
                           type = "error", duration = NULL)
          return(FALSE)
        }
      }

      TRUE
    }

    # ---- Convert % inputs to decimals for PowerTOST -------------------------
    pct_to_dec <- function(pct) pct / 100

    # ---- Compute power for a given N (R/designs.R) --------------------------
    # 10,000 simulations are enough for the curve; the single power value uses
    # 100,000 (see the power mode below)
    compute_power <- function(n, atype, alpha, theta0_dec, theta1, theta2,
                              cv_dec, cv_wr_dec, design, nsims = 1e4)
      planner_power(n, atype, alpha, theta0_dec, theta1, theta2, cv_dec, cv_wr_dec, design, nsims)

    # ---- Main calculation ---------------------------------------------------
    calc_result <- reactiveVal(NULL)
    clear_result_on_change(
      reactive(list(input$analysis_type, input$design, input$cv, input$cv_wr, input$calc_mode,
                    input$theta0, input$theta1, input$theta2, input$alpha, input$target_power,
                    input$n_subjects)),
      has_result = function() !is.null(calc_result()), clear = function() calc_result(NULL),
      id = "power_stale")

    # ---- Resolve correct limits per study type ------------------------------
    # For NTID, ABEL, and RSABE the acceptance limits are reference-scaled inside
    # PowerTOST (computed from CVwR); the theta1/theta2 inputs are hidden
    # placeholders and are not passed to those PowerTOST functions.
    resolve_limits <- function(atype) {
      switch(atype,
        "ntid" = list(theta1 = 0.90, theta2 = 1.111),
        list(theta1 = input$theta1 %||% 0.80,
             theta2 = input$theta2 %||% 1.25)
      )
    }

    observeEvent(input$btn_calc, {
      if (!validate_inputs()) return()

      atype      <- input$analysis_type %||% "abe"
      design     <- input$design        %||% "2x2"
      alpha      <- input$alpha
      theta0_dec <- pct_to_dec(input$theta0)
      lims       <- resolve_limits(atype)
      theta1     <- lims$theta1
      theta2     <- lims$theta2
      cv_dec     <- pct_to_dec(input$cv)
      cv_wr_dec  <- if (atype %in% c("abel", "rsabe", "ntid"))
                      pct_to_dec(input$cv_wr) else cv_dec

      # Final design guard — belt and suspenders even though UI restricts
      allowed <- names(valid_designs[[atype]])
      if (!design %in% allowed) {
        showNotification(
          paste0("The selected design is not valid for this study type. ",
                 "Please choose: ", paste(valid_designs[[atype]], collapse = ", ")),
          type = "error", duration = NULL)
        return()
      }

      cv_arg <- planner_cv(atype, input$cv, input$cv_wr)

      withProgress(message = "Calculating\u2026", value = 0.5, {
        result <- tryCatch({
          if (input$calc_mode == "sample_size") {
            planner_sample_size(atype, alpha, pct_to_dec(input$target_power), theta0_dec,
                                theta1, theta2, cv_dec, cv_arg, design)
          } else {
            # Power mode
            n   <- input$n_subjects
            pwr <- compute_power(n, atype, alpha, theta0_dec, theta1, theta2,
                                 cv_dec, cv_wr_dec, design, nsims = 1e5)
            if (is.na(pwr)) {
              showNotification(
                "Power could not be computed with these settings. Check your inputs.",
                type = "warning", duration = 8)
              return(NULL)
            }
            data.frame(Design = design, n = n, power = pwr,
                       CV = input$cv, stringsAsFactors = FALSE)
          }
        }, error = function(e) {
          showNotification(paste("Calculation error:", conditionMessage(e)),
                           type = "error", duration = NULL)
          NULL
        })

        calc_result(result)
      })
    })

    # ---- Result cards -------------------------------------------------------
    output$result_cards <- renderUI({
      req(calc_result())
      r <- calc_result()

      if (input$calc_mode == "sample_size") {
        n_val   <- r[["Sample size"]]
        pwr_val <- r[["Achieved power"]]
        if (is.null(n_val) || is.null(pwr_val)) return(NULL)
        layout_columns(
          col_widths = c(4, 4, 4),
          value_box(title = "Total Subjects Needed",
                    value = tags$strong(n_val),
                    theme = "success", showcase = icon("users")),
          value_box(title = "Achieved Power",
                    value = paste0(round(pwr_val * 100, 1), "%"),
                    theme = "info", showcase = icon("bullseye")),
          value_box(title = "Study Design",
                    value = valid_designs[[input$analysis_type %||% "abe"]][input$design %||% "2x2"],
                    theme = "secondary", showcase = icon("sitemap"))
        )
      } else {
        pwr_val <- r$power
        if (is.null(pwr_val)) return(NULL)
        layout_columns(
          col_widths = c(4, 4, 4),
          value_box(title = "Power (Chance of Success)",
                    value = paste0(round(pwr_val * 100, 1), "%"),
                    theme = if (pwr_val >= 0.80) "success" else "warning",
                    showcase = icon("bullseye")),
          value_box(title = "Sample Size",
                    value = input$n_subjects,
                    theme = "info", showcase = icon("users")),
          value_box(title = "Study Design",
                    value = valid_designs[[input$analysis_type %||% "abe"]][input$design %||% "2x2"],
                    theme = "secondary", showcase = icon("sitemap"))
        )
      }
    })

    # ---- Power curve --------------------------------------------------------
    output$power_curve <- renderPlotly({
      req(calc_result())

      atype      <- input$analysis_type %||% "abe"
      design     <- input$design        %||% "2x2"
      alpha      <- input$alpha
      theta0_dec <- pct_to_dec(input$theta0)
      lims       <- resolve_limits(atype)
      theta1     <- lims$theta1
      theta2     <- lims$theta2
      cv_dec     <- pct_to_dec(input$cv)
      cv_wr_dec  <- if (atype %in% c("abel", "rsabe", "ntid"))
                      pct_to_dec(input$cv_wr) else cv_dec

      r_cur   <- calc_result()
      n_focus <- as.integer(r_cur[["Sample size"]] %||% r_cur$n %||% input$n_subjects %||% 24L)
      mult    <- if (identical(design, "2x3x3")) 3L else 2L
      n_max   <- max(if (mult == 3L) 201L else 200L,
                     mult * as.integer(ceiling((if (is.finite(n_focus)) max(n_focus + 20L, 40L) else 200L) / mult)))
      n_range <- if (atype %in% c("abel", "rsabe", "ntid")) {
        step <- max(if (mult == 3L) 9L else 8L, mult * as.integer(ceiling(n_max / (25L * mult))))
        sort(unique(c(seq(2L * mult, n_max, by = step),
                      if (is.finite(n_focus) && n_focus >= 2L * mult) n_focus else integer(0))))
      } else {
        seq(2L * mult, n_max, by = mult)
      }
      powers <- withProgress(message = "Computing power curve...", value = 0, {
        vapply(seq_along(n_range), function(i) {
          incProgress(1 / length(n_range))
          compute_power(n_range[i], atype, alpha, theta0_dec, theta1, theta2,
                        cv_dec, cv_wr_dec, design)
        }, numeric(1))
      })

      df <- data.frame(N = n_range, Power = powers)
      df <- df[!is.na(df$Power), ]
      if (nrow(df) == 0) {
        return(plotly_empty() %>%
          layout(title = list(
            text = "Power curve not available for these settings",
            font = list(size = 12))))
      }

      target <- if (input$calc_mode == "sample_size")
        pct_to_dec(input$target_power) else 0.80

      p <- ggplot(df, aes(x = N, y = Power)) +
        geom_line(color = "#2C3E50", linewidth = 1) +
        geom_hline(yintercept = target, linetype = "dashed",
                   color = "#E74C3C") +
        scale_y_continuous(limits = c(0, 1),
                           labels = scales::percent_format()) +
        labs(x = "Total Number of Subjects",
             y = "Power (Probability of Success)") +
        theme_minimal(base_size = 13)

      if (input$calc_mode == "sample_size") {
        r     <- calc_result()
        n_res <- r[["Sample size"]]
        if (!is.null(n_res) && !is.na(n_res))
          p <- p + geom_vline(xintercept = n_res, linetype = "dotted",
                              color = "#3498DB")
      } else {
        p <- p + geom_vline(xintercept = input$n_subjects,
                            linetype = "dotted", color = "#3498DB")
      }

      ggplotly(p)
    })

    # ---- Sensitivity plot ---------------------------------------------------
    output$sensitivity_plot <- renderPlotly({
      req(calc_result())

      atype      <- input$analysis_type %||% "abe"
      design     <- input$design        %||% "2x2"
      alpha      <- input$alpha
      theta0_dec <- pct_to_dec(input$theta0)
      lims       <- resolve_limits(atype)
      theta1     <- lims$theta1
      theta2     <- lims$theta2

      target_pwr <- if (input$calc_mode == "sample_size")
        pct_to_dec(input$target_power) else 0.80

      # CV range: 4% to 30% for NTID, 10% to 60% for ABE/ABEL/RSABE
      cv_seq <- if (identical(atype, "ntid")) seq(0.04, 0.30, length.out = 14) else seq(0.10, 0.60, length.out = 13)

      results <- withProgress(message = "Computing sensitivity curve...", value = 0, {
        .with_saved_seed(lapply(seq_along(cv_seq), function(idx) {
          incProgress(1 / length(cv_seq))
          cv_val <- cv_seq[idx]
          cv_pair <- planner_cv(atype, cv_val * 100, cv_val * 100)
          tryCatch({
            r <- switch(atype,
              "abe"   = sampleN.TOST(alpha = alpha, targetpower = target_pwr,
                                     theta0 = theta0_dec,
                                     theta1 = theta1, theta2 = theta2,
                                     CV = cv_val, design = design,
                                     method = "exact", print = FALSE),
              "abel"  = sampleN.scABEL(alpha = alpha, targetpower = target_pwr,
                                       theta0 = theta0_dec, CV = cv_pair,
                                       design = design, print = FALSE,
                                       nsims = 1e4, setseed = TRUE),
              "rsabe" = sampleN.RSABE(alpha = alpha, targetpower = target_pwr,
                                      theta0 = theta0_dec, CV = cv_pair,
                                      design = design, print = FALSE,
                                      nsims = 1e4, setseed = TRUE),
              "ntid"  = {
                if (is.null(ntid_sampleN)) return(NULL)
                ntid_sampleN(alpha = alpha, targetpower = target_pwr,
                             theta0 = theta0_dec, CV = cv_pair,
                             design = design, print = FALSE,
                             nsims = 1e4, setseed = TRUE)
              },
              NULL
            )
            if (!is.null(r)) data.frame(CV = cv_val * 100, N = r[["Sample size"]])
            else NULL
          }, error = function(e) NULL)
        }))
      })

      df <- do.call(rbind, Filter(Negate(is.null), results))
      if (is.null(df) || nrow(df) == 0) return(plotly_empty())

      p <- ggplot(df, aes(x = CV, y = N)) +
        geom_line(color = "#2C3E50", linewidth = 1) +
        geom_point(color = "#E74C3C", size = 3) +
        labs(x = if (atype %in% c("abel", "rsabe", "ntid")) "Within-Subject CV, Test = Reference (%)"
                 else if (identical(input$design, "parallel")) "Total CV (%)" else "Within-Subject Variability (CV %)",
             y = "Required Number of Subjects") +
        theme_minimal(base_size = 13)

      ggplotly(p)
    })

    # ---- Text summary -------------------------------------------------------
    output$result_text <- renderPrint({
      req(calc_result())
      cat("NCA Assistant - Power & Sample Size Calculation\n")
      cat(paste(rep("=", 50), collapse = ""), "\n\n")
      print(calc_result())
      cat("\nSettings used:\n")
      cat("  Study type:  ", switch(input$analysis_type %||% "abe", abe = "Standard bioequivalence",
                                    abel = "Highly variable drug, EMA/WHO (ABEL)", rsabe = "Highly variable drug, FDA (RSABE)",
                                    ntid = "Narrow therapeutic index drug, FDA"), "\n")
      cat("  Design:      ", input$design, "\n")
      if ((input$analysis_type %||% "abe") %in% c("abel", "rsabe", "ntid")) {
        cat("  CV (Test):   ", input$cv, "%\n")
        cat("  CV (Ref):    ", input$cv_wr, "%\n")
      } else {
        cat("  CV:          ", input$cv, "%\n")
      }
      cat("  T/R ratio:   ", input$theta0, "%\n")
      # Scaled methods derive their limits from CVwR inside PowerTOST
      if (identical(input$analysis_type %||% "abe", "abe"))
        cat("  Limits:      [", input$theta1, ",", input$theta2, "]\n")
      cat("  Alpha:       ", input$alpha, "\n")
    })

  })
}
