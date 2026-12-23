# ============================================================================
# NCA Assistant - Statistical Methods Description
# ============================================================================
# Publication-ready descriptions of every statistical method used in the app.
# Reviewed by: medical writer, biostatistician, pharmacokineticist.

methods_ui <- function() {
  
  pkg_ver <- function(pkg) {
    tryCatch(as.character(packageVersion(pkg)), error = function(e) "?")
  }
  ver <- tryCatch(get("APP_VERSION", envir = globalenv()), error = function(e) "?")
  r_ver <- tryCatch(R.version.string, error = function(e) "R")
  r_year <- tryCatch(R.version$year, error = function(e) format(Sys.Date(), "%Y"))
  
  eq <- function(...) {
    tags$div(
      class = "bg-light rounded px-3 py-2 my-2 text-center",
      style = "font-family: 'Fira Code', monospace; font-size: 0.9rem; overflow-x: auto;",
      ...
    )
  }
  
  ref_box <- function(...) {
    tags$div(
      class = "border-start border-4 border-info ps-3 my-3 py-1",
      style = "font-size: 0.85rem;",
      ...
    )
  }
  
  tryCatch({
  tags$div(
    class = "container-fluid py-4",
    style = "max-width: 900px; margin: 0 auto;",
    
    tags$div(
      class = "text-center mb-4 p-4 rounded",
      style = "background: linear-gradient(135deg, #3498DB 0%, #2C3E50 100%);",
      tags$h3(class = "text-white fw-bold mb-2",
              icon("flask-vial", class = "me-2"),
              "Description of Statistical Methods"),
      tags$p(class = "text-white opacity-75 mb-0",
             "Publication-ready descriptions for the Methods section of your manuscript. ",
             "Copy the relevant sections and cite the R packages listed.")
    ),
    
    tags$p(class = "text-muted small",
           "All analyses were performed using the NCA Assistant application (v",
           ver, "), built in R (R Core Team, ", r_year, "). ",
           "The following sections describe each statistical method. ",
           "Adapt and combine the sections relevant to your study."),
    
    navset_card_pill(
      title = "Select Analysis Type",
      
      # ================================================================
      # NCA
      # ================================================================
      nav_panel(
        "Non-Compartmental Analysis",
        icon = icon("flask"),
        
        tags$h5(class = "fw-bold mt-3", "Non-Compartmental Analysis (NCA)"),
        
        tags$p(
          "Pharmacokinetic parameters were estimated by non-compartmental analysis ",
          "using the NonCompart R package (version ", pkg_ver("NonCompart"),
          "; Kim et al., 2018). Its authors compared it with established commercial NCA software ",
          "on the Indometh dataset and on phase 1 data with bolus, infusion and oral dosing, ",
          "and found no discrepancies (Kim et al., 2018)."
        ),
        
        tags$h6(class = "fw-semibold mt-3", "Peak Exposure"),
        tags$p(
          "The maximum observed concentration (C", tags$sub("max"), ") and the time at which it ",
          "occurred (T", tags$sub("max"), ") were obtained directly from the observed data ",
          "without interpolation. After an intravenous bolus, C", tags$sub("max"),
          " is the highest observed post-dose concentration, whereas C", tags$sub("0"),
          " is back-extrapolated to time zero. T", tags$sub("max"),
          " is a discrete variable determined by the sampling schedule and is best summarised ",
          "as median (range)."
        ),
        
        tags$h6(class = "fw-semibold mt-3", "Pre-Dose Concentration at Time Zero"),
        tags$p(class = "small",
          "For extravascular administration without an observation at time zero, the ",
          "concentration at time zero was taken as zero. For an intravenous bolus, samples at ",
          "or before time zero were left out of the NCA. C", tags$sub("0"), " was back-extrapolated ",
          "log-linearly from the first two post-dose concentrations when they declined; otherwise ",
          "it was set to the first measured concentration. AUC", tags$sub("0\u2013t"), " and AUC",
          tags$sub("0\u2013\u221E"), " include the area from this C", tags$sub("0"), "."
        ),
        
        tags$h6(class = "fw-semibold mt-3", "Area Under the Curve (AUC)"),
        tags$p(
          "The area under the plasma concentration\u2013time curve from time zero to the last ",
          "measurable concentration (AUC", tags$sub("0\u2013t"), ") was calculated using the ",
          "trapezoidal rule. Two methods are available:"
        ),
        
        tags$p(class = "small",
               tags$strong("Linear trapezoidal method: "),
               "The area of each trapezoid between consecutive time points ",
               "t", tags$sub("i"), " and t", tags$sub("i+1"), " was computed as:"),
        eq("AUC", tags$sub("i"), " = (t", tags$sub("i+1"),
           " \u2212 t", tags$sub("i"), ") \u00D7 (C", tags$sub("i"),
           " + C", tags$sub("i+1"), ") / 2"),
        
        tags$p(class = "small",
               tags$strong("Linear-up / log-down method (recommended): "),
               "The linear trapezoidal formula was applied during the ascending phase ",
               "(C", tags$sub("i+1"), " \u2265 C", tags$sub("i"), "). ",
               "During the descending phase (C", tags$sub("i+1"), " < C", tags$sub("i"), "), ",
               "the logarithmic trapezoidal formula was applied:"),
        eq("AUC", tags$sub("i"), " = (t", tags$sub("i+1"),
           " \u2212 t", tags$sub("i"), ") \u00D7 (C", tags$sub("i"),
           " \u2212 C", tags$sub("i+1"), ") / (ln C", tags$sub("i"),
           " \u2212 ln C", tags$sub("i+1"), ")"),
        tags$p(class = "small",
               "The log-down method provides a more accurate estimate during the ",
               "mono-exponential elimination phase (Yeh and Kwan, 1978) and is the default ",
               "in this application. A falling segment that ends at zero (a value set by a BLQ rule) has no ",
               "logarithm, so it was integrated with the linear trapezoidal formula."),
        
        tags$h6(class = "fw-semibold mt-3", "Partial AUC"),
        eq("AUC", tags$sub("t1\u2013t2"), " over [t", tags$sub("1"), ", t", tags$sub("2"),
           "];  AUC", tags$sub("t1\u2013t"), " = AUC", tags$sub("0\u2013t"), " \u2212 AUC", tags$sub("0\u2013t1")),
        tags$p(class = "small",
               "Partial AUCs were calculated over intervals entered by the analyst from the protocol or the ",
               "product-specific guidance; the application did not select intervals from the data. The same ",
               "trapezoidal method as for AUC", tags$sub("0\u2013t"), " was used. When a cutoff did not coincide ",
               "with a sampling time, the concentration at the cutoff was interpolated: linearly, or log-linearly ",
               "on a declining segment when the linear-up/log-down method was selected. An interval could end at t, ",
               "the time of the last measurable concentration of each profile; this partial AUC was calculated as ",
               "AUC", tags$sub("0\u2013t"), " minus the AUC from 0 to the start of the interval. Partial AUCs were ",
               "not extrapolated: when an interval ended, or started, after the last measurable concentration, no ",
               "value was reported. Optionally, the highest observed concentration within an interval and its time ",
               "were reported, without interpolation. An interval resting on fewer than three measurable ",
               "concentrations was flagged as imprecise."),

        tags$h6(class = "fw-semibold mt-3", "Terminal Elimination Rate Constant (\u03BB", tags$sub("z"), ")"),
        tags$p(
          "The terminal elimination rate constant (\u03BB", tags$sub("z"), ") was estimated ",
          "by ordinary least squares linear regression of ln(concentration) versus time in ",
          "the terminal log-linear phase. ",
          "The regression was fitted to the last n data points after C", tags$sub("max"),
          " (where n \u2265 3), and the combination yielding the highest adjusted coefficient ",
          "of determination (R\u00B2", tags$sub("adj"), ") was selected automatically, as implemented ",
          "in NonCompart (the C", tags$sub("max"), " point is excluded except after an IV bolus, where it can be included; ",
          "fits within 0.0001 of the best R\u00B2", tags$sub("adj"), " prefer more points). ",
          "When the selected fit had R\u00B2", tags$sub("adj"), " below the threshold (default 0.70, ",
          "configurable by the analyst), \u03BB", tags$sub("z"), " and all parameters derived from it ",
          "(t", tags$sub("\u00BD"), ", AUC", tags$sub("0\u2013\u221E"), ", CL/F, V", tags$sub("z"),
          "/F, MRT) were not reported for that profile, unless the analyst selected the points manually. ",
          "The slope of the regression equals \u2212\u03BB", tags$sub("z"), ":"
        ),
        eq("\u03BB", tags$sub("z"), " = \u2212slope of the ln(C) vs. time regression"),
        
        tags$p(class = "small",
               "The analyst may manually include or exclude individual time points from ",
               "the terminal phase regression, after which \u03BB", tags$sub("z"),
               " and all dependent parameters (t", tags$sub("\u00BD"),
               ", AUC", tags$sub("0\u2013\u221E"), ", CL/F, V", tags$sub("z"),
               "/F, MRT) are recalculated accordingly."),

        tags$p(class = "small",
               "Each fit, automatic or manual, was also checked against three rules that flag but never change ",
               "a value: the fitted points should span at least two half-lives, and AUC", tags$sub("0\u2013\u221E"),
               " should be at most 20% extrapolated (not assessed at steady state) and, after an IV bolus, at most ",
               "20% back-extrapolated to time zero. The analyst can change or switch off these limits; the ones used ",
               "are stored in the Analysis Record. Many SOPs also set a stricter minimum R\u00B2", tags$sub("adj"),
               ", often 0.80 to 0.90."),
        
        tags$h6(class = "fw-semibold mt-3", "Terminal Half-Life"),
        tags$p("The terminal elimination half-life was calculated as:"),
        eq("t", tags$sub("\u00BD"), " = ln(2) / \u03BB", tags$sub("z")),
        
        tags$h6(class = "fw-semibold mt-3", "Extrapolation to Infinity"),
        tags$p(
          "AUC from time zero to infinity (AUC", tags$sub("0\u2013\u221E"), ") was calculated as:"
        ),
        eq("AUC", tags$sub("0\u2013\u221E"), " = AUC", tags$sub("0\u2013t"),
           " + C", tags$sub("last"), " / \u03BB", tags$sub("z")),
        tags$p(class = "small",
               "where C", tags$sub("last"), " is the last measurable concentration. ",
               "The percentage of AUC extrapolated beyond the last observation was reported ",
               "as AUC", tags$sub("%extrap"), ". ",
               "An AUC", tags$sub("0\u2013\u221E"), " estimate with > 20% extrapolation ",
               "should be interpreted with caution."),
        
        tags$h6(class = "fw-semibold mt-3", "Clearance and Volume of Distribution"),
        tags$p("For extravascular administration, apparent clearance and apparent volume of distribution were calculated as:"),
        eq("CL/F = Dose / AUC", tags$sub("0\u2013\u221E")),
        eq("V", tags$sub("z"), "/F = Dose / (\u03BB", tags$sub("z"),
           " \u00D7 AUC", tags$sub("0\u2013\u221E"), ")"),
        tags$p(class = "small",
               "where F denotes the (unknown) absolute bioavailability. For intravenous ",
               "administration, F = 1 by definition and these parameters reduce to CL and V", tags$sub("z"),
               ". The V", tags$sub("z"),
               " estimate reflects the volume of distribution during the terminal phase and assumes ",
               "complete distribution equilibrium."),
        
        tags$h6(class = "fw-semibold mt-3", "Mean Residence Time"),
        eq("MRT = AUMC", tags$sub("0\u2013\u221E"), " / AUC", tags$sub("0\u2013\u221E")),
        tags$p(class = "small",
               "where AUMC is the area under the first moment curve (concentration \u00D7 time ",
               "vs. time), computed by the same trapezoidal method as AUC. ",
               "For extravascular administration, this value represents MRT",
               tags$sub("oral"), ", which includes the mean absorption time (MAT): ",
               "MRT", tags$sub("oral"), " = MRT", tags$sub("iv"),
               " + MAT. MRT should therefore be interpreted in the context of the route of administration."),
        
        tags$h6(class = "fw-semibold mt-3", "Dose Normalization"),
        tags$p(class = "small",
               "When subjects received different doses, dose-normalised parameters were ",
               "computed by dividing the parameter value by the individual dose ",
               "(e.g., C", tags$sub("max"), "/Dose, AUC/Dose). ",
               "Dose normalization assumes dose-proportional (linear) pharmacokinetics. ",
               "If exposure does not scale proportionally with dose, dose-normalised ",
               "parameters should be interpreted with caution."),
        
                tags$p(class = "small",
               "Partial AUCs and the maximum concentration within an interval were normalised in the same way; ",
               "the time of that maximum was not. When at least three distinct doses are present in Batch NCA, ",
               "dose proportionality is also summarised with the Smith et al. (2000) power model, ",
               "ln(PK) = \u03B1 + \u03B2\u00B7ln(Dose), reporting the slope \u03B2 and its 90% confidence interval ",
               "(Student t distribution). When a subject contributed more than one profile, the model had a random ",
               "intercept per subject, fitted by restricted maximum likelihood (nlme); otherwise it was fitted by ",
               "ordinary least squares. The table is exploratory. Without dose levels shared by several subjects, for ",
               "example with doses calculated from body weight, dose and body weight cannot be told apart. For metabolite analyses ",
               "(Analyte role set to Metabolite), apparent clearance and volume (CL/F, V", tags$sub("z"),
               "/F, CL, V", tags$sub("z"), ", V", tags$sub("ss"),
               ") are omitted because the fraction metabolised (f", tags$sub("m"), ") is unknown."),

tags$h6(class = "fw-semibold mt-3", "Descriptive Statistics"),
        tags$p(class = "small",
               "Summary statistics were computed for each PK parameter across subjects. ",
               "Arithmetic mean, standard deviation (SD), and coefficient of variation ",
               "(CV% = SD/mean \u00D7 100) were reported. For log-normally distributed parameters ",
               "(C", tags$sub("max"), ", AUC), the geometric mean was calculated as ",
               "exp(mean(ln(x))) and the geometric CV% as sqrt(exp(var(ln(x))) \u2212 1) \u00D7 100. ",
               "T", tags$sub("max"), " was summarised as median and range. ",
               "All concentrations below the limit of quantification were handled ",
               "prior to summary computation (see BLQ Handling tab)."),
        
        ref_box(
          tags$strong("Software reference: "),
          "Kim H, Han S, Cho YS, Yoon SK, Bae KS. Development of R packages: 'NonCompart' and ",
          "'ncar' for noncompartmental analysis (NCA). ", tags$em("Transl Clin Pharmacol"), ". 2018;26(1):10\u201315.",
          tags$br(), tags$br(),
          tags$strong("Methodological reference: "),
          "Yeh KC, Kwan KC. A comparison of numerical integrating algorithms by trapezoidal, ",
          "Lagrange, and spline approximation. ",
          tags$em("J Pharmacokinet Biopharm"), ". 1978;6(1):79\u201398."
        )
      ),
      
      # ================================================================
      # STEADY-STATE
      # ================================================================
      nav_panel(
        "Steady-State NCA",
        icon = icon("rotate"),
        
        tags$h5(class = "fw-bold mt-3", "Steady-State Pharmacokinetic Analysis"),
        
        tags$p(
          "For multiple-dose studies at pharmacokinetic steady state, NCA was performed ",
          "on concentration data collected during a single dosing interval (\u03C4). ",
          "The attainment of steady state was assumed based on the study design ",
          "(i.e., sufficient dosing duration relative to the terminal half-life) ",
          "and was not formally verified by this application. Verification of steady state ",
          "(e.g., by comparing pre-dose trough concentrations across consecutive dosing ",
          "intervals) should be performed and reported separately."
        ),
        
        tags$p("The following additional parameters were derived:"),
        
        tags$h6(class = "fw-semibold mt-3", "AUC Within the Dosing Interval"),
        eq("AUC", tags$sub("\u03C4"), " = AUC", tags$sub("0\u2013\u03C4")),
        tags$p(class = "small",
               "Computed by NonCompart as the partial AUC from 0 to \u03C4, with the same trapezoidal ",
               "method, where \u03C4 is the time between consecutive doses (e.g., 24 h for once-daily, ",
               "12 h for twice-daily dosing). The dosing interval (\u03C4) entered by the analyst was used. ",
               "Concentrations were interpolated between samples; when the last sample preceded \u03C4, ",
               "the AUC was extrapolated to \u03C4 with \u03BB", tags$sub("z"), " (and not reported when that ",
               "fit was rejected by the R\u00B2 rule). Values below the LLOQ after the last measurable concentration ",
               "count as no sample here, so the AUC follows \u03BB", tags$sub("z"), " from that concentration to \u03C4 ",
               "under every BLQ rule. The extrapolated share was reported and flagged above the ",
               "limit of the half-life rules. A pre-dose sample at time 0 is needed. ",
               "C", tags$sub("min"), " was the lowest observed concentration between 0 and \u03C4, and ",
               "CL/F and V", tags$sub("z"), "/F were calculated from AUC", tags$sub("\u03C4"), ". ",
               "Partial AUCs at steady state had to lie within 0\u2013\u03C4. AUC", tags$sub("\u03C4"),
               " is completed to \u03C4 with \u03BB", tags$sub("z"),
               "; user-defined partial AUCs are observed only, so a 0\u2013\u03C4 interval and AUC",
               tags$sub("\u03C4"), " differ for a profile whose sampling stops before \u03C4, where the ",
               "interval is not reported."),
        
        tags$h6(class = "fw-semibold mt-3", "Average Concentration"),
        eq("C", tags$sub("avg"), " = AUC", tags$sub("\u03C4"), " / \u03C4"),
        
        tags$h6(class = "fw-semibold mt-3", "Minimum Concentration and Concentration at \u03C4"),
        tags$p(class = "small",
               "C", tags$sub("min"), " was defined as the minimum observed concentration from 0 to \u03C4, ",
               "the pre-dose sample included. C", tags$sub("\u03C4,ss"), " was the observed concentration of the ",
               "sample nearest to \u03C4 within a trough window (by default \u00B110% of \u03C4, at most 1 time unit), ",
               "never interpolated, and was not reported when no sample fell within the window."),
        
        tags$h6(class = "fw-semibold mt-3", "Peak-Trough Fluctuation"),
        eq("Fluctuation (%) = (C", tags$sub("max"), " \u2212 C", tags$sub("min"),
           ") / C", tags$sub("avg"), " \u00D7 100"),
        
        tags$h6(class = "fw-semibold mt-3", "Swing"),
        eq("Swing = (C", tags$sub("max"), " \u2212 C", tags$sub("min"),
           ") / C", tags$sub("min")),
        
        tags$p(class = "small text-muted",
               "Note: C", tags$sub("avg"), ", Fluctuation, and Swing were derived by the application ",
               "from AUC", tags$sub("\u03C4"), " and the observed concentration data. ",
               "In fluctuation and swing, C", tags$sub("max"), " was the highest observed concentration ",
               "from 0 to \u03C4. ",
               "These parameters are not computed by the NonCompart package directly."),
        
        tags$h6(class = "fw-semibold mt-3", "AUC", tags$sub("\u03C4"), " vs. AUC", tags$sub("0\u2013\u221E"),
                " at Steady State"),
        tags$p(class = "small",
               "At steady state, AUC", tags$sub("\u03C4"), " (0 to \u03C4) is the primary exposure measure. ",
               "It was calculated over the entered dosing interval: interpolated when a sample fell after ",
               "\u03C4, extrapolated with \u03BBz when the last sample came before \u03C4. AUC",
               tags$sub("0\u2013\u221E"), " has no meaning during repeated dosing, since extrapolating to ",
               "infinity ignores the next doses, and it is hidden from the default display. CL/F and V",
               tags$sub("z"), "/F were calculated from AUC", tags$sub("\u03C4"), " (CL/F = Dose / AUC",
               tags$sub("\u03C4"), ").")
      ),
      
      # ================================================================
      # BLQ
      # ================================================================
      nav_panel(
        "BLQ Handling",
        icon = icon("filter"),
        
        tags$h5(class = "fw-bold mt-3", "Handling of Concentrations Below the Limit of Quantification"),
        
        tags$p(
          "Concentrations below the lower limit of quantification (LLOQ) were handled ",
          "according to one of the following rules, selected prior to analysis. ",
          "Each rule was applied per concentration-time profile, in time order."
        ),
        
        tags$table(
          class = "table table-sm",
          style = "font-size: 0.85rem;",
          tags$thead(class = "table-light",
            tags$tr(tags$th("Rule"), tags$th("Description"))
          ),
          tags$tbody(
            tags$tr(tags$td(tags$strong("Rule 1"), " (default)"),
                    tags$td("BLQ concentrations occurring before the first quantifiable concentration ",
                            "were set to zero. BLQ concentrations after the last quantifiable concentration ",
                            "were treated as missing (excluded from analysis). BLQ values between quantifiable ",
                            "concentrations were set to zero.")),
            tags$tr(tags$td(tags$strong("Rule 2")),
                    tags$td("All BLQ concentrations were set to zero.")),
            tags$tr(tags$td(tags$strong("Rule 3")),
                    tags$td("All BLQ concentrations were excluded from the analysis (treated as missing).")),
            tags$tr(tags$td(tags$strong("Rule 4")),
                    tags$td("BLQ concentrations before and between quantifiable concentrations were ",
                            "replaced by LLOQ / 2, and those after the last quantifiable concentration ",
                            "were treated as missing. A BLQ pre-dose sample was set to zero. In a profile without ",
                            "any quantifiable concentration, the BLQ values other than the pre-dose sample were ",
                            "treated as missing.")),
            tags$tr(tags$td(tags$strong("Rule 5")),
                    tags$td("BLQ concentrations before C", tags$sub("max"),
                            " were set to zero. BLQ concentrations after C", tags$sub("max"),
                            " were treated as missing (excluded from analysis).")),
            tags$tr(tags$td(tags$strong("Rule 6")),
                    tags$td("BLQ concentrations after dosing and before the first quantifiable ",
                            "concentration were replaced by LLOQ / 2. A BLQ pre-dose sample, all ",
                            "later BLQ concentrations and a profile without any quantifiable ",
                            "concentration were set to zero."))
          )
        ),
        
        tags$p(class = "small",
               "Values set by a BLQ rule were not used to estimate \u03BBz (ICH M13A, 2.2.2.2) or the lag time. ",
               "ICH M13A sets BLQ values to zero in bioequivalence analyses (2.2.2.2), which is what Rule 2 does. ",
               "Rule 1 differs only after the last quantifiable concentration, where it treats BLQ values as missing. ",
               "That changes AUCall but not Cmax, Tlast, AUC to the last quantifiable concentration, AUC to infinity ",
               "or the half-life. Rules 3 to 6 need a justification in the protocol."),
        tags$p(class = "small",
               "The LLOQ value and the rule applied were recorded and are included in the ",
               "exported Analysis Record."),
        tags$p(class = "small",
               "The BLQ rule has a large effect on partial AUCs. Early intervals often contain BLQ samples, ",
               "which Rule 1 sets to zero and Rule 6 to LLOQ/2. Late intervals over a plateau near the LLOQ can ",
               "contain BLQ samples between quantifiable ones, which Rule 1 sets to zero. The application notes ",
               "an interval when more than half of its samples were set by the BLQ rule."),
        
        ref_box(
          tags$strong("Further reading: "),
          "these rules are conventions for NCA. For BLQ data in model-based (population) analysis, see ",
          "Beal SL. Ways to fit a PK model with some data below the quantification limit. ",
          tags$em("J Pharmacokinet Pharmacodyn"), ". 2001;28(5):481\u2013504."
        )
      ),
      
      # ================================================================
      # BIOEQUIVALENCE
      # ================================================================
      nav_panel(
        "Bioequivalence",
        icon = icon("arrows-left-right"),
        
        tags$h5(class = "fw-bold mt-3", "Bioequivalence Analysis"),
        
        tags$h6(class = "fw-semibold mt-3", "Log-Transformation"),
        tags$p(
          "In accordance with regulatory guidance (ICH M13A, 2024; EMA, 2010; FDA, 2026), the pharmacokinetic ",
          "parameters C", tags$sub("max"), " and AUC were log-transformed (natural logarithm) ",
          "prior to statistical analysis. Bioequivalence was assessed on the log scale; results ",
          "were back-transformed by exponentiation and are presented as geometric mean ratios ",
          "(Test/Reference) with 90% confidence intervals."
        ),
        
        tags$h6(class = "fw-semibold mt-3", "Analysis of Variance (ANOVA)"),
        
        tags$p(class = "small",
               "The same general linear model structure was applied to all crossover designs. ",
               "The model adapts to the data: the number of levels of Period increases with the ",
               "number of periods in the design. The model terms and their interpretation for each ",
               "supported design are described below."),
        
        tags$h6(class = "fw-semibold mt-3",
                "Standard 2-period crossover (2\u00D72\u00D72: TR|RT)"),
        tags$p(class = "small",
               "A linear model was fitted to the log-transformed PK parameter:"),
        eq("ln(PK) = \u03BC + Sequence + Subject(Sequence) + Period + Treatment + \u03B5"),
        tags$p(class = "small",
               "where Sequence (TR or RT), Period (1 or 2), and Treatment (Test or Reference) are ",
               "fixed effects, Subject nested within Sequence accounts for between-subject variability, ",
               "and \u03B5 represents the within-subject residual error. ",
               "The treatment effect and its standard error were obtained from the model coefficients."),
        
        tags$h6(class = "fw-semibold mt-3",
                "2\u00D72\u00D73 full replicate (TRT|RTR) and 2\u00D73\u00D73 partial replicate (TRR|RTR|RRT)"),
        tags$p(class = "small",
               "The same model structure was applied, with Period having 3 levels instead of 2:"),
        eq("ln(PK) = \u03BC + Sequence + Subject(Sequence) + Period + Treatment + \u03B5"),
        tags$p(class = "small",
               "For the 2-sequence/3-period design (TRT|RTR), each subject contributed 2 measurements ",
               "of one treatment and 1 of the other, providing additional within-subject replication. ",
               "For the partial replicate (TRR|RTR|RRT), Sequence had 3 levels and each subject ",
               "received Test once and Reference twice. ",
               "The treatment effect estimate and its standard error were obtained identically to the ",
               "2\u00D72\u00D72 design."),
        
        tags$h6(class = "fw-semibold mt-3",
                "2\u00D72\u00D74 full replicate (TRTR|RTRT)"),
        tags$p(class = "small",
               "The same model structure was applied, with Period having 4 levels:"),
        eq("ln(PK) = \u03BC + Sequence + Subject(Sequence) + Period + Treatment + \u03B5"),
        tags$p(class = "small",
               "Each subject received each treatment twice. The within-subject variance was estimated ",
               "from the residual mean square error of the model, pooled over Test and Reference ",
               "(EMA Method A). ",
               "The treatment effect estimate and confidence interval were computed identically to the ",
               "other crossover designs."),
        tags$p(class = "small",
               "In replicate designs each administration was analysed as a separate NCA profile ",
               "(subject \u00D7 treatment \u00D7 period), and each profile entered the model once. ",
               "Period and Sequence were treated as factors."),
        tags$p(class = "small",
               "Within-subject variability was reported for information when the Reference was ",
               "replicated. s", tags$sub("wR"), " was the residual standard deviation of ",
               "ln(PK) = Sequence + Subject + Period fitted to the Reference data of subjects who ",
               "received the Reference at least twice (terms with a single remaining level omitted), ",
               "and CV", tags$sub("wR"), " = 100\u00B7\u221A(exp(s", tags$sub("wR"), tags$sup("2"),
               ") \u2212 1); s", tags$sub("wT"), " and CV", tags$sub("wT"), " were obtained in the same ",
               "way when the Test was replicated. This is the EMA-model estimate of s", tags$sub("wR"),
               "; the FDA method estimates s", tags$sub("WR"), " differently (see Reference-scaled approaches below). ",
               "The EMA expanded limits these values imply (exp(\u00B10.76\u00B7s", tags$sub("wR"),
               ") for CV", tags$sub("wR"), " > 30%, capped at CV", tags$sub("wR"),
               " = 50%) were shown for information, and applied to C", tags$sub("max"),
               " only when the analyst chose EMA ABEL."),
        
        tags$div(
          class = "alert alert-warning py-2 small mt-2",
          tags$strong("Scope: "), BE_SCOPE_STATEMENT,
          " Acceptance limits are 80.00\u2013125.00% by default. Wider fixed limits can be entered when the ",
          "protocol pre-specifies them; the app does not derive them from CV", tags$sub("wR"),
          ", and by default then also requires the point estimate within 80.00\u2013125.00%. With EMA ABEL or ",
          "FDA RSABE the method sets the limits (see Reference-scaled approaches below). The analyst chooses the ",
          "approach before the run, and the app never switches by itself."
        ),
        
        tags$h6(class = "fw-semibold mt-3",
                "Paired comparison (single sequence, not a bioequivalence design)"),
        tags$p(class = "small",
               "In some relative bioavailability studies, all subjects receive the treatments in the ",
               "same fixed order (e.g., all subjects receive Reference in period 1 and Test in period 2). ",
               "This design lacks randomisation; Period and Treatment effects are fully confounded ",
               "and cannot be separated statistically."),
        tags$p(class = "small",
               "The analysis was performed using a paired model with Subject and Treatment as fixed effects:"),
        eq("ln(PK) = \u03BC + Subject + Treatment + \u03B5"),
        tags$p(class = "small",
               "This is equivalent to a paired t-test on the log-transformed PK parameters. ",
               "The degrees of freedom equal N \u2212 1, where N is the number of subjects who ",
               "completed both periods. ",
               "Because period and treatment effects are confounded, an observed treatment difference ",
               "may partly reflect a period effect (e.g., induction, carry-over, disease progression). ",
               "For this reason the ratio and its confidence interval are reported without a ",
               "bioequivalence conclusion."),
        
        tags$h6(class = "fw-semibold mt-3",
                "Parallel-group design"),
        tags$p(class = "small",
               "A linear model with Treatment as the only fixed effect was fitted:"),
        eq("ln(PK) = \u03BC + Treatment + \u03B5"),
        tags$p(class = "small",
               "The confidence interval assumed equal variances in the two groups (pooled variance), ",
               "with N", tags$sub("T"), " + N", tags$sub("R"), " \u2212 2 residual degrees of freedom. ",
               "The unequal-variance (Welch) interval is shown beside it as supplementary information and does not enter the verdict. ",
               "The residual mean square error estimated the total (between- plus within-subject) variance. ",
               "Parallel designs have lower statistical power than crossover designs because the ",
               "between-subject variability is not separated from the within-subject variability."),
        tags$p(class = "small",
               "When baseline covariates were chosen, the model became"),
        eq("ln(PK) = \u03BC + Treatment + covariates + \u03B5"),
        tags$p(class = "small",
               "Covariates entered as main effects only, with no treatment-by-covariate interaction, so the ",
               "treatment coefficient stayed the log geometric mean ratio. The model was fitted by ordinary ",
               "least squares with pooled variance and N \u2212 2 \u2212 p residual degrees of freedom, where p ",
               "counts the covariate terms (a categorical covariate with k categories has k \u2212 1). Numeric ",
               "covariates entered as they are, or as natural logarithms when the analyst chose that; categorical ",
               "covariates entered as factors. The adjusted interval was the primary result. The unadjusted ",
               "pooled interval was shown beside it, and the Welch interval and the covariate coefficients were ",
               "kept in the downloads."),
        tags$p(class = "small",
               "ICH M13A (2.2.3.4) asks that stratification factors be accounted for in the primary analysis of a ",
               "parallel study. The FDA (2026) says an applicant may consider prespecifying demographic and baseline ",
               "prognostic covariates, which can raise precision without inflating the type I error (see also ",
               "Tsiatis et al., 2008). The covariates must be baseline characteristics, known before the first ",
               "dose, and named before the analysis. The app cannot check when a value was measured, so that ",
               "choice rests with the analyst; the Analysis Record lists the covariates. A missing value in a ",
               "chosen covariate stopped the analysis and named the subjects, so nobody was dropped or imputed. The ",
               "analysis also stopped for a constant covariate, a covariate that repeats the treatment group or ",
               "another covariate, more than five covariates, fewer than 12 subjects per group and fewer than 10 ",
               "residual degrees of freedom. In a crossover the Subject term already absorbs any characteristic of ",
               "the subject, so covariates are offered for parallel groups only."),
        
        tags$h6(class = "fw-semibold mt-3", "Fixed-Effects vs. Mixed-Effects Model"),
        
        tags$p(tags$strong("Fixed-effects model"), " (R base function ", tags$code("lm()"), "):"),
        tags$p(class = "small",
               "Treatment, Period, Sequence, and Subject were all entered as fixed effects (EMA Method A). ",
               "The residual mean square error provided the estimate of within-subject variance, ",
               "pooled over Test and Reference. The residual degrees of freedom were used for inference. ",
               "In a 2\u00D72 crossover, subjects without data for both treatments do not contribute to the treatment ",
               "comparison, so the analysis is a complete-case analysis of the treatment effect; in a replicate design, ",
               "a subject with two or more periods of one treatment still contributes to the period and within-subject variance estimates."),
        
        tags$p(tags$strong("Mixed-effects model"), " (nlme package, version ",
               pkg_ver("nlme"), "; Pinheiro & Bates, 2000):"),
        tags$p(class = "small",
               "Sequence, Period, and Treatment were modelled as fixed effects. ",
               "Subject was modelled as a random intercept (subject identifiers are unique across ",
               "sequences, so this is equivalent to Subject nested within Sequence). In the 2\u00D72 crossover ",
               "and the paired comparison, subjects without data for both treatments were left out before ",
               "either model was fitted:"),
        eq("ln(PK) = (\u03B2", tags$sub("0"), " + \u03B2", tags$sub("Seq"),
           " + \u03B2", tags$sub("Per"), " + \u03B2", tags$sub("Trt"),
           ") + (b", tags$sub("Subj(Seq)"), ") + \u03B5"),
        tags$p(class = "small",
               "The denominator degrees of freedom were determined by the containment method ",
               "as implemented in nlme (not the Satterthwaite or Kenward-Roger approximation). ",
               "For a balanced 2\u00D72\u00D72 crossover with N subjects, this yields N \u2212 2 ",
               "denominator degrees of freedom for the treatment effect. For higher-order designs, ",
               "the containment degrees of freedom depend on the nesting structure and the number ",
               "of subjects completing all periods. ",
               "On a complete 2\u00D72\u00D72 crossover the two models give identical intervals as long as the mean ",
               "square of Subject exceeds the residual mean square. Otherwise the between-subject variance is ",
               "estimated at zero, because a variance cannot be negative, and the two intervals differ. ",
               "Unlike the fixed-effects model, the mixed-effects model also uses subjects with ",
               "data for only one treatment. ICH M13A (2.2.3.2) allows a general linear or a mixed model, ",
               "but its primary analysis includes only subjects with data for both products. ",
               "This mixed model has one within-subject variance for both treatments and a random subject ",
               "intercept (EMA Method B); its results agree with the replicateBE package. It is not the ",
               "FDA model for replicate designs, which has separate Test and Reference variances, a ",
               "subject-by-formulation interaction and Satterthwaite degrees of freedom (SAS PROC MIXED; FDA, 2026). ",
               "Below the RSABE switch the app uses the model chosen here, fixed or mixed, for the ordinary test, ",
               "which is a deviation from the FDA replicate model; the Route column of the results says which ",
               "rows used it."),
        
        tags$h6(class = "fw-semibold mt-3", "90% Confidence Interval and TOST Equivalence"),
        tags$p(
          "The 90% confidence interval for the difference in log-transformed means ",
          "(\u03B4 = \u03BC", tags$sub("T"), " \u2212 \u03BC", tags$sub("R"),
          ") was constructed as:"
        ),
        eq("\u03B4 \u00B1 t", tags$sub("(0.95, df)"), " \u00D7 SE(\u03B4)"),
        tags$p(class = "small",
               "where SE(\u03B4) is the standard error of the treatment coefficient from the model, ",
               "df is the denominator degrees of freedom (residual for fixed-effects; ",
               "containment for mixed-effects), and t", tags$sub("(0.95, df)"),
               " is the 95th percentile of the t-distribution with df degrees of freedom. ",
               "The confidence interval was back-transformed by exponentiation and expressed ",
               "as a percentage:"),
        eq("90% CI = [exp(\u03B4 \u2212 t \u00D7 SE) \u00D7 100%, exp(\u03B4 + t \u00D7 SE) \u00D7 100%]"),
        
        tags$p(class = "small",
               "This 90% confidence interval approach is equivalent to performing two one-sided ",
               "tests (TOST; Schuirmann, 1987) at the 5% significance level each. Bioequivalence ",
               "is concluded if and only if both one-sided null hypotheses (H", tags$sub("01"),
               ": \u03BC", tags$sub("T"), "/\u03BC", tags$sub("R"),
               " \u2264 0.80 and H", tags$sub("02"), ": \u03BC", tags$sub("T"),
               "/\u03BC", tags$sub("R"),
               " \u2265 1.25) are rejected, which occurs precisely when the 90% CI ",
               "falls entirely within [80.00%, 125.00%]. Both levels come from one-sided tests at 5%: the 90% ",
               "two-sided interval for a treatment difference, and the 95% upper bound of the scaled criterion in ",
               "FDA RSABE (see Reference-scaled approaches below)."),
        
        tags$h6(class = "fw-semibold mt-3", "Reference-scaled approaches (EMA ABEL and FDA RSABE)"),
        tags$p(class = "small",
               "For replicate designs the analyst can choose a reference-scaled approach instead of fixed limits. ",
               "The choice is a declaration made before the run and belongs in the protocol; the app never switches ",
               "approach after looking at the data. The 2\u00D73\u00D73 and 2\u00D72\u00D74 designs support both approaches. ",
               "The 2\u00D72\u00D73 design supports EMA ABEL only, because Appendix G of the FDA guidance has no steps for it."),
        tags$p(class = "small",
               tags$strong("EMA ABEL"), " (CPMP/EWP/QWP/1401/98 Rev. 1, section 4.1.10). C", tags$sub("max"),
               " only; AUC is always judged against 80.00\u2013125.00%. CV", tags$sub("wR"),
               " came from the EMA model described above. Up to CV", tags$sub("wR"), " = 30% the limits stay at ",
               "80.00\u2013125.00%. Above it they are exp(\u00B10.760\u00B7s", tags$sub("wR"), "), with s", tags$sub("wR"),
               " = \u221Aln(CV", tags$sub("wR"), tags$sup("2"), " + 1) and CV", tags$sub("wR"),
               " (as a fraction) capped at 0.50, which gives 69.84\u2013143.19% at the cap. Bioequivalence was ",
               "concluded when the 90% confidence interval from the chosen model lay within these limits and the ",
               "point estimate lay within 80.00\u2013125.00%. The guideline asks the applicant to justify that the ",
               "variability is reliable and not the result of outliers; the sensitivity analysis without exclusions ",
               "helps with that. The type I error of ABEL exceeds 5% when the true CV", tags$sub("wR"),
               " lies around 30%: up to 9.2% in the simulations of Labes & Sch\u00FCtz (2016), and 8.0% for a ",
               "2\u00D72\u00D74 study in 24 subjects according to PowerTOST. The app applies the method as the ",
               "guideline describes it, without an adjusted \u03B1."),
        tags$p(class = "small",
               tags$strong("FDA RSABE"), " (Appendix G of the FDA guidance, May 2026). For each subject the ",
               "administrations were ordered by period and two contrasts formed: I, the mean of the Test values minus ",
               "the mean of the Reference values for every subject with a value in every period ",
               "(partial replicate: T \u2212 (R", tags$sub("1"), " + R", tags$sub("2"),
               ")/2; full replicate: (T", tags$sub("1"), " + T", tags$sub("2"), ")/2 \u2212 (R", tags$sub("1"), " + R",
               tags$sub("2"), ")/2), and D = R", tags$sub("1"), " \u2212 R", tags$sub("2"),
               " for every subject with both Reference administrations (both contrasts requiring observations in every sequence)."),
        tags$ol(class = "small",
                tags$li("I ~ Sequence, by least squares, gave the estimate (the mean of the sequence means, each ",
                        "sequence weighted equally), its standard error and 90% limits from the t distribution with ",
                        "n \u2212 m degrees of freedom (n subjects with I, m sequences)."),
                tags$li("x = estimate", tags$sup("2"), " \u2212 SE", tags$sup("2"), "; boundx = the larger of the two squared limits."),
                tags$li("D ~ Sequence gave s", tags$sup("2"), tags$sub("WR"), " = MSE/2 with df", tags$sub("d"),
                        " residual degrees of freedom; s", tags$sub("WR"), " is its square root."),
                tags$li("y = \u2212\u03B8\u00B7s", tags$sup("2"), tags$sub("WR"), ", with \u03B8 = (ln 1.25 / 0.25)",
                        tags$sup("2"), " = 0.7967; boundy = y\u00B7df", tags$sub("d"), " / \u03C7", tags$sup("2"),
                        tags$sub("0.95, dfd"), ", where \u03C7", tags$sup("2"), " is the 95th percentile."),
                tags$li("Criterion bound = (x + y) + \u221A((boundx \u2212 x)", tags$sup("2"), " + (boundy \u2212 y)",
                        tags$sup("2"), "), the 95% upper confidence bound of the scaled criterion (Howe, 1974).")),
        tags$p(class = "small",
               "If s", tags$sub("WR"), " was 0.294 or higher, the scaled route applied: RSABE was met when the criterion ",
               "bound was at or below 0 and the point estimate, 100\u00B7exp(estimate), lay within 80.00\u2013125.00%, ",
               "rounded to two decimals at both limits. Below 0.294 nothing was scaled, and the ordinary test against ",
               "80.00\u2013125.00% was used with the model chosen above. The scaled limits implied by s", tags$sub("WR"),
               " are exp(\u00B1ln 1.25\u00B7s", tags$sub("WR"), "/0.25); the results table shows them."),
        tags$p(class = "small",
               "Two within-subject SDs are in play. s", tags$sub("wR"), " (EMA model) is the residual SD of the ",
               "period-adjusted model fitted to the Reference data. s", tags$sub("WR"),
               " (FDA contrasts) comes from the difference between the two Reference administrations of each ",
               "subject. They are estimated differently and can differ; the table names the one it shows."),
        tags$p(class = "small",
               "The FDA recommends at least 24 evaluable subjects for RSABE; the app warns below 24 and still ",
               "computes. The PowerTOST documentation reports an inflated type I error for the FDA method when the ",
               "true CV", tags$sub("wR"), " is at or below about 30%, that is, around and below the switch. The partial ",
               "replicate cannot estimate the Test variance, and with unequal variances its consumer risk can exceed 5% ",
               "(Tothfalusi & Endrenyi, 2016). A subject missing Test still contributes D when both Reference periods ",
               "are present, and the subject counts for I and D are in the downloads. The app does not implement the ",
               "exact method of Tothfalusi & Endrenyi or other corrections, which neither agency has adopted."),

        tags$h6(class = "fw-semibold mt-3", "Partial AUCs"),
        tags$p(class = "small",
               "Partial AUCs, and the maximum concentration within an interval, were log-transformed and analysed ",
               "with the same model and confidence interval as the other parameters. The analyst marked each ",
               "interval as pivotal or supportive: a pivotal metric received a bioequivalence conclusion, a ",
               "supportive metric only its ratio and confidence interval. When several metrics were pivotal, each ",
               "had to meet the acceptance limits on its own. This is an intersection-union test, so no adjustment ",
               "for multiplicity was made. A metric with a value of zero in any profile of the comparison received ",
               "no estimate and no conclusion, because zero cannot be log-transformed and leaving such profiles out ",
               "would bias the ratio."),
        tags$p(class = "small",
               "For each metric the table reports how many profiles per treatment had no value, how many had a ",
               "value of zero, and how many rested mainly on concentrations set by the BLQ rule. A profile of the ",
               "last kind can move a ratio on the log scale without being a zero, which is why it is counted."),
        tags$p(class = "small",
               "The EMA allows the acceptance criteria for a partial AUC to be widened in the same way as for C",
               tags$sub("max"), " of a highly variable product (EMA/CHMP/EWP/280/96 Rev1, section 6.8.2.2). ",
               "Under EMA ABEL this application widens C", tags$sub("max"), " only. For a partial AUC it uses the limits ",
               "the analyst entered, which can be widened by hand when the protocol pre-specifies it; the app then also ",
               "requires the point estimate within 80.00\u2013125.00%."),

        tags$h6(class = "fw-semibold mt-3", "Bioequivalence Conclusion"),
        tags$p(
          "Bioequivalence was concluded if the 90% confidence interval for the geometric ",
          "mean ratio (Test/Reference) fell entirely within the pre-specified acceptance ",
          "limits (default: 80.00\u2013125.00%), in accordance with ICH M13A (2024), EMA (2010) and FDA (2026) ",
          "guidance. For single-dose studies ICH M13A takes C", tags$sub("max"), " and AUC", tags$sub("0\u2013t"),
          " as the primary parameters; AUC", tags$sub("0\u2013\u221E"), " is an additional parameter. ",
          "The confidence limits were rounded to two decimals, with halves rounded up as in SAS, before comparison with the acceptance ",
          "limits (FDA, Statistical Approaches to Establishing Bioequivalence, 2026). The Reference ",
          "treatment was chosen by the analyst. With EMA ABEL or FDA RSABE chosen, the verdict followed the ",
          "rules under Reference-scaled approaches: for ABEL the confidence interval within the computed limits ",
          "and the point estimate within 80.00\u2013125.00%, for RSABE the criterion bound at or below 0 and the ",
          "point estimate within 80.00\u2013125.00% when s", tags$sub("WR"), " was 0.294 or higher."
        ),

        tags$h6(class = "fw-semibold mt-3", "Excluded Data"),
        tags$p(
          "Samples or whole profiles were left out only for a documented reason, preferably one defined in ",
          "the protocol (ICH M13A). An excluded sample was treated as never collected, before the BLQ rule ",
          "was applied. An excluded profile kept its NCA result but was left out of the summary statistics, ",
          "the mean curves and the bioequivalence comparison. The ICH M13A checks used the data before ",
          "exclusions, and the comparison was repeated without the exclusions as a sensitivity analysis. ",
          "With a scaled approach an exclusion also changes the estimate of the Reference variability, on which ",
          "the limits or the criterion depend, so the scaled result with and without the exclusions should be ",
          "compared. The EMA asks the applicant to show that a high CV", tags$sub("wR"),
          " is not the result of outliers."
        ),
        
        ref_box(
          tags$strong("Software references:"),
          tags$br(),
          "R Core Team. R: A Language and Environment for Statistical Computing. ",
          "R Foundation for Statistical Computing, Vienna, Austria, ", r_year, ".",
          tags$br(),
          "Pinheiro JC, Bates DM. ", tags$em("Mixed-Effects Models in S and S-PLUS"),
          ". Springer, New York, 2000.",
          tags$br(), tags$br(),
          tags$strong("Methodological reference:"),
          tags$br(),
          "Schuirmann DJ. A comparison of the two one-sided tests procedure and the power approach for ",
          "assessing the equivalence of average bioavailability. ",
          tags$em("J Pharmacokinet Biopharm"), ". 1987;15(6):657\u2013680.",
          tags$br(), tags$br(),
          tags$strong("Regulatory guidance:"),
          tags$br(),
          "ICH. M13A: Bioequivalence for immediate-release solid oral dosage forms. Step 4, 23 July 2024; in effect in the EU from 25 January 2025.",
          tags$br(),
          "EMA. Guideline on the Investigation of Bioequivalence. CPMP/EWP/QWP/1401/98 Rev. 1. 2010 (section 4.1.10: highly variable drug products).",
          tags$br(),
          "FDA. Statistical Approaches to Establishing Bioequivalence. Guidance for Industry. May 2026 (Appendix G: reference-scaled average bioequivalence).",
          tags$br(),
          "Davit BM, Chen ML, Conner DP, et al. Implementation of a reference-scaled average bioequivalence approach ",
          "for highly variable generic drug products by the US Food and Drug Administration. ",
          tags$em("AAPS J"), ". 2012;14(4):915\u201324. doi:10.1208/s12248-012-9406-x.",
          tags$br(),
          "Howe WG. Approximate confidence limits on the mean of X+Y where X and Y are two tabled independent ",
          "random variables. ", tags$em("J Am Stat Assoc"), ". 1974;69:789\u2013794.",
          tags$br(),
          "Tothfalusi L, Endrenyi L. An exact procedure for the evaluation of reference-scaled average bioequivalence. ",
          tags$em("AAPS J"), ". 2016;18(2):476\u201389. doi:10.1208/s12248-016-9873-6.",
          tags$br(),
          "Labes D, Sch\u00FCtz H. Inflation of type I error in the evaluation of scaled average bioequivalence, ",
          "and a method for its control. ", tags$em("Pharm Res"), ". 2016;33(11):2805\u201314. ",
          "doi:10.1007/s11095-016-2006-1.",
          tags$br(),
          "Tsiatis AA, Davidian M, Zhang M, Lu X. Covariate adjustment for two-sample treatment comparisons in ",
          "randomized clinical trials: a principled yet flexible approach. ", tags$em("Stat Med"),
          ". 2008;27(23):4658\u201377. doi:10.1002/sim.3113.",
          tags$br(),
          "Hopefl R, et al. A 2024 update on US FDA implementation of partial area under the curve into ",
          "bioavailability and bioequivalence assessments. ", tags$em("Clin Pharmacol Ther"), ". 2025;117:1185\u201393.",
          tags$br(),
          "EMA. Guideline on the pharmacokinetic and clinical evaluation of modified release dosage forms. ",
          "EMA/CHMP/EWP/280/96 Rev1. Adopted 20 November 2014, effective 1 June 2015."
        )
      ),
      
      # ================================================================
      # POWER & SAMPLE SIZE
      # ================================================================
      nav_panel(
        "Power & Sample Size",
        icon = icon("calculator"),
        
        tags$h5(class = "fw-bold mt-3", "Power Analysis and Sample Size Estimation"),
        
        tags$p(
          "Power and sample size calculations were performed using the PowerTOST R package ",
          "(version ", pkg_ver("PowerTOST"),
          "; Labes et al.), which implements exact methods based on Owen\u2019s Q function ",
          "(Owen, 1965) for average bioequivalence and simulation-based approaches for ",
          "reference-scaled methods."
        ),
        
        tags$h6(class = "fw-semibold mt-3",
                "Average Bioequivalence (ABE)"),
        tags$p(class = "small",
               "Sample size was determined using the exact power function for the ",
               "two one-sided tests (TOST) procedure (Schuirmann, 1987). ",
               "The required inputs were: the within-subject coefficient of variation (CV), ",
               "the expected geometric mean ratio (Test/Reference, denoted \u03B8", tags$sub("0"),
               "), the significance level (\u03B1 = 0.05), the target power (typically 0.80 or 0.90), ",
               "and the bioequivalence limits (\u03B8", tags$sub("1"),
               " = 0.80, \u03B8", tags$sub("2"), " = 1.25). ",
               "Power was computed as the probability of rejecting both one-sided null hypotheses ",
               "simultaneously, evaluated exactly via Owen\u2019s Q function."),
        
        tags$p(class = "small",
               "For a pivotal partial AUC, the sample size was based on the within-subject CV of that partial AUC, ",
               "which can be higher than that of AUC", tags$sub("0\u2013t"), " (Hopefl et al., 2025)."),

        tags$h6(class = "fw-semibold mt-3",
                "Highly Variable Drugs: EMA (ABEL)"),
        tags$p(class = "small",
               "For highly variable drug products (within-subject CV", tags$sub("wR"),
               " of the reference > 30%), ",
               "the EMA allows widening of the acceptance limits based on the within-subject ",
               "variability of the reference product (Average Bioequivalence with Expanding ",
                "Limits; ABEL). Power was estimated by simulation in PowerTOST (100,000 simulated studies ",
               "for sample size and point power, 10,000 per point on the power curve and sensitivity table), using the within-subject CVs of ",
               "both the Test and the Reference. The acceptance limits were scaled as:"),
        eq("[exp(\u2212k \u00D7 s", tags$sub("wR"), "), exp(+k \u00D7 s", tags$sub("wR"),
           ")]  where s", tags$sub("wR"), " = sqrt(MSE", tags$sub("R"),
           ") and k = 0.760"),
        tags$p(class = "small",
               "The limits were capped at [69.84%, 143.19%]. A point estimate constraint ",
               "of 80.00\u2013125.00% also applied. Widened limits apply to C",
               tags$sub("max"), " only; AUC was judged against 80.00\u2013125.00%. The Bioequivalence Testing path ",
               "applies the same limits to a replicate study when EMA ABEL is chosen, so the planned and the analysed ",
               "criterion agree."),
        
        tags$h6(class = "fw-semibold mt-3",
                "Highly Variable Drugs: FDA (RSABE)"),
        tags$p(class = "small",
               "The FDA uses Reference-Scaled Average Bioequivalence (RSABE) for HVDs ",
               "(CV", tags$sub("wR"), " > 30%). The criterion is the linearized scaled statistic:"),
        eq("(\u03BC", tags$sub("T"), " \u2212 \u03BC", tags$sub("R"),
           ")\u00B2 \u2212 \u03B8 \u00D7 \u03C3\u00B2", tags$sub("wR"),
           " \u2264 0"),
        tags$p(class = "small",
               "where \u03B8 = (ln 1.25 / \u03C3", tags$sub("0"),
               ")\u00B2 and \u03C3", tags$sub("0"),
               " = 0.25 (\u03B8 \u2248 0.797). Reference-scaled BE requires the 95% upper confidence bound ",
               "of this statistic, obtained with Howe's method, to be \u2264 0 (FDA, 2026); a point estimate ",
               "constraint of 80.00\u2013125.00% also applies. Power was estimated by simulation using PowerTOST (2\u00D73\u00D73 and 2\u00D72\u00D74 designs). ",
               "The Bioequivalence Testing path applies this criterion (Appendix G) to a 2\u00D73\u00D73 or ",
               "2\u00D72\u00D74 study when FDA RSABE is chosen. The FDA recommends at least 24 evaluable subjects."),
        
        tags$h6(class = "fw-semibold mt-3",
                "Narrow Therapeutic Index Drugs (NTID)"),
        tags$p(class = "small",
               "For NTI drugs, the FDA requires tightened limits using a scaled approach ",
               "(regulatory constant \u03b8 = (ln 1.11111 / 0.10)\u00B2), combined with the conventional 80.00\u2013125.00% ",
               "test and the requirement that the upper 90% confidence limit of \u03C3", tags$sub("wT"),
               " / \u03C3", tags$sub("wR"), " does not exceed 2.5. Power was estimated by simulation using PowerTOST. ",
               "This scaled test is for planning only; the Bioequivalence Testing path does not apply it."),
        
        tags$h6(class = "fw-semibold mt-3", "Supported Study Designs"),
        tags$table(
          class = "table table-sm small",
          tags$thead(class = "table-light",
            tags$tr(tags$th("Design"), tags$th("Description"))
          ),
          tags$tbody(
            tags$tr(tags$td("2\u00D72\u00D72"), tags$td("Standard 2-sequence, 2-period crossover (TR|RT)")),
            tags$tr(tags$td("2\u00D72\u00D73"), tags$td("2-sequence, 3-period full replicate (TRT|RTR; ABE, EMA ABEL, and NTID planning)")),
            tags$tr(tags$td("2\u00D73\u00D73"), tags$td("3-sequence, 3-period partial replicate (TRR|RTR|RRT)")),
            tags$tr(tags$td("2\u00D72\u00D74"), tags$td("2-sequence, 4-period full replicate (TRTR|RTRT)")),
            tags$tr(tags$td("Parallel"), tags$td("Two parallel groups (each subject receives one treatment)"))
          )
        ),
        
        ref_box(
          tags$strong("Software reference:"),
          tags$br(),
          "Labes D, Sch\u00FCtz H, Lang B. PowerTOST: Power and Sample Size for (Bio)Equivalence Studies. ",
          "R package version ", pkg_ver("PowerTOST"), ".",
          tags$br(), tags$br(),
          tags$strong("Methodological references:"),
          tags$br(),
          "Schuirmann DJ. A comparison of the two one-sided tests procedure and the power approach for ",
          "assessing the equivalence of average bioavailability. ",
          tags$em("J Pharmacokinet Biopharm"), ". 1987;15(6):657\u2013680.",
          tags$br(),
          "Owen DB. A special case of a bivariate non-central t-distribution. ",
          tags$em("Biometrika"), ". 1965;52(3/4):437\u2013446."
        )
      ),
      
      # ================================================================
      # EXAMPLE PARAGRAPHS
      # ================================================================
      nav_panel(
        "Example Paragraph",
        icon = icon("copy"),
        
        tags$h5(class = "fw-bold mt-3", "Example Methods Paragraphs"),
        tags$p(class = "text-muted small",
               "Copy and adapt these texts for your manuscript. Replace items in [brackets] with your study details. ",
               "All text is written in past tense as appropriate for a Methods section."),
        
        tags$h6(class = "fw-semibold mt-3", "Standard PK study"),
        tags$div(
          class = "border rounded p-3 bg-light mb-3",
          style = "font-size: 0.88rem;",
          tags$p(
            "Pharmacokinetic parameters were determined by non-compartmental analysis. ",
            "The area under the plasma concentration\u2013time curve from time zero to the ",
            "last measurable concentration (AUC", tags$sub("0\u2013t"), ") was calculated using the ",
            "linear-up/log-down trapezoidal method. AUC from zero to infinity ",
            "(AUC", tags$sub("0\u2013\u221E"), ") was obtained by adding C", tags$sub("last"),
            "/\u03BB", tags$sub("z"), " to AUC", tags$sub("0\u2013t"),
            ". The terminal elimination rate constant (\u03BB", tags$sub("z"),
            ") was estimated by log-linear regression of the terminal phase, ",
            "selecting the number of points yielding the highest adjusted R\u00B2 ",
            "(\u2265 0.70). The terminal half-life was calculated as ln(2)/\u03BB", tags$sub("z"),
            ". C", tags$sub("max"), " and T", tags$sub("max"),
            " were obtained directly from the observed data. ",
            "T", tags$sub("max"), " was reported as median (range). ",
            "Apparent oral clearance (CL/F) was calculated as Dose/AUC", tags$sub("0\u2013\u221E"),
            " and apparent volume of distribution (V", tags$sub("z"),
            "/F) as Dose/(\u03BB", tags$sub("z"), " \u00D7 AUC", tags$sub("0\u2013\u221E"),
            "). Concentrations below the LLOQ ([state value and unit]) were handled ",
            "according to [state rule, e.g., Rule 1: pre-first-quantifiable set to zero, ",
            "post-last-quantifiable treated as missing]. ",
            "Descriptive statistics included arithmetic mean, SD, CV%, geometric mean, ",
            "and geometric CV% for C", tags$sub("max"), " and AUC parameters. ",
            "All NCA computations were performed using the NonCompart R package (version ",
            pkg_ver("NonCompart"), "; Kim et al., 2018)."
          )
        ),
        
        tags$h6(class = "fw-semibold mt-3", "Bioequivalence study"),
        tags$div(
          class = "border rounded p-3 bg-light mb-3",
          style = "font-size: 0.88rem;",
          tags$p(
            "Bioequivalence was assessed in a [2-period, 2-sequence crossover (TR|RT) / ",
            "3-period full replicate (TRT|RTR) / 3-sequence partial replicate (TRR|RTR|RRT) / ",
            "4-period full replicate (TRTR|RTRT) / ",
            "parallel-group] study with [N] [healthy subjects / patients]. ",
            "PK parameters (C", tags$sub("max"),
            ", AUC", tags$sub("0\u2013t"), ", AUC", tags$sub("0\u2013\u221E"),
            ") were determined by non-compartmental analysis as described above. ",
            "Log-transformed PK parameters were analysed using a linear ",
            "[fixed-effects model with Sequence, Subject(Sequence), Period and Treatment as fixed effects / ",
            "mixed-effects model with Sequence, Period and Treatment as fixed effects and Subject as a random effect]. ",
            "[For the mixed-effects model, denominator degrees of freedom were determined ",
            "by the containment method as implemented in the nlme R package.] ",
            "The 90% confidence interval for the geometric mean ratio (Test/Reference) ",
            "was constructed from the treatment coefficient and its standard error. ",
            "This 90% CI approach is equivalent to two one-sided tests at the 5% level ",
            "(Schuirmann, 1987). ",
            "Bioequivalence was concluded if the 90% CI fell entirely within the ",
            "standard acceptance limits of 80.00\u2013125.00%, with the confidence limits rounded to two decimals (ICH M13A, 2024; EMA, 2010; FDA, 2026). ",
            "[For a replicate study without a pre-specified scaled approach: Reference-scaled approaches were not ",
            "applied. If the protocol specified EMA ABEL or FDA RSABE, use the matching paragraph below.] ",
            "The NCA was performed using NonCompart (version ",
            pkg_ver("NonCompart"),
            "; Kim et al., 2018)",
            "[, the mixed-effects model using nlme (version ",
            pkg_ver("nlme"),
            "; Pinheiro & Bates, 2000)], ",
            "and sample size estimation using PowerTOST (version ",
            pkg_ver("PowerTOST"),
            "; Labes et al.). All analyses were conducted in R (",
            r_ver, "; R Core Team, ", r_year, ")."
          )
        ),
        
        tags$h6(class = "fw-semibold mt-3", "Parallel-group study with baseline covariates"),
        tags$div(
          class = "border rounded p-3 bg-light mb-3",
          style = "font-size: 0.88rem;",
          tags$p(
            "Bioequivalence was assessed in a parallel-group study with [N] subjects. Log-transformed PK ",
            "parameters were analysed with a linear model containing Treatment and the baseline covariates ",
            "[age, weight, sex], which were named in the [protocol / statistical analysis plan] before the analysis ",
            "and were known before the first dose. The covariates entered as main effects, with no ",
            "treatment-by-covariate interaction. The 90% confidence interval for the geometric mean ratio ",
            "(Test/Reference) was obtained from the treatment coefficient, with pooled variance and [N \u2212 2 \u2212 p] ",
            "residual degrees of freedom. [The unadjusted interval was [x\u2013y]%.] Bioequivalence was concluded if the ",
            "adjusted 90% confidence interval fell entirely within 80.00\u2013125.00% (ICH M13A, 2024; FDA, 2026)."
          )
        ),

        tags$h6(class = "fw-semibold mt-3", "Bioequivalence with expanding limits (EMA ABEL)"),
        tags$div(
          class = "border rounded p-3 bg-light mb-3",
          style = "font-size: 0.88rem;",
          tags$p(
            "The [protocol] specified the EMA approach with expanding limits (ABEL) for C", tags$sub("max"),
            " before the study, because the within-subject variability of the Reference was expected to exceed 30%. ",
            "CV", tags$sub("wR"), " was estimated from the subjects who received the Reference at least twice, with the ",
            "model Sequence + Subject + Period. Where CV", tags$sub("wR"), " was above 30%, the limits for C",
            tags$sub("max"), " were widened to exp(\u00B10.760\u00B7s", tags$sub("wR"), "), with CV", tags$sub("wR"),
            " capped at 50% (69.84\u2013143.19%). Bioequivalence was concluded if the 90% confidence interval for C",
            tags$sub("max"), " fell within the limits so obtained and the point estimate within 80.00\u2013125.00%. AUC was ",
            "judged against 80.00\u2013125.00%. [CV", tags$sub("wR"), " was [x]% and the limits [a\u2013b]%.] ",
            "[State how outliers, and their influence on CV", tags$sub("wR"), ", were examined (EMA, 2010, section 4.1.10).]"
          )
        ),

        tags$h6(class = "fw-semibold mt-3", "Reference-scaled bioequivalence (FDA RSABE)"),
        tags$div(
          class = "border rounded p-3 bg-light mb-3",
          style = "font-size: 0.88rem;",
          tags$p(
            "The [protocol] specified reference-scaled average bioequivalence (RSABE) for [C", tags$sub("max"),
            " and AUC] before the study, following Appendix G of the FDA guidance (FDA, 2026; Davit et al., 2012). ",
            "The difference between the mean Test and the mean Reference of the log-transformed metric (for subjects ",
            "with both treatments), and the difference between the two Reference administrations (for subjects with ",
            "both Reference periods), were analysed by least squares with Sequence as the only factor. Where the ",
            "within-subject standard deviation of the Reference (s", tags$sub("WR"), ") was 0.294 or higher, ",
            "bioequivalence was concluded if the 95% upper confidence bound of the linearized criterion (\u03BC",
            tags$sub("T"), " \u2212 \u03BC", tags$sub("R"), ")", tags$sup("2"), " \u2212 0.7967\u00B7\u03C3",
            tags$sup("2"), tags$sub("WR"), " was at or below zero and the point estimate lay within 80.00\u2013125.00%. ",
            "Where s", tags$sub("WR"), " was below 0.294, the standard test against 80.00\u2013125.00% was used. ",
            "[[n_I] subjects contributed to the treatment contrast and [n_D] to s", tags$sub("WR"), "; s",
            tags$sub("WR"), " was [x].]"
          )
        ),

        tags$h6(class = "fw-semibold mt-3", "Partial AUC"),
        tags$div(
          class = "border rounded p-3 bg-light mb-3",
          style = "font-size: 0.88rem;",
          tags$p(
            "Partial AUCs were calculated over [state the intervals, e.g., 0\u201330 min and 30 min\u20132 h], as ",
            "specified in the [protocol / product-specific guidance] (Hopefl et al., 2025), using the [linear-up/log-down] trapezoidal ",
            "method. [An interval ending at t ended at the last measurable concentration of each profile.] ",
            "Partial AUCs were not extrapolated beyond the last measurable concentration. Concentrations below ",
            "the LLOQ were handled according to [state the rule]. [State the metric(s)] [was/were] pivotal and ",
            "[state the metric(s)] supportive; each pivotal metric had to meet the acceptance limits of ",
            "80.00\u2013125.00%."
          )
        ),

        tags$h6(class = "fw-semibold mt-3", "References for your manuscript"),
        tags$div(
          class = "border rounded p-3 bg-light small",
          tags$p("Kim H, Han S, Cho YS, Yoon SK, Bae KS. Development of R packages: 'NonCompart' and ",
                 "'ncar' for noncompartmental analysis (NCA). ", tags$em("Transl Clin Pharmacol"), ". 2018;26(1):10\u201315."),
          tags$p("Hopefl R, et al. A 2024 update on US FDA implementation of partial area under the curve into ",
                 "bioavailability and bioequivalence assessments. ", tags$em("Clin Pharmacol Ther"), ". 2025;117:1185\u201393."),
          tags$p("Labes D, Sch\u00FCtz H, Lang B. PowerTOST: Power and Sample Size for ",
                 "(Bio)Equivalence Studies. R package version ",
                 pkg_ver("PowerTOST"), "."),
          tags$p("Owen DB. A special case of a bivariate non-central t-distribution. ",
                 tags$em("Biometrika"), ". 1965;52(3/4):437\u2013446."),
          tags$p("Pinheiro JC, Bates DM. ", tags$em("Mixed-Effects Models in S and S-PLUS"),
                 ". Springer, New York, 2000."),
          tags$p("R Core Team. R: A Language and Environment for Statistical Computing. ",
                 "R Foundation for Statistical Computing, Vienna, Austria, ", r_year, "."),
          tags$p("Schuirmann DJ. A comparison of the two one-sided tests procedure and ",
                 "the power approach for assessing the equivalence of average bioavailability. ",
                 tags$em("J Pharmacokinet Biopharm"), ". 1987;15(6):657\u2013680."),
          tags$p("Sch\u00FCtz H, Labes D, Fuglsang A. Reference datasets for 2-treatment, 2-sequence, ",
                 "2-period bioequivalence studies. ",
                 tags$em("AAPS J"), ". 2014;16(6):1292\u20131297."),
          tags$p("Fuglsang A, Sch\u00FCtz H, Labes D. Reference datasets for bioequivalence trials ",
                 "in a two-group parallel design. ",
                 tags$em("AAPS J"), ". 2015;17(2):400\u2013404."),
          tags$p("Smith BP, Vandenhende FR, DeSante KA, et al. Confidence interval criteria for ",
                 "assessment of dose proportionality. ", tags$em("Pharm Res"), ". 2000;17(10):1278\u20131283."),
          tags$p("Yeh KC, Kwan KC. A comparison of numerical integrating algorithms by trapezoidal, ",
                 "Lagrange, and spline approximation. ",
                 tags$em("J Pharmacokinet Biopharm"), ". 1978;6(1):79\u201398."),
          tags$p("ICH. M13A: Bioequivalence for immediate-release solid oral dosage forms. Step 4, 23 July 2024; in effect in the EU from 25 January 2025."),
          tags$p("EMA. Guideline on the Investigation of Bioequivalence. ",
                 "CPMP/EWP/QWP/1401/98 Rev. 1. 2010."),
          tags$p("Davit BM, Chen ML, Conner DP, et al. Implementation of a reference-scaled average bioequivalence ",
                 "approach for highly variable generic drug products by the US Food and Drug Administration. ",
                 tags$em("AAPS J"), ". 2012;14(4):915\u201324."),
          tags$p("Howe WG. Approximate confidence limits on the mean of X+Y where X and Y are two tabled independent ",
                 "random variables. ", tags$em("J Am Stat Assoc"), ". 1974;69:789\u2013794."),
          tags$p("Tothfalusi L, Endrenyi L. An exact procedure for the evaluation of reference-scaled average ",
                 "bioequivalence. ", tags$em("AAPS J"), ". 2016;18(2):476\u201389."),
          tags$p("Labes D, Sch\u00FCtz H. Inflation of type I error in the evaluation of scaled average ",
                 "bioequivalence, and a method for its control. ", tags$em("Pharm Res"), ". 2016;33(11):2805\u201314."),
          tags$p("Tsiatis AA, Davidian M, Zhang M, Lu X. Covariate adjustment for two-sample treatment comparisons in ",
                 "randomized clinical trials: a principled yet flexible approach. ", tags$em("Stat Med"),
                 ". 2008;27(23):4658\u201377."),
          tags$p("FDA. Statistical Approaches to Establishing Bioequivalence. Guidance for Industry. May 2026.")
        )
      )
    )
  )
  }, error = function(e) {
    tags$div(
      class = "container-fluid py-4",
      style = "max-width: 900px; margin: 0 auto;",
      tags$div(class = "alert alert-danger",
               tags$h5("Error loading Statistical Methods page"),
               tags$p("Details: ", e$message))
    )
  })
}
