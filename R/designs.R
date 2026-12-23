# ============================================================================
# NCA Assistant — Bioequivalence study design registry
# ============================================================================
# One table describes every design the app knows: which the planner offers
# for which method, which the analysis accepts, and how each is modelled.
# Plan a Study and Bioequivalence Testing both build their menus from it, and
# the About page renders it, so the scope statement cannot drift from the code.
#
# code            analysis design code (also recorded in the Analysis Record)
# powertost_code  design name in PowerTOST (planner)
# model           "parallel", "crossover" (EMA Method A ANOVA) or "paired"
# plan_*          offered by Plan a Study for ABE / ABEL+RSABE / FDA NTID
# verdict         the analysis issues a bioequivalence verdict

# The one wording of what the analysis does. app.R (intended use, design card),
# the Statistical Methods page and the README use it; a validation test compares
# the copies (README.md is static text and must match it exactly).
BE_SCOPE_STATEMENT <- paste0("Average bioequivalence for every design, plus EMA ABEL and FDA RSABE for replicate designs. ",
                             "The FDA scaled test for narrow therapeutic index drugs is for planning only. ",
                             "Studies run in several groups (ICH M13A, 2.2.3.5) are not modelled; a group column in the file is ignored.")

BE_DESIGNS <- data.frame(
  code           = c("2x2x2", "2x2x3", "2x3x3", "2x2x4", "parallel", "paired"),
  label          = c("2×2 standard crossover (TR | RT)",
                     "2×2×3 full replicate (TRT | RTR)",
                     "2×3×3 partial replicate (TRR | RTR | RRT)",
                     "2×2×4 full replicate (TRTR | RTRT)",
                     "Parallel groups",
                     "Paired comparison (single sequence — not a bioequivalence design)"),
  powertost_code = c("2x2", "2x2x3", "2x3x3", "2x2x4", "parallel", "paired"),
  model          = c("crossover", "crossover", "crossover", "crossover", "parallel", "paired"),
  n_periods      = c(2, 3, 3, 4, 1, 2),
  n_sequences    = c(2, 2, 3, 2, NA, 1),
  replicated     = c(FALSE, TRUE, TRUE, TRUE, FALSE, FALSE),
  plan_abe       = c(TRUE, TRUE, TRUE, TRUE, TRUE, FALSE),
  plan_scaled    = c(FALSE, TRUE, TRUE, TRUE, FALSE, FALSE),
  plan_rsabe     = c(FALSE, FALSE, TRUE, TRUE, FALSE, FALSE),
  plan_ntid      = c(FALSE, FALSE, FALSE, TRUE, FALSE, FALSE),
  verdict        = c(TRUE, TRUE, TRUE, TRUE, TRUE, FALSE),
  analysis_note  = c("Standard ABE, EMA Method A model.",
                     "ABE (EMA Method A model) or EMA ABEL; CVwR and CVwT reported.",
                     "ABE, EMA ABEL or FDA RSABE; CVwR reported, CVwT not estimable (test given once).",
                     "ABE, EMA ABEL or FDA RSABE; CVwR and CVwT reported.",
                     "ABE, one-way model on treatment, with optional baseline covariates.",
                     "Ratio and CI only; period and treatment are confounded, so no verdict."),
  stringsAsFactors = FALSE
)

# Design codes used by earlier versions (and possibly in saved records)
LEGACY_DESIGN_CODES <- c(crossover_2x2 = "2x2x2", replicate_2x2x4 = "2x2x4",
                         crossover_fixed_order = "paired", parallel = "parallel")

#' Model family for a design code ("parallel", "crossover" or "paired")
#' Accepts current and legacy codes; the legacy "crossover_3period" was used
#' for both 2x2x3 and 2x3x3, which share the crossover model.
be_design_model <- function(code) {
  if (identical(code, "crossover_3period")) return("crossover")
  if (code %in% names(LEGACY_DESIGN_CODES)) code <- LEGACY_DESIGN_CODES[[code]]
  m <- BE_DESIGNS$model[BE_DESIGNS$code == code]
  if (length(m) == 1) m else "crossover"
}

#' Analysis menu choices: label -> code
be_analysis_choices <- function() {
  stats::setNames(BE_DESIGNS$code, BE_DESIGNS$label)
}

#' Planner choices for a method: named vector PowerTOST code -> label
#' @param method "abe", "abel", "rsabe" or "ntid"
planner_designs <- function(method) {
  keep <- switch(method,
                 abe = BE_DESIGNS$plan_abe,
                 abel = BE_DESIGNS$plan_scaled,
                 rsabe = BE_DESIGNS$plan_rsabe,
                 ntid = BE_DESIGNS$plan_ntid,
                 BE_DESIGNS$plan_abe)
  stats::setNames(BE_DESIGNS$label[keep], BE_DESIGNS$powertost_code[keep])
}

# Sequence counts a design also runs with. A 2x2x4 full replicate is usually
# TRTR | RTRT, but four sequences (for example TRTR | RTRT | TRRT | RTTR) are the
# same design with four periods and are analysed by the same model.
BE_ALT_SEQUENCES <- list("2x2x4" = 4)

#' Compare the selected design with the structure detected in the data
#'
#' The run is refused when this returns a message (run_be_analysis()).
#' @param code Selected design code
#' @param detected Output of detect_study_design()
#' @param orders The treatment order each sequence label carries, named by
#'   label (be_sequence_orders()); NULL when it cannot be read. Two labels with
#'   the same order (TR-G1 and TR-G2) are reported as a study run in groups.
#' @return NULL when consistent (or not checkable), otherwise a message
check_design_against_data <- function(code, detected, orders = NULL) {
  if (is.null(detected)) return(NULL)
  row <- BE_DESIGNS[BE_DESIGNS$code == code, ]
  if (nrow(row) != 1) return(NULL)
  if (row$model == "parallel") {
    if (isTRUE(detected$n_periods > 1))
      return(paste0("Parallel groups was selected, but the data have ", detected$n_periods, " periods. ",
                    "A parallel study has one period per subject. Select the crossover design that matches the ",
                    "study, or check the Period column on the Upload page."))
    # The same subject in both groups breaks the independence the model assumes
    if (isTRUE(detected$several_treatments_per_subject))
      return(paste0("Parallel groups was selected, but at least one subject ID has data for more than one treatment. ",
                    "If this is a crossover study, map the Period column on the Upload page and select the crossover ",
                    "design. If it is a parallel-group study, give every subject a unique ID across the groups."))
    return(NULL)
  }
  if (row$model == "crossover" && isTRUE(detected$n_periods <= 1) && isTRUE(detected$several_treatments_per_subject))
    return(paste0("The selected design (", row$label, ") is a crossover, but the data have no Period column with ",
                  "two or more periods. Without it the period effect cannot be estimated, so the analysis gives no ",
                  "bioequivalence verdict. Map the Period column on the Upload page, or add it to the file."))
  if (row$model == "crossover" && isTRUE(detected$n_periods <= 1))
    return(paste0("The selected design (", row$label, ") is a crossover, but the data have one period ",
                  "per subject. Either no Period column is mapped or the study is a parallel-group study. ",
                  "Select Parallel groups, or map the Period column on the Upload page."))
  issues <- character(0)
  if (!is.na(row$n_periods) && !is.null(detected$n_periods) && detected$n_periods > 1 &&
      detected$n_periods != row$n_periods)
    issues <- c(issues, paste0(detected$n_periods, " periods (expected ", row$n_periods, ")"))
  n_seq <- detected$n_sequences
  if (!is.na(row$n_sequences) && !is.null(n_seq) && n_seq > 1 &&
      !n_seq %in% c(row$n_sequences, BE_ALT_SEQUENCES[[code]]))
    issues <- c(issues, paste0(n_seq, " sequences (expected ", row$n_sequences,
                               if (!is.null(BE_ALT_SEQUENCES[[code]])) paste0(" or ", BE_ALT_SEQUENCES[[code]]), ")"))
  if (length(issues) == 0 && length(orders) > length(unique(orders))) {
    dup <- unique(orders[duplicated(orders) | duplicated(orders, fromLast = TRUE)])
    shared <- vapply(dup, function(o) paste(names(orders)[orders == o], collapse = " and "), "")
    return(paste0("The data have ", detected$n_sequences, " sequence labels, but some carry the same treatment order: ",
                  paste(shared, collapse = "; "), ". ",
                  "That looks like a study run in several groups, which this analysis does not model. ",
                  "Check the Sequence column on the Upload page."))
  }
  if (length(issues) == 0) return(NULL)
  paste0("The selected design (", row$label, ") does not match the data: ",
         paste(issues, collapse = " and "), ". Choose the design that fits the study, or check the ",
         "Period and Sequence columns on the Upload page.")
}

#' The CV argument for PowerTOST, as a fraction
#'
#' Average bioequivalence uses one within-subject CV. The scaled methods
#' (ABEL, RSABE, NTID) take c(CVwT, CVwR): the Test CV changes the sample
#' size, sometimes several-fold, so it must not be replaced by the Reference CV.
#' @param analysis_type "abe", "abel", "rsabe" or "ntid"
#' @param cv_pct Within-subject CV (Test CV for scaled methods), percent
#' @param cv_wr_pct Within-subject CV of the Reference, percent
planner_cv <- function(analysis_type, cv_pct, cv_wr_pct = NULL) {
  if (analysis_type %in% c("abel", "rsabe", "ntid")) {
    wr <- if (is.null(cv_wr_pct) || is.na(cv_wr_pct)) cv_pct else cv_wr_pct
    c(cv_pct, wr) / 100
  } else {
    cv_pct / 100
  }
}

#' Default expected Test/Reference ratio (%) for a planning method
#'
#' 95% for average bioequivalence; 90% for the scaled methods and 97.5% for
#' NTID, the defaults of PowerTOST (highly variable products tend to deviate
#' more from the reference; NTID products have tightened content limits).
planner_default_theta0 <- function(analysis_type) {
  switch(if (is.null(analysis_type)) "abe" else analysis_type, abel = 90, rsabe = 90, ntid = 97.5, 95)
}

#' Label of the first CV input in Plan a Study
#'
#' A parallel design needs the total CV (between- plus within-subject);
#' scaled methods need the Test product's within-subject CV.
planner_cv_label <- function(analysis_type, design) {
  if (identical(design, "parallel")) return("Total CV, between + within subjects (CV %)")
  if (!is.null(analysis_type) && analysis_type %in% c("abel", "rsabe", "ntid")) return("Within-subject CV of the Test product (CV %)")
  "Within-subject variability (CV %)"
}

#' Preserve and restore global .Random.seed around PowerTOST setseed = TRUE calls
.with_saved_seed <- function(expr) {
  had <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  if (had) old <- get(".Random.seed", envir = globalenv(), inherits = FALSE)
  on.exit({
    if (had) assign(".Random.seed", old, envir = globalenv())
    else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE))
      rm(".Random.seed", envir = globalenv())
  }, add = TRUE)
  force(expr)
}

#' Sample size for a planner method: the PowerTOST call the app makes
#'
#' ABEL, RSABE and NTID are simulations. setseed = TRUE (PowerTOST's default,
#' passed explicitly here and in planner_power()) fixes the seed, so the same
#' inputs always give the same sample size and power without resetting the R
#' session's global PRNG state.
#' @param cv_dec CV as a fraction (ABE); cv_arg planner_cv() result (scaled)
#' @return PowerTOST's result data frame (column "Sample size")
planner_sample_size <- function(atype, alpha, targetpower, theta0, theta1, theta2, cv_dec, cv_arg, design) {
  .with_saved_seed(switch(atype,
    "abe"   = PowerTOST::sampleN.TOST(alpha = alpha, targetpower = targetpower, theta0 = theta0,
                                      theta1 = theta1, theta2 = theta2, CV = cv_dec, design = design,
                                      method = "exact", print = FALSE),
    "abel"  = PowerTOST::sampleN.scABEL(alpha = alpha, targetpower = targetpower, theta0 = theta0,
                                        CV = cv_arg, design = design, print = FALSE, details = FALSE,
                                        nsims = 1e5, setseed = TRUE),
    "rsabe" = PowerTOST::sampleN.RSABE(alpha = alpha, targetpower = targetpower, theta0 = theta0,
                                       CV = cv_arg, design = design, print = FALSE, details = FALSE,
                                       nsims = 1e5, setseed = TRUE),
    "ntid"  = {
      # Renamed between PowerTOST versions (sampleN.NTIDFDA, later sampleN.NTID)
      ns <- asNamespace("PowerTOST")
      f <- get0("sampleN.NTIDFDA", envir = ns, inherits = FALSE)
      if (is.null(f)) f <- get0("sampleN.NTID", envir = ns, inherits = FALSE)
      if (is.null(f)) stop("NTID sample size function not found in PowerTOST")
      f(alpha = alpha, targetpower = targetpower, theta0 = theta0, CV = cv_arg, design = design,
        print = FALSE, details = FALSE, nsims = 1e5, setseed = TRUE)
    },
    stop("Unknown study type: ", atype)))
}

#' Power for a planner method and sample size; NA when it cannot be computed
planner_power <- function(n, atype, alpha, theta0, theta1, theta2, cv_dec, cv_wr_dec, design, nsims = 1e5) {
  if (is.null(cv_wr_dec) || is.na(cv_wr_dec)) cv_wr_dec <- cv_dec
  # Scaled methods need c(CVwT, CVwR); see planner_cv()
  cv_arg <- planner_cv(atype, cv_dec * 100, cv_wr_dec * 100)
  .with_saved_seed(tryCatch(
    switch(atype,
      "abe"   = PowerTOST::power.TOST(alpha = alpha, theta0 = theta0, theta1 = theta1, theta2 = theta2,
                                      CV = cv_dec, n = n, design = design, method = "exact"),
      "abel"  = PowerTOST::power.scABEL(alpha = alpha, theta0 = theta0, CV = cv_arg, n = n,
                                        design = design, nsims = nsims, setseed = TRUE),
      "rsabe" = PowerTOST::power.RSABE(alpha = alpha, theta0 = theta0, CV = cv_arg, n = n,
                                       design = design, nsims = nsims, setseed = TRUE),
      "ntid"  = {
        ns <- asNamespace("PowerTOST")
        f <- get0("power.NTIDFDA", envir = ns, inherits = FALSE)
        if (is.null(f)) f <- get0("power.NTID", envir = ns, inherits = FALSE)
        if (is.null(f)) stop("NTID power function not found in PowerTOST")
        f(alpha = alpha, theta0 = theta0, CV = cv_arg, n = n, design = design, nsims = nsims, setseed = TRUE)
      },
      NA_real_),
    error = function(e) NA_real_))
}

#' A detected or selected design code in words, for the screen
design_label <- function(code) {
  if (is.null(code) || length(code) != 1 || is.na(code)) return("")
  if (code %in% BE_DESIGNS$code) return(BE_DESIGNS$label[BE_DESIGNS$code == code])
  switch(code, single_arm = "Single arm", crossover_no_period = "Crossover without a Period column",
         unknown = "Not determined", code)
}
