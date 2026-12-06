# ============================================================================
# NCA Assistant — Reference-scaled bioequivalence: FDA RSABE and EMA ABEL
# ============================================================================
# Shiny-free, like R/be_analysis.R, so validation/validation.R can test it.
#
# The analyst chooses the approach before the run (the choice is the
# prospective declaration); the app never switches by itself.
#   RSABE  FDA, "Statistical Approaches to Establishing Bioequivalence"
#          (May 2026), Appendix G. Designs 2x3x3 and 2x2x4. 2x2x3 is not
#          covered by the appendix and is refused.
#   ABEL   EMA CPMP/EWP/QWP/1401/98 Rev. 1, section 4.1.10. Cmax only; all
#          replicate designs, 2x2x3 included.
# Both build on fit_be_parameter(): the standard route is that fit.

RSABE_SIGMA_W0 <- 0.25                                  # FDA regulatory constant
RSABE_THETA    <- (log(1.25) / RSABE_SIGMA_W0)^2         # 0.7967
RSABE_SWITCH   <- 0.294                                 # s_WR at which scaling starts
RSABE_MIN_SUBJECTS <- 24L                               # FDA recommendation

#' Designs each approach can assess
BE_SCALED_DESIGNS <- list(rsabe = c("2x3x3", "2x2x4"), abel = c("2x2x3", "2x3x3", "2x2x4"))

#' Approaches offered for a design, as a named vector (label -> code)
be_approach_choices <- function(design) {
  ch <- c("Standard (average bioequivalence)" = "standard")
  if (design %in% BE_SCALED_DESIGNS$abel) ch <- c(ch, "EMA ABEL (Cmax, widened limits)" = "abel")
  if (design %in% BE_SCALED_DESIGNS$rsabe) ch <- c(ch, "FDA RSABE (reference-scaled)" = "rsabe")
  ch
}

#' Per-subject contrasts for the FDA RSABE assessment
#'
#' Per FDA Progesterone guidance / Appendix G SAS PROC GLM:
#' - ilat (I = mean(T) - mean(R)): subjects with non-missing values in all
#'   planned periods of the design, so period weights cancel within sequence.
#' - dlat (D = R1 - R2 in period order): all subjects with both Reference
#'   administrations present, even if a Test period is missing.
#' @return list(subjects = data.frame(subject, sequence, I, D),
#'   dlat = data.frame(subject, sequence, D), n_incomplete, n_incomplete_d,
#'   sequences_all)
rsabe_contrasts <- function(be_data, param, design, trt_col, subj_col, per_col, seq_col) {
  n_per <- BE_DESIGNS$n_periods[BE_DESIGNS$code == design]
  y <- suppressWarnings(log(as.numeric(be_data[[param]])))
  excl <- if ("EXCLUDED" %in% names(be_data)) !is.na(be_data$EXCLUDED) & nzchar(be_data$EXCLUDED) else rep(FALSE, nrow(be_data))
  y[excl | !is.finite(y)] <- NA
  subj_chr <- as.character(be_data[[subj_col]])
  per_num  <- as.numeric(as.character(be_data[[per_col]]))
  trt_chr  <- as.character(be_data[[trt_col]])
  seq_chr  <- as.character(be_data[[seq_col]])
  ord <- order(subj_chr, per_num)
  subj_chr <- subj_chr[ord]; per_num <- per_num[ord]; trt_chr <- trt_chr[ord]; seq_chr <- seq_chr[ord]; y <- y[ord]
  lv <- levels(factor(be_data[[trt_col]])); ref <- lv[1]; tst <- lv[2]
  seqs_all <- sort(unique(seq_chr[!is.na(seq_chr) & nzchar(seq_chr)]))
  idx_list <- split(seq_along(subj_chr), subj_chr)
  n_tot <- length(idx_list)
  i_subj <- character(n_tot); i_seq <- character(n_tot); i_val <- numeric(n_tot); i_d <- numeric(n_tot); ni <- 0L
  d_subj <- character(n_tot); d_seq <- character(n_tot); d_val <- numeric(n_tot); nd <- 0L
  for (ii in idx_list) {
    yi <- y[ii]; pi <- per_num[ii]; ti <- trt_chr[ii]; sq <- seq_chr[ii[1L]]; sb <- subj_chr[ii[1L]]
    if (is.na(sq) || !nzchar(sq)) next
    is_r <- ti == ref & !is.na(yi)
    if (sum(is_r) == 2L && !anyDuplicated(pi[is_r])) {
      yr <- yi[is_r]
      nd <- nd + 1L
      d_subj[nd] <- sb; d_seq[nd] <- sq; d_val[nd] <- yr[1L] - yr[2L]
    }
    if (length(ii) == n_per && !anyNA(yi) && !anyDuplicated(pi)) {
      r <- yi[ti == ref]; t <- yi[ti == tst]
      if (length(r) == 2L && length(t) == n_per - 2L) {
        ni <- ni + 1L
        i_subj[ni] <- sb; i_seq[ni] <- sq; i_val[ni] <- mean(t) - mean(r); i_d[ni] <- r[1L] - r[2L]
      }
    }
  }
  out_i <- if (ni > 0L) data.frame(subject = i_subj[seq_len(ni)], sequence = i_seq[seq_len(ni)],
                                   I = i_val[seq_len(ni)], D = i_d[seq_len(ni)], stringsAsFactors = FALSE) else NULL
  out_d <- if (nd > 0L) data.frame(subject = d_subj[seq_len(nd)], sequence = d_seq[seq_len(nd)],
                                   D = d_val[seq_len(nd)], stringsAsFactors = FALSE) else NULL
  list(subjects = out_i, dlat = out_d, n_incomplete = n_tot - ni, n_incomplete_d = n_tot - nd,
       sequences_all = seqs_all)
}

#' FDA reference-scaled average bioequivalence (RSABE), Appendix G
#'
#' Steps: I ~ Sequence gives the equally weighted sequence-mean estimate, its
#' standard error and 90% limits (t, ni - m df); x = estimate^2 - se^2; boundx
#' is the larger squared 90% limit; D ~ Sequence on all subjects with both
#' Reference periods gives s2wr = MSE/2 and the 95% upper bound boundy of
#' -theta * s2wr (chi-square, dfd = nd - m df); the criterion bound is
#' (x + y) + sqrt((boundx - x)^2 + (boundy - y)^2). RSABE is met when it is
#' at or below 0 and the point estimate lies within 80.00-125.00%. Below the
#' switch (s_WR < 0.294) no scaling applies: the caller uses the standard
#' route (here only flagged).
#' @return list(ok, reason, n, nd, n_incomplete, n_incomplete_d, seqs, pe, ci_lo,
#'   ci_hi (percent), est, se, dfi, mse_i, sWR, dfd, x, boundx, y, boundy,
#'   critbound, scaled (sWR >= switch), pe_ok, pass, limit_lo, limit_hi)
rsabe_assess <- function(be_data, param, design, trt_col, subj_col, per_col, seq_col) {
  if (!design %in% BE_SCALED_DESIGNS$rsabe)
    return(list(ok = FALSE, reason = paste0("FDA RSABE is defined for the 2x3x3 partial replicate and the ",
                                            "2x2x4 full replicate. The 2x2x3 design is not covered by the FDA method; use ",
                                            "the standard approach or EMA ABEL.")))
  if (is.null(per_col) || is.null(seq_col))
    return(list(ok = FALSE, reason = "RSABE needs the Period and Sequence columns to be mapped."))
  if (anyNA(suppressWarnings(as.numeric(as.character(be_data[[per_col]])))))
    return(list(ok = FALSE, reason = "RSABE needs the Period values to be numbers (1, 2, 3, ...), so that the administrations can be put in order."))
  cc <- rsabe_contrasts(be_data, param, design, trt_col, subj_col, per_col, seq_col)
  s <- cc$subjects; d <- cc$dlat
  n <- if (is.null(s)) 0L else nrow(s)
  nd <- if (is.null(d)) 0L else nrow(d)
  seqs_i <- if (n > 0L) length(unique(s$sequence)) else 0L
  seqs_d <- if (nd > 0L) length(unique(d$sequence)) else 0L
  if (length(cc$sequences_all) < 2L && seqs_i < 2L) {
    if (n < 3L && length(cc$sequences_all) >= 2L)
      return(list(ok = FALSE, n = n, nd = nd, n_incomplete = cc$n_incomplete, n_incomplete_d = cc$n_incomplete_d,
                  reason = "Too few subjects with data in every period for the RSABE assessment."))
    if (length(cc$sequences_all) == 1L && (n + cc$n_incomplete) >= 3L)
      return(list(ok = FALSE, n = n, nd = nd, n_incomplete = cc$n_incomplete, n_incomplete_d = cc$n_incomplete_d,
                  reason = "RSABE needs at least two sequences; all subjects are in one."))
  }
  if (n < 3L || seqs_i < 1L || n - seqs_i < 2L || nd < 3L || seqs_d < 1L || nd - seqs_d < 2L)
    return(list(ok = FALSE, n = n, nd = nd, n_incomplete = cc$n_incomplete, n_incomplete_d = cc$n_incomplete_d,
                reason = "Too few subjects with data in every period for the RSABE assessment."))
  if (seqs_i < 2L)
    return(list(ok = FALSE, n = n, nd = nd, n_incomplete = cc$n_incomplete, n_incomplete_d = cc$n_incomplete_d,
                reason = "RSABE needs at least two sequences; all subjects are in one."))
  expected_seqs <- max(BE_DESIGNS$n_sequences[BE_DESIGNS$code == design], length(cc$sequences_all))
  if (seqs_i < expected_seqs || seqs_d < expected_seqs)
    return(list(ok = FALSE, n = n, nd = nd, n_incomplete = cc$n_incomplete, n_incomplete_d = cc$n_incomplete_d,
                reason = sprintf(paste0("RSABE needs contrast observations in every planned sequence of the %s design ",
                                        "(found %d of %d sequences for T-R and %d of %d for R1-R2); ",
                                        "without every sequence, period effects do not cancel."),
                                 design, seqs_i, expected_seqs, seqs_d, expected_seqs)))
  f_i <- factor(s$sequence); m <- nlevels(f_i); dfi <- n - m
  nk <- as.numeric(tabulate(f_i, nbins = m))
  means_i <- vapply(split(s$I, f_i), mean, numeric(1))
  mse_i <- sum((s$I - means_i[as.integer(f_i)])^2) / dfi
  est <- mean(means_i)
  se <- sqrt(mse_i * sum((1 / m)^2 / nk))
  tq <- qt(0.95, dfi); lcl <- est - tq * se; ucl <- est + tq * se
  x <- est^2 - se^2; boundx <- max(abs(lcl), abs(ucl))^2
  f_d <- factor(d$sequence); md <- nlevels(f_d); dfd <- nd - md
  means_d <- vapply(split(d$D, f_d), mean, numeric(1))
  s2wr <- sum((d$D - means_d[as.integer(f_d)])^2) / dfd / 2; swr <- sqrt(s2wr)
  y <- -RSABE_THETA * s2wr; boundy <- y * dfd / qchisq(0.95, dfd)
  crit <- (x + y) + sqrt((boundx - x)^2 + (boundy - y)^2)
  pe <- 100 * exp(est)
  pe_ok <- pe_within_limits(pe)
  scaled <- swr >= RSABE_SWITCH
  list(ok = TRUE, n = n, nd = nd, n_incomplete = cc$n_incomplete, n_incomplete_d = cc$n_incomplete_d, seqs = m,
       pe = pe, ci_lo = 100 * exp(lcl), ci_hi = 100 * exp(ucl), est = est, se = se, dfi = dfi, mse_i = mse_i,
       sWR = swr, dfd = dfd, x = x, boundx = boundx, y = y, boundy = boundy, critbound = crit,
       scaled = scaled, pe_ok = pe_ok, pass = scaled && crit <= 0 && pe_ok,
       limit_lo = 100 * exp(-log(1.25) * swr / RSABE_SIGMA_W0), limit_hi = 100 * exp(log(1.25) * swr / RSABE_SIGMA_W0))
}

#' Point-estimate constraint of RSABE and ABEL: the ratio within 80.00-125.00%
#'
#' Rounded to two decimals in percent (four in the ratio, as in FDA Appendix G
#' step 3b, [0.8000, 1.2500]), the same at both edges. Rounding to four
#' significant figures kept one decimal above 100% and so accepted 125.049%.
#' Halves round up, as in SAS (round_half_up()).
pe_within_limits <- function(pe) round_half_up(pe, 2) >= 80 && round_half_up(pe, 2) <= 125

#' Assess one parameter with the chosen approach
#'
#' Wraps fit_be_parameter(). Standard: the plain fit. ABEL: Cmax is judged
#' against limits computed from CVwR of this run (EMA model, replicateBE
#' Method A); other metrics stay at the entered limits. RSABE: every
#' log-transformed metric with s_WR at or above 0.294 is judged by the FDA
#' criterion, below it by the standard fit (Route "Standard"). Extra columns,
#' present only when a scaled approach was chosen: Approach, Route, s_WR,
#' Scaled_Lower, Scaled_Upper, Crit_Bound.
#'
#' @param approach "standard", "abel" or "rsabe"
#' @param ... arguments of fit_be_parameter()
#' @return like fit_be_parameter(), with `scaled` (details) when a scaled route was used
be_assess_parameter <- function(approach = "standard", be_data, param, design, ..., trt_col, subj_col,
                                per_col = NULL, seq_col = NULL) {
  args <- list(...)
  fit <- function(a = args) do.call(fit_be_parameter, c(list(be_data, param, design = design, trt_col = trt_col,
                                    subj_col = subj_col, per_col = per_col, seq_col = seq_col), a))
  if (identical(approach, "standard")) return(fit())
  if (!design %in% BE_SCALED_DESIGNS[[approach]])
    stop(structure(class = c("be_scaled_error", "error", "condition"),
                   list(message = paste0(if (approach == "rsabe") "FDA RSABE" else "EMA ABEL",
                                         " is not available for the design ", design, "."), call = NULL)))
  is_ratio <- isTRUE(if (is.null(args$log_transform)) TRUE else args$log_transform) && param != "TMAX" && !param %in% BE_NO_VERDICT_PARAMS
  add_cols <- function(out, route, swr, lo, hi, crit) {
    out$row$Approach <- if (approach == "rsabe") "FDA RSABE" else "EMA ABEL"
    out$row$Route <- route; out$row$s_WR <- swr; out$row$Scaled_Lower <- lo; out$row$Scaled_Upper <- hi
    out$row$Crit_Bound <- crit
    out
  }
  if (approach == "abel") {
    if (param != "CMAX" || !is_ratio) return(add_cols(fit(), "Standard", NA_real_, NA_real_, NA_real_, NA_real_))
    v <- within_subject_variability(be_data, param, levels(factor(be_data[[trt_col]]))[1], trt_col, subj_col, per_col, seq_col)
    if (is.null(v)) {
      out <- fit(); out$reason <- "no scaled verdict: the reference was not repeated in enough subjects to estimate CVwR."
      out$row$Bioequivalent <- out$reason
      return(add_cols(out, "Standard", NA_real_, NA_real_, NA_real_, NA_real_))
    }
    lim <- abel_limits(v$cv)
    # The EMA point-estimate condition is part of the method; the checkbox of the fixed-limits mode does not apply
    a <- args; a$be_lower <- lim[1]; a$be_upper <- lim[2]; a$widened_scope <- "cmax"; a$pe_constraint <- TRUE
    out <- fit(a)
    out$scaled <- list(approach = "abel", CVwR = v$cv, sWR = v$sw, df = v$df, n_subjects = v$n_subjects,
                       lower = lim[1], upper = lim[2])
    return(add_cols(out, if (v$cv > 30 && is.null(out$reason)) "Scaled" else "Standard", v$sw, lim[1], lim[2], NA_real_))
  }
  # RSABE
  if (!is_ratio) return(add_cols(fit(), "Standard", NA_real_, NA_real_, NA_real_, NA_real_))
  r <- rsabe_assess(be_data, param, design, trt_col, subj_col, per_col, seq_col)
  std <- fit()
  # A metric the standard fit refused (zero values, an interval past the last concentration) stays refused
  if (!is.null(std$reason)) return(add_cols(std, "Standard", NA_real_, NA_real_, NA_real_, NA_real_))
  if (!isTRUE(r$ok)) {
    out <- std; out$reason <- paste0("no scaled verdict: ", r$reason); out$row$Bioequivalent <- out$reason
    return(add_cols(out, "Standard", NA_real_, NA_real_, NA_real_, NA_real_))
  }
  if (!r$scaled) {   # below the switch: the app's ABE model (fixed or mixed, as chosen)
    out <- std; out$scaled <- r
    return(add_cols(out, "Standard", r$sWR, NA_real_, NA_real_, r$critbound))
  }
  out <- std
  # The assessment is a 90% procedure. At another level the standard interval stays as it is, labelled
  # with its own level, and there is no scaled result
  ci_level <- if (is.null(args$ci_level)) 90 else args$ci_level
  if (!isTRUE(all.equal(as.numeric(ci_level), 90))) {
    out$row$Bioequivalent <- if (isFALSE(args$verdict)) "no verdict" else
      paste0("no verdict: the RSABE assessment uses the 90% confidence interval (this is ", ci_level, "%)")
    out$scaled <- r
    return(add_cols(out, "Standard", r$sWR, NA_real_, NA_real_, NA_real_))
  }
  # Scaled route: the estimate, 90% CI and verdict come from the FDA contrasts
  if (isFALSE(args$verdict)) {          # a supportive metric: ratio and interval, no conclusion
    out$row$Bioequivalent <- "no verdict"
  } else {
    out$row$Bioequivalent <- if (r$pass) "YES" else "NO"
  }
  out$row$Point_Est <- round_half_up(r$pe, 2); out$row$CI_Lower <- round_half_up(r$ci_lo, 2); out$row$CI_Upper <- round_half_up(r$ci_hi, 2)
  out$row$BE_Lower <- r$limit_lo; out$row$BE_Upper <- r$limit_hi
  out$row$PE_Constraint <- if (isFALSE(args$verdict)) "not applicable" else if (r$pe_ok) "YES" else "NO"
  out$row$N_Test <- r$n; out$row$N_Ref <- r$n; out$row$DF <- r$dfi; out$row$MSE <- round(r$mse_i, 6)
  out$row$Model <- "RSABE (intra-subject contrasts, FDA Appendix G)"
  out$estimate$pe <- r$pe; out$estimate$ci_lo <- r$ci_lo; out$estimate$ci_hi <- r$ci_hi
  out$estimate$dfe <- r$dfi; out$estimate$mse <- r$mse_i
  out$scaled <- r
  add_cols(out, "Scaled", r$sWR, r$limit_lo, r$limit_hi, r$critbound)
}

#' One plain-language line per parameter for a scaled run
#'
#' Reads a row of the CI table (with the scaled columns) and says which route
#' was taken and why, for example "s_WR 0.41 at or above 0.294, scaled route;
#' criterion bound -0.12 at or below 0; point estimate 97.8% inside 80 to 125%".
#' @param row one-row data frame from be_assess_parameter()
#' @param name display name of the parameter
#' @param ci_level confidence level of the analysis, in percent
#' @return character(1), or NULL when the row has no verdict or no scaled columns
be_scaled_explain <- function(row, name, ci_level = 90) {
  if (!"Route" %in% names(row) || !row$Bioequivalent %in% c("YES", "NO")) return(NULL)
  pe <- row$Point_Est; inside <- function(v) if (isTRUE(v)) "inside" else "outside"
  pe_ok <- pe_within_limits(pe)
  pe_str <- sub("(\\.[0-9])0$", "\\1", sprintf("%.2f", round_half_up(pe, 2)))
  near <- is.finite(row$s_WR) && abs(row$s_WR - RSABE_SWITCH) <= 0.02
  tail <- if (near) " s_WR is close to the switch, so a small change in the data can change the route." else ""
  met <- if (row$Bioequivalent == "YES") "Bioequivalence concluded." else "Bioequivalence not concluded."
  if (row$Approach == "FDA RSABE") {
    swr_str <- if (is.finite(row$s_WR) && abs(row$s_WR - RSABE_SWITCH) < 0.0005 && row$s_WR != RSABE_SWITCH)
      sprintf("%.4f", row$s_WR) else sprintf("%.3f", row$s_WR)
    if (row$Route == "Scaled")
      return(sprintf("%s: s_WR %s at or above %.3f, scaled route; criterion bound %.4f %s 0; point estimate %s%% %s 80 to 125%%. %s%s",
                     name, swr_str, RSABE_SWITCH, row$Crit_Bound, if (row$Crit_Bound <= 0) "at or below" else "above",
                     pe_str, inside(pe_ok), met, tail))
    return(sprintf("%s: s_WR %s below %.3f, so no scaling: the standard test against 80 to 125%% with the model chosen under Statistical model, not the FDA replicate model (%s%% CI %.2f to %.2f%%). %s%s",
                   name, swr_str, RSABE_SWITCH, ci_level, row$CI_Lower, row$CI_Upper, met, tail))
  }
  if (!is.finite(row$s_WR))
    return(sprintf("%s: standard limits, 80 to 125%% (the EMA widens Cmax only). %s", name, met))
  cv <- 100 * sqrt(exp(row$s_WR^2) - 1)
  cv_str <- if (abs(cv - 30) < 0.05 && cv != 30) sprintf("%.2f", cv) else sprintf("%.1f", cv)
  if (row$Route == "Scaled")
    return(sprintf("%s: CVwR %s%%, above 30%%; limits %.2f to %.2f%%; %s%% CI %.2f to %.2f%% %s the limits; point estimate %s%% %s 80 to 125%%. %s%s",
                   name, cv_str, row$Scaled_Lower, row$Scaled_Upper, ci_level, row$CI_Lower, row$CI_Upper,
                   inside(round_half_up(row$CI_Lower, 2) >= round_half_up(row$Scaled_Lower, 2) &&
                            round_half_up(row$CI_Upper, 2) <= round_half_up(row$Scaled_Upper, 2)),
                   pe_str, inside(pe_ok), met, tail))
  sprintf("%s: CVwR %s%%, at or below 30%%, so the standard limits of 80 to 125%% apply. %s%s", name, cv_str, met, tail)
}

#' Notes on a scaled run: subject numbers and the switch
#'
#' The FDA recommends at least 24 evaluable subjects for RSABE; the assessment
#' is still computed. Subjects who lack a period are left out of the
#' contrasts, and their number is reported. For EMA ABEL, Q&A guidance
#' recommends at least 12 subjects with repeated Reference data.
#' @param ci_df CI table of the run
#' @param details named list of the `scaled` elements of be_assess_parameter()
#' @return character vector
be_scaled_notes <- function(ci_df, details) {
  out <- character(0)
  if (is.null(ci_df) || !"Approach" %in% names(ci_df)) return(out)
  if (any(ci_df$Approach == "EMA ABEL", na.rm = TRUE)) {
    n_ref <- suppressWarnings(min(unlist(lapply(details, function(d)
      if (identical(d$approach, "abel") && !is.null(d$n_subjects)) d$n_subjects else NA)), na.rm = TRUE))
    if (is.finite(n_ref) && n_ref < 12L)
      out <- c(out, sprintf(paste0("EMA Q&A on bioequivalence recommends at least 12 subjects with two or more ",
                                   "Reference administrations to widen the Cmax limits (found %d). ",
                                   "Discuss the reliability of the CVwR estimate."), as.integer(n_ref)))
  }
  if (any(ci_df$Approach == "FDA RSABE", na.rm = TRUE)) {
    n <- suppressWarnings(min(unlist(lapply(details, function(d) if (isTRUE(d$ok)) d$n else NA)), na.rm = TRUE))
    if (is.finite(n) && n < RSABE_MIN_SUBJECTS)
      out <- c(out, sprintf(paste0("The FDA recommends at least %d evaluable subjects for RSABE (found %d in the contrast). ",
                                   "The assessment is computed anyway; discuss the sample size."), RSABE_MIN_SUBJECTS, n))
    lost <- unique(unlist(lapply(details, function(d) if (isTRUE(d$ok)) c(d$n_incomplete, d$n_incomplete_d) else NULL)))
    if (any(lost > 0))
      out <- c(out, sprintf(paste0("Subjects who lack a value in one or more periods are left out of the RSABE contrasts ",
                                   "(up to %d subject(s)); the numbers of subjects used are in the downloads."), max(lost)))
    below <- ci_df$Approach == "FDA RSABE" & ci_df$Route == "Standard" & is.finite(ci_df$s_WR) &
      ci_df$Bioequivalent %in% c("YES", "NO")
    if (any(below)) {
      nm <- as.character(ci_df$Parameter[below])
      if (exists("friendly_name")) nm <- vapply(nm, friendly_name, character(1), USE.NAMES = FALSE)
      out <- c(out, paste0("Below the switch (s_WR under 0.294), FDA RSABE falls back to the ordinary test, and the app ",
                           "runs it with the model chosen under Statistical model (EMA Method A or the mixed model). ",
                           "For replicate designs the FDA prescribes another model (Appendix C), with separate Test and ",
                           "Reference variances, a subject-by-formulation interaction and Satterthwaite degrees of freedom. ",
                           "The two can give different intervals, most of all with unbalanced sequences or unequal Test and ",
                           "Reference variability. For an FDA submission, check these rows with the FDA model: ",
                           paste(nm, collapse = ", "), "."))
    }
  }
  out
}

#' Constants and rules of the chosen approach, for the record
be_scaled_settings <- function(approach) {
  switch(approach,
    rsabe = list(analysis_approach = "FDA RSABE", source = "FDA, Statistical Approaches to Establishing Bioequivalence (May 2026), Appendix G",
                 sigma_w0 = RSABE_SIGMA_W0, theta = RSABE_THETA, switch_s_WR = RSABE_SWITCH,
                 point_estimate_limits_percent = c(80, 125), confidence_level_percent = 90, criterion_upper_bound_percent = 95,
                 minimum_subjects_recommended = RSABE_MIN_SUBJECTS),
    abel = list(analysis_approach = "EMA ABEL", source = "EMA CPMP/EWP/QWP/1401/98 Rev. 1, section 4.1.10",
                k = 0.76, cv_switch_percent = 30, cv_cap_percent = 50, widened_metrics = "Cmax",
                point_estimate_limits_percent = c(80, 125)),
    NULL)
}

#' Worksheet with the steps of the scaled assessment, one row per parameter
#' @param be_results BE result list of the app (ci_table, scaled_details)
#' @return data.frame or NULL
be_scaled_sheet <- function(be_results) {
  ci <- be_results$ci_table; det <- be_results$scaled_details
  if (is.null(ci) || !"Approach" %in% names(ci) || length(det) == 0) return(NULL)
  g <- function(d, k) if (!is.null(d[[k]]) && length(d[[k]]) == 1) d[[k]] else NA
  do.call(rbind, lapply(seq_len(nrow(ci)), function(i) {
    d <- det[[as.character(ci$Parameter[i])]]
    data.frame(Parameter = ci$Parameter[i], Approach = ci$Approach[i], Route = ci$Route[i], s_WR = ci$s_WR[i],
               DF_reference = g(d, "dfd"), x = g(d, "x"), boundx = g(d, "boundx"), y = g(d, "y"), boundy = g(d, "boundy"),
               Crit_Bound = ci$Crit_Bound[i], Point_Est = ci$Point_Est[i],
               Limit_Lower = if (ci$Route[i] == "Scaled") ci$Scaled_Lower[i] else NA_real_,
               Limit_Upper = if (ci$Route[i] == "Scaled") ci$Scaled_Upper[i] else NA_real_,
               Subjects_used = g(d, "n"), Subjects_reference = g(d, "nd"), Subjects_left_out = g(d, "n_incomplete"),
               Verdict = ci$Bioequivalent[i], stringsAsFactors = FALSE)
  }))
}
