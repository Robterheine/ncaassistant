# Independent implementation of the FDA RSABE assessment (Appendix G, May 2026)
# for validation section RSA. Deliberately unlike R/be_scaled.R: no lm(), no
# tapply(), no split(); explicit cell-means matrices and normal equations.
# Separates ilat (I: complete subjects) and dlat (D = R1 - R2: all subjects with
# both Reference periods) as in FDA Progesterone SAS PROC GLM code.
# Input: a data.frame with subject, period, sequence, treatment ("R"/"T"), y
# (natural log of the metric). Returns a named numeric vector, or NULL if
# non-estimable across sequences.
rsabe_independent <- function(d, expected_seqs = length(unique(d$sequence[!is.na(d$sequence) & nzchar(d$sequence)]))) {
  ids <- unique(d$subject)
  rowsI <- list(); rowsD <- list()
  nper <- max(table(d$subject[!duplicated(paste(d$subject, d$period))]))
  all_seqs <- sort(unique(d$sequence[!is.na(d$sequence) & nzchar(d$sequence)]))
  for (id in ids) {
    z <- d[d$subject == id, , drop = FALSE]
    z <- z[order(z$period), , drop = FALSE]
    sq <- z$sequence[1]
    if (is.na(sq) || !nzchar(sq)) next
    seq_idx <- match(sq, all_seqs)
    r_ok <- which(z$treatment == "R" & is.finite(z$y))
    if (length(r_ok) == 2L && !anyDuplicated(z$period[r_ok])) {
      rowsD[[length(rowsD) + 1L]] <- c(seq = seq_idx, D = z$y[r_ok[1L]] - z$y[r_ok[2L]])
    }
    if (nrow(z) == nper && all(is.finite(z$y)) && !anyDuplicated(z$period)) {
      Ri <- which(z$treatment == "R"); Ti <- which(z$treatment == "T")
      if (length(Ri) == 2L && length(Ti) == nper - 2L) {
        rowsI[[length(rowsI) + 1L]] <- c(seq = seq_idx,
                                         I = sum(z$y[Ti]) / length(Ti) - sum(z$y[Ri]) / length(Ri))
      }
    }
  }
  if (length(rowsI) < 3L || length(rowsD) < 3L) return(NULL)
  MI <- do.call(rbind, rowsI); MD <- do.call(rbind, rowsD)
  usedI <- sort(unique(MI[, "seq"])); usedD <- sort(unique(MD[, "seq"]))
  m <- length(usedI); md <- length(usedD)
  ni <- nrow(MI); nd <- nrow(MD)
  if (m < expected_seqs || md < expected_seqs || ni - m < 2L || nd - md < 2L) return(NULL)
  XI <- matrix(0, ni, m); XI[cbind(seq_len(ni), match(MI[, "seq"], usedI))] <- 1
  XtXiI <- solve(t(XI) %*% XI)
  bI <- XtXiI %*% t(XI) %*% MI[, "I"]
  sseI <- sum((MI[, "I"] - XI %*% bI)^2)

  XD <- matrix(0, nd, md); XD[cbind(seq_len(nd), match(MD[, "seq"], usedD))] <- 1
  XtXiD <- solve(t(XD) %*% XD)
  bD <- XtXiD %*% t(XD) %*% MD[, "D"]
  sseD <- sum((MD[, "D"] - XD %*% bD)^2)

  w <- rep(1 / m, m)
  dfi <- ni - m; dfd <- nd - md
  est <- sum(w * bI)
  se <- sqrt(sseI / dfi * drop(t(w) %*% XtXiI %*% w))
  half <- qt(0.95, dfi) * se
  x <- est^2 - se^2; bx <- max((est - half)^2, (est + half)^2)
  s2wr <- sseD / dfd / 2
  y <- -(log(1.25) / 0.25)^2 * s2wr; by <- y * dfd / qchisq(0.95, dfd)
  c(n = ni, nd = nd, pe = 100 * exp(est), lcl = 100 * exp(est - half), ucl = 100 * exp(est + half),
    swr = sqrt(s2wr), dfd = dfd, x = x, boundx = bx, y = y, boundy = by,
    critbound = x + y + sqrt((bx - x)^2 + (by - y)^2))
}
