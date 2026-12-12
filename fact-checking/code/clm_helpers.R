# ==============================================================================
# clm_helpers.R — shared helpers for the cumulative-link (CLM) tables
# (dual_ai_ratings_clm.R, neutral_arm_ratings_clm.R).
#
# Conventions follow ordinal_clm_primary.R: ordinal::clm (logit link),
# participant-clustered sandwich SEs (vcovCL, HC0), Wald z contrasts from
# coef + vcov, BH (FDR) adjustment within the stated family, OR = exp(est),
# Hedges' g = est / (pi / sqrt(3)) x J with n = participants per arm. Console
# significance codes: *** p < .001, ** p < .01, * p < .05, . p < .1 (the SI
# prints the last as a dagger); "-" marks a term not in the model. Ratings
# are asked once per participant and repeated across the 3 headline rows, so
# each table also has a one-row-per-participant cross-check with robust
# HC0 x n/(n-1) SEs.
# ==============================================================================
suppressPackageStartupMessages({ library(ordinal); library(sandwich); library(lmtest) })

clmh_J <- function(n1, n2) 1 - 3 / (4 * (n1 + n2 - 2) - 1)

# Fit a CLM on complete cases; clustered vcov; Nagelkerke pseudo R2 vs a null
# model fitted on the same rows.
clmh_fit <- function(fml, dd, cluster = "UID") {
  dd <- dd[complete.cases(dd[, unique(c(all.vars(fml), cluster))]), ]
  m  <- clm(fml, data = dd)
  m0 <- clm(update(fml, . ~ 1), data = dd)
  n <- nrow(dd); ll1 <- as.numeric(logLik(m)); ll0 <- as.numeric(logLik(m0))
  r2 <- (1 - exp(2 * (ll0 - ll1) / n)) / (1 - exp(2 * ll0 / n))
  list(m = m, dd = dd, V = vcovCL(m, cluster = dd[[cluster]]), r2 = r2,
       participants = length(unique(dd[[cluster]])))
}

# Contrasts L %*% b. L: named rows, columns = coefficient names (missing
# coefficients = reference level, treated as 0). n_pairs: list of c(n1, n2)
# per row for J. fam: rows entering the BH family.
clmh_contrasts <- function(b, V, L, n_pairs, fam = rownames(L)) {
  cn <- colnames(L)
  bb <- setNames(ifelse(cn %in% names(b), b[cn], 0), cn)
  VV <- matrix(0, length(cn), length(cn), dimnames = list(cn, cn))
  ok <- cn[cn %in% names(b)]; VV[ok, ok] <- V[ok, ok]
  est <- drop(L %*% bb); se <- sqrt(diag(L %*% VV %*% t(L)))
  p <- 2 * pnorm(-abs(est / se))
  out <- data.frame(contrast = rownames(L), est = est, se = se,
                    lo = est - 1.96 * se, hi = est + 1.96 * se, p = p, row.names = NULL)
  out$p_bh <- NA_real_; i <- out$contrast %in% fam; out$p_bh[i] <- p.adjust(p[i], "fdr")
  out$OR <- exp(out$est)
  out$g  <- out$est / (pi / sqrt(3)) * sapply(n_pairs, function(x) clmh_J(x[1], x[2]))
  out
}

clmh_print <- function(x) {
  x[] <- lapply(x, function(v) if (is.numeric(v)) round(v, 3) else v)
  print(x, row.names = FALSE)
}

clmh_star <- function(p) ifelse(is.na(p), "", ifelse(p < .001, "***", ifelse(p < .01, "**",
                         ifelse(p < .05, "*", ifelse(p < .1, ".", "")))))

# Coefficient cells "est*** (se)" with clustered SEs, for the rows in `keep`.
clmh_cells <- function(f, keep) {
  ct <- coeftest(f$m, vcov = f$V)
  sapply(keep, function(k) if (k %in% rownames(ct))
    sprintf("%.3f%s (%.3f)", ct[k, 1], clmh_star(ct[k, 4]), ct[k, 2]) else "-")
}

# Ordinal MCMCglmm cells (posterior mean, posterior SD, pMCMC stars) and the
# residual ("units") SD, for the MCMC columns printed beside the CLM columns.
clmh_mcmc_cells <- function(m, keep) {
  S <- as.matrix(m$Sol)
  cells <- sapply(keep, function(k) if (k %in% colnames(S)) {
    x <- S[, k]; p <- min(1, 2 * min(mean(x > 0), mean(x < 0)))
    sprintf("%.3f%s (%.3f)", mean(x), clmh_star(p), sd(x)) } else "-")
  c(cells, `Residual SD` = sprintf("%.3f", mean(sqrt(m$VCV[, "units"]))))
}
