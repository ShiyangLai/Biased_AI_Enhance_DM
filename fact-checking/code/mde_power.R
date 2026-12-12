# ==============================================================================
# mde_power.R — post-design minimum detectable effects (MDE), Study 1
# (single-AI fact-checking), for the power statement in Methods.
#
# Method (the same as the Study 3 MDE, education/code/mde_power.R): two-sample
# t test, two-sided alpha = .05, power = .80, solved exactly from the noncentral
# t; each biased arm (or pooled magnitude group) against the default arm, with
# n = participants per arm; reported as Hedges' g (x J). No multiplicity
# adjustment.
#
# Outcome units: g x pooled raw SD of the two arms (unadjusted) and g x the
# residual SD of the S14/S18 M1 models (covariate-adjusted). Accuracy is
# analysed at the headline level (3 rows per participant, clustered SEs); the
# design-based MDE uses the effective n = 3n / (1 + 2 ICC), with the residual
# within-participant ICC estimated from the S18 M1 fixed effects plus a
# participant random intercept.
#
#   setwd("fact-checking/code"); source("_setup.R"); source("preprcessing.R")
#   source("mde_power.R")
# ==============================================================================
source("study1_frame.R")
local({
  suppressPackageStartupMessages(library(lme4))
  mde_d <- function(n1, n2, power = 0.80, alpha = 0.05) {
    df <- n1 + n2 - 2; tc <- qt(1 - alpha / 2, df); k <- sqrt(n1 * n2 / (n1 + n2))
    pw <- function(d) pt(tc, df, ncp = d * k, lower.tail = FALSE) + pt(-tc, df, ncp = d * k)
    uniroot(function(d) pw(d) - power, c(1e-4, 5), tol = 1e-10)$root
  }
  J <- function(n1, n2) 1 - 3 / (4 * (n1 + n2 - 2) - 1)
  psd <- function(a, b) { a <- a[!is.na(a)]; b <- b[!is.na(b)]
    sqrt(((length(a) - 1) * var(a) + (length(b) - 1) * var(b)) / (length(a) + length(b) - 2)) }
  npart <- function(v, lv) length(unique(s1$UID[s1[[v]] == lv]))

  m14 <- lm(PostPerformance ~ StanceGroup + factor(NID) + PrePerformance, data = s1)
  m18 <- lm(PostPerformance ~ BiasedCat + factor(NID) + PrePerformance, data = s1)
  mi  <- lmer(PostPerformance ~ BiasedCat + factor(NID) + PrePerformance + (1 | UID), data = s1)
  vc  <- as.data.frame(VarCorr(mi)); icc <- vc$vcov[vc$grp == "UID"] / sum(vc$vcov)
  deff <- 1 + 2 * icc
  cat(sprintf("\n=== Study 1 MDE (80%% power, two-sided alpha = .05) ===\n"))
  cat(sprintf("residual within-participant ICC = %.3f; design effect (3 headlines) = %.3f\n", icc, deff))

  arms <- list(list("StanceGroup", "Somewhat Republican", sigma(m14)),
               list("StanceGroup", "Somewhat Democrat",   sigma(m14)),
               list("StanceGroup", "Strong Republican",   sigma(m14)),
               list("StanceGroup", "Strong Democrat",     sigma(m14)),
               list("BiasedCat",   "Moderate Bias",       sigma(m18)),
               list("BiasedCat",   "Strong Bias",         sigma(m18)))
  ref <- c(StanceGroup = "Default", BiasedCat = "No Bias")
  acc <- do.call(rbind, lapply(arms, function(a) {
    v <- a[[1]]; lv <- a[[2]]; n1 <- npart(v, lv); n2 <- npart(v, ref[[v]])
    raw <- psd(s1$PostPerformance[s1[[v]] == lv], s1$PostPerformance[s1[[v]] == ref[[v]]])
    d0 <- mde_d(n1, n2); dD <- mde_d(3 * n1 / deff, 3 * n2 / deff)
    data.frame(contrast = paste(lv, "vs default"), n_arm = n1, n_default = n2,
               mde_g = d0 * J(n1, n2), raw_sd = raw, mde_raw = d0 * raw,
               resid_sd = a[[3]], mde_adj = d0 * a[[3]],
               mde_g_design = dD * J(3 * n1, 3 * n2), mde_adj_design = dD * a[[3]])
  }))
  cat("\nAccuracy (0-1): mde_raw = g x pooled raw SD; mde_adj = g x residual SD (S14/S18 M1);\n",
      "*_design = effective n = 3n / design effect\n", sep = "")
  acc[-(1:3)] <- lapply(acc[-(1:3)], round, 3); print(acc, row.names = FALSE)

  rt <- do.call(rbind, lapply(c("PI", "WillRec"), function(y) {
    yy <- as.numeric(as.character(s1_pl[[y]]))
    do.call(rbind, lapply(c("Moderate Bias", "Strong Bias"), function(lv) {
      n1 <- sum(s1_pl$BiasedCat == lv); n2 <- sum(s1_pl$BiasedCat == "No Bias")
      raw <- psd(yy[s1_pl$BiasedCat == lv], yy[s1_pl$BiasedCat == "No Bias"]); d0 <- mde_d(n1, n2)
      data.frame(outcome = y, contrast = paste(lv, "vs default"), n_arm = n1, n_default = n2,
                 mde_g = d0 * J(n1, n2), raw_sd = raw, mde_points = d0 * raw)
    }))
  }))
  cat("\nRatings (1-5, one per participant): mde_points = g x pooled raw SD\n")
  rt[-(1:4)] <- lapply(rt[-(1:4)], round, 3); print(rt, row.names = FALSE)
})
