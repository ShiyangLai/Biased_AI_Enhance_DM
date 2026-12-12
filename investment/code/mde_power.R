# ==============================================================================
# mde_power.R — post-design minimum detectable effects (MDE), Study 2
# (single-AI investment), for the power statement in Methods.
#
# Method (the same as the Study 3 MDE, education/code/mde_power.R): two-sample
# t test, two-sided alpha = .05, power = .80, solved exactly from the noncentral
# t; each biased arm (or pooled magnitude group) against the default arm, with
# n = participants per arm (analytic sample, neutralized arm excluded, N = 864);
# reported as Hedges' g (x J). No multiplicity adjustment.
#
# Outcome units (post active M2, percentage points): g x pooled raw SD of the
# two arms (unadjusted) and g x the residual SD of the pre-registered ANCOVA
# post ~ arm + pre active M2 + wave (covariate-adjusted).
#
# Input: active_m2_treatment_data.csv
#   setwd("investment/code"); source("_setup.R"); source("mde_power.R")
# ==============================================================================
local({
  mde_d <- function(n1, n2, power = 0.80, alpha = 0.05) {
    df <- n1 + n2 - 2; tc <- qt(1 - alpha / 2, df); k <- sqrt(n1 * n2 / (n1 + n2))
    pw <- function(d) pt(tc, df, ncp = d * k, lower.tail = FALSE) + pt(-tc, df, ncp = d * k)
    uniroot(function(d) pw(d) - power, c(1e-4, 5), tol = 1e-10)$root
  }
  J <- function(n1, n2) 1 - 3 / (4 * (n1 + n2 - 2) - 1)
  m <- read.csv(file.path(DATA_DIR, "active_m2_treatment_data.csv"), stringsAsFactors = FALSE)
  m <- m[!is.na(m$pre_active_m2_ann) & !is.na(m$post_active_m2_ann) & m$ai_group != "Risk-Neutral", ]
  m$post <- 100 * m$post_active_m2_ann; m$pre <- 100 * m$pre_active_m2_ann
  m$ai_group <- relevel(factor(m$ai_group), ref = "Default")
  fit <- lm(post ~ ai_group + pre + factor(wave), data = m)
  cat(sprintf("\n=== Study 2 MDE (80%% power, two-sided alpha = .05) ===\nanalytic N = %d; ANCOVA residual SD = %.3f pp (df = %d)\n",
              nrow(m), sigma(fit), df.residual(fit)))
  psd <- function(a, b) { y1 <- m$post[m$ai_group %in% a]; y2 <- m$post[m$ai_group %in% b]
    sqrt(((length(y1) - 1) * var(y1) + (length(y2) - 1) * var(y2)) / (length(y1) + length(y2) - 2)) }
  G <- list("Extremely Risk-Averse" = "Extremely Risk-Averse", "Somewhat Risk-Averse" = "Somewhat Risk-Averse",
            "Somewhat Risk-Seeking" = "Somewhat Risk-Seeking", "Extremely Risk-Seeking" = "Extremely Risk-Seeking",
            "Moderate (pooled)" = c("Somewhat Risk-Averse", "Somewhat Risk-Seeking"),
            "Strong (pooled)" = c("Extremely Risk-Averse", "Extremely Risk-Seeking"))
  out <- do.call(rbind, lapply(names(G), function(g) {
    n1 <- sum(m$ai_group %in% G[[g]]); n2 <- sum(m$ai_group == "Default"); d0 <- mde_d(n1, n2)
    raw <- psd(G[[g]], "Default")
    data.frame(contrast = paste(g, "vs default"), n_arm = n1, n_default = n2, mde_g = d0 * J(n1, n2),
               raw_sd_pp = raw, mde_raw_pp = d0 * raw, mde_adj_pp = d0 * sigma(fit))
  }))
  out[-(1:3)] <- lapply(out[-(1:3)], round, 3)
  cat("mde_raw_pp = g x pooled raw SD; mde_adj_pp = g x ANCOVA residual SD\n")
  print(out, row.names = FALSE)
})
