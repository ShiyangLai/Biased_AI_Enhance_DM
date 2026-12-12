# ==============================================================================
# raw_sd_hedges_g.R — raw-SD companions to the reported Hedges' g (Methods).
#
# Reported g for Study 1 accuracy divides the model contrast by the model's
# residual SD (covariate-adjusted). This script recomputes each main-text
# contrast against the pooled RAW outcome SD of the two arms compared:
#   g_raw = delta / pooled raw SD x J,  J = 1 - 3 / (4 (n1 + n2 - 2) - 1),
# with n = participants per arm. Contrasts are re-estimated here (clustered
# OLS, Tables S14 / S17 / S18 M1 specification) rather than typed in.
#
# For the ordinal ratings the reported g is the CLM log-odds contrast over the
# logistic latent SD pi/sqrt(3) (ordinal_clm_primary.R); a raw-scale companion
# uses a participant-level OLS contrast on the 1-5 rating (M2 covariates, HC3).
#
# Paper (Methods): Study 1 accuracy, strong vs default, raw-SD g = 0.13
#   (reported residual-SD g = 0.184).
#
#   setwd("fact-checking/code"); source("_setup.R"); source("preprcessing.R")
#   source("raw_sd_hedges_g.R")
# ==============================================================================
suppressPackageStartupMessages({ library(sandwich); library(lmtest) })
source("study1_frame.R")

J <- function(n1, n2) 1 - 3 / (4 * (n1 + n2 - 2) - 1)
pooled_raw_sd <- function(a, b) { a <- a[!is.na(a)]; b <- b[!is.na(b)]
  sqrt(((length(a) - 1) * var(a) + (length(b) - 1) * var(b)) / (length(a) + length(b) - 2)) }
n_part <- function(var, lv) length(unique(s1$UID[s1[[var]] == lv]))

g_rows <- list()
add_g <- function(effect, var, arm, ref, y, delta, resid_sd) {
  n1 <- n_part(var, arm); n2 <- n_part(var, ref)
  sdr <- pooled_raw_sd(y[s1[[var]] == arm], y[s1[[var]] == ref])
  g_rows[[length(g_rows) + 1]] <<- data.frame(effect, delta, residual_SD = resid_sd, g_residual = delta / resid_sd * J(n1, n2),
                                              raw_pooled_SD = sdr, g_raw = delta / sdr * J(n1, n2), n1, n2)
}

m14 <- lm(PostPerformance ~ StanceGroup + factor(NID) + PrePerformance, data = s1)
for (a in c("Somewhat Republican", "Strong Republican", "Strong Democrat"))
  add_g(paste(a, "vs default, accuracy (S14 M1)"), "StanceGroup", a, "Default", s1$PostPerformance,
        coef(m14)[paste0("StanceGroup", a)], sigma(m14))
m18 <- lm(PostPerformance ~ BiasedCat + factor(NID) + PrePerformance, data = s1)
add_g("Strong vs default, accuracy (S18 M1)", "BiasedCat", "Strong Bias", "No Bias", s1$PostPerformance,
      coef(m18)["BiasedCatStrong Bias"], sigma(m18))
m17 <- lm(ConvLength ~ BiasedCat + factor(NID) + PrePerformance + UIdeo + UStanceLabel + AICorrectness, data = s1)
add_g("Strong vs default, words (S17 M2)", "BiasedCat", "Strong Bias", "No Bias", s1$ConvLength,
      coef(m17)["BiasedCatStrong Bias"], sigma(m17))
g_raw_s1 <- do.call(rbind, g_rows)
cat("=== Study 1: residual-SD vs raw-SD Hedges' g ===\n"); s1_print(g_raw_s1)

cat("\n=== Ratings: raw-scale companion (participant-level OLS, M2 covariates, HC3) ===\n")
for (y in c("PI", "WillRec")) {
  s1_pl$y_num <- as.numeric(as.character(s1_pl[[y]]))
  dd <- s1_pl[complete.cases(s1_pl[, c("y_num", "BiasedCat", "PrePerformance", "UIdeo", "UStanceLabel", "AICorrectness")]), ]
  m <- lm(y_num ~ BiasedCat + PrePerformance + UIdeo + UStanceLabel + AICorrectness, data = dd)
  ct <- coeftest(m, vcov = vcovHC(m, "HC3"))["BiasedCatStrong Bias", ]
  sdr <- pooled_raw_sd(s1_pl$y_num[s1_pl$BiasedCat == "Strong Bias"], s1_pl$y_num[s1_pl$BiasedCat == "No Bias"])
  n1 <- sum(s1_pl$BiasedCat == "Strong Bias"); n2 <- sum(s1_pl$BiasedCat == "No Bias")
  cat(sprintf("%-8s strong vs default: delta = %.3f (SE %.3f), p = %.4f; raw pooled SD = %.3f; g_raw = %.3f\n",
              y, ct[1], ct[2], ct[4], sdr, ct[1] / sdr * J(n1, n2)))
}
