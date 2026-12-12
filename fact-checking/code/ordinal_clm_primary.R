# ==============================================================================
# ordinal_clm_primary.R — primary ordinal estimates for perceived improvement
# (Table S19) and willingness to recommend (Table S20): cumulative-link models
# (logit) with HC0 standard errors clustered by participant.
#
#   M1: outcome ~ BiasedCat + headline FE + PrePerformance
#   M2: M1 + UIdeo + UStanceLabel + AICorrectness            (main text)
#
# Contrasts: strong/moderate bias vs default and strong vs moderate, in
# log-odds, BH-FDR over the three pairwise contrasts (main text) and over the
# two contrasts vs default; OR = exp(estimate); Hedges' g = estimate / (pi/sqrt(3))
# x J, the latent SD of the logistic CLM, with J from participants per arm.
#
# Cross-check: because both ratings are asked once per participant (constant
# across that participant's three headline rows), the same CLM is refit on one
# row per participant (headline-level covariates averaged; HC0 robust SE).
#
# Paper (strong vs default, M2): perceived improvement -0.466 [-0.831, -0.101],
#   adj. p = 0.037, g = -0.257; willingness -0.521 [-0.874, -0.167], adj. p =
#   0.012, g = -0.287. One row per participant (N = 811): -0.449, adj. p =
#   0.050; -0.493, adj. p = 0.021.
#
#   setwd("fact-checking/code"); source("_setup.R"); source("preprcessing.R")
#   source("ordinal_clm_primary.R")
# ==============================================================================
suppressPackageStartupMessages({ library(ordinal); library(sandwich); library(lmtest) })
source("study1_frame.R")

RHS <- list(M1 = "BiasedCat + factor(NID) + PrePerformance",
            M2 = "BiasedCat + factor(NID) + PrePerformance + UIdeo + UStanceLabel + AICorrectness")
RHS_PL <- list(M1 = "BiasedCat + PrePerformance",
               M2 = "BiasedCat + PrePerformance + UIdeo + UStanceLabel + AICorrectness")
OUTCOMES <- c(PI = "Perceived improvement (Table S19)", WillRec = "Willingness to recommend (Table S20)")

clm_primary <- list()
for (y in names(OUTCOMES)) {
  cat("\n", strrep("=", 78), "\n", OUTCOMES[[y]], " - CLM + participant-clustered HC0 SE\n", strrep("=", 78), "\n", sep = "")
  for (spec in c("M1", "M2")) {
    fml <- as.formula(paste(y, "~", RHS[[spec]]))
    dd <- s1[complete.cases(s1[, all.vars(fml)]), ]
    m <- clm(fml, data = dd)
    V <- vcovCL(m, cluster = dd$UID)
    ct <- coeftest(m, vcov = V)
    keep <- intersect(c("BiasedCatModerate Bias", "BiasedCatStrong Bias", "PrePerformance", "AICorrectness"), rownames(ct))
    cat(sprintf("\n-- %s (rows = %d, participants = %d)\n", spec, nrow(dd), n_distinct(dd$UID)))
    print(round(ct[keep, , drop = FALSE], 3))
    cat("Pseudo R2:", round(unlist(performance::r2(m))[1], 3), "\n")
    pw <- s1_pairwise(coef(m), V, latent_sd = pi / sqrt(3))
    cat("Pairwise contrasts (log-odds):\n"); s1_print(pw)
    clm_primary[[paste(y, spec, "rows")]] <- cbind(outcome = y, spec = spec, unit = "participant x headline", pw)
  }
  cat("\n-- Cross-check: one row per participant (HC0 robust SE)\n")
  for (spec in c("M1", "M2")) {
    fml <- as.formula(paste(y, "~", RHS_PL[[spec]]))
    dd <- s1_pl[complete.cases(s1_pl[, all.vars(fml)]), ]
    m <- clm(fml, data = dd)
    V <- sandwich(m) * nrow(dd) / (nrow(dd) - 1)
    pw <- s1_pairwise(coef(m), V, latent_sd = pi / sqrt(3))
    cat(sprintf("%s, N = %d participants:\n", spec, nrow(dd))); s1_print(pw)
    clm_primary[[paste(y, spec, "participant")]] <- cbind(outcome = y, spec = spec, unit = "participant", pw)
  }
}
clm_primary <- do.call(rbind, clm_primary); rownames(clm_primary) <- NULL
