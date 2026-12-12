# ==============================================================================
# mcmc_seed_diagnostic.R — why the ordinal MCMCglmm columns of Tables S19-S20
# are not used as primary estimates (SI §1.6).
#
# Perceived improvement and willingness to recommend are asked once per
# participant, so each rating repeats across the participant's three headline
# rows. With a participant random intercept the residual ("units") variance
# has nothing left to explain: it collapses toward zero, the participant
# variance chain barely moves, and posterior means shift with the seed.
#
# Refits the original ordinal MCMCglmm specification (random = ~UID, default
# priors, 25,000 iterations, 5,000 burn-in, thinning 10) for both outcomes and
# both specifications (M1, M2) under five seeds, and reports the strong/
# moderate bias coefficients, residual SD, participant variance and effective
# sample sizes.
#
# Paper (SI §1.6): residual SD 0.005-0.047 across runs; participant-variance
#   ESS 1.3-107 of 2,000 draws (perceived improvement, M2); strong-bias
#   coefficient for perceived improvement M2 between -0.44 and -0.57.
#
# Runtime: 20 fits, roughly 30-40 minutes on a laptop.
#   setwd("fact-checking/code"); source("_setup.R"); source("preprcessing.R")
#   source("mcmc_seed_diagnostic.R")
# ==============================================================================
suppressPackageStartupMessages({ library(MCMCglmm); library(coda) })
source("study1_frame.R")

SEEDS <- c(1, 2, 3, 123, 2024)
RHS <- list(M1 = "BiasedCat + as.factor(NID) + PrePerformance",
            M2 = "BiasedCat + as.factor(NID) + PrePerformance + UIdeo + UStanceLabel + AICorrectness")

mcmc_one <- function(resp, spec, seed) {
  vars <- c(resp, "BiasedCat", "NID", "PrePerformance", "UID",
            if (spec == "M2") c("UIdeo", "UStanceLabel", "AICorrectness"))
  dd <- s1[complete.cases(s1[, vars]), ]; dd$UID <- factor(dd$UID)
  set.seed(seed)
  m <- MCMCglmm(as.formula(paste(resp, "~", RHS[[spec]])), random = ~UID, family = "ordinal",
                nitt = 25000, thin = 10, burnin = 5000, data = dd, verbose = FALSE)
  s <- m$Sol
  do.call(rbind, lapply(c("BiasedCatModerate Bias", "BiasedCatStrong Bias"), function(k) {
    x <- s[, k]
    data.frame(outcome = resp, spec = spec, seed = seed, term = sub("BiasedCat", "", k), N = nrow(dd),
               mean = mean(x), lo = unname(quantile(x, 0.025)), hi = unname(quantile(x, 0.975)),
               pMCMC = max(2 * min(mean(x > 0), mean(x < 0)), 1 / length(x)),
               ess_coef = unname(effectiveSize(x)),
               residual_SD = sqrt(mean(m$VCV[, "units"])), participant_var = mean(m$VCV[, "UID"]),
               ess_participant_var = unname(effectiveSize(m$VCV[, "UID"])), row.names = NULL)
  }))
}

mcmc_diag <- list()
for (resp in c("PI", "WillRec")) for (spec in c("M1", "M2")) for (seed in SEEDS) {
  cat(sprintf("fitting %s %s seed %d ...\n", resp, spec, seed))
  mcmc_diag[[length(mcmc_diag) + 1]] <- mcmc_one(resp, spec, seed)
}
mcmc_diag <- do.call(rbind, mcmc_diag)

cat("\n=== Ordinal MCMCglmm across seeds (strong / moderate bias vs default) ===\n")
s1_print(mcmc_diag)

cat("\n=== Summary ===\n")
sm <- do.call(rbind, lapply(split(mcmc_diag, list(mcmc_diag$outcome, mcmc_diag$spec, mcmc_diag$term), drop = TRUE), function(x)
  data.frame(outcome = x$outcome[1], spec = x$spec[1], term = x$term[1],
             coef_min = min(x$mean), coef_max = max(x$mean),
             residual_SD_min = min(x$residual_SD), residual_SD_max = max(x$residual_SD),
             ess_participant_var_min = min(x$ess_participant_var), ess_participant_var_max = max(x$ess_participant_var))))
s1_print(sm)
cat(sprintf("\nResidual SD across all %d fits: %.3f-%.3f (of 2,000 retained draws per fit)\n",
            nrow(mcmc_diag) / 2, min(mcmc_diag$residual_SD), max(mcmc_diag$residual_SD)))
pm2 <- mcmc_diag[mcmc_diag$outcome == "PI" & mcmc_diag$spec == "M2", ]
cat(sprintf("Participant-variance ESS, perceived improvement M2: %.1f-%.0f of 2,000 draws\n",
            min(pm2$ess_participant_var), max(pm2$ess_participant_var)))
