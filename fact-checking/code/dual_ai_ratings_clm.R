# ==============================================================================
# dual_ai_ratings_clm.R — Table S23: dual-AI treatments and perceived
# improvement (single + dual fact-checking modules, five conditions).
#
#   CLM columns (primary): ordinal::clm, participant-clustered SEs
#     M1  PI ~ condition + headline FE + pre-interaction performance + party
#     M2  M1 + political ideology + AI correctness
#   Main-text contrasts: Dual Opposition vs Single Default, Dual Balanced vs
#   Dual Opposition, Dual Balanced vs Single Default; BH over these 3 and, for
#   reference, over all 10 pairwise contrasts among the five conditions.
#   One-row-per-participant cross-check (ratings are constant within participant).
#
#   MCMC columns: ordinal MCMCglmm with a participant random intercept, same
#   fixed effects (25,000 iterations, burn-in 5,000, thin 10, seed 123). As for
#   Tables S19-S20 (mcmc_seed_diagnostic.R), the residual variance collapses
#   because the rating repeats across a participant's rows, and posterior means
#   move with the seed; the CLM columns are the deterministic primary estimates.
#   forth_figure_d2.R fits the M2 MCMC model for the figure; M1 is fitted here.
#
# Needs combined_data as built by forth_figure_d1.R (run_all.R order).
#   setwd("fact-checking/code"); source("_setup.R"); source("preprcessing.R")
#   source("forth_figure_d1.R"); source("dual_ai_ratings_clm.R")
# ==============================================================================
source("clm_helpers.R")
local({
  suppressPackageStartupMessages({ library(dplyr); library(MCMCglmm) })
  LV  <- c("Single_AI_Non_Biased", "Single_AI_Biased", "Dual_AI_Non_Biased",
           "Dual_AI_Opposition", "Dual_AI_Balanced")
  LAB <- c("Single AI Default", "Single AI Biased", "Dual AI Default",
           "Dual AI Opposition", "Dual AI Balanced")
  cd <- as.data.frame(combined_data)
  cd$ExperimentType <- factor(as.character(cd$ExperimentType), levels = LV)
  cd$PI <- factor(as.numeric(as.character(cd$PerceivedImproveCode)), ordered = TRUE)
  stopifnot(!anyNA(cd$ExperimentType))
  npart <- tapply(cd$UID, cd$ExperimentType, function(x) length(unique(x)))
  cat("\n=== Table S23: dual-AI perceived improvement ===\nparticipants per condition:\n")
  print(setNames(as.integer(npart), LAB))

  TN <- paste0("ExperimentType", LV[-1])
  # all 10 pairwise contrasts among the five conditions
  L <- NULL; nm <- NULL; np <- list()
  for (i in 1:4) for (j in (i + 1):5) {
    r <- setNames(rep(0, 4), TN); if (i > 1) r[TN[i - 1]] <- -1; r[TN[j - 1]] <- 1
    L <- rbind(L, r); nm <- c(nm, paste(LAB[j], "-", LAB[i]))
    np[[length(np) + 1]] <- c(npart[[LV[j]]], npart[[LV[i]]])
  }
  rownames(L) <- nm
  KEY <- c("Dual AI Opposition - Single AI Default", "Dual AI Balanced - Dual AI Opposition",
           "Dual AI Balanced - Single AI Default")
  key_tab <- function(b, V) {
    a <- clmh_contrasts(b, V, L, np); a$p_bh10 <- a$p_bh
    k <- a[match(KEY, a$contrast), ]; k$p_bh3 <- p.adjust(k$p, "fdr")
    k[, c("contrast", "est", "se", "lo", "hi", "p", "p_bh3", "p_bh10", "OR", "g")]
  }

  RHS <- c(M1 = "ExperimentType + factor(NID) + PrePerformance + UStanceLabel",
           M2 = "ExperimentType + factor(NID) + PrePerformance + UStanceLabel + UIdeo + AICorrectness")
  ROWS <- c(TN, "PrePerformance", "AICorrectness")
  RLAB <- c(LAB[-1], "Pre-interaction performance", "AI correctness")
  cols <- list()
  for (s in names(RHS)) {
    f <- clmh_fit(as.formula(paste("PI ~", RHS[[s]])), cd)
    cat(sprintf("\n-- CLM %s: rows = %d, participants = %d, Nagelkerke R2 = %.3f, df = %d\n",
                s, nrow(f$dd), f$participants, f$r2, f$m$df.residual))
    cat("contrasts (log-odds; p_bh3 = BH over these 3, p_bh10 = BH over all 10 pairwise):\n")
    clmh_print(key_tab(coef(f$m), f$V))
    cols[[paste("CLM", s)]] <- c(clmh_cells(f, ROWS), Observations = nrow(f$dd),
                                 `Pseudo R2` = sprintf("%.3f", f$r2),
                                 `Residual SD` = sprintf("- (df = %d)", f$m$df.residual))
  }

  # one row per participant
  pl <- cd %>% group_by(UID) %>%
    summarise(PI = first(PI), ExperimentType = first(ExperimentType), UStanceLabel = first(UStanceLabel),
              UIdeo = first(UIdeo), PrePerformance = mean(PrePerformance), AICorrectness = mean(AICorrectness),
              n_pi = n_distinct(PI), .groups = "drop") %>% as.data.frame()
  stopifnot(all(pl$n_pi == 1))
  RHS_PL <- c(M1 = "ExperimentType + PrePerformance + UStanceLabel",
              M2 = "ExperimentType + PrePerformance + UStanceLabel + UIdeo + AICorrectness")
  cat("\n-- Cross-check: one row per participant (robust HC0 x n/(n-1))\n")
  for (s in names(RHS_PL)) {
    fml <- as.formula(paste("PI ~", RHS_PL[[s]]))
    dd <- pl[complete.cases(pl[, all.vars(fml)]), ]
    m <- clm(fml, data = dd)
    cat(sprintf("%s, N = %d participants:\n", s, nrow(dd)))
    clmh_print(key_tab(coef(m), sandwich(m) * nrow(dd) / (nrow(dd) - 1)))
  }

  # MCMC columns (seed-dependent; see header)
  MC <- c(M1 = "PI ~ ExperimentType + as.factor(NID) + PrePerformance + as.factor(UStanceLabel)",
          M2 = "PI ~ ExperimentType + as.factor(NID) + PrePerformance + UIdeo + AICorrectness + as.factor(UStanceLabel)")
  for (s in names(MC)) {
    fml <- as.formula(MC[[s]])
    dd <- cd[complete.cases(cd[, c(all.vars(fml), "UID")]), ]; dd$UID <- factor(dd$UID)
    set.seed(123)
    m <- MCMCglmm(fml, random = ~UID, family = "ordinal", nitt = 25000, thin = 10,
                  burnin = 5000, data = dd, verbose = FALSE)
    mc <- clmh_mcmc_cells(m, ROWS)
    cols[[paste("MCMC", s)]] <- c(mc[seq_along(ROWS)], Observations = nrow(dd), `Pseudo R2` = "-",
                                  `Residual SD` = mc[["Residual SD"]])
    S <- as.matrix(m$Sol)
    D <- list(S[, TN[3]], S[, TN[4]] - S[, TN[3]], S[, TN[4]])
    cat(sprintf("\n-- MCMC %s (seed 123): rows = %d; constant %s\n", s, nrow(dd), clmh_mcmc_cells(m, "(Intercept)")[1]))
    clmh_print(data.frame(contrast = KEY, mean = sapply(D, mean), sd = sapply(D, sd),
                          lo = sapply(D, quantile, .025), hi = sapply(D, quantile, .975),
                          pMCMC = sapply(D, function(x) min(1, 2 * min(mean(x > 0), mean(x < 0))))))
  }

  tab <- do.call(cbind, lapply(cols, function(x) unname(x)))
  rownames(tab) <- c(RLAB, "Observations", "Pseudo R2", "Residual SD")
  cat("\n--- Table S23 layout (CLM: clustered SE; MCMC: posterior mean (posterior SD), pMCMC stars) ---\n")
  print(noquote(tab))
})
