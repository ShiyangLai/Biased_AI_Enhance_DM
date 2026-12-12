# ==============================================================================
# neutral_arm_ratings_clm.R — Tables S26 (perceived improvement) and S27
# (interaction meaningfulness): single-AI ratings across four arms (Default,
# explicitly Neutralized, Democrat-leaning, Republican-leaning), and the direct
# contrasts of the biased arms against the Neutralized arm.
#
#   CLM columns (primary): ordinal::clm, participant-clustered SEs
#     M1  y ~ arm + headline FE + pre-interaction performance + party
#     M2  M1 + political ideology + AI correctness
#   Biased vs Neutralized: Democrat - Neutralized and Republican - Neutralized,
#   BH over those 2; supplementary groupings (moderate/strong magnitude; pooled
#   biased) and the same contrasts for willingness to recommend (the Table S20
#   outcome, which has no neutralized-arm SI table).
#   One-row-per-participant cross-check for the four-arm contrasts.
#
#   MCMC columns: ordinal MCMCglmm, participant random intercept, same fixed
#   effects, seed 123; seed-dependent for the reason given in
#   mcmc_seed_diagnostic.R (CLM columns are the deterministic primary).
#
#   setwd("fact-checking/code"); source("_setup.R"); source("preprcessing.R")
#   source("neutral_arm_ratings_clm.R")
# ==============================================================================
source("clm_helpers.R")
local({
  suppressPackageStartupMessages({ library(dplyr); library(MCMCglmm) })
  s <- as.data.frame(single_ai_processed)
  d <- s %>%
    mutate(Arm = case_when(AIStanceLabel_S == "Default" ~ "Default",
                           AIStanceLabel_S == "Neutral" ~ "Neutralized",
                           AIStanceLabel_S == "Democrat" ~ "Democrat",
                           AIStanceLabel_S == "Republican" ~ "Republican")) %>%
    filter(!is.na(Arm), !is.na(PostPerformance), !is.na(PrePerformance))
  d$Arm <- factor(d$Arm, levels = c("Default", "Neutralized", "Democrat", "Republican"))
  d$Mag <- factor(ifelse(d$Arm %in% c("Default", "Neutralized"), as.character(d$Arm),
                  ifelse(d$AIStanceLabel %in% c("Strong Republican", "Strong Democrat"),
                         "Strong Bias", "Moderate Bias")),
                  levels = c("Default", "Neutralized", "Moderate Bias", "Strong Bias"))
  d$Pooled <- factor(ifelse(d$Arm %in% c("Democrat", "Republican"), "Biased", as.character(d$Arm)),
                     levels = c("Default", "Neutralized", "Biased"))
  d$PI <- factor(as.numeric(as.character(d$PerceivedImproveCode)), ordered = TRUE)
  d$Meaning <- factor(as.numeric(factor(d$AIInterMean, levels = c("Not meaningful at all",
                 "Slightly meaningful", "Moderately meaningful", "Very meaningful",
                 "Extremely meaningful"))), ordered = TRUE)
  d$WillRec <- factor(as.numeric(factor(d$WillRecommendAI, levels = c("Very unlikely", "Unlikely",
                 "Neutral", "Likely", "Very likely"))), ordered = TRUE)
  chk <- d %>% group_by(UID) %>% summarise(a = n_distinct(PI), b = n_distinct(Meaning), c = n_distinct(WillRec))
  stopifnot(all(chk$a == 1), all(chk$b == 1), all(chk$c == 1))
  cat(sprintf("\n=== Tables S26/S27: four single-AI arms incl. Neutralized (rows = %d, participants = %d) ===\n",
              nrow(d), length(unique(d$UID))))
  print(tapply(d$UID, d$Arm, function(x) length(unique(x))))

  OUTC <- c(PI = "Perceived improvement (Table S26)",
            Meaning = "Interaction meaningfulness (Table S27)",
            WillRec = "Willingness to recommend (supplementary; Table S20 outcome with the Neutralized arm)")
  COV <- c(M1 = "factor(NID) + PrePerformance + UStanceLabel",
           M2 = "factor(NID) + PrePerformance + UStanceLabel + UIdeo + AICorrectness")
  COV_PL <- c(M1 = "PrePerformance + UStanceLabel", M2 = "PrePerformance + UStanceLabel + UIdeo + AICorrectness")
  GROUP <- list(
    Arm = list(L = rbind(`Democrat - Neutralized` = c(-1, 1, 0), `Republican - Neutralized` = c(-1, 0, 1),
                         `Neutralized - Default` = c(1, 0, 0)),
               cols = c("ArmNeutralized", "ArmDemocrat", "ArmRepublican"),
               pairs = list(c("Democrat", "Neutralized"), c("Republican", "Neutralized"), c("Neutralized", "Default")),
               fam = c("Democrat - Neutralized", "Republican - Neutralized")),
    Mag = list(L = rbind(`Moderate Bias - Neutralized` = c(-1, 1, 0), `Strong Bias - Neutralized` = c(-1, 0, 1)),
               cols = c("MagNeutralized", "MagModerate Bias", "MagStrong Bias"),
               pairs = list(c("Moderate Bias", "Neutralized"), c("Strong Bias", "Neutralized")),
               fam = c("Moderate Bias - Neutralized", "Strong Bias - Neutralized")),
    Pooled = list(L = rbind(`Biased (pooled) - Neutralized` = c(-1, 1)),
                  cols = c("PooledNeutralized", "PooledBiased"),
                  pairs = list(c("Biased", "Neutralized")), fam = "Biased (pooled) - Neutralized"))
  pl <- d %>% group_by(UID) %>%
    summarise(across(c(PI, Meaning, WillRec, Arm, Mag, Pooled, UStanceLabel, UIdeo), first),
              PrePerformance = mean(PrePerformance), AICorrectness = mean(AICorrectness), .groups = "drop") %>%
    as.data.frame()

  ROWS <- c("ArmNeutralized", "ArmDemocrat", "ArmRepublican", "PrePerformance", "AICorrectness")
  RLAB <- c("Single AI Neutralized", "Single AI Democrat", "Single AI Republican",
            "Pre-interaction performance", "AI correctness")
  for (y in names(OUTC)) {
    cat("\n", strrep("-", 78), "\n", OUTC[[y]], "\n", sep = "")
    cols <- list()
    for (sp in names(COV)) {
      for (g in names(GROUP)) {
        G <- GROUP[[g]]; L <- G$L; colnames(L) <- G$cols
        n <- tapply(d$UID, d[[g]], function(x) length(unique(x)))
        np <- lapply(G$pairs, function(p) c(n[[p[1]]], n[[p[2]]]))
        f <- clmh_fit(as.formula(paste(y, "~", g, "+", COV[[sp]])), d)
        if (g == "Arm") {
          cols[[paste("CLM", sp)]] <- c(clmh_cells(f, ROWS), Observations = nrow(f$dd),
                                        `Pseudo R2` = sprintf("%.3f", f$r2),
                                        `Residual SD` = sprintf("- (df = %d)", f$m$df.residual))
        }
        cat(sprintf("\n[%s, %s grouping] vs Neutralized (BH over %d); rows = %d, participants = %d\n",
                    sp, g, length(G$fam), nrow(f$dd), f$participants))
        clmh_print(clmh_contrasts(coef(f$m), f$V, L, np, fam = G$fam)[, c("contrast", "est", "se", "lo", "hi",
                                                                        "p", "p_bh", "OR", "g")])
        if (g == "Arm") {
          fml <- as.formula(paste(y, "~ Arm +", COV_PL[[sp]]))
          dd <- pl[complete.cases(pl[, all.vars(fml)]), ]
          m <- clm(fml, data = dd)
          cat(sprintf("  one row per participant (N = %d, robust HC0 x n/(n-1)):\n", nrow(dd)))
          clmh_print(clmh_contrasts(coef(m), sandwich(m) * nrow(dd) / (nrow(dd) - 1), L, np,
                                    fam = G$fam)[, c("contrast", "est", "se", "p", "p_bh")])
        }
      }
    }
    if (y == "WillRec") next
    MC <- c(M1 = "Arm + as.factor(NID) + PrePerformance + as.factor(UStanceLabel)",
            M2 = "Arm + as.factor(NID) + PrePerformance + as.factor(UStanceLabel) + UIdeo + AICorrectness")
    for (sp in names(MC)) {
      fml <- as.formula(paste(y, "~", MC[[sp]]))
      dd <- d[complete.cases(d[, c(all.vars(fml), "UID")]), ]; dd$UID <- factor(dd$UID)
      set.seed(123)
      m <- MCMCglmm(fml, random = ~UID, family = "ordinal", nitt = 25000, thin = 10,
                    burnin = 5000, data = dd, verbose = FALSE)
      mc <- clmh_mcmc_cells(m, ROWS)
      cols[[paste("MCMC", sp)]] <- c(mc[seq_along(ROWS)], Observations = nrow(dd), `Pseudo R2` = "-",
                                     `Residual SD` = mc[["Residual SD"]])
      cat(sprintf("MCMC %s (seed 123) constant: %s\n", sp, clmh_mcmc_cells(m, "(Intercept)")[1]))
    }
    tab <- do.call(cbind, lapply(cols, unname))
    rownames(tab) <- c(RLAB, "Observations", "Pseudo R2", "Residual SD")
    cat(sprintf("\n--- %s, table layout (CLM: clustered SE; MCMC: posterior mean (SD), pMCMC stars) ---\n", OUTC[[y]]))
    print(noquote(tab))
  }
})
