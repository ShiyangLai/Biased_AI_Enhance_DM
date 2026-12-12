# ==============================================================================
# wave_robustness.R — Study 1 recruitment waves (SI §1.6).
#
# The single-AI module was fielded in two waves: Wave 1, 15-26 Feb 2025 (410
# analytic participants) and Wave 2, 27-29 May 2025 (404). Arm shares differed
# slightly between waves, so every main model is refit with a wave fixed
# effect, and arm x wave interactions are tested (participant-clustered Wald).
#
#   1. Additive wave FE: coefficients with and without the wave indicator for
#      accuracy (Tables S14, S18), conversation length (S17) and the CLM
#      ratings (S19-S20), M1 and M2; main-text contrasts with BH-FDR.
#   2. Arm x wave interactions: joint clustered Wald tests, M1 and M2.
#   3. Wave-specific M2 models (strong / moderate bias vs default) and raw
#      participant-level rating means by arm and wave.
#
# Paper: accuracy 0.045, adj. p = 0.003 with wave FE; Table S14 shifts <= 0.001;
#   strong-bias CLM M2 rating shifts <= 0.003. Interactions: conversation
#   length chi2(2) = 1.52, p = 0.467 (M1); five-arm accuracy chi2(4) = 6.65,
#   p = 0.156 (M1); perceived improvement chi2(2) = 7.45, p = 0.024 (M2);
#   willingness chi2(2) = 9.57, p = 0.008 (M2). Wave-specific M2, strong vs
#   default (Feb / May): words +7.2 (p = 0.004) / +6.8 (p = 0.010); accuracy
#   +0.048 (p = 0.020) / +0.030 (p = 0.094); perceived improvement -0.87
#   (p = 0.002) / -0.17 (p = 0.50); willingness -1.02 (p < 0.001) / -0.07
#   (p = 0.79). Default-arm means, Feb vs May: perceived 3.76 vs 3.50,
#   willingness 3.82 vs 3.45.
#
#   setwd("fact-checking/code"); source("_setup.R"); source("preprcessing.R")
#   source("wave_robustness.R")
# ==============================================================================
suppressPackageStartupMessages({ library(ordinal); library(sandwich); library(lmtest) })
source("study1_frame.R")

cat("Analytic participants by wave:\n"); print(table(s1_pl$Wave))
cat("Participants by arm and wave:\n"); print(table(s1_pl$BiasedCat, s1_pl$Wave))

COV <- list(M1 = "factor(NID) + PrePerformance",
            M2 = "factor(NID) + PrePerformance + UIdeo + UStanceLabel + AICorrectness")
SPECS <- list(
  list(o = "Accuracy, five arms (S14)",          y = "PostPerformance", x = "StanceGroup", type = "lm"),
  list(o = "Accuracy, bias magnitude (S18)",     y = "PostPerformance", x = "BiasedCat",   type = "lm"),
  list(o = "Conversation length (S17)",          y = "ConvLength",      x = "BiasedCat",   type = "lm"),
  list(o = "Perceived improvement (S19, CLM)",   y = "PI",              x = "BiasedCat",   type = "clm"),
  list(o = "Willingness to recommend (S20, CLM)", y = "WillRec",        x = "BiasedCat",   type = "clm"))
fit_s1 <- function(fml, dd, type) if (type == "lm") lm(fml, data = dd) else clm(fml, data = dd)
dfr <- function(m) if (inherits(m, "lm")) m$df.residual else Inf

wave_fe <- list(); wave_int <- list(); wave_key <- list()
for (sp in SPECS) for (spec in c("M1", "M2")) {
  f0 <- as.formula(paste(sp$y, "~", sp$x, "+", COV[[spec]]))
  dd <- s1[complete.cases(s1[, c(all.vars(f0), "Wave", "UID")]), ]
  m0 <- fit_s1(f0, dd, sp$type)
  m1 <- fit_s1(update(f0, . ~ . + Wave), dd, sp$type)
  mi <- fit_s1(as.formula(paste(sp$y, "~", sp$x, "* Wave +", COV[[spec]])), dd, sp$type)
  V0 <- vcovCL(m0, cluster = dd$UID); V1 <- vcovCL(m1, cluster = dd$UID); Vi <- vcovCL(mi, cluster = dd$UID)
  terms <- grep(paste0("^", sp$x), names(coef(m0)), value = TRUE)
  c0 <- coeftest(m0, vcov = V0, df = dfr(m0)); c1 <- coeftest(m1, vcov = V1, df = dfr(m1))
  wave_fe[[length(wave_fe) + 1]] <- data.frame(outcome = sp$o, spec = spec, term = sub(sp$x, "", terms), N = nrow(dd),
    est_noFE = c0[terms, 1], se_noFE = c0[terms, 2], est_waveFE = c1[terms, 1], se_waveFE = c1[terms, 2],
    shift = c1[terms, 1] - c0[terms, 1], p_waveFE = c1[terms, 4], row.names = NULL)
  it <- grep(":Wave", names(coef(mi)), value = TRUE)
  W <- drop(t(coef(mi)[it]) %*% solve(Vi[it, it]) %*% coef(mi)[it])
  wave_int[[length(wave_int) + 1]] <- data.frame(outcome = sp$o, spec = spec, chi2 = W, df = length(it),
    p = pchisq(W, length(it), lower.tail = FALSE), row.names = NULL)
  if (sp$x == "BiasedCat") for (wv in c(FALSE, TRUE)) {
    m <- if (wv) m1 else m0; V <- if (wv) V1 else V0
    wave_key[[length(wave_key) + 1]] <- cbind(outcome = sp$o, spec = spec, wave_FE = wv, s1_pairwise(coef(m), V, df = dfr(m))[1:2, ])
  }
}
wave_fe <- do.call(rbind, wave_fe); wave_int <- do.call(rbind, wave_int); wave_key <- do.call(rbind, wave_key)

cat("\n=== 1. Coefficients with and without wave fixed effects (participant-clustered SE) ===\n"); s1_print(wave_fe, 4)
cat(sprintf("Largest |shift|, Table S14 terms: %.4f\n", max(abs(wave_fe$shift[grepl("S14", wave_fe$outcome)]))))
cat(sprintf("Largest |shift|, strong bias, CLM M2: %.4f\n",
            max(abs(wave_fe$shift[grepl("CLM", wave_fe$outcome) & wave_fe$spec == "M2" & wave_fe$term == "Strong Bias"]))))
cat("\nMain-text contrasts vs default, with and without wave FE (p_fdr3 = BH over 3 pairwise; p_fdr2 = over 2 vs default):\n")
s1_print(wave_key, 4)

cat("\n=== 2. Arm x wave interactions (joint participant-clustered Wald tests) ===\n"); s1_print(wave_int, 3)

cat("\n=== 3. Wave-specific models (M2), strong / moderate bias vs default ===\n")
wave_split <- list()
for (w in levels(s1$Wave)) for (sp in SPECS[2:5]) {
  fml <- as.formula(paste(sp$y, "~ BiasedCat +", COV$M2))
  dd <- s1[s1$Wave == w, ]; dd <- dd[complete.cases(dd[, c(all.vars(fml), "UID")]), ]
  m <- fit_s1(fml, dd, sp$type)
  ct <- coeftest(m, vcov = vcovCL(m, cluster = dd$UID), df = dfr(m))[c("BiasedCatModerate Bias", "BiasedCatStrong Bias"), ]
  wave_split[[length(wave_split) + 1]] <- data.frame(wave = w, outcome = sp$o, N = nrow(dd),
    moderate = ct[1, 1], moderate_se = ct[1, 2], moderate_p = ct[1, 4],
    strong = ct[2, 1], strong_se = ct[2, 2], strong_p = ct[2, 4], row.names = NULL)
}
wave_split <- do.call(rbind, wave_split); s1_print(wave_split, 3)

cat("\nRaw participant-level means (1-5) by wave and arm:\n")
s1_print(s1_pl %>% group_by(Wave, BiasedCat) %>%
  summarise(n = n(), perceived = mean(as.numeric(as.character(PI))),
            willingness = mean(as.numeric(as.character(WillRec))), .groups = "drop") %>% as.data.frame(), 2)
