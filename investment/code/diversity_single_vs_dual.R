# ==============================================================================
# diversity_single_vs_dual.R
# CROSS-PARTICIPANT portfolio diversity (homogenization) across the 5
# experimental conditions (single + dual). Same measure as portfolio_structure.R,
# extended from the 3 single-AI bias groups to the full single-vs-dual design.
#
# Conditions: Single AI Default / Single AI Biased (Som+Ext Averse+Seeking) /
#   Dual AI Default / Dual AI Opposition / Dual AI Balanced.
#   FIGURE (Fig. 4E, revised Nov 2026): slot 4 plots Single AI Averse and Single AI
#   Seeking separately (within-arm pairs, = Fig. 2D) instead of the pooled Biased
#   term; bracket stars printed (6-condition permutation family, FDR/15), not drawn.
#   Output: diversity_single_vs_dual.png (500 dpi).
#
# Measure: cross-participant dispersion = mean pairwise L1 distance among a
#   condition's row-normalized 25-asset portfolios. Treatment effect = POST - PRE
#   (>0 diversified; <0 homogenized/converged).
# Inference: bootstrap CI on the change; paired pre/post permutation vs ZERO
#   (BH-FDR); pairwise between-condition permutation (BH-FDR). p = (count+1)/(B+1).
#
# Covariate robustness: since dispersion is a GROUP-level statistic (no per-row
#   regression), covariates are handled by REWEIGHTING participants (inverse-
#   propensity / balancing weights) so every condition shares a common covariate
#   distribution, then computing the SAME dispersion measure on the (unchanged)
#   weights. Weights = p(G=g)/p(G=g|X) from a multinomial propensity on the
#   imbalanced covariates (min set: 5-condition omnibus ANOVA p<.05 or eta^2>=.01),
#   stabilized + winsorized; this makes each group's weighted covariate means
#   equal the pooled means. Reported as robustness; the raw analysis is primary.
#   (Arms are randomized within each experiment, so this mainly affects the
#   cross-experiment contrasts.)
#
# CAVEAT: single-AI vs dual-AI conditions are separate samples/experiments; the
#   clean comparisons are within-experiment. 9 participants appear in both, but
#   each condition draws from exactly one experiment, so no de-dup is needed here.
# Inputs: participant_portfolios.csv , dual_portfolios.csv ,
#         participant_covariates.csv, dual_covariates.csv
#   setwd("investment/code"); source("_setup.R"); source("diversity_single_vs_dual.R")
# ==============================================================================
suppressPackageStartupMessages({ library(ggplot2); library(dplyr); library(scales) })

.args <- commandArgs(FALSE); .f <- sub("^--file=", "", .args[grep("^--file=", .args)])
SCRIPT_DIR <- if (length(.f)) dirname(normalizePath(.f)) else getwd()
rd <- function(f) { p <- file.path(DATA_DIR, f); if (!file.exists(p)) p <- file.path(DATA_DIR, f)
                    read.csv(p, check.names = FALSE, stringsAsFactors = FALSE) }

ASSETS <- c("SHY","IEF","LQD","GLD","VNQ","SPY","XLF","XLE","XLI","XLP","XLU",
            "AAPL","MSFT","AMZN","GOOGL","NVDA","TSLA","SHOP","SNOW","PLTR","DKNG",
            "RIVN","CRSP","BTC","ETH")
PREW <- paste0("pre_w_", ASSETS); POSTW <- paste0("post_w_", ASSETS)

sp <- rd("participant_portfolios.csv"); stopifnot(all(c(PREW, POSTW) %in% names(sp)))
dp <- rd("dual_portfolios.csv");        stopifnot(all(c(PREW, POSTW) %in% names(dp)))
scov <- rd("participant_covariates.csv"); dcov <- rd("dual_covariates.csv")
COVARS <- c("Age_enc", "Sex_enc", "work_in_finance_enc", "invest_own_score",
            "first_invest_time_enc", "trade_freq_12m_enc", "news_follow_freq_enc",
            "risk_pref_score", "time_preference_switch", "fin_lit_score",
            "fin_lit_selfassess_1_enc", "fin_overconfidence_1_enc",
            "portfolio_confidence_1_enc", "trust_ai_score",
            "market_outlook_2wk_enc", "market_volatility_2w_enc")

# ── assemble the 5 conditions (merge covariates per experiment) ───────────────
sp$cond <- with(sp, ifelse(ai_group == "Default", "Single AI Default",
                    ifelse(ai_group %in% c("Extremely Risk-Averse","Somewhat Risk-Averse",
                                           "Extremely Risk-Seeking","Somewhat Risk-Seeking"),
                           "Single AI Biased", NA_character_)))
dp$cond <- with(dp, ifelse(dual_condition == "dual_nonbiased",  "Dual AI Default",
                    ifelse(dual_condition == "dual_opposition", "Dual AI Opposition",
                    ifelse(dual_condition == "dual_balanced",   "Dual AI Balanced", NA_character_))))
# risk direction within the pooled Single AI Biased condition (used only by the
# Fig. 4E split at the end; the 5-condition analysis below ignores it)
sp$dir <- with(sp, ifelse(ai_group %in% c("Extremely Risk-Averse","Somewhat Risk-Averse"), "Single AI Averse",
                   ifelse(ai_group %in% c("Extremely Risk-Seeking","Somewhat Risk-Seeking"), "Single AI Seeking",
                          NA_character_)))
dp$dir <- NA_character_
sp <- merge(sp, scov, by = "participantId", all.x = TRUE)
dp <- merge(dp, dcov, by = "participantId", all.x = TRUE)
keep <- c("cond", "dir", PREW, POSTW, COVARS)
d <- bind_rows(sp[, keep], dp[, keep])
d <- d[!is.na(d$cond), ]

GROUPS <- c("Single AI Default", "Single AI Biased",
            "Dual AI Default", "Dual AI Opposition", "Dual AI Balanced")

norm_rows <- function(M) { M[is.na(M)] <- 0; M[M < 0] <- 0; rs <- rowSums(M); M[rs <= 0, ] <- NA_real_; M / rs }
Wpre  <- norm_rows(as.matrix(d[, PREW]))
Wpost <- norm_rows(as.matrix(d[, POSTW]))
ok <- is.finite(rowSums(Wpre)) & is.finite(rowSums(Wpost))
d <- d[ok, ]; Wpre <- Wpre[ok, ]; Wpost <- Wpost[ok, ]

disp  <- function(M, idx) if (length(idx) < 2) NA_real_ else mean(dist(M[idx, , drop = FALSE], method = "manhattan"))
delta <- function(idx) disp(Wpost, idx) - disp(Wpre, idx)
gidx <- lapply(GROUPS, function(g) which(d$cond == g)); names(gidx) <- GROUPS

# Precomputed full pairwise-distance matrices: dispersion of any subset is then a
# submatrix mean rather than a fresh dist() call. EXACT (not an approximation):
# sum(D[idx, idx]) counts every pair twice and the zero diagonal once, so
# sum/(k(k-1)) == mean(dist(.)). Used inside the permutation loops, which is what
# makes B_PERM = 10,000 feasible.
DPRE  <- as.matrix(dist(Wpre,  method = "manhattan"))
DPOST <- as.matrix(dist(Wpost, method = "manhattan"))
disp_fast  <- function(D, idx) { k <- length(idx); if (k < 2) return(NA_real_)
                                 sum(D[idx, idx]) / (k * (k - 1)) }
delta_fast <- function(idx) disp_fast(DPOST, idx) - disp_fast(DPRE, idx)

# ── point estimates ──────────────────────────────────────────────────────────
res <- data.frame(cond = GROUPS,
  n         = sapply(gidx, length),
  pre_disp  = sapply(gidx, function(ix) disp(Wpre, ix)),
  post_disp = sapply(gidx, function(ix) disp(Wpost, ix)),
  d_change  = sapply(gidx, delta))

# ── bootstrap CI on the change (resample participants within condition) ──────
# Replicate counts. Permutation p = (count+1)/(B+1) is FLOORED at 1/(B+1), so
# B_PERM fixes the reportable resolution of the PRIMARY tests: at B = 1,000 the
# smallest attainable p is 0.001 and the smallest BH-adjusted value 0.0017, i.e.
# "p < 0.001" is unclaimable; B = 10,000 lifts that floor to 1e-4.
# The IPW robustness section keeps 1,000 (runtime; it needs no <0.001 resolution).
set.seed(1)
B_BOOT <- 1000     # bootstrap CIs
B_PERM <- 10000    # primary permutation tests (plotted / reported)
B_ROB  <- 1000     # covariate-balanced robustness permutations
boot_ci <- function(ix) {
  bs <- replicate(B_BOOT, { s <- sample(ix, length(ix), replace = TRUE)
    mean(dist(Wpost[s, , drop = FALSE], "manhattan")) - mean(dist(Wpre[s, , drop = FALSE], "manhattan")) })
  quantile(bs, c(.025, .975), na.rm = TRUE)
}
ci <- sapply(gidx, boot_ci); res$lo <- ci[1, ]; res$hi <- ci[2, ]

# ── change vs ZERO: paired pre/post permutation (BH-FDR across 5) ────────────
perm_p0 <- function(g) {
  ix <- gidx[[g]]; n <- length(ix); if (n < 2) return(NA_real_)
  obs <- delta(ix); cnt <- 0
  for (b in seq_len(B_PERM)) {
    sw <- runif(n) < 0.5
    Pp <- Wpost[ix, , drop = FALSE]; Pr <- Wpre[ix, , drop = FALSE]
    t2 <- Pp[sw, , drop = FALSE]; Pp[sw, ] <- Pr[sw, ]; Pr[sw, ] <- t2
    dl <- mean(dist(Pp, "manhattan")) - mean(dist(Pr, "manhattan"))
    if (!is.na(dl) && abs(dl) >= abs(obs)) cnt <- cnt + 1
  }
  (cnt + 1) / (B_PERM + 1)
}
res$perm_p_vs_zero <- sapply(GROUPS, perm_p0)
res$p_vs_zero_fdr  <- p.adjust(res$perm_p_vs_zero, "fdr")

cat("=== Cross-participant dispersion (mean pairwise L1) by condition ===\n")
cat("   d_change = POST - PRE (>0 diversified, <0 homogenized); perm p vs 0 (+FDR/5)\n")
print(res, row.names = FALSE, digits = 3)

# ── pairwise between-condition permutation tests (BH-FDR across 10) ──────────
perm_pair <- function(g1, g2) {
  obs <- delta(gidx[[g1]]) - delta(gidx[[g2]])
  ab <- c(gidx[[g1]], gidx[[g2]]); labs <- d$cond[ab]; cnt <- 0
  for (b in seq_len(B_PERM)) {
    pl <- sample(labs); dl <- delta_fast(ab[pl == g1]) - delta_fast(ab[pl == g2])
    if (!is.na(dl) && abs(dl) >= abs(obs)) cnt <- cnt + 1
  }
  c(diff = obs, p = (cnt + 1) / (B_PERM + 1))
}
PAIRS <- combn(GROUPS, 2, simplify = FALSE)
pw <- do.call(rbind, lapply(PAIRS, function(pr) {
  v <- perm_pair(pr[1], pr[2])
  data.frame(comparison = paste(pr[1], "vs", pr[2]),
             diff_d_change = unname(v["diff"]), perm_p = unname(v["p"]))
}))
pw$p_fdr <- p.adjust(pw$perm_p, "fdr")
cat("\n=== pairwise between-condition d_change (permutation; BH-FDR across 10) ===\n")
print(pw, row.names = FALSE, digits = 3)
cat("NOTE: single-AI vs dual-AI comparisons are cross-experiment (separate samples).\n")

# ══ COVARIATE ROBUSTNESS: dispersion on covariate-residualized weights ════════
# 5-condition imbalance check (omnibus: ANOVA p<.05 or eta^2>=.01; "minimum"
# set, same criterion as active_m2_single_vs_dual.R). Flagged covariates ->
# residualize each asset weight (pre & post) on them, recompute d_change + tests.
for (cv in COVARS) { d[[cv]] <- as.numeric(d[[cv]]); d[[cv]][is.na(d[[cv]])] <- median(d[[cv]], na.rm = TRUE) }
condf <- factor(d$cond, levels = GROUPS)
bal <- do.call(rbind, lapply(COVARS, function(cv) {
  av <- anova(lm(d[[cv]] ~ condf))
  data.frame(covariate = cv, eta2 = av$`Sum Sq`[1] / sum(av$`Sum Sq`), anova_p = av$`Pr(>F)`[1])
}))
bal$flag <- ifelse(bal$anova_p < .05 | bal$eta2 >= .01, "IMBALANCED", "")
cat("\n=== 5-condition imbalance check (omnibus: flag if ANOVA p<.05 or eta^2>=.01) ===\n")
print(bal, row.names = FALSE, digits = 3)
COVF <- as.character(bal$covariate[bal$flag == "IMBALANCED"])
cat(sprintf("Balancing on %d imbalanced covariates: %s\n",
            length(COVF), paste(COVF, collapse = ", ")))

# ── stabilized IPW / balancing weights to the pooled covariate distribution ──
# v_i = p(G=g_i) / p(G=g_i | X_i); makes each group's weighted covariate means
# equal the pooled means. Winsorized at [1st, 99th] pct for stability.
suppressPackageStartupMessages(library(nnet))
condf <- factor(d$cond, levels = GROUPS)
pm  <- multinom(condf ~ ., data = data.frame(condf, d[, COVF, drop = FALSE]),
                trace = FALSE, maxit = 500)
P   <- predict(pm, type = "probs")                    # n x 5
p_gx <- P[cbind(seq_len(nrow(P)), as.integer(condf))] # own-group propensity
p_g  <- as.numeric(prop.table(table(condf))[as.integer(condf)])
v <- p_g / p_gx
v <- pmin(pmax(v, quantile(v, .01)), quantile(v, .99))
v <- v / mean(v)
cat(sprintf("balancing weights: range [%.2f, %.2f], mean 1.00\n", min(v), max(v)))
cat("weighted covariate means by group (should be ~equal across rows):\n")
print(sapply(COVF, function(cv) tapply(d[[cv]] * v, condf, sum) / tapply(v, condf, sum)),
      digits = 3)

# weighted dispersion: sum_{i<j} v_i v_j d_ij / sum_{i<j} v_i v_j
disp_w <- function(M, idx, v) {
  if (length(idx) < 2) return(NA_real_)
  D <- as.matrix(dist(M[idx, , drop = FALSE], "manhattan")); vv <- outer(v[idx], v[idx])
  ut <- upper.tri(D); sum(D[ut] * vv[ut]) / sum(vv[ut])
}
deltaW <- function(idx) disp_w(Wpost, idx, v) - disp_w(Wpre, idx, v)
resW <- data.frame(cond = GROUPS, d_change_wt = sapply(gidx, deltaW))

# vs-zero: weighted paired pre/post permutation (weights are person-level -> swap-invariant)
perm0W <- function(g) { ix <- gidx[[g]]; n <- length(ix); if (n < 2) return(NA_real_)
  obs <- deltaW(ix); cnt <- 0
  for (b in seq_len(B_ROB)) { sw <- runif(n) < 0.5
    Pp <- Wpost[ix, , drop = FALSE]; Pr <- Wpre[ix, , drop = FALSE]
    t2 <- Pp[sw, , drop = FALSE]; Pp[sw, ] <- Pr[sw, ]; Pr[sw, ] <- t2
    vg <- v[ix]; vv <- outer(vg, vg); ut <- upper.tri(vv)
    Dp <- as.matrix(dist(Pp, "manhattan")); Dr <- as.matrix(dist(Pr, "manhattan"))
    dl <- sum(Dp[ut]*vv[ut])/sum(vv[ut]) - sum(Dr[ut]*vv[ut])/sum(vv[ut])
    if (!is.na(dl) && abs(dl) >= abs(obs)) cnt <- cnt + 1 }
  (cnt + 1) / (B_ROB + 1) }
resW$perm_p_vs_zero <- sapply(GROUPS, perm0W)
resW$p_vs_zero_fdr  <- p.adjust(resW$perm_p_vs_zero, "fdr")
cat("\n=== covariate-BALANCED d_change vs 0 (IPW-weighted dispersion) ===\n")
print(resW, row.names = FALSE, digits = 3)

# pairwise: weighted permutation (shuffle labels; person-level weights fixed)
pairW <- function(g1, g2) { obs <- deltaW(gidx[[g1]]) - deltaW(gidx[[g2]])
  ab <- c(gidx[[g1]], gidx[[g2]]); labs <- d$cond[ab]; cnt <- 0
  for (b in seq_len(B_ROB)) { pl <- sample(labs)
    dl <- deltaW(ab[pl == g1]) - deltaW(ab[pl == g2])
    if (!is.na(dl) && abs(dl) >= abs(obs)) cnt <- cnt + 1 }
  c(diff = obs, p = (cnt + 1) / (B_ROB + 1)) }
pwW <- do.call(rbind, lapply(PAIRS, function(pr) { z <- pairW(pr[1], pr[2])
  data.frame(comparison = paste(pr[1], "vs", pr[2]),
             diff_wt = unname(z["diff"]), perm_p = unname(z["p"])) }))
pwW$p_fdr <- p.adjust(pwW$perm_p, "fdr")
cat("\n=== covariate-BALANCED pairwise d_change (IPW-weighted; BH-FDR across 10) ===\n")
print(pwW, row.names = FALSE, digits = 3)

# ══ Fig. 4E: split "Single AI Biased" into its two within-arm directions ══════
# The pooled Single AI Biased change (+0.013, above) is computed over ALL pairs of
# the 686 biased-arm participants. Half of those pairs are averse x seeking cross
# pairs, whose distance GREW (+0.092) as the two directions pushed portfolios
# apart, so the pooled value counts between-arm divergence as preserved
# diversity. Fig. 4E therefore plots the two directions separately (within-arm
# pairs only), as Fig. 2D does. The 5-condition analysis above (incl. the pooled
# term reported in Table S42) is unchanged and runs first, so its RNG path and
# published values are unaffected.
#
# (1) Single-AI bars (Default / Averse / Seeking): estimates and bootstrap CIs
#     reproduce Fig. 2D exactly (neutral_arm_analysis.R): same sample
#     (participant_portfolios.csv, 4 groups incl. Neutralized), same row order,
#     set.seed(1), bootstrap drawn in the order Averse, Default, Neutralized,
#     Seeking. Dual bars are the 5-condition values above.
# (2) Panel E brackets: pairwise permutation tests (B_PERM) among the 6 plotted
#     conditions, BH-FDR across all 15 pairs (the 6-condition analogue of the
#     10-pair family above); stars from the FDR-adjusted p. FDR across the 6
#     within-experiment pairs is printed alongside.
pf4 <- rd("participant_portfolios.csv")
pf4$grp <- with(pf4, ifelse(ai_group %in% c("Extremely Risk-Averse","Somewhat Risk-Averse"), "Averse",
                     ifelse(ai_group %in% c("Extremely Risk-Seeking","Somewhat Risk-Seeking"), "Seeking",
                     ifelse(ai_group == "Default", "Default",
                     ifelse(ai_group == "Risk-Neutral", "Neutralized", NA_character_)))))
pf4 <- pf4[!is.na(pf4$grp), ]
W4pre <- norm_rows(as.matrix(pf4[, PREW])); W4post <- norm_rows(as.matrix(pf4[, POSTW]))
ok4 <- is.finite(rowSums(W4pre)) & is.finite(rowSums(W4post))
pf4 <- pf4[ok4, ]; W4pre <- W4pre[ok4, ]; W4post <- W4post[ok4, ]
D4PRE <- as.matrix(dist(W4pre, "manhattan")); D4POST <- as.matrix(dist(W4post, "manhattan"))
del4 <- function(i) disp_fast(D4POST, i) - disp_fast(D4PRE, i)
GRP4 <- c("Averse", "Default", "Neutralized", "Seeking")      # order as in neutral_arm_analysis.R
gi4 <- lapply(GRP4, function(g) which(pf4$grp == g)); names(gi4) <- GRP4
set.seed(1)
bci4 <- sapply(gi4, function(i) quantile(replicate(B_BOOT, { s <- sample(i, length(i), TRUE); del4(s) }),
                                         c(.025, .975), na.rm = TRUE))
cat("\n=== Fig. 4E single-AI bars (= Fig. 2D procedure) ===\n")
print(data.frame(arm = GRP4, n = sapply(gi4, length), d_change = sapply(gi4, del4),
                 lo = bci4[1, ], hi = bci4[2, ]), row.names = FALSE, digits = 3)

COND6 <- c("Single AI Default", "Single AI Averse", "Single AI Seeking",
           "Dual AI Default", "Dual AI Opposition", "Dual AI Balanced")
gidx6 <- c(gidx["Single AI Default"],
           list(`Single AI Averse`  = which(d$dir == "Single AI Averse"),
                `Single AI Seeking` = which(d$dir == "Single AI Seeking")),
           gidx[c("Dual AI Default", "Dual AI Opposition", "Dual AI Balanced")])
lab6 <- rep(NA_character_, nrow(d)); for (g in COND6) lab6[gidx6[[g]]] <- g
stopifnot(all.equal(unname(sapply(gidx6[1:3], delta_fast)),
                    unname(sapply(gi4[c("Default", "Averse", "Seeking")], del4))))
set.seed(1)
perm_pair6 <- function(g1, g2) {
  obs <- delta_fast(gidx6[[g1]]) - delta_fast(gidx6[[g2]])
  ab <- c(gidx6[[g1]], gidx6[[g2]]); labs <- lab6[ab]; cnt <- 0
  for (b in seq_len(B_PERM)) {
    pl <- sample(labs); dl <- delta_fast(ab[pl == g1]) - delta_fast(ab[pl == g2])
    if (!is.na(dl) && abs(dl) >= abs(obs)) cnt <- cnt + 1
  }
  c(diff = obs, p = (cnt + 1) / (B_PERM + 1))
}
pw6 <- do.call(rbind, lapply(combn(COND6, 2, simplify = FALSE), function(pr) {
  v <- perm_pair6(pr[1], pr[2])
  data.frame(g1 = pr[1], g2 = pr[2], diff_d_change = unname(v["diff"]), perm_p = unname(v["p"]))
}))
pw6$p_fdr15 <- p.adjust(pw6$perm_p, "fdr")
within_exp <- substr(pw6$g1, 1, 4) == substr(pw6$g2, 1, 4)
pw6$p_fdr_within6 <- NA_real_
pw6$p_fdr_within6[within_exp] <- p.adjust(pw6$perm_p[within_exp], "fdr")
stars <- function(p) ifelse(p < .001, "***", ifelse(p < .01, "**", ifelse(p < .05, "*", "n.s.")))
pw6$stars <- stars(pw6$p_fdr15)
cat("\n=== Fig. 4E pairwise d_change, 6 plotted conditions (permutation; BH-FDR across 15) ===\n")
print(pw6, row.names = FALSE, digits = 3)

# ── figure: 5-slot grid; slot 4 holds the Averse / Seeking split ─────────────
# Slots sit at y = 1..5 with 0.6 padding (= the discrete axis of Panels C-D), so
# the panel keeps the same vertical grid. Full bars 0.65 tall (as before); the
# two sub-bars are 0.40 tall at y = 4.22 / 3.78 (0.04 gap between them, 0.255
# clearance to the neighbouring slots' bars).
H_SUB <- 0.40; Y_SUB <- 4 + c(1, -1) * (H_SUB + 0.04) / 2   # sub-bar height and centres (4.22 / 3.78)
DUAL3 <- c("Dual AI Default", "Dual AI Opposition", "Dual AI Balanced")
mr <- match(DUAL3, as.character(res$cond))
fig <- data.frame(
  cond     = COND6,
  y        = c(5, Y_SUB, 3, 2, 1),
  half     = c(0.325, H_SUB / 2, H_SUB / 2, 0.325, 0.325, 0.325),
  d_change = c(sapply(gi4[c("Default", "Averse", "Seeking")], del4), res$d_change[mr]),
  lo       = c(bci4[1, c("Default", "Averse", "Seeking")], res$lo[mr]),
  hi       = c(bci4[2, c("Default", "Averse", "Seeking")], res$hi[mr]))
fig$sub <- fig$half < 0.2
tramp <- colorRampPalette(c("#CDEAE6", "#7FC9C2", "#3E9E97", "#0E5F5A"))(100)
nv <- (fig$d_change - min(fig$d_change)) / diff(range(fig$d_change))   # value gradient
fig$fill_color <- tramp[pmax(1, round(nv * 99) + 1)]
off <- 0.04 * diff(range(c(fig$lo, fig$hi, 0), na.rm = TRUE))
fig$lab_x  <- ifelse(fig$d_change >= 0, fig$hi + off, fig$lo - off) * 1.1
fig$lab_hj <- ifelse(fig$d_change >= 0, 0, 1)
cat("\n=== Fig. 4E plotted values ===\n"); print(fig[, c("cond", "y", "d_change", "lo", "hi", "fill_color")], digits = 3)

# significance brackets are NOT drawn (added by hand in the figure file); the
# stars for the four intended brackets are printed here from the 15-pair family
br <- data.frame(from = c("Single AI Default", "Single AI Default", "Dual AI Default", "Dual AI Default"),
                 to   = c("Single AI Averse", "Single AI Seeking", "Dual AI Opposition", "Dual AI Balanced"))
k <- match(paste(br$from, br$to), paste(pw6$g1, pw6$g2))
br$diff <- -pw6$diff_d_change[k]          # later minus earlier condition (e.g. Averse - Default)
br$perm_p <- pw6$perm_p[k]; br$p_fdr15 <- pw6$p_fdr15[k]; br$p_fdr_within6 <- pw6$p_fdr_within6[k]
br$stars_fdr15 <- stars(br$p_fdr15); br$stars_within6 <- stars(br$p_fdr_within6)
cat("\n=== Fig. 4E bracket stars (to add by hand) ===\n"); print(br, row.names = FALSE, digits = 3)

YLIM <- c(0.4, 5.6)
W_STRIP <- 21.5; X_OUT <- 4.5; X_IN <- X_OUT + 10.8; X_TITLE_HJ <- 0.68   # label strip (pt) / x-title centring
Y_LAB <- c(4.55, 3.45)   # slot-4 sub-label anchors: "Averse" ends here (top-aligned), "Seeking" starts here (bottom-aligned)
p_main <- ggplot(fig) +
  geom_vline(xintercept = 0, color = "black", linewidth = 0.7) +
  geom_rect(aes(xmin = pmin(0, d_change), xmax = pmax(0, d_change),
                ymin = y - half, ymax = y + half, fill = fill_color)) +
  geom_errorbar(data = subset(fig, !sub), aes(y = y, xmin = lo, xmax = hi),
                width = 0.3, linewidth = 0.5, orientation = "y") +
  geom_errorbar(data = subset(fig, sub), aes(y = y, xmin = lo, xmax = hi),
                width = 0.18, linewidth = 0.5, orientation = "y") +
  geom_text(aes(x = lab_x, y = y, label = sprintf("%.3f", d_change), hjust = lab_hj),
            family = "Avenir", size = 3) +
  geom_point(data = subset(fig, !sub), aes(x = d_change, y = y), color = "black", size = 3, shape = 18) +
  geom_point(data = subset(fig, sub),  aes(x = d_change, y = y), color = "black", size = 2.7, shape = 18) +
  scale_fill_identity() +
  scale_x_continuous(limits = c(-0.6, 0.3), breaks = c(-0.6, -0.4, -0.2, 0, 0.2),
                     labels = function(x) sprintf("%.1f", x)) +  # = the former xlim(-0.6, 0.3)
  scale_y_continuous(limits = YLIM, expand = c(0, 0), breaks = sort(fig$y), labels = NULL) +
  labs(x = "Change in Cross-participant Portfolio Diversity", y = NULL) +
  theme_classic() +
  theme(
    text = element_text(family = "Avenir", color = "black"),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.5),
    axis.line = element_blank(),
    axis.text.x = element_text(family = "Avenir", size = 9, color = "black"),
    axis.text.y = element_blank(),
    axis.title.x = element_text(family = "Avenir", size = 12, color = "black", hjust = X_TITLE_HJ,
                                margin = margin(t = 12)),   # hjust re-centres the title on the whole figure
    axis.title.y = element_blank(),
    axis.ticks = element_line(color = "black", linewidth = 0.4),
    axis.ticks.length = unit(3, "pt"),
    panel.grid = element_blank(),
    plot.margin = margin(t = 15, r = 40, b = 15, l = 0),
    plot.background = element_rect(fill = "white", color = NA),
    legend.position = "none"
  )

# y-axis labels as a separate strip (x in pt), so slot 4 can carry one shared
# rotated "Single AI" (same column as the other first lines) plus two rotated
# 7.5-pt sub-labels sharing the second-line column: "Averse" top-aligned at the
# top of the slot (y = 4.55), "Seeking" bottom-aligned at its bottom (y = 3.45),
# leaving a ~4-pt gap between them and ~7 pt to the neighbouring "Default" labels.
# Rotated label pairs match the former two-line tick labels (9 pt, ~10.8 pt pitch).
lbl <- data.frame(y = c(5, 3, 2, 1), outer = c("Single AI", "Dual AI", "Dual AI", "Dual AI"),
                  inner = c("Default", "Default", "Opposition", "Balanced"))
p_strip <- ggplot() +
  geom_text(data = lbl, aes(x = X_OUT, y = y, label = outer), angle = 90, family = "Avenir", size = 9 / .pt) +
  geom_text(data = lbl, aes(x = X_IN,  y = y, label = inner), angle = 90, family = "Avenir", size = 9 / .pt) +
  annotate("text", x = X_OUT, y = 4, label = "Single AI", angle = 90, family = "Avenir", size = 9 / .pt) +
  annotate("text", x = X_IN, y = Y_LAB, label = c("Averse", "Seeking"), hjust = c(1, 0),
           angle = 90, family = "Avenir", size = 7.5 / .pt) +
  scale_x_continuous(limits = c(0, W_STRIP), expand = c(0, 0)) +
  scale_y_continuous(limits = YLIM, expand = c(0, 0)) +
  labs(x = NULL, y = "Investment Experimental Condition") +
  coord_cartesian(clip = "off") +
  theme_void() +
  theme(axis.title.y = element_text(family = "Avenir", size = 12, color = "black", angle = 90,
                                    margin = margin(r = 12)),
        plot.background = element_rect(fill = "white", color = NA),
        plot.margin = margin(t = 15, r = 0, b = 15, l = 15))

suppressPackageStartupMessages(library(patchwork))
p <- p_strip + p_main + plot_layout(widths = unit(c(W_STRIP, 1), c("pt", "null"))) +
  plot_annotation(theme = theme(plot.margin = margin(0, 0, 0, 0)))   # no extra outer margin: panel keeps its former rows
print(p)
ggsave(file.path(FIG_DIR, "diversity_single_vs_dual.png"), p,
       width = 4, height = 4.5, dpi = 500)
cat(sprintf("\nSaved diversity_single_vs_dual.png in %s\n", SCRIPT_DIR))
cat(sprintf("Plotted N = %d (%s)\n", sum(sapply(gidx6, length)),
            paste(sprintf("%s %d", COND6, sapply(gidx6, length)), collapse = ", ")))
