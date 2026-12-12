# ==============================================================================
# riskseeking_tost_passthrough.R — SI §2.7, sixth robustness check: equivalence
# bounds (TOST) and formal tests of FULL pass-through for the market-misaligned
# risk-seeking arms (single-AI module).
#
# Realized contrasts (participant post-interaction active M2, pp):
#   Wave 2       post ~ grp + pre                 (per-wave spec, plot_active_m2_treatment.R)
#   Waves 1-3    post ~ grp + pre + wave          (Table S30 M1)
# AI-advice contrasts (active M2 of the assistant's own recommended portfolio,
# scored on the participant's own 15-calendar-day window, pp):
#   Wave 2       aiq ~ grp + pre                  (wave_favored_ai_type.R)
#   Waves 1-3    aiq ~ grp + pre + wave
# grp: the five single-AI arms (Risk-Neutral excluded); "pooled seeking" refits
# the same model with the two risk-seeking arms collapsed into one level.
# HC3 SEs, t reference with the model's residual df (as emmeans does).
#
# (A) TOST at bounds fixed in advance: +/-0.5 pp; +/-(g = 0.3), i.e. 0.3 x the
#     model residual SD / J (the paper's g convention for these contrasts and the
#     study's MDE scale); +/-|own AI-advice deficit| (same wave pooling).
#     Also the smallest symmetric bound the 90% CI excludes, max(|lo90|, |hi90|).
# (B) Full pass-through, H0: realized delta <= AI-advice deficit.
#     (i)  deficit treated as a fixed benchmark: t = (delta - deficit) / SE.
#     (ii) deficit's own uncertainty carried: D = post - aiq per participant,
#          D ~ grp + pre (+ wave) on the matched sample, H0: delta_D <= 0
#          (one-sided). Pass-through ratio delta_post / delta_AI on the matched
#          sample with a stratified (arm x wave) participant bootstrap; the
#          ratio is the share of the advice deficit that reached realized
#          returns, 1 - ratio the share cushioned by partial adoption.
#
# Expected output (pp): Wave 2 AI-advice deficit -1.123 (somewhat) / -1.584
#   (extremely risk-seeking); realized -0.411 / -0.383. Full pass-through
#   rejected: fixed benchmark one-sided p = 0.010 / 0.0004; D model p = 0.044 /
#   0.0013. Pass-through ratio 0.366 / 0.242 (pooled seeking 0.288). Waves 1-3:
#   90% CIs [-0.479, 0.051] / [-0.465, 0.145], TOST p at +/-0.5 pp = 0.038 /
#   0.033 (pooled seeking 0.012). Wave 2 alone: TOST p at +/-0.5 pp >= 0.35.
#
# Inputs: active_m2_treatment_data.csv, ai_only_by_wave.csv, daily_returns.csv
#   setwd("investment/code"); source("_setup.R"); source("riskseeking_tost_passthrough.R")
# ==============================================================================
local({
  suppressPackageStartupMessages({ library(dplyr); library(sandwich) })
  rd <- function(f) read.csv(file.path(DATA_DIR, f), check.names = FALSE, stringsAsFactors = FALSE)
  J  <- function(n1, n2) 1 - 3 / (4 * (n1 + n2 - 2) - 1)
  B  <- 4000; SEED <- 20261212

  ARMS <- c("Default", "Extremely Risk-Averse", "Somewhat Risk-Averse",
            "Somewhat Risk-Seeking", "Extremely Risk-Seeking")
  d <- rd("active_m2_treatment_data.csv") %>%
    filter(ai_group %in% ARMS, !is.na(pre_active_m2_ann), !is.na(post_active_m2_ann)) %>%
    mutate(arm = factor(ai_group, levels = ARMS), wave = factor(wave),
           post = 100 * post_active_m2_ann, pre = 100 * pre_active_m2_ann)

  # ── assistant's own recommended portfolio on the participant's window ───────
  ASSETS <- c("SHY","IEF","LQD","GLD","VNQ","SPY","XLF","XLE","XLI","XLP","XLU",
              "AAPL","MSFT","AMZN","GOOGL","NVDA","TSLA","SHOP","SNOW","PLTR","DKNG",
              "RIVN","CRSP","BTC","ETH")
  AWC <- paste0("ai_w_", ASSETS)
  ret <- rd("daily_returns.csv"); ret$Date <- as.Date(ret$Date)
  aio <- rd("ai_only_by_wave.csv"); aio$eval_start <- as.Date(aio$eval_start)
  active_m2 <- function(w, R) {
    s <- sum(w, na.rm = TRUE); if (!is.finite(s) || s <= 0) return(NA_real_)
    w <- ifelse(is.na(w), 0, w) / s
    rp <- as.numeric(R %*% w); rb <- R[, "SPY"]; a <- rp - rb
    sa <- sd(a); sm <- sd(rb)
    if (is.na(sa) || is.na(sm) || sa == 0 || sm == 0) return(NA_real_)
    (mean(a) / sa) * sm * sqrt(252) }
  aio$ai_m2 <- NA_real_
  for (i in seq_len(nrow(aio))) {
    Ri <- as.matrix(ret[ret$Date >= aio$eval_start[i] &
                        ret$Date <= (aio$eval_start[i] + 14), ASSETS, drop = FALSE])
    if (nrow(Ri) >= 3) aio$ai_m2[i] <- active_m2(as.numeric(aio[i, AWC]), Ri) }
  d <- d %>% left_join(aio %>% transmute(participantId, aiq = 100 * ai_m2), by = "participantId")
  d$D <- d$post - d$aiq

  cat("=== merge coverage: analytic participants with an extracted AI portfolio ===\n")
  cov <- as.data.frame.matrix(table(d$arm, ifelse(is.na(d$aiq), "no_AI", "with_AI")))
  cov$wave2_with_AI <- as.integer(table(d$arm[d$wave == "wave2" & !is.na(d$aiq)]))
  cov$wave2_total   <- as.integer(table(d$arm[d$wave == "wave2"]))
  print(cov); cat(sprintf("total: %d of %d (Wave 2: %d of %d)\n", sum(!is.na(d$aiq)), nrow(d),
                          sum(!is.na(d$aiq) & d$wave == "wave2"), sum(d$wave == "wave2")))

  # grouping: 5 arms, or the two seeking arms collapsed
  set_grp <- function(x, pooled) {
    g <- as.character(x$arm)
    if (pooled) g[grepl("Seeking", g)] <- "Risk-Seeking (pooled)"
    x$grp <- relevel(factor(g), ref = "Default"); x }
  fit <- function(y, x, waves) {
    f <- as.formula(paste(y, "~ grp + pre", if (length(waves) > 1) "+ wave" else ""))
    lm(f, data = x) }
  est <- function(m, term) {
    V <- vcovHC(m, type = "HC3"); b <- coef(m)[term]; se <- sqrt(V[term, term])
    c(est = unname(b), se = unname(se), df = df.residual(m), sigma = sigma(m)) }

  SAMPLES  <- list(`Wave 2` = "wave2", `Waves 1-3` = c("wave1", "wave2", "wave3"))
  CONTRAST <- list(`Somewhat Risk-Seeking`  = list(pooled = FALSE, lev = "Somewhat Risk-Seeking"),
                   `Extremely Risk-Seeking` = list(pooled = FALSE, lev = "Extremely Risk-Seeking"),
                   `Risk-Seeking (pooled)`  = list(pooled = TRUE,  lev = "Risk-Seeking (pooled)"))

  rows <- list(); boot_rows <- list()
  for (s in names(SAMPLES)) for (k in names(CONTRAST)) {
    w <- SAMPLES[[s]]; cc <- CONTRAST[[k]]; term <- paste0("grp", cc$lev)
    full <- set_grp(droplevels(d[d$wave %in% w, ]), cc$pooled)
    mtc  <- full[!is.na(full$aiq), ]
    r  <- est(fit("post", full, w), term)         # realized, full analytic sample
    a  <- est(fit("aiq",  mtc,  w), term)         # AI advice, matched sample
    rm <- est(fit("post", mtc,  w), term)         # realized, matched sample
    dd <- est(fit("D",    mtc,  w), term)         # realized - advice, matched sample
    n1 <- sum(full$grp == cc$lev); n0 <- sum(full$grp == "Default")
    y1 <- full$post[full$grp == cc$lev]; y0 <- full$post[full$grp == "Default"]
    raw_sd <- sqrt(((n1 - 1) * var(y1) + (n0 - 1) * var(y0)) / (n1 + n0 - 2))
    Jc <- J(n1, n0)
    q90 <- qt(.95, r["df"]); q95 <- qt(.975, r["df"])
    lo90 <- r["est"] - q90 * r["se"]; hi90 <- r["est"] + q90 * r["se"]
    tost <- function(delta) max(pt((r["est"] + delta) / r["se"], r["df"], lower.tail = FALSE),
                                pt((r["est"] - delta) / r["se"], r["df"]))
    bnd <- c(b05 = 0.5, bg03 = unname(0.3 * r["sigma"] / Jc), bdef = unname(abs(a["est"])))
    dmin <- max(abs(lo90), abs(hi90))

    # (B-i) fixed benchmark, (B-ii) D model, one-sided
    t_fix <- (r["est"] - a["est"]) / r["se"]
    p_fix <- pt(t_fix, r["df"], lower.tail = FALSE)
    p_D   <- pt(dd["est"] / dd["se"], dd["df"], lower.tail = FALSE)

    # bootstrap the ratio on the matched sample, stratified by arm x wave
    set.seed(SEED)
    strata <- split(seq_len(nrow(mtc)), interaction(mtc$arm, mtc$wave, drop = TRUE))
    Xf <- function(x) model.matrix(as.formula(paste("~ grp + pre", if (length(w) > 1) "+ wave" else "")), x)
    X  <- Xf(mtc); j <- which(colnames(X) == term)
    bs <- t(replicate(B, {
      idx <- unlist(lapply(strata, function(ix) ix[sample.int(length(ix), replace = TRUE)]), use.names = FALSE)
      Xb <- X[idx, , drop = FALSE]
      c(post = lm.fit(Xb, mtc$post[idx])$coefficients[j],
        aiq  = lm.fit(Xb, mtc$aiq[idx])$coefficients[j]) }))
    ratio <- rm["est"] / a["est"]; rb <- bs[, 1] / bs[, 2]
    ci_ratio <- quantile(rb, c(.025, .975, .95), na.rm = TRUE)

    rows[[length(rows) + 1]] <- data.frame(
      sample = s, contrast = paste(k, "- Default"), n_arm = n1, n_default = n0,
      est_pp = r["est"], se_pp = r["se"], df = r["df"],
      lo95 = r["est"] - q95 * r["se"], hi95 = r["est"] + q95 * r["se"], lo90 = lo90, hi90 = hi90,
      resid_sd = r["sigma"], raw_sd = raw_sd,
      g_resid = r["est"] / r["sigma"] * Jc, g_raw = r["est"] / raw_sd * Jc,
      min_equiv_bound_pp = dmin, min_equiv_bound_g_resid = dmin / r["sigma"] * Jc,
      min_equiv_bound_g_raw = dmin / raw_sd * Jc,
      bound_g03_pp = bnd["bg03"], tost_p_0.5pp = tost(bnd["b05"]), tost_p_g0.3 = tost(bnd["bg03"]),
      tost_p_own_deficit = tost(bnd["bdef"]),
      ai_deficit_pp = a["est"], ai_deficit_se = a["se"], n_matched = nrow(mtc),
      fullpass_fixed_t = t_fix, fullpass_fixed_p1 = p_fix,
      realized_matched_pp = rm["est"], D_diff_pp = dd["est"], D_diff_se = dd["se"],
      D_diff_lo95 = dd["est"] - qt(.975, dd["df"]) * dd["se"],
      D_diff_hi95 = dd["est"] + qt(.975, dd["df"]) * dd["se"], fullpass_D_p1 = p_D,
      passthrough_ratio = ratio, ratio_lo95 = ci_ratio[1], ratio_hi95 = ci_ratio[2],
      ratio_hi_onesided95 = ci_ratio[3], share_cushioned = 1 - ratio, boot_P_ratio_ge1 = mean(rb >= 1, na.rm = TRUE),
      row.names = NULL)
  }
  res <- do.call(rbind, rows)
  num <- vapply(res, is.numeric, logical(1))
  pr <- res; pr[num] <- lapply(pr[num], function(v) signif(v, 4))
  cat("\n=== (A) realized contrasts and equivalence (pp; HC3; t with residual df) ===\n")
  print(pr[, c("sample", "contrast", "n_arm", "n_default", "est_pp", "se_pp", "df", "lo95", "hi95",
               "lo90", "hi90", "g_resid", "g_raw")], row.names = FALSE)
  cat("\n--- smallest symmetric equivalence bound the 90% CI excludes; TOST p at pre-set bounds ---\n")
  print(pr[, c("sample", "contrast", "min_equiv_bound_pp", "min_equiv_bound_g_resid",
               "min_equiv_bound_g_raw", "bound_g03_pp", "tost_p_0.5pp", "tost_p_g0.3",
               "ai_deficit_pp", "tost_p_own_deficit")], row.names = FALSE)
  cat("\n=== (B) full pass-through, H0: realized delta <= AI-advice deficit (one-sided) ===\n")
  print(pr[, c("sample", "contrast", "ai_deficit_pp", "ai_deficit_se", "est_pp",
               "fullpass_fixed_t", "fullpass_fixed_p1", "n_matched", "realized_matched_pp",
               "D_diff_pp", "D_diff_se", "D_diff_lo95", "D_diff_hi95", "fullpass_D_p1")], row.names = FALSE)
  cat(sprintf("\n--- pass-through ratio (matched sample; stratified bootstrap, B = %d, seed %d) ---\n", B, SEED))
  print(pr[, c("sample", "contrast", "passthrough_ratio", "ratio_lo95", "ratio_hi95",
               "ratio_hi_onesided95", "share_cushioned", "boot_P_ratio_ge1")], row.names = FALSE)
  assign("tost_passthrough_results", res, envir = globalenv())
})
