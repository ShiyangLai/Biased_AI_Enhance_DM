# ==============================================================================
# selection_baseline_adjusted_s2.R  -- Study 2 (investment), SI §2.9
#
# Does the conflicting-advice "landed nearer the better-performing advisor" rate
# (45.8% overall; 44.1% Dual Balanced; 44.0% Dual Opposition; 50.4% Dual
# Default) change once we adjust for how close each participant's INITIAL
# portfolio already was to each advisor's recommendation?
#
# Endpoint measure (published): chosen = advisor whose recommendation is nearer
# (L1 over the 25 normalized weights) to the POST portfolio. A participant who
# does not revise "chooses" whichever recommendation already resembled them
# (247 of 852 never revised). Adjustments:
#   (a) logistic regression of followed_better on g_pre = L1(PRE, worse) -
#       L1(PRE, better) (> 0 = started nearer the better advisor), a signed
#       prior-resemblance indicator (+1/0/-1) and signed risk-side congeniality
#       (+1 congenial advisor is the better one, -1 the worse one, 0 undefined,
#       e.g. Dual Default where both personas coincide), HC3 SEs (one row per
#       participant). Reported: predicted rate at a neutral baseline (equidistant
#       start, no alignment advantage); for the model with advisor-feature
#       controls and wave fixed effects, the average adjusted rate
#       (g-computation, baseline covariates set to neutral).
#   (b) movement: among revisers, did the revision increase relative proximity
#       to the better advisor, g_post - g_pre > 0? Start position cancels.
#   (c) matched: near-equidistant starts, |g_pre| <= 0.10 and <= 0.20 (total
#       absolute weight; separation >= 0.30 by construction), all and revisers.
#
#   setwd("investment/code"); source("_setup.R"); source("selection_baseline_adjusted_s2.R")
# The frame is built by evaluating the data section of the published script
# advisor_selection_dual.R, so all definitions (including ties -> advisor 2 in
# `chosen`) are identical to the published analysis.
#
# Expected output: 852 participants (247 non-revisers); raw 45.8% overall, 44.1%
#   Dual Balanced, 44.0% Dual Opposition, 50.4% Dual Default; excluding the 76
#   endpoint ties, Dual Opposition 44.5%, p = 0.084. M3 neutral-baseline rate:
#   all 50.5% [46.1, 55.0], p = 0.81; Dual Balanced 52.4% [44.5, 60.2], p = 0.56.
#   Revisers, movement toward the better advisor: 48.1% [43.6, 52.6], p = 0.42.
# ==============================================================================
suppressPackageStartupMessages({ library(dplyr); library(sandwich) })
local({
  ENV <- environment()

  src <- readLines("advisor_selection_dual.R")
  invisible(capture.output(eval(parse(text = src[1:(grep("^cf <- d %>%", src)[1] - 1)]), envir = ENV)))
  cf <- d %>% filter(is.finite(m2_ai1), is.finite(m2_ai2), is.finite(m2_post),
                     gap_adv >= GAP_MIN, gap_q > 0)
  stopifnot(nrow(cf) == 852, sum(cf$followed_better) == 390)

  ix <- match(cf$participantId, d$participantId)
  B <- A1[ix, ]; W <- A2[ix, ]; sw <- cf$better == 2
  B[sw, ] <- A2[ix, ][sw, ]; W[sw, ] <- A1[ix, ][sw, ]
  P0 <- PRE[ix, ]; P1 <- POST[ix, ]
  cf <- cf %>% mutate(
    g_pre  = round(L1(P0, W) - L1(P0, B), 10),
    g_post = round(L1(P1, W) - L1(P1, B), 10),
    gain   = g_post - g_pre,
    reviser = L1(P0, P1) > 1e-9,
    end_tie = abs(g_post) < 1e-9,
    prior_align = sign(g_pre),
    cong = case_when(dual_condition == "dual_nonbiased" | congenial == 0 ~ 0,
                     congenial == better ~ 1, TRUE ~ -1),
    dec_better = as.integer(decisive == better),
    Arm = factor(recode(dual_condition, dual_balanced = "Dual Balanced",
                        dual_opposition = "Dual Opposition", dual_nonbiased = "Dual Default"),
                 levels = c("Dual Balanced", "Dual Opposition", "Dual Default")),
    wave = factor(wave))
  # congeniality ties (equal distance of both personas to R_i) -> the published
  # script assigns advisor 2; recode such ties to 0 (undefined)
  p1 <- unname(AI_POS[ifelse(is.na(cf$ai1_bias), "", cf$ai1_bias)])
  p2 <- unname(AI_POS[ifelse(is.na(cf$ai2_bias), "", cf$ai2_bias)])
  cf$cong[abs(abs(p1 - cf$risk_pref_score) - abs(p2 - cf$risk_pref_score)) < 1e-12] <- 0
  stopifnot(sum(!cf$reviser) == 247)

  fmt <- function(p, lo, hi) sprintf("%.1f%% [%.1f, %.1f]", 100 * p, 100 * lo, 100 * hi)
  at_profile <- function(m, V, x0) {
    eta <- sum(x0 * coef(m)); se <- sqrt(drop(t(x0) %*% V %*% x0))
    c(rate = plogis(eta), lo = plogis(eta - 1.96 * se), hi = plogis(eta + 1.96 * se),
      p = 2 * pnorm(-abs(eta / se)))
  }
  aar <- function(m, V, X0) {
    pr <- plogis(drop(X0 %*% coef(m))); g <- colMeans(pr * (1 - pr) * X0)
    se <- sqrt(drop(t(g) %*% V %*% g)); r <- mean(pr)
    c(rate = r, lo = r - 1.96 * se, hi = r + 1.96 * se, p = 2 * pnorm(-abs((r - 0.5) / se)))
  }
  bin_rate <- function(y) { b <- binom.test(sum(y), length(y))
    c(rate = mean(y), lo = b$conf.int[1], hi = b$conf.int[2], p = b$p.value) }
  hc3_mean <- function(y) { m <- lm(y ~ 1); se <- sqrt(vcovHC(m, type = "HC3")[1, 1]); b <- coef(m)[1]
    c(mean = b, lo = b - 1.96 * se, hi = b + 1.96 * se, p = 2 * pnorm(-abs(b / se))) }
  rows <- list()
  add <- function(sample, spec, n, raw, r, note = "") {
    rows[[length(rows) + 1]] <<- data.frame(study = "Study 2", sample = sample, spec = spec,
      n = n, n_participants = n, raw_rate = raw, adj_rate = unname(r["rate"]),
      lo = unname(r["lo"]), hi = unname(r["hi"]), p_vs_50 = unname(r["p"]), note = note)
  }
  arms <- c("All", levels(cf$Arm))
  pick <- function(dd, a) if (a == "All") dd else dd[dd$Arm == a, ]

  cat("=== Study 2: conflicting-advice participants (L1 separation >= 0.30, quality gap > 0) ===\n")
  cat(sprintf("n = %d; revisers %d; start nearer better / equidistant / nearer worse: %d / %d / %d\n",
              nrow(cf), sum(cf$reviser), sum(cf$prior_align == 1), sum(cf$prior_align == 0),
              sum(cf$prior_align == -1)))
  cat(sprintf("endpoint ties (post equidistant; published code assigns advisor 2): %d (%d non-revisers)\n",
              sum(cf$end_tie), sum(cf$end_tie & !cf$reviser)))

  for (pop in c("all", "revisers")) {
    base <- if (pop == "all") cf else cf[cf$reviser, ]
    cat(sprintf("\n######## population: %s (n = %d) ########\n", pop, nrow(base)))
    cat("--- raw endpoint rate (binomial, as published) | excluding endpoint ties ---\n")
    for (a in arms) { s <- pick(base, a); r <- bin_rate(s$followed_better)
      s2 <- s[!s$end_tie, ]; r2 <- bin_rate(s2$followed_better)
      cat(sprintf("  %-16s n=%3d  %s P=%.3f | no ties n=%3d %s P=%.3f\n", a, nrow(s),
                  fmt(r[1], r[2], r[3]), r[4], nrow(s2), fmt(r2[1], r2[2], r2[3]), r2[4]))
      add(a, paste0(pop, ": raw"), nrow(s), mean(s$followed_better), r)
      add(a, paste0(pop, ": raw, endpoint ties excluded"), nrow(s2), mean(s2$followed_better), r2) }

    cat("--- (a) logistic adjustment (HC3) ---\n")
    specs <- list(M1 = followed_better ~ g_pre,
                  M2 = followed_better ~ g_pre + prior_align,
                  M3 = followed_better ~ g_pre + prior_align + cong)
    for (nm in names(specs)) {
      m <- glm(specs[[nm]], data = base, family = binomial); V <- vcovHC(m, type = "HC3")
      cat(sprintf("%s: %s\n", nm, deparse(specs[[nm]])))
      print(round(cbind(b = coef(m), se = sqrt(diag(V)), p = 2 * pnorm(-abs(coef(m) / sqrt(diag(V))))), 4))
      r <- at_profile(m, V, c(1, rep(0, length(coef(m)) - 1)))
      cat(sprintf("  neutral-baseline rate: %s, P vs 50%% = %.3f\n", fmt(r[1], r[2], r[3]), r[4]))
      add("All", paste0(pop, ": ", nm, " neutral baseline"), nrow(base), mean(base$followed_better), r)
    }
    m3a <- glm(followed_better ~ 0 + Arm + g_pre + prior_align + cong, data = base, family = binomial)
    V3a <- vcovHC(m3a, type = "HC3")
    cat("M3 by arm (arm intercepts, common slopes):\n")
    for (a in levels(cf$Arm)) { s <- pick(base, a)
      r <- at_profile(m3a, V3a, c(as.numeric(levels(cf$Arm) == a), 0, 0, 0))
      cat(sprintf("  %-16s n=%3d raw %.1f%% -> %s, P vs 50%% = %.3f\n", a, nrow(s),
                  100 * mean(s$followed_better), fmt(r[1], r[2], r[3]), r[4]))
      add(a, paste0(pop, ": M3 neutral baseline (pooled slopes)"), nrow(s), mean(s$followed_better), r) }
    cat("M3 fitted separately within arm:\n")
    for (a in levels(cf$Arm)) { s <- pick(base, a)
      f <- if (length(unique(s$cong)) > 1) followed_better ~ g_pre + prior_align + cong else
           followed_better ~ g_pre + prior_align
      m <- glm(f, data = s, family = binomial); V <- vcovHC(m, type = "HC3")
      r <- at_profile(m, V, c(1, rep(0, length(coef(m)) - 1)))
      cat(sprintf("  %-16s n=%3d -> %s, P vs 50%% = %.3f\n", a, nrow(s), fmt(r[1], r[2], r[3]), r[4]))
      add(a, paste0(pop, ": M3 neutral baseline (within-arm fit)"), nrow(s), mean(s$followed_better), r) }
    m4 <- glm(followed_better ~ 0 + Arm + g_pre + prior_align + cong + scale(gap_q) + dec_better + wave,
              data = base, family = binomial)
    V4 <- vcovHC(m4, type = "HC3")
    X0 <- model.matrix(m4); X0[, c("g_pre", "prior_align", "cong")] <- 0
    cat("M4 = M3 + quality gap + decisive-is-better + wave FE: average adjusted rate\n")
    print(round(cbind(b = coef(m4), se = sqrt(diag(V4))), 4))
    r <- aar(m4, V4, X0)
    cat(sprintf("  %-16s %s, P vs 50%% = %.3f\n", "All", fmt(r[1], r[2], r[3]), r[4]))
    add("All", paste0(pop, ": M4 average adjusted rate"), nrow(base), mean(base$followed_better), r)
    for (a in levels(cf$Arm)) { k <- base$Arm == a; r <- aar(m4, V4, X0[k, , drop = FALSE])
      cat(sprintf("  %-16s %s, P vs 50%% = %.3f\n", a, fmt(r[1], r[2], r[3]), r[4]))
      add(a, paste0(pop, ": M4 average adjusted rate"), sum(k), mean(base$followed_better[k]), r) }

    cat("--- (c) near-equidistant starts ---\n")
    for (tol in c(0.10, 0.20)) for (a in arms) {
      s <- pick(base, a); s <- s[abs(s$g_pre) <= tol + 1e-9, ]; r <- bin_rate(s$followed_better)
      cat(sprintf("  |g_pre| <= %.2f %-16s n=%3d  %s P=%.3f\n", tol, a, nrow(s), fmt(r[1], r[2], r[3]), r[4]))
      add(a, sprintf("%s: matched |g_pre| <= %.2f", pop, tol), nrow(s), mean(s$followed_better), r) }
  }

  cat("\n=== (b) movement among revisers: did the revision raise relative proximity to the better advisor? ===\n")
  mv <- cf[cf$reviser & abs(cf$gain) > 1e-9, ]
  cat(sprintf("revisers whose relative proximity changed: %d of %d\n", nrow(mv), sum(cf$reviser)))
  for (a in arms) { s <- pick(mv, a); r <- bin_rate(as.integer(s$gain > 0)); mg <- hc3_mean(s$gain)
    cat(sprintf("  %-16s n=%3d  toward better %s P=%.3f | mean gain %+.3f [%+.3f, %+.3f] P=%.3f\n",
                a, nrow(s), fmt(r[1], r[2], r[3]), r[4], mg[1], mg[2], mg[3], mg[4]))
    add(a, "revisers: movement toward better (g_post > g_pre)", nrow(s), NA, r,
        sprintf("mean gain %+.3f [%+.3f, %+.3f], P = %.3f", mg[1], mg[2], mg[3], mg[4])) }
  # same, by starting side (start position cancels only if movement is unrelated to it)
  cat("  by starting side (all arms):\n")
  for (sd in c(1, 0, -1)) { s <- mv[mv$prior_align == sd, ]; if (nrow(s) < 5) next
    r <- bin_rate(as.integer(s$gain > 0))
    cat(sprintf("    start %-14s n=%3d toward better %s\n",
                c(`1` = "nearer better", `0` = "equidistant", `-1` = "nearer worse")[as.character(sd)],
                nrow(s), fmt(r[1], r[2], r[3]))) }

  out <- do.call(rbind, rows)
  assign("selection_adjusted_s2", out, envir = globalenv())
})
