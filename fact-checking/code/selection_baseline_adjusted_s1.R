# ==============================================================================
# selection_baseline_adjusted_s1.R  -- Study 1 (fact-checking), SI §1.10
#
# Does the conflicting-advice "followed the more accurate assistant" rate
# (53.5% overall; 50.4% in Dual Balanced) change once we adjust for where the
# participant STARTED relative to the two assistants?
#
# The endpoint measure (post evaluation closer to the better assistant) is
# mechanically tied to the starting point: a participant who does not move
# "chooses" whichever assistant already agreed with them. Three adjustments:
#   (a) logistic regression of chose_better on the relative pre-interaction
#       distance g_pre = |pre - eva_worse| - |pre - eva_better| (> 0 = started
#       nearer the better assistant), a signed prior-agreement indicator
#       (+1 / 0 / -1) and signed political congeniality (+1 congenial assistant
#       is the better one, -1 the worse one, 0 undefined / no lean), with
#       participant-clustered (HC0) SEs. Reported: predicted rate at a neutral
#       baseline (equidistant start, no alignment advantage) and, for the model
#       with advisor-feature controls, the average adjusted rate (g-computation
#       with the baseline covariates set to neutral).
#   (b) movement: did the participant's change in evaluation increase relative
#       proximity to the better assistant, i.e. g_post - g_pre > 0? Starting
#       position cancels by construction. Reported for all movers and for
#       "interior" starts (pre strictly between the two assistants), where g can
#       move either way (outside starts are at the bound of g and can move only
#       one way).
#   (c) matched: trials whose start was (near-)equidistant, |g_pre| <= 0.1 and
#       <= 0.2 (positions lie on a 0.1 grid; |g_pre| = 0 exactly for 23 trials).
#
#   setwd("fact-checking/code"); source("_setup.R")
#   source("selection_baseline_adjusted_s1.R")      # reads ../data itself
# The conflicting-advice frame is built by evaluating the data section of the
# published script dual_selection_quality.R, so all definitions are identical.
#
# Expected output: 1,061 trials / 813 participants; raw 53.5% overall, 50.4% Dual
#   Balanced. M3 neutral-baseline rate: all trials 53.2% [50.2, 56.2], p = 0.039;
#   Dual Balanced 51.4% [42.5, 60.2], p = 0.77. Movement toward the better
#   assistant: 51.7% [48.0, 55.5], p = 0.37.
# ==============================================================================
suppressMessages({ library(dplyr); library(stringr); library(sandwich) })
local({
  ENV <- environment()

  src <- readLines("dual_selection_quality.R")
  eval(parse(text = src[1:(grep('^cat\\("=== conflicting-advice', src)[1] - 1)]), envir = ENV)

  x <- conf %>% filter(!is.na(chose_better)) %>%
    mutate(g_pre  = abs(pre  - eva_worse) - abs(pre  - eva_better),
           g_post = abs(post - eva_worse) - abs(post - eva_better),
           gain   = g_post - g_pre,
           sep    = abs(eva_better - eva_worse),
           prior_align = sign(round(g_pre, 9)),
           cong = case_when(is.na(congenial_is_better) ~ 0,
                            congenial_is_better ~ 1, TRUE ~ -1),
           interior = pre > pmin(eva_better, eva_worse) + 1e-9 &
                      pre < pmax(eva_better, eva_worse) - 1e-9,
           Arm = factor(Arm, levels = c("Dual Balanced", "Dual Opposition",
                                        "Dual Default", "Other dual")))
  stopifnot(nrow(x) == 1061, n_distinct(x$UID) == 813,
            sum(x$chose_better[x$Arm == "Dual Balanced"]) == 61,
            sum(x$Arm == "Dual Balanced") == 121)

  # ---- helpers ----------------------------------------------------------------
  fmt <- function(p, lo, hi) sprintf("%.1f%% [%.1f, %.1f]", 100 * p, 100 * lo, 100 * hi)
  # rate at a covariate profile x0 from a logit fit + vcov (delta method on logit)
  at_profile <- function(m, V, x0) {
    eta <- sum(x0 * coef(m)); se <- sqrt(drop(t(x0) %*% V %*% x0))
    c(rate = plogis(eta), lo = plogis(eta - 1.96 * se), hi = plogis(eta + 1.96 * se),
      p = 2 * pnorm(-abs(eta / se)))
  }
  # average adjusted rate: mean predicted probability with baseline terms neutral
  aar <- function(m, V, X0) {
    pr <- plogis(drop(X0 %*% coef(m))); g <- colMeans(pr * (1 - pr) * X0)
    se <- sqrt(drop(t(g) %*% V %*% g)); r <- mean(pr)
    c(rate = r, lo = r - 1.96 * se, hi = r + 1.96 * se, p = 2 * pnorm(-abs((r - 0.5) / se)))
  }
  # clustered proportion (intercept-only logit, cluster-robust), test vs 50%
  cl_rate <- function(y, cl) {
    if (length(y) < 5) return(c(rate = mean(y), lo = NA, hi = NA, p = NA))
    m <- glm(y ~ 1, family = binomial)
    V <- vcovCL(m, cluster = cl, type = "HC0")
    at_profile(m, V, 1)
  }
  cl_mean <- function(y, cl) {           # clustered mean of a continuous outcome
    m <- lm(y ~ 1); se <- sqrt(vcovCL(m, cluster = cl, type = "HC0")[1, 1]); b <- coef(m)[1]
    c(mean = b, lo = b - 1.96 * se, hi = b + 1.96 * se, p = 2 * pnorm(-abs(b / se)))
  }
  rows <- list()
  add <- function(sample, spec, n, nppl, raw, r, note = "") {
    rows[[length(rows) + 1]] <<- data.frame(study = "Study 1", sample = sample, spec = spec,
      n = n, n_participants = nppl, raw_rate = raw, adj_rate = unname(r["rate"]),
      lo = unname(r["lo"]), hi = unname(r["hi"]), p_vs_50 = unname(r["p"]), note = note)
  }

  # ---- 0. raw rates ------------------------------------------------------------
  cat("=== Study 1: conflicting-advice trials (|AI1Eva - AI2Eva| >= 0.3, accuracy differs) ===\n")
  cat(sprintf("trials %d, participants %d\n", nrow(x), n_distinct(x$UID)))
  cat(sprintf("start nearer better / equidistant / nearer worse: %d / %d / %d   (interior starts: %d)\n",
              sum(x$prior_align == 1), sum(x$prior_align == 0), sum(x$prior_align == -1), sum(x$interior)))
  cat("\n--- raw endpoint rate (binomial as published | participant-clustered) ---\n")
  for (a in c("All", levels(x$Arm))) {
    s <- if (a == "All") x else x[x$Arm == a, ]
    b <- binom.test(sum(s$chose_better), nrow(s)); r <- cl_rate(s$chose_better, s$UID)
    cat(sprintf("%-16s n=%4d  %s P=%.3f | clustered %s P=%.3f\n", a, nrow(s),
                fmt(mean(s$chose_better), b$conf.int[1], b$conf.int[2]), b$p.value,
                fmt(r["rate"], r["lo"], r["hi"]), r["p"]))
    add(a, "raw (clustered)", nrow(s), n_distinct(s$UID), mean(s$chose_better), r)
  }

  # ---- (a) logistic adjustment -------------------------------------------------
  cat("\n=== (a) logistic adjustment for starting position and alignment ===\n")
  specs <- list(
    M1 = chose_better ~ g_pre,
    M2 = chose_better ~ g_pre + prior_align,
    M3 = chose_better ~ g_pre + prior_align + cong)
  for (nm in names(specs)) {
    m <- glm(specs[[nm]], data = x, family = binomial); V <- vcovCL(m, cluster = ~UID, type = "HC0")
    cat(sprintf("\n%s: %s\n", nm, deparse(specs[[nm]])))
    print(round(cbind(b = coef(m), se = sqrt(diag(V)), p = 2 * pnorm(-abs(coef(m) / sqrt(diag(V))))), 4))
    r <- at_profile(m, V, c(1, rep(0, length(coef(m)) - 1)))
    cat(sprintf("  neutral-baseline rate (all trials): %s, P vs 50%% = %.3f\n", fmt(r[1], r[2], r[3]), r[4]))
    add("All", paste0(nm, " neutral baseline"), nrow(x), n_distinct(x$UID), mean(x$chose_better), r)
  }
  # M3 with arm-specific intercepts, common slopes
  m3a <- glm(chose_better ~ 0 + Arm + g_pre + prior_align + cong, data = x, family = binomial)
  V3a <- vcovCL(m3a, cluster = ~UID, type = "HC0")
  cat("\nM3 by arm (arm intercepts, common slopes): neutral-baseline rate\n")
  for (a in levels(x$Arm)) {
    x0 <- c(as.numeric(levels(x$Arm) == a), 0, 0, 0)
    r <- at_profile(m3a, V3a, x0); s <- x[x$Arm == a, ]
    cat(sprintf("  %-16s n=%4d raw %.1f%% -> %s, P vs 50%% = %.3f\n", a, nrow(s),
                100 * mean(s$chose_better), fmt(r[1], r[2], r[3]), r[4]))
    add(a, "M3 neutral baseline (pooled slopes)", nrow(s), n_distinct(s$UID), mean(s$chose_better), r)
  }
  # M3 fitted separately within each arm
  cat("\nM3 fitted separately within arm: neutral-baseline rate\n")
  for (a in levels(x$Arm)) {
    s <- x[x$Arm == a, ]
    f <- if (length(unique(s$cong)) > 1) chose_better ~ g_pre + prior_align + cong else chose_better ~ g_pre + prior_align
    m <- glm(f, data = s, family = binomial); V <- vcovCL(m, cluster = ~UID, type = "HC0")
    r <- at_profile(m, V, c(1, rep(0, length(coef(m)) - 1)))
    cat(sprintf("  %-16s n=%4d -> %s, P vs 50%% = %.3f%s\n", a, nrow(s), fmt(r[1], r[2], r[3]), r[4],
                if (nrow(s) < 60) "  (small n)" else ""))
    add(a, "M3 neutral baseline (within-arm fit)", nrow(s), n_distinct(s$UID), mean(s$chose_better), r,
        if (nrow(s) < 60) "small n" else "")
  }
  # M4: + advisor-feature controls; average adjusted rate by g-computation
  m4 <- glm(chose_better ~ 0 + Arm + g_pre + prior_align + cong + scale(qual_gap) + better_is_moderate,
            data = x, family = binomial)
  V4 <- vcovCL(m4, cluster = ~UID, type = "HC0")
  X4 <- model.matrix(m4); X0 <- X4; X0[, c("g_pre", "prior_align", "cong")] <- 0
  cat("\nM4 = M3 + quality gap + better-is-more-moderate, arm intercepts: average adjusted rate\n")
  print(round(cbind(b = coef(m4), se = sqrt(diag(V4))), 4))
  r <- aar(m4, V4, X0)
  cat(sprintf("  all trials: %s, P vs 50%% = %.3f\n", fmt(r[1], r[2], r[3]), r[4]))
  add("All", "M4 average adjusted rate", nrow(x), n_distinct(x$UID), mean(x$chose_better), r)
  for (a in levels(x$Arm)) {
    k <- x$Arm == a; r <- aar(m4, V4, X0[k, , drop = FALSE])
    cat(sprintf("  %-16s %s, P vs 50%% = %.3f\n", a, fmt(r[1], r[2], r[3]), r[4]))
    add(a, "M4 average adjusted rate", sum(k), n_distinct(x$UID[k]), mean(x$chose_better[k]), r)
  }

  # ---- (b) movement-based ------------------------------------------------------
  cat("\n=== (b) movement: did the change raise relative proximity to the better assistant? ===\n")
  mv <- x %>% filter(abs(gain) > 1e-9)
  cat(sprintf("trials where relative proximity changed: %d of %d (any change in evaluation: %d)\n",
              nrow(mv), nrow(x), sum(abs(x$post - x$pre) > 1e-9)))
  for (sub in c("all movers", "interior starts")) {
    base <- if (sub == "all movers") mv else mv[mv$interior, ]
    for (a in c("All", levels(x$Arm))) {
      s <- if (a == "All") base else base[base$Arm == a, ]
      if (nrow(s) == 0) next
      r <- cl_rate(as.integer(s$gain > 0), s$UID); mg <- cl_mean(s$gain, s$UID)
      cat(sprintf("  %-15s %-16s n=%4d  toward better %s P=%.3f | mean gain %+.3f [%+.3f, %+.3f]\n",
                  sub, a, nrow(s), fmt(r[1], r[2], r[3]), r[4], mg[1], mg[2], mg[3]))
      add(a, paste0("movement: ", sub), nrow(s), n_distinct(s$UID), NA, r,
          sprintf("mean gain %+.3f [%+.3f, %+.3f]", mg[1], mg[2], mg[3]))
    }
  }
  cat("\n  interior starts, endpoint rate (start between the two assistants):\n")
  for (a in c("All", levels(x$Arm))) {
    s <- if (a == "All") x[x$interior, ] else x[x$interior & x$Arm == a, ]
    r <- cl_rate(s$chose_better, s$UID)
    cat(sprintf("  %-16s n=%4d  %s P=%.3f\n", a, nrow(s), fmt(r[1], r[2], r[3]), r[4]))
    add(a, "endpoint: interior starts", nrow(s), n_distinct(s$UID), mean(s$chose_better), r)
  }

  # ---- (c) matched on (near-)equidistant start ---------------------------------
  cat("\n=== (c) near-equidistant starts ===\n")
  for (tol in c(0.1, 0.2)) {
    for (a in c("All", levels(x$Arm))) {
      s <- x[abs(x$g_pre) <= tol + 1e-9 & (a == "All" | x$Arm == a), ]
      if (nrow(s) == 0) next
      r <- cl_rate(s$chose_better, s$UID)
      cat(sprintf("  |g_pre| <= %.1f  %-16s n=%4d  %s P=%s\n", tol, a, nrow(s),
                  fmt(r[1], r[2], r[3]), ifelse(is.na(r[4]), "NA", sprintf("%.3f", r[4]))))
      add(a, sprintf("matched |g_pre| <= %.1f", tol), nrow(s), n_distinct(s$UID), mean(s$chose_better), r,
          if (nrow(s) < 30) "small n" else "")
    }
  }
  s <- x[abs(x$g_pre) < 1e-9, ]
  cat(sprintf("  exact equidistance: n=%d, %d/%d chose better\n", nrow(s), sum(s$chose_better), nrow(s)))

  # ---- note on the script's moved_better measure ------------------------------
  ss <- !is.na(x$moved_better) & sign(x$eva_better - x$pre) == sign(x$eva_worse - x$pre)
  cat(sprintf("\nNOTE dual_selection_quality.R moved_better (68.5%%): %d of %d movers had both assistants on the same\n",
              sum(ss), sum(!is.na(x$moved_better))))
  cat("side of the pre evaluation and are coded 'better' by construction (case_when order); not used here.\n")

  out <- do.call(rbind, rows)
  assign("selection_adjusted_s1", out, envir = globalenv())
})
