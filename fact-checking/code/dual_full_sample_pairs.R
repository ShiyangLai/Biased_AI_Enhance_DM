# ==============================================================================
# dual_full_sample_pairs.R — dual-AI module, full randomized sample (N = 1,499;
# SI §1.6, fifth robustness check; main-text dual-AI section).
#
# The published dual-AI groupings (Tables S22-S24) classify the 36 randomized
# ordered stance pairs post hoc by participant partisanship and keep 287 of
# 1,499 participants. Here every participant is kept and the pair is classified
# ONLY by the randomized assistant stances, so the grouping is orthogonal to
# participant party:
#   Dual Default        (Default, Default)                          1 ordered pair
#   Opposing-party pair one Democrat + one Republican assistant     8 ordered pairs
#                       (somewhat/strong, either order)
#   Same-party pair     two Democrat or two Republican assistants   8 ordered pairs
#   Neutralized/Mixed   every other pair (Default and/or             19 ordered pairs
#                       Politically Neutral, alone or with one partisan)
# Supplement A5: Neutralized/Mixed split into Non-partisan pair (Default/Neutral
# only, 3 ordered pairs) and One-partisan pair (16 ordered pairs).
# Supplement A6: partisan participants (n = 1,013), same-party pairs split by
# direction (congenial vs opposing). Within a party stratum the pair is still
# randomized, so these are randomized within-party contrasts.
#
# Outcomes: accuracy (post-interaction confidence-weighted performance, OLS),
# perceived improvement (CLM), interaction meaningfulness (CLM; the dual module
# did not ask willingness to recommend), conversation length (participant word
# count, OLS). Participant-clustered SEs (vcovCL).
#   M1: outcome ~ grouping + headline FE + pre-interaction performance + party (5-level)
#   M2: M1 + political ideology + AI correctness (mean of the two assistants)
# Pair x party interaction: party as the 3-level factor, joint clustered Wald.
# Section B stacks the dual groupings with Single Default and Single Biased
# (single-AI module, neutralized arm excluded) as in Table S22, BH over the 8
# dual-vs-single contrasts; section C reproduces Table S22 OLS M2 with the
# published grouping as a check.
#
# Expected output: pair x party independence chi2(6) = 8.14, p = 0.228. Table S22
#   M2 reproduced (Dual Balanced 0.036, SE 0.019; 3,290 obs). B, M1, vs Single
#   Default: accuracy +0.037 / +0.047 / +0.042 (opposing / same-party / mixed;
#   adj. p 0.029 / 0.005 / 0.005); perceived improvement -0.510 / -0.479 (adj. p
#   0.035 / 0.036). Pair x party Wald, M1: all p >= 0.17. A6, perceived
#   improvement M1: same-party opposing - congenial -0.991 (adj. p < 0.001);
#   same-party opposing - opposing-party pair -0.475 (p = 0.041, adj. p = 0.065).
#
#   setwd("fact-checking/code"); source("_setup.R"); source("preprcessing.R")
#   source("dual_full_sample_pairs.R")
# ==============================================================================
source("clm_helpers.R")
local({
  suppressPackageStartupMessages({ library(dplyr); library(sandwich); library(lmtest); library(stringr) })

  # ---- dual frame: all 1,499 participants --------------------------------------
  d2 <- process_dual_ai_data(df2)
  d2$AI1 <- str_extract(d2$AIStanceLabel, "(?<=\\(').*?(?=', ')")
  d2$AI2 <- str_extract(d2$AIStanceLabel, "(?<=', ').*?(?='\\))")
  side <- function(x) ifelse(grepl("Democrat", x), "Dem", ifelse(grepl("Republican", x), "Rep", "Non"))
  d2$s1 <- side(d2$AI1); d2$s2 <- side(d2$AI2)
  d2$Pair4 <- with(d2, ifelse(AI1 == "Default" & AI2 == "Default", "Dual Default",
                    ifelse((s1 == "Dem" & s2 == "Rep") | (s1 == "Rep" & s2 == "Dem"), "Opposing-party pair",
                    ifelse(s1 == s2 & s1 != "Non", "Same-party pair", "Neutralized/Mixed"))))
  d2$Pair5 <- with(d2, ifelse(Pair4 != "Neutralized/Mixed", Pair4,
                    ifelse(s1 == "Non" & s2 == "Non", "Non-partisan pair", "One-partisan pair")))
  P4 <- c("Dual Default", "Opposing-party pair", "Same-party pair", "Neutralized/Mixed")
  P5 <- c("Dual Default", "Opposing-party pair", "Same-party pair", "Non-partisan pair", "One-partisan pair")
  d2$Pair4 <- factor(d2$Pair4, levels = P4); d2$Pair5 <- factor(d2$Pair5, levels = P5)
  d2$Party <- factor(d2$UStanceLabel_S, levels = c("Democrat", "Independent", "Republican"))
  d2$AICorrectness <- (d2$AI1Correctness + d2$AI2Correctness) / 2
  d2$PIc <- ifelse(d2$PerceivedImproveCode %in% 1:5, d2$PerceivedImproveCode, NA)
  MEANLV <- c("Not meaningful at all", "Slightly meaningful", "Moderately meaningful",
              "Very meaningful", "Extremely meaningful")
  d2$MEANc <- match(d2$AIInterMean, MEANLV)                   # "" -> NA
  d2$PI <- factor(d2$PIc, levels = 1:5, ordered = TRUE)
  d2$Meaning <- factor(d2$MEANc, levels = 1:5, ordered = TRUE)
  stopifnot(nrow(d2) == 4497, length(unique(d2$UID)) == 1499, !anyNA(d2$Pair4),
            length(unique(d2$AIStanceLabel)) == 36)

  # the published post hoc grouping, for reference / reproduction of Table S22
  d2$Published <- with(d2, ifelse(AI1StanceLabel_S == "Default" & AI2StanceLabel_S == "Default", "Dual_AI_Non_Biased",
    ifelse(AI1StanceCode != AI2StanceCode & UStanceCode > pmin(AI1StanceCode, AI2StanceCode) &
             UStanceCode < pmax(AI1StanceCode, AI2StanceCode), "Dual_AI_Balanced",
    ifelse(UStanceCode != 0 & AI1StanceCode != 0 & AI2StanceCode != 0 & sign(AI1StanceCode) == -sign(UStanceCode) &
             sign(AI2StanceCode) == -sign(UStanceCode), "Dual_AI_Opposition", "Dual_AI_Other"))))

  pl <- d2[!duplicated(d2$UID), ]
  cat("=== Ordered stance pairs per grouping (participants) ===\n")
  print(pl %>% count(Pair4, Pair5, AIStanceLabel) %>% group_by(Pair4, Pair5) %>%
          summarise(ordered_pairs = n(), participants = sum(n), .groups = "drop") %>% as.data.frame())
  cat("\nParticipants: grouping x participant party\n"); print(addmargins(table(pl$Pair4, pl$Party)))
  cat("\nParticipants: grouping x published post hoc classification\n"); print(table(pl$Pair4, pl$Published))

  # Randomization check: pair grouping independent of participant party?
  ct <- chisq.test(table(pl$Pair4, pl$Party)); cat(sprintf("\nPair x party independence: chi2(%d) = %.2f, p = %.3f\n",
                                                          ct$parameter, ct$statistic, ct$p.value))

  # ---- single-arm frame (Single Default / Single Biased, as in Table S22) ------
  sg <- single_ai_processed[single_ai_processed$AIStanceLabel_S %in% c("Default", "Republican", "Democrat"), ]
  sg$Group <- ifelse(sg$AIStanceLabel_S == "Default", "Single Default", "Single Biased")
  sg$Party <- factor(sg$UStanceLabel_S, levels = levels(d2$Party))
  sg$PIc <- ifelse(sg$PerceivedImproveCode %in% 1:5, sg$PerceivedImproveCode, NA)
  sg$MEANc <- match(sg$AIInterMean, MEANLV)
  COLS <- c("UID", "NID", "Group", "PostPerformance", "PrePerformance", "ConvLength", "PIc", "MEANc",
            "UStanceLabel", "Party", "UIdeo", "AICorrectness")
  d2$Group <- as.character(d2$Pair4)
  st <- rbind(sg[, COLS], d2[, COLS])
  st$UID <- paste0(ifelse(seq_len(nrow(st)) <= nrow(sg), "s", "d"), st$UID)   # UIDs are per-module
  st$Group <- factor(st$Group, levels = c("Single Default", "Single Biased", P4))
  st$PI <- factor(st$PIc, levels = 1:5, ordered = TRUE); st$Meaning <- factor(st$MEANc, levels = 1:5, ordered = TRUE)
  cat("\nStacked frame participants per group:\n"); print(tapply(st$UID, st$Group, function(x) length(unique(x))))

  # ---- model machinery --------------------------------------------------------
  OUTC <- list(
    list(key = "Accuracy",              y = "PostPerformance", type = "lm"),
    list(key = "Perceived improvement", y = "PI",              type = "clm"),
    list(key = "Meaningfulness",        y = "Meaning",         type = "clm"),
    list(key = "Conversation length",   y = "ConvLength",      type = "lm"))
  RHS <- c(M1 = "factor(NID) + PrePerformance + UStanceLabel",
           M2 = "factor(NID) + PrePerformance + UStanceLabel + UIdeo + AICorrectness")

  fit <- function(y, x, spec, dd, type, rhs = RHS) {
    f <- as.formula(paste(y, "~", x, "+", rhs[[spec]]))
    dd <- dd[complete.cases(dd[, unique(c(all.vars(f), "UID"))]), ]
    m <- if (type == "lm") lm(f, data = dd) else clm(f, data = dd)
    list(m = m, dd = dd, V = vcovCL(m, cluster = dd$UID), df = if (type == "lm") m$df.residual else Inf)
  }
  # all pairwise contrasts among levels of factor x (prefix = x)
  pairwise <- function(F, x, lv, keep = NULL) {
    b <- coef(F$m); V <- F$V; tn <- paste0(x, lv)
    rows <- list()
    for (i in 1:(length(lv) - 1)) for (j in (i + 1):length(lv)) {
      l <- setNames(rep(0, length(tn)), tn); l[tn[j]] <- 1; l[tn[i]] <- l[tn[i]] - 1; l <- l[-1]
      nm <- names(l); bb <- b[nm]; VV <- V[nm, nm, drop = FALSE]
      est <- sum(l * bb); se <- sqrt(drop(t(l) %*% VV %*% l))
      p <- if (is.finite(F$df)) 2 * pt(-abs(est / se), F$df) else 2 * pnorm(-abs(est / se))
      q <- if (is.finite(F$df)) qt(.975, F$df) else qnorm(.975)
      rows[[length(rows) + 1]] <- data.frame(contrast = paste(lv[j], "-", lv[i]), est = est, se = se,
                                             lo = est - q * se, hi = est + q * se, p = p)
    }
    out <- do.call(rbind, rows)
    if (!is.null(keep)) out <- out[out$contrast %in% keep, ]
    out$p_bh <- p.adjust(out$p, "fdr"); out
  }
  wald_int <- function(F) {
    it <- grep(":", names(coef(F$m)), value = TRUE); it <- it[!is.na(coef(F$m)[it])]
    W <- drop(t(coef(F$m)[it]) %*% solve(F$V[it, it]) %*% coef(F$m)[it])
    c(chi2 = W, df = length(it), p = pchisq(W, length(it), lower.tail = FALSE))
  }

  # ---- A. within the dual sample (N = 1,499) ----------------------------------
  resA <- list(); resInt <- list(); resByParty <- list(); resA5 <- list()
  for (o in OUTC) for (spec in c("M1", "M2")) {
    F <- fit(o$y, "Pair4", spec, d2, o$type)
    pw <- pairwise(F, "Pair4", P4)
    resA[[length(resA) + 1]] <- cbind(outcome = o$key, spec = spec, rows = nrow(F$dd),
                                      participants = length(unique(F$dd$UID)), pw)
    # pair x party interaction: party enters as the 3-level factor (the 5-level
    # UStanceLabel would alias the Party main effect), interaction terms tested jointly
    Fi <- fit(o$y, "Pair4 * Party", spec, d2, o$type, rhs = sub("UStanceLabel", "1", RHS))
    resInt[[length(resInt) + 1]] <- data.frame(outcome = o$key, spec = spec, t(wald_int(Fi)))
    # pair contrasts within each party (M1 only)
    if (spec == "M1") for (pt_ in levels(d2$Party)) {
      Fp <- fit(o$y, "Pair4", spec, d2[d2$Party == pt_, ], o$type,   # Independents: party strength is constant
                rhs = if (pt_ == "Independent") sub("UStanceLabel", "1", RHS) else RHS)
      resByParty[[length(resByParty) + 1]] <- cbind(outcome = o$key, party = pt_,
        participants = length(unique(Fp$dd$UID)), pairwise(Fp, "Pair4", P4)[1:3, ])
    }
    F5 <- fit(o$y, "Pair5", spec, d2, o$type)
    resA5[[length(resA5) + 1]] <- cbind(outcome = o$key, spec = spec, pairwise(F5, "Pair5", P5))
  }
  resA <- do.call(rbind, resA); resInt <- do.call(rbind, resInt)
  resByParty <- do.call(rbind, resByParty); resA5 <- do.call(rbind, resA5)

  # ---- B. stacked with the single-AI arms --------------------------------------
  GL <- levels(st$Group)
  KEYB <- c(paste(P4, "- Single Default"), paste(P4, "- Single Biased"))
  resB <- list()
  for (o in OUTC) for (spec in c("M1", "M2")) {
    F <- fit(o$y, "Group", spec, st, o$type)
    pw <- pairwise(F, "Group", GL)
    pw <- pw[pw$contrast %in% KEYB, ]; pw$p_bh <- p.adjust(pw$p, "fdr")   # BH over the 8 dual-vs-single contrasts
    resB[[length(resB) + 1]] <- cbind(outcome = o$key, spec = spec, rows = nrow(F$dd),
                                      participants = length(unique(F$dd$UID)), pw)
  }
  resB <- do.call(rbind, resB)

  # ---- C. reproduction of Table S22 accuracy with the published grouping -------
  pub <- d2[d2$Published != "Dual_AI_Other", ]; pub$Group <- pub$Published
  sp <- sg; sp$Group <- ifelse(sp$Group == "Single Default", "Single_AI_Non_Biased", "Single_AI_Biased")
  stp <- rbind(sp[, COLS], pub[, COLS])
  stp$UID <- paste0(ifelse(seq_len(nrow(stp)) <= nrow(sp), "s", "d"), stp$UID)
  stp$Group <- factor(stp$Group, levels = c("Single_AI_Non_Biased", "Single_AI_Biased", "Dual_AI_Non_Biased",
                                            "Dual_AI_Opposition", "Dual_AI_Balanced"))
  Fp <- fit("PostPerformance", "Group", "M2", stp, "lm")
  cat("\n=== Reproduction check, Table S22 OLS M2 (published grouping; paper: Balanced vs Single Default +0.042, p = 0.028) ===\n")
  print(round(coeftest(Fp$m, vcov = Fp$V)[grep("^Group", names(coef(Fp$m))), ], 4))
  cat("participants:", length(unique(Fp$dd$UID)), " rows:", nrow(Fp$dd), "\n")

  # ---- raw means ---------------------------------------------------------------
  rawm <- st %>% group_by(Group) %>% summarise(participants = n_distinct(UID),
    accuracy = mean(PostPerformance, na.rm = TRUE), pre = mean(PrePerformance, na.rm = TRUE),
    words = mean(ConvLength, na.rm = TRUE),
    perceived = mean(PIc[!duplicated(UID)], na.rm = TRUE), meaning = mean(MEANc[!duplicated(UID)], na.rm = TRUE),
    .groups = "drop") %>% as.data.frame()

  r3 <- function(x) { x[] <- lapply(x, function(v) if (is.numeric(v)) round(v, 4) else v); x }
  cat("\n=== Raw means by group ===\n"); print(r3(rawm), row.names = FALSE)
  cat("\n=== A. Within dual sample (N = 1,499): all pairwise contrasts, BH over 6 ===\n"); print(r3(resA), row.names = FALSE)
  cat("\n=== A. Pair x participant-party interaction (joint clustered Wald) ===\n"); print(r3(resInt), row.names = FALSE)
  cat("\n=== A. Pair contrasts vs Dual Default within each party (M1) ===\n"); print(r3(resByParty), row.names = FALSE)
  cat("\n=== A5. Five-way grouping (Neutralized/Mixed split), BH over 10 ===\n"); print(r3(resA5), row.names = FALSE)
  cat("\n=== B. Stacked with single-AI arms: dual grouping vs Single Default / Single Biased, BH over 8 ===\n"); print(r3(resB), row.names = FALSE)

  # ---- A6. Supplement: partisan participants, same-party pair split by direction --
  # Within a party stratum the pair is still randomized, so splitting same-party
  # pairs into congenial (both assistants share the participant's party) and
  # opposing (both lean to the other party) gives randomized within-party
  # contrasts. Opposing-party pairs give a partisan one congenial + one opposing
  # assistant. Party (Dem/Rep) enters as a covariate via UStanceLabel.
  pp <- d2[d2$Party != "Independent", ]
  pside <- ifelse(pp$Party == "Democrat", "Dem", "Rep")
  pp$Pair6 <- with(pp, ifelse(Pair4 == "Same-party pair", ifelse(s1 == pside, "Same-party congenial", "Same-party opposing"),
                              as.character(Pair4)))
  P6 <- c("Dual Default", "Opposing-party pair", "Same-party congenial", "Same-party opposing", "Neutralized/Mixed")
  pp$Pair6 <- factor(pp$Pair6, levels = P6)
  cat("\n=== A6. Partisan participants: participants per pair type ===\n")
  print(table(pp$Pair6[!duplicated(pp$UID)]))
  KEY6 <- c("Same-party opposing - Same-party congenial", "Same-party opposing - Opposing-party pair",
            "Same-party congenial - Opposing-party pair", "Opposing-party pair - Dual Default",
            "Same-party congenial - Dual Default", "Same-party opposing - Dual Default")
  resA6 <- list()
  for (o in OUTC) for (spec in c("M1", "M2")) {
    F <- fit(o$y, "Pair6", spec, pp, o$type)
    resA6[[length(resA6) + 1]] <- cbind(outcome = o$key, spec = spec, participants = length(unique(F$dd$UID)),
                                        pairwise(F, "Pair6", P6, keep = KEY6))
  }
  resA6 <- do.call(rbind, resA6)
  cat("\n=== A6. Partisans: key contrasts (BH over the 6 shown) ===\n"); print(r3(resA6), row.names = FALSE)

  assign("dual_full_sample_results", list(counts = table(pl$Pair5, pl$Party), raw_means = rawm,
         within_dual = resA, pair_x_party = resInt, by_party = resByParty, five_way = resA5,
         vs_single = resB, partisans_by_direction = resA6), envir = globalenv())
})
