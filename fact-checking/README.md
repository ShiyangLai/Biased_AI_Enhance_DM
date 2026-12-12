# Experiment 1 — Fact-checking

Materials to reproduce the fact-checking study: two randomised experiments in
which participants judged the veracity of news headlines before and after
consulting one or two LLM assistants whose political stance was experimentally
manipulated.

| | Study 1 (single assistant) | Study 2 (dual assistants) |
|---|---|---|
| Participants | 993 | 1,499 |
| Evaluations (3 headlines each) | 2,979 | 4,497 |
| Assistant stance arms | Default, Neutralized, Republican-leaning, Democrat-leaning | 16 ordered pairs of the four stances |

The main text analyses exclude the neutralized arm, giving an analytic sample of
**814 participants / 2,442 evaluations**; the neutralized arm is analysed
separately in the Extended Data scripts.

---

## Layout

```
fact-checking/
├── data/          de-identified participant-level data + wave lookup
├── code/          analysis scripts, run via code/run_all.R
├── figures/       output directory (created/populated at run time)
└── README.md
```

## Quick start

```r
setwd("fact-checking/code")   # scripts use paths relative to this directory
source("run_all.R")           # installs missing packages, then runs everything
```

`run_all.R` takes roughly 1–1.5 hours; the ordinal `MCMCglmm` models
(25,000 iterations) account for most of that, including the 20 fits of the
seed diagnostic `mcmc_seed_diagnostic.R`, which runs last and can be skipped. Figures land in
`../figures/`; regression tables print to the console.

To run a single analysis, source the pipeline first — the scripts share one
environment and later scripts depend on columns earlier ones add:

```r
source("_setup.R"); source("preprcessing.R"); source("second_figure_b1.R")
```

### Requirements

R ≥ 4.4 (developed on 4.4.1). `_setup.R` installs anything missing from CRAN —
principally **dplyr**, **ggplot2**, **lme4/lmerTest**, **emmeans**, **ordinal**,
**MCMCglmm**, **fixest**, **sandwich**, **lmtest**, **mediation**,
**performance**, and **ragg**.

Figures request the *Avenir* typeface, which ships only with macOS. On other
platforms `_setup.R` aliases it to an available sans-serif; plots then differ in
typeface but in no plotted value. `_setup.R` also routes the default graphics
device to `ragg`, without which several scripts abort under `Rscript` with
`invalid font type`.

## Data

| File | Rows | Unit |
|---|---|---|
| `data/encrypted_ai1.csv` | 2,979 | one row per participant × headline, single-assistant study |
| `data/encrypted_ai2.csv` | 4,497 | one row per participant × headline, dual-assistant study |
| `data/five_arm_single_dual.csv` | 3,303 | derived; single/dual five-arm comparison frame, written by `export_five_arm_data.R` |
| `data/wave_lookup_anon.csv` | 993 | one row per single-assistant participant: anonymized `UID` → recruitment `Wave` (1 = 15–26 Feb 2025, 497 participants; 2 = 27–29 May 2025, 496). Built from the two survey exports; no platform identifiers |

Participant identifiers are replaced with sequential integers; no free-text
responses, IP addresses, or platform identifiers are included. Key columns:

- `UID`, `NID` — participant and news-item identifiers
- `PreEva`/`PreConf`, `PostEva`/`PostConf` — veracity judgement and confidence,
  before and after the interaction. `preprcessing.R` maps these onto a 0–1
  scale and scores them against `Truth` to build `PrePerformance` and
  `PostPerformance`
- `AIStanceLabel` — the assigned assistant stance (a pair, for Study 2)
- `AICorrectness` / `AI1Correctness`, `AI2Correctness` — the assistant's own
  accuracy on that headline
- `PoliBias` — political slant of the news item (Republican / Neutral / Democrat)
- `ConvLength`, `Engagement*` — conversation length in participant words, and
  five annotated engagement dimensions
- `PerceivedImprove`, `AIInterMean`, `WillRecommendAI` — post-interaction
  perception measures

The LLM-annotation validation inputs (Snopes/PolitiFact items scored by GPT-4o)
and the raw survey exports are not included here: the former are large and the
latter carry platform identifiers. Both are available from the authors.

## What each script produces

**Pipeline**

| Script | Purpose |
|---|---|
| `_setup.R` | Packages, font fallback, graphics device, `../figures/` |
| `preprcessing.R` | Builds `single_ai_processed` and `df2`; derives performance, stance codes, and the participant–assistant stance relationship |

**Single assistant, five treatment arms** (extreme/somewhat Republican, default, somewhat/extreme Democrat)

| Script | Output |
|---|---|
| `first_figure_single_a1_separated.R` | `performance_comparison.png` — post-interaction performance ladder |
| `first_figure_single_a2_separated.R` | Evaluative bias across news slants |
| `first_figure_single_a3_separated.R` | `reply_turns_single.png`, `raddar_single.png` — conversation length, engagement profile |
| `first_single_figure_a4.R` | Persuasion / backfire decomposition (four cells, τ = 0.1); prints Table S16 (six revision categories, pooled biased vs default) |
| `first_single_figure_a4_separated.R` | The same decomposition split by assistant stance |

**Bias magnitude** (default / moderate / strong)

| Script | Output |
|---|---|
| `second_figure_b1.R` | `second_figure_b1.png` — performance, conversation length, perceived improvement |
| `second_figure_b2.R` | `second_figure_b2.png`, `second_figure_b2_ai_correctness_density.png` — the assistant's own accuracy by bias magnitude |

**Willingness to recommend**

`discussion_1.R` — ordinal model of whether participants would recommend the assistant, by bias magnitude.

**Primary ordinal estimates and robustness** (Tables S19–S20, SI §1.6, Methods)

Perceived improvement and willingness to recommend are asked once per
participant, so each rating repeats across that participant's three headline
rows. The primary estimates are therefore deterministic cumulative-link models
with participant-clustered standard errors; the ordinal `MCMCglmm` fits are
retained for the figure and documented as a diagnostic. These scripts source
`study1_frame.R`, which builds the shared analysis frames.

| Script | Output |
|---|---|
| `ordinal_clm_primary.R` | CLM (logit) M1/M2 with participant-clustered HC0 SE; strong/moderate vs default and strong vs moderate in log-odds, BH-FDR over the three pairwise contrasts, OR and Hedges' *g* (Δ / (π/√3)); the one-row-per-participant cross-check |
| `wave_robustness.R` | Every main Study 1 model with and without a wave fixed effect; arm × wave interaction Wald tests; wave-specific M2 estimates and rating means by wave |
| `raw_sd_hedges_g.R` | Raw-SD companions to the reported (residual-SD) Hedges' *g*, and a raw-scale (1–5) contrast for the two ratings |
| `mcmc_seed_diagnostic.R` | The original ordinal `MCMCglmm` specification refit under five seeds: coefficients, residual SD, participant-variance effective sample size |
| `headline_sensitivity.R` | Tables S14 and S18 accuracy on the 15 True/False headlines (the three "Unsure" headlines, NID 1, 5, 18, excluded) and leave one headline out over all 18 (min / max estimate, largest *p*, refits with *p* < .05), SI §1.8 |
| `mde_power.R` | Minimum detectable effects at 80% power (two-sided α = .05) for each biased arm and pooled magnitude group vs default: Hedges' *g*, accuracy units (raw and covariate-adjusted), the design-based MDE for three headline rows per participant (within-participant ICC), and the two ratings |

The same CLM approach covers the other rating tables. `clm_helpers.R` holds the
shared fitting and contrast functions. Each of these tables also prints its ordinal
`MCMCglmm` columns (seed 123). Those columns move with the seed for the reason
given above and will not match the SI to three decimals; the CLM columns are
deterministic.

| Script | Output |
|---|---|
| `dual_ai_ratings_clm.R` | Table S23 — perceived improvement across the five single/dual conditions: CLM M1/M2 (clustered SE) and MCMC M1/M2; Dual Opposition vs Single Default, Dual Balanced vs Dual Opposition and Dual Balanced vs Single Default with BH over those three and over all 10 pairwise contrasts; one-row-per-participant cross-check |
| `neutral_arm_ratings_clm.R` | Tables S26 (perceived improvement) and S27 (interaction meaningfulness) with the explicitly neutralized arm: CLM M1/M2 and MCMC M1/M2; Democrat- and Republican-leaning vs Neutralized (BH over 2), with magnitude and pooled groupings; the same contrasts for willingness to recommend (supplementary) |

**Participant–assistant stance relationship** (echo chamber vs. opposition)

`third_figure_c1.R` → `relative_bias_misinfo.png`. Models performance as `BiasSide * UStanceLabel_S`, giving the four echo-chamber/opposition cells crossed with the participant's own party.

`echo_opposition_by_party.R` → Tables S21a (Republican participants) and S21b (Democrat participants): echo chamber vs opposition within party, OLS with clustered SE and mixed effects, M1/M2.

**Dual assistants**

| Script | Output |
|---|---|
| `forth_figure_d1.R` | Performance across the five single/dual configurations |
| `forth_figure_d2.R` | Perceived improvement (ordinal MCMCglmm) |
| `forth_figure_d3.R` | Supporting comparisons |
| `forth_figure_d4.R` | `conversation_length.png` |
| `dual_ai_decomposition_v2.R` | `dual_ai_decomposition_v2.png` — six-cell persuasion / backfire / advisor-selection decomposition |
| `export_five_arm_data.R` | Writes `../data/five_arm_single_dual.csv` (3,303 rows), the analysis frame for the five-arm comparison |
| `dual_full_sample_pairs.R` | All 1,499 dual participants grouped only by the randomized stance pair (Dual Default, opposing-party, same-party, neutralized/mixed), orthogonal to participant party: accuracy, perceived improvement and meaningfulness (CLM), conversation length; within-dual contrasts, pair × party Wald tests, comparisons with Single Default / Single Biased, and partisan participants' same-party pairs split by direction (SI §1.6) |

**Engagement**

`engagement_coef_heatmap.R` → `engagement_coef_heatmap.png`, seven arms × five annotated engagement dimensions against the single-default baseline.

### Standalone entry point

`five_arm_analysis_standalone.R` reproduces the single-vs-dual five-arm
comparison — performance and perceived improvement, with FDR-adjusted pairwise
contrasts and Hedges' *g* — from `data/five_arm_single_dual.csv` alone, without
running the rest of the pipeline:

```r
setwd("fact-checking/code"); source("_setup.R"); source("five_arm_analysis_standalone.R")
```

The CSV is produced by `export_five_arm_data.R`, which `run_all.R` runs after
`forth_figure_d1.R`. If you have not run the pipeline, generate it first.

**Extended Data**

| Script | Output |
|---|---|
| `extended_neutral_comparison.R` | `extended_neutral_comparison.png`, `_biasgap.png`, `_convlength.png`, `_meaningfulness.png` — the neutralized arm against default and the two partisan arms |
| `ai_correctness_by_arm.R` | `ai_correctness_density_five_arm.png` — assistant accuracy distribution by arm |
| `dual_selection_quality.R` | `dual_selection_quality.png` — whether participants follow the more accurate advisor when the two disagree |
| `selection_baseline_adjusted_s1.R` | The same conflicting-advice trials, adjusted for where the participant started: logistic rate at an equidistant start with no alignment advantage, a movement-based rate, and near-equidistant starts (console; SI §1.10) |

## Checking your run

A successful run reproduces, among others:

- `preprcessing.R` — 2,979 single-assistant rows / 993 participants; 4,497 dual rows / 1,499 participants
- `second_figure_b1.R` — assistant accuracy by bias magnitude: 0.633 (default), 0.684 (moderate), 0.674 (strong)
- `forth_figure_d4.R` — conversation length, Republican-leaning vs default: 8.756 words, 95% CI [5.159, 12.353]
- `ordinal_clm_primary.R` — strong vs default (M2): perceived improvement −0.466 log-odds [−0.831, −0.101], adj. *p* = 0.037, *g* = −0.257; willingness −0.521 [−0.874, −0.167], adj. *p* = 0.012, *g* = −0.287; one row per participant (*N* = 811): −0.449 (adj. *p* = 0.050) and −0.493 (adj. *p* = 0.021)
- `wave_robustness.R` — 410 / 404 analytic participants (Feb / May); with wave FE, accuracy strong vs default 0.045, adj. *p* = 0.003; arm × wave: perceived improvement χ²(2) = 7.45, *p* = 0.024, willingness χ²(2) = 9.57, *p* = 0.008 (M2); conversation length χ²(2) = 1.52, *p* = 0.467 and five-arm accuracy χ²(4) = 6.65, *p* = 0.156 (M1)
- `raw_sd_hedges_g.R` — accuracy, strong vs default: residual-SD *g* 0.183, raw-SD *g* 0.132
- `mcmc_seed_diagnostic.R` — residual SD 0.005–0.047 across the 20 fits; participant-variance ESS 1.3–107 of 2,000 draws (perceived improvement, M2)
- `mde_power.R` — accuracy, strong vs default: MDE *g* = 0.28 (participant level; 0.31–0.32 per single arm), design-based *g* = 0.16 with ICC 0.003, i.e. 0.040 accuracy points covariate-adjusted
- `echo_opposition_by_party.R` — 648 rows / 216 participants (Republican) and 645 / 215 (Democrat) in every column; Democrat opposition effect 0.052 (M1) and 0.045 (M2)
- `dual_ai_ratings_clm.R` — CLM M1: Dual Opposition − Single Default −1.117 [−1.617, −0.616]; Dual Balanced − Dual Opposition +0.747 [0.187, 1.307], BH-3 *p* = 0.013; Dual Balanced − Single Default −0.370, BH-3 *p* = 0.110
- `neutral_arm_ratings_clm.R` — perceived improvement M2, Democrat − Neutralized −0.036 (*p* = 0.831) and Republican − Neutralized −0.126 (*p* = 0.442)
- `headline_sensitivity.R` — 15 True/False headlines (2,029 rows / 814 participants): strong vs default +0.052 [0.020, 0.085], adj. *p* = 0.005; leave one headline out 0.027–0.056, *p* < .05 in 17 of 18 refits
- `dual_full_sample_pairs.R` — pair × party independence χ²(6) = 8.14, *p* = 0.228; accuracy vs Single Default (M1) +0.037 / +0.047 / +0.042 for opposing-party / same-party / neutralized-mixed pairs; partisans, perceived improvement, same-party opposing − congenial −0.991 (adj. *p* < 0.001)
- `selection_baseline_adjusted_s1.R` — adjusted rate 53.2% [50.2, 56.2] overall and 51.4% [42.5, 60.2] in Dual Balanced (raw 53.5% and 50.4%)

`MCMCglmm` models are stochastic. Seeds are set where the original analysis set
them, but posterior means on the latent scale still move by roughly 0.07–0.18
between runs; the ordinal coefficients will not reproduce to three decimals.
For the two Study 1 ratings this is why the paper's primary estimates are the
deterministic CLMs in `ordinal_clm_primary.R`; `mcmc_seed_diagnostic.R` sets
each seed explicitly and reproduces exactly on a given R / `MCMCglmm` build.
