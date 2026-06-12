# =============================================================================
# Survey data cleaning and calibration weighting (raking)
# -----------------------------------------------------------------------------
# Author:        Balint Neray  <balint.neray@gmail.com>
# Last edited:   2026-06-12
# Method:        Calibrate a survey sample to a target population on five
#                stratifiers using RAKING (iterative proportional fitting),
#                then produce weighted population/subgroup estimates with
#                design-based uncertainty.
# Pipeline:        (1) load raw responses + a population reference frame
#                  (2) derive analytic covariates from raw attributes,
#                      using ONE shared code path for sample and population so
#                      bucket labels cannot drift between the two
#                  (3) QC each derived variable by assertion (fail loud)
#                  (4) calibrate sample -> population via survey::rake()
#                  (5) recode survey-question codes to labelled factors
#                  (6) produce weighted descriptive + model-based output,
#                      reporting effects as log-odds AND predicted probabilities
# Sample data:   The bundled CSVs are small, fully synthetic, de-identified
#                illustrative files. They reproduce the STRUCTURE of real
#                large-scale survey work (column names, value domains,
#                bucket-able attributes) -- never any real records. In a
#                production setting the analytic frame is pulled by query from
#                a shared database, joining survey responses to respondent
#                attributes on the fielding date, and the population reference
#                frame is pulled by a parallel query against the same date.
# Dependencies:  dplyr, tidyr, readr, glue, survey, srvyr, broom, ggplot2,
#                forcats, scales, marginaleffects   (DBI/odbc only for the
#                OPTIONAL section 10, which is skipped by default)
# Tested under:  R 4.3+  (developed and verified on R 4.5.3)
# Run from:      the repository root, so the relative data/ paths resolve.
# =============================================================================
#
# -----------------------------------------------------------------------------
# READING GUIDE (for an evaluation audience)
# -----------------------------------------------------------------------------
# The variable names below (followers, engagement, reachability, ...) come from
# a consumer-technology survey-methods setting, but the TECHNIQUES are
# domain-general and are the everyday machinery of survey-based program and
# policy measurement:
#
#   * Raking / post-stratification == calibrating a sample so its composition
#     matches a known target population. This is exactly what you do when an
#     evaluation sample over- or under-represents the population it is meant to
#     speak for (by geography, program site, demographics, dosage tier, ...).
#   * QC-by-assertion == derived variables are checked with stopifnot() so a
#     bad recode fails loudly at the point of failure instead of silently
#     contaminating downstream estimates.
#   * Weighted variance == standard errors, CIs, and the design effect are all
#     design-based (computed on the calibrated survey object), not naive.
#   * Effects are reported BOTH as log-odds (for the technical reader) AND as
#     predicted probabilities (for the non-technical reader).
#
# Treat the domain nouns as placeholders for whatever covariates an evaluation
# stratifies on; swap them for region, program site, age band, service tier,
# etc. and the pipeline is unchanged.
# =============================================================================


# ---- 1. Packages ------------------------------------------------------------

library(dplyr)
library(tidyr)
library(readr)
library(glue)
library(survey)
library(srvyr)


# ---- 2. Helpers -------------------------------------------------------------

#' Quick QC summary for a vector
#'
#' Prints n, n_NA, and a frequency table with NAs counted.
#' Intended for use after each mutate/case_when so silent NA introduction
#' (e.g. a new raw value falling outside the defined buckets) is loud.
qc_summary <- function(x, var_name = deparse(substitute(x))) {
  cat(glue("\n[{var_name}] n = {length(x)} | n_NA = {sum(is.na(x))}\n\n"))
  print(table(x, useNA = "always"))
  invisible(x)
}

#' Apply numeric-code -> labelled factor recoding with explicit level mapping
#'
#' Wraps the common case of converting a numeric coded survey variable
#' into a factor with human-readable labels. Reduces what would otherwise
#' be ~10 lines per question to a single call.
#'
#' @param x       vector of numeric or character codes
#' @param levels  character vector of source codes, in display order
#' @param labels  character vector of target labels (same length as levels)
#' @return        factor with the requested levels and labels
recode_factor <- function(x, levels, labels) {
  stopifnot(length(levels) == length(labels))
  factor(as.character(x), levels = levels, labels = labels)
}

#' Derive the analytic stratification buckets from raw attributes
#'
#' This is the SINGLE shared code path for bucket derivation. It is applied to
#' BOTH the survey sample and the population reference frame so that the factor
#' levels are guaranteed identical across the two -- a prerequisite for raking,
#' and a guard against label drift between the sample query and the population
#' query in a real pipeline.
#'
#' Why these particular cut-points:
#'   * Region -- collapses 30+ ISO-2 country codes into 3 analytic clusters
#'     (a stratification dimension). Membership is defined explicitly below;
#'     any country NOT listed surfaces as "other" so a missing-bucket failure
#'     is loud in QC rather than silently absorbed into a real cluster.
#'   * Engagement -- 28-day active-day count thresholded at 27 (active on
#'     near-every day) separates a highly-engaged cohort that differs
#'     materially from less-frequent respondents on the outcome.
#'   * Follower / following buckets -- conventional low / mid / high cuts at
#'     60 and 200. Coarse enough to keep stratum cell-counts stable for
#'     weighting, fine enough to capture the gradient.
#'   * Tenure -- 1- and 2-year boundaries align with longitudinal cohort
#'     comparisons.
#'   * Why bucket at all (vs. keep continuous): the population reference frame
#'     calibrates on CATEGORY marginals, so the stratifiers must be categorical;
#'     bucketing also keeps the raking cells populated and makes the model
#'     effects read as interpretable contrasts rather than per-unit slopes on
#'     skewed counts.
derive_buckets <- function(df) {
  df %>%
    mutate(
      region = case_when(
        country %in% c("CA", "US")          ~ "US/CA",
        country %in% c("KR", "JP")          ~ "JP/KR",
        country %in% c("GB", "DE", "FR",
                       "ES", "IT", "NL",
                       "SE", "AU")          ~ "WEU/AU",
        # Catch-all is an EXPLICIT "other": an unmapped country must NOT be
        # silently folded into a real cluster. It is meant to trip the QC
        # stopifnot() in section 5 so the country->region map can be fixed.
        TRUE                                 ~ "other"
      ),

      engagement_2bucket = case_when(
        engagement_score_28d > 27            ~ "engaged",
        engagement_score_28d >= 0            ~ "not_engaged",
        TRUE                                 ~ NA_character_
      ),

      followers_3bucket = case_when(
        followers >= 200                     ~ "200+",
        followers >= 60                      ~ "60-199",
        followers >= 0                       ~ "0-59",
        TRUE                                 ~ NA_character_
      ),
      followings_3bucket = case_when(
        followings >= 200                    ~ "200+",
        followings >= 60                     ~ "60-199",
        followings >= 0                      ~ "0-59",
        TRUE                                 ~ NA_character_
      ),

      tenure_3bucket = case_when(
        account_tenure_days >= 731           ~ "over 2 yr",
        account_tenure_days >= 365           ~ "1 yr - 2 yr",
        account_tenure_days >= 0             ~ "under 1 yr",
        TRUE                                 ~ NA_character_
      )
    )
}

# Canonical factor levels for each stratifier. Pinning them here (a) fixes the
# reference category for the model and (b) lets us assert that sample and
# population share the same level set before raking.
strata_levels <- list(
  region             = c("US/CA", "JP/KR", "WEU/AU"),
  engagement_2bucket = c("not_engaged", "engaged"),
  followers_3bucket  = c("0-59", "60-199", "200+"),
  followings_3bucket = c("0-59", "60-199", "200+"),
  tenure_3bucket     = c("under 1 yr", "1 yr - 2 yr", "over 2 yr")
)

weighting_vars <- names(strata_levels)


# ---- 3. Load raw data -------------------------------------------------------
# Raw survey CSV and population reference CSV. Column conventions:
#   * <var>_numeric: raw integer code as recorded by the survey platform
#   * followers / followings / engagement_score_28d / account_tenure_days:
#     numeric attributes joined from the respondent-attribute query
#   * country: ISO-2 code
# Paths are relative to the repository root (see header: "Run from").

clean_data <- read_csv("data/survey_anonymized.csv",    show_col_types = FALSE)
data_pop   <- read_csv("data/population_reference.csv", show_col_types = FALSE)


# ---- 4. Derive analytic covariates ------------------------------------------
# Apply the SAME derive_buckets() to sample and population so bucket labels are
# identical by construction. The weighting step then calibrates the sample
# marginals to the population marginals on exactly these categories.

data2 <- clean_data %>%
  derive_buckets() %>%
  mutate(
    private_account = case_when(
      is_private == 1 ~ "private",
      is_private == 0 ~ "public",
      TRUE            ~ NA_character_   # any non-{0,1} code fails QC below
    ),

    # Reachability: combine email + push reachability into a single
    # categorical. Encoding push by 10x makes the integer sum (0, 1, 10, 11)
    # uniquely identify each combination. (interaction(push, email) is the
    # base-R alternative; the arithmetic encoding keeps the downstream labels
    # explicit and is robust as long as both inputs are strictly 0/1 -- which
    # is asserted just below.)
    reachability_score = (push_reachable * 10) + email_reachable,
    reachability = case_when(
      reachability_score == 11 ~ "email_and_push",
      reachability_score == 10 ~ "push_only",
      reachability_score == 1  ~ "email_only",
      reachability_score == 0  ~ "neither",
      TRUE                     ~ NA_character_
    )
  )

# Derive the population buckets with the identical code path.
data_pop <- data_pop %>% derive_buckets()


# ---- 5. QC: validate input domains and assert derived vars are populated ----
# Two layers of QC, both fail-loud:
#   (a) Input-domain validation on the binary codes BEFORE they are used, so a
#       stray value (e.g. is_private == 2) fails at the source rather than
#       producing a silent NA bucket.
#   (b) Post-derivation assertions that every stratifier is fully populated.
#       An NA here means a raw value fell outside the defined buckets -- the
#       silent-failure mode of case_when() -- so stopifnot() makes it loud.

# (a) input-domain validation
stopifnot(
  all(clean_data$is_private      %in% c(0, 1)),
  all(clean_data$push_reachable  %in% c(0, 1)),
  all(clean_data$email_reachable %in% c(0, 1))
)

# (b) derived-variable completeness (sample)
stopifnot(
  !any(is.na(data2$region)),
  !any(is.na(data2$engagement_2bucket)),
  !any(is.na(data2$followers_3bucket)),
  !any(is.na(data2$followings_3bucket)),
  !any(is.na(data2$tenure_3bucket)),
  !any(is.na(data2$private_account)),
  !any(is.na(data2$reachability))
)

# (b) derived-variable completeness (population stratifiers)
stopifnot(
  !any(is.na(data_pop$region)),
  !any(is.na(data_pop$engagement_2bucket)),
  !any(is.na(data_pop$followers_3bucket)),
  !any(is.na(data_pop$followings_3bucket)),
  !any(is.na(data_pop$tenure_3bucket))
)

# Lock the stratifiers to their canonical factor levels in BOTH frames, then
# assert the level SETS match. If sample and population disagree on the levels
# of any stratifier, raking would silently mis-calibrate -- so fail here first.
for (v in weighting_vars) {
  data2[[v]]    <- factor(data2[[v]],    levels = strata_levels[[v]])
  data_pop[[v]] <- factor(data_pop[[v]], levels = strata_levels[[v]])
  stopifnot(
    !any(is.na(data2[[v]])),
    !any(is.na(data_pop[[v]])),
    identical(levels(data2[[v]]), levels(data_pop[[v]]))
  )
}

# Optional: frequency tables for manual inspection during development.
for (v in c(weighting_vars, "private_account", "reachability")) {
  qc_summary(data2[[v]], v)
}


# ---- 6. Calibration weighting: RAKING ---------------------------------------
# -----------------------------------------------------------------------------
# METHODOLOGICAL NOTE -- raking vs. joint post-stratification (decision)
# -----------------------------------------------------------------------------
# This pipeline calibrates the sample to the population using RAKING (iterative
# proportional fitting), matching each stratifier's MARGINAL distribution in
# turn and iterating to convergence.
#
# Why raking here:
#   With five stratifiers the full joint crossing is 3 x 2 x 3 x 3 x 3 = 162
#   cells. At an illustrative sample size, a full JOINT post-stratification
#   would hit empty / sparse cells, produce unstable extreme weights, and would
#   require a complete JOINT population reference table. Raking calibrates to
#   the (well-populated) marginals robustly and keeps all five variables in the
#   adjustment.
#
# When joint post-stratification is the better choice instead -- specifically
# when all three of these hold:
#   (a) cell sizes are adequate across the FULL crossing (few or no sparse
#       cells). This is common with large datasets / large-scale survey
#       programs, where subsample-per-cell is rarely the binding constraint;
#   (b) a complete JOINT population reference frame is available (not just the
#       marginals); and
#   (c) there is reason to believe the sample bias operates through
#       INTERACTIONS among the stratifiers, not just their marginals -- because
#       joint post-stratification then removes interaction bias that marginal
#       raking can leave behind.
#
# In the author's larger-scale survey work the cells were often well populated
# enough that full joint post-stratification was appropriate; raking is used
# here to stay robust at this illustrative scale. (Neutral framing: this is a
# general property of large-scale survey settings, not a claim about any one
# program.)
# -----------------------------------------------------------------------------
#
# Mechanics:
#   * Build a survey design with design weights = 1 (an equal-probability
#     starting point; substitute real design weights via weights=~w if the
#     fielding design supplies them).
#   * Provide one MARGINAL population table per stratifier as a data.frame with
#     a Freq column. These are derived from data_pop via the shared bucket code
#     above, so the categories line up with the sample by construction.
#   * rake() iterates IPF to convergence; we check and report convergence.

# ids = ~1: respondents treated as an independent sample -- no clustering
# (no PSUs) and no finite-population correction. Appropriate for this
# open-panel fielding; if the real design sampled within clusters/sites, set
# ids=~psu (+ strata/fpc) so the design-based SEs reflect that clustering
# rather than assuming independence.
svy_design <- svydesign(ids = ~1, data = data2, weights = ~1)

# One marginal population table per stratifier (data.frame with a Freq column).
pop_margins <- lapply(weighting_vars, function(v) {
  tab <- data_pop %>%
    count(.data[[v]], name = "Freq") %>%
    rename(!!v := 1)
  # complete() guards against a level that exists in the sample but happens to
  # be unobserved in the population draw; raking needs every level present.
  tab[[v]] <- factor(tab[[v]], levels = strata_levels[[v]])
  tidyr::complete(tab, !!rlang::sym(v), fill = list(Freq = 0)) %>%
    as.data.frame()
})
names(pop_margins) <- weighting_vars

sample_margins <- lapply(weighting_vars, function(v) as.formula(paste0("~", v)))

# rake() signals NON-convergence by emitting a warning ("Raking did not
# converge ...") rather than an error or a status attribute. Capture warnings
# explicitly so convergence becomes a checked, reported outcome; the
# margin-recovery check in 6b then confirms convergence empirically.
raking_warnings <- character(0)
svy_raked <- withCallingHandlers(
  rake(
    design             = svy_design,
    sample.margins     = sample_margins,
    population.margins = pop_margins,
    control            = list(maxit = 50, epsilon = 1e-7)
  ),
  warning = function(w) {
    raking_warnings <<- c(raking_warnings, conditionMessage(w))
    invokeRestart("muffleWarning")
  }
)
raked_converged <- !any(grepl("did not converge", raking_warnings, ignore.case = TRUE))
cat(glue(
  "\nRaking (maxit=50, epsilon=1e-7): converged = {raked_converged}",
  "{if (length(raking_warnings)) paste0(' | notes: ', paste(raking_warnings, collapse='; ')) else ''}\n"
))
stopifnot(raked_converged)

data2$weight <- weights(svy_raked)

# Carry the RAKED DESIGN object forward (this is the object used for all
# weighted estimation below -- do NOT re-wrap the raw weights in a fresh
# svydesign, which would discard the calibration structure).
weighted_data   <- data2
weighted_design <- svy_raked


# ---- 6b. Weight diagnostics -------------------------------------------------
# Replace any sum-to-N sanity gate with diagnostics that carry meaning:
#   * weight summary + coefficient of variation,
#   * design effect (Kish)  Deff = 1 + CV(w)^2,
#   * effective sample size  n_eff = (sum w)^2 / sum(w^2),
#   * MARGIN RECOVERY: weighted margins must reproduce the population margins.

w <- weights(svy_raked)
stopifnot(!any(is.na(w)))   # raking must not produce NA weights

cv_w  <- sd(w) / mean(w)
deff  <- 1 + cv_w^2
n_eff <- sum(w)^2 / sum(w^2)

cat("\n--- Weight diagnostics ---\n")
print(summary(w))
cat(glue(
  "\nCV(weights)          = {round(cv_w, 3)}",
  "\nDesign effect (Kish) = {round(deff, 3)}",
  "\nEffective sample N   = {round(n_eff, 1)}  (of {length(w)} respondents)",
  "\nsum(weights)         = {round(sum(w), 1)}  (sample N = {length(w)})\n\n"
))

# Weight trimming (conditional): raking rarely yields extreme weights, but if
# the most extreme exceed a guard ratio we trim at the 1st/99th percentiles
# with survey::trimWeights() and re-report. Trimming is reported, not silent.
# Conditional, not routine, trimming: trimming trades a little bias for lower
# variance, so we only pay that cost when weights are genuinely extreme
# (max/median > 10). Percentile trimming (1st/99th) is preferred to a hard cap
# because it is data-driven and symmetric, and any trimming is reported, never
# silent.
trim_ratio_guard <- 10   # trim only if max/median weight exceeds this
if (max(w) / median(w) > trim_ratio_guard) {
  cat(glue("Weight ratio max/median = {round(max(w)/median(w), 2)} > {trim_ratio_guard}: ",
           "trimming at 1st/99th pct.\n"))
  lo <- quantile(w, 0.01); hi <- quantile(w, 0.99)
  weighted_design <- trimWeights(svy_raked, lower = lo, upper = hi, strict = TRUE)
  w2 <- weights(weighted_design)
  weighted_data$weight <- w2
  cat(glue("After trimming: Deff = {round(1 + (sd(w2)/mean(w2))^2, 3)}, ",
           "n_eff = {round(sum(w2)^2/sum(w2^2), 1)}\n\n"))
} else {
  cat(glue("Weight ratio max/median = {round(max(w)/median(w), 2)} <= {trim_ratio_guard}: ",
           "no trimming needed.\n\n"))
}

# MARGIN RECOVERY: the weighted sample margins (as proportions) must reproduce
# the population margins for every stratifier. Print a side-by-side comparison
# and assert the match within tolerance.
cat("--- Margin recovery (weighted sample vs. population) ---\n")
margin_recovery_ok <- TRUE
for (v in weighting_vars) {
  wt_prop  <- prop.table(svytable(as.formula(paste0("~", v)), weighted_design))
  pop_prop <- data_pop %>% count(.data[[v]]) %>% mutate(p = n / sum(n))
  cmp <- data.frame(
    level      = names(wt_prop),
    weighted   = round(as.numeric(wt_prop), 4),
    population = round(pop_prop$p[match(names(wt_prop), as.character(pop_prop[[v]]))], 4)
  )
  cmp$abs_diff <- round(abs(cmp$weighted - cmp$population), 4)
  cat(glue("\n[{v}]\n"))
  print(cmp, row.names = FALSE)
  if (any(cmp$abs_diff > 1e-3, na.rm = TRUE)) margin_recovery_ok <- FALSE
}
cat("\n")
stopifnot(margin_recovery_ok)   # weighted margins must match population margins


# ---- 7. Survey-question factor recoding -------------------------------------
# Each survey question arrives as a numeric coded variable; downstream
# analysis expects labelled factors. The recode_factor() helper handles
# this in one call per question, replacing what would otherwise be ~10
# lines of repetitive factor() per question.

weighted_data <- weighted_data %>%
  mutate(
    secondary_profile = recode_factor(
      secondary_profile_numeric,
      levels = c("1", "2", "3"),
      labels = c("Yes", "No", "I don't remember")
    ),
    can_receive_email = recode_factor(
      can_receive_email_numeric,
      levels = c("1", "2", "3"),
      labels = c("Yes", "No", "I don't know")
    ),
    received_email = recode_factor(
      received_email_numeric,
      levels = c("1", "2", "3"),
      labels = c("Yes", "No", "I don't remember")
    ),
    opened_email = recode_factor(
      opened_email_numeric,
      levels = c("1", "2", "3"),
      labels = c("Yes", "No", "I don't remember")
    ),
    own_email = recode_factor(
      own_email_numeric,
      levels = c("1", "2", "3", "4", "5"),
      labels = c(
        "Yes",
        "No, this address is shared with a parent or guardian",
        "No, this address is shared with a friend or acquaintance",
        "No, I don't recognize this address",
        "Other"
      )
    ),
    email_notif_frequency = recode_factor(
      email_notif_frequency_numeric,
      levels = c("1", "2", "3", "4", "5", "6"),
      labels = c(
        "Multiple times a day", "Once a day", "Multiple times a week",
        "Once a week", "Once a month", "Other"
      )
    ),
    usefulness = recode_factor(
      usefulness_numeric,
      levels = c("1", "2", "3", "4", "5"),
      labels = c(
        "Not at all useful", "Slightly useful", "Somewhat useful",
        "Very useful", "Extremely useful"
      )
    )
  )

# Refresh the raked design with the recoded columns attached, so the survey
# questions are available for weighted descriptives/modelling on the SAME
# calibrated design (we update the variables on the existing design rather than
# rebuilding it, which would drop the raking).
weighted_design$variables <- weighted_data


# ---- 8. Weighted descriptive output -----------------------------------------
# Smoke-test: weighted proportion + 95% CI on the usefulness rating, by region,
# computed on the RAKED design (correct design-based variance). Using srvyr to
# keep the calibrated survey object inside a tidyverse-shaped workflow.

svy_obj <- as_survey(weighted_design)

usefulness_by_region <- svy_obj %>%
  group_by(region, usefulness) %>%
  summarise(
    # prop_method = "logit": proportion CIs built on the logit scale stay inside
    # [0,1] and cover better for small / near-boundary subgroup proportions than
    # the default Wald interval, which can run past [0,1] in thin cells.
    proportion = survey_mean(vartype = c("se", "ci"), proportion = TRUE,
                             prop_method = "logit"),
    n          = unweighted(n()),
    .groups    = "drop"
  )

print(usefulness_by_region)


# ---- 9. Logistic regression + visualization --------------------------------
# Question: which respondent attributes predict the probability that someone
# finds email notifications "useful or better"? Outcome dichotomized at
# "Very useful" or higher to match a conventional reporting threshold.
#
# Modeling choices:
#   * Logistic regression (logit GLM, quasibinomial family -- see note at the
#     family() argument) on a binary outcome; results read as
#     log-odds and translate cleanly to predicted probabilities.
#   * Dichotomize rather than fit a proportional-odds (ordinal) model on the
#     5-point scale: the top-box ("useful or better") is the quantity
#     stakeholders act on, a binary effect reads as a single probability, and
#     it sidesteps the proportional-odds assumption, which survey-weighted
#     ordinal fits make awkward to test. The full 5-point scale is still
#     reported descriptively in section 8 -- only the model target is simplified.
#   * survey::svyglm() is fit ON THE RAKED DESIGN, so coefficients and their
#     standard errors are design-based and reflect the target population rather
#     than the raw sample. (We pass the calibrated design directly -- never a
#     fresh svydesign wrapped around extracted weights, which would discard the
#     calibration.)
#   * Reference categories made explicit on every factor so reviewers can read
#     effect sizes against a clearly stated baseline (region = US/CA,
#     engagement = not_engaged, followers = 0-59, tenure = under 1 yr).
#
# Output:
#   * Tidy coefficient table with 95% CIs (broom::tidy).
#   * Coefficient ("forest") plot of point estimates and CIs.
#   * Design-weighted average predicted probabilities by engagement, on the
#     0-1 scale, with design-based CIs.

library(broom)
library(ggplot2)
library(forcats)
library(scales)
library(marginaleffects)

# Add the binary outcome and pin factor reference levels ON the design's data,
# then refresh the design so the model is fit on the calibrated object.
weighted_data <- weighted_data %>%
  mutate(
    usefulness_high    = as.integer(usefulness %in% c("Very useful", "Extremely useful")),
    region             = factor(region,             levels = strata_levels$region),
    engagement_2bucket = factor(engagement_2bucket, levels = strata_levels$engagement_2bucket),
    followers_3bucket  = factor(followers_3bucket,  levels = strata_levels$followers_3bucket),
    tenure_3bucket     = factor(tenure_3bucket,     levels = strata_levels$tenure_3bucket)
  )
weighted_design$variables <- weighted_data

usefulness_glm <- svyglm(
  usefulness_high ~ region + engagement_2bucket +
                    followers_3bucket + tenure_3bucket,
  design = weighted_design,            # <- raked design carried forward
  family = quasibinomial()   # not binomial(): in svyglm the coefficients AND
                             # the design-based SEs are identical under either
                             # family (svyglm takes its variance from the survey
                             # design, not the binomial dispersion). binomial()
                             # additionally throws a spurious "non-integer
                             # #successes" warning on weighted, non-integer
                             # responses; quasibinomial() runs the same model
                             # without that check. (Lumley's standard svyglm
                             # recommendation.)
)

# 9a. Tidy coefficient table with 95% CIs ------------------------------------

coef_table <- broom::tidy(usefulness_glm, conf.int = TRUE) %>%
  mutate(
    term_label = recode(term,
      "(Intercept)"                  = "(Intercept)",
      "regionJP/KR"                  = "Region: JP/KR (vs US/CA)",
      "regionWEU/AU"                 = "Region: WEU/AU (vs US/CA)",
      "engagement_2bucketengaged"    = "Engagement: engaged (vs not)",
      "followers_3bucket60-199"      = "Followers: 60-199 (vs 0-59)",
      "followers_3bucket200+"        = "Followers: 200+ (vs 0-59)",
      "tenure_3bucket1 yr - 2 yr"    = "Tenure: 1-2 yr (vs <1 yr)",
      "tenure_3bucketover 2 yr"      = "Tenure: 2+ yr (vs <1 yr)"
    )
  )
print(coef_table)

# 9b. Coefficient (forest) plot ----------------------------------------------
# Sorted by estimate so direction-of-effect is read top-to-bottom; the
# vertical reference at zero makes "no effect vs. reference" the visual null.

coef_plot <- ggplot(
    coef_table %>% filter(term != "(Intercept)"),
    aes(x = estimate, y = fct_reorder(term_label, estimate))
  ) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey60") +
  geom_errorbar(aes(xmin = conf.low, xmax = conf.high),
                orientation = "y", width = 0.2) +
  geom_point(size = 3, colour = "#1f4e79") +
  labs(
    title    = "Predictors of finding email notifications useful",
    subtitle = "Design-weighted logistic regression (log-odds with 95% CIs)",
    x        = "Log-odds (vs. reference category)",
    y        = NULL,
    caption  = glue(
      "n = {scales::comma(nobs(usefulness_glm))} respondents, raked to represent the target user\n",
      "population on region, engagement, followers, followings, and tenure. The outcome\n",
      "(usefulness) was measured with a survey instrument; the weighting variables were captured from behavioral log data."
    )
  ) +
  theme_minimal(base_size = 12) +
  theme(plot.caption = element_text(hjust = 0, size = 8, colour = "grey30"))

ggsave("coefficient_forest_plot.png", coef_plot,
       width = 8, height = 5, dpi = 150)
cat("\nPlot written: coefficient_forest_plot.png\n")

# 9c. Predicted probabilities by engagement ----------------------------------
# Design-weighted AVERAGE predicted probabilities: avg_predictions() averages
# the model's predicted probability over the observed covariate distribution
# within each engagement level -- i.e. g-computation / marginal standardization,
# not a single reference-cell prediction. We pass wts = the raking weights so
# the average is taken over the calibrated (population-representative) covariate
# distribution, and the CIs are design-based because the model carries the raked
# survey design. This communicates the focal effect on a 0-1 probability scale
# that complements the log-odds in 9b.

preds <- marginaleffects::avg_predictions(
  usefulness_glm,
  by  = "engagement_2bucket",
  wts = weights(weighted_design)
)

prob_plot <- ggplot(preds, aes(x = engagement_2bucket, y = estimate)) +
  geom_col(width = 0.5, fill = "#5b8db8") +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = 0.15) +
  geom_text(aes(y = estimate / 2, label = scales::percent(estimate, accuracy = 1)),
            colour = "white", fontface = "bold", size = 4) +
  scale_x_discrete(labels = c(not_engaged = "Not Engaged", engaged = "Engaged")) +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    limits = c(0, NA),
    expand = expansion(mult = c(0, 0.15))
  ) +
  labs(
    title    = "Predicted probability of finding email useful, by engagement",
    subtitle = "Design-weighted average predictions from svyglm (95% CIs)",
    x        = "Engagement",
    y        = "Predicted probability",
    caption  = glue(
      "n = {scales::comma(nobs(usefulness_glm))} respondents, raked to represent the target user\n",
      "population on region, engagement, followers, followings, and tenure. The outcome\n",
      "(usefulness) was measured with a survey instrument; the weighting variables were captured from behavioral log data."
    )
  ) +
  theme_minimal(base_size = 12) +
  theme(plot.caption = element_text(hjust = 0, size = 8, colour = "grey30"))

ggsave("predicted_probability_plot.png", prob_plot,
       width = 7, height = 5, dpi = 150)
cat("Plot written: predicted_probability_plot.png\n")


# ---- 10. OPTIONAL / ILLUSTRATIVE -- persist analytic dataset to a database --
#          (NOT run against the bundled CSVs; skipped unless DB env vars set)
# -----------------------------------------------------------------------------
# In a production setting this fully-cleaned, weighted, factor-coded frame is
# written back to a shared database table so downstream consumers (dashboards,
# modeling, follow-on analyses) read a single source-of-truth rather than
# re-running this script. DBI keeps the upload backend-agnostic; the same
# pattern works against SQL Server or Postgres via the appropriate driver.
#
# This block is GUARDED: it runs only when the database connection env vars
# are present, so the script runs clean end-to-end against the bundled CSVs.
#
# Operational discipline (for reference):
#   * Date-suffixed table name preserves a reversible audit trail.
#   * Land in a `tmp` namespace during iteration; promote to `analytics` for
#     shared reads only after sign-off; bound retention on tmp.
#   * Round-trip verification: count rows after the write.

db_env_set <- all(nzchar(Sys.getenv(c(
  "WAREHOUSE_DRIVER", "WAREHOUSE_HOST", "WAREHOUSE_DB",
  "WAREHOUSE_USER", "WAREHOUSE_PASSWORD"
))))

if (db_env_set) {
  library(DBI)

  con <- DBI::dbConnect(
    drv      = odbc::odbc(),
    Driver   = Sys.getenv("WAREHOUSE_DRIVER"),   # e.g. SQL Server / Postgres
    Server   = Sys.getenv("WAREHOUSE_HOST"),
    Database = Sys.getenv("WAREHOUSE_DB"),
    UID      = Sys.getenv("WAREHOUSE_USER"),
    PWD      = Sys.getenv("WAREHOUSE_PASSWORD")
  )

  target_schema <- "tmp"
  target_table  <- glue("survey_email_notif_weighted_{format(Sys.Date(), '%Y%m%d')}")

  cat(glue("\nWriting {nrow(weighted_data)} rows x {ncol(weighted_data)} cols ",
           "to {target_schema}.{target_table}\n"))

  DBI::dbWriteTable(
    conn      = con,
    name      = DBI::Id(schema = target_schema, table = target_table),
    value     = weighted_data,
    overwrite = FALSE,   # date-bump the suffix instead if a prior run exists
    append    = FALSE
  )

  written_n <- DBI::dbGetQuery(
    con,
    glue("SELECT COUNT(*) AS n FROM {target_schema}.{target_table}")
  )$n
  stopifnot(written_n == nrow(weighted_data))
  cat(glue("Confirmed: {written_n} rows persisted to ",
           "{target_schema}.{target_table}\n\n"))

  DBI::dbDisconnect(con)
} else {
  cat("\n[Section 10] No database env vars set -- skipping write-back ",
      "(illustrative only).\n\n", sep = "")
}


# ---- 11. Reproducibility footer --------------------------------------------

cat("\n--- sessionInfo() ---\n")
print(sessionInfo())
