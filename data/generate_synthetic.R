# =============================================================================
# generate_synthetic.R
# -----------------------------------------------------------------------------
# Produces the two small, fully synthetic, de-identified CSVs that the
# analysis script reads:
#
#   data/survey_anonymized.csv   -- one row per (synthetic) survey respondent
#   data/population_reference.csv -- one row per (synthetic) population member,
#                                    carrying the SAME raw attribute columns so
#                                    the population buckets are derived with the
#                                    identical code path as the sample.
#
# These files reproduce only the STRUCTURE of real large-scale survey work
# (column names, value domains, bucket-able numeric attributes) -- never any
# real records. Everything below is drawn from random number generators.
#
# Design notes for reproducibility / clean raking:
#   * set.seed() fixes the draw so the committed CSVs are exactly reproducible.
#   * The population is generated with deliberately DIFFERENT marginal
#     distributions than the sample (the sample over-represents engaged,
#     high-follower, US/CA respondents) so that raking has real work to do and
#     the weights are non-trivial -- but every bucket is well populated in both
#     frames, so raking converges and margins recover cleanly.
#   * Survey-question codes are drawn from their declared integer domains so the
#     downstream recode_factor() calls and input-domain assertions all pass.
# =============================================================================

set.seed(20260501)

# ---- sizes ------------------------------------------------------------------
n_sample <- 1500      # survey respondents
n_pop    <- 60000     # population reference frame

# ---- shared draw helper -----------------------------------------------------
# Draw the raw attribute columns given a target mix. `region_p` is the
# probability vector over the country pools below; the numeric attributes are
# drawn so the derived buckets land in stable, well-populated cells.

country_pools <- list(
  `US/CA`  = c("US", "CA"),
  `JP/KR`  = c("JP", "KR"),
  `WEU/AU` = c("GB", "DE", "FR", "ES", "IT", "NL", "SE", "AU")
)

draw_attributes <- function(n, region_p, engaged_p, foll_hi_p, fol_hi_p,
                            tenure_p) {
  region_cluster <- sample(names(country_pools), n, replace = TRUE,
                           prob = region_p)
  country <- vapply(region_cluster, function(rc) {
    sample(country_pools[[rc]], 1L)
  }, character(1))

  # Engagement: 28-day active-day count in [0, 28]; threshold at >27 = engaged.
  # Mix engaged vs not at the requested rate, then jitter within each side so
  # the underlying continuous variable is realistic.
  engaged <- rbinom(n, 1L, engaged_p)
  engagement_score_28d <- ifelse(engaged == 1L,
                                 28L,
                                 sample(0:27, n, replace = TRUE))

  # Followers / followings: 3 buckets cut at 60 and 200. Draw a bucket per the
  # requested high-share, then a value inside the bucket.
  draw_count_buckets <- function(hi_p) {
    bkt <- sample(c("lo", "mid", "hi"), n, replace = TRUE,
                  prob = c(1 - hi_p - 0.30, 0.30, hi_p))
    ifelse(bkt == "lo",  sample(0:59,    n, replace = TRUE),
    ifelse(bkt == "mid", sample(60:199,  n, replace = TRUE),
                         sample(200:5000, n, replace = TRUE)))
  }
  followers  <- draw_count_buckets(foll_hi_p)
  followings <- draw_count_buckets(fol_hi_p)

  # Tenure in days; boundaries at 365 and 731.
  tenure_bkt <- sample(c("u1", "1to2", "o2"), n, replace = TRUE, prob = tenure_p)
  account_tenure_days <- ifelse(tenure_bkt == "u1",   sample(1:364,    n, replace = TRUE),
                         ifelse(tenure_bkt == "1to2", sample(365:730,  n, replace = TRUE),
                                                      sample(731:3650, n, replace = TRUE)))

  data.frame(
    country              = country,
    engagement_score_28d = as.integer(engagement_score_28d),
    followers            = as.integer(followers),
    followings           = as.integer(followings),
    account_tenure_days  = as.integer(account_tenure_days),
    stringsAsFactors     = FALSE
  )
}

# ---- population frame --------------------------------------------------------
# "True" population marginals. Survey buckets are derived from these same raw
# columns downstream, so we only emit the raw attributes here (plus nothing
# else -- the population frame needs only the stratifiers).
pop <- draw_attributes(
  n         = n_pop,
  region_p  = c(`US/CA` = 0.30, `JP/KR` = 0.25, `WEU/AU` = 0.45),
  engaged_p = 0.18,
  foll_hi_p = 0.12,
  fol_hi_p  = 0.15,
  tenure_p  = c(0.30, 0.30, 0.40)
)

# ---- survey sample frame -----------------------------------------------------
# Deliberately skewed relative to the population: over-represents US/CA,
# engaged, and high-follower respondents (a realistic survey-response bias the
# weighting step is meant to correct).
samp_attr <- draw_attributes(
  n         = n_sample,
  region_p  = c(`US/CA` = 0.50, `JP/KR` = 0.20, `WEU/AU` = 0.30),
  engaged_p = 0.32,
  foll_hi_p = 0.22,
  fol_hi_p  = 0.20,
  tenure_p  = c(0.22, 0.30, 0.48)
)

# ---- sample-only columns: binary flags + survey-question codes --------------
n <- n_sample

# Binary flags strictly in {0, 1} so the input-domain assertions pass.
is_private     <- rbinom(n, 1L, 0.35)
push_reachable <- rbinom(n, 1L, 0.70)
email_reachable<- rbinom(n, 1L, 0.55)

# Survey questions: integer codes drawn from each question's declared domain.
secondary_profile_numeric     <- sample(1:3, n, replace = TRUE, prob = c(.25, .65, .10))
can_receive_email_numeric     <- sample(1:3, n, replace = TRUE, prob = c(.70, .20, .10))
received_email_numeric        <- sample(1:3, n, replace = TRUE, prob = c(.55, .30, .15))
opened_email_numeric          <- sample(1:3, n, replace = TRUE, prob = c(.50, .35, .15))
own_email_numeric             <- sample(1:5, n, replace = TRUE, prob = c(.70, .12, .08, .06, .04))
email_notif_frequency_numeric <- sample(1:6, n, replace = TRUE, prob = c(.10, .25, .25, .20, .15, .05))

# Usefulness: make it depend a little on engagement so the model has signal
# (engaged respondents skew toward the higher ratings).
engaged_flag <- as.integer(samp_attr$engagement_score_28d > 27)
usefulness_numeric <- vapply(seq_len(n), function(i) {
  p <- if (engaged_flag[i] == 1L) c(.05, .10, .20, .40, .25)
       else                       c(.18, .25, .27, .20, .10)
  sample(1:5, 1L, prob = p)
}, integer(1))

survey <- cbind(
  samp_attr,
  data.frame(
    is_private                    = as.integer(is_private),
    push_reachable                = as.integer(push_reachable),
    email_reachable               = as.integer(email_reachable),
    secondary_profile_numeric     = as.integer(secondary_profile_numeric),
    can_receive_email_numeric     = as.integer(can_receive_email_numeric),
    received_email_numeric        = as.integer(received_email_numeric),
    opened_email_numeric          = as.integer(opened_email_numeric),
    own_email_numeric             = as.integer(own_email_numeric),
    email_notif_frequency_numeric = as.integer(email_notif_frequency_numeric),
    usefulness_numeric            = as.integer(usefulness_numeric),
    stringsAsFactors              = FALSE
  )
)

# ---- write ------------------------------------------------------------------
out_dir <- if (file.exists("data")) "data" else "."
write.csv(survey, file.path(out_dir, "survey_anonymized.csv"),    row.names = FALSE)
write.csv(pop,    file.path(out_dir, "population_reference.csv"), row.names = FALSE)

cat(sprintf("Wrote %d survey rows and %d population rows to %s/\n",
            nrow(survey), nrow(pop), out_dir))
