###################################################################################################

# Difference-in-Differences Tutorial
# Travis A. Whetsell
# Adapted from World Bank Handbook on Impact Evaluation
# Data - https://microdata.worldbank.org/index.php/catalog/436/get-microdata

###################################################################################################

# Set your working directory

# Data: download the CSV files from the World Bank - https://microdata.worldbank.org/index.php/catalog/436/get-microdata
# This script needs hh_9198.csv. Put it in the same folder as this script, then in RStudio: Session > Set Working Directory > To Source File Location.
# Or edit this path and remove the first #:

# setwd("path/to/your/folder")

# install.packages("fixest")

library(dplyr)
library(MatchIt)
library(estimatr)
library(fixest)

# This tutorial moves from simple DD comparisons to pooled DD, household fixed effects, and a short matching extension. It is adapted from the KKS Stata tutorial, but streamlined for R.

###################################################################################################
# Import the 1991–1998 household panel data from CSV

hh_9198 <- read.csv("hh_9198.csv")

# Notice how this data set shows repeated observations for each year for each household unit. This is called a panel data set in 'long-panel' format.

# First to illustrate the simplest version of DD, we compare each household's change in expenditure from 1991 to 1998 across treated and control groups. 

# To do that, we create a one-row-per-household change score from the 'long panel' to 'wide panel' format. This reshaping step is only needed for the introductory t-test approach. Later we will use long panel format. Wide format has repeated observations as new columns instead of rows, as you will see.

# Send the data to a different data.frame for manipulation

simple_dd <- hh_9198

# Start building a one-row-per-household dataset (wide-panel) for the simple DD t-tests. First, keep expenditure only in the baseline year so we can carry each household's 1991 expenditure forward and later compare it to 1998.

simple_dd <- simple_dd %>%
  mutate(exptot0 = if_else(year == 0, exptot, NA_real_))

# Copy the baseline expenditure (91) to every household-year row to make later differences straightforward. New variable exptot91.

simple_dd <- simple_dd %>%
  group_by(nh) %>%
  mutate(exptot91 = max(exptot0, na.rm = TRUE)) %>%
  ungroup()

# Keep follow-up observations only, because the change score calculations require a single row per household. This deletes half the dataset.

simple_dd <- simple_dd %>%
  filter(year == 1)

# Add log transform variables (remember our outcome variable is skewed and we want to normalize it) and a variable for their difference between the two survey years.

simple_dd <- simple_dd %>%
  mutate(
    lexptot91 = log1p(exptot91),
    lexptot98 = log1p(exptot),
    lexptot9891 = lexptot98 - lexptot91 #this column captures the difference across time 91 to 98
  )

# Now we run the t-test and compare expenditure gains for households with a male participant to the comparison group.

tt_dmmfd <- t.test(lexptot9891 ~ dmmfd, data = simple_dd, var.equal = TRUE)
print(tt_dmmfd)

# Compare expenditure gains for households with a female participant to the comparison group.

tt_dfmfd <- t.test(lexptot9891 ~ dfmfd, data = simple_dd, var.equal = TRUE)
print(tt_dfmfd)

# Summary Simple DD T-Tests – Households with a male participant gained about the same as other households (0.185 vs 0.212 log points, p = 0.55), whereas households with a female participant gained roughly 11 percent more than other households (0.259 vs 0.147 log points, p = 0.002). Both groups' expenditure rose over time, so the DD question is whether one group rose more than the other. These are raw comparisons with no adjustment yet.

# The usual interpretation is that microcredit relaxed a more binding constraint for women and that women's control over borrowing translated more directly into household expenditure gains. The DD estimate shows the pattern; the underlying mechanism is theoretical (a formal research hypothesis).

# Remember the assumption from class: DD only identifies the ATT if the groups would have followed parallel trends without treatment. With only two survey waves we cannot check whether the groups were moving together beforehand, so every DD estimate in this tutorial rests on an assumption we cannot test here.

###################################################################################################
# Prepare the full panel for pooled difference-in-differences regression analysis.

# The simple t-tests above worked with one change score per household. Now we move back to the full long panel so we can estimate DD with regression and also account for other variables. This lets us write the design in the familiar Treat + Post + Treat×Post equation form, add controls, and then later extend the same setup to fixed effects.

hh_panel <- hh_9198

# Create new log transformed outcome variables for analysis same as before.

hh_panel <- hh_panel %>%
  mutate(
    lexptot = log1p(exptot),
    lnland = log1p(hhland / 100)
  )

# Check how treatment status changes between 1991 and 1998. We want to know how stable the treatment indicator is over time. Households are not staying cleanly treated and untreated necessarily.

hh_9198 %>%
  group_by(nh) %>%
  summarise(pre_m = dmmfd[year == 0], post_m = dmmfd[year == 1],
            pre_f = dfmfd[year == 0], post_f = dfmfd[year == 1]) %>%
  summarise(male_drop = sum(pre_m == 1 & post_m == 0, na.rm = TRUE),
            male_gain = sum(pre_m == 0 & post_m == 1, na.rm = TRUE),
            male_stay = sum(pre_m == 1 & post_m == 1, na.rm = TRUE),
            female_drop = sum(pre_f == 1 & post_f == 0, na.rm = TRUE),
            female_gain = sum(pre_f == 0 & post_f == 1, na.rm = TRUE),
            female_stay = sum(pre_f == 1 & post_f == 1, na.rm = TRUE))

# This diagnostic shows that treatment status changes across waves, especially for female participation (181 households gained a female participant and 33 dropped). That means the raw treatment indicators are not stable group labels over time, so we will rebuild treatment status using 1998 participation to create a consistent DD treatment indicator. Anyone participating in 1998 counts as treated in both years, and anyone who dropped out by 1998 counts as control in both years.

# Notice the stay counts: 254 of the 435 female-treated households and 133 of the 178 male-treated households were already participating in 1991. So 1991 is a baseline year, but it is not a clean pre-treatment year for many households, and the DD compares growth after 1991 rather than before and after first exposure to the program.

# Create temporary indicators for 1998 participation.

hh_panel <- hh_panel %>%
  mutate(
    dmmfd1 = as.integer(dmmfd == 1 & year == 1),
    dfmfd1 = as.integer(dfmfd == 1 & year == 1)
  )

# Carry the 1998 participation status back to both years so treatment-group membership is defined consistently for DD.

hh_panel <- hh_panel %>%
  group_by(nh) %>%
  mutate(
    dmmfd98 = max(dmmfd1, na.rm = TRUE),
    dfmfd98 = max(dfmfd1, na.rm = TRUE)
  )

# Form the treatment-by-post interactions required for the DD specification.

hh_panel <- hh_panel %>%
  ungroup() %>%
  mutate(
    dmmfdyr = dmmfd98 * year,
    dfmfdyr = dfmfd98 * year
  )

# Drop temporary variables.

hh_panel <- hh_panel %>%
  select(-dmmfd1, -dfmfd1)

# Check who is in each comparison group. Control here only means no participant of that sex: 351 of the 648 male comparison households have a female participant, and 94 of the 391 female comparison households have a male participant, so these estimates are not participants versus pure nonparticipants.

with(filter(hh_panel, year == 1), table(dmmfd98, dfmfd98))

# This will be our test. Basic pooled DD model for households with a male participant. No fixed effects yet. In the equation from class, year is Post (0 = 1991, 1 = 1998), dmmfd98 is Treat, and dmmfdyr is Treat×Post, so the coefficient on dmmfdyr is the DD estimate. Standard errors are clustered by household and are robust to heteroskedasticity, those are the extra options we have specified below.

basic_male_reg <- lm_robust(lexptot ~ year + dmmfd98 + dmmfdyr,
  data = hh_panel,
  clusters = nh,
  se_type = "stata"
)
summary(basic_male_reg)

# Basic pooled DD model for households with a female participant. Notice the coefficient on dfmfdyr is 0.111, exactly the difference between the two means in the t-test above, because this regression is the same comparison written as an equation.

basic_female_reg <- lm_robust(lexptot ~ year + dfmfd98 + dfmfdyr,
  data = hh_panel,
  clusters = nh,
  se_type = "stata"
)
summary(basic_female_reg)

# Now we are going to add some varying control variables. Full pooled DD model with demographics, asset controls, survey weights, and cluster-robust SEs by household.

full_male_reg <- lm_robust(
  lexptot ~ year + dmmfd98 + dmmfdyr + sexhead + agehead + educhead +
    lnland + vaccess + pcirr + rice + wheat + milk + oil + egg,
  data = hh_panel,
  weights = weight,
  clusters = nh,
  se_type = "stata"
)
summary(full_male_reg)

# Side note: Inspect the residual pattern from plain weighted OLS. Robust / clustered SEs adjust the inference, not the residual plot itself.

plain_male <- lm(
  lexptot ~ year + dmmfd98 + dmmfdyr + sexhead + agehead + educhead +
    lnland + vaccess + pcirr + rice + wheat + milk + oil + egg,
  data = hh_panel,
  weights = weight
)

# you will see the dispersion pattern for heteroskedasticity here

plot(
  fitted(plain_male),
  resid(plain_male),
  xlab = "Fitted log expenditure",
  ylab = "Residuals",
  main = "Residuals vs Fitted (plain weighted OLS)"
)
abline(h = 0, col = "red", lwd = 2)

# Now run the full pooled DD model for households with a female participant with controls and weights.

full_female_reg <- lm_robust(
  lexptot ~ year + dfmfd98 + dfmfdyr + sexhead + agehead + educhead + lnland + vaccess + pcirr + rice + wheat + milk + oil + egg,
  data = hh_panel,
  weights = weight,
  clusters = nh,
  se_type = "stata"
)
summary(full_female_reg)

# Summary Pooled DD Regressions – The basic pooled regressions reproduce the simple DD result: no clear male effect (-0.026, p = 0.52) and a positive female interaction (0.111, p = 0.002). In the full model the female interaction shrinks to 0.051 and loses significance (p = 0.27), while the male interaction stays small (-0.042, p = 0.49). Pooled DD still leaves unobserved household differences in the error term (we haven't accounted for fixed effects yet).

###################################################################################################
# Fixed-effects DD with fixest

# We are running fixed effects now because it removes all time-invariant household-specific heterogeneity, not just an average treated/control difference, which is what the DD alone accomplishes.

# We use fixest::feols() because it handles household fixed effects, clustering, and weights in one place. We keep the treatment main effect in the formula so the code matches the DD equation from class. With household fixed effects, time-invariant variables like dmmfd98 and dfmfd98 are absorbed (dropped from the model, you will see).

# Estimate household fixed effects for households with a male participant with the basic DD structure. "| nh" tells the model to control for household fixed effects. That means each household gets its own baseline level, so the model focuses on changes within the same household over time.

fe_male_basic <- feols(
  lexptot ~ year + dmmfd98 + dmmfdyr | nh,
  data = hh_panel,
  vcov = ~nh
)
summary(fe_male_basic)

# Notice dmmfd98 gets dropped: this is the household's male-participation indicator based on 1998 status. Once we copy it onto both years, each household has the same value in 1991 and 1998: either 0 in both rows or 1 in both rows. Because it never changes within household, the household fixed effects absorb it. In other words, it is time invariant.

# Estimate household fixed effects for households with a female participant with the basic DD structure. Notice 0.111 again: with two waves, a balanced panel, and no covariates, the t-test, the pooled regression, and the fixed-effects regression all give the same DD estimate.

fe_female_basic <- feols(
  lexptot ~ year + dfmfd98 + dfmfdyr | nh,
  data = hh_panel,
  vcov = ~nh
)
summary(fe_female_basic)

# Add covariates to the male-participant fixed-effects specification to control for time-varying factors.

fe_male_full <- feols(
  lexptot ~ year + dmmfd98 + dmmfdyr + sexhead + agehead + educhead + lnland + vaccess + pcirr + rice + wheat + milk + oil + egg | nh,
  data = hh_panel,
  vcov = ~nh
)
summary(fe_male_full)

# Add covariates to the female-participant fixed-effects specification to control for time-varying factors.

fe_female_full <- feols(
  lexptot ~ year + dfmfd98 + dfmfdyr + sexhead + agehead + educhead + lnland + vaccess + pcirr + rice + wheat + milk + oil + egg | nh,
  data = hh_panel,
  vcov = ~nh
)
summary(fe_female_full)

# Summary Household Fixed Effects – With household fixed effects and covariates, the male interaction remains indistinguishable from zero (0.005, p = 0.90), and the female interaction is positive and significant (0.091, p = 0.014). The female effect is consistent with a within-household DD effect for women if parallel trends holds. Following KKS, these models do not use survey weights, so they are not a direct comparison to the full pooled models above.

# This trimmed version skips the cross-sectional and first-difference detours from the book and moves straight to matching.

###################################################################################################
# Propensity score DD combo

# KKS only trim to common support here, while we also match and weight the regression, so our estimates will differ from the book's (female 0.122 here vs 0.093 in KKS).

# Prepare the male sample at baseline so propensity scores use 1991 covariates. Remember from above that 1991 is a baseline but not fully pre-treatment, because many households were already participating.

male_baseline <- hh_panel %>% filter(year == 0)

# Estimate a probit (this is a regression model where the DV is binary) propensity-score model using baseline covariates. The individual coefficients are not the main focus here; overlap and balance are. You will see a "non-integer #successes" warning, which just comes from using weights in glm and does not stop the model.

male_ps_model <- glm(dmmfd98 ~ sexhead + agehead + educhead + lnland + vaccess + pcirr + rice + wheat + milk + oil + egg,
  data = male_baseline,
  family = binomial("probit"),
  weights = weight
)

# Store each household's propensity score for matching.

male_baseline <- male_baseline %>%
  mutate(ps98 = predict(male_ps_model, type = "response"))

# Define the common support. Following the book, as in Lab 2, we keep only controls whose propensity scores fall within the range of the treated scores, so we don't match treated households to non-comparable controls. This one-sided trim keeps all treated households and drops 69 of the 648 male controls.

male_lo <- min(male_baseline$ps98[male_baseline$dmmfd98 == 1])
male_hi <- max(male_baseline$ps98[male_baseline$dmmfd98 == 1])

cat("Common support (treated range):", male_lo, male_hi, "\n")

# Trim the sample to the common support region before matching.

male_cs <- male_baseline %>%
  filter(ps98 >= male_lo, ps98 <= male_hi)

# Run nearest-neighbour matching with replacement to pair treated households with comparable controls.

male_match <- matchit(
  dmmfd98 ~ sexhead + agehead + educhead + lnland + vaccess + pcirr + rice + wheat + milk + oil + egg,
  data = male_cs,
  method = "nearest",
  distance = male_cs$ps98,
  replace = TRUE,
  ratio = 1,
  estimand = "ATT"
)

# Inspect the balance report. Distance balance improves sharply, but covariate balance is mixed: seven of the eleven covariates still show standardized mean differences above 0.1 after matching, and educhead, pcirr, rice, and egg get worse.

summary(male_match)

# Extract the matched dataset and save the MatchIt weights for later use.

male_matched <- match.data(male_match) %>%
  rename(match_weight = weights)

# As a supplementary check, compare baseline log expenditure between matched treated and control households using the matching weights. This is not the DD estimate; it is just a quick post-matching balance check on the outcome. Basically there should be little difference between the groups.

male_psm_lm <- lm_robust(lexptot ~ dmmfd98,
  data = male_matched,
  weights = match_weight,
  se_type = "HC3"
)
summary(male_psm_lm)

# Merge the matching weights back into the full panel and form product weights for DD estimation.

male_sample <- hh_panel %>%
  inner_join(select(male_matched, nh, match_weight), by = "nh") %>%
  mutate(psm_weight = match_weight * weight)

# Estimate the DD fixed-effects model on the matched male sample using the combined weights.

male_psm_fe <- feols(
  lexptot ~ year + dmmfd98 + dmmfdyr + sexhead + agehead + educhead + lnland + vaccess + pcirr + rice + wheat + milk + oil + egg | nh,
  data = male_sample,
  weights = ~psm_weight,
  vcov = ~nh
)
summary(male_psm_fe)

# Repeat the propensity-score workflow for female participants using the baseline covariates.

female_baseline <- hh_panel %>% filter(year == 0)

# Estimate female propensity scores using the same baseline covariates.

female_ps_model <- glm(
  dfmfd98 ~ sexhead + agehead + educhead + lnland + vaccess + pcirr + rice + wheat + milk + oil + egg,
  data = female_baseline,
  family = binomial("probit"),
  weights = weight
)

# Store the predicted propensity score that will drive matching.

female_baseline <- female_baseline %>%
  mutate(ps98 = predict(female_ps_model, type = "response"))

# Define the common support the same way: keep only controls within the range of the treated propensity scores. This drops 26 of the 391 female controls and keeps one treated household whose score is above every control's.

female_lo <- min(female_baseline$ps98[female_baseline$dfmfd98 == 1])
female_hi <- max(female_baseline$ps98[female_baseline$dfmfd98 == 1])

cat("Common support (treated range):", female_lo, female_hi, "\n")

# Trim to the common support region before matching.

female_cs <- female_baseline %>%
  filter(ps98 >= female_lo, ps98 <= female_hi)

# Match treated and control households using the same nearest-neighbour design.

female_match <- matchit(
  dfmfd98 ~ sexhead + agehead + educhead + lnland + vaccess + pcirr + rice + wheat + milk + oil + egg,
  data = female_cs,
  method = "nearest",
  distance = female_cs$ps98,
  replace = TRUE,
  ratio = 1,
  estimand = "ATT"
)

# Review balance diagnostics for the female matching exercise. Distance balance improves dramatically, but agehead, egg, and sexhead still show standardized mean differences above 0.1 after matching (0.12, -0.21, and -0.11).

summary(female_match)

# Extract the matched female dataset and save the MatchIt weights.

female_matched <- match.data(female_match) %>%
  rename(match_weight = weights)

# As a supplementary check, compare baseline log expenditure between matched treated and control households using the matching weights. This is not the DD estimate; it is just a quick post-matching balance check on the outcome. Basically there should be little difference between the groups.

female_psm_lm <- lm_robust(
  lexptot ~ dfmfd98,
  data = female_matched,
  weights = match_weight,
  se_type = "HC3"
)
summary(female_psm_lm)

# Merge the matching weights back to the panel and create combined weights for DD estimation.

female_sample <- hh_panel %>%
  inner_join(select(female_matched, nh, match_weight), by = "nh") %>%
  mutate(psm_weight = match_weight * weight)

# Estimate the DD fixed-effects model on the matched female sample using the combined weights.

female_psm_fe <- feols(
  lexptot ~ year + dfmfd98 + dfmfdyr + sexhead + agehead + educhead + lnland + vaccess + pcirr + rice + wheat + milk + oil + egg | nh,
  data = female_sample,
  weights = ~psm_weight,
  vcov = ~nh
)
summary(female_psm_fe)

# Summary DD with Propensity-Score Matching – The matched baseline comparisons are not significant (male 0.032, p = 0.42; female -0.033, p = 0.39), which is what we want from a balance check. In the matched fixed-effects DD models, matching does not recover an effect for male participation (0.014, p = 0.87), while the female estimate remains positive and significant (0.122, p = 0.032). Some covariates remain imbalanced after matching, especially in the male sample, so these estimates still lean on the covariates in the regression.

# General Summary: Across these specifications, the male treatment effect stays small and statistically indistinguishable from zero. The female treatment effect is more sensitive to specification: it is positive throughout and statistically significant in the t-test, the basic models, the fixed-effects model with covariates, and the matched fixed-effects model, but not in the full pooled model. The overall lesson is the same as in KKS: women's borrowing shows stronger evidence of positive expenditure effects than men's borrowing. Keep the limits in mind, though: 1991 is not a clean pre-treatment year, and we cannot test parallel trends with two waves.
