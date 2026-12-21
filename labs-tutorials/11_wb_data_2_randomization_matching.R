###################################################################################################

# World Bank Data Tutorial 2: Randomization and Matching
# Travis Whetsell
# 11/04/2026

# Program purpose: This tutorial uses a Bangladesh microcredit case to study whether expanding access to credit for poor, land-poor households can improve household welfare.

# Real program structure:
#   - Eligibility was based largely on landholding.
#   - Borrowing voluntary among eligible households 
#   - The program was gender-segregated
#        - men joined men's borrowing groups and women joined women's borrowing groups.
#   - A household can therefore have a female participant, a male participant, or neither, regardless of the sex of the household head.

# Theory of change: The policy is meant to relax credit constraints. If households can borrow, they may invest in small-scale productive activity, smooth consumption, and increase spending on food and other household needs. The core welfare outcome used here is household per-capita total expenditure.

# Female versus male participation motivation: This case also asks whether it matters who in the household receives access to microcredit. The motivating hypothesis is not just that credit raises welfare, but that credit delivered through women may affect household outcomes differently than credit delivered through men.

# A common program-theory argument is that women may be more likely to direct additional resources toward food consumption, children's needs, and other household welfare outcomes, while men and women may also differ in the kinds of activities they finance and in their bargaining power within the household. That is why the tutorial keeps female participation (dfmfd) and male participation (dmmfd) separate rather than collapsing them into one generic treatment indicator.

# Real design versus teaching simplification: The survey data are real, and the village exposure variables are constructed from those real data. What is simplified in the opening "randomization" section is the identification story: the book asks us to reason as if village program placement had been truly randomized, even though that was not the literal historical assignment process in the original study.

# Expected outcomes:
#   - Village program placement variables (progvill*) should be weakly positive 
#        - if simply having access to the program improves average village outcomes.
#   - Household participation variables (dfmfd, dmmfd) should be more directly positive 
#          - if actual borrowing improves household welfare.
#   - An expectation is that female participation may have effects at least as large as, and sometimes larger than, male participation on household welfare measures.
#   - Once placement and participation are included together, participation is meant to capture the more direct treatment effect, while placement captures any remaining access or spillover effect.

# Key variable definitions:
#   - progvillf/progvillm: village-level exposure indicators made from female/male participation
#   - dfmfd/dmmfd: the household has a female/male microcredit participant
#   - sexhead: sex of household head (1 = male, 0 = female)
#   - lexptot: log of household per-capita total expenditure
#   - lnland: log of household landholding
#   - vill: constructed village identifier from thanaid and villid

# Workflow note: The opening section follows the book's workflow: we start with village-level program placement as the assignment-like layer, then move down to household participation. This separates village access from household take-up.

###################################################################################################

# Set your working directory to the folder that contains this script and hh_98.csv. In RStudio: Session > Set Working Directory > To Source File Location. Or edit the path below to point to your folder.

# Data: download the CSV files from the World Bank - https://microdata.worldbank.org/index.php/catalog/436/get-microdata
# This script needs hh_98.csv. Put it in the same folder as this script, then in RStudio: Session > Set Working Directory > To Source File Location.
# Or edit this path and remove the first #:

# setwd("path/to/your/folder")

# Import the survey microdata once so both analyses use the same object

hh <- read.csv("hh_98.csv")

# Prepare core variables that appear in every specification

hh$lexptot <- log1p(hh$exptot) # note log1p does +1 automatically, We add 1 because log(0) is undefined, so log(x + 1) keeps zero values in the data (they become log(1) = 0).
hh$lnland <- log1p(hh$hhland / 100)

###################################################################################################
# Randomization

# Study note: The first task is to set up whether a village has program exposure. In the teaching setup, village placement is treated as the closest thing to "random" assignment, whereas household participation is a later, "voluntary" choice. 

# That is why the tutorial starts by building village-level indicators before any household-level participation models.

# Create dummy for microcredit program placement in villages: one for male programs and the other for female programs. Thana is an administrative unit. villid only runs 1-4 within each thana, so we combine it with thanaid to get a unique village identifier (104 villages).

hh$vill <- hh$thanaid * 10 + hh$villid
hh$progvillf <- ave(hh$dfmfd, hh$vill, FUN = max)
hh$progvillm <- ave(hh$dmmfd, hh$vill, FUN = max)

# Study note: If program placement were randomized across villages, the simplest estimator of the placement effect would be a treated-vs-control comparison in means. That is why the workflow starts with t-tests before moving to regression. Under the book's "as-if" randomized village assignment setup, the t-test difference in means is interpreted as the causal impact of village program placement.

# Compare log expenditures across female program villages with a t-test.

t.test(lexptot ~ progvillf, data = hh, var.equal = TRUE)

# Compare log expenditures across male program 'villages' with a t-test.

t.test(lexptot ~ progvillm, data = hh, var.equal = TRUE)

# Alternatively we can run the same thing using a simple regression of log expenditures on program village status. We can do it for both.

summary(lm(lexptot ~ progvillf, data = hh))
summary(lm(lexptot ~ progvillm, data = hh))

# The t-test suggests a weak positive effect (about 0.13 log points, p = 0.045), but only 7 of 104 villages have no female program, so the comparison group is tiny and the result is not significant once standard errors are clustered by village (p = 0.24).

# The intercept (8.329) equals the t-test's "mean in group 0" (non-program villages), and the progvillf coefficient (0.130) is the difference between the two t-test means (8.458 - 8.329), so the regression and the t-test are the same comparison.

# If program placement had truly been randomly assigned, the two groups would differ only by chance before the program, so this simple difference in means would already be an unbiased estimate of the causal effect and we would basically be done!!!

###################################################################################################
# Shift to Non-Random Assumption

# Here is the critical transition. Since we lack random assignment, then simple household t-tests are no longer enough for causal interpretation.

# Control variables (covariates) are added to show how the results change given we know that the village assignment is not random. There are differences between treated and untreated groups. 

# Side note: Survey weights are also included because the data come with survey weights. When you add weights = weight, each observation’s influence on the estimated coefficients is proportional to its weight. They adjust for unequal sampling probabilities (e.g., oversampling of small villages or households). They ensure results represent the whole population, not just the sample.

# As you will see after running the regressions below, progvillf is no longer significant once we add controls (progvillm was not significant to begin with).

# remember this is how to install a package install.packages("estimatr")

library(estimatr) # we need this to do lm_robust

summary(lm_robust(lexptot ~ progvillm + sexhead + agehead + educhead + lnland + vaccess + pcirr + rice + wheat + milk + oil + egg, data   = hh, weights = weight, se_type = "HC1"))

summary(lm_robust(lexptot ~ progvillf + sexhead + agehead + educhead + lnland + vaccess + pcirr + rice + wheat + milk + oil + egg, data   = hh, weights = weight, se_type = "HC1"))

# Once we add controls and survey weights, neither placement effect is significant (progvillm = -0.061, p = 0.13; progvillf = -0.046, p = 0.66), so the weak positive female-village result from the t-test does not survive adjustment for observable differences between villages.

###################################################################################################
# Village to Household 

# Next we move from village placement to household participation. This is where selection concerns become more serious. Access can be village-level, take up can be biased by covariates

# t-tests results show insignificant household level effects

print(t.test(lexptot ~ dfmfd, data = hh, var.equal = TRUE))
print(t.test(lexptot ~ dmmfd, data = hh, var.equal = TRUE))

# Run a simple regression of log expenditures on male/female participation

summary(lm(lexptot ~ dfmfd, data = hh))
summary(lm(lexptot ~ dmmfd, data = hh))

# Run the expanded female/male participation regression with sampling weights and also include a variety of control variables that might be relevant

summary(lm_robust(lexptot ~ dfmfd + sexhead + agehead + educhead + lnland + vaccess + pcirr + rice + wheat + milk + oil + egg, data   = hh, weights = weight, se_type = "HC1"))

summary(lm_robust(lexptot ~ dmmfd + sexhead + agehead + educhead + lnland + vaccess + pcirr + rice + wheat + milk + oil + egg, data   = hh, weights = weight, se_type = "HC1"))

# With controls and weights, female participation is marginally significant (dfmfd = 0.065, p = 0.061) while male participation shows no effect (dmmfd = -0.014, p = 0.77); the female estimate rises from because borrowers have less land and education, so the "un-controlled" comparison understated the effect.

# Putting participation (household) and placement (village) in the same regression is meant to separate two channels: the effect of living where the program is available, and the effect of actually participating once the program is available. Note that adding placement does not solve selection into participation: households still choose whether to borrow, so the participation coefficient can still be biased by unobserved differences.

summary(lm_robust(lexptot ~ dfmfd + progvillf + sexhead + agehead + educhead + lnland + vaccess + pcirr + rice + wheat + milk + oil + egg, data   = hh, weights = weight, se_type = "HC1"))

summary(lm_robust(lexptot ~ dmmfd + progvillm + sexhead + agehead + educhead + lnland + vaccess + pcirr + rice + wheat + milk + oil + egg, data   = hh, weights = weight, se_type = "HC1"))

# Restricting to program villages answers a narrower question: among households that had access, do participants differ from nonparticipants? This reduces the simpler access-versus-no-access comparison and focuses more directly on take-up.

# Now, see if program participation matters for households living in program villages. Start with the simple model, and restrict the sample to program villages. In other words, here we are creating a subset of the data with only participating villages.

summary(lm_robust(lexptot ~ dfmfd, data = subset(hh, progvillf == 1), weights = weight, se_type = "HC1"))

# Now regress the extended model (that is, including other variables that influence the total expenditures):

summary(lm_robust(lexptot ~ dfmfd + sexhead + agehead + educhead + lnland + vaccess + pcirr + rice + wheat + milk + oil + egg, data = subset(hh, progvillf == 1), weights = weight, se_type = "HC1"))

# Focus on male participants within male program villages only

summary(lm_robust(lexptot ~ dmmfd + sexhead + agehead + educhead + lnland + vaccess + pcirr + rice + wheat + milk + oil + egg, data = subset(hh, progvillm == 1), weights = weight, se_type = "HC1"))

# The spillover check excludes participants and asks whether nonparticipants benefit merely from living in treated villages. This is a program-study question, not just a statistical one, because many interventions can affect nearby nonparticipants through local markets, norms, or infrastructure.

# Measuring Spillover Effects of Microcredit Program Placement. This exercise investigates whether program placement in villages has any impact on nonparticipants. This test is similar to what was done at the beginning, but it excludes program participants. Start with the simple model and restrict the sample to nonparticipants. The result does not show any spillover effects.

# Female program placement, among households without a female participant

summary(lm_robust(lexptot ~ progvillf, data = subset(hh, dfmfd == 0), weights = weight, se_type = "HC1"))

# Male program placement, among households without a male participant

summary(lm_robust(lexptot ~ progvillm, data = subset(hh, dmmfd == 0), weights = weight, se_type = "HC1"))

# full model program placement in villages shows no spillover effect after other variables are controlled for

summary(lm_robust(lexptot ~ progvillf + sexhead + agehead + educhead + lnland + vaccess + pcirr + rice + wheat + milk + oil + egg, data = subset(hh, dfmfd == 0), weights = weight, se_type = "HC1"))

###################################################################################################
# Propensity Score Matching

# The logic changes again here. Up to this point we have been using a single post-treatment cross section from 1998. That means we do not yet have a true before-and-after setup for the same households. Matching is one of the main tools we can use in that restricted-data situation.

# In simple terms, PSM is the "best comparison group we can build from one post-treatment survey" approach. Household participation is not randomly assigned, so we try to compare participants to nonparticipants who look similar on observed background and village characteristics.

# This is also why next week's DD lesson is cleaner. Once we use the combined 1991/1998 data, we can bring real baseline information into the design instead of relying only on one post-treatment cross section.

# The basic idea behind propensity score matching (PSM) is to match each participant with a similar nonparticipant and then measure the average difference in the outcome variable between the participants and the nonparticipant. This exercise illustrates how to implement PSM in R with the MatchIt package.

# install.packages("MatchIt")
# install.packages("optmatch") # needed for method = "full" below

library(MatchIt)

# We estimate a probit propensity score for female participation (dfmfd) with sampling weights, trim to the region of common support, and then compare several matching methods: nearest neighbor, nearest neighbor with a caliper, full matching, and Mahalanobis matching on the covariates directly.

# Use a copy of the data prepared above (it already has lexptot, lnland, and the unique village identifier vill, which we need for clustering later).

df <- hh

# Discussion point: 97 households have both a female and a male participant. Because we compare on dfmfd only, the comparison group (dfmfd == 0) includes some households with male borrowers.

# Because this is the 1998 cross section, these covariates are not the same thing as true 1991 baseline controls. In this lesson we use them as observed background and village-context variables that may help explain who joined the program. Later, with the 1991/1998 combined data, we can do this more cleanly.

# The propensity model uses covariates that plausibly shape both program participation and household expenditure. That is the core program-study reason for these controls: they are meant to proxy the observable selection process into participation. Ideally these would be measured before treatment. Because they come from 1998, some could have been affected by borrowing itself (landholding is the obvious example, and it was also the eligibility rule), which is a limitation of matching on a post-treatment cross section.

# create propensity score with a generalized linear model using probit. Probit is used because it is a model for when the DV is 0/1 (binomial family), just like logit. Weights here are our sampling weights from the data. You will see the warning "non-integer #successes in a binomial glm!". That is expected: survey weights are not whole numbers. The coefficients are fine.

ps  <- glm(dfmfd ~ sexhead + agehead + educhead + lnland + vaccess + pcirr +rice + wheat + milk + oil + egg,
           data=df,
           family=binomial("probit"),
           weights=weight)
summary(ps)

# The summary shows which observed characteristics predict participation. Remember, with true randomization none of these covariates would predict treatment. Here lower education and less land predict participation, which is what we would expect given the landholding-based eligibility rule.

# now save the propensity score to the data set. This propensity score is the distance metric that MatchIt uses to find neighbors. So the whole matching hinges on that glm model above.

df$ps98 <- predict(ps, type="response")

# Common support is a design check. We only want to compare treated households to untreated households that look realistically comparable on the estimated propensity to participate.

# Print common support range. Common support is the overlap region of the propensity score where treated and controls both exist. Following the book, we keep only controls whose propensity scores fall within the range of the treated scores, so we don’t match treated households to “non-comparable” controls. This drops 5 controls. Note that this one-sided trim keeps all treated households, including 9 whose scores are above every control’s.

lo <- min(df$ps98[df$dfmfd==1])
hi <- max(df$ps98[df$dfmfd==1])
sprintf("[%.8f, %.8f]", lo, hi)

# subset data based on common support area

df_cs <- subset(df, ps98 >= lo & ps98 <= hi)

# Nearest-neighbor matching: for each participant, find the most similar nonparticipant on the propensity score.

# Note on survey weights: we used the sampling weights to estimate the propensity score, but the matched-data regressions below use only the matching weights. To carry the survey weights through, you could add s.weights = "weight" to matchit(). We keep it simpler here.

# now run the Nearest Neighbor matching technique

m_nn <- matchit(dfmfd ~ sexhead + agehead + educhead + lnland + vaccess + pcirr +rice + wheat + milk + oil + egg,
                data=df_cs,
                method="nearest",
                distance=df_cs$ps98,
                replace=TRUE,
                ratio=1,
                estimand="ATT")
summary(m_nn)

# Rules of thumb for the Std. Mean Diff (SMD): <= 0.10 well balanced, 0.10-0.25 okay, >= 0.25 needs work. Var. Ratio should be close to 1.

# Before matching ("All Data") there are big gaps: lnland (-0.585), educhead (-0.372), and the propensity score (distance) itself (0.556). After matching ("Matched Data") the distance gap is essentially zero and lnland (0.05) and educhead (-0.11) are much better. Most SMDs are now at or below 0.10, but agehead (0.19) and egg (0.13) are still above 0.10, so balance is good but not perfect.

# now that we have our matchit object m_nn we can switch back to inference in estimatr

md <- match.data(m_nn)

fit <- lm_robust(lexptot ~ dfmfd, data = md, weights = weights, se_type = "HC3")
summary(fit)

# We can see here that the impact estimate is positive, significant, around 0.136 log points. Because the outcome is in logs, the percent difference is exp(0.136) - 1, or about 14.5% higher per-capita expenditure.

exp(coef(fit)["dfmfd"]) - 1

# lets see how many were kept as treated and control

c(treat = sum(md$dfmfd==1 & md$weights>0),
  contr = sum(md$dfmfd==0 & md$weights>0))

# The caliper approaches imposes a maximum acceptable distance between treated and control units. Substantively, this says "only compare households if they are close enough on the observed selection process." lets try out the caliper option now, where we will decrease the caliper radius and make the match tighter.

# Units matter: by default MatchIt measures the caliper in standard deviations of the propensity score. std.caliper = FALSE puts it in raw propensity-score units (0.001 = one tenth of a percentage point), which is how the Stata version in the book defines it.

m_cal <- matchit(dfmfd ~ sexhead + agehead + educhead + lnland + vaccess + pcirr +rice + wheat + milk + oil + egg,
                data=df_cs,
                method="nearest",
                distance=df_cs$ps98,
                replace=TRUE,
                ratio=1,
                caliper = 0.001,
                std.caliper = FALSE,
                estimand="ATT")
summary(m_cal)

md_cal <- match.data(m_cal)
fit_cal <- lm_robust(lexptot ~ dfmfd, data = md_cal, weights = weights, se_type = "HC3")
summary(fit_cal)
exp(coef(fit_cal)["dfmfd"]) - 1

# With the caliper, ATT = 0.121 on lexptot, about 12.8% higher per-capita expenditure for treated vs. matched controls. SE (HC3) = 0.041, t = 2.94, p = 0.003, so still significant at the 1% level. The estimate is a bit smaller than plain NN (0.136).

# Two things to notice. First, the caliper dropped 117 of the 595 treated households that had no control close enough, so this estimate is no longer the ATT for all participants; it is the effect for the 478 participants who have a close match. Second, a tighter match on the propensity score does not guarantee better covariate balance: check summary(m_cal) and note that agehead (0.24), egg (0.16), and educhead (-0.13) are still above 0.10.

# lets see how many were kept. Notice how restrictive the caliper setting is on the N.

c(n_treat = sum(md_cal$dfmfd==1 & md_cal$weights>0),
  n_contr = sum(md_cal$dfmfd==0 & md_cal$weights>0))

# Full matching is useful in the lesson because it highlights a different tradeoff: instead of forcing strict 1:1 pairs, it tries to use most observations while weighting them to improve balance.

# Lets try full matching now. This is the next most common type of matching to do. It typically achieves strong balance, uses (almost) all observations, and avoids heavy dropping/reuse of controls by assigning weights instead of strict 1:1 pairs. Full matching requires the optmatch package (see install note above).

m_full <- matchit(dfmfd ~ sexhead + agehead + educhead + lnland + vaccess + pcirr +rice + wheat + milk + oil + egg,
              data      = df_cs,
              method    = "full",
              distance  = df_cs$ps98,
              estimand  = "ATT")
summary(m_full)

md_full <- match.data(m_full)  # has matching weights in `weights`
fit_full <- lm_robust(lexptot ~ dfmfd, data = md_full, weights = weights, se_type = "HC3")
summary(fit_full)

# note, we have been using HC3 heteroscedasticity robust standard errors, but households in the same village are not independent, so cluster-robust (CR2) standard errors by village are more appropriate. Cluster on vill (104 unique villages), not villid: villid only takes the values 1-4, so clustering on it would treat the whole sample as 4 clusters.

fit_full1 <- lm_robust(lexptot ~ dfmfd, data = md_full, weights = weights, clusters = vill, se_type = "CR2")
summary(fit_full1)

# Full matching keeps all 595 treated and all 529 controls and gives the best balance so far (only egg, at 0.14, and agehead, at 0.12, are above 0.10). ATT = 0.110 (about 11.6%). With village-clustered CR2 standard errors the SE rises from 0.037 to 0.040, and p rises from 0.003 to 0.007. The estimate is still significant, but clustering is the more honest uncertainty measure.

# The Mahalanobis option is included so that matching does not have to run through a propensity score first. Substantively, this is a robustness check on whether the result depends heavily on the propensity model specification.

# The chapter ends with direct nearest-neighbor matching on the covariates (Mahalanobis distance), 1:1, with replacement, estimating the ATT, without estimating a propensity score first. The point the book is making here is that the other methods used above relied first on the glm model. If that model is misspecified this one will show different results.

m_cov <- matchit(dfmfd ~ sexhead + agehead + educhead + lnland + vaccess + pcirr + rice + wheat + milk + oil + egg,
            data      = df,
            method    = "nearest",
            distance  = "mahalanobis",
            replace   = TRUE,
            ratio     = 1,
            estimand  = "ATT")
summary(m_cov)

# weighted regression on matched data with robust SEs

md_cov  <- match.data(m_cov)
fit_cov <- lm_robust(lexptot ~ dfmfd, data = md_cov, weights = weights, se_type = "HC3")
summary(fit_cov)

# Mahalanobis matching gives ATT = 0.147 (about 15.9%), SE (HC3) = 0.041, p < 0.001, using all 595 treated and 274 matched controls. Only agehead (0.15) is above 0.10 after matching.

# Comparing across methods: NN 0.136, NN with caliper 0.121, full matching 0.110, Mahalanobis 0.147. All are positive and significant, which suggests the female-participation result is not driven by one particular matching choice. Remember, though, that every one of these methods only adjusts for observed covariates. None of them can rule out selection on unobservables.

###################################################################################################
