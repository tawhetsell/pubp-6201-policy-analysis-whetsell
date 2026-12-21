###################################################################################################

# World Bank Data Tutorial 1
# Travis Whetsell           
# 10/27/2026         

# This tutorial illustrates 1) how to conduct some basic descriptive analysis using R, and 2) the limitations of using descriptive statistics to make inferences about causality without the appropriate identification strategies. 3) Conducting initial descriptive analysis is important because it gives you an idea of what things (alternative explanations) might be related to your outcomes of interest, but we will have more tutorial later that uses proper causal identification strategies. 

# Toward the end of the semester, when we have employed proper identification strategies we will see a positive effect of the policy variables (dfmfd and dmmfd) on the outcome variables (exptot). But looking just at the descriptive stats, mean comparisons, and correlations we are going to see opposite results, and basic linear regressions only start to hint at the effects.  

# Note that in order to make comments in an .r script like the one you are reading, place # before the commented text

###################################################################################################

# Install packages if necessary, here install.packages("dplyr") is commented out since you only need to do this once. Load required libraries dplyr for data manipulation. Part of the tidyverse package set. This can also be loaded via tidyverse. dplyr supplies 'verbs' like select(), mutate(), group_by(), summarise(), and across().

# install.packages("dplyr")

# loading your libraries (packages) is typically the first thing in the script, other than commentary

library(dplyr)    

# Download file from world bank website - https://microdata.worldbank.org/index.php/catalog/436/get-microdata 

# Place the data in your folder then set your working directory to that folder, option+command+c copies the path of any file on mac. For windows I think it is ctrl+Shift+c not totally sure. Optional, if you make an R project and put the files in that folder then setwd() is unnecessary. 

# Data: download the CSV files from the World Bank - https://microdata.worldbank.org/index.php/catalog/436/get-microdata
# This script needs hh_91.csv and hh_98.csv. Put them in the same folder as this script, then in RStudio: Session > Set Working Directory > To Source File Location.
# Or edit this path and remove the first #:

# setwd("path/to/your/folder")

# Read CSV file into R. I'm just calling the data set 'df91', which is short for data frame. This uses the base R 'read.csv' function. This data set is a household survey in Bangladesh from 1991 (only for the first year).

df91 <- read.csv("hh_91.csv") 

# Remember you can learn more about R by typing a question mark in front of the command, '?read.csv' for example.

?read.csv

# browseVignettes() pulls up tutorials for all packages installed in your R instance.

browseVignettes()

# Now you can click on the data in the environment window to look at the data frame (notice that clicking it also runs this command): 

View(df91)

# head(df91) shows the first 6 rows. 

head(df91) 

# shows structure (types) of the variables: num has decimals, int are whole numbers

str(df91) 

###################################################################################################
# DATA CONTEXT: df91 is from the KKS exercises (Bangladesh 1991/92). Each row is a household. The codebook is here: https://microdata.worldbank.org/index.php/catalog/436/get-microdata

#   Key variables used below:
#   - agehead: age of the household head (years)
#   - sexhead: sex of the HH head (1 = male, 0 = female) 
#   - educhead: years of schooling of HH head
#   - famsize: household size (number of members)
#   - hhasset: household asset index/value (composite or currency, depends on version)
#   - hhland: household land owned (likely decimals or local units)
#   - exptot / expfd / expnfd: per-capita expenditures (total, food, nonfood)
#   - dfmfd: indicator HH has at least one FEMALE microcredit participant (1/0)
#   - dmmfd: indicator HH has at least one MALE microcredit participant (1/0)
#   - vaccess: village has all-weather road (1/0)
#   - pcirr: proportion of land irrigated in village (0-1)
#   - rice, wheat, oil, etc.: village price variables for staples
###################################################################################################

# The following is the base R function for summarizing a data frame. It summarizes the first 20 columns, specifies 2 digit stats and prints the results in the console.

summary(df91[, 1:20], digits = 2)

# The above can't select target statistics, if you want to do that you have to use other options. The psych package gives the stats you usually want.

#install.packages("psych")

library(psych)

# summarize the variables in the data set using the following stats which are standard in most journals, n, mean, sd, min, max

describe(df91)[, c("n","mean","sd","min","max")]

# selects a range of variables using select, can also use column number like above

describe(select(df91, agehead:exptot))[, c("n", "mean", "sd", "min", "max")]

# We usually want to check for missing data

anyNA(df91) # should read out false

# or by column to see where exactly NA might be

colSums(is.na(df91)) # should read out 0s if no NAs

# For the next part, we are going to focus just on mean for the selected variables. This combines psych and dplyr.

df91 %>%
  select(dfmfd, dmmfd, agehead, educhead, sexhead, famsize, hhasset, hhland, exptot) %>%
  describe() %>%
  select(mean)

# Now let's get grouped mean of a variable by dfmfd (HH has one female program participant) 0/1. So comparing mean differences between these two groups for a variable

df91 %>%
  group_by(dfmfd) %>%
  summarise(mean(exptot))

# Now let's say we want to look at the mean by group across a bunch of variables. Unfortunately, psych doesn't do this easily, so we just use dplyr. 

df91 %>%
  select(dfmfd, agehead, educhead, sexhead, famsize, hhasset, hhland, exptot, expfd, expnfd) %>%
  group_by(dfmfd) %>%
  summarise(across(everything(), mean))

# Now let's look at a different grouping variable sexhead, which is 1=male 0=female, this is actually bad naming, instead you want to indicate which is the 1 in the name, so 'malehead', that way you know male=1 female=0 or vice versa femalehead. 

df91 %>%
  select(sexhead, dfmfd, dmmfd, agehead, educhead, famsize, hhasset, hhland, exptot, expfd, expnfd) %>%
  group_by(sexhead) %>%
  summarise(across(everything(), mean))

# one side note, back to NA. If there are NA, mean() returns NA for that group, so add na.rm = TRUE to drop them before taking the mean.

df91 %>%
  select(sexhead, dfmfd, dmmfd, agehead, educhead, famsize, hhasset, hhland, exptot, expfd, expnfd) %>%
  group_by(sexhead) %>%
  summarise(across(everything(), \(x) mean(x, na.rm = TRUE)))

###################################################################################################
# Group Comparison

# Now we are going to create a new variable that combines dfmfd and dmmfd which stands for simply whether anyone in the house is a program/policy recipient. 

# Create variable called 'part': 1 if dfmfd == 1 or dmmfd == 1, else 0. Note: The logic here is ifelse(test, yes, no). | is an or operator here. This is going to add a new variable to df91. This creates a 0/1 numeric. If dfmfd/dmmfd are factors/characters in some files, coerce to numeric or compare to the right labels first.

# mutate creates new columns that are functions of existing columns

df91 <- df91 %>%
  mutate(part = ifelse(dfmfd == 1 | dmmfd == 1, 1, 0))  

# Now open up df91 and see if part is added to the data frame

# Right now educhead is number of years of school. But if we want to compare groups across some versus no education. Create educheadsome: 1 if educhead > 0, else 0.

df91 <- df91 %>%
  mutate(educheadsome = ifelse(educhead > 0, 1, 0))

# Now open up df91 and see if educheadsome is added to the data frame

# Create famsizelarge: 1 if famsize > 5, else 0
# NOTE: Threshold 5 is arbitrary but useful for demonstration.

df91 <- df91 %>%
  mutate(famsizelarge = ifelse(famsize > 5, 1, 0))

# Dividing by zero in R doesn't give an error; it returns Inf (or NaN if hhland is also 0),
# which would silently be coded as "large" (or NA) in the next step. Check that no household has famsize 0.

sum(df91$famsize == 0) # should read out 0

# Create hhlandper = hhland / famsize

df91 <- df91 %>%
  mutate(hhlandper = hhland / famsize)

# Create hhlandperlarge: 1 if hhlandper > 50, else 0

df91 <- df91 %>%
  mutate(hhlandperlarge = ifelse(hhlandper > 50, 1, 0))

###################################################################################################
# Group Comparison

# Now let's see whether being a program recipient HH relates to the indicators that will be treated as outcome variables in 1998, remember this is 1991, so they are merely selection effects now. 

df91 %>%
  select(part, exptot, expfd, expnfd) %>%
  group_by(part) %>%
  summarise(n = n(), across(everything(), mean))

df91 %>%
  select(dfmfd, exptot, expfd, expnfd) %>%
  group_by(dfmfd) %>%
  summarise(n = n(), across(everything(), mean))

df91 %>%
  select(dmmfd, exptot, expfd, expnfd) %>%
  group_by(dmmfd) %>%
  summarise(n = n(), across(everything(), mean))

# Are these differences larger than we would expect by chance? t.test() compares the two group means.
# By default it uses Welch's t-test, which doesn't assume the two groups have equal variances.

t.test(exptot ~ part, data = df91)
t.test(exptot ~ dfmfd, data = df91)
t.test(exptot ~ dmmfd, data = df91)

# Note that any difference we see here are selection based not effect based, remember we are looking at 91 which is the baseline year. 

# Now we will look at whether the metrics we will treat as outcomes differ by other important variables, mean by educheadsome for exptot, expfd, expnfd.

df91 %>%
  select(educheadsome, exptot, expfd, expnfd) %>%
  group_by(educheadsome) %>%
  summarise(n = n(), across(everything(), mean))

# Mean by famsizelarge for exptot, expfd, expnfd

df91 %>%
  select(famsizelarge, exptot, expfd, expnfd) %>%
  group_by(famsizelarge) %>%
  summarise(n = n(), across(everything(), mean))

# Mean by hhlandperlarge for exptot, expfd, expnfd

df91 %>%
  select(hhlandperlarge, exptot, expfd, expnfd) %>%
  group_by(hhlandperlarge) %>%
  summarise(n = n(), across(everything(), mean))

# t-tests for the same comparisons

t.test(exptot ~ educheadsome, data = df91)
t.test(exptot ~ famsizelarge, data = df91)
t.test(exptot ~ hhlandperlarge, data = df91)

###################################################################################################
# Correlation 

# Another common descriptive analysis that is typically shown in a results section is a correlation matrix. I'm going to use just a selection of the variables to make it easier to look at.  

# Correlation table using psych. lowerCor() uses Pearson correlations with pairwise deletion
# by default and prints only the lower triangle. minlength = 10 keeps the variable names from
# being shortened to 5 characters.

df91 %>%
  select(part, educhead, famsize, hhasset, hhland, wheat, exptot, expfd, expnfd) %>%
  lowerCor(digits = 3, minlength = 10)

# To see p-values, use corr.test(). adjust = "none" uses unadjusted p-values throughout;
# the default ("holm") adjusts the values above the diagonal for multiple tests.

corrmat <- df91 %>%
  select(part, educhead, famsize, hhasset, hhland, wheat, exptot, expfd, expnfd) %>%
  corr.test(adjust = "none")
corrmat

# Adding significance stars takes more work; often you add them later, in the paper itself.
# Here we need objects, because we combine the correlations and p-values into one table.

r     <- round(corrmat$r, 2)            # correlations, 2 digits
p     <- corrmat$p                      # p-values
stars <- ifelse(p < .05, "*", "")       # star where p < .05
diag(stars) <- ""                       # no star on the diagonal (each variable with itself)

corrmat_stars <- noquote(matrix(paste0(format(r, nsmall = 2), stars),
                                nrow = nrow(r), dimnames = dimnames(r)))
corrmat_stars[upper.tri(corrmat_stars)] <- ""   # remove the duplicate upper half
corrmat_stars

# The same correlations as a heat map: color shows the direction and strength, numbers show r,
# and stars show significance. corPlot generates a heatmap in the Plots window.

df91 %>%
  select(part, educhead, famsize, hhasset, hhland, wheat, exptot, expfd, expnfd) %>%
  corPlot(numbers = TRUE, stars = TRUE)

# What does this all mean. We can see basic descriptive differences when comparing policy relevant groups, however, we also see that there are important differences related to other variables unrelated to the program. This kind of exploratory analysis is what you would do first to see how to structure your final causal models.

# Observation (1991 cross-section): Households with dfmfd = 1 (at least one female microcredit participant) have lower average expenditure (exptot, expfd, expnfd) than households with dfmfd = 0. This is expected. Microcredit programs target poorer households (and poorer households are more likely to seek credit). So in a single year, the treated group starts poorer. That's selection/targeting, not an effect of the program.

# Now let's look at how some of the things have changed in the 1998 data. 

df98 <- read.csv("hh_98.csv")

colSums(is.na(df98)) # check for NAs in the 1998 data

df98 %>%
  select(dfmfd, exptot, expfd, expnfd) %>%
  group_by(dfmfd) %>%
  summarise(n = n(), across(everything(), mean))

df98 %>%
  select(dmmfd, exptot, expfd, expnfd) %>%
  group_by(dmmfd) %>%
  summarise(n = n(), across(everything(), mean))

t.test(exptot ~ dfmfd, data = df98)
t.test(exptot ~ dmmfd, data = df98)

# presumably after the program, we could maybe see some effects. let's run a correlation table again.  

df98 %>%
  select(dfmfd, dmmfd, educhead, famsize, hhasset, hhland, wheat, exptot, expfd, expnfd) %>%
  lowerCor(digits = 3, minlength = 10)

# Still we see near-zero or slightly negative associations, again, this is not what we expect, but is true because we haven't controlled for confounders whatsoever. 

###################################################################################################
# Linear Regression

# Let's look at a regression model that has some control variables. lm is the command for linear model and is part of base r. 

m1 <- lm(exptot ~ dfmfd + educhead + famsize + hhasset + hhland + wheat,
         data = df98)
summary(m1)

m2 <- lm(exptot ~ dmmfd + educhead + famsize + hhasset + hhland + wheat,
         data = df98)
summary(m2)

# see now we are starting to see some effects, but still, we aren't even taking into consideration time. This is just a cross section at 1998, and we are using control variables instead of more sophisticated identification strategies. 

# one common thing is to understand the distribution of the outcome variable of interest and to log transform it if necessary

hist(df98$exptot)

# it looks really skewed. One of the assumptions of the linear model is normally distributed errors (residuals), and a skewed outcome often produces skewed residuals. Often we will log transform. We use plus 1 because log of 0 is undefined (-Inf).

df98$ln_exptot <- log(df98$exptot + 1)

hist(df98$ln_exptot)

# now that looks a lot more normal. let's run the regression again, this time with both program variables and agehead. 

m1_ln <- lm(ln_exptot ~ dfmfd + dmmfd + agehead + educhead + famsize + hhasset + hhland + wheat,
            data = df98)
summary(m1_ln)

hist(resid(m1_ln)) # check the residuals

# With a logged outcome, a coefficient b on a 0/1 variable means about 100 * (exp(b) - 1) percent
# difference in expenditure; for small b this is close to 100 * b percent.

100 * (exp(coef(m1_ln)["dfmfd"]) - 1)
100 * (exp(coef(m1_ln)["dmmfd"]) - 1)

# some postestimation tests you may have come across, to test other assumptions of ols

# install.packages("car")
# install.packages("lmtest")

library(car)

vif(m1_ln) # not a lot of variance inflation
lmtest::bptest(m1_ln) # results show heteroscedasticity

# Heteroscedasticity, and households in the same village being similar to each other, both make the usual
# standard errors unreliable. Standard errors clustered by village address both.
# villid numbers villages within each thana (1-4), so a unique village needs both thanaid and villid.

df98 <- df98 %>%
  mutate(village = paste(thanaid, villid, sep = "_"))

length(unique(df98$village)) # 104 villages (clusters)

# install.packages("sandwich")

library(sandwich)

lmtest::coeftest(m1_ln, vcov. = vcovCL, cluster = ~village)

# Even with clustered standard errors, this is really just a toy model, you wouldn't finish with this. 

# Descriptives show associations, not causal effects. Our linear regression results start to hint at the effects, but they are still not sufficient identification strategies. Later methods (matching, DiD, IV) are used to address confounding, and then we will get much better results. 

###################################################################################################