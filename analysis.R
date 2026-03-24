#This code is for performing analysis on the cleaned data from load.R
#I will look at bivariate/multivariate methods in this script to tell a story
#about the mental health data
#This is script three of three and depends on the outputs from load.R
#Author: Kyle Suico

library(dplyr)
library(gtsummary)
library(tidyr)
library(car)
library(pwr)
library(rstatix)
library(GGally)
VERBOSE = FALSE

#Create a copy of the data frame in case I messed up
analysis_df = combined_data

analysis_df = analysis_df %>%
  filter(fam.hist != "Uncertain") %>%
    #87 impacted out due to group size being too small for GLM
    #Tested before and after significiance
  filter(!(gender %in% c("Non-binary", "Did not disclose"))) %>%
    #12 participants impacted for analysis due to unequal group sizes
  filter(!(mh.benefits %in% c("Refused to Respond")))
    #80 participants impacted since participants did not complete the 

#End outcome: 161 excluded from bi-variate/multivariate analysis since group
            # sizes are too small to discern a reliable impact on outcome

### Bivariate analysis: Tech employees who seek treatment are they likely to share with their friends and family? (vis-a-versa )====
# Ordinal data
#Assumption 1 - Independence of observations Pass
#Assumption 2 - Ordinal outcome variable Pass
class(analysis_df$ff.share.mh)
summary(analysis_df$ff.share.mh)

result = wilcox.test(ff.share.mh ~ sought.treatm,
       data   = analysis_df,
       exact = FALSE)

#Assumption 3 - Similar shape of distributions. Pass

if(VERBOSE == TRUE){
  wilcox.bp <- boxplot(ff.share.mh~sought.treatm, data=analysis_df,
                       names=c("Did not seek treatment", "Sought Treament"),
                       ylab = "Willingness to Share with Friends and Fam. (1-10)",
                       xlab = "Sought out treatment?",
                       main = "Tech survey respondents who were more willing
        to open up to friends and family also seek treatment.
        delta median=1 pt, p=7.4x10^-4")
  
  print(wilcox.bp)  
  analysis_df %>%
    group_by(sought.treatm) %>%
    summarise(median = median(ff.share.mh, na.rm = TRUE),
              n = n())
  print("Wilcox Rank Sum test result:")
  print(result)

  #Post-hoc power analysis
  wilcox_effsize(ff.share.mh ~ sought.treatm, data = analysis_df)
  pwr.t.test(d = 0.180,        # effect size
             n = 135,           # smaller of your two groups
             sig.level = 0.05,
             alternative = "greater")
    #Power determined is 0.432 - very underpowered
}

### Bivariate analysis: Are tech employees with a family history of mental health disorders likely to seek treatment ----
contingency_table = table(analysis_df$fam.hist, analysis_df$sought.treatm)
chisq_result = chisq.test(contingency_table)
chisq_result$expected
#Assumption 1 cell frequencies > 5: pass
#Assumption 2: Pass independence of observation - each row is a unique survey participant
#Assumption 3: Pass sufficient sample size n > 20

#Chi-square result table
table1 = analysis_df %>%
  select(fam.hist, sought.treatm) %>%
  tbl_cross(row = fam.hist,
            col = sought.treatm,
            percent = "row") %>%
  add_p() %>%
  modify_caption("**Table 1. Family history of Mental Illness by Treatment seeking (or not) behavior from Tech employee survey respondents**")

#Chi-square test results
print(chisq_result)

if(VERBOSE==TRUE){
  #Post-hoc power test
  pwr.chisq.test(w = ES.w2(prop.table(table(analysis_df$fam.hist, 
                                            analysis_df$sought.treatm))),
                 N = nrow(analysis_df),
                 df = 2,
                 sig.level = 0.05)
  #effects size of 0.53 and power of 1.0
}

### Multivariate Analysis - Logistic Regression ----

#Make the outcome binary
analysis_df$sought.treatm.binary <- as.numeric(analysis_df$sought.treatm == "Yes")

#Adjust the predictor variables to factors
analysis_df <- analysis_df %>%
  mutate(
    fam.hist = factor(fam.hist),
    unsupportive.response = factor(unsupportive.response),
    mh.benefits = factor(mh.benefits),
    gender = factor(gender)
  )


#Check the assumptions
##Assumption 1 - Binary outcome pass
##Assumption 2 - Independent observations (survey data) pass
##Assumption 3 adequate events per predictor variable pass
if(VERBOSE == TRUE){
  table(analysis_df$sought.treatm)
  #141/20 = can have 7 predictor variables
  # 141 events in the minority group (family history)
  # 20 events per predictor group
  table(analysis_df$gender, analysis_df$sought.treatm)
  table(analysis_df$fam.hist, analysis_df$sought.treatm)
  #Yes is the smallest with 25 events per group 
  table(analysis_df$mh.benefits, analysis_df$sought.treatm)
  table(analysis_df$gender, analysis_df$sought.treatm)
}
##Assumption 4 - No extreme outliers - pass, verified in EDA


#LOGISTIC REGRESSION MODEL

library(car)
model <- glm(formula = sought.treatm.binary ~ fam.hist + mh.benefits +
               age + gender,
    family = binomial(link = "logit"),
    data = analysis_df)

#Assumption 5 - Check for multicolinearity pass
vif(model)
  #No variable is above 2-3, so multicollinearity is not a concern

# Print model summary
print(summary(model))

#Playing with visualization of model - GGally - OR odds ratio vs. ggeffects as it relates back to binary outcome
require(GGally)
odds.ratio = ggcoef_model(model,
             exponentiate=TRUE)

#Conclusions:
# Family history odds ratio of ~9
# Having Mental Health benefits has an odds ratio of ~3
