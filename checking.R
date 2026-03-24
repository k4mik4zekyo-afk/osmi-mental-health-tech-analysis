#This code is for doing exploratory data analysis on the combined_data from
#pt one. In it I will check for relationships between variables for modeling,
#bivariate, multivariate analysis in the third script.
#This is script two of three and depends on the outputs from load.R
#Author: Kyle Suico

library(ggplot2)
library(dplyr)
library(skimr)

#Convenience function to plot horiz barcharts ----
plot_bar <- function(data, var, title = NULL) {
  
  var = sym(var)
  
  data %>%
    count(!!var) %>%
    mutate(pct = n / sum(n),
           label = paste0(n, " (", round(pct * 100, 1), "%)"),
           !!var := reorder(!!var, n)) %>%
    ggplot(aes(x = !!var, y = n, fill = !!var)) +
    geom_bar(stat = "identity") +
    geom_text(aes(label = label), hjust = -0.1, size = 3.5) +
    coord_flip() +
    scale_y_continuous(expand = expansion(mult = c(0, 0.2))) +
    labs(title = ifelse(is.null(title), as.character(var), title), x = NULL, y = "Count") +
    theme_minimal() +
    theme(legend.position = "none")
}

#Quick Data check
skim(combined_data)

#Reminder Variable names and questions
  # gender = What.is.your.gender.,
  # age = What.is.your.age.,
  # fam.hist = Do.you.have.a.family.history.of.mental.illness.,
  # ff.share.mh = How.willing.would.you.be.to.share.with.friends.and.family.that.you.have.a.mental.illness.,
  # comf.supervisor = Would.you.feel.comfortable.discussing.a.mental.health.issue.with.your.direct.supervisor.s..,
  # unsupportive.response = Have.you.observed.or.experienced.an..unsupportive.or.badly.handled.response..to.a.mental.health.issue.in.your.current.or.previous.workplace.,
  # supportive.response = Have.you.observed.or.experienced.a..supportive.or.well.handled.response..to.a.mental.health.issue.in.your.current.or.previous.workplace.,
  # mh.benefits = Does.your.employer.provide.mental.health.benefits.as.part.of.healthcare.coverage.,
  # importance.mh = Overall..how.much.importance.did.your.previous.employer.place.on.mental.health.,
  # current.mhd = Do.you..currently..have.a.mental.health.disorder.,
  # past.mhd = Have.you.had.a.mental.health.disorder.in.the.past.,
  # sought.treatm = Have.you.ever.sought.treatment.for.a.mental.health.disorder.from.a.mental.health.professional.,
  # treatm.eff = If.you.have.a.mental.health.disorder..how.often.do.you.feel.that.it.interferes.with.your.work..when.being.treated.effectively..,
  # treatm.non.eff = If.you.have.a.mental.health.disorder..how.often.do.you.feel.that.it.interferes.with.your.work..when.._.NOT._..being.treated.effectively..i.e...when.you.are.experiencing.symptoms...

#Potential predictors ----
#Histogram for age
ggplot(combined_data, aes(x = age)) +
  geom_histogram(binwidth = 9, fill = "steelblue", color = "white") +
  labs(title = "Age Distribution", x = "Age", y = "Count") +
  theme_minimal()

plot_bar(combined_data, "gender", "EDA:Gender breakdown barchart")
plot_bar(combined_data, "unsupportive.response", "EDA:Unsupportive response from employer barchart")
plot_bar(combined_data, "mh.benefits", "EDA:Mental Health Benefits barchart")
plot_bar(combined_data, "fam.hist", "EDA:Family history of MHD barchart")

#Potential outcome variables ----
plot_bar(combined_data, "current.mhd", "EDA:Current Mental Health Disorder barchart")
plot_bar(combined_data, "past.mhd", "EDA: Past Mental Health Disorder barchart")
plot_bar(combined_data, "sought.treatm", "Have you ever sought treament for a MHD Distribution")

#Treatment effective
barplot(sort(table(combined_data$treatm.eff)),
  main="If you have a mental health disorder how often do you feel that it
  interferes with your work when being treated effectively?")

#Hist friends and family share
hist(combined_data$ff.share.mh)
  #Ordinal score (rate 1-10)

#Hist of importance.mh
hist(combined_data$importance.mh)
  #Note 95 data points are missing - too much data loss to justify using

#Box plots
boxplot(importance.mh~sought.treatm, data=combined_data)
  #Medians are very similar probably not worth exploring

boxplot(ff.share.mh~sought.treatm, data=combined_data)
  #Looks like a delta of ~1 point for those who sought treatment.


