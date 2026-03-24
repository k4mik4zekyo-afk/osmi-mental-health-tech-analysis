#This code is to load the 2020-2023 data from OMSH, then do some light EDA,
#before cleaning. This is one of three scripts that will produce the Rnotebk
#Author: Kyle Suico

library(dplyr)
library(stringr)
library(skimr)
VERBOSE = FALSE


#Load in data from OSMI site and understand the columns
data2023 <- read.csv("~/Desktop/Jobs/dataproject_kp/2023.csv")
data2022 <- read.csv("~/Desktop/Jobs/dataproject_kp/2022.csv")
data2021 <- read.csv("~/Desktop/Jobs/dataproject_kp/2021.csv")
data2020 <- read.csv("~/Desktop/Jobs/dataproject_kp/2020.csv")
datasets <- list(data2020, data2021, data2022, data2023)

# See which columns are in each dataset
if(VERBOSE == TRUE){
  for(i in seq_along(datasets)) {
    cat("\nDataset", i, "columns:\n")
    #print(names(datasets[[i]])) #un/comment to show all columns in each dataset
  }
}

#I want to understand what columns 2023 has that 2020-2022 do NOT have
# Compare to a "reference" dataset
reference_cols <- names(data2023)

missing_cols <- list(
  setdiff(reference_cols, names(data2020)),
  setdiff(reference_cols, names(data2021)),
  setdiff(reference_cols, names(data2022))
)
#print(missing_cols) #uncomment to see what columns are in 2023 that are not
#in prior years

#Select columns for exploration, for any new vars add to common cols below for deeper analysis
common_cols = c("What.is.your.gender.",
                "What.is.your.age.",
                "Do.you.have.a.family.history.of.mental.illness.",
                "How.willing.would.you.be.to.share.with.friends.and.family.that.you.have.a.mental.illness.",
                "Would.you.feel.comfortable.discussing.a.mental.health.issue.with.your.direct.supervisor.s..",
                "Have.you.observed.or.experienced.an..unsupportive.or.badly.handled.response..to.a.mental.health.issue.in.your.current.or.previous.workplace.",
                "Have.you.observed.or.experienced.a..supportive.or.well.handled.response..to.a.mental.health.issue.in.your.current.or.previous.workplace.",
                "Does.your.employer.provide.mental.health.benefits.as.part.of.healthcare.coverage.",
                "Overall..how.much.importance.did.your.previous.employer.place.on.mental.health.",
                "Do.you..currently..have.a.mental.health.disorder.",
                "Have.you.had.a.mental.health.disorder.in.the.past.",
                "Have.you.ever.sought.treatment.for.a.mental.health.disorder.from.a.mental.health.professional.",
                "If.you.have.a.mental.health.disorder..how.often.do.you.feel.that.it.interferes.with.your.work..when.being.treated.effectively..",
                "If.you.have.a.mental.health.disorder..how.often.do.you.feel.that.it.interferes.with.your.work..when.._.NOT._..being.treated.effectively..i.e...when.you.are.experiencing.symptoms..."
                )

# Extract those columns from each dataframe and combine into one
combined_data = do.call(rbind, lapply(datasets, function(df) {
  df[, common_cols]
  }))
print(dim(combined_data))

# copy = do.call(rbind, lapply(datasets, function(df) {
#   df[, common_cols]
# })) #481 participants

#####  quick variable exploration =====

#Taking a look at the columns of interest
#print("This is an overview of the combined data (pre-clean):")
#print(skim(combined_data))
lapply(combined_data[, common_cols], table)

#Observations from looking at how data is reported
#Age: a few one outliers... ex: 1, 2, 5, 11, 223 y/o
#family history: clean
#comfortable discussion: clean 84 blanks
#have you observed/exp unsupportive: clean, 5 choices
#does your employer provide health benefits 5 choices (incl blank)
#do you currently have a mental health disorder: 4 choices
#have you had a mental health disorder: 5 choices (incl blank)
#have you ever been diagnosed... 397 unanswered (removing from analysis)
#have you ever sought treatment: 0/1


#####  variable cleaning =====
#Rename columns to short-hand
combined_data = combined_data %>%
  rename(
    gender = What.is.your.gender.,
    age = What.is.your.age.,
    fam.hist = Do.you.have.a.family.history.of.mental.illness.,
    ff.share.mh = How.willing.would.you.be.to.share.with.friends.and.family.that.you.have.a.mental.illness.,
    comf.supervisor = Would.you.feel.comfortable.discussing.a.mental.health.issue.with.your.direct.supervisor.s..,
    unsupportive.response = Have.you.observed.or.experienced.an..unsupportive.or.badly.handled.response..to.a.mental.health.issue.in.your.current.or.previous.workplace.,
    supportive.response = Have.you.observed.or.experienced.a..supportive.or.well.handled.response..to.a.mental.health.issue.in.your.current.or.previous.workplace.,
    mh.benefits = Does.your.employer.provide.mental.health.benefits.as.part.of.healthcare.coverage.,
    importance.mh = Overall..how.much.importance.did.your.previous.employer.place.on.mental.health.,
    current.mhd = Do.you..currently..have.a.mental.health.disorder.,
    past.mhd = Have.you.had.a.mental.health.disorder.in.the.past.,
    sought.treatm = Have.you.ever.sought.treatment.for.a.mental.health.disorder.from.a.mental.health.professional.,
    treatm.eff = If.you.have.a.mental.health.disorder..how.often.do.you.feel.that.it.interferes.with.your.work..when.being.treated.effectively..,
    treatm.non.eff = If.you.have.a.mental.health.disorder..how.often.do.you.feel.that.it.interferes.with.your.work..when.._.NOT._..being.treated.effectively..i.e...when.you.are.experiencing.symptoms...
  )

#Cleaning outputs of Q - comfortable speaking with their direct supervisor?
unique(combined_data$comf.supervisor)
combined_data = combined_data %>%
  mutate(comf.supervisor = ifelse(comf.supervisor == "",
                                  "Refused to Respond",
                                  comf.supervisor))

#Clean current.mhd
#unique(combined_data$current.mhd)
combined_data = combined_data %>%
  mutate(current.mhd = case_when(
    current.mhd == "Yes" ~ "Yes",
    current.mhd == "No" ~ "No",
    current.mhd %in% c("Possibly", "Don't Know")  ~ "Uncertain",
    TRUE ~ "UNKWN"
  ))

#Clean past.mhd
unique(combined_data$past.mhd) #Clean need to mark possibly, "", and "Don't know" to not 
combined_data = combined_data %>%
  mutate(past.mhd = case_when(
    past.mhd == "Yes" ~ "Yes",
    past.mhd == "No" ~ "No",
    past.mhd %in% c("Possibly", "Don't Know", "")  ~ "Uncertain",
    TRUE ~ "UNKWN"
  ))

#Age data - need to remove one data point of '223' and outliers at ages 0-10
#print("Examination of the 'age' data")
#hist(combined_data$age)
combined_data <- combined_data[combined_data$age != 223,]  
combined_data <- combined_data[combined_data$age > 18,]  
print("Filtered 5 participants: one age 223, 4 under age 18")

#Numeric data for exploration
##Would share with friends and family?
unique(combined_data$ff.share.mh)
table(combined_data$ff.share.mh)

##MH importance to previous company
unique(combined_data$importance.mh)
sum(is.na(combined_data$importance.mh)) #125 records where there was no response recorded
table(combined_data$importance.mh)

#Gender data
female = c("f", "F", "female", "Female", "FEMALE", "Female (cis)",
           "Female, cis-gendered", "female, she/her", "woman", "Woman")
male = c("homem cis", "cis male", "Cis male", "Cis Male", "cis-het male",
         "cisgender male", "dude", "mail", "male", "Male", "MAle", "MALE",
         "male/he/him", "man", "Masculine", "varón", "m", "M")
non.binary = c("afab non-binary", "non-binary", "Non-binary", "Non-binary/Agender")
dnd = c("", "Queer", "b", "mostly male")

#browser()

combined_data = combined_data %>%
  mutate(gender = case_when(
    gender %in% female ~ "Female",
    gender %in% male ~ "Male",
    gender %in% non.binary  ~ "Non-binary",
    gender %in% dnd  ~ "Did not disclose",
    TRUE ~ "UNKWN"
  ))

#Cleaning family history
#unique(combined_data$fam.hist) #Yes, IDK, No
combined_data = combined_data %>%
  mutate(fam.hist = case_when(
    fam.hist == "Yes" ~ "Yes",
    fam.hist == "No" ~ "No",
    fam.hist %in% c("I don't know", "Possibly")  ~ "Uncertain",
    TRUE ~ "UNKWN"
  ))

combined_data = combined_data %>%
  mutate(sought.treatm = case_when(
    sought.treatm == 1 ~ "Yes",
    sought.treatm == 0 ~ "No",
    TRUE ~ "UNKWN"
  ))

#mh.benefits
unique(combined_data$mh.benefits)
combined_data = combined_data %>%
  mutate(mh.benefits = ifelse(mh.benefits == "",
                              "Refused to Respond",
                        ifelse(mh.benefits == "Not eligible for coverage / NA",
                               "No",
                               mh.benefits)))
table(combined_data$mh.benefits)

#Convert these outcome variables into factors
combined_data$current.mhd = as.factor(combined_data$current.mhd)
combined_data$past.mhd = as.factor(combined_data$past.mhd)
combined_data$sought.treatm = as.factor(combined_data$sought.treatm)

#Final check for any missing values
print("After cleaning variables:")
print(skim(combined_data))

print("done loading and cleaning!")