# 2. Demographic Analysis

setwd()
library(psych)

################ Study 1 ##################################################

## Data set for demo variables ##
load("study1_psychopy.RData")
study1_demo <- study1_psychopy[, c("participant", "demo_sex",
                                   "demo_age", "demo_lang",
                                   "demo_lang_ad", "demo_lang_level",
                                   "demo_edu", "demo_edu_high")]

# turn blank cells into NA
study1_demo[study1_demo == ""] <- NA
# remove rows with NA
study1_demo <- na.omit(study1_demo)

# delete every second row because it just shows the heading again
study1_demo <- study1_demo[-seq(2, nrow(study1_demo), by = 2), ]

# turning variables into right class
study1_demo$participant <- as.integer(study1_demo$participant)
study1_demo$demo_sex <- as.factor(study1_demo$demo_sex)
study1_demo$demo_age <- as.numeric(study1_demo$demo_age)
study1_demo$demo_lang <- as.factor(study1_demo$demo_lang)
study1_demo$demo_lang_ad <- as.factor(study1_demo$demo_lang_ad)
study1_demo$demo_lang_level <- as.factor(study1_demo$demo_lang_level)
study1_demo$demo_edu <- as.numeric(study1_demo$demo_edu)
study1_demo$demo_edu_high <- as.factor(study1_demo$demo_edu_high)

# 3313 participated twice -> exclude them once for the demographic analysis
# participants 4195 and 4582 were exluded
study1_demo <- study1_demo %>%
  filter(!participant %in% c(4195, 4582)) %>%
  distinct(participant, .keep_all = TRUE)

# changing row names to right row names (right now: 4,5,7,8 etc.)
rownames(study1_demo) <- 1:nrow(study1_demo)

save(data = study1_demo, file = "study1_demo.RData")


## number of participants: n = 77
nrow(study1_demo)

## sex of participants 
#factor with levels d = diverse, kA = not applicable, m = male, w = female)
table(study1_demo$demo_sex)
# d kA  m  w 
# 2  1  5 69 
100* round(prop.table(table(study1_demo$demo_sex)), digits = 3)
# d   kA    m    w 
# 2.6  1.3  6.5 89.6 


## age of participants
describe(study1_demo$demo_age)
# mean age: 23.6
# SD: 4.78
# range: 22 (min: 18, max: 40)

## languages spoken by the participants
# factor with levels "andere" = others, "deutsch" = German, "deutschandere" = German and others)
table(study1_demo$demo_lang)
#       andere       deutsch deutschandere 
#          13            51            13

100 * round(prop.table(table(study1_demo$demo_lang)), digits = 3)
# andere       deutsch deutschandere 
# 16.9           66.2          16.9 

# demo_lang_level: German language skills of participants
# factor with levels "A1", "A2", "B"1, "B2", "C1", "C2", "M" = native language level
table(study1_demo$demo_lang_level)
# C1 C2  M 
# 9  4 64 
100 * round(prop.table(table(study1_demo$demo_lang_level)), digits = 3)
# C1   C2    M 
# 11.7  5.2 83.1 

## years of education
describe(study1_demo$demo_edu)

# exclude outlier (1 year of education)
study1_demo$demo_edu[study1_demo$demo_edu == 1] <- NA

describe(study1_demo$demo_edu)
# mean: 15.48 years
# SD: 2.68    
# range: 16 (min: 12, max:28)

## highest degree (demo_edu_high)
# 1: No general school or vocational qualification
# 2: Lower secondary education qualification, (e.g. "Mittlere Reife"), 
# lower or intermediate secondary school diploma, or completion of a preparatory vocational year
# 3: Upper secondary education qualification, 
# (e.g., diploma from a general or specialized upper secondary school ("Abitur")), 
# vocational school diploma, or civil service training at the intermediate level
# 4: Technical or vocational upper secondary school diploma, 
# multi-year vocational training, or a combination of vocational training and university entrance qualification
# 5: Master craftsman title ("Meistertitel")
# 6: Bachelor’s degree or diploma from a university of applied sciences, 
# or vocational school diploma combined with a master craftsman title
# 7: Master’s degree or equivalent, including university diploma, teaching degree, Magister, etc.
# 8: Doctorate (PhD)
table(study1_demo$demo_edu_high)
# 3  4  5  6  7 
# 59  5  1 10  2 

100 * round(prop.table(table(study1_demo$demo_edu_high)), digits = 3)
# 3    4    5    6    7 
# 76.6  6.5  1.3 13.0  2.6 

################ Study 2 ##################################################
## Data set for demo variables ##
load("study2_psychopy.RData")
study2_demo <- study2_psychopy[, c("participant", "demo_sex",
                                   "demo_age", "demo_lang",
                                   "demo_lang_ad", "demo_lang_level",
                                   "demo_edu", "demo_edu_high")]

# turn blank cells into NA
study2_demo[study2_demo == ""] <- NA
# remove rows with NA
study2_demo <- na.omit(study2_demo)

# delete every second row because it just shows the heading again
study2_demo <- study2_demo[-seq(2, nrow(study2_demo), by = 2), ]

# turning variables into right class
study2_demo$participant <- as.integer(study2_demo$participant)
study2_demo$demo_sex <- as.factor(study2_demo$demo_sex)
study2_demo$demo_age <- as.numeric(study2_demo$demo_age)
study2_demo$demo_lang <- as.factor(study2_demo$demo_lang)
study2_demo$demo_lang_ad <- as.factor(study2_demo$demo_lang_ad)
study2_demo$demo_lang_level <- as.factor(study2_demo$demo_lang_level)
study2_demo$demo_edu <- as.numeric(study2_demo$demo_edu)
study2_demo$demo_edu_high <- as.factor(study2_demo$demo_edu_high)



# 5968 appears twice -> exclude them once for the demographic analysis
# reason: 5968 seems to have opened the study twice
# 5968 is in row 37 and 38 -> delete row 37

study2_demo <- study2_demo[-37, ]

# changing row names to right row names (right now: 4,5,7,8 etc.)
rownames(study2_demo) <- 1:nrow(study2_demo)

save(data = study2_demo, file = "study2_demo.RData")

## number of participants: n = 51
nrow(study2_demo)

## sex of participants 
#factor with levels d = diverse, kA = not applicable, m = male, w = female)
table(study2_demo$demo_sex)
# m  w 
# 4 47 
100* round(prop.table(table(study2_demo$demo_sex)), digits = 3)
# m    w 
# 7.8 92.2 


## age of participants
describe(study2_demo$demo_age)
# mean age: 22.63
# SD: 5.65
# range: 38 (min: 19, max: 57)

## languages spoken by the participants
# factor with levels "andere" = others, "deutsch" = German, "deutschandere" = German and others)
table(study2_demo$demo_lang)
# andere       deutsch deutschandere 
# 3            44             4 

100 * round(prop.table(table(study2_demo$demo_lang)), digits = 3)
# andere       deutsch deutschandere 
# 5.9          86.3           7.8 

# demo_lang_level: German language skills of participants
# factor with levels "A1", "A2", "B"1, "B2", "C1", "C2", "M" = native language level
table(study2_demo$demo_lang_level)
# C1 C2  M 
#  3  1 47 
100 * round(prop.table(table(study2_demo$demo_lang_level)), digits = 3)
# C1   C2    M 
# 5.9  2.0 92.2 

## years of education
describe(study2_demo$demo_edu)

# exclude outlier (3 years of education)
study2_demo$demo_edu[study2_demo$demo_edu == 3] <- NA

describe(study2_demo$demo_edu)
# mean: 15.06 years
# SD: 1.97   
# range: 8 (min: 12, max:20)

## highest degree (demo_edu_high)
# 1: No general school or vocational qualification
# 2: Lower secondary education qualification, (e.g. "Mittlere Reife"), 
# lower or intermediate secondary school diploma, or completion of a preparatory vocational year
# 3: Upper secondary education qualification, 
# (e.g., diploma from a general or specialized upper secondary school ("Abitur")), 
# vocational school diploma, or civil service training at the intermediate level
# 4: Technical or vocational upper secondary school diploma, 
# multi-year vocational training, or a combination of vocational training and university entrance qualification
# 5: Master craftsman title ("Meistertitel")
# 6: Bachelor’s degree or diploma from a university of applied sciences, 
# or vocational school diploma combined with a master craftsman title
# 7: Master’s degree or equivalent, including university diploma, teaching degree, Magister, etc.
# 8: Doctorate (PhD)
table(study2_demo$demo_edu_high)
# 3  4  6 
# 42  3  6 

100 * round(prop.table(table(study2_demo$demo_edu_high)), digits = 3)
#  3    4    6 
# 82.4  5.9 11.8 


################ Study 3 ##################################################

## Data set for demo variables ##
demo_cols <- c("participant", "demo_sex",
               "demo_age", "demo_lang",
               "demo_lang_ad", "demo_lang_level",
               "demo_edu", "demo_edu_high")

study3_psychopy <- read.csv("/Users/nikolabohm/Documents/MS/review/0_statistical_reanalysis/0_raw_dataframe_creation/merged_data_3.csv",
                            header = TRUE, sep = ",", dec = ".")


# creating a new data set with the relevant variables
study3_demo <- study3_psychopy[, c("participant", "demo_sex",
                                   "demo_age", "demo_lang",
                                   "demo_lang_ad", "demo_lang_level",
                                   "demo_edu", "demo_edu_high")]
# defining blank cells as NA
study3_demo[study3_demo == ""] <- NA
# remove rows with NA
study3_demo <- na.omit(study3_demo)


# turn blank cells into NA
study3_demo[study3_demo == ""] <- NA
# remove rows with NA
study3_demo <- na.omit(study3_demo)

# delete every second row because it just shows the heading again
study3_demo <- study3_demo[-seq(2, nrow(study3_demo), by = 2), ]

# changing row names to right row names (right now: 4,5,7,8 etc.)
rownames(study3_demo) <- 1:nrow(study3_demo)

# 9865 participated twice -> exclude them once for the demographic analysis
# participant 9775 has been excluded

study3_demo <- study3_demo %>%
  filter(!participant %in% 9775) %>%
  distinct(participant, .keep_all = TRUE)

# turning variables into right class
study3_demo$participant <- as.integer(study3_demo$participant)
study3_demo$demo_sex <- as.factor(study3_demo$demo_sex)
study3_demo$demo_age <- as.numeric(study3_demo$demo_age)
study3_demo$demo_lang <- as.factor(study3_demo$demo_lang)
study3_demo$demo_lang_ad <- as.factor(study3_demo$demo_lang_ad)
study3_demo$demo_lang_level <- as.factor(study3_demo$demo_lang_level)
study3_demo$demo_edu <- as.numeric(study3_demo$demo_edu)
study3_demo$demo_edu_high <- as.factor(study3_demo$demo_edu_high)



# changing row names to right row names (right now: 4,5,7,8 etc.)
rownames(study3_demo) <- 1:nrow(study3_demo)

save(data = study3_demo, file = "study3_demo.RData")

## number of participants: n = 39
nrow(study3_demo)

## sex of participants 
#factor with levels d = diverse, kA = not applicable, m = male, w = female)
table(study3_demo$demo_sex)
# d kA  m  w 
# 2  2 12 23 
100* round(prop.table(table(study3_demo$demo_sex)), digits = 3)
# d   kA    m    w 
# 5.1  5.1 30.8 59.0 


## age of participants
describe(study3_demo$demo_age)
# mean age: 25.87
# SD: 5.79 
# range: 26 (min: 14, max: 40)

# age 14 can't be the case -> set to NA
# exclude outlier (3 years of education)
study3_demo$demo_age[study3_demo$demo_age == 14] <- NA

describe(study3_demo$demo_age)
# mean: 26.18
# SD: 5.52
# range 22 (min: 18, max: 40)


## languages spoken by the participants
# factor with levels "andere" = others, "deutsch" = German, "deutschandere" = German and others)
table(study3_demo$demo_lang)
# andere       deutsch deutschandere 
# 4            28             7 

100 * round(prop.table(table(study3_demo$demo_lang)), digits = 3)
# andere       deutsch deutschandere 
# 10.3          71.8          17.9 

# demo_lang_level: German language skills of participants
# factor with levels "A1", "A2", "B"1, "B2", "C1", "C2", "M" = native language level
table(study3_demo$demo_lang_level)
# C1 C2  M 
# 2  3 34 
100 * round(prop.table(table(study3_demo$demo_lang_level)), digits = 3)
# C1   C2    M 
# 5.1  7.7 87.2 

## years of education
describe(study3_demo$demo_edu)

# exclude outlier (5 years of education)
# exclude outlier (6 years of education)
# exclude outlier (9 years of education)
study3_demo$demo_edu[study3_demo$demo_edu == 5] <- NA
study3_demo$demo_edu[study3_demo$demo_edu == 6] <- NA
study3_demo$demo_edu[study3_demo$demo_edu == 9] <- NA

describe(study3_demo$demo_edu)
# mean: 16.48 years
# SD: 2.63
# range: 10 (min: 12, max:22)

## highest degree (demo_edu_high)
# 1: No general school or vocational qualification
# 2: Lower secondary education qualification, (e.g. "Mittlere Reife"), 
# lower or intermediate secondary school diploma, or completion of a preparatory vocational year
# 3: Upper secondary education qualification, 
# (e.g., diploma from a general or specialized upper secondary school ("Abitur")), 
# vocational school diploma, or civil service training at the intermediate level
# 4: Technical or vocational upper secondary school diploma, 
# multi-year vocational training, or a combination of vocational training and university entrance qualification
# 5: Master craftsman title ("Meistertitel")
# 6: Bachelor’s degree or diploma from a university of applied sciences, 
# or vocational school diploma combined with a master craftsman title
# 7: Master’s degree or equivalent, including university diploma, teaching degree, Magister, etc.
# 8: Doctorate (PhD)
table(study3_demo$demo_edu_high)
# 3  4  6  7 
# 20  6 10  3 

100 * round(prop.table(table(study3_demo$demo_edu_high)), digits = 3)
# 3    4    6    7 
# 51.3 15.4 25.6  7.7 

save(data = study3_demo, file = "study3_demo.RData")
