# 1. Data Cleaning

setwd()
library(psych)
library(dplyr)
library(tidyr)
library(ggplot2)

# summarize the response variables
response_variables <- c("pos_valence_rat.response",
                        "neg_valence_rat.response",
                        "valence.response",
                        "arousal.response",
                        "familiarity.response")
# summarize the reaction time (RT) variables
RT_variables <- c("pos_valence_rat.rt",
                  "neg_valence_rat.rt",
                  "valence.rt",
                  "arousal.rt",
                  "familiarity.rt")

################ Study 1 ##################################################
# load raw dataframe "study1_raw.RData"
load("study1_raw.RData")

# descriptive statistics for the rating variables before data cleaning
for (var in response_variables) {
  cat("\nDescriptive statistics for:", var, "\n")
  print(describe(study1_raw[[var]]))
}
# descriptive statistics for the RT variables before data cleaning
for (var in RT_variables) {
  cat("\nDescriptive statistics for:", var, "\n")
  print(describe(study1_raw[[var]]))
}
# mean RTs before data cleaning:
study1_raw %>%
  select(all_of(RT_variables)) %>%
  unlist() %>%
  mean(na.rm = T)%>% 
  round(digits = 2)
# overall mean of RTs: 4.72
study1_raw %>%
  select(all_of(RT_variables)) %>%
  unlist() %>%
  sd(na.rm = T)%>%
  round(digits = 2)
# overall sd of RTs: 24.24

# clean data frame: study1
study1 <- study1_raw

#### RT criterion 1 ####
# exclude RTs > 15s
for (var in RT_variables) {
  study1[[var]][study1[[var]] > 15] <- NA
}

# exclude corresponding ratings for RTs > 15s
study1 <- study1 %>%
  mutate(
    pos_valence_rat.response = ifelse(is.na(pos_valence_rat.rt), NA, pos_valence_rat.response),
    neg_valence_rat.response = ifelse(is.na(neg_valence_rat.rt), NA, neg_valence_rat.response),
    valence.response = ifelse(is.na(valence.rt), NA, valence.response),
    arousal.response = ifelse(is.na(arousal.rt), NA, arousal.response),
    familiarity.response = ifelse(is.na(familiarity.rt), NA, familiarity.response)
  )

# how many data points were excluded?
round(100* (colSums(is.na(study1))/ (colSums(is.na(study1)) + colSums(!is.na(study1)))), digits = 2)
## percentages of lost data points per variable:
# participant                 filename                      cat 
# 0.00                     0.00                     0.00 
# col pos_valence_rat.response       pos_valence_rat.rt 
# 0.00                     1.23                     1.23 
# neg_valence_rat.response       neg_valence_rat.rt         valence.response 
# 1.88                     1.88                     1.98 
# valence.rt         arousal.response               arousal.rt 
# 1.98                     2.88                     2.88 
# familiarity.response           familiarity.rt 
# 4.10                     4.10                   
# below 5% for every variable -> acceptable

#### RT criterion 2 ####
# exclude corresponding ratings for RTs < 100ms
for (var in RT_variables) {
  study1[[var]][study1[[var]] < 0.1] <- NA
}

# exclude corresponding ratings for RTs < 100ms
study1 <- study1 %>%
  mutate(
    pos_valence_rat.response = ifelse(is.na(pos_valence_rat.rt), NA, pos_valence_rat.response),
    neg_valence_rat.response = ifelse(is.na(neg_valence_rat.rt), NA, neg_valence_rat.response),
    valence.response = ifelse(is.na(valence.rt), NA, valence.response),
    arousal.response = ifelse(is.na(arousal.rt), NA, arousal.response),
    familiarity.response = ifelse(is.na(familiarity.rt), NA, familiarity.response)
  )

# how many data points were excluded?
round(100* (colSums(is.na(study1))/ (colSums(is.na(study1)) + colSums(!is.na(study1)))), digits = 2)
# participant                 filename                      cat                      col 
# 0.00                     0.00                     0.00                     0.00 
# pos_valence_rat.response       pos_valence_rat.rt neg_valence_rat.response       neg_valence_rat.rt 
# 1.24                     1.24                     1.90                     1.90 
# valence.response               valence.rt         arousal.response               arousal.rt 
# 1.99                     1.99                     2.88                     2.88 
# familiarity.response           familiarity.rt 
# 4.10                     4.10 
# still below 5% for every variable -> acceptable

#### Straightlining criterion ####
## straightliner: participant with more than 80% identical ratings

straightliner <- study1%>%
  group_by(participant) %>%
  summarise(across(
    all_of(response_variables),
    ~ max(table(.)) / length(na.omit(.)),
    .names = "prop_same_{.col}"
  )) %>%
  rowwise() %>%
  mutate(over_80_percent = any(c_across(starts_with("prop_same_")) > 0.8)) %>%
  filter(over_80_percent)
# no straightliners

#### Participant exclusion criterion:  
# Pearson’s r < .10 (see Stadthagen-Gonzalez et al., 2017)

# for each variable, the correlation between the 
# item means (without this participant's rating) and the participant's rating
# is computed. If r<.10 for multiple variables: exclusion of participant


# bring data in long format
long1 <- study1%>%
  pivot_longer(all_of(response_variables),
               names_to = "variable",
               values_to = "rating")

# leave-one-out item means (without participant's own rating)
long1 <- long1%>%
  group_by(variable, filename)%>%
  mutate(n_item = sum(!is.na(rating)),
         item_mean_loo = (sum(rating, na.rm = TRUE) - rating) / (n_item -1)) %>%
  ungroup()

# compute agreement per participant and variable
agreement1 <- long1%>%
  group_by(participant, variable)%>%
  summarise(
    n_items = sum(!is.na(rating) & !is.na(item_mean_loo)),
    r = if (n_items > 2 && sd(rating, na.rm = TRUE) > 0)
      cor(rating, item_mean_loo, use = "complete.obs", method = "pearson") # or use = "everything"?
    else NA_real_,
    .groups = "drop"
  )%>%
  mutate(flagged = is.na(r) | r<.10)

# participant level
participant_flags1 <- agreement1%>%
  group_by(participant)%>%
  summarise(n_flagged = sum(flagged),
            n_vars = n(),
            mean_r = mean(r, na.rm = TRUE),
            .groups = "drop")%>%
  arrange(desc(n_flagged))

# 4195 (5 flags) and r < .10
# 4582 (4 flags) and r < .10

# figure out the response patterns of 4195 and 4582

sus1 <- participant_flags1 %>% filter(mean_r < .10) %>% pull(participant)

agreement1 %>% filter(participant %in% sus1) %>% arrange(participant, variable)

p1 <- long1 %>%
  filter(participant %in% c(4195, 4582)) %>%
  select(participant, filename, variable, rating) %>%
  pivot_wider(names_from = variable, values_from = rating) %>%
  group_by(participant) %>%
  summarise(
    r_pos_neg = cor(pos_valence_rat.response, neg_valence_rat.response, use = "complete.obs"),
    r_pos_val = cor(pos_valence_rat.response, valence.response, use = "complete.obs"),
    r_neg_val = cor(neg_valence_rat.response, valence.response, use = "complete.obs")
  )

# 4195 (5 flags) and r < .10 -> ratings not correlated with group and incoherent (?)
# 4582 (4 flags) and r < .10 -> random, inattentive responding

# exclude 4195 and 4582
study1 <- study1 %>%
  filter(!participant %in% c(4195, 4582))

remain <- study1%>%
  select(all_of(response_variables))%>%
  summarise(across(everything(), ~ sum(!is.na(.))))%>%
  sum()

remain
# 157257(remaining ratings before) - 153196 (remaining ratings)
# 4061 ratings lost by excluding the two participants


#percentage of lost ratings after whole data cleaning
raw_total <- sum(!is.na(study1_raw[response_variables]))
100 * (1- remain/raw_total)
# 4.94% of ratings lost due to data cleaning


# look at distribution of RTs
for (var in RT_variables) {
  
  dev.new()
  
  hist(study1[[var]],
       main = paste("Histogram of", var),
       xlab = var,
       col = "lightblue")
}

# look at distribution of ratings
for (var in response_variables) {
  
  dev.new()
  
  hist(study1[[var]],
       main = paste("Histogram of", var),
       xlab = var,
       col = "lightblue")
}

# mean RTs after data cleaning:
study1 %>%
  select(all_of(RT_variables)) %>%
  unlist() %>%
  mean(na.rm = T)%>%
  round(digits = 2)
# overall mean of RTs: 3.74

study1 %>%
  select(all_of(RT_variables)) %>%
  unlist() %>%
  sd(na.rm = T)%>%
  round(digits = 2)
# sd: 2.4

save(study1, file = "study1.RData")

################ Study 2 ##################################################
# load raw dataframe "study2_raw.RData"
load()

# descriptive statistics for the rating variables before data cleaning
for (var in response_variables) {
  cat("\nDescriptive statistics for:", var, "\n")
  print(describe(study2_raw[[var]]))
}
# descriptive statistics for the RT variables before data cleaning
for (var in RT_variables) {
  cat("\nDescriptive statistics for:", var, "\n")
  print(describe(study2_raw[[var]]))
}
# mean RTs before data cleaning:
study2_raw %>%
  select(all_of(RT_variables)) %>%
  unlist() %>%
  mean(na.rm = T)%>% 
  round(digits = 2)
# overall mean of RTs: 5.41
study2_raw %>%
  select(all_of(RT_variables)) %>%
  unlist() %>%
  sd(na.rm = T)%>%
  round(digits = 2)
# overall sd of RTs: 52.25

# clean data frame: study2
study2 <- study2_raw

#### RT criterion 1 ####
# exclude RTs > 15s
for (var in RT_variables) {
  study2[[var]][study2[[var]] > 15] <- NA
}

# exclude corresponding ratings for RTs > 15s
study2 <- study2 %>%
  mutate(
    pos_valence_rat.response = ifelse(is.na(pos_valence_rat.rt), NA, pos_valence_rat.response),
    neg_valence_rat.response = ifelse(is.na(neg_valence_rat.rt), NA, neg_valence_rat.response),
    valence.response = ifelse(is.na(valence.rt), NA, valence.response),
    arousal.response = ifelse(is.na(arousal.rt), NA, arousal.response),
    familiarity.response = ifelse(is.na(familiarity.rt), NA, familiarity.response)
  )

# how many data points were excluded?
round(100* (colSums(is.na(study2))/ (colSums(is.na(study2)) + colSums(!is.na(study2)))), digits = 2)
## percentages of lost data points per variable:
# participant                 filename                      cat 
# 0.00                     0.00                     0.00 
# col pos_valence_rat.response       pos_valence_rat.rt 
# 0.00                     1.54                     1.54 
# neg_valence_rat.response       neg_valence_rat.rt         valence.response 
# 2.06                     2.06                     2.25 
# valence.rt         arousal.response               arousal.rt 
# 2.25                     3.11                     3.11 
# familiarity.response           familiarity.rt 
# 4.32                     4.32 
# below 5% for every variable -> acceptable

#### RT criterion 2 ####
# exclude corresponding ratings for RTs < 100ms
for (var in RT_variables) {
  study2[[var]][study2[[var]] < 0.1] <- NA
}

# exclude corresponding ratings for RTs < 100ms
study2 <- study2 %>%
  mutate(
    pos_valence_rat.response = ifelse(is.na(pos_valence_rat.rt), NA, pos_valence_rat.response),
    neg_valence_rat.response = ifelse(is.na(neg_valence_rat.rt), NA, neg_valence_rat.response),
    valence.response = ifelse(is.na(valence.rt), NA, valence.response),
    arousal.response = ifelse(is.na(arousal.rt), NA, arousal.response),
    familiarity.response = ifelse(is.na(familiarity.rt), NA, familiarity.response)
  )

# how many data points were excluded?
round(100* (colSums(is.na(study2))/ (colSums(is.na(study2)) + colSums(!is.na(study2)))), digits = 2)
# participant                 filename                      cat 
# 0.00                     0.00                     0.00 
# col pos_valence_rat.response       pos_valence_rat.rt 
# 0.00                     1.54                     1.54 
# neg_valence_rat.response       neg_valence_rat.rt         valence.response 
# 2.07                     2.07                     2.25 
# valence.rt         arousal.response               arousal.rt 
# 2.25                     3.11                     3.11 
# familiarity.response           familiarity.rt 
# 4.35                     4.35 
# still below 5% for every variable -> acceptable


#### Straightlining criterion ####
## straightliner: participant with more than 80% identical ratings

straightliner <- study2%>%
  group_by(participant) %>%
  summarise(across(
    all_of(response_variables),
    ~ max(table(.)) / length(na.omit(.)),
    .names = "prop_same_{.col}"
  )) %>%
  rowwise() %>%
  mutate(over_80_percent = any(c_across(starts_with("prop_same_")) > 0.8)) %>%
  filter(over_80_percent)
# no straightliners

remain <- study2%>%
  select(all_of(response_variables))%>%
  summarise(across(everything(), ~ sum(!is.na(.))))%>%
  sum()
# 58081 remaining ratings

lost <- study2%>%
  select(all_of(response_variables))%>%
  summarise(across(everything(), ~ sum(is.na(.))))%>%
  sum()
# 1589 lost ratings 

#percentage of lost ratings
100 * round(lost/(lost + remain), digits = 4)
# 2.66 % lost ratings

# look at distribution of RTs
for (var in RT_variables) {
  
  dev.new()
  
  hist(study2[[var]],
       main = paste("Histogram of", var),
       xlab = var,
       col = "lightblue")
}

# look at distribution of ratings
for (var in response_variables) {
  
  dev.new()
  
  hist(study2[[var]],
       main = paste("Histogram of", var),
       xlab = var,
       col = "lightblue")
}

# mean RTs after data cleaning:
study2 %>%
  select(all_of(RT_variables)) %>%
  unlist() %>%
  mean(na.rm = T)%>%
  round(digits = 2)
# overall mean of RTs: 3.73

study2 %>%
  select(all_of(RT_variables)) %>%
  unlist() %>%
  sd(na.rm = T)%>%
  round(digits = 2)
# sd: 2.35

#### Participant exclusion criterion:  
# Pearson’s r < .10 (see Stadthagen-Gonzalez et al., 2017)

# for each variable, the correlation between the 
# item means (without this participant's rating) and the participant's rating
# is computed. If r<.10 for multiple variables: exclusion of participant


# bring data in long format
long2 <- study2%>%
  pivot_longer(all_of(response_variables),
               names_to = "variable",
               values_to = "rating")

# leave-one-out item means (without participant's own rating)
long2 <- long2%>%
  group_by(variable, filename)%>%
  mutate(n_item = sum(!is.na(rating)),
         item_mean_loo = (sum(rating, na.rm = TRUE) - rating) / (n_item -1)) %>%
  ungroup()

# compute agreement per participant and variable
agreement2 <- long2%>%
  group_by(participant, variable)%>%
  summarise(
    n_items = sum(!is.na(rating) & !is.na(item_mean_loo)),
    r = if (n_items > 2 && sd(rating, na.rm = TRUE) > 0)
      cor(rating, item_mean_loo, use = "complete.obs", method = "pearson") # or use = "everything"?
    else NA_real_,
    .groups = "drop"
  )%>%
  mutate(flagged = is.na(r) | r<.10)

# participant level
participant_flags2 <- agreement2%>%
  group_by(participant)%>%
  summarise(n_flagged = sum(flagged),
            n_vars = n(),
            mean_r = mean(r, na.rm = TRUE),
            .groups = "drop")%>%
  arrange(desc(n_flagged))

# 4822 (1 flag: familiarity) BUT r > .10
# 6286 (1 flag: familiarity) BUT r > .10



save(study2, file = "study2.RData")



##################### Study 3 #################################################

# load raw dataframe "study3_raw.RData"
load()

# clean data frame: study3
study3 <- study3_raw

# exclude 3 objects that were presented twice by mistake
# Example_Novel_1001_c.jpg, Example_Novel_1002_c.jpg, Example_Novel_1003_c.jpg are the same as
# Novel_72_c.jpg, Novel_73_c.jpg, Novel_74_c.jpg

# thus: exclude Novel_72_c.jpg, Novel_73_c.jpg, Novel_74_c.jpg 
duplicates <- c("Novel_72_c.jpg", "Novel_73_c.jpg", "Novel_74_c.jpg")

study3 <- study3%>%
  filter(!filename %in% duplicates)

study3_nodup <- study3

# descriptive statistics for the rating variables before data cleaning
for (var in response_variables) {
  cat("\nDescriptive statistics for:", var, "\n")
  print(describe(study3[[var]]))
}
# descriptive statistics for the RT variables before data cleaning
for (var in RT_variables) {
  cat("\nDescriptive statistics for:", var, "\n")
  print(describe(study3[[var]]))
}
# mean RTs before data cleaning:
study3 %>%
  select(all_of(RT_variables)) %>%
  unlist() %>%
  mean(na.rm = T)%>% 
  round(digits = 2)
# overall mean of RTs: 4.28
study3 %>%
  select(all_of(RT_variables)) %>%
  unlist() %>%
  sd(na.rm = T)%>%
  round(digits = 2)
# overall sd of RTs: 9.76


#### RT criterion 1 ####
# exclude RTs > 15s
for (var in RT_variables) {
  study3[[var]][study3[[var]] > 15] <- NA
}

# exclude corresponding ratings for RTs > 15s
study3 <- study3 %>%
  mutate(
    pos_valence_rat.response = ifelse(is.na(pos_valence_rat.rt), NA, pos_valence_rat.response),
    neg_valence_rat.response = ifelse(is.na(neg_valence_rat.rt), NA, neg_valence_rat.response),
    valence.response = ifelse(is.na(valence.rt), NA, valence.response),
    arousal.response = ifelse(is.na(arousal.rt), NA, arousal.response),
    familiarity.response = ifelse(is.na(familiarity.rt), NA, familiarity.response)
  )

# how many data points were excluded?
round(100* (colSums(is.na(study3))/ (colSums(is.na(study3)) + colSums(!is.na(study3)))), digits = 2)
## percentages of lost data points per variable:
# participant                 filename                      cat 
# 0.00                     0.00                     0.00 
# col pos_valence_rat.response       pos_valence_rat.rt 
# 0.00                     1.11                     1.11 
# neg_valence_rat.response       neg_valence_rat.rt         valence.response 
# 1.45                     1.45                     1.63 
# valence.rt         arousal.response               arousal.rt 
# 1.63                     2.31                     2.31 
# familiarity.response           familiarity.rt 
# 3.15                     3.15 
# below 5% for every variable -> acceptable


#### RT criterion 2 ####
# exclude corresponding ratings for RTs < 100ms
for (var in RT_variables) {
  study3[[var]][study3[[var]] < 0.1] <- NA
}

# exclude corresponding ratings for RTs < 100ms
study3 <- study3 %>%
  mutate(
    pos_valence_rat.response = ifelse(is.na(pos_valence_rat.rt), NA, pos_valence_rat.response),
    neg_valence_rat.response = ifelse(is.na(neg_valence_rat.rt), NA, neg_valence_rat.response),
    valence.response = ifelse(is.na(valence.rt), NA, valence.response),
    arousal.response = ifelse(is.na(arousal.rt), NA, arousal.response),
    familiarity.response = ifelse(is.na(familiarity.rt), NA, familiarity.response)
  )

# how many data points were excluded?
round(100* (colSums(is.na(study3))/ (colSums(is.na(study3)) + colSums(!is.na(study3)))), digits = 2)
# participant                 filename                      cat                      col 
# 0.00                     0.00                     0.00                     0.00 
# pos_valence_rat.response       pos_valence_rat.rt neg_valence_rat.response       neg_valence_rat.rt 
# 1.11                     1.11                     1.45                     1.45 
# valence.response               valence.rt         arousal.response               arousal.rt 
# 1.63                     1.63                     2.31                     2.31 
# familiarity.response           familiarity.rt 
# 3.15                     3.15 
# still below 5% for every variable -> acceptable

#### Straightlining criterion ####
## straightliner: participant with more than 80% identical ratings

straightliner <- study3%>%
  group_by(participant) %>%
  summarise(across(
    all_of(response_variables),
    ~ max(table(.)) / length(na.omit(.)),
    .names = "prop_same_{.col}"
  )) %>%
  rowwise() %>%
  mutate(over_80_percent = any(c_across(starts_with("prop_same_")) > 0.8)) %>%
  filter(over_80_percent)
# 9865 is flagged as a straightliner
# but looking closely, one can see that he only gives the same answer for 80% of the familiarity ratings
# which is reasonable behavior because 80% of the objects could be equally familiar to the participant
# in the other variables, 9865 shows no straightlining behavior
# keep him in the data set

remain <- study3%>%
  select(all_of(response_variables))%>%
  summarise(across(everything(), ~ sum(!is.na(.))))%>%
  sum()

remain
# 45308 remaining ratings

lost <- study3%>%
  select(all_of(response_variables))%>%
  summarise(across(everything(), ~ sum(is.na(.))))%>%
  sum()

lost
# 892 lost ratings 

#percentage of lost ratings
100 * round(lost/(lost + remain), digits = 4)
# 1.93 % lost ratings

# look at distribution of RTs
for (var in RT_variables) {
  
  dev.new()
  
  hist(study3[[var]],
       main = paste("Histogram of", var),
       xlab = var,
       col = "lightblue")
}

# look at distribution of ratings
for (var in response_variables) {
  
  dev.new()
  
  hist(study3[[var]],
       main = paste("Histogram of", var),
       xlab = var,
       col = "lightblue")
}

# mean RTs after data cleaning:
study3 %>%
  select(all_of(RT_variables)) %>%
  unlist() %>%
  mean(na.rm = T)%>%
  round(digits = 2)
# overall mean of RTs: 3.52

study3 %>%
  select(all_of(RT_variables)) %>%
  unlist() %>%
  sd(na.rm = T)%>%
  round(digits = 2)
# sd: 2.24

#### Participant exclusion criterion:  
# Pearson’s r < .10 (see Stadthagen-Gonzalez et al., 2017)

# for each variable, the correlation between the 
# item means (without this participant's rating) and the participant's rating
# is computed. If r<.10 for multiple variables: exclusion of participant


# bring data in long format
long3 <- study3%>%
  pivot_longer(all_of(response_variables),
                names_to = "variable",
                values_to = "rating")

# leave-one-out item means (without participant's own rating)
long3 <- long3%>%
  group_by(variable, filename)%>%
  mutate(n_item = sum(!is.na(rating)),
         item_mean_loo = (sum(rating, na.rm = TRUE) - rating) / (n_item -1)) %>%
  ungroup()

# compute agreement per participant and variable
agreement3 <- long3%>%
  group_by(participant, variable)%>%
  summarise(
    n_items = sum(!is.na(rating) & !is.na(item_mean_loo)),
    r = if (n_items > 2 && sd(rating, na.rm = TRUE) > 0)
      cor(rating, item_mean_loo, use = "complete.obs", method = "pearson") # or use = "everything"?
    else NA_real_,
  .groups = "drop"
  )%>%
  mutate(flagged = is.na(r) | r<.10)

# participant level
participant_flags3 <- agreement3%>%
  group_by(participant)%>%
  summarise(n_flagged = sum(flagged),
            n_vars = n(),
            mean_r = mean(r, na.rm = TRUE),
            .groups = "drop")%>%
  arrange(desc(n_flagged))

# figure out what happened with 9775

sus3 <- participant_flags3 %>% filter(mean_r < .10) %>% pull(participant)

agreement3 %>% filter(participant %in% sus3) %>% arrange(participant, variable)

p3 <- long3 %>%
  filter(participant %in% 9775) %>%
  select(participant, filename, variable, rating) %>%
  pivot_wider(names_from = variable, values_from = rating) %>%
  group_by(participant) %>%
  summarise(
    r_pos_neg = cor(pos_valence_rat.response, neg_valence_rat.response, use = "complete.obs"),
    r_pos_val = cor(pos_valence_rat.response, valence.response, use = "complete.obs"),
    r_neg_val = cor(neg_valence_rat.response, valence.response, use = "complete.obs")
  )


# 9775: 5 flags -> random, incoherent ratings

# exclude 9775
study3_new <- study3 %>%
  filter(!participant %in% 9775)

remain3 <- study3_new%>%
  select(all_of(response_variables))%>%
  summarise(across(everything(), ~ sum(!is.na(.))))%>%
  sum()

remain3
# 45308 (remaining ratings before) - 44158 (remaining ratings)
# 1150 ratings lost by excluding the participant


#percentage of lost ratings after whole data cleaning
raw_total3 <- sum(!is.na(study3_nodup[response_variables]))
100 * (1- remain3/raw_total3)
# 4.42% of ratings lost due to data cleaning

study3



# rename to avoid confusion
study3_40 <- study3
study3 <- study3_new

study3 <- study3%>%
  mutate(cat = as.factor(cat),
         col = as.factor(col))

save(study3_40, file = "study3_40.RData")
save(study3, file = "study3.RData")

##################### Reliability analysis #################################################
## Reliability Analysis


## preparations
setwd()
library(irr)
library(psych)
library(dplyr)
library(tidyr)
library(lme4)
library(performance)
library(purrr)

# harmonic mean
hm <- function(x) length(x) / sum(1/x)  

get_icc <- function(data, var, study) {
  d <- filter(data, !is.na(.data[[var]]))
  m <- lmer(as.formula(paste(var, "~ 1 + (1|filename) + (1|participant)")), data = d)
  
  vc <- as.data.frame(VarCorr(m))
  # stimulus variance
  vf <- vc$vcov[vc$grp == "filename"]      
  # participant variance
  vp <- vc$vcov[vc$grp == "participant"]  
  # residual variance
  ve <- vc$vcov[vc$grp == "Residual"]   
  
  # raters per stimulus
  k_stim <- hm(count(d, filename)$n)  
  # stimuli per participant
  k_part <- hm(count(d, participant)$n)   
  
  tibble(study = study, dimension = var,
         n_stim = n_distinct(d$filename), n_part = n_distinct(d$participant),
         stim_ICC1 = vf / (vf + vp + ve),
         stim_ICCk = vf / (vf + (vp + ve) / k_stim),
         part_ICC1 = vp / (vf + vp + ve),
         part_ICCk = vp / (vp + (vf + ve) / k_part))
}

studies <- list(Study1 = study1, Study2 = study2, Study3 = study3)

icc_table <- imap_dfr(studies, \(dat, nm)
                      map_dfr(response_variables, \(v) get_icc(dat, v, nm)))

icc_table %>% mutate(across(where(is.numeric) & !c(n_stim, n_part), ~ round(.x, 2)))


icc_csv <- icc_table %>%
  mutate(across(where(is.numeric) & !c(n_stim, n_part), ~ round(.x, 2)))

write.csv(icc_csv, "icc.csv")
