# 4. Object List Creation
setwd()
library(psych)
library(tidyr)
library(dplyr)

response_variables <- c("pos_valence_rat.response",
                        "neg_valence_rat.response",
                        "valence.response",
                        "arousal.response",
                        "familiarity.response")

################ Study 1 ##################################################
# load data frame "study1.RData"
load()

# create data frame with object names, valence category and color category
objects1 <- study1[, c("filename", "cat", "col")]
objects1 <- distinct(objects1)

# add mean ratings and standard deviations per object
means1 <- study1 %>%
  group_by(filename) %>%
  summarise(across(all_of(response_variables), ~ mean(.x, na.rm = TRUE), .names = "m_{.col}"))

sd1 <- study1 %>%
  group_by(filename)%>%
  summarise(across(all_of(response_variables), ~ sd(.x, na.rm = T), .names = "sd_{.col}"))

objects1 <- merge(objects1, means1, by = "filename", all = T)
objects1 <- merge(objects1, sd1, by = "filename", all = T)

# change order of columns
col_order <- c("filename", "cat", "col",
               "m_pos_valence_rat.response", "sd_pos_valence_rat.response", 
               "m_neg_valence_rat.response", "sd_neg_valence_rat.response", 
               "m_valence.response", "sd_valence.response", 
               "m_arousal.response", "sd_arousal.response",
               "m_familiarity.response", "sd_familiarity.response")
objects1  <- objects1[, col_order]

# rename columns
names(objects1)[names(objects1) == "m_pos_valence_rat.response"] <- "m_positivity"
names(objects1)[names(objects1) == "sd_pos_valence_rat.response"] <- "sd_positivity"
names(objects1)[names(objects1) == "m_neg_valence_rat.response"] <- "m_negativity"
names(objects1)[names(objects1) == "sd_neg_valence_rat.response"] <- "sd_negativity"
names(objects1)[names(objects1) == "m_valence.response"] <- "m_valence"
names(objects1)[names(objects1) == "sd_valence.response"] <- "sd_valence"
names(objects1)[names(objects1) == "m_arousal.response"] <- "m_arousal"
names(objects1)[names(objects1) == "sd_arousal.response"] <- "sd_arousal"
names(objects1)[names(objects1) == "m_familiarity.response"] <- "m_familiarity"
names(objects1)[names(objects1) == "sd_familiarity.response"] <- "sd_familiarity"


## calculate ambivalence score (Thompson, Zanna, Griffin; 1995)
# formula: (P + N)/2 - [P - N]

objects1 <- objects1%>%
  mutate(ambivalence = (m_positivity + m_negativity)/2 - abs(m_positivity - m_negativity))


save(data = objects1, file = "objects1.RData")
################ Study 2 ##################################################
# load data frame "study2.RData"
load()

# create data frame with object names, valence category and color category
objects2 <- study2[, c("filename", "cat", "col")]
objects2 <- distinct(objects2)

# add mean ratings and standard deviations per object
means2 <- study2 %>%
  group_by(filename) %>%
  summarise(across(all_of(response_variables), ~ mean(.x, na.rm = TRUE), .names = "m_{.col}"))

sd2 <- study2 %>%
  group_by(filename)%>%
  summarise(across(all_of(response_variables), ~ sd(.x, na.rm = T), .names = "sd_{.col}"))

objects2 <- merge(objects2, means2, by = "filename", all = T)
objects2 <- merge(objects2, sd2, by = "filename", all = T)

# change order of columns
col_order <- c("filename", "cat", "col",
               "m_pos_valence_rat.response", "sd_pos_valence_rat.response", 
               "m_neg_valence_rat.response", "sd_neg_valence_rat.response", 
               "m_valence.response", "sd_valence.response", 
               "m_arousal.response", "sd_arousal.response",
               "m_familiarity.response", "sd_familiarity.response")
objects2  <- objects2[, col_order]

# rename columns
names(objects2)[names(objects2) == "m_pos_valence_rat.response"] <- "m_positivity"
names(objects2)[names(objects2) == "sd_pos_valence_rat.response"] <- "sd_positivity"
names(objects2)[names(objects2) == "m_neg_valence_rat.response"] <- "m_negativity"
names(objects2)[names(objects2) == "sd_neg_valence_rat.response"] <- "sd_negativity"
names(objects2)[names(objects2) == "m_valence.response"] <- "m_valence"
names(objects2)[names(objects2) == "sd_valence.response"] <- "sd_valence"
names(objects2)[names(objects2) == "m_arousal.response"] <- "m_arousal"
names(objects2)[names(objects2) == "sd_arousal.response"] <- "sd_arousal"
names(objects2)[names(objects2) == "m_familiarity.response"] <- "m_familiarity"
names(objects2)[names(objects2) == "sd_familiarity.response"] <- "sd_familiarity"



objects2 <- objects2%>%
  mutate(ambivalence = (m_positivity + m_negativity)/2 - abs(m_positivity - m_negativity))

save(data = objects2, file = "objects2.RData")

################# Study 3 ###########################
# load data frame "study3.RData"
load()

# create data frame with object names, valence category and color category
objects3 <- study3[, c("filename", "cat", "col")]
objects3 <- distinct(objects3)

# add mean ratings and standard deviations per object
means3 <- study3 %>%
  group_by(filename) %>%
  summarise(across(all_of(response_variables), ~ mean(.x, na.rm = TRUE), .names = "m_{.col}"))

sd3 <- study3 %>%
  group_by(filename)%>%
  summarise(across(all_of(response_variables), ~ sd(.x, na.rm = T), .names = "sd_{.col}"))

objects3 <- merge(objects3, means3, by = "filename", all = T)
objects3 <- merge(objects3, sd3, by = "filename", all = T)

# change order of columns
col_order <- c("filename", "cat", "col",
               "m_pos_valence_rat.response", "sd_pos_valence_rat.response", 
               "m_neg_valence_rat.response", "sd_neg_valence_rat.response", 
               "m_valence.response", "sd_valence.response", 
               "m_arousal.response", "sd_arousal.response",
               "m_familiarity.response", "sd_familiarity.response")
objects3  <- objects3[, col_order]

# rename columns
names(objects3)[names(objects3) == "m_pos_valence_rat.response"] <- "m_positivity"
names(objects3)[names(objects3) == "sd_pos_valence_rat.response"] <- "sd_positivity"
names(objects3)[names(objects3) == "m_neg_valence_rat.response"] <- "m_negativity"
names(objects3)[names(objects3) == "sd_neg_valence_rat.response"] <- "sd_negativity"
names(objects3)[names(objects3) == "m_valence.response"] <- "m_valence"
names(objects3)[names(objects3) == "sd_valence.response"] <- "sd_valence"
names(objects3)[names(objects3) == "m_arousal.response"] <- "m_arousal"
names(objects3)[names(objects3) == "sd_arousal.response"] <- "sd_arousal"
names(objects3)[names(objects3) == "m_familiarity.response"] <- "m_familiarity"
names(objects3)[names(objects3) == "sd_familiarity.response"] <- "sd_familiarity"


## calculate ambivalence score (Thompson, Zanna, Griffin; 1995)
# formula: (P + N)/2 - [P - N]

objects3 <- objects3%>%
  mutate(ambivalence = (m_positivity + m_negativity)/2 - abs(m_positivity - m_negativity))




save(data = objects3, file = "objects3.RData")



################### add number of ratings per rating dimension as a column ######
 add_n_ratings <- function(objects, study_data) {
   # count number of valid (non-NA) ratings per object and dimension
   n_df <- study_data%>%
     group_by(filename)%>%
     summarise(across(all_of(response_variables),
                       ~sum(!is.na(.x)),
                       .names = "n_{.col}"),
                .groups = "drop")
  # same renaming as for the means and SDs
   names(n_df) <- sub("pos_valence_rat.response", "positivity", names(n_df))
   names(n_df) <- sub("neg_valence_rat.response", "negativity", names(n_df))
   names(n_df) <- sub("\\.response$", "", names(n_df))
   
   objects <- left_join(objects, n_df, by = "filename")
   
  # order: m, sd, n for each dimension, ambivalence at the end
   dims <- c("positivity", "negativity", "valence", "arousal", "familiarity")
   col_order <- c("filename", "cat", "col",
                  unlist(lapply(dims, function(d) paste0(c("m_", "sd_", "n_"), d))),
                  "ambivalence")
   objects[, col_order]
 }

# Study 1
load(study1.RData)
load(objects1.RData)

objects1_n <- add_n_ratings(objects1, study1)
save(objects1_n, file = "objects1_n.RData")

# Study 2
load(study2.RData)
load(objects2.RData)

objects2_n <- add_n_ratings(objects2, study2)
save(objects2_n, file = "objects2_n.RData")

# Study 3
load(study3.RData)
load(objects3.RData)

objects3_n <- add_n_ratings(objects3, study3)
save(objects3_n, file = "objects3_n.RData")
