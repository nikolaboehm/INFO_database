# INFO database
# Picture-naming study: naming norms per picture and response behavior

library(readxl)
library(writexl)
library(dplyr)

# final analysis

# read data (sheet "Sheet1"; the sheet "Coding scheme" describes all columns)
data_naming_info_all2  <- read_excel("IN/INFO_naming_responses.xlsx")
names(data_naming_info_all2)
data_naming_info_all2 <- arrange(data_naming_info_all2, subject_id, picture_file, textbox_number)

# summary per picture
# only first response
table(data_naming_info_all2$first_response)
data_naming_info_all3 <- data_naming_info_all2[data_naming_info_all2$first_response == 1, ]
# check
length(table(data_naming_info_all3$picture_file)) # = 680
length(table(data_naming_info_all3$subject_id))   # = 153

# picture information and number of participants who saw each picture
picture_all <- data_naming_info_all2 %>%
  group_by(study, picture_file) %>%
  summarise(picture_id                   = first(picture_id),
            picture_valence_group        = first(picture_valence_group),
            picture_color                = first(picture_color),
            n_participants_picture_seen  = n_distinct(subject_id),
            .groups = "drop")

names(picture_all)

# only names = naming, proper name and reading
table(data_naming_info_all3$response_category)
data_naming_info_all4 <- data_naming_info_all3[data_naming_info_all3$response_category %in% c("naming", "proper name", "reading"), ]

# number of participants whose first response was a name
picture_s <- data_naming_info_all4 %>%
  group_by(study, picture_file) %>%
  summarise(picture_id                     = first(picture_id),
            picture_valence_group          = first(picture_valence_group),
            picture_color                  = first(picture_color),
            n_participants_valid_response  = n_distinct(subject_id),
            .groups = "drop")
names(picture_s)

# name frequencies per picture: modal name(s), H and the four most frequent names
picture_s1 <- data_naming_info_all4 %>%
  count(picture_file, response_lemma, name = "freq") %>%
  group_by(picture_file) %>%
  arrange(desc(freq), response_lemma, .by_group = TRUE) %>%
  mutate(p = freq / sum(freq)) %>%
  summarise(n_different_names = n(),
            modal_name        = paste(response_lemma[freq == max(freq)], collapse = " / "),
            n_modal_names     = sum(freq == max(freq)),
            H                 = sum(p * log2(1 / p)),
            name_1            = response_lemma[1],
            percent_1         = 100 * p[1],
            name_2            = nth(response_lemma, 2),
            percent_2         = 100 * nth(p, 2),
            name_3            = nth(response_lemma, 3),
            percent_3         = 100 * nth(p, 3),
            name_4            = nth(response_lemma, 4),
            percent_4         = 100 * nth(p, 4),
            .groups = "drop")

# combine all tables
names(picture_all)
p_norms <- left_join(picture_s1, picture_all %>% select(picture_file, n_participants_picture_seen, picture_valence_group, picture_color), by = "picture_file")
p_norms <- left_join(p_norms, picture_s %>% select(picture_file, n_participants_valid_response), by = "picture_file")
names(p_norms)
p_norms1 <- p_norms %>% select(picture_file, picture_valence_group, picture_color, n_participants_picture_seen, n_participants_valid_response, n_different_names, modal_name, n_modal_names, H, name_1, percent_1, name_2, percent_2, name_3, percent_3, name_4, percent_4)
write_xlsx(p_norms1, "OUT/INFO_norms_naming.xlsx")

# summary by valence category and picture version (Table S2_2)
summary_tab <- p_norms %>%
  group_by(picture_valence_group, picture_color) %>%
  summarise(
    n_pictures = n(),
    n_participants_picture_seen_M   = mean(n_participants_picture_seen, na.rm = TRUE),
    n_participants_picture_seen_SD  = sd(n_participants_picture_seen,   na.rm = TRUE),
    n_participants_picture_seen_Min = min(n_participants_picture_seen,  na.rm = TRUE),
    n_participants_picture_seen_Max = max(n_participants_picture_seen,  na.rm = TRUE),

    n_participants_valid_response_M   = mean(n_participants_valid_response, na.rm = TRUE),
    n_participants_valid_response_SD  = sd(n_participants_valid_response,   na.rm = TRUE),
    n_participants_valid_response_Min = min(n_participants_valid_response,  na.rm = TRUE),
    n_participants_valid_response_Max = max(n_participants_valid_response,  na.rm = TRUE),

    n_different_names_M   = mean(n_different_names, na.rm = TRUE),
    n_different_names_SD  = sd(n_different_names,   na.rm = TRUE),
    n_different_names_Min = min(n_different_names,  na.rm = TRUE),
    n_different_names_Max = max(n_different_names,  na.rm = TRUE),

    H_M   = mean(H, na.rm = TRUE),
    H_SD  = sd(H,   na.rm = TRUE),
    H_Min = min(H,  na.rm = TRUE),
    H_Max = max(H,  na.rm = TRUE),

    percent_1_M   = mean(percent_1, na.rm = TRUE),
    percent_1_SD  = sd(percent_1,   na.rm = TRUE),
    percent_1_Min = min(percent_1,  na.rm = TRUE),
    percent_1_Max = max(percent_1,  na.rm = TRUE),

    percent_2_M   = mean(percent_2, na.rm = TRUE),
    percent_2_SD  = sd(percent_2,   na.rm = TRUE),
    percent_2_Min = min(percent_2,  na.rm = TRUE),
    percent_2_Max = max(percent_2,  na.rm = TRUE),

    percent_3_M   = mean(percent_3, na.rm = TRUE),
    percent_3_SD  = sd(percent_3,   na.rm = TRUE),
    percent_3_Min = min(percent_3,  na.rm = TRUE),
    percent_3_Max = max(percent_3,  na.rm = TRUE),

    percent_4_M   = mean(percent_4, na.rm = TRUE),
    percent_4_SD  = sd(percent_4,   na.rm = TRUE),
    percent_4_Min = min(percent_4,  na.rm = TRUE),
    percent_4_Max = max(percent_4,  na.rm = TRUE),

    .groups = "drop") %>%
  arrange(picture_valence_group, desc(picture_color))

write_xlsx(summary_tab, "OUT/INFO_norms_naming_sum.xlsx")

# means needed for text: all pictures, per valence category, per picture version
p_norms %>% summarise(n_pictures = n(), agreement = mean(percent_1), H = mean(H))
p_norms %>% group_by(picture_valence_group) %>% summarise(agreement = mean(percent_1), H = mean(H))
p_norms %>% group_by(picture_color) %>% summarise(agreement = mean(percent_1), H = mean(H))

# colour vs. black-and-white version of the same motif: correlations and mean differences
p_norms$motif <- sub("_(c|bw)\\.jpg$", "", p_norms$picture_file)
c_v   <- p_norms[p_norms$picture_color == "c",  c("motif", "percent_1", "H")]
bw_v  <- p_norms[p_norms$picture_color == "bw", c("motif", "percent_1", "H")]
pairs <- merge(c_v, bw_v, by = "motif", suffixes = c("_c", "_bw"))   # 340 motifs
nrow(pairs)
cor.test(pairs$percent_1_c, pairs$percent_1_bw)
cor.test(pairs$H_c, pairs$H_bw)
mean(pairs$percent_1_c - pairs$percent_1_bw); sd(pairs$percent_1_c - pairs$percent_1_bw)
mean(pairs$H_c - pairs$H_bw);                 sd(pairs$H_c - pairs$H_bw)

# descriptive naming behaviour
names(data_naming_info_all2)
length(table(data_naming_info_all2$subject_id))   # 153
length(table(data_naming_info_all2$picture_file)) # 680
table(data_naming_info_all2$textbox_number)

# number of filled text boxes per picture (entries coded as empty, e.g. a space or "x", are not counted)
boxes_trial <- data_naming_info_all2 %>%
  group_by(study, subject_id, picture_file, naming_start_time) %>%
  summarise(n_boxes = sum(response_category != "empty"), .groups = "drop")

# mean per participant
boxes_person <- boxes_trial %>%
  group_by(study, subject_id) %>%
  summarise(boxes_mean = mean(n_boxes), .groups = "drop")

# M, SD and range per subsample
boxes_study <- boxes_person %>%
  group_by(study) %>%
  summarise(n_participants = n(),
            M   = mean(boxes_mean),
            SD  = sd(boxes_mean),
            Min = min(boxes_mean),
            Max = max(boxes_mean),
            .groups = "drop")

# overall
boxes_total <- boxes_person %>%
  summarise(study = "all",
            n_participants = n(),
            M   = mean(boxes_mean),
            SD  = sd(boxes_mean),
            Min = min(boxes_mean),
            Max = max(boxes_mean))

boxes_summary <- bind_rows(boxes_study, boxes_total)
print(as.data.frame(boxes_summary), digits = 3)

# comparison of the subsamples: filled text boxes per picture (participant means)
summary(aov(boxes_mean ~ study, data = boxes_person))

# only first response per participant and picture
first <- data_naming_info_all3
table(first$first_response)
# sort categories (entries coded as empty never occur as first responses)
first$response_category <- factor(first$response_category,
                                  levels = c("naming", "proper name", "reading", "evaluation", "negation",
                                             "association", "comment", "onomatopoeia", "unclear"))
stopifnot(!any(is.na(first$response_category)))   # every first response has one of these categories

# number per category and subsample and total
n_tab <- table(first$response_category, first$study)
n_tab <- cbind(n_tab, all = rowSums(n_tab))

# percent per subsample (each column adds up to 100 %)
pct_tab <- round(100 * prop.table(n_tab, margin = 2), 1)

# add row: names total (naming + proper name + reading)
names_row <- round(100 * colSums(n_tab[c("naming", "proper name", "reading"), ]) / colSums(n_tab), 1)
pct_tab <- rbind(pct_tab, names = names_row)

n_tab          # frequencies
pct_tab        # percent
colSums(n_tab) # first responses per subsample

# transpose table
pct_df <- as.data.frame(t(pct_tab))
colnames(pct_df) <- paste0("pct_", gsub(" ", "_", colnames(pct_df)))
pct_df$n_first_responses <- colSums(n_tab)
pct_df$study <- rownames(pct_df)

# combine with boxes_summary (Table S2_1)
behaviour_summary <- boxes_summary %>%
  rename(boxes_M = M, boxes_SD = SD, boxes_Min = Min, boxes_Max = Max) %>%
  mutate(boxes_M   = round(boxes_M, 2),
         boxes_SD  = round(boxes_SD, 2),
         boxes_Min = round(boxes_Min, 2),
         boxes_Max = round(boxes_Max, 2)) %>%
  left_join(pct_df, by = "study") %>%
  relocate(n_first_responses, .after = boxes_Max)

print(as.data.frame(behaviour_summary))
write_xlsx(behaviour_summary, "OUT/INFO_naming_response_behaviour_summary.xlsx")


