# 3. Descriptive Statistics
setwd()
library(dplyr)
library(ggplot2)
library(tidyverse)

# summarize the response variables
response_variables <- c("pos_valence_rat.response",
                        "neg_valence_rat.response",
                        "valence.response",
                        "arousal.response",
                        "familiarity.response")

################ Study 1 ##################################################
# load data frame "study1.RData"
load()

# mean ratings and standard deviations per valence category
desc_study1 <- study1 %>%
  group_by(cat) %>%
  summarise(across(
    all_of(response_variables),
    list(
      mean = ~format(round(mean(.x, na.rm = TRUE), 2), nsmall = 2),
      sd   = ~format(round(sd(.x, na.rm = TRUE), 2), nsmall = 2)
    )
  ))


# boxplot with individual data points: valence ratings per object category
study1 %>%
  ggplot(aes(x = fct_relevel(as.factor(cat), "2", "3", "1", "0"),
             y = valence.response, fill = cat)) +
  geom_boxplot() +
  geom_jitter(color = "black", size = 0.4, alpha = 0.9) +
  theme_classic() +
  theme(
    legend.position = "none",
    axis.title.x = element_text(size = 45, hjust = 0.5),
    axis.title.y = element_text(size = 45, hjust = 0.5),
    axis.text.x = element_text(size = 45),
    axis.text.y = element_text(size = 45)
  ) +
  labs(
    y = "Bipolar Valence Ratings",
    x = "Object Category"
  ) +
  scale_x_discrete(
    labels = c("2" = "Positive", "3" = "Negative", "1" = "Neutral", "0" = "Novel")
  ) + 
  scale_fill_manual(
    values = c("0" = "blue", "1" = "orange", "2" = "green", "3" = "red")
  )

ggsave(filename = "boxplot_valence_study1.jpg",
       width = 14,
       height = 12,
       dpi = 600)

# note: warning message due to 635 NA values

# boxplot with individual data points: familiarity ratings per object category
study1 %>%
  ggplot(aes(x = fct_relevel(as.factor(cat), "2", "3", "1", "0"),
             y = familiarity.response, fill = cat)) +
  geom_boxplot() +
  geom_jitter(color = "black", size = 0.4, alpha = 0.9) +
  theme_classic() +
  theme(
    legend.position = "none",
    axis.title.x = element_text(size = 45, hjust = 0.5),
    axis.title.y = element_text(size = 45, hjust = 0.5),
    axis.text.x = element_text(size = 45),
    axis.text.y = element_text(size = 45)
  ) +
  labs(
    y = "Familiarity Ratings",
    x = "Object Category"
  ) +
  scale_x_discrete(
    labels = c("2" = "Positive", "3" = "Negative", "1" = "Neutral", "0" = "Novel")
  ) + 
  scale_fill_manual(
    values = c("0" = "blue", "1" = "orange", "2" = "green", "3" = "red")
  )

ggsave(filename = "boxplot_familiarity_study1.jpg",
       width = 14,
       height = 12,
       dpi = 600)
# note: warning message due to 1322 NA values
################ Study 2 ##################################################
# load demo data frame "study2.RData"
load()

# mean ratings and standard deviations per object category
desc_study2 <- study2 %>%
  group_by(cat) %>%
  summarise(across(
    all_of(response_variables),
    list(
      mean = ~format(round(mean(.x, na.rm = TRUE), 2), nsmall = 2),
      sd   = ~format(round(sd(.x, na.rm = TRUE), 2), nsmall = 2)
    )
  ))

# color vs. black-and-white 
study2%>%
  group_by(col)%>%
  summarise(M = round(mean(valence.response, na.rm = TRUE), 2),
            SD = round(sd(valence.response, na.rm = TRUE), 2))%>%
  as.data.frame()

# col     M    SD
# 1   0 49.68 25.29
# 2   1 50.87 26.97

# boxplot with individual data points: valence ratings per object category
study2 %>%
  ggplot(aes(x = fct_relevel(as.factor(cat), "2", "3", "1"),
             y = valence.response, fill = cat)) +
  geom_boxplot() +
  geom_jitter(color = "black", size = 0.4, alpha = 0.9) +
  theme_classic() +
  theme(
    legend.position = "none",
    axis.title.x = element_text(size = 45, hjust = 0.5),
    axis.title.y = element_text(size = 45, hjust = 0.5),
    axis.text.x = element_text(size = 45),
    axis.text.y = element_text(size = 45)
  ) +
  labs(
    y = "Bipolar Valence Ratings",
    x = "Object Category"
  ) +
  scale_x_discrete(
    labels = c("2" = "Positive", "3" = "Negative", "1" = "Neutral")
  ) + 
  scale_fill_manual(
    values = c("1" = "orange", "2" = "green", "3" = "red")
  )

ggsave(filename = "boxplot_valence_study2.jpg",
       width = 14,
       height = 12,
       dpi = 600)
# note: warning message due to 268 NA values

# boxplot with individual data points: valence ratings per color type
study2 %>%
  ggplot(aes(x = col, y = valence.response, fill = col)) +
  geom_boxplot() +
  geom_jitter(color = "black", size = 0.4, alpha = 0.9) +
  theme_classic() +
  theme(
    legend.position = "none",
    axis.title.x = element_text(size = 45, hjust = 0.5),
    axis.title.y = element_text(size = 45, hjust = 0.5),
    axis.text.x = element_text(size = 45),
    axis.text.y = element_text(size = 45)
  ) +
  labs(
    y = "Bipolar Valence Ratings",
    x = "Color Type"
  ) +
  scale_x_discrete(
    labels = c("0" = "Grayscale", "1" = "Colored")
  ) + 
  scale_fill_manual(
    values = c("0" = "grey", "1" = "violet")
  )

ggsave(filename = "boxplot_valence_col_study2.jpg",
       width = 14,
       height = 12,
       dpi = 600)
# note: warning message due to 268 NA values



############## Study 3

desc_study3 <- study3 %>%
  group_by(cat) %>%
  summarise(across(
    all_of(response_variables),
    list(
      mean = ~format(round(mean(.x, na.rm = TRUE), 2), nsmall = 2),
      sd   = ~format(round(sd(.x, na.rm = TRUE), 2), nsmall = 2)
    )
  ))

# color vs. black-and-white 
study3%>%
  group_by(col)%>%
  summarise(M = round(mean(valence.response, na.rm = TRUE), 2),
            SD = round(sd(valence.response, na.rm = TRUE), 2))%>%
  as.data.frame()


# col     M    SD
# 1   0 51.27 25.04
# 2   1 47.62 24.71


# boxplot with individual data points: valence ratings per object category
study3 %>%
  ggplot(aes(x = fct_relevel(as.factor(cat), "2", "3", "1", "0"),
             y = valence.response, fill = cat)) +
  geom_boxplot() +
  geom_jitter(color = "black", size = 0.4, alpha = 0.9) +
  theme_classic() +
  theme(
    legend.position = "none",
    axis.title.x = element_text(size = 45, hjust = 0.5),
    axis.title.y = element_text(size = 45, hjust = 0.5),
    axis.text.x = element_text(size = 45),
    axis.text.y = element_text(size = 45)
  ) +
  labs(
    y = "Bipolar Valence Ratings",
    x = "Object Category"
  ) +
  scale_x_discrete(
    labels = c("2" = "Positive", "3" = "Negative", "1" = "Neutral", "0" = "Novel")
  ) + 
  scale_fill_manual(
    values = c("0" = "blue", "1" = "orange", "2" = "green", "3" = "red")
  )

ggsave(filename = "boxplot_valence_study3.jpg",
       width = 14,
       height = 12,
       dpi = 600)
# note: warning message due to 150 NA values

# boxplot with individual data points: valence ratings per color type
study3 %>%
  ggplot(aes(x = col, y = valence.response, fill = col)) +
  geom_boxplot() +
  geom_jitter(color = "black", size = 0.4, alpha = 0.9) +
  theme_classic() +
  theme(
    legend.position = "none",
    axis.title.x = element_text(size = 45, hjust = 0.5),
    axis.title.y = element_text(size = 45, hjust = 0.5),
    axis.text.x = element_text(size = 45),
    axis.text.y = element_text(size = 45)
  ) +
  labs(
    y = "Bipolar Valence Ratings",
    x = "Color Type"
  ) +
  scale_x_discrete(
    labels = c("0" = "Grayscale", "1" = "Colored")
  ) + 
  scale_fill_manual(
    values = c("0" = "grey", "1" = "violet")
  )

ggsave(filename = "boxplot_valence_col_study3.jpg",
       width = 14,
       height = 12,
       dpi = 600)
# note: warning message due to 150 NA values


# boxplot with individual data points: familiarity ratings per object category
study3 %>%
  ggplot(aes(x = fct_relevel(as.factor(cat), "2", "3", "1", "0"),
             y = familiarity.response, fill = cat)) +
  geom_boxplot() +
  geom_jitter(color = "black", size = 0.4, alpha = 0.9) +
  theme_classic() +
  theme(
    legend.position = "none",
    axis.title.x = element_text(size = 45, hjust = 0.5),
    axis.title.y = element_text(size = 45, hjust = 0.5),
    axis.text.x = element_text(size = 45),
    axis.text.y = element_text(size = 45)
  ) +
  labs(
    y = "Familiarity Ratings",
    x = "Object Category"
  ) +
  scale_x_discrete(
    labels = c("2" = "Positive", "3" = "Negative", "1" = "Neutral", "0" = "Novel")
  ) + 
  scale_fill_manual(
    values = c("0" = "blue", "1" = "orange", "2" = "green", "3" = "red")
  )

ggsave(filename = "boxplot_familiarity_study3.jpg",
       width = 14,
       height = 12,
       dpi = 600)



