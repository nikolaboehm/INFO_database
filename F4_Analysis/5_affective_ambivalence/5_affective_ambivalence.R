# 5. Affective Ambivalence
setwd()

library(ggplot2)
library(forcats)
library(dplyr)

################ Study 1 ##################################################
# load data frame "objects1.RData"
load()

# correlation between positivity and negativity: r = -0.89
round(cor(objects1$m_positivity, objects1$m_negativity,
    method = "pearson",
    use = "pairwise.complete.obs"),
    digits = 2)

# plot relationship between positivity and negativity
ggplot(objects1, aes(x = m_positivity, 
                         y = m_negativity, 
                         color = fct_relevel(as.factor(cat), "2", "3", "1", "0"))) + 
  geom_point(size = 1) +
  scale_color_manual(
    values = c("0" = "blue", "1" = "orange", "2" = "green", "3" = "red"),
    labels = c("0" = "Novel", "1" = "Neutral", "2" = "Positive", "3" = "Negative")
  ) +
  scale_x_continuous(limits = c(0, 100)) +
  scale_y_continuous(limits = c(0, 100)) +
  theme_classic() +
  theme(
    legend.position = c(.8, .8),
    axis.title.x = element_text(size = 40, hjust = 0.5),
    axis.title.y = element_text(size = 40, hjust = 0.5),
    axis.text.x = element_text(size = 40),
    axis.text.y = element_text(size = 40),
    legend.text = element_text(size = 40),
    legend.title = element_text(size = 40)
  ) +
  labs(
    x = "Positivity Ratings",
    y = "Negativity Ratings",
    color = "Object Category:", 
  )+
  guides(color = guide_legend(override.aes = list(size = 4))
  )

ggsave(filename = "positivity_negativity_study1.jpg",
       width = 12,
       height = 10,
       dpi = 600)

# correlation between positivity and bipolar valence: r = 0.99
round(cor(objects1$m_positivity, objects1$m_valence,
          method = "pearson",
          use = "pairwise.complete.obs"),
      digits = 2)

# correlation between negativity and bipolar valence: r = -0.94
round(cor(objects1$m_negativity, objects1$m_valence,
          method = "pearson",
          use = "pairwise.complete.obs"),
      digits = 2)


## Ambivalence analysis based on 
# ambivalence score (Thompson, Zanna, Griffin; 1995)
# formula: (P + N)/2 - [P - N]
#  (P + N)/2: high when both components are high (intensity)
#  - [P - N]: unambiguousness
# penalizes cases in which positivity is high and negativity is low and vice versa
objects1 %>%
  ggplot(aes(x = fct_relevel(as.factor(cat), "2", "3", "1", "0"),
             y = ambivalence, fill = as.factor(cat))) +
  geom_boxplot() +
  geom_jitter(color = "black", size = 0.4, alpha = 0.9) +
  coord_cartesian(ylim = c(-50, 100)) +
  theme_classic() +
  theme(
    legend.position = "none",
    axis.title.x = element_text(size = 45, hjust = 0.5),
    axis.title.y = element_text(size = 45, hjust = 0.5),
    axis.text.x = element_text(size = 45),
    axis.text.y = element_text(size = 45)
  ) +
  labs(
    y = "Ambivalence Scores: Study 1",
    x = "Object Category"
  ) +
  scale_x_discrete(
    labels = c("2" = "Positive", "3" = "Negative", "1" = "Neutral", "0" = "Novel")
  ) +
  scale_fill_manual(
    values = c("0" = "blue", "1" = "orange", "2" = "green", "3" = "red")
  )

# interpretation:
# (p+n)/2: intensity: how strongly the object is evaluated overall
# |p-n|: conflict penalty: how one-sided is the rating?
# range: -50 (one-sided) to 100 (ambivalent)

# positive and negative objects are not ambivalent at all, they are very clearly evaluated one-sidedly
# (negative ambivalence scores)
# neutral and novel objects: small but positive scores
# these can also arise from weak but balanced ratings (expected for neutral objects)
# no category approached high ambivalence

# mean ambivalence per category

objects1%>%
  group_by(cat)%>%
  summarise(
    n = n(),
    mean = round(mean(ambivalence, na.rm = TRUE),2),
    sd = round(sd(ambivalence, na.rm = TRUE),2),
  )%>%
  as.data.frame()

# cat   n   mean    sd
# 1   1 158  15.53 12.38
# 2   0 135  24.39  6.14
# 3   2  58 -17.51 14.92
# 4   3  57 -24.97 11.50

ggsave(filename = "boxplot_ambivalence_study1.jpg",
       width = 14,
       height = 12,
       dpi = 600)


################ Study 2 ##################################################
# load data frame  "objects2.RData"
load()

# correlation between positivity and negativity: r = -0.95
round(cor(objects2$m_positivity, objects2$m_negativity,
          method = "pearson",
          use = "pairwise.complete.obs"),
      digits = 2)

# plot relationship between positivity and negativity
ggplot(objects2, aes(x = m_positivity, 
                     y = m_negativity, 
                     color = fct_relevel(as.factor(cat), "2", "3", "1"))) + 
  geom_point(size = 1) +
  scale_color_manual(
    values = c("1" = "orange", "2" = "green", "3" = "red"),
    labels = c("1" = "Neutral", "2" = "Positive", "3" = "Negative")
  ) +
  scale_x_continuous(limits = c(0, 100)) +
  scale_y_continuous(limits = c(0, 100)) +
  theme_classic() +
  theme(
    legend.position = c(.8, .8),
    axis.title.x = element_text(size = 40, hjust = 0.5),
    axis.title.y = element_text(size = 40, hjust = 0.5),
    axis.text.x = element_text(size = 40),
    axis.text.y = element_text(size = 40),
    legend.text = element_text(size = 40),
    legend.title = element_text(size = 40)
  ) +
  labs(
    x = "Positivity Ratings",
    y = "Negativity Ratings",
    color = "Object Category:", 
  )+
  guides(color = guide_legend(override.aes = list(size = 4))
  )

ggsave(filename = "positivity_negativity_study2.jpg",
       width = 12,
       height = 10,
       dpi = 600)

# correlation between positivity and bipolar valence: r = 0.99
round(cor(objects2$m_positivity, objects2$m_valence,
          method = "pearson",
          use = "pairwise.complete.obs"),
      digits = 2)

# correlation between negativity and bipolar valence: r = -0.97
round(cor(objects2$m_negativity, objects2$m_valence,
          method = "pearson",
          use = "pairwise.complete.obs"),
      digits = 2)

## Ambivalence analysis based on 
# ambivalence score (Thompson, Zanna, Griffin; 1995)
# formula: (P + N)/2 - [P - N]
#  (P + N)/2: high when both components are high (intensity)
#  - [P - N]: unambiguousness
# penalizes cases in which positivity is high and negativity is low and vice versa

objects2 %>%
  ggplot(aes(x = fct_relevel(as.factor(cat), "2", "3", "1", "0"),
             y = ambivalence, fill = as.factor(cat))) +
  geom_boxplot() +
  geom_jitter(color = "black", size = 0.4, alpha = 0.9) +
  coord_cartesian(ylim = c(-50, 100)) +
  theme_classic() +
  theme(
    legend.position = "none",
    axis.title.x = element_text(size = 45, hjust = 0.5),
    axis.title.y = element_text(size = 45, hjust = 0.5),
    axis.text.x = element_text(size = 45),
    axis.text.y = element_text(size = 45)
  ) +
  labs(
    y = "Ambivalence Scores: Study 2",
    x = "Object Category"
  ) +
  scale_x_discrete(
    labels = c("2" = "Positive", "3" = "Negative", "1" = "Neutral", "0" = "Novel")
  ) +
  scale_fill_manual(
    values = c("0" = "blue", "1" = "orange", "2" = "green", "3" = "red")
  )

# interpretation:
# (p+n)/2: intensity: how strongly the object is evaluated overall
# |p-n|: conflict penalty: how one-sided is the rating?
# range: -50 (one-sided) to 100 (ambivalent)

# positive and negative objects are not ambivalent at all, they are very clearly evaluated one-sidedly
# (negative ambivalence scores)
# neutral and novel objects: small but positive scores
# these can also arise from weak but balanced ratings (expected for neutral objects)
# no category approached high ambivalence

# mean ambivalence per category

objects2%>%
  group_by(cat)%>%
  summarise(
    n = n(),
    mean = round(mean(ambivalence, na.rm = TRUE),2),
    sd = round(sd(ambivalence, na.rm = TRUE),2),
  )%>%
  as.data.frame()

# cat   n   mean    sd
# 1   1 148  23.65 10.57
# 2   2  42 -16.66 13.04
# 3   3  44 -22.65 12.11

ggsave(filename = "boxplot_ambivalence_study2.jpg",
       width = 14,
       height = 12,
       dpi = 600)

##################### Study 3 #####################
# correlation between positivity and negativity: r = -0.96
round(cor(objects3$m_positivity, objects3$m_negativity,
          method = "pearson",
          use = "pairwise.complete.obs"),
      digits = 2)

# plot relationship between positivity and negativity
ggplot(objects3, aes(x = m_positivity, 
                     y = m_negativity, 
                     color = fct_relevel(as.factor(cat), "2", "3", "1", "0"))) + 
  geom_point(size = 1) +
  scale_color_manual(
    values = c("0" = "blue", "1" = "orange", "2" = "green", "3" = "red"),
    labels = c("0" = "Novel", "1" = "Neutral", "2" = "Positive", "3" = "Negative")
  ) +
  scale_x_continuous(limits = c(0, 100)) +
  scale_y_continuous(limits = c(0, 100)) +
  theme_classic() +
  theme(
    legend.position = c(.8, .8),
    axis.title.x = element_text(size = 40, hjust = 0.5),
    axis.title.y = element_text(size = 40, hjust = 0.5),
    axis.text.x = element_text(size = 40),
    axis.text.y = element_text(size = 40),
    legend.text = element_text(size = 40),
    legend.title = element_text(size = 40)
  ) +
  labs(
    x = "Positivity Ratings",
    y = "Negativity Ratings",
    color = "Object Category:", 
  )+
  guides(color = guide_legend(override.aes = list(size = 4))
  )

ggsave(filename = "positivity_negativity_study3.jpg",
       width = 12,
       height = 10,
       dpi = 600)

# correlation between positivity and bipolar valence: r = 0.98
round(cor(objects3$m_positivity, objects3$m_valence,
          method = "pearson",
          use = "pairwise.complete.obs"),
      digits = 2)

# correlation between negativity and bipolar valence: r = -0.97
round(cor(objects3$m_negativity, objects3$m_valence,
          method = "pearson",
          use = "pairwise.complete.obs"),
      digits = 2)



#### Ambivalence analysis
# ambivalence score (Thompson, Zanna, Griffin; 1995)
# formula: (P + N)/2 - [P - N]
#  (P + N)/2: high when both components are high (intensity)
#  - [P - N]: unambiguousness
# penalizes cases in which positivity is high and negativity is low and vice versa

objects3 %>%
  ggplot(aes(x = fct_relevel(as.factor(cat), "2", "3", "1", "0"),
             y = ambivalence, fill = as.factor(cat))) +
  geom_boxplot() +
  geom_jitter(color = "black", size = 0.4, alpha = 0.9) +
  coord_cartesian(ylim = c(-50, 100)) +
  theme_classic() +
  theme(
    legend.position = "none",
    axis.title.x = element_text(size = 45, hjust = 0.5),
    axis.title.y = element_text(size = 45, hjust = 0.5),
    axis.text.x = element_text(size = 45),
    axis.text.y = element_text(size = 45)
  ) +
  labs(
    y = "Ambivalence Scores: Study 3",
    x = "Object Category"
  ) +
  scale_x_discrete(
    labels = c("2" = "Positive", "3" = "Negative", "1" = "Neutral", "0" = "Novel")
  ) +
  scale_fill_manual(
    values = c("0" = "blue", "1" = "orange", "2" = "green", "3" = "red")
  )

# interpretation:
# (p+n)/2: intensity: how strongly the object is evaluated overall
# |p-n|: conflict penalty: how one-sided is the rating?
# range: -50 (one-sided) to 100 (ambivalent)

# positive and negative objects are not ambivalent at all, they are very clearly evaluated one-sidedly
# (negative ambivalence scores)
# neutral and novel objects: small but positive scores
# these can also arise from weak but balanced ratings (expected for neutral objects)
# no category approached high ambivalence

# mean ambivalence per category

objects3%>%
  group_by(cat)%>%
  summarise(
    n = n(),
    mean = round(mean(ambivalence, na.rm = TRUE),2),
    sd = round(sd(ambivalence, na.rm = TRUE),2),
  )%>%
  as.data.frame()

# cat   n   mean    sd
# 1   0  16  24.25 10.74
# 2   1 136  21.21 11.53
# 3   2  40   5.07 11.72
# 4   3  39 -22.48 11.35

ggsave(filename = "boxplot_ambivalence_study3.jpg",
       width = 14,
       height = 12,
       dpi = 600)

############### Ambivalence score plot for all stimuli across studies
load("mastertable_V2.RData")

mastertable_V2 %>%
  ggplot(aes(x = fct_relevel(as.factor(cat), "2", "3", "1", "0"),
             y = ambivalence, fill = as.factor(cat))) +
  geom_boxplot() +
  geom_jitter(color = "black", size = 0.4, alpha = 0.9) +
  coord_cartesian(ylim = c(-50, 100)) +
  theme_classic() +
  theme(
    legend.position = "none",
    axis.title.x = element_text(size = 45, hjust = 0.5),
    axis.title.y = element_text(size = 45, hjust = 0.5),
    axis.text.x = element_text(size = 45),
    axis.text.y = element_text(size = 45)
  ) +
  labs(
    y = "Ambivalence Scores: All Studies",
    x = "Object Category"
  ) +
  scale_x_discrete(
    labels = c("2" = "Positive", "3" = "Negative", "1" = "Neutral", "0" = "Novel")
  ) +
  scale_fill_manual(
    values = c("0" = "blue", "1" = "orange", "2" = "green", "3" = "red")
  )


ggsave(filename = "boxplot_ambivalence_all_studies.jpg",
       width = 14,
       height = 12,
       dpi = 600)

mastertable_V2%>%
  group_by(cat)%>%
  summarise(
    n = n(),
    mean = round(mean(ambivalence, na.rm = TRUE),2),
    sd = round(sd(ambivalence, na.rm = TRUE),2),
  )%>%
  as.data.frame()

# cat   n   mean    sd
# 1   0 148  24.27  6.71
# 2   1 442  20.00 12.02
# 3   2 120  -8.76 16.56
# 4   3 118 -23.29 11.50
