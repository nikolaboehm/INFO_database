# 6. Valence and Arousal
setwd()

library(ggplot2)
library(forcats)
library(dplyr)
library(psych)
library(effectsize)

################ Study 1 ##################################################
# load data frame "study.RData" and "objects1.RData"
load()

# correlation between valence and arousal: r = -0.76
round(cor(objects1$m_valence, objects1$m_arousal,
          method = "pearson",
          use = "pairwise.complete.obs"),
      digits = 2)

# plot relationship between valence and arousal
ggplot(objects1, aes(x = m_valence, 
                         y = m_arousal, 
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
    legend.position = c(.22, .2),
    axis.title.x = element_text(size = 40, hjust = 0.5),
    axis.title.y = element_text(size = 40, hjust = 0.5),
    axis.text.x = element_text(size = 40),
    axis.text.y = element_text(size = 40),
    legend.text = element_text(size = 40),
    legend.title = element_text(size = 40)
  ) +
  labs(
    x = "Bipolar Valence Ratings",
    y = "Arousal Ratings",
    color = "Object Category:", 
  ) +
  guides(color = guide_legend(override.aes = list(size = 4))
  )


ggsave(filename = "valence_arousal_study1.jpg",
       width = 12,
       height = 10,
       dpi = 600)

# relationship between valence and arousal: comparison linear and quadratic model

# linear model
m_lin <- lm(m_arousal ~ m_valence, data = objects1)
summary(m_lin)

# quadratic model
m_quad <- lm(m_arousal ~ m_valence + I(m_valence^2), data = objects1)
summary(m_quad)

# model comparison with F-test
anova(m_lin, m_quad)

# F = 60.85 (p = 5.278e-14 ***)
# quadratic model: significantly better fit
#  linear coefficient b = -0.8915877
#  quadratic coefficient b = 0.0049861



################ Study 2 ##################################################
# load data frame "study2.RData"and "objects2.RData"
load()

# correlation between valence and arousal: r = -0.88
round(cor(objects2$m_valence, objects2$m_arousal,
          method = "pearson",
          use = "pairwise.complete.obs"),
      digits = 2)

# plot relationship between valence and arousal
ggplot(objects2, aes(x = m_valence, 
                     y = m_arousal, 
                     color = fct_relevel(as.factor(cat), "2", "3", "1"))) + 
  geom_point(size = 1) +
  scale_color_manual(
    values = c("1" = "orange", "2" = "green", "3" = "red"),
    labels = c( "1" = "Neutral", "2" = "Positive", "3" = "Negative")
  ) +
  scale_x_continuous(limits = c(0, 100)) +
  scale_y_continuous(limits = c(0, 100)) + 
  theme_classic() +
  theme(
    legend.position = c(.22, .2),
    axis.title.x = element_text(size = 40, hjust = 0.5),
    axis.title.y = element_text(size = 40, hjust = 0.5),
    axis.text.x = element_text(size = 40),
    axis.text.y = element_text(size = 40),
    legend.text = element_text(size = 40),
    legend.title = element_text(size = 40)
  ) +
  labs(
    x = "Bipolar Valence Ratings",
    y = "Arousal Ratings",
    color = "Object Category", 
  ) +
  guides(color = guide_legend(override.aes = list(size = 4))
  )

ggsave(filename = "valence_arousal_study2.jpg",
       width = 12,
       height = 10,
       dpi = 600)

# relationship between valence and arousal: comparison linear and quadratic model

# linear model
m_lin <- lm(m_arousal ~ m_valence, data = objects2)
summary(m_lin)

# quadratic model
m_quad <- lm(m_arousal ~ m_valence + I(m_valence^2), data = objects2)
summary(m_quad)

# model comparison with F-test
anova(m_lin, m_quad)

# F = 38.06 (p = 3.047e-09 ***)
# quadratic model: significantly better fit
# however: estimate for quadratic coefficient (b = 0.004)
# very small compared to linear coefficient (b = -0.97)



##################### Study 3 ###############################################

# load data frame "study3.RData" and "objects3.RData"
load()

# correlation between valence and arousal: r = -0.84
round(cor(objects3$m_valence, objects3$m_arousal,
          method = "pearson",
          use = "pairwise.complete.obs"),
      digits = 2)

# plot relationship between valence and arousal
ggplot(objects3, aes(x = m_valence, 
                     y = m_arousal, 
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
    legend.position = c(.22, .2),
    axis.title.x = element_text(size = 40, hjust = 0.5),
    axis.title.y = element_text(size = 40, hjust = 0.5),
    axis.text.x = element_text(size = 40),
    axis.text.y = element_text(size = 40),
    legend.text = element_text(size = 40),
    legend.title = element_text(size = 40)
  ) +
  labs(
    x = "Bipolar Valence Ratings",
    y = "Arousal Ratings",
    color = "Object Category:", 
  ) +
  guides(color = guide_legend(override.aes = list(size = 4))
  )


ggsave(filename = "valence_arousal_study3.jpg",
       width = 12,
       height = 10,
       dpi = 600)

# relationship between valence and arousal: comparison linear and quadratic model

# linear model
m_lin <- lm(m_arousal ~ m_valence, data = objects3)
summary(m_lin)

# quadratic model
m_quad <- lm(m_arousal ~ m_valence + I(m_valence^2), data = objects3)
summary(m_quad)

# model comparison with F-test
anova(m_lin, m_quad)



