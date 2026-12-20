# 8. Physical (Low-Level) Image Properties Analyses
setwd()

library(psych)
library(stringi)
library(readxl)
library(writexl)
library(dplyr)
library(lme4)
library(effects)
library(car)
library(dplyr)
library(MuMIn)
library(emmeans)

# preparation

# optimizer
ctrl <- lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5))

# define low-level property variables
low_level_var <- c("luminance", "contrast", "entropy", "CIELAB.a.", "CIELAB.b.")


# load physical properties file"image_properties.csv" and mastertable
load()
properties <- read.csv("image_properties.csv", header = T)
# 828 rows -> 828 images
mastertable <- read_excel("/FINAL_MASTERTABLES/INFO_picture_norms_V1.xlsx",
                          col_names = T)

# merge ratings with physical properties
mastertable_V2 <- left_join(
  mastertable, properties,
  by = c("filename_INFO" = "filename")
)


save(data = mastertable_V2, file = "mastertable_V2.RData")
write_xlsx(mastertable_V2, "/FINAL_MASTERTABLES/INFO_picture_norms_V2.xlsx")

# quick descriptive statistics of physical properties
describe(properties)

boxplot(properties$luminance)
boxplot(properties$contrast)
boxplot(properties$entropy)
boxplot(properties$CIELAB.L.)
boxplot(properties$CIELAB.a.)
boxplot(properties$CIELAB.b.)
hist(properties$height)


########## LMM Analysis: Basic Image Properties -> Affective Ratings #############
###  Do low level properties predict affective ratings?

# preparation
setwd()

library(lme4)
library(dplyr)
library(lme4)
library(effects)
library(car)
library(dplyr)
library(MuMIn)
library(emmeans)


# load data

load("~/study1.RData")
properties <- read.csv("image_properties.csv", header = T)

# create data frame that includes low-level visual properties

# merge by old filename
objects1_oldfilenames <- read_excel("/FINAL_MASTERTABLES/S1_objects_overview.xlsx",
                          col_names = T)


merged_s1 <- study1%>%
  left_join(
    objects1_oldfilenames%>% select(filename_S1, filename_INFO),
    by = c("filename" = "filename_S1"))

merged_s1 <- merged_s1 %>%
  left_join(properties, by = c("filename_INFO"= "filename"))

# save data frame
save(merged_s1, file = "merged_s1.RData")

## standardize predictors
items <- merged_s1 %>% distinct(filename, .keep_all = TRUE)
mu <- items %>% summarise(across(all_of(low_level_var), mean, na.rm = TRUE))
sdv <- items %>% summarise(across(all_of(low_level_var), sd, na.rm = TRUE))

for (v in low_level_var) {
  merged_s1[[paste0(v, "_z")]] <- (merged_s1[[v]]- mu[[v]]) / sdv[[v]]
}

# testing pre-fitting assumptions
#  normality of outcome (ratings)
# QQ-Plot
qqnorm(merged_s1$valence.response)
qqline(merged_s1$valence.response, col = "blue")
# outliers (typical for affective rating data)


# model equation (random intercepts for participants and items, by-participant random slopes, no interactions)


val1 <- lmer(valence.response ~
               luminance_z + contrast_z + entropy_z + CIELAB.a._z + CIELAB.b._z +
               (1 + luminance_z + contrast_z + entropy_z + CIELAB.a._z + CIELAB.b._z || participant) +
               (1 | filename),
             data = merged_s1, REML = TRUE, control= ctrl)

summary(val1)

isSingular(val1) # FALSE

# Linear mixed model fit by REML ['lmerMod']
# Formula: valence.response ~ luminance_z + contrast_z + entropy_z + CIELAB.a._z +  
#   CIELAB.b._z + ((1 | participant) + (0 + luminance_z | participant) +  
#                    (0 + contrast_z | participant) + (0 + entropy_z | participant) +  
#                    (0 + CIELAB.a._z | participant) + (0 + CIELAB.b._z | participant)) +  
#   (1 | filename)
# Data: merged_s1
# Control: ctrl
# 
# REML criterion at convergence: 258044
# 
# Scaled residuals: 
#   Min      1Q  Median      3Q     Max 
# -5.8923 -0.5787  0.0201  0.5410  5.4344 
# 
# Random effects:
#   Groups        Name        Variance Std.Dev.
# filename      (Intercept) 363.0789 19.0546 
# participant   CIELAB.b._z   0.8270  0.9094 
# participant.1 CIELAB.a._z   0.2965  0.5445 
# participant.2 entropy_z    26.4687  5.1448 
# participant.3 contrast_z    3.6093  1.8998 
# participant.4 luminance_z   4.6402  2.1541 
# participant.5 (Intercept)  27.9963  5.2912 
# Residual                  233.6841 15.2867 
# Number of obs: 30781, groups:  filename, 408; participant, 77
# 
# Fixed effects:
#   Estimate Std. Error t value
# (Intercept)  49.6948     1.1230  44.253
# luminance_z  -2.6620     2.4334  -1.094
# contrast_z   -3.8743     1.9991  -1.938
# entropy_z     5.3352     1.5599   3.420
# CIELAB.a._z  -0.1559     1.0318  -0.151
# CIELAB.b._z   0.7118     1.0440   0.682
# 
# Correlation of Fixed Effects:
#   (Intr) lmnnc_ cntrs_ entrp_ CIELAB.._z
# luminance_z  0.000                                
# contrast_z   0.000  0.802                         
# entropy_z    0.000  0.559  0.217                  
# CIELAB.a._z  0.000  0.081 -0.026  0.054           
# CIELAB.b._z  0.000 -0.015  0.119 -0.143 -0.353 

# test against null model

null_val1 <- update(val1, . ~ 1 + (1 + luminance_z + contrast_z + entropy_z + CIELAB.a._z + CIELAB.b._z || participant) +
                 (1 | filename), REML = FALSE)
full_val1 <- update(val1, REML = FALSE)
anova(null_val1, full_val1)

# Data: merged_s1
# Models:
#   null: valence.response ~ ((1 | participant) + (0 + luminance_z | participant) + (0 + contrast_z | participant) + (0 + entropy_z | participant) + (0 + CIELAB.a._z | participant) + (0 + CIELAB.b._z | participant)) + (1 | filename)
# full: valence.response ~ luminance_z + contrast_z + entropy_z + CIELAB.a._z + CIELAB.b._z + ((1 | participant) + (0 + luminance_z | participant) + (0 + contrast_z | participant) + (0 + entropy_z | participant) + (0 + CIELAB.a._z | participant) + (0 + CIELAB.b._z | participant)) + (1 | filename)
#       npar    AIC    BIC  logLik deviance  Chisq Df Pr(>Chisq)    
# null    9 258102 258177 -129042   258084                         
# full   14 258086 258202 -129029   258058 26.892  5  5.986e-05 ***
#   ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

# predictors signifcantly improve the model

# plot effects
plot(allEffects(val1))
fixef(val1)
# (Intercept) luminance_z  contrast_z   entropy_z CIELAB.a._z CIELAB.b._z 
# 49.6947852  -2.6619924  -3.8742983   5.3352210  -0.1559117   0.7117916 

# effect sizes
fixed_effects <- fixef(val1)
residual_sd <- sigma(val1)
cohens_d <- fixed_effects/residual_sd
print(cohens_d)
# (Intercept) luminance_z  contrast_z   entropy_z CIELAB.a._z CIELAB.b._z 
# 3.25084493 -0.17413748 -0.25344194  0.34900999 -0.01019915  0.04656272 

## model performance assessment
# R squared (marginal and conditional)
round(r.squaredGLMM(val1), digits = 2)
# R2m  R2c
# [1,] 0.05 0.66

# confidence intervals for estimates
round(confint(val1, method = "Wald"), digits =2)
#             2.5 % 97.5 %
# (Intercept) 47.49  51.90
# luminance_z -7.43   2.11
# contrast_z  -7.79   0.04
# entropy_z    2.28   8.39
# CIELAB.a._z -2.18   1.87
# CIELAB.b._z -1.33   2.76


est <- coef(summary(val1))                     
cbind(est, p = 2 * pnorm(-abs(est[, "t value"])))

#             Estimate Std. Error   t value            p
# (Intercept) 49.6947852   1.122982 44.252540 0.0000000000
# luminance_z -2.6619924   2.433449 -1.093917 0.2739912021
# contrast_z  -3.8742983   1.999144 -1.937978 0.0526258912
# entropy_z    5.3352210   1.559930  3.420166 0.0006258293
# CIELAB.a._z -0.1559117   1.031803 -0.151106 0.8798921236
# CIELAB.b._z  0.7117916   1.044038  0.681768 0.4953856306

### test post-fitting assumptions

## normality of random effects
# QQ-Plot
# random effects for participant -> intercept
ranef_participant <- ranef(val1)$participant
random_effects_values_int <- ranef_participant$`(Intercept)`
qqnorm(random_effects_values_int)
qqline(random_effects_values_int, col = "blue")
#  normally distributed

# random effects for participant -> slopes
# luminance
random_effects_values_slope_luminance_z <- ranef_participant$`luminance_z`
qqnorm(random_effects_values_slope_luminance_z)
qqline(random_effects_values_slope_luminance_z, col = "blue")
# normal,some outliers

# contrast
random_effects_values_slope_contrast_z <- ranef_participant$`contrast_z`
qqnorm(random_effects_values_slope_contrast_z)
qqline(random_effects_values_slope_contrast_z, col = "blue")
# some outliers

# entropy
random_effects_values_slope_entropy_z <- ranef_participant$`entropy_z`
qqnorm(random_effects_values_slope_entropy_z)
qqline(random_effects_values_slope_entropy_z, col = "blue")
# deviation from normality

# CIELAB a
random_effects_values_slope_CIELAB.a._z <- ranef_participant$`CIELAB.a._z`
qqnorm(random_effects_values_slope_CIELAB.a._z)
qqline(random_effects_values_slope_CIELAB.a._z, col = "blue")
# some outliers

# CIELAB b
random_effects_values_slope_CIELAB.b._z <- ranef_participant$`CIELAB.b._z`
qqnorm(random_effects_values_slope_CIELAB.b._z)
qqline(random_effects_values_slope_CIELAB.b._z, col = "blue")
# looks normal

# random effects for filenames (items) -> intercept
ranef_filename <- ranef(val1)$filename
random_effects_values_file_int<- ranef_filename$`(Intercept)`
qqnorm(random_effects_values_file_int)
qqline(random_effects_values_file_int, col = "blue")
# deviation from normal distribution



## normality of residuals
resid <- resid(val1)
qqnorm(resid)
qqline(resid, col = "blue")
# quite normally distributed, some outliers

## homoscedasticity (of residuals)
# scale location plot 
fitted <- fitted(val1)
plot(fitted, resid, main = "Residuals vs Fitted Values", 
     xlab = "Fitted Values", ylab = "Residuals")
abline(h = 0, col = "red")
# heteroscedasticity concerns
# tried log transformation, no improvement
# heteroscedasticity does not invalidate results, but could affect reliability of standard errors and p-values
# accept violations of assumptions, LMMs are robust (Schielzeth et al., 2020)



################# Study 1: Arousal ################# 

# testing pre-fitting assumptions
#  normality of outcome (ratings)
# QQ-Plot
qqnorm(merged_s1$arousal.response)
qqline(merged_s1$arousal.response, col = "blue")
# deviation from normality (typical for affective rating data)

# model equation (random intercepts for participants and items, by-participant random slopes, no interactions)


arousal1 <- lmer(arousal.response ~
               luminance_z + contrast_z + entropy_z + CIELAB.a._z + CIELAB.b._z +
               (1 + luminance_z + contrast_z + entropy_z + CIELAB.a._z + CIELAB.b._z || participant) +
               (1 | filename),
             data = merged_s1, REML = TRUE, control = ctrl)

summary(arousal1)

isSingular(arousal1) # FALSE

# Linear mixed model fit by REML ['lmerMod']
# Formula: arousal.response ~ luminance_z + contrast_z + entropy_z + CIELAB.a._z +  
#   CIELAB.b._z + ((1 | participant) + (0 + luminance_z | participant) +  
#                    (0 + contrast_z | participant) + (0 + entropy_z | participant) +  
#                    (0 + CIELAB.a._z | participant) + (0 + CIELAB.b._z | participant)) +  
#   (1 | filename)
# Data: merged_s1
# Control: ctrl
# 
# REML criterion at convergence: 255910.1
# 
# Scaled residuals: 
#   Min      1Q  Median      3Q     Max 
# -4.9405 -0.4691 -0.0104  0.5311  4.9848 
# 
# Random effects:
#   Groups        Name        Variance Std.Dev.
# filename      (Intercept) 110.1665 10.4960 
# participant   CIELAB.b._z   0.8070  0.8984 
# participant.1 CIELAB.a._z   0.1609  0.4012 
# participant.2 entropy_z     9.4460  3.0734 
# participant.3 contrast_z    1.2270  1.1077 
# participant.4 luminance_z   1.6963  1.3024 
# participant.5 (Intercept)  28.8034  5.3669 
# Residual                  241.0184 15.5248 
# Number of obs: 30491, groups:  filename, 408; participant, 77
# 
# Fixed effects:
#   Estimate Std. Error t value
# (Intercept)  50.9475     0.8075  63.095
# luminance_z   1.7349     1.3555   1.280
# contrast_z    1.6890     1.1132   1.517
# entropy_z    -0.7864     0.8774  -0.896
# CIELAB.a._z   0.3631     0.5750   0.632
# CIELAB.b._z  -0.7605     0.5871  -1.295
# 
# Correlation of Fixed Effects:
#   (Intr) lmnnc_ cntrs_ entrp_ CIELAB.._z
# luminance_z  0.000                                
# contrast_z   0.000  0.801                         
# entropy_z    0.000  0.553  0.215                  
# CIELAB.a._z  0.000  0.081 -0.026  0.054           
# CIELAB.b._z  0.000 -0.015  0.118 -0.140 -0.349 

# test against null model

null_arousal1 <- update(arousal1, . ~ 1 + (1 + luminance_z + contrast_z + entropy_z + CIELAB.a._z + CIELAB.b._z || participant) +
                 (1 | filename), REML = FALSE)
full_arousal1 <- update(arousal1, REML = FALSE)
anova(null_arousal1, full_arousal1)

# Data: merged_s1
# Models:
#   null_arousal1: arousal.response ~ ((1 | participant) + (0 + luminance_z | participant) + (0 + contrast_z | participant) + (0 + entropy_z | participant) + (0 + CIELAB.a._z | participant) + (0 + CIELAB.b._z | participant)) + (1 | filename)
# full_arousal1: arousal.response ~ luminance_z + contrast_z + entropy_z + CIELAB.a._z + CIELAB.b._z + ((1 | participant) + (0 + luminance_z | participant) + (0 + contrast_z | participant) + (0 + entropy_z | participant) + (0 + CIELAB.a._z | participant) + (0 + CIELAB.b._z | participant)) + (1 | filename)
#               npar    AIC    BIC  logLik deviance  Chisq Df Pr(>Chisq)
# null_arousal1    9 255943 256018 -127963   255925                     
# full_arousal1   14 255945 256062 -127959   255917 7.9744  5     0.1577

# no significant prediction


# plot effects
plot(allEffects(arousal1))
fixef(arousal1)
# (Intercept) luminance_z  contrast_z   entropy_z CIELAB.a._z CIELAB.b._z 
# 50.9474781   1.7348584   1.6890146  -0.7864341   0.3631341  -0.7604845 

# effect sizes
fixed_effects <- fixef(arousal1)
residual_sd <- sigma(arousal1)
cohens_d <- fixed_effects/residual_sd
print(cohens_d)
# (Intercept) luminance_z  contrast_z   entropy_z CIELAB.a._z CIELAB.b._z 
# 3.28169029  0.11174779  0.10879484 -0.05065674  0.02339063 -0.04898524  

## model performance assessment
# R squared (marginal and conditional)
round(r.squaredGLMM(arousal1), digits = 2)

# R2m  R2c
# [1,] 0.01 0.39

# confidence intervals for estimates
round(confint(arousal1, method = "Wald"), digits =2)
#             2.5 % 97.5 %
# (Intercept) 49.36  52.53
# luminance_z -0.92   4.39
# contrast_z  -0.49   3.87
# entropy_z   -2.51   0.93
# CIELAB.a._z -0.76   1.49
# CIELAB.b._z -1.91   0.39

est <- coef(summary(arousal1))                     
cbind(est, p = 2 * pnorm(-abs(est[, "t value"])))
#             Estimate Std. Error    t value         p
# (Intercept) 50.9474781  0.8074685 63.0953154 0.0000000
# luminance_z  1.7348584  1.3555120  1.2798547 0.2005962
# contrast_z   1.6890146  1.1131579  1.5173180 0.1291864
# entropy_z   -0.7864341  0.8773728 -0.8963511 0.3700653
# CIELAB.a._z  0.3631341  0.5749822  0.6315572 0.5276763
# CIELAB.b._z -0.7604845  0.5871173 -1.2952854 0.1952218


### test post-fitting assumptions

## normality of random effects
# QQ-Plot
# random effects for participant -> intercept
ranef_participant <- ranef(arousal1)$participant
random_effects_values_int <- ranef_participant$`(Intercept)`
qqnorm(random_effects_values_int)
qqline(random_effects_values_int, col = "blue")
#  normally distributed

# random effects for participant -> slopes
# luminance
random_effects_values_slope_luminance_z <- ranef_participant$`luminance_z`
qqnorm(random_effects_values_slope_luminance_z)
qqline(random_effects_values_slope_luminance_z, col = "blue")
# normal,some outliers

# contrast
random_effects_values_slope_contrast_z <- ranef_participant$`contrast_z`
qqnorm(random_effects_values_slope_contrast_z)
qqline(random_effects_values_slope_contrast_z, col = "blue")
# some outliers

# entropy
random_effects_values_slope_entropy_z <- ranef_participant$`entropy_z`
qqnorm(random_effects_values_slope_entropy_z)
qqline(random_effects_values_slope_entropy_z, col = "blue")
# deviation from normality

# CIELAB a
random_effects_values_slope_CIELAB.a._z <- ranef_participant$`CIELAB.a._z`
qqnorm(random_effects_values_slope_CIELAB.a._z)
qqline(random_effects_values_slope_CIELAB.a._z, col = "blue")
# some outliers

# CIELAB b
random_effects_values_slope_CIELAB.b._z <- ranef_participant$`CIELAB.b._z`
qqnorm(random_effects_values_slope_CIELAB.b._z)
qqline(random_effects_values_slope_CIELAB.b._z, col = "blue")
# looks normal

# random effects for filenames (items) -> intercept
ranef_filename <- ranef(arousal1)$filename
random_effects_values_file_int<- ranef_filename$`(Intercept)`
qqnorm(random_effects_values_file_int)
qqline(random_effects_values_file_int, col = "blue")
# deviation from normal distribution

## normality of residuals
resid <- resid(arousal1)
qqnorm(resid)
qqline(resid, col = "blue")
# quite normally distributed, some outliers

## homoscedasticity (of residuals)
# scale location plot 
fitted <- fitted(arousal1)
plot(fitted, resid, main = "Residuals vs Fitted Values", 
     xlab = "Fitted Values", ylab = "Residuals")
abline(h = 0, col = "red")
# heteroscedasticity concerns
# tried log transformation, no improvement
# heteroscedasticity does not invalidate results, but could affect reliability of standard errors and p-values
# accept violations of assumptions, LMMs are robust (Schielzeth et al., 2020)




################# Study 2: Valence ################# 

# load data

load("~/study2.RData")
properties <- read.csv("image_properties.csv", header = T)

# create data frame that includes low-level visual properties

# merge by old filename
objects2_oldfilenames <- read_excel("/FINAL_MASTERTABLES/S2_objects_overview.xlsx",
                                    col_names = T)


merged_s2 <- study2%>%
  left_join(
    objects2_oldfilenames%>% select(filename_S2, filename_INFO),
    by = c("filename" = "filename_S2"))

merged_s2 <- merged_s2 %>%
  left_join(properties, by = c("filename_INFO"= "filename"))

# save data frame
save(merged_s2, file = "merged_s2.RData")

## standardize predictors
items <- merged_s2 %>% distinct(filename, .keep_all = TRUE)
mu <- items %>% summarise(across(all_of(low_level_var), mean, na.rm = TRUE))
sdv <- items %>% summarise(across(all_of(low_level_var), sd, na.rm = TRUE))

for (v in low_level_var) {
  merged_s2[[paste0(v, "_z")]] <- (merged_s2[[v]]- mu[[v]]) / sdv[[v]]
}

# testing pre-fitting assumptions
#  normality of outcome (ratings)
# QQ-Plot
qqnorm(merged_s2$valence.response)
qqline(merged_s2$valence.response, col = "blue")
# outliers (typical for affective rating data)


# model equation (random intercepts for participants and items, by-participant random slopes, no interactions)
val2_a <- lmer(valence.response ~
                luminance_z + contrast_z + entropy_z + CIELAB.a._z + CIELAB.b._z +
                (1 + luminance_z + contrast_z + entropy_z + CIELAB.a._z + CIELAB.b._z || participant) +
                (1 | filename),
              data = merged_s2, REML = TRUE)

summary(val2_a)

isSingular(val2_a) # TRUE

# by participant slope for CIELAB.b._z is exactly 0, so leave it out as random effect

val2 <- lmer(valence.response ~
                luminance_z + contrast_z + entropy_z + CIELAB.a._z + CIELAB.b._z +
                (1 + luminance_z + contrast_z + entropy_z + CIELAB.a._z || participant) +
                (1 | filename),
              data = merged_s2, REML = TRUE, control = ctrl)

summary(val2)

isSingular(val2) # FALSE

# Linear mixed model fit by REML ['lmerMod']
# Formula: valence.response ~ luminance_z + contrast_z + entropy_z + CIELAB.a._z +  
#   CIELAB.b._z + ((1 | participant) + (0 + luminance_z | participant) +  
#                    (0 + contrast_z | participant) + (0 + entropy_z | participant) +  
#                    (0 + CIELAB.a._z | participant)) + (1 | filename)
# Data: merged_s2
# Control: ctrl
# 
# REML criterion at convergence: 98223.9
# 
# Scaled residuals: 
#   Min      1Q  Median      3Q     Max 
# -5.0820 -0.5633 -0.0126  0.5711  5.2621 
# 
# Random effects:
#   Groups        Name        Variance Std.Dev.
# filename      (Intercept) 419.4655 20.4809 
# participant   CIELAB.a._z   0.8936  0.9453 
# participant.1 entropy_z     4.6491  2.1562 
# participant.2 contrast_z    1.3147  1.1466 
# participant.3 luminance_z   1.5094  1.2286 
# participant.4 (Intercept)  22.8864  4.7840 
# Residual                  236.4856 15.3781 
# Number of obs: 11666, groups:  filename, 234; participant, 51
# 
# Fixed effects:
#   Estimate Std. Error t value
# (Intercept)  50.2871     1.5039  33.438
# luminance_z  -3.2570     4.2660  -0.763
# contrast_z   -2.4438     2.9301  -0.834
# entropy_z    -1.3209     2.7316  -0.484
# CIELAB.a._z   2.4721     1.4716   1.680
# CIELAB.b._z   0.5393     1.4878   0.362
# 
# Correlation of Fixed Effects:
#   (Intr) lmnnc_ cntrs_ entrp_ CIELAB.._z
# luminance_z  0.000                                
# contrast_z   0.000  0.828                         
# entropy_z    0.000  0.790  0.473                  
# CIELAB.a._z  0.000  0.086  0.003  0.051           
# CIELAB.b._z  0.000 -0.175 -0.067 -0.243 -0.349 

# test against null model

null_val2 <- update(val2, . ~ 1 + (1 + luminance_z + contrast_z + entropy_z + CIELAB.a._z || participant) +
                          (1 | filename), REML = FALSE)
full_val2 <- update(val2, REML = FALSE)
anova(null_val2, full_val2)

# Data: merged_s2
# Models:
#   null_val2: valence.response ~ ((1 | participant) + (0 + luminance_z | participant) + (0 + contrast_z | participant) + (0 + entropy_z | participant) + (0 + CIELAB.a._z | participant)) + (1 | filename)
# full_val2: valence.response ~ luminance_z + contrast_z + entropy_z + CIELAB.a._z + CIELAB.b._z + ((1 | participant) + (0 + luminance_z | participant) + (0 + contrast_z | participant) + (0 + entropy_z | participant) + (0 + CIELAB.a._z | participant)) + (1 | filename)
#           npar   AIC   BIC logLik deviance Chisq Df Pr(>Chisq)
# null_val2    8 98262 98321 -49123    98246                    
# full_val2   13 98268 98363 -49121    98242 4.677  5     0.4566

# no significant prediction



# Wald chisquare test
Anova(val2)

# Analysis of Deviance Table (Type II Wald chisquare tests)
# 
# Response: valence.response
# Chisq Df Pr(>Chisq)  
# luminance_z 0.5829  1     0.4452  
# contrast_z  0.6956  1     0.4043  
# entropy_z   0.2338  1     0.6287  
# CIELAB.a._z 2.8217  1     0.0930 .
# CIELAB.b._z 0.1314  1     0.7170  
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

# plot effects
plot(allEffects(val2))
fixef(val2)
# (Intercept) luminance_z  contrast_z   entropy_z CIELAB.a._z CIELAB.b._z 
# 50.2870855  -3.2569993  -2.4438368  -1.3209266   2.4720529   0.5393359 

# effect sizes
fixed_effects <- fixef(val2)
residual_sd <- sigma(val2)
cohens_d <- fixed_effects/residual_sd
print(cohens_d)
# (Intercept) luminance_z  contrast_z   entropy_z CIELAB.a._z CIELAB.b._z 
# 3.27004759 -0.21179479 -0.15891680 -0.08589666  0.16075162  0.03507171 

## model performance assessment
# R squared (marginal and conditional)
round(r.squaredGLMM(val2), digits = 2)
# R2m  R2c
# [1,] 0.01 0.66

# confidence intervals for estimates
round(confint(val2, method = "Wald"), digits =2)
#             2.5 % 97.5 %
# (Intercept)  47.34  53.23
# luminance_z -11.62   5.10
# contrast_z   -8.19   3.30
# entropy_z    -6.67   4.03
# CIELAB.a._z  -0.41   5.36
# CIELAB.b._z  -2.38   3.46


est <- coef(summary(val2))                     
cbind(est, p = 2 * pnorm(-abs(est[, "t value"])))

#           Estimate Std. Error    t value             p
# (Intercept) 50.2870855   1.503874 33.4383542 3.800734e-245
# luminance_z -3.2569993   4.266037 -0.7634719  4.451820e-01
# contrast_z  -2.4438368   2.930072 -0.8340535  4.042508e-01
# entropy_z   -1.3209266   2.731598 -0.4835728  6.286891e-01
# CIELAB.a._z  2.4720529   1.471634  1.6798016  9.299592e-02
# CIELAB.b._z  0.5393359   1.487825  0.3624995  7.169788e-01

### test post-fitting assumptions

## normality of random effects
# QQ-Plot
# random effects for participant -> intercept
ranef_participant <- ranef(val2)$participant
random_effects_values_int <- ranef_participant$`(Intercept)`
qqnorm(random_effects_values_int)
qqline(random_effects_values_int, col = "blue")
#  normally distributed

# random effects for participant -> slopes
# luminance
random_effects_values_slope_luminance_z <- ranef_participant$`luminance_z`
qqnorm(random_effects_values_slope_luminance_z)
qqline(random_effects_values_slope_luminance_z, col = "blue")
# normal,some outliers

# contrast
random_effects_values_slope_contrast_z <- ranef_participant$`contrast_z`
qqnorm(random_effects_values_slope_contrast_z)
qqline(random_effects_values_slope_contrast_z, col = "blue")
# quite normal

# entropy
random_effects_values_slope_entropy_z <- ranef_participant$`entropy_z`
qqnorm(random_effects_values_slope_entropy_z)
qqline(random_effects_values_slope_entropy_z, col = "blue")
# looks normal

# CIELAB a
random_effects_values_slope_CIELAB.a._z <- ranef_participant$`CIELAB.a._z`
qqnorm(random_effects_values_slope_CIELAB.a._z)
qqline(random_effects_values_slope_CIELAB.a._z, col = "blue")
# quite normal


# random effects for filenames (items) -> intercept
ranef_filename <- ranef(val2)$filename
random_effects_values_file_int<- ranef_filename$`(Intercept)`
qqnorm(random_effects_values_file_int)
qqline(random_effects_values_file_int, col = "blue")
# deviation from normal distribution

## normality of residuals
resid <- resid(val2)
qqnorm(resid)
qqline(resid, col = "blue")
# quite normally distributed, some outliers

## homoscedasticity (of residuals)
# scale location plot 
fitted <- fitted(val2)
plot(fitted, resid, main = "Residuals vs Fitted Values", 
     xlab = "Fitted Values", ylab = "Residuals")
abline(h = 0, col = "red")
# heteroscedasticity concerns
# tried log transformation, no improvement
# heteroscedasticity does not invalidate results, but could affect reliability of standard errors and p-values
# accept violations of assumptions, LMMs are robust (Schielzeth et al., 2020)



################# Study 2: Arousal ################# 

# testing pre-fitting assumptions
#  normality of outcome (ratings)
# QQ-Plot
qqnorm(merged_s2$arousal.response)
qqline(merged_s2$arousal.response, col = "blue")
# outliers (typical for affective rating data)


# model equation (random intercepts for participants and items, by-participant random slopes, no interactions)

arousal2 <- lmer(arousal.response ~
                luminance_z + contrast_z + entropy_z + CIELAB.a._z + CIELAB.b._z +
                (1 + luminance_z + contrast_z + entropy_z + CIELAB.a._z + CIELAB.b._z || participant) +
                (1 | filename),
              data = merged_s2, REML = TRUE, control = ctrl)

summary(arousal2)

isSingular(arousal2) #FALSE

# Linear mixed model fit by REML ['lmerMod']
# Formula: arousal.response ~ luminance_z + contrast_z + entropy_z + CIELAB.a._z +  
#   CIELAB.b._z + ((1 | participant) + (0 + luminance_z | participant) +  
#                    (0 + contrast_z | participant) + (0 + entropy_z | participant) +  
#                    (0 + CIELAB.a._z | participant) + (0 + CIELAB.b._z | participant)) +  
#   (1 | filename)
# Data: merged_s2
# Control: ctrl
# 
# REML criterion at convergence: 97143.1
# 
# Scaled residuals: 
#   Min      1Q  Median      3Q     Max 
# -4.5636 -0.5655  0.0279  0.5429  4.5626 
# 
# Random effects:
#   Groups        Name        Variance Std.Dev.
# filename      (Intercept) 160.323  12.662  
# participant   CIELAB.b._z   1.092   1.045  
# participant.1 CIELAB.a._z   1.526   1.235  
# participant.2 entropy_z    10.991   3.315  
# participant.3 contrast_z    1.019   1.009  
# participant.4 luminance_z   8.140   2.853  
# participant.5 (Intercept)  83.989   9.165  
# Residual                  232.534  15.249  
# Number of obs: 11563, groups:  filename, 234; participant, 51
# 
# Fixed effects:
#   Estimate Std. Error t value
# (Intercept) 50.80978    1.53367  33.130
# luminance_z  2.52293    2.68860   0.938
# contrast_z   0.04146    1.83035   0.023
# entropy_z    2.99900    1.75584   1.708
# CIELAB.a._z -0.08092    0.93047  -0.087
# CIELAB.b._z -1.07895    0.93939  -1.149
# 
# Correlation of Fixed Effects:
#   (Intr) lmnnc_ cntrs_ entrp_ CIELAB.._z
# luminance_z  0.000                                
# contrast_z   0.000  0.818                         
# entropy_z    0.000  0.759  0.458                  
# CIELAB.a._z  0.000  0.084  0.003  0.049           
# CIELAB.b._z  0.000 -0.171 -0.066 -0.233 -0.340   


# test against null model

null_arousal2 <- update(arousal2, . ~ 1 + (1 + luminance_z + contrast_z + entropy_z + CIELAB.a._z + CIELAB.b._z || participant) +
                      (1 | filename), REML = FALSE)
full_arousal2 <- update(arousal2, REML = FALSE)
anova(null_arousal2, full_arousal2)

# Data: merged_s2
# Models:
#   null_arousal2: arousal.response ~ ((1 | participant) + (0 + luminance_z | participant) + (0 + contrast_z | participant) + (0 + entropy_z | participant) + (0 + CIELAB.a._z | participant) + (0 + CIELAB.b._z | participant)) + (1 | filename)
# full_arousal2: arousal.response ~ luminance_z + contrast_z + entropy_z + CIELAB.a._z + CIELAB.b._z + ((1 | participant) + (0 + luminance_z | participant) + (0 + contrast_z | participant) + (0 + entropy_z | participant) + (0 + CIELAB.a._z | participant) + (0 + CIELAB.b._z | participant)) + (1 | filename)
#              npar   AIC   BIC logLik deviance Chisq Df Pr(>Chisq)
# null_arousal2    9 97179 97245 -48581    97161                    
# full_arousal2   14 97185 97288 -48578    97157 4.532  5     0.4756

# no significant prediction

# Wald chisquare test
Anova(arousal2)



# Analysis of Deviance Table (Type II Wald chisquare tests)
# 
# Response: arousal.response
# Chisq Df Pr(>Chisq)  
# luminance_z 0.8806  1    0.34805  
# contrast_z  0.0005  1    0.98193  
# entropy_z   2.9173  1    0.08763 .
# CIELAB.a._z 0.0076  1    0.93070  
# CIELAB.b._z 1.3192  1    0.25073  
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1



# plot effects
plot(allEffects(arousal2))
fixef(arousal2)
# (Intercept) luminance_z  contrast_z   entropy_z CIELAB.a._z CIELAB.b._z 
# 50.80978259  2.52292757  0.04146373  2.99899835 -0.08092002 -1.07894659 

# effect sizes
fixed_effects <- fixef(arousal2)
residual_sd <- sigma(arousal2)
cohens_d <- fixed_effects/residual_sd
print(cohens_d)
# (Intercept)  luminance_z   contrast_z    entropy_z  CIELAB.a._z  CIELAB.b._z 
# 3.331990981  0.165447902  0.002719098  0.196667550 -0.005306552 -0.070754885 

## model performance assessment
# R squared (marginal and conditional)
round(r.squaredGLMM(arousal2), digits = 2)
# R2m  R2c
# [1,] 0.01 0.54

# confidence intervals for estimates
round(confint(arousal2, method = "Wald"), digits =2)
#             2.5 % 97.5 %
# (Intercept) 47.80  53.82
# luminance_z -2.75   7.79
# contrast_z  -3.55   3.63
# entropy_z   -0.44   6.44
# CIELAB.a._z -1.90   1.74
# CIELAB.b._z -2.92   0.76


est <- coef(summary(arousal2))                     
cbind(est, p = 2 * pnorm(-abs(est[, "t value"])))

# Estimate Std. Error     t value             p
# (Intercept) 50.80978259  1.5336693 33.12955480 1.115826e-240
# luminance_z  2.52292757  2.6886002  0.93837960  3.480494e-01
# contrast_z   0.04146373  1.8303472  0.02265348  9.819267e-01
# entropy_z    2.99899835  1.7558369  1.70801644  8.763329e-02
# CIELAB.a._z -0.08092002  0.9304747 -0.08696639  9.306982e-01
# CIELAB.b._z -1.07894659  0.9393854 -1.14856654  2.507348e-01

### test post-fitting assumptions

## normality of random effects
# QQ-Plot
# random effects for participant -> intercept
ranef_participant <- ranef(arousal2)$participant
random_effects_values_int <- ranef_participant$`(Intercept)`
qqnorm(random_effects_values_int)
qqline(random_effects_values_int, col = "blue")
#  some outliers

# random effects for participant -> slopes
# luminance
random_effects_values_slope_luminance_z <- ranef_participant$`luminance_z`
qqnorm(random_effects_values_slope_luminance_z)
qqline(random_effects_values_slope_luminance_z, col = "blue")
# normal,some outliers

# contrast
random_effects_values_slope_contrast_z <- ranef_participant$`contrast_z`
qqnorm(random_effects_values_slope_contrast_z)
qqline(random_effects_values_slope_contrast_z, col = "blue")
# some outliers

# entropy
random_effects_values_slope_entropy_z <- ranef_participant$`entropy_z`
qqnorm(random_effects_values_slope_entropy_z)
qqline(random_effects_values_slope_entropy_z, col = "blue")
# deviation from normality

# CIELAB a
random_effects_values_slope_CIELAB.a._z <- ranef_participant$`CIELAB.a._z`
qqnorm(random_effects_values_slope_CIELAB.a._z)
qqline(random_effects_values_slope_CIELAB.a._z, col = "blue")
# some outliers

# CIELAB b
random_effects_values_slope_CIELAB.b._z <- ranef_participant$`CIELAB.b._z`
qqnorm(random_effects_values_slope_CIELAB.b._z)
qqline(random_effects_values_slope_CIELAB.b._z, col = "blue")
# quite normal

# random effects for filenames (items) -> intercept
ranef_filename <- ranef(arousal2)$filename
random_effects_values_file_int<- ranef_filename$`(Intercept)`
qqnorm(random_effects_values_file_int)
qqline(random_effects_values_file_int, col = "blue")
# deviation from normal distribution



## normality of residuals
resid <- resid(arousal2)
qqnorm(resid)
qqline(resid, col = "blue")
# quite normally distributed, some outliers

## homoscedasticity (of residuals)
# scale location plot 
fitted <- fitted(arousal2)
plot(fitted, resid, main = "Residuals vs Fitted Values", 
     xlab = "Fitted Values", ylab = "Residuals")
abline(h = 0, col = "red")
# heteroscedasticity concerns
# tried log transformation, no improvement
# heteroscedasticity does not invalidate results, but could affect reliability of standard errors and p-values
# accept violations of assumptions, LMMs are robust (Schielzeth et al., 2020)




