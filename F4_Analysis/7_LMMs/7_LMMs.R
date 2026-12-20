# 7. Linear Mixed Model (LMM) Analyses
setwd()

library(lme4)
library(effects)
library(car)
library(dplyr)
library(MuMIn)
library(emmeans)

ctrl <- lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5))

################ Study 1 ##################################################
# load data frame 
load("~/study1.RData")

##### Study 1 - 1. model: for colored pictures ############################
# predictor: object category
# outcome: valence ratings 


### preparation
# create subset with only colored pictures
study1_col <- study1%>%
  subset(col == 1)

# turn variables for random effects into factors
study1_col$participant <- as.factor(study1_col$participant)
study1_col$filename <- as.factor(study1_col$filename)

## effect coding of predictor variables -> valence category
contrasts(study1_col$cat)=contr.sum(4)
contrasts(study1_col$cat)
# [,1] [,2] [,3]
# 1    1    0    0
# 0    0    1    0
# 2    0    0    1
# 3   -1   -1   -1

# cat1: neutral vs. grand mean
# cat 2: novel vs. grand mean
# cat 3: positive vs. grand mean
# negative as reference

## testing pre-fitting assumption
#  normality of outcome (ratings)
# QQ-Plot
qqnorm(study1_col$valence.response)
qqline(study1_col$valence.response, col = "blue")
# outliers (typical for affective rating data)

#### Model 1
mod1 <- lmer(valence.response
                  ~ cat + 
               (1 + cat | participant) + (1| filename), 
             data = study1_col, REML = TRUE, control = ctrl)

summary(mod1)

# Formula: valence.response ~ cat + (1 + cat | participant) + (1 | filename)
# Data: study1_col
# Control: ctrl
# 
# REML criterion at convergence: 200162.4
# 
# Scaled residuals: 
#   Min      1Q  Median      3Q     Max 
# -6.3203 -0.4937  0.0096  0.5041  6.9948 
# 
# Random effects:
#   Groups      Name        Variance Std.Dev. Corr             
# filename    (Intercept)  38.83    6.232                    
# participant (Intercept)  18.59    4.312                    
# cat1         50.64    7.116    0.03            
# cat2         78.41    8.855    0.48 -0.58      
# cat3         92.34    9.609   -0.17  0.34 -0.57
# Residual                195.81   13.993                    
# Number of obs: 24429, groups:  filename, 324; participant, 77
# 
# Fixed effects:
#   Estimate Std. Error t value
# (Intercept)  48.9555     0.6219  78.722
# cat1          9.8780     0.9763  10.118
# cat2         -7.2760     1.2064  -6.031
# cat3         31.1665     1.3044  23.893
# 
# Correlation of Fixed Effects:
#   (Intr) cat1   cat2  
# cat1 -0.099              
# cat2  0.315 -0.464       
# cat3 -0.070  0.153 -0.511

## Model without fixed effects 
mod1_null <- update(mod1, . ~ . - cat)

anova(mod1_null, mod1)

# Models:
#   mod1_null: valence.response ~ (1 + cat | participant) + (1 | filename)
# mod1: valence.response ~ cat + (1 + cat | participant) + (1 | filename)
# npar    AIC    BIC  logLik deviance  Chisq Df Pr(>Chisq)    
# mod1_null   13 200396 200501 -100185   200370                         
# mod1        16 200201 200331 -100085   200169 201.01  3  < 2.2e-16 ***
#   ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

emmeans_result <- emmeans(mod1, "cat")
contrast_result <- contrast(emmeans_result, "eff", adjust = "none")
summary(contrast_result)
# contrast    estimate    SE  df z.ratio p.value
# cat1 effect     9.88 0.976 Inf  10.118  <.0001
# cat0 effect    -7.28 1.210 Inf  -6.031  <.0001
# cat2 effect    31.17 1.300 Inf  23.893  <.0001
# cat3 effect   -33.77 1.340 Inf -25.180  <.0001

# obtain confidence interval
confint(contrast_result)
# contrast    estimate    SE  df asymp.LCL asymp.UCL
# cat1 effect     9.88 0.976 Inf      7.96     11.79
# cat0 effect    -7.28 1.210 Inf     -9.64     -4.91
# cat2 effect    31.17 1.300 Inf     28.61     33.72
# cat3 effect   -33.77 1.340 Inf    -36.40    -31.14
# 
# Degrees-of-freedom method: asymptotic 
# Confidence level used: 0.95 


# Wald chisquare test
Anova(mod1)
# Response: valence.response
# Chisq Df Pr(>Chisq)    
# cat 743.65  3  < 2.2e-16 ***
#   ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

# plot effects
plot(allEffects(mod1))
fixef(mod1)
# (Intercept)        cat1        cat2        cat3 
# 48.955478    9.877955   -7.275960   31.166486 

# effect sizes
fixed_effects <- fixef(mod1)
residual_sd <- sigma(mod1)
cohens_d <- fixed_effects/residual_sd
print(cohens_d)
# (Intercept)        cat1        cat2        cat3 
# 3.4985531   0.7059179  -0.5199691   2.2272810 

## model performance assessment
# R squared (marginal and conditional)
round(r.squaredGLMM(mod1), digits = 2)
# R2m  R2c
# [1,] 0.56 0.74

## confidence intervals for estimates
round(confint(mod1, method = "Wald"), digits =2)
# (Intercept) 47.74  50.17
# cat1         7.96  11.79
# cat2        -9.64  -4.91
# cat3        28.61  33.72

est <- coef(summary(mod1))                     
cbind(est, p = 2 * pnorm(-abs(est[, "t value"])))

### testing post-fitting assumptions

## normality of random effects
# QQ-Plot
# random effects for participant -> intercept
ranef_participant <- ranef(mod1)$participant
random_effects_values_int <- ranef_participant$`(Intercept)`
qqnorm(random_effects_values_int)
qqline(random_effects_values_int, col = "blue")
#  normally distributed

# random effects for participant -> slope
ranef_participant <- ranef(mod1)$participant
random_effects_values_slope_cat1 <- ranef_participant$`cat1`
qqnorm(random_effects_values_slope_cat1)
qqline(random_effects_values_slope_cat1, col = "blue")
# quite normally distributed

random_effects_values_slope_cat2 <- ranef_participant$`cat2`
qqnorm(random_effects_values_slope_cat2)
qqline(random_effects_values_slope_cat2, col = "blue")
# deviation from normal distribution

random_effects_values_slope_cat3 <- ranef_participant$`cat3`
qqnorm(random_effects_values_slope_cat3)
qqline(random_effects_values_slope_cat3, col = "blue")
# quite normally distributed

# random effects for filenames (items)
ranef_filename <- ranef(mod1)$filename
random_effects_values_file_int<- ranef_filename$`(Intercept)`

qqnorm(random_effects_values_file_int)
qqline(random_effects_values_file_int, col = "blue")
# normally distributed

## normality of residuals
resid <- resid(mod1)
qqnorm(resid)
qqline(resid, col = "blue")
# deviation from normal distribution

## homoscedasticity (of residuals)
# scale location plot 
fitted <- fitted(mod1)
plot(fitted, resid, main = "Residuals vs Fitted Values", 
     xlab = "Fitted Values", ylab = "Residuals")
abline(h = 0, col = "red")
# heteroscedasticity concerns
# tried log transformation, no improvement
# heteroscedasticity does not invalidate results, but could affect reliability of standard errors and p-values
# accept violations of assumptions, LMMs are robust (Schielzeth et al., 2020)




##### Study 1 - 2. model: for colored pictures ############################
# predictor: object category
# outcome: arousal ratings 

#### Model 2
mod2 <- lmer(arousal.response
             ~ cat + 
               (1 + cat | participant) + (1| filename), 
             data = study1_col, REML = TRUE, control = ctrl)

summary(mod2)
# Formula: arousal.response ~ cat + (1 + cat | participant) + (1 | filename)
# Data: study1_col
# Control: ctrl
# 
# REML criterion at convergence: 199542.8
# 
# Scaled residuals: 
#   Min      1Q  Median      3Q     Max 
# -5.2269 -0.4979 -0.0041  0.5169  6.0618 
# 
# Random effects:
#   Groups      Name        Variance Std.Dev. Corr             
# filename    (Intercept)  53.76    7.332                    
# participant (Intercept)  34.64    5.886                    
# cat1         27.81    5.274   -0.16            
# cat2         34.36    5.862   -0.40 -0.20      
# cat3        152.19   12.337    0.47  0.32 -0.75
# Residual                206.72   14.378                    
# Number of obs: 24187, groups:  filename, 324; participant, 77
# 
# Fixed effects:
#   Estimate Std. Error t value
# (Intercept)  53.2349     0.8051  66.124
# cat1         -8.0405     0.8743  -9.197
# cat2         -0.9980     1.0211  -0.977
# cat3         -7.5375     1.6315  -4.620
# 
# Correlation of Fixed Effects:
#   (Intr) cat1   cat2  
# cat1 -0.228              
# cat2 -0.219 -0.207       
# cat3  0.368  0.087 -0.572


## Model without fixed effects 
mod2_null <- update(mod2, . ~ . - cat)

anova(mod2_null, mod2)

# Models:
#   mod2_null: arousal.response ~ (1 + cat | participant) + (1 | filename)
# mod2: arousal.response ~ cat + (1 + cat | participant) + (1 | filename)
# npar    AIC    BIC logLik deviance Chisq Df Pr(>Chisq)    
# mod2_null   13 199671 199776 -99822   199645                        
# mod2        16 199582 199711 -99775   199550 94.96  3  < 2.2e-16 ***
#   ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

emmeans_result <- emmeans(mod2, "cat")
contrast_result <- contrast(emmeans_result, "eff", adjust = "none")
summary(contrast_result)
# contrast    estimate    SE  df z.ratio p.value
# cat1 effect   -8.041 0.874 Inf  -9.197  <.0001
# cat0 effect   -0.998 1.020 Inf  -0.977  0.3283
# cat2 effect   -7.537 1.630 Inf  -4.620  <.0001
# cat3 effect   16.576 1.560 Inf  10.604  <.0001

# obtain confidence interval
confint(contrast_result)
# contrast    estimate    SE  df asymp.LCL asymp.UCL
# cat1 effect   -8.041 0.874 Inf     -9.75     -6.33
# cat0 effect   -0.998 1.020 Inf     -3.00      1.00
# cat2 effect   -7.537 1.630 Inf    -10.74     -4.34
# cat3 effect   16.576 1.560 Inf     13.51     19.64
# 
# Degrees-of-freedom method: asymptotic 
# Confidence level used: 0.95 


# Wald chisquare test
Anova(mod2)
# Response: valence.response
# Chisq Df Pr(>Chisq)    
# cat 743.65  3  < 2.2e-16 ***
#   ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

## model performance assessment
# R squared (marginal and conditional)
round(r.squaredGLMM(mod2), digits = 2)
# R2m  R2c
# [1,] 0.18 0.53

## confidence intervals for estimates
round(confint(mod2, method = "Wald"), digits =2)
# (Intercept)  51.66  54.81
# cat1         -9.75  -6.33
# cat2         -3.00   1.00
# cat3        -10.74  -4.34

# plot effects
plot(allEffects(mod2))
fixef(mod2)
# (Intercept)        cat1        cat2        cat3 
# 53.2349023  -8.0405232  -0.9980429  -7.5374713 

# effect sizes
fixed_effects <- fixef(mod2)
residual_sd <- sigma(mod2)
cohens_d <- fixed_effects/residual_sd
print(cohens_d)
# (Intercept)        cat1        cat2        cat3 
# 3.70261195 -0.55923719 -0.06941622 -0.52424876 

### testing post-fitting assumptions

## normality of random effects
# QQ-Plot
# random effects for participant -> intercept
ranef_participant <- ranef(mod2)$participant
random_effects_values_int <- ranef_participant$`(Intercept)`
qqnorm(random_effects_values_int)
qqline(random_effects_values_int, col = "blue")
#  normally distributed

# random effects for participant -> slope
ranef_participant <- ranef(mod2)$participant
random_effects_values_slope_cat1 <- ranef_participant$`cat1`
qqnorm(random_effects_values_slope_cat1)
qqline(random_effects_values_slope_cat1, col = "blue")
# quite normally distributed

random_effects_values_slope_cat2 <- ranef_participant$`cat2`
qqnorm(random_effects_values_slope_cat2)
qqline(random_effects_values_slope_cat2, col = "blue")
# deviation from normal distribution

random_effects_values_slope_cat3 <- ranef_participant$`cat3`
qqnorm(random_effects_values_slope_cat3)
qqline(random_effects_values_slope_cat3, col = "blue")
# quite normally distributed

# random effects for filenames (items)
ranef_filename <- ranef(mod2)$filename
random_effects_values_file_int<- ranef_filename$`(Intercept)`

qqnorm(random_effects_values_file_int)
qqline(random_effects_values_file_int, col = "blue")
# normally distributed

## normality of residuals
resid <- resid(mod2)
qqnorm(resid)
qqline(resid, col = "blue")
# deviation from normal distribution

## homoscedasticity (of residuals)
# scale location plot 
fitted <- fitted(mod2)
plot(fitted, resid, main = "Residuals vs Fitted Values", 
     xlab = "Fitted Values", ylab = "Residuals")
abline(h = 0, col = "red")
# heteroscedasticity concerns
# tried log transformation, no improvement
# heteroscedasticity does not invalidate results, but could affect reliability of standard errors and p-values
# accept violations of assumptions, LMMs are robust (Schielzeth et al., 2020)











##### Study 1 - 3. model for neutral and novel objects that have a colored and bw version ############################
# predictor: object category and color category
# outcome: valence ratings 

### preparation
# create subset with neutral and novel objects that have a colored and bw version
# subset with neutral and novel objects
study1_neut_nov <- study1 %>%
  filter(cat == 1 | cat == 0)

# only items that have a colored and a monochrome version
# search for neutral objects that have a monochrome version (20 objects)
study1_neut_nov%>%
  filter(cat == 1)%>%
  filter(col == 0)%>%
  pull(filename)%>%
  unique()

keep_filename <- c(
  "01_01.jpg", "01_05.jpg",
  "02_03.jpg", "02_12.jpg",
  "03_03.jpg", "03_11.jpg",
  "04_02.jpg", "04_08.jpg",
  "05_05.jpg", "05_10.jpg",
  "06_01.jpg", "06_03.jpg",
  "07_07.jpg", "07_12.jpg",
  "08_01.jpg", "08_10.jpg",
  "09_01.jpg", "09_09.jpg",
  "10_01.jpg", "10_07.jpg"
)

# filtered data frame with only 175 objects (135 novel objects and 40 neutral objects)
study1_neut_nov <- study1_neut_nov%>%
  filter(
    (cat == 1 & col == 1 & filename %in% keep_filename) |
      !(cat == 1 & col == 1)
  )


# for novel objects, each object has a monochrome version
# except we have to exclude the bw versions of the example stimuli
study1_neut_nov <- study1_neut_nov %>%
  filter(!filename %in% c("i02_2002-600.jpg", "i08_2008.jpg", "i05_2044-600.jpg"))

study1_neut_nov%>%
  distinct(filename)%>%
  nrow()
# 172 objects

# cat still has 4 levels, but only contains 2 of them ("0" and "1")
study1_neut_nov$cat <- droplevels(study1_neut_nov$cat)
# now factor with 2 levels

# turn variables for random effects into factors
study1_neut_nov$participant <- as.factor(study1_neut_nov$participant)
study1_neut_nov$filename <- as.factor(study1_neut_nov$filename)



## effect coding of predictor variables -> valence category
contrasts(study1_neut_nov$cat)=contr.sum(2)
contrasts(study1_neut_nov$cat)
#    [,1]
# 1    1
# 0   -1
# cat1: neutral
# novel as reference

## effect coding of predictor variables -> color category
contrasts(study1_neut_nov$col)=contr.sum(2)
contrasts(study1_neut_nov$col)
#   [,1]
# 0    1
# 1   -1
# col1: bw
# colored as reference


## testing pre-fitting assumption
#  normality of outcome (ratings)
# QQ-Plot
qqnorm(study1_neut_nov$valence.response)
qqline(study1_neut_nov$valence.response, col = "blue")
# outliers (typical for affective rating data)

mod3_max_re <- lmer(valence.response ~ cat * col +
               (1 + cat * col | participant)+ (1+col | filename),
             data = study1_neut_nov, REML = TRUE, control = ctrl)

# maximal model is singular
# near-zero slope for the interaction and correlation is almost 1
# remove the interaction term

mod3_max <- lmer(valence.response ~ cat * col +
               (1 + cat + col | participant)+ (1+col | filename),
             data = study1_neut_nov, REML = TRUE, control = ctrl)
summary(mod3_max)

# 1) Interaction: full model vs. without interaction cat*col
mod3 <- update(mod3_max, . ~. - cat:col)
anova(mod3, mod3_max)

# Data: study1_neut_nov
# Models:
#   mod3: valence.response ~ cat + col + (1 + cat + col | participant) + (1 + col | filename)
# mod3_max: valence.response ~ cat * col + (1 + cat + col | participant) + (1 + col | filename)
#         npar    AIC    BIC logLik deviance  Chisq Df Pr(>Chisq)
# mod3       13 103519 103616 -51746   103493                     
# mod3_max   14 103520 103624 -51746   103492 1.4625  1     0.2265

# interaction doesn't significantly improve the model

# 2) Color: additive model vs. the same model without color
mod3_nocol <- update(mod3, . ~ . - col)
anova(mod3_nocol, mod3)

# Data: study1_neut_nov
# Models:
#   mod3_nocol: valence.response ~ cat + (1 + cat + col | participant) + (1 + col | filename)
# mod3: valence.response ~ cat + col + (1 + cat + col | participant) + (1 + col | filename)
#             npar    AIC    BIC logLik deviance  Chisq Df Pr(>Chisq)  
# mod3_nocol   12 103523 103612 -51749   103499                       
# mod3         13 103519 103616 -51746   103493 5.8118  1    0.01592 *

# color DOES significantly improve the model

# 3) Object Category: additive model vs. the same model without cat
mod3_nocat <- update(mod3, . ~ . - cat)
anova(mod3_nocat, mod3)

# Data: study1_neut_nov
# Models:
#   mod3_nocat: valence.response ~ col + (1 + cat + col | participant) + (1 + col | filename)
# mod3: valence.response ~ cat + col + (1 + cat + col | participant) + (1 + col | filename)
#             npar    AIC    BIC logLik deviance  Chisq Df Pr(>Chisq)    
# mod3_nocat   12 103592 103681 -51784   103568                         
# mod3         13 103519 103616 -51746   103493 74.682  1  < 2.2e-16 ***
#   ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

# cat DOES significantly improve the model

# final model: model with cat and col, but without their interaction
# (Hessian warning, but refitting with allFIT yielded identical log-likelihoods and fixed-effect estimates)
af <- allFit(mod3_af, data = study1_neut_nov)

summary(mod3)
# Linear mixed model fit by REML ['lmerMod']
# Formula: valence.response ~ cat + col + (1 + cat + col | participant) +      (1 + col | filename)
# Data: study1_neut_nov
# Control: structure(list(optimizer = "bobyqa", restart_edge = TRUE, boundary.tol = 1e-05,  
#                         calc.derivs = TRUE, use.last.params = FALSE, checkControl = list( 
#                           check.nobs.vs.rankZ = "ignore", check.nobs.vs.nlev = "stop",  
#                           check.nlev.gtreq.5 = "ignore", check.nlev.gtr.1 = "stop",  
#                           check.nobs.vs.nRE = "stop", check.rankX = "message+drop.cols",  
#                           check.scaleX = "warning", check.formula.LHS = "stop"),      checkConv = list(check.conv.grad = list(action = "warning",  
#                                                                                                                               tol = 0.002, relTol = NULL), check.conv.singular = list(         action = "message", tol = 1e-04), check.conv.hess = list( 
#                                                                                                                                 action = "warning", tol = 1e-06)), optCtrl = list(maxfun = 2e+05)), class = c("lmerControl",  "merControl"))
# 
# REML criterion at convergence: 103489.7
# 
# Scaled residuals: 
#   Min      1Q  Median      3Q     Max 
# -5.2867 -0.4528 -0.0115  0.3989  5.9141 
# 
# Random effects:
#   Groups      Name        Variance Std.Dev. Corr       
# filename     (Intercept)   2.910   1.706              
#             col1         16.027   4.003   -0.36      
# participant (Intercept)  54.296   7.369              
#              cat1         48.968   6.998   -0.32      
#             col1          2.231   1.494    0.07 -0.11
# Residual                157.466  12.549              
# Number of obs: 12970, groups:  filename, 172; participant, 77
# 
# Fixed effects:
#                Estimate Std. Error t value
# (Intercept)  49.6097     0.9341  53.109
# cat1          9.1368     0.8938  10.222
# col1         -0.9374     0.3874  -2.419
# 
# Correlation of Fixed Effects:
#   (Intr) cat1  
# cat1 -0.151       
# col1 -0.039 -0.055
# optimizer (bobyqa) convergence code: 0 (OK)
# unable to evaluate scaled gradient
# Model failed to converge: degenerate  Hessian with 1 negative eigenvalues


emmeans_result <- emmeans(mod3, "cat")
contrast_result <- contrast(emmeans_result, "eff", adjust = "none")
summary(contrast_result)
# contrast    estimate    SE  df z.ratio p.value
# cat1 effect     9.14 0.894 Inf  10.222  <.0001
# cat0 effect    -9.14 0.894 Inf -10.222  <.0001

# obtain confidence interval
confint(contrast_result)
# contrast    estimate    SE  df asymp.LCL asymp.UCL
# cat1 effect     9.14 0.894 Inf      7.38     10.89
# cat0 effect    -9.14 0.894 Inf    -10.89     -7.38
# 
# Results are averaged over the levels of: col 
# Degrees-of-freedom method: asymptotic 
# Confidence level used: 0.95 

emmeans_result <- emmeans(mod3, "col")
contrast_result <- contrast(emmeans_result, "eff", adjust = "none")
summary(contrast_result)
# contrast    estimate    SE  df z.ratio p.value
# col0 effect   -0.937 0.387 Inf  -2.419  0.0155
# col1 effect    0.937 0.387 Inf   2.419  0.0155

# obtain confidence interval
confint(contrast_result)
# contrast    estimate    SE  df asymp.LCL asymp.UCL
# col0 effect   -0.937 0.387 Inf    -1.697    -0.178
# col1 effect    0.937 0.387 Inf     0.178     1.697
# 
# Results are averaged over the levels of: cat 
# Degrees-of-freedom method: asymptotic 
# Confidence level used: 0.95 


# Wald chisquare test
Anova(mod3)
# Response: valence.response
# Chisq Df Pr(>Chisq)    
# cat 104.4900  1    < 2e-16 ***
#   col   5.8531  1    0.01555 *  
#   ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

# plot effects
plot(allEffects(mod3))
fixef(mod3)
# (Intercept)        cat1        col1 
# 49.6097156   9.1367654  -0.9373561 

# effect sizes
fixed_effects <- fixef(mod3)
residual_sd <- sigma(mod3)
cohens_d <- fixed_effects/residual_sd
print(cohens_d)
# (Intercept)        cat1        col1 
# 3.9534188   0.7281126  -0.0746983 

## model performance assessment
# R squared (marginal and conditional)
round(r.squaredGLMM(mod3), digits = 2)
# R2m  R2c
# [1,] 0.17 0.56

## confidence intervals for estimates
round(confint(mod3, method = "Wald"), digits =2)
# (Intercept) 47.78  51.44
# cat1         7.38  10.89
# col1        -1.70  -0.18

est <- coef(summary(mod3))                     
cbind(est, p = 2 * pnorm(-abs(est[, "t value"])))
# Estimate Std. Error   t value            p
# (Intercept) 49.6097156  0.9341142 53.108832 0.000000e+00
# cat1         9.1367654  0.8938303 10.222036 1.579870e-24
# col1        -0.9373561  0.3874473 -2.419313 1.554987e-02


### testing post-fitting assumptions

## normality of random effects
# QQ-Plot
# random effects for participant -> intercept
ranef_participant <- ranef(mod3)$participant
random_effects_values_int <- ranef_participant$`(Intercept)`
qqnorm(random_effects_values_int)
qqline(random_effects_values_int, col = "blue")
#  normally distributed

# random effects for participant -> slope
ranef_participant <- ranef(mod3)$participant
random_effects_values_slope_cat1 <- ranef_participant$`cat1`
qqnorm(random_effects_values_slope_cat1)
qqline(random_effects_values_slope_cat1, col = "blue")
# quite normally distributed

# random effects for participant -> slope
ranef_participant <- ranef(mod3)$participant
random_effects_values_slope_col1 <- ranef_participant$`cat1`
qqnorm(random_effects_values_slope_col1)
qqline(random_effects_values_slope_col1, col = "blue")
# quite normally distributed

# random effects for filenames (items)
ranef_filename <- ranef(mod3)$filename
random_effects_values_file_int<- ranef_filename$`(Intercept)`

qqnorm(random_effects_values_file_int)
qqline(random_effects_values_file_int, col = "blue")
# not really normally distributed

## normality of residuals
resid <- resid(mod3)
qqnorm(resid)
qqline(resid, col = "blue")
# deviation from normal distribution

## homoscedasticity (of residuals)
# scale location plot 
fitted <- fitted(mod3)
plot(fitted, resid, main = "Residuals vs Fitted Values", 
     xlab = "Fitted Values", ylab = "Residuals")
abline(h = 0, col = "red")
# heteroscedasticity concerns
# tried log transformation, no improvement
# heteroscedasticity does not invalidate results, but could affect reliability of standard errors and p-values
# accept violations of assumptions, LMMs are robust (Schielzeth et al., 2020)


##### Study 1 - 4. model for neutral and novel objects that have a colored and bw version ############################
# predictor: object category and color category
# outcome: arousal ratings 


## testing pre-fitting assumption
#  normality of outcome (ratings)
# QQ-Plot
qqnorm(study1_neut_nov$arousal.response)
qqline(study1_neut_nov$arousal.response, col = "blue")
# not really normality

mod4_max_re <- lmer(arousal.response ~ cat * col +
                      (1 + cat * col | participant)+ (1+col | filename),
                    data = study1_neut_nov, REML = TRUE, control = ctrl)

# maximal model is singular
# near-zero slope for the interaction and correlation is almost 1
# remove the interaction term

mod4_max <- lmer(arousal.response ~ cat * col +
                   (1 + cat + col | participant)+ (1+col | filename),
                 data = study1_neut_nov, REML = TRUE, control = ctrl)
summary(mod4_max)

# 1) Interaction: full model vs. without interaction cat*col
mod4 <- update(mod4_max, . ~. - cat:col)
anova(mod4, mod4_max)

# Data: study1_neut_nov
# Models:
#   mod4: arousal.response ~ cat + col + (1 + cat + col | participant) + (1 + col | filename)
# mod4_max: arousal.response ~ cat * col + (1 + cat + col | participant) + (1 + col | filename)
#           npar   AIC   BIC logLik deviance  Chisq Df Pr(>Chisq)
# mod4       13 99351 99448 -49662    99325                     
# mod4_max   14 99353 99457 -49662    99325 0.0852  1     0.7704

# interaction doesn't significantly improve the model

# 2) Color: additive model vs. the same model without color
mod4_nocol <- update(mod4, . ~ . - col)
anova(mod4_nocol, mod4)

# Data: study1_neut_nov
# Models:
#   mod4_nocol: arousal.response ~ cat + (1 + cat + col | participant) + (1 + col | filename)
# mod4: arousal.response ~ cat + col + (1 + cat + col | participant) + (1 + col | filename)
#           npar   AIC   BIC logLik deviance  Chisq Df Pr(>Chisq)
# mod4_nocol   12 99349 99439 -49663    99325                     
# mod4         13 99351 99448 -49662    99325 0.4751  1     0.4907

# color does not significantly improve the model

# 2) Object Category: additive model vs. the same model without cat
mod4_nocat <- update(mod4, . ~ . - cat)
anova(mod4_nocat, mod4)

# Data: study1_neut_nov
# Models:
#   mod4_nocat: arousal.response ~ col + (1 + cat + col | participant) + (1 + col | filename)
# mod4: arousal.response ~ cat + col + (1 + cat + col | participant) + (1 + col | filename)
# npar   AIC   BIC logLik deviance  Chisq Df Pr(>Chisq)    
# mod4_nocat   12 99375 99465 -49676    99351                         
# mod4         13 99351 99448 -49662    99325 26.627  1  2.468e-07 ***

# cat DOES significantly improve the model

# final model: model with cat and col, but without their interaction
# (Hessian warning, but refitting with allFIT yielded identical log-likelihoods and fixed-effect estimates -> warning is a false alarm here)
mod4_af <- mod4
mod4_af@call$control <- NULL
af <- allFit(mod4_af, data = study1_neut_nov)

summary(mod4)
# Linear mixed model fit by REML ['lmerMod']
# Formula: arousal.response ~ cat + col + (1 + cat + col | participant) +      (1 + col | filename)
# Data: study1_neut_nov
# Control: ctrl
# 
# REML criterion at convergence: 99323.2
# 
# Scaled residuals: 
#   Min      1Q  Median      3Q     Max 
# -5.8355 -0.3366  0.0006  0.3405  5.8076 
# 
# Random effects:
#   Groups      Name        Variance Std.Dev. Corr       
# filename    (Intercept)   8.9494  2.9915             
#             col1          6.8912  2.6251  -0.03      
# participant (Intercept)  29.8549  5.4640             
#             cat1         18.9111  4.3487   0.10      
#             col1          0.5396  0.7346  -0.04 -0.38
# Residual                122.7198 11.0779             
# Number of obs: 12863, groups:  filename, 172; participant, 77
# 
# Fixed effects:
#              Estimate Std. Error t value
# (Intercept)  48.6115     0.7282  66.760
# cat1         -3.3545     0.6231  -5.384
# col1         -0.2266     0.3301  -0.687
# 
# Correlation of Fixed Effects:
#   (Intr) cat1  
# cat1  0.235       
# col1 -0.004 -0.095
# optimizer (bobyqa) convergence code: 0 (OK)
# unable to evaluate scaled gradient
# Model failed to converge: degenerate  Hessian with 1 negative eigenvalues


emmeans_result <- emmeans(mod4, "cat")
contrast_result <- contrast(emmeans_result, "eff", adjust = "none")
summary(contrast_result)
# contrast    estimate    SE  df z.ratio p.value
# cat1 effect    -3.35 0.623 Inf  -5.384  <.0001
# cat0 effect     3.35 0.623 Inf   5.384  <.0001

# obtain confidence interval
confint(contrast_result)
# contrast    estimate    SE  df asymp.LCL asymp.UCL
# cat1 effect    -3.35 0.623 Inf     -4.58     -2.13
# cat0 effect     3.35 0.623 Inf      2.13      4.58
# 
# Results are averaged over the levels of: col 
# Degrees-of-freedom method: asymptotic 
# Confidence level used: 0.95 

emmeans_result <- emmeans(mod4, "col")
contrast_result <- contrast(emmeans_result, "eff", adjust = "none")
summary(contrast_result)
# contrast    estimate   SE  df z.ratio p.value
# col0 effect   -0.227 0.33 Inf  -0.687  0.4923
# col1 effect    0.227 0.33 Inf   0.687  0.4923

# obtain confidence interval
confint(contrast_result)
# contrast    estimate   SE  df asymp.LCL asymp.UCL
# col0 effect   -0.227 0.33 Inf    -0.874     0.420
# col1 effect    0.227 0.33 Inf    -0.420     0.874
# 
# Results are averaged over the levels of: cat 
# Degrees-of-freedom method: asymptotic 
# Confidence level used: 0.95 


# Wald chisquare test
Anova(mod4)
# Response: arousal.response
# Chisq Df Pr(>Chisq)    
# cat 28.9862  1  7.289e-08 ***
#   col  0.4714  1     0.4923    
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

# plot effects
plot(allEffects(mod4))
fixef(mod4)
# (Intercept)        cat1        col1 
# 48.6114720  -3.3545274  -0.2266363 

# effect sizes
fixed_effects <- fixef(mod4)
residual_sd <- sigma(mod4)
cohens_d <- fixed_effects/residual_sd
print(cohens_d)
# (Intercept)        cat1        col1 
# 4.38815063 -0.30281271 -0.02045842 

## model performance assessment
# R squared (marginal and conditional)
round(r.squaredGLMM(mod4), digits = 2)
# R2m  R2c
# [1,] 0.04 0.37

## confidence intervals for estimates
round(confint(mod4, method = "Wald"), digits =2)
# (Intercept) 47.18  50.04
# cat1        -4.58  -2.13
# col1        -0.87   0.42

est <- coef(summary(mod4))                     
cbind(est, p = 2 * pnorm(-abs(est[, "t value"])))            p
# Estimate Std. Error   t value            p
# (Intercept) 48.6114720  0.7281560 66.759692 0.000000e+00
# cat1        -3.3545274  0.6230682 -5.383885 7.289499e-08
# col1        -0.2266363  0.3300796 -0.686611 4.923279e-01


### testing post-fitting assumptions

## normality of random effects
# QQ-Plot
# random effects for participant -> intercept
ranef_participant <- ranef(mod4)$participant
random_effects_values_int <- ranef_participant$`(Intercept)`
qqnorm(random_effects_values_int)
qqline(random_effects_values_int, col = "blue")
#  almost normally distributed

# random effects for participant -> slope
ranef_participant <- ranef(mod4)$participant
random_effects_values_slope_cat1 <- ranef_participant$`cat1`
qqnorm(random_effects_values_slope_cat1)
qqline(random_effects_values_slope_cat1, col = "blue")
# almost normally distributed

# random effects for participant -> slope
ranef_participant <- ranef(mod4)$participant
random_effects_values_slope_col1 <- ranef_participant$`cat1`
qqnorm(random_effects_values_slope_col1)
qqline(random_effects_values_slope_col1, col = "blue")
# almost normally distributed

# random effects for filenames (items)
ranef_filename <- ranef(mod4)$filename
random_effects_values_file_int<- ranef_filename$`(Intercept)`

qqnorm(random_effects_values_file_int)
qqline(random_effects_values_file_int, col = "blue")
# deviations from normality

## normality of residuals
resid <- resid(mod4)
qqnorm(resid)
qqline(resid, col = "blue")
# deviation from normal distribution

## homoscedasticity (of residuals)
# scale location plot 
fitted <- fitted(mod4)
plot(fitted, resid, main = "Residuals vs Fitted Values", 
     xlab = "Fitted Values", ylab = "Residuals")
abline(h = 0, col = "red")
# heteroscedasticity concerns
# tried log transformation, no improvement
# heteroscedasticity does not invalidate results, but could affect reliability of standard errors and p-values
# accept violations of assumptions, LMMs are robust (Schielzeth et al., 2020)


################ Study 2 ##################################################
# load data frame 
load("/study2.RData")

##### Study 2 - 5. model for objects of study 2 ############################
# predictor: object category, color category
# outcome: valence ratings

### preparation

# turn variables for random effects into factors
study2$participant <- as.factor(study2$participant)
study2$filename <- as.factor(study2$filename)

## effect coding of predictor variables -> object category
contrasts(study2$cat)=contr.sum(3)
contrasts(study2$cat)
#   [,1] [,2]
# 1    1    0
# 2    0    1
# 3   -1   -1
# cat1: neutral
# cat2: positive
# negative as reference

## effect coding of predictor variables -> color category
contrasts(study2$col)=contr.sum(2)
contrasts(study2$col)
#   study2
# 0    1
# 1   -1
# col1: bw
# colored as reference

## testing pre-fitting assumption
#  normality of outcome (ratings)
# QQ-Plot
qqnorm(study2$valence.response)
qqline(study2$valence.response, col = "blue")
# outliers (typical for affective rating data)

#### Model 5
mod5_max_re <- lmer(valence.response ~ cat * col +
                      (1 + cat * col | participant)+ (1+col | filename),
                    data = study2, REML = TRUE, control = ctrl)

summary(mod5_max_re)
isSingular(mod5_max_re) # yes
summary(rePCA(mod5_max_re))

# maximal model is singular
# near-zero slope for the interaction and correlation is almost 1
# remove the interaction term

mod5_max <- lmer(valence.response ~ cat * col +
                   (1 + cat + col | participant)+ (1+col | filename),
                 data = study2, REML = TRUE, control = ctrl)
summary(mod5_max)

isSingular(mod5_max) # no

# 1) Interaction: full model vs. without interaction cat*col
mod5 <- update(mod5_max, . ~. - cat:col)
anova(mod5, mod5_max)

# Data: study2
# Models:
#   mod5: valence.response ~ cat + col + (1 + cat + col | participant) + (1 + col | filename)
# mod5_max: valence.response ~ cat * col + (1 + cat + col | participant) + (1 + col | filename)
#           npar   AIC   BIC logLik deviance  Chisq Df Pr(>Chisq)  
# mod5       18 95929 96061 -47946    95893                       
# mod5_max   20 95927 96074 -47943    95887 5.7145  2    0.05743 .
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

# interaction doesn't significantly improve the model

# 2) Color: additive model vs. the same model without color
mod5_nocol <- update(mod5, . ~ . - col)
anova(mod5_nocol, mod5)

# Models:
#   mod5_nocol: valence.response ~ cat + (1 + cat + col | participant) + (1 + col | filename)
# mod5: valence.response ~ cat + col + (1 + cat + col | participant) + (1 + col | filename)
#           npar   AIC   BIC logLik deviance  Chisq Df Pr(>Chisq)
# mod5_nocol   17 95928 96053 -47947    95894                     
# mod5         18 95929 96061 -47946    95893 1.5655  1     0.2109

# color doesn't significantly improve the model

# 3) Object Category: additive model vs. the same model without cat
mod5_nocat <- update(mod5, . ~ . - cat)
anova(mod5_nocat, mod5)

# Models:
#   mod5_nocat: valence.response ~ col + (1 + cat + col | participant) + (1 + col | filename)
# mod5: valence.response ~ cat + col + (1 + cat + col | participant) + (1 + col | filename)
#           npar   AIC   BIC logLik deviance  Chisq Df Pr(>Chisq)    
# mod5_nocat   16 96053 96171 -48010    96021                         
# mod5         18 95929 96061 -47946    95893 128.06  2  < 2.2e-16 ***
#   ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

# categeory DOES significantly improve the model

# final model
mod5 <- lmer(valence.response ~ 
               cat + col + 
               (1 + cat + col | participant) +      
               (1 + col | filename),
               data = study2, REML = TRUE, control = lmerControl(optimizer = "bobyqa", 
                                                                 optCtrl = list(maxfun = 2e5)))
summary(mod5)

# recheck optimizer agreement
af <- allFit(mod5)
summary(af)$fixef
summary(af)$sdcor

# Linear mixed model fit by REML ['lmerMod']
# Formula: valence.response ~ cat + col + (1 + cat + col | participant) + (1 + col | filename)
# Data: study2
# Control: ctrl
# 
# REML criterion at convergence: 95887.3
# 
# Scaled residuals: 
#   Min      1Q  Median      3Q     Max 
# -5.5244 -0.5019  0.0083  0.5220  4.8739 
# 
# Random effects:
#   Groups      Name        Variance Std.Dev. Corr             
# filename    (Intercept)   0.3091  0.5560                   
#             col1         37.6325  6.1345  -0.52            
# participant (Intercept)  12.5568  3.5436                   
#             cat1         16.1119  4.0140   0.58            
#              cat2         93.6450  9.6770   0.02 -0.20      
#             col1          0.8457  0.9196   0.42  0.02  0.02
#   Residual                199.5545 14.1264                   
# Number of obs: 11666, groups:  filename, 234; participant, 51
# 
# Fixed effects:
#                Estimate Std. Error t value
# (Intercept)  49.4019     0.7029  70.287
# cat1          2.5860     0.8101   3.192
# cat2         30.5647     1.5534  19.676
# col1         -0.5521     0.4426  -1.247
# 
# Correlation of Fixed Effects:
#   (Intr) cat1   cat2  
# cat1  0.017              
# cat2  0.089 -0.265       
# col1  0.037  0.003  0.004
# optimizer (bobyqa) convergence code: 0 (OK)
# Model is nearly unidentifiable: large eigenvalue ratio
# - Rescale variables?


emmeans_result <- emmeans(mod5, "cat")
contrast_result <- contrast(emmeans_result, "eff", adjust = "none")
summary(contrast_result)
# contrast    estimate   SE  df z.ratio p.value
# cat1 effect     2.59 0.81 Inf   3.192  0.0014
# cat2 effect    30.56 1.55 Inf  19.676  <.0001
# cat3 effect   -33.15 1.55 Inf -21.390  <.0001

# obtain confidence interval
confint(contrast_result)
# contrast    estimate   SE  df asymp.LCL asymp.UCL
# cat1 effect     2.59 0.81 Inf     0.998      4.17
# cat2 effect    30.56 1.55 Inf    27.520     33.61
# cat3 effect   -33.15 1.55 Inf   -36.188    -30.11
# 
# Results are averaged over the levels of: col 
# Degrees-of-freedom method: asymptotic 
# Confidence level used: 0.95 

emmeans_result <- emmeans(mod5, "col")
contrast_result <- contrast(emmeans_result, "eff", adjust = "none")
summary(contrast_result)
# contrast    estimate    SE  df z.ratio p.value
# col0 effect   -0.552 0.443 Inf  -1.247  0.2122
# col1 effect    0.552 0.443 Inf   1.247  0.2122

# obtain confidence interval
confint(contrast_result)
# contrast    estimate    SE  df asymp.LCL asymp.UCL
# col0 effect   -0.552 0.443 Inf    -1.419     0.315
# col1 effect    0.552 0.443 Inf    -0.315     1.419
# 
# Results are averaged over the levels of: cat 
# Degrees-of-freedom method: asymptotic 
# Confidence level used: 0.95 


# Wald chisquare test
Anova(mod5)
# Response: valence.response
# Chisq Df Pr(>Chisq)    
# cat 463.1964  2     <2e-16 ***
#   col   1.5561  1     0.2122    
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

# plot effects
plot(allEffects(mod5))
fixef(mod5)
# (Intercept)        cat1        cat2        col1 
# 49.4019367   2.5860427  30.5647471  -0.5520585 

# effect sizes
fixed_effects <- fixef(mod5)
residual_sd <- sigma(mod5)
cohens_d <- fixed_effects/residual_sd
print(cohens_d)
# (Intercept)        cat1        cat2        col1 
# 3.49714184  0.18306485  2.16366529 -0.03907998 

## model performance assessment
# R squared (marginal and conditional)
round(r.squaredGLMM(mod5), digits = 2)
# R2m  R2c
# [1,] 0.56 0.71

## confidence intervals for estimates
round(confint(mod5, method = "Wald"), digits =2)
# (Intercept) 48.02  50.78
# cat1         1.00   4.17
# cat2        27.52  33.61
# col1        -1.42   0.32

est <- coef(summary(mod5))                     
cbind(est, p = 2 * pnorm(-abs(est[, "t value"])))
# Estimate Std. Error   t value            p
# (Intercept) 49.4019367  0.7028579 70.287232 0.000000e+00
# cat1         2.5860427  0.8101201  3.192172 1.412072e-03
# cat2        30.5647471  1.5534146 19.675846 3.473305e-86
# col1        -0.5520585  0.4425501 -1.247449 2.122331e-01


### testing post-fitting assumptions

## normality of random effects
# QQ-Plot
# random effects for participant -> intercept
ranef_participant <- ranef(mod5)$participant
random_effects_values_int <- ranef_participant$`(Intercept)`
qqnorm(random_effects_values_int)
qqline(random_effects_values_int, col = "blue")
#  nearly normally distributed

# random effects for participant -> slope
ranef_participant <- ranef(mod5)$participant
random_effects_values_slope_cat1 <- ranef_participant$`cat1`
qqnorm(random_effects_values_slope_cat1)
qqline(random_effects_values_slope_cat1, col = "blue")
# quite normally distributed

# random effects for participant -> slope
ranef_participant <- ranef(mod5)$participant
random_effects_values_slope_col1 <- ranef_participant$`cat1`
qqnorm(random_effects_values_slope_col1)
qqline(random_effects_values_slope_col1, col = "blue")
# neary normally distributed

# random effects for filenames (items)
ranef_filename <- ranef(mod5)$filename
random_effects_values_file_int<- ranef_filename$`(Intercept)`

qqnorm(random_effects_values_file_int)
qqline(random_effects_values_file_int, col = "blue")
#  normally distributed

## normality of residuals
resid <- resid(mod5)
qqnorm(resid)
qqline(resid, col = "blue")
# deviation from normal distribution

## homoscedasticity (of residuals)
# scale location plot 
fitted <- fitted(mod5)
plot(fitted, resid, main = "Residuals vs Fitted Values", 
     xlab = "Fitted Values", ylab = "Residuals")
abline(h = 0, col = "red")
# heteroscedasticity concerns
# tried log transformation, no improvement
# heteroscedasticity does not invalidate results, but could affect reliability of standard errors and p-values
# accept violations of assumptions, LMMs are robust (Schielzeth et al., 2020)



##### Study 2 - 6. model for objects of study 2 ############################
# predictor: object category, color category
# outcome: arousal ratings

## testing pre-fitting assumption
#  normality of outcome (ratings)
# QQ-Plot
qqnorm(study2$arousal.response)
qqline(study2$arousal.response, col = "blue")
# outliers (typical for affective rating data)

#### Model 6
mod6_max_re <- lmer(arousal.response ~ cat * col +
                      (1 + cat * col | participant)+ (1+col | filename),
                    data = study2, REML = TRUE, control = ctrl)

summary(mod6_max_re)
isSingular(mod6_max_re) # yes
summary(rePCA(mod6_max_re))

# maximal model is singular
# near-zero slope for the interaction and correlation is almost 1
# remove the interaction term

mod6_max <- lmer(arousal.response ~ cat * col +
                   (1 + cat + col | participant)+ (1+col | filename),
                 data = study2, REML = TRUE, control = ctrl)
summary(mod6_max)

isSingular(mod6_max) # no

# 1) Interaction: full model vs. without interaction cat*col
mod6 <- update(mod6_max, . ~. - cat:col)
anova(mod6, mod6_max)

# Models:
#   mod6: arousal.response ~ cat + col + (1 + cat + col | participant) + (1 + col | filename)
# mod6_max: arousal.response ~ cat * col + (1 + cat + col | participant) + (1 + col | filename)
#         npar   AIC   BIC logLik deviance  Chisq Df Pr(>Chisq)
# mod6       18 95095 95228 -47530    95059                     
# mod6_max   20 95098 95245 -47529    95058 1.3565  2     0.5075

# interaction doesn't significantly improve the model

# 2) Color: additive model vs. the same model without color
mod6_nocol <- update(mod6, . ~ . - col)
anova(mod6_nocol, mod6)

# Models:
#   mod6_nocol: arousal.response ~ cat + (1 + cat + col | participant) + (1 + col | filename)
# mod6: arousal.response ~ cat + col + (1 + cat + col | participant) + (1 + col | filename)
#             npar   AIC   BIC logLik deviance  Chisq Df Pr(>Chisq)
# mod6_nocol   17 95094 95219 -47530    95060                     
# mod6         18 95095 95228 -47530    95059 0.4684  1     0.4937

# color doesn't significantly improve the model

# 3) Object Category: additive model vs. the same model without cat
mod6_nocat <- update(mod6, . ~ . - cat)
anova(mod6_nocat, mod6)
# 
# Models:
#   mod6_nocat: arousal.response ~ col + (1 + cat + col | participant) + (1 + col | filename)
# mod6: arousal.response ~ cat + col + (1 + cat + col | participant) + (1 + col | filename)
#             npar   AIC   BIC logLik deviance  Chisq Df Pr(>Chisq)    
# mod6_nocat   16 95186 95304 -47577    95154                         
# mod6         18 95095 95228 -47530    95059 94.737  2  < 2.2e-16 ***

# categeory DOES significantly improve the model

# final model
mod6 <- lmer(arousal.response ~ 
               cat + col + 
               (1 + cat + col | participant) +      
               (1 + col | filename),
             data = study2, REML = TRUE, control = lmerControl(optimizer = "bobyqa", 
                                                               optCtrl = list(maxfun = 2e5)))
summary(mod6)
isSingular(mod6) # no

# recheck optimizer agreement
af <- allFit(mod6)
summary(af)$fixef
summary(af)$sdcor

# Linear mixed model fit by REML ['lmerMod']
# Formula: arousal.response ~ cat + col + (1 + cat + col | participant) +  
#   (1 + col | filename)
# Data: study2
# Control: lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e+05))
# 
# REML criterion at convergence: 95052.5
# 
# Scaled residuals: 
#   Min      1Q  Median      3Q     Max 
# -4.4708 -0.5463  0.0144  0.5220  4.8414 
# 
# Random effects:
#   Groups      Name        Variance Std.Dev. Corr             
# filename    (Intercept)   9.8665  3.1411                   
#               col1         32.7111  5.7194  -0.04            
# participant (Intercept)  92.1318  9.5985                   
#               cat1         22.6487  4.7591  -0.31            
#               cat2        102.5901 10.1287   0.10 -0.50      
#               col1          0.4877  0.6984  -0.47  0.33 -0.61
# Residual                197.5312 14.0546                   
# Number of obs: 11563, groups:  filename, 234; participant, 51
# 
# Fixed effects:
#              Estimate Std. Error t value
# (Intercept)  52.9879     1.4430  36.721
# cat1         -5.1723     0.9080  -5.696
# cat2        -14.0909     1.6298  -8.646
# col1         -0.3115     0.4568  -0.682
# 
# Correlation of Fixed Effects:
#   (Intr) cat1   cat2  
# cat1 -0.343              
# cat2  0.120 -0.457       
# col1 -0.102  0.052 -0.113
# optimizer (bobyqa) convergence code: 0 (OK)
# unable to evaluate scaled gradient
# Model failed to converge: degenerate  Hessian with 1 negative eigenvalues


emmeans_result <- emmeans(mod6, "cat")
contrast_result <- contrast(emmeans_result, "eff", adjust = "none")
summary(contrast_result)
# contrast    estimate    SE  df z.ratio p.value
# cat1 effect    -5.17 0.908 Inf  -5.696  <.0001
# cat2 effect   -14.09 1.630 Inf  -8.646  <.0001
# cat3 effect    19.26 1.460 Inf  13.201  <.0001
# 
# Results are averaged over the levels of: col 
# Degrees-of-freedom method: asymptotic 


# obtain confidence interval
confint(contrast_result)
# contrast    estimate    SE  df asymp.LCL asymp.UCL
# cat1 effect    -5.17 0.908 Inf     -6.95     -3.39
# cat2 effect   -14.09 1.630 Inf    -17.29    -10.90
# cat3 effect    19.26 1.460 Inf     16.40     22.12
# 
# Results are averaged over the levels of: col 
# Degrees-of-freedom method: asymptotic 
# Confidence level used: 0.95 

emmeans_result <- emmeans(mod6, "col")
contrast_result <- contrast(emmeans_result, "eff", adjust = "none")
summary(contrast_result)
# contrast    estimate    SE  df z.ratio p.value
# col0 effect   -0.311 0.457 Inf  -0.682  0.4953
# col1 effect    0.311 0.457 Inf   0.682  0.4953
# 
# Results are averaged over the levels of: cat 
# Degrees-of-freedom method: asymptotic 


# obtain confidence interval
confint(contrast_result)
# contrast    estimate    SE  df asymp.LCL asymp.UCL
# col0 effect   -0.311 0.457 Inf    -1.207     0.584
# col1 effect    0.311 0.457 Inf    -0.584     1.207
# 
# Results are averaged over the levels of: cat 
# Degrees-of-freedom method: asymptotic 
# Confidence level used: 0.95 


# Wald chisquare test
Anova(mod6)
# Response: arousal.response
# Chisq Df Pr(>Chisq)    
# cat 192.256  2     <2e-16 ***
#   col   0.465  1     0.4953    
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

# plot effects
plot(allEffects(mod6))
fixef(mod6)
# (Intercept)        cat1        cat2        col1 
# 52.9879356  -5.1722843 -14.0908966  -0.3114627 


# effect sizes
fixed_effects <- fixef(mod6)
residual_sd <- sigma(mod6)
cohens_d <- fixed_effects/residual_sd
print(cohens_d)
# (Intercept)        cat1        cat2        col1 
# 3.77015435 -0.36801415 -1.00258398 -0.02216094 


## model performance assessment
# R squared (marginal and conditional)
round(r.squaredGLMM(mod6), digits = 2)
# R2m  R2c
# [1,] 0.24 0.59

## confidence intervals for estimates
round(confint(mod6, method = "Wald"), digits =2)
# (Intercept)  50.16  55.82
# cat1         -6.95  -3.39
# cat2        -17.29 -10.90
# col1         -1.21   0.58


est <- coef(summary(mod6))                     
cbind(est, p = 2 * pnorm(-abs(est[, "t value"])))
# 
# Estimate Std. Error    t value             p
# (Intercept)  52.9879356  1.4429879 36.7209835 3.378420e-295
# cat1         -5.1722843  0.9080133 -5.6962650  1.224605e-08
# cat2        -14.0908966  1.6298348 -8.6455982  5.352415e-18
# col1         -0.3114627  0.4567531 -0.6819061  4.952984e-01


## testing post-fitting assumptions

## normality of random effects
# QQ-Plot
# random effects for participant -> intercept
ranef_participant <- ranef(mod6)$participant
random_effects_values_int <- ranef_participant$`(Intercept)`
qqnorm(random_effects_values_int)
qqline(random_effects_values_int, col = "blue")
#  nearly normally distributed

# random effects for participant -> slope
ranef_participant <- ranef(mod6)$participant
random_effects_values_slope_cat1 <- ranef_participant$`cat1`
qqnorm(random_effects_values_slope_cat1)
qqline(random_effects_values_slope_cat1, col = "blue")
# quite normally distributed

# random effects for participant -> slope
ranef_participant <- ranef(mod6)$participant
random_effects_values_slope_col1 <- ranef_participant$`cat1`
qqnorm(random_effects_values_slope_col1)
qqline(random_effects_values_slope_col1, col = "blue")
# neary normally distributed

# random effects for filenames (items)
ranef_filename <- ranef(mod6)$filename
random_effects_values_file_int<- ranef_filename$`(Intercept)`

qqnorm(random_effects_values_file_int)
qqline(random_effects_values_file_int, col = "blue")
#  normally distributed

## normality of residuals
resid <- resid(mod6)
qqnorm(resid)
qqline(resid, col = "blue")
# deviation from normal distribution

## homoscedasticity (of residuals)
# scale location plot 
fitted <- fitted(mod6)
plot(fitted, resid, main = "Residuals vs Fitted Values", 
     xlab = "Fitted Values", ylab = "Residuals")
abline(h = 0, col = "red")
# heteroscedasticity concerns
# tried log transformation, no improvement
# heteroscedasticity does not invalidate results, but could affect reliability of standard errors and p-values
# accept violations of assumptions, LMMs are robust (Schielzeth et al., 2020)

