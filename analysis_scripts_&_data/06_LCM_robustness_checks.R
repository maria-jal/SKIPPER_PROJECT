# Title: SKIPPER - Changes in social engagement and emotional resilience skills following interventions ####
# Script: Robustness checks
# Author of the script: Maria Jalynskij


# 0 Preparation ####
## Load packages 
#install.packages("devtools")
#devtools::install_github("kss2k/lavaan::sem", build_vignettes = TRUE)
library(lavaan)
library(dplyr)


## Load data 
load("data/data.Rda")


data$groupER1 <- ifelse(data$group == 1, 1,
                        ifelse(data$group == 2, 0,
                               ifelse(data$group_selection == 1 & data$group == 0, 0,
                                      ifelse(data$group_selection == 2 & data$group == 0, 0, NA))))



data$groupSE1 <- ifelse(data$group == 1, 0,
                        ifelse(data$group == 2, 1,
                               ifelse(data$group_selection == 1 & data$group == 0, 0,
                                      ifelse(data$group_selection == 2 & data$group == 0, 0, NA))))

data$prefSE <- ifelse(data$group == 1, 0,
                        ifelse(data$group == 2, 0,
                               ifelse(data$group_selection == 1 & data$group == 0, 0,
                                      ifelse(data$group_selection == 2 & data$group == 0, 1, NA))))

data$prefER <- ifelse(data$group == 1, 0,
                      ifelse(data$group == 2, 0,
                             ifelse(data$group_selection == 1 & data$group == 0, 1,
                                    ifelse(data$group_selection == 2 & data$group == 0, 0, NA))))

data$groupER2 <- ifelse(data$group == 1, 1,
                        ifelse(data$group == 0 & data$group_selection == 1, 0, NA))

data$groupSE2 <- ifelse(data$group == 2, 1,
                        ifelse(data$group == 0 & data$group_selection == 2, 0, NA))

sum(is.na(data$group))
table(data$group_selection)
sum(data$group_selection == 1 & data$group == 0, na.rm = T)
table(data$prefER)
sum(data$group_selection == 2 & data$group == 0, na.rm = T)
table(data$prefSE)
sum(data$group == 1, na.rm = T)
table(data$groupER1)
sum(data$group == 2, na.rm = T)
table(data$groupSE1)


# 1 Skills ####
# 1.1 Emotional resilience skills ####
## Models 0 ####
### ER domain ####

ER_mod0 <-
  "T1 =~ ER_STRE1 + a*ER_IMPU1 + b*ER_OPTI1 + c*ER_CONF1 + d*ER_ANGM1
   T2 =~ ER_STRE2 + a*ER_IMPU2 + b*ER_OPTI2 + c*ER_CONF2 + d*ER_ANGM2

   IS_OPTI =~ ER_OPTI1 + 1*ER_OPTI2   # indicator-specific (IS) factors
   IS_IMPU =~ ER_IMPU1 + 1*ER_IMPU2
   IS_CONF =~ ER_CONF1 + 1*ER_CONF2
   IS_ANGM =~ ER_ANGM1 + 1*ER_ANGM2
   
   T1 ~~ T1           # latent factor variance at Time 1
   T1 ~ 0*1              # latent factor mean at Time 1 fixed to zero
   
   
   change21 =~ 1*T2    # introduce latent change variable (default factor loading: 1)
   T2 ~ 1*T1          # latent regression (coefficient: 1)
   T2 ~~ 0*T2			    # latent residuum of T2 = 0
   
   change21 ~ T1       # change score regression on previous latent variable with slope coefficient
   change21 ~ 1         # latent intercept
   change21 ~~ change21 # latent change residual variance
   
   ER_STRE1 ~ k*1       # intercepts of reference variables are fixed to zero
   ER_STRE2 ~ k*1
   ER_CONF1 ~ e*1       # remaining intercepts are set equal across time for the same variable
   ER_CONF2 ~ e*1
   ER_OPTI1 ~ f*1
   ER_OPTI2 ~ f*1
   ER_IMPU1 ~ g*1
   ER_IMPU2 ~ g*1
   ER_ANGM1 ~ h*1
   ER_ANGM2 ~ h*1

   T1 ~~ 0*IS_OPTI + 0*IS_IMPU + 0*IS_CONF + 0*IS_ANGM     # latent variables are uncorrelated with IS factors
   T2 ~~ 0*IS_OPTI + 0*IS_IMPU + 0*IS_CONF + 0*IS_ANGM
   change21 ~~ 0*IS_OPTI + 0*IS_IMPU + 0*IS_CONF + 0*IS_ANGM"

ER_fit0 <- lavaan::sem(ER_mod0, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(ER_fit0, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = TRUE) 

### (1) Capacity for optimism ####
ER_OPT_mod0 <- "T1 =~ ER_opti5_t1 + a*ER_opti2_t1 + b*ER_opti3_t1 + c*ER_opti4_t1 + d*ER_opti1_t1 + e*ER_opti6_t1
               T2 =~ ER_opti5_t2 + a*ER_opti2_t2 + b*ER_opti3_t2 + c*ER_opti4_t2 + d*ER_opti1_t2 + e*ER_opti6_t2
               
               IS_OPT2 =~ ER_opti2_t1 + 1*ER_opti2_t2
               IS_OPT4 =~ ER_opti4_t1 + 1*ER_opti4_t2

               T1 ~~ T1
               T1 ~ 0*1
               
               change21 =~ 1*T2
               T2 ~ 1*T1
               T2 ~~ 0*T2
               
               change21 ~ T1
               change21 ~ 1
               change21 ~~ change21
               
               ER_opti5_t1 + ER_opti5_t2 ~ k*1
               ER_opti2_t1 + ER_opti2_t2 ~ f*1
               ER_opti3_t1 + ER_opti3_t2 ~ g*1
               ER_opti4_t1 + ER_opti4_t2 ~ h*1
               ER_opti1_t1 + ER_opti1_t2 ~ i*1
               ER_opti6_t1 + ER_opti6_t2 ~ j*1
               
               T1 ~~ 0*IS_OPT4 + 0*IS_OPT2
               T2 ~~ 0*IS_OPT4 + 0*IS_OPT2
               change21 ~~ 0*IS_OPT4 + 0*IS_OPT2"

ER_OPT_fit0 <- lavaan::sem(ER_OPT_mod0, data = subset(data, subset = !is.na(group)), estimator = "MLR", missing = "fiml")
summary(ER_OPT_fit0, fit.measures = TRUE, standardized = TRUE, rsq = TRUE, ci = TRUE) 

### (2) Stress regulation skill ####
ER_STRE_mod0 <- "T1 =~ ER_stre6_t1 + a*ER_stre2_t1 + b*ER_stre3_t1 + c*ER_stre4_t1 + d*ER_stre5_t1 + e*ER_stre1_t1
                T2 =~ ER_stre6_t2 + a*ER_stre2_t2 + b*ER_stre3_t2 + c*ER_stre4_t2 + d*ER_stre5_t2 + e*ER_stre1_t2
                
                IS_STRE1 =~ ER_stre1_t1 + 1*ER_stre1_t2 # indicator-specific factors
                IS_STRE3 =~ ER_stre3_t1 + 1*ER_stre3_t2
                
                T1 ~~ T1        # latent factor variance at time 1
                T1 ~ 0*1             # latent factor mean at time 1
                
                change21 =~ 1*T2   # latent change varaible
                T2 ~ 1*T1       # latent regression (= 1)
                T2 ~~ 0*T2      # latent residuum (= 0)
                
                change21 ~ T1      # regress change score on previous variable
                change21 ~ 1          # latent intercept 
                change21 ~~ change21  # latent change residual variance
              
                ER_stre6_t1 + ER_stre6_t2 ~ k*1 # intercepts of reference variables are fixed to zero
                ER_stre2_t1 + ER_stre2_t2 ~ f*1 # remaining intercepts are set equal across time for the same variable
                ER_stre3_t1 + ER_stre3_t2 ~ g*1
                ER_stre4_t1 + ER_stre4_t2 ~ h*1
                ER_stre5_t1 + ER_stre5_t2 ~ i*1
                ER_stre1_t1 + ER_stre1_t2 ~ j*1
                
                T1 ~~ 0*IS_STRE1 + 0*IS_STRE3
                T2 ~~ 0*IS_STRE1 + 0*IS_STRE3
                change21 ~~ 0*IS_STRE1 + 0*IS_STRE3"


ER_STRE_fit0 <- lavaan::sem(ER_STRE_mod0, data = subset(data, subset = !is.na(group)), estimator = "MLR", missing = "fiml", meanstructure = T)
summary(ER_STRE_fit0, fit.measures = TRUE, standardized = TRUE, rsq = TRUE, ci = T) 

### (3) Anger management ####
ER_ANGM_mod0 <- "T1 =~ ER_angm5_t1 + a*ER_angm2_t1 + b*ER_angm3_t1 + c*ER_angm4_t1 + d*ER_angm1_t1 + e*ER_angm6_t1
                 T2 =~ ER_angm5_t2 + a*ER_angm2_t2 + b*ER_angm3_t2 + c*ER_angm4_t2 + d*ER_angm1_t2 + e*ER_angm6_t2
                
                T1 ~~ T1
                T1 ~ 0*1
                
                change21 =~ 1*T2 # introduce change factor
                T2 ~ 1*T1     # perfect prediction of T2 from T1
                T2 ~~ 0*T2    # fix residuum at zero
                
                change21 ~ T1
                change21 ~ 1
                change21 ~~ change21
                
                ER_angm5_t1 + ER_angm5_t2 ~ k*1
                ER_angm2_t1 + ER_angm2_t2 ~ f*1
                ER_angm3_t1 + ER_angm3_t2 ~ g*1
                ER_angm4_t1 + ER_angm4_t2 ~ h*1
                ER_angm1_t1 + ER_angm1_t2 ~ i*1
                ER_angm6_t1 + ER_angm6_t2 ~ j*1"


ER_ANGM_fit0 <- lavaan::sem(ER_ANGM_mod0, data = subset(data, subset = !is.na(group)), estimator = "MLR", missing = "fiml")
summary(ER_ANGM_fit0, fit.measure = T, standardized = T, rsq = T, ci = T)

### (4) Impulse regulation ####
ER_IMPU_mod0 <- "T1 =~ ER_impu6_t1 + a*ER_impu2_t1 + b*ER_impu3_t1 + c*ER_impu4_t1 + d*ER_impu1_t1 + e*ER_impu5_t1
                 T2 =~ ER_impu6_t2 + a*ER_impu2_t2 + b*ER_impu3_t2 + c*ER_impu4_t2 + d*ER_impu1_t2 + e*ER_impu5_t2
                
                IS_IMPU5 =~ ER_impu5_t1 + 1*ER_impu5_t2 # indicator specific factors
                IS_IMPU4 =~ ER_impu4_t1 + 1*ER_impu4_t2
                IS_IMPU3 =~ ER_impu3_t1 + 1*ER_impu3_t2
                
                T1 ~ 0*1
                T1 ~~ T1
                
                change21 =~ 1*T2
                T2 ~ 1*T1
                T2 ~~ 0*T2
                
                change21 ~ T1
                change21 ~ 1
                change21 ~~ change21
                
                ER_impu6_t1 + ER_impu6_t2 ~ k*1
                ER_impu2_t1 + ER_impu2_t2 ~ f*1
                ER_impu3_t1 + ER_impu3_t2 ~ g*1
                ER_impu4_t1 + ER_impu4_t2 ~ h*1
                ER_impu1_t1 + ER_impu1_t2 ~ i*1
                ER_impu5_t1 + ER_impu5_t2 ~ j*1
                
                T1 ~~ 0*IS_IMPU5 + 0*IS_IMPU4 + 0*IS_IMPU3
                T2 ~~ 0*IS_IMPU5 + 0*IS_IMPU4 + 0*IS_IMPU3
                change21 ~~ 0*IS_IMPU5 + 0*IS_IMPU4 + 0*IS_IMPU3"

ER_IMPU_fit0 <- lavaan::sem(ER_IMPU_mod0, data = subset(data, subset = !is.na(group)), estimator = "MLR", missing = "fiml")
summary(ER_IMPU_fit0, fit.measure = T, standardized = T, rsq = T, ci = T)

### (5) Confidence regulation ####
ER_CONF_mod0 <- "T1 =~ ER_conf1_t1 + a*ER_conf2_t1 + b*ER_conf3_t1 + c*ER_conf4_t1 + d*ER_conf5_t1 + e*ER_conf6_t1
                 T2 =~ ER_conf1_t2 + a*ER_conf2_t2 + b*ER_conf3_t2 + c*ER_conf4_t2 + d*ER_conf5_t2 + e*ER_conf6_t2
                
                IS_CONF4 =~ ER_conf4_t1 + 1*ER_conf4_t2 # indicator-specific factors
                IS_CONF2 =~ ER_conf2_t1 + 1*ER_conf2_t2
                IS_CONF56 =~ ER_conf5_t1 + 1*ER_conf5_t2 + 1*ER_conf6_t1 + 1*ER_conf6_t2
                
                T1 ~~ T1
                T1 ~ 0*1
                
                change21 =~ 1*T2
                T2 ~ 1*T1
                T2 ~~ 0*T2
                
                change21 ~ T1
                change21 ~ 1
                change21 ~~ change21
                
                ER_conf1_t1 + ER_conf1_t2 ~ k*1
                ER_conf2_t1 + ER_conf2_t2 ~ f*1
                ER_conf3_t1 +  ER_conf3_t2 ~ g*1
                ER_conf4_t1 + ER_conf4_t2 ~ h*1
                ER_conf5_t1 + ER_conf5_t2 ~ i*1
                ER_conf6_t1 + ER_conf6_t2 ~ j*1
                
                T1 ~~ 0*IS_CONF4 + 0*IS_CONF2 + 0*IS_CONF56
                T2 ~~ 0*IS_CONF4 + 0*IS_CONF2 + 0*IS_CONF56
                change21 ~~ 0*IS_CONF4 + 0*IS_CONF2 + 0*IS_CONF56"


ER_CONF_fit0 <- lavaan::sem(ER_CONF_mod0, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(ER_CONF_fit0, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) 


## 1.1A Preference for ER ####
### ER Domain #### 

ER_mod1a <-
  "T1 =~ ER_STRE1 + a*ER_IMPU1 + b*ER_OPTI1 + c*ER_CONF1 + d*ER_ANGM1
   T2 =~ ER_STRE2 + a*ER_IMPU2 + b*ER_OPTI2 + c*ER_CONF2 + d*ER_ANGM2

   IS_OPTI =~ ER_OPTI1 + 1*ER_OPTI2   # indicator-specific (IS) factors
   IS_IMPU =~ ER_IMPU1 + 1*ER_IMPU2
   IS_CONF =~ ER_CONF1 + 1*ER_CONF2
   IS_ANGM =~ ER_ANGM1 + 1*ER_ANGM2
   
   T1 ~~ T1           # latent factor variance at Time 1
   T1 ~ 0*1              # latent factor mean at Time 1
   
   change21 =~ 1*T2    # introduce latent change variable (default factor loading: 1)
   T2 ~ 1*T1          # latent regression (coefficient: 1)
   T2 ~~ 0*T2			    # latent residuum of T2 = 0
   
   T1 ~ prolific_e + groupER1 + groupSE1 + prefSE
   change21 ~ T1 + prolific_e + groupER1 + groupSE1 + prefSE  # change score regression on previous latent variable with slope coefficient
   change21 ~ 1         # latent intercept
   change21 ~~ change21 # latent change residual variance
   
   ER_STRE1 ~ k*1       # intercepts of reference variables are fixed to zero
   ER_STRE2 ~ k*1
   ER_CONF1 ~ e*1       # remaining intercepts are set equal across time for the same variable
   ER_CONF2 ~ e*1
   ER_OPTI1 ~ f*1
   ER_OPTI2 ~ f*1
   ER_IMPU1 ~ g*1
   ER_IMPU2 ~ g*1
   ER_ANGM1 ~ h*1
   ER_ANGM2 ~ h*1

   T1 ~~ 0*IS_OPTI + 0*IS_IMPU + 0*IS_CONF + 0*IS_ANGM     # latent variables are uncorrelated with IS factors
   T2 ~~ 0*IS_OPTI + 0*IS_IMPU + 0*IS_CONF + 0*IS_ANGM
   change21 ~~ 0*IS_OPTI + 0*IS_IMPU + 0*IS_CONF + 0*IS_ANGM"

ER_fit1a <- lavaan::sem(ER_mod1a, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(ER_fit1a, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) 


### (1) Capacity for optimism ####
ER_OPT_mod1a <- "T1 =~ ER_opti5_t1 + a*ER_opti2_t1 + b*ER_opti3_t1 + c*ER_opti4_t1 + d*ER_opti1_t1 + e*ER_opti6_t1
                 T2 =~ ER_opti5_t2 + a*ER_opti2_t2 + b*ER_opti3_t2 + c*ER_opti4_t2 + d*ER_opti1_t2 + e*ER_opti6_t2
               
               IS_OPT2 =~ ER_opti2_t1 + 1*ER_opti2_t2
               IS_OPT4 =~ ER_opti4_t1 + 1*ER_opti4_t2
               
               T1 ~~ T1
               T1 ~ 0*1
               T1 ~ prolific_e + groupER1 + groupSE1 + prefSE
               
               change21 =~ 1*T2
               T2 ~ 1*T1
               T2 ~~ 0*T2
               
               change21 ~ T1 + prolific_e + groupER1 + groupSE1 + prefSE
               change21 ~ 1
               change21 ~~ change21
               
               ER_opti5_t1 + ER_opti5_t2 ~ k*1
               ER_opti2_t1 + ER_opti2_t2 ~ f*1
               ER_opti3_t1 + ER_opti3_t2 ~ g*1
               ER_opti4_t1 + ER_opti4_t2 ~ h*1
               ER_opti1_t1 + ER_opti1_t2 ~ i*1
               ER_opti6_t1 + ER_opti6_t2 ~ j*1
               
               T1 ~~ 0*IS_OPT2 + 0*IS_OPT4
               T2 ~~ 0*IS_OPT2 + 0*IS_OPT4
               change21 ~~ 0*IS_OPT2 + 0*IS_OPT4"

ER_OPT_fit1a <- lavaan::sem(ER_OPT_mod1a, data = subset(data, subset = !is.na(group)), estimator = "MLR", missing = "fiml")
summary(ER_OPT_fit1a, fit.measures = TRUE, standardized = TRUE, rsq = TRUE, ci = TRUE) 


### (2) Stress regulation ####
ER_STRE_mod1a <- "T1 =~ ER_stre6_t1 + a*ER_stre2_t1 + b*ER_stre3_t1 + c*ER_stre4_t1 + d*ER_stre5_t1 + e*ER_stre1_t1
                  T2 =~ ER_stre6_t2 + a*ER_stre2_t2 + b*ER_stre3_t2 + c*ER_stre4_t2 + d*ER_stre5_t2 + e*ER_stre1_t2
                
                IS_T1 =~ ER_stre1_t1 + 1*ER_stre1_t2 # indicator-specific factors
                IS_STRE3 =~ ER_stre3_t1 + 1*ER_stre3_t2
                
                T1 ~~ T1        # latent factor variance at time 1
                T1 ~ 0*1             # latent factor mean at time 1
                T1 ~ prolific_e + groupER1 + groupSE1 + prefSE
                
                change21 =~ 1*T2   # latent change varaible
                T2 ~ 1*T1       # latent regression (= 1)
                T2 ~~ 0*T2      # latent residuum (= 0)
                
                change21 ~ T1 +  prolific_e + groupER1 + groupSE1 + prefSE    # regress change score on previous variable
                change21 ~ 1          # latent intercept 
                change21 ~~ change21  # latent change residual variance
              
                ER_stre6_t1 + ER_stre6_t2 ~ k*1 # intercepts of reference variables are fixed to zero
                ER_stre2_t1 + ER_stre2_t2 ~ f*1 # remaining intercepts are set equal across time for the same variable
                ER_stre3_t1 + ER_stre3_t2 ~ g*1
                ER_stre4_t1 + ER_stre4_t2 ~ h*1
                ER_stre5_t1 + ER_stre5_t2 ~ i*1
                ER_stre1_t1 + ER_stre1_t2 ~ j*1
                
                T1 ~~ 0*IS_T1 + 0*IS_STRE3 # latent variables are uncorrelated with IS factors
                T2 ~~ 0*IS_T1 + 0*IS_STRE3
                change21 ~~ 0*IS_T1 + 0*IS_STRE3"

ER_STRE_fit1a <- lavaan::sem(ER_STRE_mod1a, data = subset(data, subset = !is.na(group)), estimator = "MLR", missing = "fiml", meanstructure = T)
summary(ER_STRE_fit1a, fit.measures = TRUE, standardized = TRUE, rsq = TRUE, ci = T) 


### (3) Anger management ####
ER_ANGM_mod1a <- "T1 =~ ER_angm5_t1 + a*ER_angm2_t1 + b*ER_angm3_t1 + c*ER_angm4_t1 + d*ER_angm1_t1 + e*ER_angm6_t1
                  T2 =~ ER_angm5_t2 + a*ER_angm2_t2 + b*ER_angm3_t2 + c*ER_angm4_t2 + d*ER_angm1_t2 + e*ER_angm6_t2
                
                T1 ~ 0*1
                T1 ~~ T1
                
                change21 =~ 1*T2 # introduce change factor
                T2 ~ 1*T1     # perfect prediction of T2 from T1
                T2 ~~ 0*T2    # fix residuum at zero
                
                T1 ~ prolific_e + groupER1 + groupSE1 + prefSE
                change21 ~ T1 + prolific_e +  groupER1 + groupSE1 + prefSE
                change21 ~ 1
                change21 ~~ change21
                
                ER_angm5_t1 + ER_angm5_t2 ~ k*1
                ER_angm2_t1 + ER_angm2_t2 ~ f*1
                ER_angm3_t1 + ER_angm3_t2 ~ g*1
                ER_angm4_t1 + ER_angm4_t2 ~ h*1
                ER_angm1_t1 + ER_angm1_t2 ~ i*1
                ER_angm6_t1 + ER_angm6_t2 ~ j*1"


ER_ANGM_fit1a <- lavaan::sem(ER_ANGM_mod1a, data = subset(data, subset = !is.na(group)), estimator = "MLR", missing = "fiml")
summary(ER_ANGM_fit1a, fit.measure = T, standardized = T, rsq = T, ci = T)

### (4) Impulse regulation ####
ER_IMPU_mod1a <- "T1 =~ ER_impu6_t1 + a*ER_impu2_t1 + b*ER_impu3_t1 + c*ER_impu4_t1 + d*ER_impu1_t1 + e*ER_impu5_t1
                  T2 =~ ER_impu6_t2 + a*ER_impu2_t2 + b*ER_impu3_t2 + c*ER_impu4_t2 + d*ER_impu1_t2 + e*ER_impu5_t2
                
                IS_IMPU5 =~ ER_impu5_t1 + 1*ER_impu5_t2 # indicator specific factors
                IS_IMPU4 =~ ER_impu4_t1 + 1*ER_impu4_t2
                IS_IMPU3 =~ ER_impu3_t1 + 1*ER_impu3_t2
                
                T1 ~~ T1
                T1 ~ 0*1
                T1 ~ prolific_e + groupER1 + groupSE1 + prefSE
                
                change21 =~ 1*T2
                T2 ~ 1*T1
                T2 ~~ 0*T2
                
                change21 ~ T1 + prolific_e + groupER1 + groupSE1 + prefSE
                change21 ~ 1
                change21 ~~ change21
                
                ER_impu6_t1 + ER_impu6_t2 ~ k*1
                ER_impu2_t1 + ER_impu2_t2 ~ f*1
                ER_impu3_t1 + ER_impu3_t2 ~ g*1
                ER_impu4_t1 + ER_impu4_t2 ~ h*1
                ER_impu1_t1 + ER_impu1_t2 ~ i*1
                ER_impu5_t1 + ER_impu5_t2 ~ j*1
                
                T1 ~~ 0*IS_IMPU5 + 0*IS_IMPU4 + 0*IS_IMPU3
                T2 ~~ 0*IS_IMPU5 + 0*IS_IMPU4 + 0*IS_IMPU3
                change21 ~~ 0*IS_IMPU5 + 0*IS_IMPU4 + 0*IS_IMPU3"

ER_IMPU_fit1a <- lavaan::sem(ER_IMPU_mod1a, data = subset(data, subset = !is.na(group)), estimator = "MLR", missing = "fiml")
summary(ER_IMPU_fit1a, fit.measure = T, standardized = T, rsq = T, ci = T) 


### (5) Confidence regulation ####
ER_CONF_mod1a <- "T1 =~ ER_conf1_t1 + a*ER_conf2_t1 + b*ER_conf3_t1 + c*ER_conf4_t1 + d*ER_conf5_t1 + e*ER_conf6_t1
                  T2 =~ ER_conf1_t2 + a*ER_conf2_t2 + b*ER_conf3_t2 + c*ER_conf4_t2 + d*ER_conf5_t2 + e*ER_conf6_t2
                
                IS_CONF4 =~ ER_conf4_t1 + 1*ER_conf4_t2 # indicator-specific factors
                IS_CONF2 =~ ER_conf2_t1 + 1*ER_conf2_t2
                IS_CONF56 =~ ER_conf5_t1 + 1*ER_conf5_t2 + 1*ER_conf6_t1 + 1*ER_conf6_t2
                
                T1 ~~ T1
                T1 ~ 0*1
                T1 ~ prolific_e + groupER1 + groupSE1 + prefSE
                
                change21 =~ 1*T2
                T2 ~ 1*T1
                T2 ~~ 0*T2
                
                change21 ~ T1 + prolific_e + groupER1 + groupSE1 + prefSE
                change21 ~ 1
                change21 ~~ change21
                
                ER_conf1_t1 + ER_conf1_t2 ~ k*1
                ER_conf2_t1 + ER_conf2_t2 ~ f*1
                ER_conf3_t1 + ER_conf3_t2 ~ g*1
                ER_conf4_t1 + ER_conf4_t2 ~ h*1
                ER_conf5_t1 + ER_conf5_t2 ~ i*1
                ER_conf6_t1 + ER_conf6_t2 ~ j*1
                
                T1 ~~ 0*IS_CONF4 + 0*IS_CONF2 + 0*IS_CONF56
                T2 ~~ 0*IS_CONF4 + 0*IS_CONF2 + 0*IS_CONF56
                change21 ~~ 0*IS_CONF4 + 0*IS_CONF2 + 0*IS_CONF56"


ER_CONF_fit1a <- lavaan::sem(ER_CONF_mod1a, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(ER_CONF_fit1a, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) 

## 1.1B Preference for SE ####
### ER Domain ####

ER_mod1b <-
  "T1 =~ ER_STRE1 + a*ER_IMPU1 + b*ER_OPTI1 + c*ER_CONF1 + d*ER_ANGM1
   T2 =~ ER_STRE2 + a*ER_IMPU2 + b*ER_OPTI2 + c*ER_CONF2 + d*ER_ANGM2

   IS_OPTI =~ ER_OPTI1 + 1*ER_OPTI2   # indicator-specific (IS) factors
   IS_IMPU =~ ER_IMPU1 + 1*ER_IMPU2
   IS_CONF =~ ER_CONF1 + 1*ER_CONF2
   IS_ANGM =~ ER_ANGM1 + 1*ER_ANGM2
   
   T1 ~~ T1           # latent factor variance at Time 1
   T1 ~ 0*1              # latent factor mean at Time 1
   
   
   change21 =~ 1*T2    # introduce latent change variable (default factor loading: 1)
   T2 ~ 1*T1          # latent regression (coefficient: 1)
   T2 ~~ 0*T2			    # latent residuum of T2 = 0
   
   T1 ~ prolific_e + groupER1 + groupSE1 + prefER
   change21 ~ T1 + prolific_e + groupER1 + groupSE1 + prefER  # change score regression on previous latent variable with slope coefficient
   change21 ~ 1         # latent intercept
   change21 ~~ change21 # latent change residual variance
   
   ER_STRE1 ~ k*1       # intercepts of reference variables are fixed to zero
   ER_STRE2 ~ k*1
   ER_CONF1 ~ e*1       # remaining intercepts are set equal across time for the same variable
   ER_CONF2 ~ e*1
   ER_OPTI1 ~ f*1
   ER_OPTI2 ~ f*1
   ER_IMPU1 ~ g*1
   ER_IMPU2 ~ g*1
   ER_ANGM1 ~ h*1
   ER_ANGM2 ~ h*1

   T1 ~~ 0*IS_OPTI + 0*IS_IMPU + 0*IS_CONF + 0*IS_ANGM     # latent variables are uncorrelated with IS factors
   T2 ~~ 0*IS_OPTI + 0*IS_IMPU + 0*IS_CONF + 0*IS_ANGM
   change21 ~~ 0*IS_OPTI + 0*IS_IMPU + 0*IS_CONF + 0*IS_ANGM"

ER_fit1b <- lavaan::sem(ER_mod1b, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(ER_fit1b, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) 


### (1) Capacity for optimism ####
ER_OPT_mod1b <- "T1 =~ ER_opti5_t1 + a*ER_opti2_t1 + b*ER_opti3_t1 + c*ER_opti4_t1 + d*ER_opti1_t1 + e*ER_opti6_t1
                 T2 =~ ER_opti5_t2 + a*ER_opti2_t2 + b*ER_opti3_t2 + c*ER_opti4_t2 + d*ER_opti1_t2 + e*ER_opti6_t2
               
               IS_OPT2 =~ ER_opti2_t1 + 1*ER_opti2_t2
               IS_OPT4 =~ ER_opti4_t1 + 1*ER_opti4_t2
               
               T1 ~~ T1
               T1 ~ 0*1
               T1 ~ prolific_e + groupER1 + groupSE1 + prefER
               
               change21 =~ 1*T2
               T2 ~ 1*T1
               T2 ~~ 0*T2
               
               change21 ~ T1 + prolific_e + groupER1 + groupSE1 + prefER
               change21 ~ 1
               change21 ~~ change21
               
               ER_opti5_t1 + ER_opti5_t2 ~ k*1
               ER_opti2_t1 + ER_opti2_t2 ~ f*1
               ER_opti3_t1 + ER_opti3_t2 ~ g*1
               ER_opti4_t1 + ER_opti4_t2 ~ h*1
               ER_opti1_t1 + ER_opti1_t2 ~ i*1
               ER_opti6_t1 + ER_opti6_t2 ~ j*1
               
               T1 ~~ 0*IS_OPT2 + 0*IS_OPT4
               T2 ~~ 0*IS_OPT2 + 0*IS_OPT4
               change21 ~~ 0*IS_OPT2 + 0*IS_OPT4"

ER_OPT_fit1b <- lavaan::sem(ER_OPT_mod1b, data = subset(data, subset = !is.na(group)), estimator = "MLR", missing = "fiml")
summary(ER_OPT_fit1b, fit.measures = TRUE, standardized = TRUE, rsq = TRUE, ci = TRUE) 


### (2) Stress regulation ####
ER_STRE_mod1b <- "T1 =~ ER_stre6_t1 + a*ER_stre2_t1 + b*ER_stre3_t1 + c*ER_stre4_t1 + d*ER_stre5_t1 + e*ER_stre1_t1
                  T2 =~ ER_stre6_t2 + a*ER_stre2_t2 + b*ER_stre3_t2 + c*ER_stre4_t2 + d*ER_stre5_t2 + e*ER_stre1_t2
                
                IS_T1 =~ ER_stre1_t1 + 1*ER_stre1_t2 # indicator-specific factors
                IS_STRE3 =~ ER_stre3_t1 + 1*ER_stre3_t2
                
                T1 ~~ T1        # latent factor variance at time 1
                T1 ~ 0*1             # latent factor mean at time 1
                T1 ~ prolific_e + groupER1 + groupSE1 + prefER
                
                change21 =~ 1*T2   # latent change varaible
                T2 ~ 1*T1       # latent regression (= 1)
                T2 ~~ 0*T2      # latent residuum (= 0)
                
                change21 ~ T1 +  prolific_e + groupER1 + groupSE1 + prefER    # regress change score on previous variable
                change21 ~ 1          # latent intercept 
                change21 ~~ change21  # latent change residual variance
              
                ER_stre6_t1 + ER_stre6_t2 ~ k*1 # intercepts of reference variables are fixed to zero
                ER_stre2_t1 + ER_stre2_t2 ~ f*1 # remaining intercepts are set equal across time for the same variable
                ER_stre3_t1 + ER_stre3_t2 ~ g*1
                ER_stre4_t1 + ER_stre4_t2 ~ h*1
                ER_stre5_t1 + ER_stre5_t2 ~ i*1
                ER_stre1_t1 + ER_stre1_t2 ~ j*1
                
                T1 ~~ 0*IS_T1 + 0*IS_STRE3 # latent variables are uncorrelated with IS factors
                T2 ~~ 0*IS_T1 + 0*IS_STRE3
                change21 ~~ 0*IS_T1 + 0*IS_STRE3"

ER_STRE_fit1b <- lavaan::sem(ER_STRE_mod1b, data = subset(data, subset = !is.na(group)), estimator = "MLR", missing = "fiml", meanstructure = T)
summary(ER_STRE_fit1b, fit.measures = TRUE, standardized = TRUE, rsq = TRUE, ci = T) 


### (3) Anger management ####
ER_ANGM_mod1b <- "T1 =~ ER_angm5_t1 + a*ER_angm2_t1 + b*ER_angm3_t1 + c*ER_angm4_t1 + d*ER_angm1_t1 + e*ER_angm6_t1
                  T2 =~ ER_angm5_t2 + a*ER_angm2_t2 + b*ER_angm3_t2 + c*ER_angm4_t2 + d*ER_angm1_t2 + e*ER_angm6_t2
                
                T1 ~ 0*1
                T1 ~~ T1
                
                change21 =~ 1*T2 # introduce change factor
                T2 ~ 1*T1     # perfect prediction of T2 from T1
                T2 ~~ 0*T2    # fix residuum at zero
                
                T1 ~ prolific_e + groupER1 + groupSE1 + prefER
                change21 ~ T1 + prolific_e +  groupER1 + groupSE1 + prefER
                change21 ~ 1
                change21 ~~ change21
                
                ER_angm5_t1 + ER_angm5_t2 ~ k*1
                ER_angm2_t1 + ER_angm2_t2 ~ f*1
                ER_angm3_t1 + ER_angm3_t2 ~ g*1
                ER_angm4_t1 + ER_angm4_t2 ~ h*1
                ER_angm1_t1 + ER_angm1_t2 ~ i*1
                ER_angm6_t1 + ER_angm6_t2 ~ j*1"


ER_ANGM_fit1b <- lavaan::sem(ER_ANGM_mod1b, data = subset(data, subset = !is.na(group)), estimator = "MLR", missing = "fiml")
summary(ER_ANGM_fit1b, fit.measure = T, standardized = T, rsq = T, ci = T)


### (4) Impulse regulation ####
ER_IMPU_mod1b <- "T1 =~ ER_impu6_t1 + a*ER_impu2_t1 + b*ER_impu3_t1 + c*ER_impu4_t1 + d*ER_impu1_t1 + e*ER_impu5_t1
                  T2 =~ ER_impu6_t2 + a*ER_impu2_t2 + b*ER_impu3_t2 + c*ER_impu4_t2 + d*ER_impu1_t2 + e*ER_impu5_t2
                
                IS_IMPU5 =~ ER_impu5_t1 + 1*ER_impu5_t2 # indicator specific factors
                IS_IMPU4 =~ ER_impu4_t1 + 1*ER_impu4_t2
                IS_IMPU3 =~ ER_impu3_t1 + 1*ER_impu3_t2
                
                T1 ~~ T1
                T1 ~ 0*1
                T1 ~ prolific_e + groupER1 + groupSE1 + prefER
                
                change21 =~ 1*T2
                T2 ~ 1*T1
                T2 ~~ 0*T2
                
                change21 ~ T1 + prolific_e + groupER1 + groupSE1 + prefER
                change21 ~ 1
                change21 ~~ change21
                
                ER_impu6_t1 + ER_impu6_t2 ~ k*1
                ER_impu2_t1 + ER_impu2_t2 ~ f*1
                ER_impu3_t1 + ER_impu3_t2 ~ g*1
                ER_impu4_t1 + ER_impu4_t2 ~ h*1
                ER_impu1_t1 + ER_impu1_t2 ~ i*1
                ER_impu5_t1 + ER_impu5_t2 ~ j*1
                
                T1 ~~ 0*IS_IMPU5 + 0*IS_IMPU4 + 0*IS_IMPU3
                T2 ~~ 0*IS_IMPU5 + 0*IS_IMPU4 + 0*IS_IMPU3
                change21 ~~ 0*IS_IMPU5 + 0*IS_IMPU4 + 0*IS_IMPU3"

ER_IMPU_fit1b <- lavaan::sem(ER_IMPU_mod1b, data = subset(data, subset = !is.na(group)), estimator = "MLR", missing = "fiml")
summary(ER_IMPU_fit1b, fit.measure = T, standardized = T, rsq = T, ci = T) 

### (5) Confidence regulation ####
ER_CONF_mod1b <- "T1 =~ ER_conf1_t1 + a*ER_conf2_t1 + b*ER_conf3_t1 + c*ER_conf4_t1 + d*ER_conf5_t1 + e*ER_conf6_t1
                  T2 =~ ER_conf1_t2 + a*ER_conf2_t2 + b*ER_conf3_t2 + c*ER_conf4_t2 + d*ER_conf5_t2 + e*ER_conf6_t2
                
                IS_CONF4 =~ ER_conf4_t1 + 1*ER_conf4_t2 # indicator-specific factors
                IS_CONF2 =~ ER_conf2_t1 + 1*ER_conf2_t2
                IS_CONF56 =~ ER_conf5_t1 + 1*ER_conf5_t2 + 1*ER_conf6_t1 + 1*ER_conf6_t2
                
                T1 ~~ T1
                T1 ~ 0*1
                T1 ~ prolific_e + groupER1 + groupSE1 + prefER
                
                change21 =~ 1*T2
                T2 ~ 1*T1
                T2 ~~ 0*T2
                
                change21 ~ T1 + prolific_e + groupER1 + groupSE1 + prefER
                change21 ~ 1
                change21 ~~ change21
                
                ER_conf1_t1 + ER_conf1_t2 ~ k*1
                ER_conf2_t1 + ER_conf2_t2 ~ f*1
                ER_conf3_t1 +  ER_conf3_t2 ~ g*1
                ER_conf4_t1 + ER_conf4_t2 ~ h*1
                ER_conf5_t1 + ER_conf5_t2 ~ i*1
                ER_conf6_t1 + ER_conf6_t2 ~ j*1
                
                T1 ~~ 0*IS_CONF4 + 0*IS_CONF2 + 0*IS_CONF56
                T2 ~~ 0*IS_CONF4 + 0*IS_CONF2 + 0*IS_CONF56
                change21 ~~ 0*IS_CONF4 + 0*IS_CONF2 + 0*IS_CONF56"


ER_CONF_fit1b <- lavaan::sem(ER_CONF_mod1b, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(ER_CONF_fit1b, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) 


# 1.2 Social engagement skills ####
## Models 0 ####
### SE Domain ####
SE_mod0 <- "T1 =~ SE_LEAD1 + a*SE_CONV1 + b*SE_PERS1 + c*SE_EXPR1
            T2 =~ SE_LEAD2 + a*SE_CONV2 + b*SE_PERS2 + c*SE_EXPR2
           
           IS_CONV =~ SE_CONV1 + 1*SE_CONV2      # indicator-specific factors
           IS_PERS =~ SE_PERS1 + 1*SE_PERS2
           IS_EXPR =~ SE_EXPR1 + 1*SE_EXPR2
           
           T1 ~~ T1           # latent factor variance at Time 1
           T1 ~ 0*1
           
           change21 =~ 1*T2    # introduce latent change variable
           T2 ~ 1*T1          # latent regression coefficient (= 1)
           T2 ~~ 0*T2         # latent residuum of T2 (= 0)
           
           change21 ~ T1       # regress change score on previous variable (slope)
           change21 ~ 1         # latent intercept of change variable
           change21 ~~ change21 #latent change residual variance
           
           
           SE_LEAD1 ~ k*1       # intercepts of reference variables are fixed to zero at each time point
           SE_LEAD2 ~ k*1
           SE_CONV1 ~ d*1
           SE_CONV2 ~ d*1
           SE_PERS1 ~ e*1
           SE_PERS2 ~ e*1
           SE_EXPR1 ~ f*1
           SE_EXPR2 ~ f*1
           
           T1 ~~ 0*IS_CONV + 0*IS_PERS + 0*IS_EXPR #latent variables are uncorrelated with IS factors
           T2 ~~ 0*IS_CONV + 0*IS_PERS + 0*IS_EXPR
           change21 ~~ 0*IS_CONV + 0*IS_PERS + 0*IS_EXPR"

SE_fit0 <- lavaan::sem(SE_mod0, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(SE_fit0, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = TRUE) 

### (1) Leadership skill ####
SE_LEAD_mod0 <- "T1 =~ SE_lead3_t1 + a*SE_lead2_t1 + b*SE_lead1_t1 + c*SE_lead4_t1 + d*SE_lead5_t1 + e*SE_lead6_t1
                 T2 =~ SE_lead3_t2 + a*SE_lead2_t2 + b*SE_lead1_t2 + c*SE_lead4_t2 + d*SE_lead5_t2 + e*SE_lead6_t2
                
                IS_LEAD5 =~ SE_lead5_t1 + 1*SE_lead5_t2
                IS_LEAD4 =~ SE_lead4_t1 + 1*SE_lead4_t2
                
                T1 ~~ T1
                T1 ~ 0*1
                
                change21 =~ 1*T2
                T2 ~ 1*T1
                T2 ~~ 0*T2
                
                change21 ~ T1
                change21 ~ 1
                change21 ~~ change21

                SE_lead3_t1 + SE_lead3_t2 ~ k*1
                SE_lead2_t1 + SE_lead2_t2 ~ f*1
                SE_lead1_t1 + SE_lead1_t2 ~ g*1
                SE_lead4_t1 + SE_lead4_t2 ~ h*1
                SE_lead5_t1 + SE_lead5_t2 ~ i*1
                SE_lead6_t1 + SE_lead6_t2 ~ j*1
                
                T1 ~~ 0*IS_LEAD5 + 0*IS_LEAD4
                T2 ~~ 0*IS_LEAD5 + 0*IS_LEAD4
                change21 ~~ 0*IS_LEAD5 + 0*IS_LEAD4"

SE_LEAD_fit0 <- lavaan::sem(SE_LEAD_mod0, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(SE_LEAD_fit0, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) 

### (2) Conversational skill ####
SE_CONV_mod0 <- "T1 =~ SE_conv5_t1 + a*SE_conv2_t1 + b*SE_conv1_t1 + c*SE_conv4_t1 + d*SE_conv3_t1 + e*SE_conv6_t1
                 T2 =~ SE_conv5_t2 + a*SE_conv2_t2 + b*SE_conv1_t2 + c*SE_conv4_t2 + d*SE_conv3_t2 + e*SE_conv6_t2
                
                 IS_CONV6 =~ SE_conv6_t1 + 1*SE_conv6_t2
                
                 T1 ~ 0*1
                 T1 ~~ T1
                
                 change21 =~ T2
                 T2 ~ 1*T1
                 T2 ~~ 0*T2
                
                 change21 ~ 1
                 change21 ~ T1
                 change21 ~~ change21
                
                 SE_conv5_t1 + SE_conv5_t2 ~ k*1
                 SE_conv2_t1 + SE_conv2_t2 ~ f*1
                 SE_conv1_t1 + SE_conv1_t2 ~ g*1
                 SE_conv4_t1 + SE_conv4_t2 ~ h*1
                 SE_conv3_t1 + SE_conv3_t2 ~ i*1
                 SE_conv6_t1 + SE_conv6_t2 ~ j*1
                
                 T1 ~~ 0*IS_CONV6
                 T2 ~~ 0*IS_CONV6
                 change21 ~~ 0*IS_CONV6"

SE_CONV_fit0 <- lavaan::sem(SE_CONV_mod0, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(SE_CONV_fit0, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) 

### (3) Expressive skill ####
SE_EXPR_mod0 <- "T1 =~ SE_expr3_t1 + a*SE_expr2_t1 + b*SE_expr4_t1 + c*SE_expr5_t1 + d*SE_expr6_t1 + e*SE_expr1_t1
                 T2 =~ SE_expr3_t2 + a*SE_expr2_t2 + b*SE_expr4_t2 + c*SE_expr5_t2 + d*SE_expr6_t2 + e*SE_expr1_t2
                
                IS_EXPR45 =~ SE_expr4_t1 + 1* SE_expr4_t2 + 1*SE_expr5_t1 + 1*SE_expr5_t2
                
                T1 ~ 0*1
                T1 ~~ T1
                
                change21 =~ 1*T2
                T2 ~ 1*T1
                T2 ~~ 0*T2
                
                change21 ~ 1
                change21 ~ T1
                change21 ~~ change21
                
                SE_expr3_t1 + SE_expr3_t2 ~ k*1
                SE_expr2_t1 + SE_expr2_t2 ~ f*1
                SE_expr4_t1 + SE_expr4_t2 ~ g*1
                SE_expr5_t1 + SE_expr5_t2 ~ h*1
                SE_expr6_t1 + SE_expr6_t2 ~ i*1
                SE_expr1_t1 + SE_expr1_t2 ~ j*1
                
                T1 ~~ 0*IS_EXPR45
                T2 ~~ 0*IS_EXPR45
                change21 ~~ 0*IS_EXPR45"

SE_EXPR_fit0 <- lavaan::sem(SE_EXPR_mod0, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(SE_EXPR_fit0, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) 

### (4) Persuasion skill ####
SE_PERS_mod0 <- "T1 =~ SE_pers4_t1 + a*SE_pers2_t1 + b*SE_pers1_t1 + c*SE_pers5_t1 + d*SE_pers3_t1 + e*SE_pers6_t1
                 T2 =~ SE_pers4_t2 + a*SE_pers2_t2 + b*SE_pers1_t2 + c*SE_pers5_t2 + d*SE_pers3_t2 + e*SE_pers6_t2
                
                IS_PERS15 =~ SE_pers1_t1 + 1*SE_pers1_t2 + 1*SE_pers5_t1 + 1*SE_pers5_t2
                IS_PERS3 =~ SE_pers3_t1 + 1*SE_pers3_t2
                
                T1 ~ 0*1
                T1 ~~ T1
                
                change21 =~ 1*T2
                T2 ~ 1*T1
                T2 ~~ 0*T2
                
                change21 ~ 1
                change21 ~ T1
                change21 ~~ change21
                
                SE_pers4_t1 + SE_pers4_t2 ~ k*1
                SE_pers2_t1 + SE_pers2_t2 ~ f*1
                SE_pers1_t1 + SE_pers1_t2 ~ g*1
                SE_pers5_t1 + SE_pers5_t2 ~ h*1
                SE_pers3_t1 + SE_pers3_t2 ~ i*1
                SE_pers6_t1 + SE_pers6_t2 ~ j*1
                
                T1 ~~ 0*IS_PERS15 + 0*IS_PERS3
                T2 ~~ 0*IS_PERS15 + 0*IS_PERS3
                change21 ~~ 0*IS_PERS15 + 0*IS_PERS3"

SE_PERS_fit0 <- lavaan::sem(SE_PERS_mod0, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(SE_PERS_fit0, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T)  


## 1.2A Preference for ER ####
### SE Domain #### 
SE_mod1a <- "T1 =~ SE_LEAD1 + a*SE_CONV1 + b*SE_PERS1 + c*SE_EXPR1
             T2 =~ SE_LEAD2 + a*SE_CONV2 + b*SE_PERS2 + c*SE_EXPR2
           
           IS_CONV =~ SE_CONV1 + 1*SE_CONV2      # indicator-specific factors
           IS_PERS =~ SE_PERS1 + 1*SE_PERS2
           IS_EXPR =~ SE_EXPR1 + 1*SE_EXPR2
           
           T1 ~ 0*1
           T1 ~ prolific_e + groupER1 + groupSE1 + prefSE
           T1 ~~ T1           # latent factor variance at Time 1
           
           change21 =~ 1*T2    # introduce latent change variable
           T2 ~ 1*T1          # latent regression coefficient (= 1)
           T2 ~~ 0*T2         # latent residuum of T2 (= 0)
           
           change21 ~ T1 + prolific_e + groupER1 + groupSE1 + prefSE     # regress change score on previous variable (slope)
           change21 ~ 1         # latent intercept of change variable
           change21 ~~ change21 #latent change residual variance
           
           SE_LEAD1 ~ k*1       # intercepts of reference variables are fixed to zero at each time point
           SE_LEAD2 ~ k*1
           SE_CONV1 ~ d*1
           SE_CONV2 ~ d*1
           SE_PERS1 ~ e*1
           SE_PERS2 ~ e*1
           SE_EXPR1 ~ f*1
           SE_EXPR2 ~ f*1
           
           T1 ~~ 0*IS_CONV + 0*IS_PERS + 0*IS_EXPR #latent variables are uncorrelated with IS factors
           T2 ~~ 0*IS_CONV + 0*IS_PERS + 0*IS_EXPR
           change21 ~~ 0*IS_CONV + 0*IS_PERS + 0*IS_EXPR"

SE_fit1a <- lavaan::sem(SE_mod1a, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(SE_fit1a, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = TRUE) 

### (1) Leadership skill ####
SE_LEAD_mod1a <- "T1 =~ SE_lead3_t1 + a*SE_lead2_t1 + b*SE_lead1_t1 + c*SE_lead4_t1 + d*SE_lead5_t1 + e*SE_lead6_t1
                  T2 =~ SE_lead3_t2 + a*SE_lead2_t2 + b*SE_lead1_t2 + c*SE_lead4_t2 + d*SE_lead5_t2 + e*SE_lead6_t2
                
                IS_LEAD5 =~ SE_lead5_t1 + 1*SE_lead5_t2
                IS_LEAD4 =~ SE_lead4_t1 + 1*SE_lead4_t2
                
                T1 ~~ T1
                T1 ~ 0*1
                T1 ~ prolific_e + groupER1 + groupSE1 + prefSE
                
                change21 =~ 1*T2
                T2 ~ 1*T1
                T2 ~~ 0*T2
                
                change21 ~ T1 + prolific_e +  groupER1 + groupSE1 + prefSE
                change21 ~ 1
                change21 ~~ change21

                SE_lead3_t1 + SE_lead3_t2 ~ k*1
                SE_lead2_t1 + SE_lead2_t2 ~ f*1
                SE_lead1_t1 + SE_lead1_t2 ~ g*1
                SE_lead4_t1 + SE_lead4_t2 ~ h*1
                SE_lead5_t1 + SE_lead5_t2 ~ i*1
                SE_lead6_t1 + SE_lead6_t2 ~ j*1
                
                T1 ~~ 0*IS_LEAD5 + 0*IS_LEAD4
                T2 ~~ 0*IS_LEAD5 + 0*IS_LEAD4
                change21 ~~ 0*IS_LEAD5 + 0*IS_LEAD4"

SE_LEAD_fit1a <- lavaan::sem(SE_LEAD_mod1a, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(SE_LEAD_fit1a, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) 

### (2) Conversational skill ####
SE_CONV_mod1a <- "T1 =~ SE_conv5_t1 + a*SE_conv2_t1 + b*SE_conv1_t1 + c*SE_conv4_t1 + d*SE_conv3_t1 + e*SE_conv6_t1
                  T2 =~ SE_conv5_t2 + a*SE_conv2_t2 + b*SE_conv1_t2 + c*SE_conv4_t2 + d*SE_conv3_t2 + e*SE_conv6_t2
                
                 IS_CONV6 =~ SE_conv6_t1 + 1*SE_conv6_t2

                 T1 ~ 0*1
                 T1 ~ prolific_e + groupER1 + groupSE1 + prefSE
                 T1 ~~ T1
                
                 change21 =~ T2
                 T2 ~ 1*T1
                 T2 ~~ 0*T2
                
                 change21 ~ 1
                 change21 ~ T1 + prolific_e +  groupER1 + groupSE1 + prefSE
                 change21 ~~ change21
                
                 SE_conv5_t1 + SE_conv5_t2 ~ k*1
                 SE_conv2_t1 + SE_conv2_t2 ~ f*1
                 SE_conv1_t1 + SE_conv1_t2 ~ g*1
                 SE_conv4_t1 + SE_conv4_t2 ~ h*1
                 SE_conv3_t1 + SE_conv3_t2 ~ i*1
                 SE_conv6_t1 + SE_conv6_t2 ~ j*1
                
                 T1 ~~ 0*IS_CONV6
                 T2 ~~ 0*IS_CONV6
                 change21 ~~ 0*IS_CONV6"

SE_CONV_fit1a <- lavaan::sem(SE_CONV_mod1a, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(SE_CONV_fit1a, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T)


### (3) Expressive skill ####
SE_EXPR_mod1a <- "T1 =~ SE_expr3_t1 + a*SE_expr2_t1 + b*SE_expr4_t1 + c*SE_expr5_t1 + d*SE_expr6_t1 + e*SE_expr1_t1
                  T2 =~ SE_expr3_t2 + a*SE_expr2_t2 + b*SE_expr4_t2 + c*SE_expr5_t2 + d*SE_expr6_t2 + e*SE_expr1_t2
                
                IS_EXPR45 =~ SE_expr4_t1 + 1* SE_expr4_t2 + 1*SE_expr5_t1 + 1*SE_expr5_t2
                
                T1 ~ 0*1
                T1 ~ prolific_e + groupER1 + groupSE1 + prefSE
                T1 ~~ T1
                
                change21 =~ 1*T2
                T2 ~ 1*T1
                T2 ~~ 0*T2
                
                change21 ~ 1
                change21 ~ T1 + prolific_e + groupER1 + groupSE1 + prefSE
                change21 ~~ change21
                
                SE_expr3_t1 + SE_expr3_t2 ~ k*1
                SE_expr2_t1 + SE_expr2_t2 ~ f*1
                SE_expr4_t1 + SE_expr4_t2 ~ g*1
                SE_expr5_t1 + SE_expr5_t2 ~ h*1
                SE_expr6_t1 + SE_expr6_t2 ~ i*1
                SE_expr1_t1 + SE_expr1_t2 ~ j*1
                
                T1 ~~ 0*IS_EXPR45
                T2 ~~ 0*IS_EXPR45
                change21 ~~ 0*IS_EXPR45"


SE_EXPR_fit1a <- lavaan::sem(SE_EXPR_mod1a, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(SE_EXPR_fit1a, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) 


### (4) Persuasion skill ####
SE_PERS_mod1a <- "T1 =~ SE_pers4_t1 + a*SE_pers2_t1 + b*SE_pers1_t1 + c*SE_pers5_t1 + d*SE_pers3_t1 + e*SE_pers6_t1
                  T2 =~ SE_pers4_t2 + a*SE_pers2_t2 + b*SE_pers1_t2 + c*SE_pers5_t2 + d*SE_pers3_t2 + e*SE_pers6_t2
                
                IS_PERS15 =~ SE_pers1_t1 + 1*SE_pers1_t2 + 1*SE_pers5_t1 + 1*SE_pers5_t2
                IS_PERS3 =~ SE_pers3_t1 + 1*SE_pers3_t2
                
                T1 ~ 0*1
                T1 ~ prolific_e + groupER1 + groupSE1 + prefSE
                T1 ~~ T1
                
                change21 =~ 1*T2
                T2 ~ 1*T1
                T2 ~~ 0*T2
                
                change21 ~ 1
                change21 ~ T1 + prolific_e + groupER1 + groupSE1 + prefSE
                change21 ~~ change21
                
                SE_pers4_t1 + SE_pers4_t2 ~ k*1
                SE_pers2_t1 + SE_pers2_t2 ~ f*1
                SE_pers1_t1 + SE_pers1_t2 ~ g*1
                SE_pers5_t1 + SE_pers5_t2 ~ h*1
                SE_pers3_t1 + SE_pers3_t2 ~ i*1
                SE_pers6_t1 + SE_pers6_t2 ~ j*1
                
                T1 ~~ 0*IS_PERS15 + 0*IS_PERS3
                T2 ~~ 0*IS_PERS15 + 0*IS_PERS3
                change21 ~~ 0*IS_PERS15 + 0*IS_PERS3"


SE_PERS_fit1a <- lavaan::sem(SE_PERS_mod1a, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(SE_PERS_fit1a, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) 

## 1.2B Preference for SE ####
### SE Domain #### 
SE_mod1b <- "T1 =~ SE_LEAD1 + a*SE_CONV1 + b*SE_PERS1 + c*SE_EXPR1
             T2 =~ SE_LEAD2 + a*SE_CONV2 + b*SE_PERS2 + c*SE_EXPR2
           
           IS_CONV =~ SE_CONV1 + 1*SE_CONV2      # indicator-specific factors
           IS_PERS =~ SE_PERS1 + 1*SE_PERS2
           IS_EXPR =~ SE_EXPR1 + 1*SE_EXPR2
           
           T1 ~ 0*1
           T1 ~ prolific_e + groupER1 + groupSE1 + prefER
           T1 ~~ T1           # latent factor variance at Time 1
           
           change21 =~ 1*T2    # introduce latent change variable
           T2 ~ 1*T1          # latent regression coefficient (= 1)
           T2 ~~ 0*T2         # latent residuum of T2 (= 0)
           
           change21 ~ T1 + prolific_e + groupER1 + groupSE1 + prefER     # regress change score on previous variable (slope)
           change21 ~ 1         # latent intercept of change variable
           change21 ~~ change21 #latent change residual variance
           
           
           SE_LEAD1 ~ k*1       # intercepts of reference variables are fixed to zero at each time point
           SE_LEAD2 ~ k*1
           SE_CONV1 ~ d*1
           SE_CONV2 ~ d*1
           SE_PERS1 ~ e*1
           SE_PERS2 ~ e*1
           SE_EXPR1 ~ f*1
           SE_EXPR2 ~ f*1
           
           T1 ~~ 0*IS_CONV + 0*IS_PERS + 0*IS_EXPR #latent variables are uncorrelated with IS factors
           T2 ~~ 0*IS_CONV + 0*IS_PERS + 0*IS_EXPR
           change21 ~~ 0*IS_CONV + 0*IS_PERS + 0*IS_EXPR"

SE_fit1b <- lavaan::sem(SE_mod1b, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(SE_fit1b, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = TRUE) 

### (1) Leadership skill ####

SE_LEAD_mod1b <- "T1 =~ SE_lead3_t1 + a*SE_lead2_t1 + b*SE_lead1_t1 + c*SE_lead4_t1 + d*SE_lead5_t1 + e*SE_lead6_t1
                  T2 =~ SE_lead3_t2 + a*SE_lead2_t2 + b*SE_lead1_t2 + c*SE_lead4_t2 + d*SE_lead5_t2 + e*SE_lead6_t2
                
                IS_LEAD5 =~ SE_lead5_t1 + 1*SE_lead5_t2
                IS_LEAD4 =~ SE_lead4_t1 + 1*SE_lead4_t2
                
                T1 ~~ T1
                T1 ~ 0*1
                T1 ~ prolific_e + groupER1 + groupSE1 + prefER
                
                change21 =~ 1*T2
                T2 ~ 1*T1
                T2 ~~ 0*T2
                
                change21 ~ T1 + prolific_e +  groupER1 + groupSE1 + prefER
                change21 ~ 1
                change21 ~~ change21

                SE_lead3_t1 + SE_lead3_t2 ~ k*1
                SE_lead2_t1 + SE_lead2_t2 ~ f*1
                SE_lead1_t1 + SE_lead1_t2 ~ g*1
                SE_lead4_t1 + SE_lead4_t2 ~ h*1
                SE_lead5_t1 + SE_lead5_t2 ~ i*1
                SE_lead6_t1 + SE_lead6_t2 ~ j*1
                
                T1 ~~ 0*IS_LEAD5 + 0*IS_LEAD4
                T2 ~~ 0*IS_LEAD5 + 0*IS_LEAD4
                change21 ~~ 0*IS_LEAD5 + 0*IS_LEAD4"

SE_LEAD_fit1b <- lavaan::sem(SE_LEAD_mod1b, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(SE_LEAD_fit1b, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) 

### (2) Conversational skill ####
SE_CONV_mod1b <- "T1 =~ SE_conv5_t1 + a*SE_conv2_t1 + b*SE_conv1_t1 + c*SE_conv4_t1 + d*SE_conv3_t1 + e*SE_conv6_t1
                  T2 =~ SE_conv5_t2 + a*SE_conv2_t2 + b*SE_conv1_t2 + c*SE_conv4_t2 + d*SE_conv3_t2 + e*SE_conv6_t2
                
                 IS_CONV6 =~ SE_conv6_t1 + 1*SE_conv6_t2

                 T1 ~ 0*1
                 T1 ~ prolific_e + groupER1 + groupSE1 + prefER
                 T1 ~~ T1
                
                 change21 =~ T2
                 T2 ~ 1*T1
                 T2 ~~ 0*T2
                
                 change21 ~ 1
                 change21 ~ T1 + prolific_e +  groupER1 + groupSE1 + prefER
                 change21 ~~ change21
                
                 SE_conv5_t1 + SE_conv5_t2 ~ k*1
                 SE_conv2_t1 + SE_conv2_t2 ~ f*1
                 SE_conv1_t1 + SE_conv1_t2 ~ g*1
                 SE_conv4_t1 + SE_conv4_t2 ~ h*1
                 SE_conv3_t1 + SE_conv3_t2 ~ i*1
                 SE_conv6_t1 + SE_conv6_t2 ~ j*1
                
                 T1 ~~ 0*IS_CONV6
                 T2 ~~ 0*IS_CONV6
                 change21 ~~ 0*IS_CONV6"

SE_CONV_fit1b <- lavaan::sem(SE_CONV_mod1b, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(SE_CONV_fit1b, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T)


### (3) Expressive skill ####
SE_EXPR_mod1b <- "T1 =~ SE_expr3_t1 + a*SE_expr2_t1 + b*SE_expr4_t1 + c*SE_expr5_t1 + d*SE_expr6_t1 + e*SE_expr1_t1
                  T2 =~ SE_expr3_t2 + a*SE_expr2_t2 + b*SE_expr4_t2 + c*SE_expr5_t2 + d*SE_expr6_t2 + e*SE_expr1_t2
                
                IS_EXPR45 =~ SE_expr4_t1 + 1* SE_expr4_t2 + 1*SE_expr5_t1 + 1*SE_expr5_t2
                
                T1 ~ 0*1
                T1 ~ prolific_e + groupER1 + groupSE1 + prefER
                T1 ~~ T1
                
                change21 =~ 1*T2
                T2 ~ 1*T1
                T2 ~~ 0*T2
                
                change21 ~ 1
                change21 ~ T1 + prolific_e + groupER1 + groupSE1 + prefER
                change21 ~~ change21
                
                SE_expr3_t1 + SE_expr3_t2 ~ k*1
                SE_expr2_t1 + SE_expr2_t2 ~ f*1
                SE_expr4_t1 + SE_expr4_t2 ~ g*1
                SE_expr5_t1 + SE_expr5_t2 ~ h*1
                SE_expr6_t1 + SE_expr6_t2 ~ i*1
                SE_expr1_t1 + SE_expr1_t2 ~ j*1
                
                T1 ~~ 0*IS_EXPR45
                T2 ~~ 0*IS_EXPR45
                change21 ~~ 0*IS_EXPR45"


SE_EXPR_fit1b <- lavaan::sem(SE_EXPR_mod1b, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(SE_EXPR_fit1b, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) 


### (4) Persuasion skill ####
SE_PERS_mod1b <- "T1 =~ SE_pers4_t1 + a*SE_pers2_t1 + b*SE_pers1_t1 + c*SE_pers5_t1 + d*SE_pers3_t1 + e*SE_pers6_t1
                  T2 =~ SE_pers4_t2 + a*SE_pers2_t2 + b*SE_pers1_t2 + c*SE_pers5_t2 + d*SE_pers3_t2 + e*SE_pers6_t2
                
                IS_PERS15 =~ SE_pers1_t1 + 1*SE_pers1_t2 + 1*SE_pers5_t1 + 1*SE_pers5_t2
                IS_PERS3 =~ SE_pers3_t1 + 1*SE_pers3_t2
                
                T1 ~ 0*1
                T1 ~ prolific_e + groupER1 + groupSE1 + prefER
                T1 ~~ T1
                
                change21 =~ 1*T2
                T2 ~ 1*T1
                T2 ~~ 0*T2
                
                change21 ~ 1
                change21 ~ T1 + prolific_e + groupER1 + groupSE1 + prefER
                change21 ~~ change21
                
                SE_pers4_t1 + SE_pers4_t2 ~ k*1
                SE_pers2_t1 + SE_pers2_t2 ~ f*1
                SE_pers1_t1 + SE_pers1_t2 ~ g*1
                SE_pers5_t1 + SE_pers5_t2 ~ h*1
                SE_pers3_t1 + SE_pers3_t2 ~ i*1
                SE_pers6_t1 + SE_pers6_t2 ~ j*1
                
                T1 ~~ 0*IS_PERS15 + 0*IS_PERS3
                T2 ~~ 0*IS_PERS15 + 0*IS_PERS3
                change21 ~~ 0*IS_PERS15 + 0*IS_PERS3"


SE_PERS_fit1b <- lavaan::sem(SE_PERS_mod1b, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(SE_PERS_fit1b, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) 



# 2 Big Five domains ####
# 2.1 Emotional stability ####
## Models 0 ####
### EST Domain ####

EST_mod0 <- "T1 =~ EST_ANX1 + a*EST_DEPR1 + b*EST_EMO1
             T2 =~ EST_ANX2 + a*EST_DEPR2 + b*EST_EMO2
           
           IS_EMO  =~ EST_EMO1  + 1*EST_EMO2
           IS_DEPR =~ EST_DEPR1 + 1*EST_DEPR2
           
           T1 ~ 0*1
           T1 ~~ T1
           
           change21 =~ 1*T2
           T2 ~ 1*T1
           T2 ~~ 0*T2
           
           change21 ~ T1
           change21 ~ 1
           change21 ~~ change21
           
           EST_ANX1 + EST_ANX2 ~ k*1
           EST_EMO1 + EST_EMO2 ~ e*1
           EST_DEPR1 + EST_DEPR2 ~ f*1
           
           T1 ~~ 0*IS_EMO + 0*IS_DEPR
           T2 ~~ 0*IS_EMO + 0*IS_DEPR
           change21 ~~ 0*IS_EMO + 0*IS_DEPR"

EST_fit0 <- lavaan::sem(EST_mod0, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(EST_fit0, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) 

### (1) Anxiety ####
EST_ANX_mod0 <- "T1 =~ EST_anx4_t1 + a*EST_anx1_t1 + b*EST_anx3_t1 + c*EST_anx2_t1
                 T2 =~ EST_anx4_t2 + a*EST_anx1_t2 + b*EST_anx3_t2 + c*EST_anx2_t2
               
               IS_ANX3 =~ EST_anx3_t1 + 1*EST_anx3_t2
               IS_ANX1 =~ EST_anx1_t1 + 1*EST_anx1_t2
               IS_ANX2 =~ EST_anx2_t1 + 1*EST_anx2_t2
               
               T1 ~ 0*1
               T1 ~~ T1
               
               change21 =~ 1*T2
               T2 ~ 1*T1
               T2 ~~ 0*T2
               
               change21 ~ 1
               change21 ~ T1
               change21 ~~ change21
               
               EST_anx4_t1 + EST_anx4_t2 ~ k*1
               EST_anx1_t1 + EST_anx1_t2 ~ d*1
               EST_anx3_t1 + EST_anx3_t2 ~ e*1
               EST_anx2_t1 + EST_anx2_t2 ~ f*1
               
               T1 ~~ 0*IS_ANX3 + 0*IS_ANX1 + 0*IS_ANX2
               T2 ~~ 0*IS_ANX3 + 0*IS_ANX1 + 0*IS_ANX2
               change21 ~~ 0*IS_ANX3 + 0*IS_ANX1 + 0*IS_ANX2"


EST_ANX_fit0 <- lavaan::sem(EST_ANX_mod0, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(EST_ANX_fit0, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) 

### (2) Depressiveness ####

EST_DEPR_mod0 <- "T1 =~ EST_depr3_t1 + a*EST_depr1_t1 + b*EST_depr2_t1 + c*EST_depr4_t1
                  T2 =~ EST_depr3_t2 + a*EST_depr1_t2 + b*EST_depr2_t2 + c*EST_depr4_t2
                
                IS_DEPR2 =~ EST_depr2_t1 + 1*EST_depr2_t2
                IS_DEPR1 =~ EST_depr1_t1 + 1*EST_depr1_t2
                
                T1 ~ 0*1
                T1 ~~ T1
                
                change21 =~ 1*T2
                T2 ~ 1*T1
                T2 ~~ 0*T2
                
                change21 ~ 1
                change21 ~ T1
                change21 ~~ change21

                EST_depr3_t1 + EST_depr3_t2 ~ k*1
                EST_depr1_t1 + EST_depr1_t2 ~ d*1
                EST_depr2_t1 + EST_depr2_t2 ~ e*1
                EST_depr4_t1 + EST_depr4_t2 ~ f*1
                
                T1 ~~ 0*IS_DEPR2 + 0*IS_DEPR1
                T2 ~~ 0*IS_DEPR2 + 0*IS_DEPR1
                change21 ~~ 0*IS_DEPR2 + 0*IS_DEPR1"


EST_DEPR_fit0 <- lavaan::sem(EST_DEPR_mod0, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(EST_DEPR_fit0, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) 

### (3) Emotional volatility ####
EST_EMO_mod0 <- "T1 =~ EST_emo3_t1 + a*EST_emo1_t1 + b*EST_emo2_t1 + c*EST_emo4_t1
                 T2 =~ EST_emo3_t2 + a*EST_emo1_t2 + b*EST_emo2_t2 + c*EST_emo4_t2
               
               IS_EMO1 =~ EST_emo1_t1 + 1*EST_emo1_t2
               IS_EMO2 =~ EST_emo2_t1 + 1*EST_emo2_t2
               
               T1 ~ 0*1
               T1 ~~ T1
               
               change21 =~ T2
               T2 ~ 1*T1
               T2 ~~ 0*T2
               
               change21 ~ 1
               change21 ~ T1
               change21 ~~ change21
               
               EST_emo3_t1 + EST_emo3_t2 ~ k*1
               EST_emo1_t1 + EST_emo1_t2 ~ d*1
               EST_emo2_t1 + EST_emo2_t2 ~ e*1
               EST_emo4_t1 + EST_emo4_t2 ~ f*1
               
               T1 ~~ 0*IS_EMO1 + 0*IS_EMO2
               T2 ~~ 0*IS_EMO1 + 0*IS_EMO2
               change21 ~~ 0*IS_EMO1 + 0*IS_EMO2"


EST_EMO_fit0 <- lavaan::sem(EST_EMO_mod0, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(EST_EMO_fit0, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) 


## 2.1A Preference for ER ####
### Domain ####
EST_mod1a <- "T1 =~ EST_ANX1 + a*EST_DEPR1 + b*EST_EMO1
              T2 =~ EST_ANX2 + a*EST_DEPR2 + b*EST_EMO2
           
           IS_EMO  =~ EST_EMO1  + 1*EST_EMO2
           IS_DEPR =~ EST_DEPR1 + 1*EST_DEPR2
           
           T1 ~ 0*1
           T1 ~ prolific_e + groupER1 + groupSE1 + prefSE
           T1 ~~ T1
           
           change21 =~ 1*T2
           T2 ~ 1*T1
           T2 ~~ 0*T2
           
           change21 ~ T1 + prolific_e + groupER1 + groupSE1 + prefSE
           change21 ~ 1
           change21 ~~ change21
           
           EST_ANX1 + EST_ANX2 ~ k*1
           EST_EMO1 + EST_EMO2 ~ e*1
           EST_DEPR1 + EST_DEPR2 ~ f*1
           
           T1 ~~ 0*IS_EMO + 0*IS_DEPR
           T2 ~~ 0*IS_EMO + 0*IS_DEPR
           change21 ~~ 0*IS_EMO + 0*IS_DEPR"

EST_fit1a <- lavaan::sem(EST_mod1a, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(EST_fit1a, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) 

### (1) Anxiety ####

EST_ANX_mod1a <- "T1 =~ EST_anx4_t1 + a*EST_anx1_t1 + b*EST_anx3_t1 + c*EST_anx2_t1
                  T2 =~ EST_anx4_t2 + a*EST_anx1_t2 + b*EST_anx3_t2 + c*EST_anx2_t2
               
               IS_ANX3 =~ EST_anx3_t1 + 1*EST_anx3_t2
               IS_ANX1 =~ EST_anx1_t1 + 1*EST_anx1_t2
               IS_ANX2 =~ EST_anx2_t1 + 1*EST_anx2_t2
               
               T1 ~ 0*1
               T1 ~ prolific_e + groupER1 + groupSE1 + prefSE
               T1 ~~ T1
               
               change21 =~ 1*T2
               T2 ~ 1*T1
               T2 ~~ 0*T2
               
               change21 ~ 1
               change21 ~ T1 + prolific_e + groupER1 + groupSE1 + prefSE
               change21 ~~ change21
               
               EST_anx4_t1 + EST_anx4_t2 ~ k*1
               EST_anx1_t1 + EST_anx1_t2 ~ d*1
               EST_anx3_t1 + EST_anx3_t2 ~ e*1
               EST_anx2_t1 + EST_anx2_t2 ~ f*1
               
               T1 ~~ 0*IS_ANX3 + 0*IS_ANX1 + 0*IS_ANX2
               T2 ~~ 0*IS_ANX3 + 0*IS_ANX1 + 0*IS_ANX2
               change21 ~~ 0*IS_ANX3 + 0*IS_ANX1 + 0*IS_ANX2"


EST_ANX_fit1a <- lavaan::sem(EST_ANX_mod1a, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(EST_ANX_fit1a, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) 

### (2) Depressiveness ####

EST_DEPR_mod1a <- "T1 =~ EST_depr3_t1 + a*EST_depr1_t1 + b*EST_depr2_t1 + c*EST_depr4_t1
                   T2 =~ EST_depr3_t2 + a*EST_depr1_t2 + b*EST_depr2_t2 + c*EST_depr4_t2
                
                IS_DEPR2 =~ EST_depr2_t1 + 1*EST_depr2_t2
                IS_DEPR1 =~ EST_depr1_t1 + 1*EST_depr1_t2
                
                T1 ~ 0*1
                T1 ~ prolific_e + groupER1 + groupSE1 + prefSE
                T1 ~~ T1
                
                change21 =~ 1*T2
                T2 ~ 1*T1
                T2 ~~ 0*T2
                
                change21 ~ 1
                change21 ~ T1 + prolific_e + groupER1 + groupSE1 + prefSE
                change21 ~~ change21

                EST_depr3_t1 + EST_depr3_t2 ~ k*1
                EST_depr1_t1 + EST_depr1_t2 ~ d*1
                EST_depr2_t1 + EST_depr2_t2 ~ e*1
                EST_depr4_t1 + EST_depr4_t2 ~ f*1
                
                                
                T1 ~~ 0*IS_DEPR2 + 0*IS_DEPR1
                T2 ~~ 0*IS_DEPR2 + 0*IS_DEPR1
                change21 ~~ 0*IS_DEPR2 + 0*IS_DEPR1"


EST_DEPR_fit1a <- lavaan::sem(EST_DEPR_mod1a, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(EST_DEPR_fit1a, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T)

### (3) Emotional volatility ####

EST_EMO_mod1a <- "T1 =~ EST_emo3_t1 + a*EST_emo1_t1 + b*EST_emo2_t1 + c*EST_emo4_t1
                  T2 =~ EST_emo3_t2 + a*EST_emo1_t2 + b*EST_emo2_t2 + c*EST_emo4_t2
               
               IS_EMO1 =~ EST_emo1_t1 + 1*EST_emo1_t2
               IS_EMO2 =~ EST_emo2_t1 + 1*EST_emo2_t2
              
               
               T1 ~ 0*1
               T1 ~ prolific_e + groupER1 + groupSE1 + prefSE
               T1 ~~ T1
               
               change21 =~ T2
               T2 ~ 1*T1
               T2 ~~ 0*T2
               
               change21 ~ 1
               change21 ~ T1 + prolific_e + groupER1 + groupSE1 + prefSE
               change21 ~~ change21
               
               EST_emo3_t1 + EST_emo3_t2 ~ k*1
               EST_emo1_t1 + EST_emo1_t2 ~ d*1
               EST_emo2_t1 + EST_emo2_t2 ~ e*1
               EST_emo4_t1 + EST_emo4_t2 ~ f*1
               
               T1 ~~ 0*IS_EMO1 + 0*IS_EMO2
               T2 ~~ 0*IS_EMO1 + 0*IS_EMO2
               change21 ~~ 0*IS_EMO1 + 0*IS_EMO2"


EST_EMO_fit1a <- lavaan::sem(EST_EMO_mod1a, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(EST_EMO_fit1a, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) 


## 2.1B Preference for SE ####
### Domain ####
EST_mod1b <- "T1 =~ EST_ANX1 + a*EST_DEPR1 + b*EST_EMO1
              T2 =~ EST_ANX2 + a*EST_DEPR2 + b*EST_EMO2
           
           IS_EMO  =~ EST_EMO1  + 1*EST_EMO2
           IS_DEPR =~ EST_DEPR1 + 1*EST_DEPR2
           
           T1 ~ 0*1
           T1 ~ prolific_e + groupER1 + groupSE1 + prefER
           T1 ~~ T1
           
           change21 =~ 1*T2
           T2 ~ 1*T1
           T2 ~~ 0*T2
           
           change21 ~ T1 + prolific_e + groupER1 + groupSE1 + prefER
           change21 ~ 1
           change21 ~~ change21
           
           EST_ANX1 + EST_ANX2 ~ k*1
           EST_EMO1 + EST_EMO2 ~ e*1
           EST_DEPR1 + EST_DEPR2 ~ f*1
           
           T1 ~~ 0*IS_EMO + 0*IS_DEPR
           T2 ~~ 0*IS_EMO + 0*IS_DEPR
           change21 ~~ 0*IS_EMO + 0*IS_DEPR"

EST_fit1b <- lavaan::sem(EST_mod1b, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(EST_fit1b, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) 

### (1) Anxiety ####

EST_ANX_mod1b <- "T1 =~ EST_anx4_t1 + a*EST_anx1_t1 + b*EST_anx3_t1 + c*EST_anx2_t1
                  T2 =~ EST_anx4_t2 + a*EST_anx1_t2 + b*EST_anx3_t2 + c*EST_anx2_t2
               
               IS_ANX3 =~ EST_anx3_t1 + 1*EST_anx3_t2
               IS_ANX1 =~ EST_anx1_t1 + 1*EST_anx1_t2
               IS_ANX2 =~ EST_anx2_t1 + 1*EST_anx2_t2
               
               T1 ~ 0*1
               T1 ~ prolific_e + groupER1 + groupSE1 + prefER
               T1 ~~ T1
               
               change21 =~ 1*T2
               T2 ~ 1*T1
               T2 ~~ 0*T2
               
               change21 ~ 1
               change21 ~ T1 + prolific_e + groupER1 + groupSE1 + prefER
               change21 ~~ change21
               
               EST_anx4_t1 + EST_anx4_t2 ~ k*1
               EST_anx1_t1 + EST_anx1_t2 ~ d*1
               EST_anx3_t1 + EST_anx3_t2 ~ e*1
               EST_anx2_t1 + EST_anx2_t2 ~ f*1
               
               T1 ~~ 0*IS_ANX3 + 0*IS_ANX1 + 0*IS_ANX2
               T2 ~~ 0*IS_ANX3 + 0*IS_ANX1 + 0*IS_ANX2
               change21 ~~ 0*IS_ANX3 + 0*IS_ANX1 + 0*IS_ANX2"


EST_ANX_fit1b <- lavaan::sem(EST_ANX_mod1b, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(EST_ANX_fit1b, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) 

### (2) Depressiveness ####

EST_DEPR_mod1b <- "T1 =~ EST_depr3_t1 + a*EST_depr1_t1 + b*EST_depr2_t1 + c*EST_depr4_t1
                   T2 =~ EST_depr3_t2 + a*EST_depr1_t2 + b*EST_depr2_t2 + c*EST_depr4_t2
                
                IS_DEPR2 =~ EST_depr2_t1 + 1*EST_depr2_t2
                IS_DEPR1 =~ EST_depr1_t1 + 1*EST_depr1_t2
                
                T1 ~ 0*1
                T1 ~ prolific_e + groupER1 + groupSE1 + prefER
                T1 ~~ T1
                
                change21 =~ 1*T2
                T2 ~ 1*T1
                T2 ~~ 0*T2
                
                change21 ~ 1
                change21 ~ T1 + prolific_e + groupER1 + groupSE1 + prefER
                change21 ~~ change21

                EST_depr3_t1 + EST_depr3_t2 ~ k*1
                EST_depr1_t1 + EST_depr1_t2 ~ d*1
                EST_depr2_t1 + EST_depr2_t2 ~ e*1
                EST_depr4_t1 + EST_depr4_t2 ~ f*1
                
                T1 ~~ 0*IS_DEPR2 + 0*IS_DEPR1
                T2 ~~ 0*IS_DEPR2 + 0*IS_DEPR1
                change21 ~~ 0*IS_DEPR2 + 0*IS_DEPR1"


EST_DEPR_fit1b <- lavaan::sem(EST_DEPR_mod1b, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(EST_DEPR_fit1b, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T)

### (3) Emotional volatility ####

EST_EMO_mod1b <- "T1 =~ EST_emo3_t1 + a*EST_emo1_t1 + b*EST_emo2_t1 + c*EST_emo4_t1
                  T2 =~ EST_emo3_t2 + a*EST_emo1_t2 + b*EST_emo2_t2 + c*EST_emo4_t2
               
                  IS_EMO1 =~ EST_emo1_t1 + 1*EST_emo1_t2
                  IS_EMO2 =~ EST_emo2_t1 + 1*EST_emo2_t2
               
                  T1 ~ 0*1
                  T1 ~ prolific_e + groupER1 + groupSE1 + prefER
                  T1 ~~ T1
               
                  change21 =~ T2
                  T2 ~ 1*T1
                  T2 ~~ 0*T2
               
                  change21 ~ 1
                  change21 ~ T1 + prolific_e + groupER1 + groupSE1 + prefER
                  change21 ~~ change21
               
                  EST_emo3_t1 + EST_emo3_t2 ~ k*1
                  EST_emo1_t1 + EST_emo1_t2 ~ d*1
                  EST_emo2_t1 + EST_emo2_t2 ~ e*1
                  EST_emo4_t1 + EST_emo4_t2 ~ f*1
               
                  T1 ~~ 0*IS_EMO1 + 0*IS_EMO2
                  T2 ~~ 0*IS_EMO1 + 0*IS_EMO2
                  change21 ~~ 0*IS_EMO1 + 0*IS_EMO2"


EST_EMO_fit1b <- lavaan::sem(EST_EMO_mod1b, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(EST_EMO_fit1b, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) 


# 2.2  Extraversion ####
## Models 0 ####
### Domain ####
EXT_mod0 <- "T1 =~ EX_ENER1 + a*EX_ASS1 + b*EX_SO1
             T2 =~ EX_ENER2 + a*EX_ASS2 + b*EX_SO2
            
            IS_ASS =~ EX_ASS1 + 1*EX_ASS2
            IS_SO  =~ EX_SO1 +  1*EX_SO2
            
            T1 ~ 0*1
            T1 ~~ T1
            
            change21 =~ 1*T2
            T2 ~ 1*T1
            T2 ~~ 0*T2
            
            change21 ~ 1
            change21 ~ T1
            change21 ~~ change21
            
            EX_ENER1 + EX_ENER2 ~ k*1
            EX_ASS1  + EX_ASS2  ~ c*1
            EX_SO1   + EX_SO2   ~ d*1
            
            T1 ~~ 0*IS_ASS + 0*IS_SO
            T2 ~~ 0*IS_ASS + 0*IS_SO
            change21 ~~ 0*IS_ASS + 0*IS_SO"

EXT_fit0 <- lavaan::sem(EXT_mod0, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(EXT_fit0, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T)

### (1) Energy level ####
EXT_ENER_mod0 <- "T1 =~ EX_ener4_t1 + a*EX_ener1_t1 + b*EX_ener2_t1 + c*EX_ener3_t1
                  T2 =~ EX_ener4_t2 + a*EX_ener1_t2 + b*EX_ener2_t2 + c*EX_ener3_t2
                
                  IS_ENER3 =~ EX_ener3_t1 + 1*EX_ener3_t2
                  IS_ENER2 =~ EX_ener2_t1 + 1*EX_ener2_t2
               
                  T1 ~ 0*1
                  T1 ~~ T1
               
               change21 =~ 1*T2
               T2 ~ 1*T1
               T2 ~~ 0*T2
               
               change21 ~ 1
               change21 ~ T1
               change21 ~~ change21
               
               EX_ener4_t1 + EX_ener4_t2 ~ k*1
               EX_ener1_t1 + EX_ener1_t2 ~ d*1
               EX_ener2_t1 + EX_ener2_t2 ~ e*1
               EX_ener3_t1 + EX_ener3_t2 ~ f*1
               
               T1 ~~ 0*IS_ENER3 + 0*IS_ENER2
               T2 ~~ 0*IS_ENER3 + 0*IS_ENER2
               change21 ~~ 0*IS_ENER3 + 0*IS_ENER2"


EXT_ENER_fit0 <- lavaan::sem(EXT_ENER_mod0, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(EXT_ENER_fit0, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) 

### (2) Assertiveness ####

EXT_ASS_mod0 <- "T1 =~ EX_ass2_t1 + a*EX_ass1_t1 + b*EX_ass4_t1 + c*EX_ass3_t1
                 T2 =~ EX_ass2_t2 + a*EX_ass1_t2 + b*EX_ass4_t2 + c*EX_ass3_t2
                
               IS_ASS3 =~ EX_ass3_t1 + 1*EX_ass3_t2
               IS_ASS1 =~ EX_ass1_t1 + 1*EX_ass1_t2
               
               T1 ~ 0*1
               T1 ~~ T1
               
               change21 =~ 1*T2
               T2 ~ 1*T1
               T2 ~~ 0*T2
               
               change21 ~ 1
               change21 ~ T1
               change21 ~~ change21
               
               EX_ass2_t1 + EX_ass2_t2 ~ k*1
               EX_ass1_t1 + EX_ass1_t2 ~ d*1
               EX_ass4_t1 + EX_ass4_t2 ~ e*1
               EX_ass3_t1 + EX_ass3_t2 ~ f*1
               
               T1 ~~ 0*IS_ASS3 + 0*IS_ASS1
               T2 ~~ 0*IS_ASS3 + 0*IS_ASS1
               change21 ~~ 0*IS_ASS3 + 0*IS_ASS1"


EXT_ASS_fit0 <- lavaan::sem(EXT_ASS_mod0, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(EXT_ASS_fit0, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T)

### (3) Sociability ####

EXT_SO_mod0 <- "T1 =~ EX_so1_t1 + a*EX_so2_t1 + b*EX_so3_t1 + c*EX_so4_t1
                T2 =~ EX_so1_t2 + a*EX_so2_t2 + b*EX_so3_t2 + c*EX_so4_t2
              
                IS_SO3 =~ EX_so3_t1 + 1*EX_so3_t2
                IS_SO2 =~ EX_so2_t1 + 1*EX_so2_t2
              
                T1 ~ 0*1
                T1 ~~ T1
              
                change21 =~ 1*T2
                T2 ~ 1*T1
                T2 ~~ 0*T2
              
                change21 ~ 1
                change21 ~ T1
                change21 ~~ change21
              
                EX_so1_t1 + EX_so1_t2 ~ k*1
                EX_so2_t1 + EX_so2_t2 ~ d*1
                EX_so3_t1 + EX_so3_t2 ~ e*1
                EX_so4_t1 + EX_so4_t2 ~ f*1
              
                T1 ~~ 0*IS_SO3 + 0*IS_SO2
                T2 ~~ 0*IS_SO3 + 0*IS_SO2
                change21 ~~ 0*IS_SO3 + 0*IS_SO2"


EXT_SO_fit0 <- lavaan::sem(EXT_SO_mod0, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(EXT_SO_fit0, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) 


## 2.2A Preference for ER ####
### EXT Domain ####
EXT_mod1a <- "T1 =~ EX_ENER1 + a*EX_ASS1 + b*EX_SO1
              T2 =~ EX_ENER2 + a*EX_ASS2 + b*EX_SO2
            
              IS_ASS =~ EX_ASS1 + 1*EX_ASS2
              IS_SO  =~ EX_SO1 +  1*EX_SO2
            
              T1 ~ 0*1
              T1 ~ prolific_e + groupER1 + groupSE1 + prefSE
              T1 ~~ T1
            
              change21 =~ 1*T2
              T2 ~ 1*T1
              T2 ~~ 0*T2
            
              change21 ~ 1
              change21 ~ T1 + prolific_e + groupER1 + groupSE1 + prefSE
              change21 ~~ change21
            
              EX_ENER1 + EX_ENER2 ~ k*1
              EX_ASS1  + EX_ASS2  ~ c*1
              EX_SO1   + EX_SO2   ~ d*1
            
              T1 ~~ 0*IS_ASS + 0*IS_SO
              T2 ~~ 0*IS_ASS + 0*IS_SO
              change21 ~~ 0*IS_ASS + 0*IS_SO"

EXT_fit1a <- lavaan::sem(EXT_mod1a, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(EXT_fit1a, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T)

### (1) Energy level ####
EXT_ENER_mod1a <- "T1 =~ EX_ener4_t1 + a*EX_ener1_t1 + b*EX_ener2_t1 + c*EX_ener3_t1
                   T2 =~ EX_ener4_t2 + a*EX_ener1_t2 + b*EX_ener2_t2 + c*EX_ener3_t2
                
               IS_ENER3 =~ EX_ener3_t1 + 1*EX_ener3_t2
               IS_ENER2 =~ EX_ener2_t1 + 1*EX_ener2_t2
               
               T1 ~ 0*1
               T1 ~ prolific_e + groupER1 + groupSE1 + prefSE
               T1 ~~ T1
               
               change21 =~ 1*T2
               T2 ~ 1*T1
               T2 ~~ 0*T2
               
               change21 ~ 1
               change21 ~ T1 + prolific_e + groupER1 + groupSE1 + prefSE
               change21 ~~ change21
               
               EX_ener4_t1 + EX_ener4_t2 ~ k*1
               EX_ener1_t1 + EX_ener1_t2 ~ d*1
               EX_ener2_t1 + EX_ener2_t2 ~ e*1
               EX_ener3_t1 + EX_ener3_t2 ~ f*1
               
               T1 ~~ 0*IS_ENER3 + 0*IS_ENER2
               T2 ~~ 0*IS_ENER3 + 0*IS_ENER2
               change21 ~~ 0*IS_ENER3 + 0*IS_ENER2"

EXT_ENER_fit1a <- lavaan::sem(EXT_ENER_mod1a, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(EXT_ENER_fit1a, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) 


### (2) Assertiveness ####
EXT_ASS_mod1a <- "T1 =~ EX_ass2_t1 + a*EX_ass1_t1 + b*EX_ass4_t1 + c*EX_ass3_t1
                  T2 =~ EX_ass2_t2 + a*EX_ass1_t2 + b*EX_ass4_t2 + c*EX_ass3_t2
                
                  IS_ASS3 =~ EX_ass3_t1 + 1*EX_ass3_t2
                  IS_ASS1 =~ EX_ass1_t1 + 1*EX_ass1_t2
               
               T1 ~ 0*1
               T1 ~ prolific_e + groupER1 + groupSE1 + prefSE
               T1 ~~ T1
               
               change21 =~ 1*T2
               T2 ~ 1*T1
               T2 ~~ 0*T2
               
               change21 ~ 1
               change21 ~ T1 + prolific_e + groupER1 + groupSE1 + prefSE
               change21 ~~ change21
               
               EX_ass2_t1 + EX_ass2_t2 ~ k*1
               EX_ass1_t1 + EX_ass1_t2 ~ d*1
               EX_ass4_t1 + EX_ass4_t2 ~ e*1
               EX_ass3_t1 + EX_ass3_t2 ~ f*1
               
               T1 ~~ 0*IS_ASS3 + 0*IS_ASS1
               T2 ~~ 0*IS_ASS3 + 0*IS_ASS1
               change21 ~~ 0*IS_ASS3 + 0*IS_ASS1"


EXT_ASS_fit1a <- lavaan::sem(EXT_ASS_mod1a, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(EXT_ASS_fit1a, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T)


### (3) Sociability ####
EXT_SO_mod1a <- "T1 =~ EX_so1_t1 + a*EX_so2_t1 + b*EX_so3_t1 + c*EX_so4_t1
                 T2 =~ EX_so1_t2 + a*EX_so2_t2 + b*EX_so3_t2 + c*EX_so4_t2
              
                 IS_SO3 =~ EX_so3_t1 + 1*EX_so3_t2
                 IS_SO2 =~ EX_so2_t1 + 1*EX_so2_t2
              
                 T1 ~ 0*1
                 T1 ~ prolific_e + groupER1 + groupSE1 + prefSE
                 T1 ~~ T1
              
                 change21 =~ 1*T2
                 T2 ~ 1*T1
                 T2 ~~ 0*T2
              
              change21 ~ 1
              change21 ~ T1 + prolific_e + groupER1 + groupSE1 + prefSE
              change21 ~~ change21
              
              EX_so1_t1 + EX_so1_t2 ~ k*1
              EX_so2_t1 + EX_so2_t2 ~ d*1
              EX_so3_t1 + EX_so3_t2 ~ e*1
              EX_so4_t1 + EX_so4_t2 ~ f*1
              
              T1 ~~ 0*IS_SO3 + 0*IS_SO2
              T2 ~~ 0*IS_SO3 + 0*IS_SO2
              change21 ~~ 0*IS_SO3 + 0*IS_SO2"


EXT_SO_fit1a <- lavaan::sem(EXT_SO_mod1a, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(EXT_SO_fit1a, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) 

## 2.2B Preference for SE ####
### EXT Domain ####
EXT_mod1b <- "T1 =~ EX_ENER1 + a*EX_ASS1 + b*EX_SO1
              T2 =~ EX_ENER2 + a*EX_ASS2 + b*EX_SO2
            
            IS_ASS =~ EX_ASS1 + 1*EX_ASS2
            IS_SO  =~ EX_SO1 +  1*EX_SO2
            
            T1 ~ 0*1
            T1 ~ prolific_e + groupER1 + groupSE1 + prefER
            T1 ~~ T1
            
            change21 =~ 1*T2
            T2 ~ 1*T1
            T2 ~~ 0*T2
            
            change21 ~ 1
            change21 ~ T1 + prolific_e + groupER1 + groupSE1 + prefER
            change21 ~~ change21
            
            EX_ENER1 + EX_ENER2 ~ k*1
            EX_ASS1  + EX_ASS2  ~ c*1
            EX_SO1  + EX_SO2   ~ d*1
            
            T1 ~~ 0*IS_ASS + 0*IS_SO
            T2 ~~ 0*IS_ASS + 0*IS_SO
            change21 ~~ 0*IS_ASS + 0*IS_SO"

EXT_fit1b <- lavaan::sem(EXT_mod1b, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(EXT_fit1b, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T)

### (1) Energy level ####
EXT_ENER_mod1b <- "T1 =~ EX_ener4_t1 + a*EX_ener1_t1 + b*EX_ener2_t1 + c*EX_ener3_t1
                   T2 =~ EX_ener4_t2 + a*EX_ener1_t2 + b*EX_ener2_t2 + c*EX_ener3_t2
                
               IS_ENER3 =~ EX_ener3_t1 + 1*EX_ener3_t2
               IS_ENER2 =~ EX_ener2_t1 + 1*EX_ener2_t2
               
               T1 ~ 0*1
               T1 ~ prolific_e + groupER1 + groupSE1 + prefER
               T1 ~~ T1
               
               change21 =~ 1*T2
               T2 ~ 1*T1
               T2 ~~ 0*T2
               
               change21 ~ 1
               change21 ~ T1 + prolific_e + groupER1 + groupSE1 + prefER
               change21 ~~ change21
               
               EX_ener4_t1 + EX_ener4_t2 ~ k*1
               EX_ener1_t1 + EX_ener1_t2 ~ d*1
               EX_ener2_t1 + EX_ener2_t2 ~ e*1
               EX_ener3_t1 + EX_ener3_t2 ~ f*1
               
               T1 ~~ 0*IS_ENER3 + 0*IS_ENER2
               T2 ~~ 0*IS_ENER3 + 0*IS_ENER2
               change21 ~~ 0*IS_ENER3 + 0*IS_ENER2"

EXT_ENER_fit1b <- lavaan::sem(EXT_ENER_mod1b, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(EXT_ENER_fit1b, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) 


### (2) Assertiveness ####
EXT_ASS_mod1b <- "T1 =~ EX_ass2_t1 + a*EX_ass1_t1 + b*EX_ass4_t1 + c*EX_ass3_t1
                  T2 =~ EX_ass2_t2 + a*EX_ass1_t2 + b*EX_ass4_t2 + c*EX_ass3_t2
                
               IS_ASS3 =~ EX_ass3_t1 + 1*EX_ass3_t2
               IS_ASS1 =~ EX_ass1_t1 + 1*EX_ass1_t2
               
               T1 ~ 0*1
               T1 ~ prolific_e + groupER1 + groupSE1 + prefER
               T1 ~~ T1
               
               change21 =~ 1*T2
               T2 ~ 1*T1
               T2 ~~ 0*T2
               
               change21 ~ 1
               change21 ~ T1 + prolific_e + groupER1 + groupSE1 + prefER
               change21 ~~ change21
               
               EX_ass2_t1 + EX_ass2_t2 ~ k*1
               EX_ass1_t1 + EX_ass1_t2 ~ d*1
               EX_ass4_t1 + EX_ass4_t2 ~ e*1
               EX_ass3_t1 + EX_ass3_t2 ~ f*1
               
               T1 ~~ 0*IS_ASS3 + 0*IS_ASS1
               T2 ~~ 0*IS_ASS3 + 0*IS_ASS1
               change21 ~~ 0*IS_ASS3 + 0*IS_ASS1"


EXT_ASS_fit1b <- lavaan::sem(EXT_ASS_mod1b, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(EXT_ASS_fit1b, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T)


### (3) Sociability ####
EXT_SO_mod1b <- "T1 =~ EX_so1_t1 + a*EX_so2_t1 + b*EX_so3_t1 + c*EX_so4_t1
                 T2 =~ EX_so1_t2 + a*EX_so2_t2 + b*EX_so3_t2 + c*EX_so4_t2
              
              IS_SO3 =~ EX_so3_t1 + 1*EX_so3_t2
              IS_SO2 =~ EX_so2_t1 + 1*EX_so2_t2
              
              T1 ~ 0*1
              T1 ~ prolific_e + groupER1 + groupSE1 + prefER
              T1 ~~ T1
              
              change21 =~ 1*T2
              T2 ~ 1*T1
              T2 ~~ 0*T2
              
              change21 ~ 1
              change21 ~ T1 + prolific_e + groupER1 + groupSE1 + prefER
              change21 ~~ change21
              
              EX_so1_t1 + EX_so1_t2 ~ k*1
              EX_so2_t1 + EX_so2_t2 ~ d*1
              EX_so3_t1 + EX_so3_t2 ~ e*1
              EX_so4_t1 + EX_so4_t2 ~ f*1
              
              T1 ~~ 0*IS_SO3 + 0*IS_SO2
              T2 ~~ 0*IS_SO3 + 0*IS_SO2
              change21 ~~ 0*IS_SO3 + 0*IS_SO2"


EXT_SO_fit1b <- lavaan::sem(EXT_SO_mod1b, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(EXT_SO_fit1b, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) 


# END ####
rm(list = ls())
