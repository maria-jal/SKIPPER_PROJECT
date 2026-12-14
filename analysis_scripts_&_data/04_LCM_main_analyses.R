# Title: SKIPPER - Changes in social engagement and emotional resilience skills following interventions ####
# Script: Latent change models: SEB skills
# Author of the script: Maria Jalynskij


# 0 Preparation ####
## Load packages 
#install.packages("devtools")
#devtools::install_github("kss2k/lavaan::sem", build_vignettes = TRUE)
library(lavaan)


## Load data 
load("data/data.Rda")

# 1 Skills ####
## 1A Emotional resilience skills ####

### Model 0 ####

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
   
   ER_STRE1 ~ i*1       # intercepts of the same indicators are constrained to be equal across time
   ER_STRE2 ~ i*1
   ER_CONF1 ~ e*1      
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
standardizedSolution(ER_fit0, type = "std.lv")


### Model 1 ####
ER_mod1 <-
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
   
   T1 ~ prolific_e + groupER + groupSE
   change21 ~ T1 + prolific_e + groupER + groupSE    # change score regression on previous latent variable with slope coefficient
   change21 ~ 1         # latent intercept
   change21 ~~ change21 # latent change residual variance
   
   ER_STRE1 ~ i*1      
   ER_STRE2 ~ i*1
   ER_CONF1 ~ e*1       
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

ER_fit1 <- lavaan::sem(ER_mod1, data = data, estimator = "MLR",  missing = "fiml")
summary(ER_fit1, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) 
lavaan::standardizedSolution(ER_fit1, type = "std.lv")

### Model 2a: Achievement ####
ER_mod2a <-
  "T1 =~ ER_STRE1 + a*ER_IMPU1 + b*ER_OPTI1 + c*ER_CONF1 + d*ER_ANGM1
   T2 =~ ER_STRE2 + a*ER_IMPU2 + b*ER_OPTI2 + c*ER_CONF2 + d*ER_ANGM2
   M_ACH =~ M_ACH4_t1 + M_ACH2_t1 + M_ACH3_t1 + M_ACH1_t1 + M_ACH5_t1 + M_ACH6_t1
              M_ACH1_t1 ~~ M_ACH2_t1

   IS_OPTI =~ ER_OPTI1 + 1*ER_OPTI2   # indicator-specific (IS) factors
   IS_IMPU =~ ER_IMPU1 + 1*ER_IMPU2
   IS_CONF =~ ER_CONF1 + 1*ER_CONF2
   IS_ANGM =~ ER_ANGM1 + 1*ER_ANGM2
   
   T1 ~~ T1           # latent factor variance at Time 1
   T1 ~ 0*1              # latent factor mean at Time 1
   
   
   change21 =~ 1*T2    # introduce latent change variable (default factor loading: 1)
   T2 ~ 1*T1          # latent regression (coefficient: 1)
   T2 ~~ 0*T2			    # latent residuum of T2 = 0
   
   T1 ~ prolific_e + groupER + groupSE + M_ACH
   change21 ~ T1 + prolific_e + groupER + groupSE + M_ACH   # change score regression on previous latent variable with slope coefficient
   change21 ~ 1         # latent intercept
   change21 ~~ change21 # latent change residual variance
   
   ER_STRE1 ~ i*1       
   ER_STRE2 ~ i*1
   ER_CONF1 ~ e*1      
   ER_CONF2 ~ e*1
   ER_OPTI1 ~ f*1
   ER_OPTI2 ~ f*1
   ER_IMPU1 ~ g*1
   ER_IMPU2 ~ g*1
   ER_ANGM1 ~ h*1
   ER_ANGM2 ~ h*1

   T1 ~~ 0*IS_OPTI + 0*IS_IMPU + 0*IS_CONF + 0*IS_ANGM     # latent variables of change model are uncorrelated with IS factors
   T2 ~~ 0*IS_OPTI + 0*IS_IMPU + 0*IS_CONF + 0*IS_ANGM
   change21 ~~ 0*IS_OPTI + 0*IS_IMPU + 0*IS_CONF + 0*IS_ANGM"


ER_fit2a <- lavaan::sem(ER_mod2a, data = data, estimator = "MLR",  missing = "fiml")
summary(ER_fit2a, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) 
lavaan::standardizedSolution(ER_fit2a, type = "std.lv")


### Model 2b: Fear ####
ER_mod2b <-
  "T1 =~ ER_STRE1 + a*ER_IMPU1 + b*ER_OPTI1 + c*ER_CONF1 + d*ER_ANGM1
   T2 =~ ER_STRE2 + a*ER_IMPU2 + b*ER_OPTI2 + c*ER_CONF2 + d*ER_ANGM2
   M_FEAR =~ M_FEAR1_t1 + M_FEAR2_t1 + M_FEAR3_t1 + M_FEAR4_t1 + M_FEAR5_t1 + M_FEAR6_t1
            M_FEAR3_t1 ~~ M_FEAR5_t1

   IS_OPTI =~ ER_OPTI1 + 1*ER_OPTI2   # indicator-specific (IS) factors
   IS_IMPU =~ ER_IMPU1 + 1*ER_IMPU2
   IS_CONF =~ ER_CONF1 + 1*ER_CONF2
   IS_ANGM =~ ER_ANGM1 + 1*ER_ANGM2
   
   T1 ~~ T1           # latent factor variance at Time 1
   T1 ~ 0*1              # latent factor mean at Time 1
   
   
   change21 =~ 1*T2    # introduce latent change variable (default factor loading: 1)
   T2 ~ 1*T1          # latent regression (coefficient: 1)
   T2 ~~ 0*T2			    # latent residuum of T2 = 0
   
   T1 ~ prolific_e + groupER + groupSE + M_FEAR
   change21 ~ T1 + prolific_e + groupER + groupSE + M_FEAR   # change score regression on previous latent variable with slope coefficient
   change21 ~ 1         # latent intercept
   change21 ~~ change21 # latent change residual variance
   
   ER_STRE1 ~ i*1      
   ER_STRE2 ~ i*1
   ER_CONF1 ~ e*1       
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

ER_fit2b <- lavaan::sem(ER_mod2b, data = data, estimator = "MLR",  missing = "fiml")
summary(ER_fit2b, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) 
lavaan::standardizedSolution(ER_fit2b, type = "std.lv")

#ER Facets ####
## (1) Capacity for optimism ####

### Model 0 ####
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
lavaan::standardizedSolution(ER_OPT_fit0, type = "std.lv")

### Model 1 ####
ER_OPT_mod1 <- "T1 =~ ER_opti5_t1 + a*ER_opti2_t1 + b*ER_opti3_t1 + c*ER_opti4_t1 + d*ER_opti1_t1 + e*ER_opti6_t1
               T2 =~ ER_opti5_t2 + a*ER_opti2_t2 + b*ER_opti3_t2 + c*ER_opti4_t2 + d*ER_opti1_t2 + e*ER_opti6_t2
               
               IS_OPT2 =~ ER_opti2_t1 + 1*ER_opti2_t2
               IS_OPT4 =~ ER_opti4_t1 + 1*ER_opti4_t2
               
               T1 ~~ T1
               T1 ~ 0*1
               T1 ~ prolific_e + groupER + groupSE
               
               change21 =~ 1*T2
               T2 ~ 1*T1
               T2 ~~ 0*T2
               
               change21 ~ T1 + prolific_e + groupER + groupSE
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

ER_OPT_fit1 <- lavaan::sem(ER_OPT_mod1, data = data, estimator = "MLR", missing = "fiml")
summary(ER_OPT_fit1, fit.measures = TRUE, standardized = TRUE, rsq = TRUE, ci = TRUE) 
lavaan::standardizedSolution(ER_OPT_fit1, type = "std.lv")

### Model 2a: Achievement ####
ER_OPT_mod2a <- "T1 =~ ER_opti5_t1 + a*ER_opti2_t1 + b*ER_opti3_t1 + c*ER_opti4_t1 + d*ER_opti1_t1 + e*ER_opti6_t1
               T2 =~ ER_opti5_t2 + a*ER_opti2_t2 + b*ER_opti3_t2 + c*ER_opti4_t2 + d*ER_opti1_t2 + e*ER_opti6_t2
               M_ACH =~ M_ACH4_t1 + M_ACH2_t1 + M_ACH3_t1 + M_ACH1_t1 + M_ACH5_t1 + M_ACH6_t1
               M_ACH1_t1 ~~ M_ACH2_t1
               
               IS_OPT2 =~ ER_opti2_t1 + 1*ER_opti2_t2
               IS_OPT4 =~ ER_opti4_t1 + 1*ER_opti4_t2
               
               T1 ~~ T1
               T1 ~ 0*1
               T1 ~ prolific_e + groupER + groupSE + M_ACH
               
               change21 =~ 1*T2
               T2 ~ 1*T1
               T2 ~~ 0*T2
               
               change21 ~ T1 + prolific_e + groupER + groupSE + M_ACH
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

ER_OPT_fit2a <- lavaan::sem(ER_OPT_mod2a, data = data, estimator = "MLR", missing = "fiml")
summary(ER_OPT_fit2a, fit.measures = TRUE, standardized = TRUE, rsq = TRUE, ci = TRUE)
lavaan::standardizedSolution(ER_OPT_fit2a, type = "std.lv")


### Model 2b: Fear ####
ER_OPT_mod2b <- "T1 =~ ER_opti5_t1 + a*ER_opti2_t1 + b*ER_opti3_t1 + c*ER_opti4_t1 + d*ER_opti1_t1 + e*ER_opti6_t1
               T2 =~ ER_opti5_t2 + a*ER_opti2_t2 + b*ER_opti3_t2 + c*ER_opti4_t2 + d*ER_opti1_t2 + e*ER_opti6_t2
               M_FEAR =~ M_FEAR1_t1 + M_FEAR2_t1 + M_FEAR3_t1 + M_FEAR4_t1 + M_FEAR5_t1 + M_FEAR6_t1
               M_FEAR3_t1 ~~ M_FEAR5_t1
               
               IS_OPT2 =~ ER_opti2_t1 + 1*ER_opti2_t2
               IS_OPT4 =~ ER_opti4_t1 + 1*ER_opti4_t2
               
               T1 ~~ T1
               T1 ~ 0*1
               T1 ~ prolific_e + groupER + groupSE + M_FEAR
               
               change21 =~ 1*T2
               T2 ~ 1*T1
               T2 ~~ 0*T2
               
               change21 ~ T1 + prolific_e + groupER + groupSE + M_FEAR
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

ER_OPT_fit2b <- lavaan::sem(ER_OPT_mod2b, data = data, estimator = "MLR", missing = "fiml")
summary(ER_OPT_fit2b, fit.measures = TRUE, standardized = TRUE, rsq = TRUE, ci = TRUE)
lavaan::standardizedSolution(ER_OPT_fit2b, type = "std.lv")


## (2) Stress regulation ####
### Model 0 ####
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
              
                ER_stre6_t1 + ER_stre6_t2 ~ k*1 
                ER_stre2_t1 + ER_stre2_t2 ~ f*1 
                ER_stre3_t1 + ER_stre3_t2 ~ g*1
                ER_stre4_t1 + ER_stre4_t2 ~ h*1
                ER_stre5_t1 + ER_stre5_t2 ~ i*1
                ER_stre1_t1 + ER_stre1_t2 ~ j*1
                
                T1 ~~ 0*IS_STRE1 + 0*IS_STRE3
                T2 ~~ 0*IS_STRE1 + 0*IS_STRE3
                change21 ~~ 0*IS_STRE1 + 0*IS_STRE3"


ER_STRE_fit0 <- lavaan::sem(ER_STRE_mod0, data = subset(data, subset = !is.na(group)), estimator = "MLR", missing = "fiml", meanstructure = T)
summary(ER_STRE_fit0, fit.measures = TRUE, standardized = TRUE, rsq = TRUE, ci = T) 
lavaan::standardizedSolution(ER_STRE_fit0, type = "std.lv")

### Model 1 ####
ER_STRE_mod1 <- "T1 =~ ER_stre6_t1 + a*ER_stre2_t1 + b*ER_stre3_t1 + c*ER_stre4_t1 + d*ER_stre5_t1 + e*ER_stre1_t1
                 T2 =~ ER_stre6_t2 + a*ER_stre2_t2 + b*ER_stre3_t2 + c*ER_stre4_t2 + d*ER_stre5_t2 + e*ER_stre1_t2
                
                IS_STRE1 =~ ER_stre1_t1 + 1*ER_stre1_t2 # indicator-specific factors
                IS_STRE3 =~ ER_stre3_t1 + 1*ER_stre3_t2
                
                T1 ~~ T1        # latent factor variance at time 1
                T1 ~ 0*1             # latent factor mean at time 1
                T1 ~ prolific_e + groupER + groupSE
                
                change21 =~ 1*T2   # latent change varaible
                T2 ~ 1*T1       # latent regression (= 1)
                T2 ~~ 0*T2      # latent residuum (= 0)
                
                change21 ~ T1 +  prolific_e + groupER + groupSE    # regress change score on previous variable
                change21 ~ 1          # latent intercept 
                change21 ~~ change21  # latent change residual variance
              
                ER_stre6_t1 + ER_stre6_t2 ~ k*1 
                ER_stre2_t1 + ER_stre2_t2 ~ f*1 
                ER_stre3_t1 + ER_stre3_t2 ~ g*1
                ER_stre4_t1 + ER_stre4_t2 ~ h*1
                ER_stre5_t1 + ER_stre5_t2 ~ i*1
                ER_stre1_t1 + ER_stre1_t2 ~ j*1
                
                T1 ~~ 0*IS_STRE1 + 0*IS_STRE3 # latent variables are uncorrelated with IS factors
                T2 ~~ 0*IS_STRE1 + 0*IS_STRE3
                change21 ~~ 0*IS_STRE1 + 0*IS_STRE3"

ER_STRE_fit1 <- lavaan::sem(ER_STRE_mod1, data = data, estimator = "MLR", missing = "fiml", meanstructure = T)
summary(ER_STRE_fit1, fit.measures = TRUE, standardized = TRUE, rsq = TRUE, ci = T)
lavaan::standardizedSolution(ER_STRE_fit1, type = "std.lv")

### Model 2a: Achievement ####
ER_STRE_mod2a <- "T1 =~ ER_stre6_t1 + a*ER_stre2_t1 + b*ER_stre3_t1 + c*ER_stre4_t1 + d*ER_stre5_t1 + e*ER_stre1_t1
                  T2 =~ ER_stre6_t2 + a*ER_stre2_t2 + b*ER_stre3_t2 + c*ER_stre4_t2 + d*ER_stre5_t2 + e*ER_stre1_t2
                  M_ACH =~ M_ACH4_t1 + M_ACH2_t1 + M_ACH3_t1 + M_ACH1_t1 + M_ACH5_t1 + M_ACH6_t1
                           M_ACH1_t1 ~~ M_ACH2_t1
                
                IS_STRE1 =~ ER_stre1_t1 + 1*ER_stre1_t2 # indicator-specific factors
                IS_STRE3 =~ ER_stre3_t1 + 1*ER_stre3_t2
                
                T1 ~~ T1        # latent factor variance at time 1
                T1 ~ 0*1             # latent factor mean at time 1
                T1 ~ prolific_e + groupER + groupSE + M_ACH
                
                change21 =~ 1*T2   # latent change varaible
                T2 ~ 1*T1       # latent regression (= 1)
                T2 ~~ 0*T2      # latent residuum (= 0)
                
                change21 ~ T1 +  prolific_e + groupER + groupSE + M_ACH   # regress change score on previous variable
                change21 ~ 1          # latent intercept 
                change21 ~~ change21  # latent change residual variance
              
                ER_stre6_t1 + ER_stre6_t2 ~ k*1 
                ER_stre2_t1 + ER_stre2_t2 ~ f*1 
                ER_stre3_t1 + ER_stre3_t2 ~ g*1
                ER_stre4_t1 + ER_stre4_t2 ~ h*1
                ER_stre5_t1 + ER_stre5_t2 ~ i*1
                ER_stre1_t1 + ER_stre1_t2 ~ j*1
                
                T1 ~~ 0*IS_STRE1 + 0*IS_STRE3 # latent variables are uncorrelated with IS factors
                T2 ~~ 0*IS_STRE1 + 0*IS_STRE3
                change21 ~~ 0*IS_STRE1 + 0*IS_STRE3"

ER_STRE_fit2a <- lavaan::sem(ER_STRE_mod2a, data = data, estimator = "MLR", missing = "fiml")
summary(ER_STRE_fit2a, fit.measures = TRUE, standardized = TRUE, rsq = TRUE, ci = T)
lavaan::standardizedSolution(ER_STRE_fit2a, type = "std.lv")


### Model 2b: Fear ####
ER_STRE_mod2b <- "T1 =~ ER_stre6_t1 + a*ER_stre2_t1 + b*ER_stre3_t1 + c*ER_stre4_t1 + d*ER_stre5_t1 + e*ER_stre1_t1
                  T2 =~ ER_stre6_t2 + a*ER_stre2_t2 + b*ER_stre3_t2 + c*ER_stre4_t2 + d*ER_stre5_t2 + e*ER_stre1_t2
                  M_FEAR =~ M_FEAR1_t1 + M_FEAR2_t1 + M_FEAR3_t1 + M_FEAR4_t1 + M_FEAR5_t1 + M_FEAR6_t1
                  M_FEAR3_t1 ~~ M_FEAR5_t1
                
                IS_STRE1 =~ ER_stre1_t1 + 1*ER_stre1_t2 # indicator-specific factors
                IS_STRE3 =~ ER_stre3_t1 + 1*ER_stre3_t2
                
                T1 ~~ T1        # latent factor variance at time 1
                T1 ~ 0*1             # latent factor mean at time 1
                T1 ~ prolific_e + groupER + groupSE + M_FEAR
                
                change21 =~ 1*T2   # latent change varaible
                T2 ~ 1*T1       # latent regression (= 1)
                T2 ~~ 0*T2      # latent residuum (= 0)
                
                change21 ~ T1 +  prolific_e + groupER + groupSE + M_FEAR   # regress change score on previous variable
                change21 ~ 1          # latent intercept 
                change21 ~~ change21  # latent change residual variance
              
                ER_stre6_t1 + ER_stre6_t2 ~ k*1 
                ER_stre2_t1 + ER_stre2_t2 ~ f*1
                ER_stre3_t1 + ER_stre3_t2 ~ g*1
                ER_stre4_t1 + ER_stre4_t2 ~ h*1
                ER_stre5_t1 + ER_stre5_t2 ~ i*1
                ER_stre1_t1 + ER_stre1_t2 ~ j*1
                
                T1 ~~ 0*IS_STRE1 + 0*IS_STRE3 # latent variables are uncorrelated with IS factors
                T2 ~~ 0*IS_STRE1 + 0*IS_STRE3
                change21 ~~ 0*IS_STRE1 + 0*IS_STRE3"

ER_STRE_fit2b <- lavaan::sem(ER_STRE_mod2b, data = data, estimator = "MLR", missing = "fiml")
summary(ER_STRE_fit2b, fit.measures = TRUE, standardized = TRUE, rsq = TRUE, ci = T)
lavaan::standardizedSolution(ER_STRE_fit2b, type = "std.lv")


## (3) Anger management ####

### Model 0 ####
ER_ANGM_mod0 <- "T1 =~ ER_angm5_t1 + a*ER_angm2_t1 + b*ER_angm3_t1 + c*ER_angm4_t1 + d*ER_angm1_t1 + e*ER_angm6_t1
                 T2 =~ ER_angm5_t2 + a*ER_angm2_t2 + b*ER_angm3_t2 + c*ER_angm4_t2 + d*ER_angm1_t2 + e*ER_angm6_t2
               
                 IS_ANGM2 =~ ER_angm2_t1 + 1*ER_angm2_t2
               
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
                 ER_angm6_t1 + ER_angm6_t2 ~ j*1

                 T1 ~~ 0* IS_ANGM2
                T2 ~~ 0*IS_ANGM2
                change21 ~~ 0*IS_ANGM2"


ER_ANGM_fit0 <- lavaan::sem(ER_ANGM_mod0, data = subset(data, subset = !is.na(group)), estimator = "MLR", missing = "fiml")
summary(ER_ANGM_fit0, fit.measure = T, standardized = T, rsq = T, ci = T)
lavaan::standardizedSolution(ER_ANGM_fit0, type = "std.lv")

### Model 1 ####
ER_ANGM_mod1 <- "T1 =~ ER_angm5_t1 + a*ER_angm2_t1 + b*ER_angm3_t1 + c*ER_angm4_t1 + d*ER_angm1_t1 + e*ER_angm6_t1
                 T2 =~ ER_angm5_t2 + a*ER_angm2_t2 + b*ER_angm3_t2 + c*ER_angm4_t2 + d*ER_angm1_t2 + e*ER_angm6_t2
                
                IS_ANGM2 =~ ER_angm2_t1 + 1*ER_angm2_t2
                
                T1 ~ 0*1
                T1 ~~ T1
                
                change21 =~ 1*T2 # introduce change factor
                T2 ~ 1*T1     # perfect prediction of T2 from T1
                T2 ~~ 0*T2    # fix residuum at zero
                
                T1 ~ prolific_e + groupER + groupSE
                change21 ~ T1 + prolific_e +  groupER + groupSE 
                change21 ~ 1
                change21 ~~ change21
                
                ER_angm5_t1 + ER_angm5_t2 ~ k*1
                ER_angm2_t1 + ER_angm2_t2 ~ f*1
                ER_angm3_t1 + ER_angm3_t2 ~ g*1
                ER_angm4_t1 + ER_angm4_t2 ~ h*1
                ER_angm1_t1 + ER_angm1_t2 ~ i*1
                ER_angm6_t1 + ER_angm6_t2 ~ j*1
                
                T1 ~~ 0* IS_ANGM2
                T2 ~~ 0*IS_ANGM2
                change21 ~~ 0*IS_ANGM2"

ER_ANGM_fit1 <- lavaan::sem(ER_ANGM_mod1, data = data, estimator = "MLR", missing = "fiml")
summary(ER_ANGM_fit1, fit.measure = T, standardized = T, rsq = T, ci = T)
lavaan::standardizedSolution(ER_ANGM_fit1, type = "std.lv")

### Model 2a: Achievement ####

ER_ANGM_mod2a <- "T1 =~ ER_angm5_t1 + a*ER_angm2_t1 + b*ER_angm3_t1 + c*ER_angm4_t1 + d*ER_angm1_t1 + e*ER_angm6_t1
                  T2 =~ ER_angm5_t2 + a*ER_angm2_t2 + b*ER_angm3_t2 + c*ER_angm4_t2 + d*ER_angm1_t2 + e*ER_angm6_t2
                M_ACH =~ M_ACH4_t1 + M_ACH2_t1 + M_ACH3_t1 + M_ACH1_t1 + M_ACH5_t1 + M_ACH6_t1
                M_ACH1_t1 ~~ M_ACH2_t1
                
                IS_ANGM2 =~ ER_angm2_t1 + 1*ER_angm2_t2
                
                T1 ~ 0*1
                T1 ~~ T1
                
                change21 =~ 1*T2 # introduce change factor
                T2 ~ 1*T1     # perfect prediction of T2 from T1
                T2 ~~ 0*T2    # fix residuum at zero
                
                T1 ~ prolific_e + groupER + groupSE + M_ACH
                change21 ~ T1 + prolific_e +  groupER + groupSE + M_ACH
                change21 ~ 1
                change21 ~~ change21
                
                ER_angm5_t1 + ER_angm5_t2 ~ k*1
                ER_angm2_t1 + ER_angm2_t2 ~ f*1
                ER_angm3_t1 + ER_angm3_t2 ~ g*1
                ER_angm4_t1 + ER_angm4_t2 ~ h*1
                ER_angm1_t1 + ER_angm1_t2 ~ i*1
                ER_angm6_t1 + ER_angm6_t2 ~ j*1
                
                 T1 ~~ 0* IS_ANGM2
                T2 ~~ 0*IS_ANGM2
                change21 ~~ 0*IS_ANGM2"


ER_ANGM_fit2a <- lavaan::sem(ER_ANGM_mod2a, data = data, estimator = "MLR", missing = "fiml")
summary(ER_ANGM_fit2a, fit.measure = T, standardized = T, rsq = T, ci = T)
lavaan::standardizedSolution(ER_ANGM_fit2a, type = "std.lv")

### Model 2b: Fear ####
ER_ANGM_mod2b <- "T1 =~ ER_angm5_t1 + a*ER_angm2_t1 + b*ER_angm3_t1 + c*ER_angm4_t1 + d*ER_angm1_t1 + e*ER_angm6_t1
                  T2 =~ ER_angm5_t2 + a*ER_angm2_t2 + b*ER_angm3_t2 + c*ER_angm4_t2 + d*ER_angm1_t2 + e*ER_angm6_t2
                  M_FEAR =~ M_FEAR1_t1 + M_FEAR2_t1 + M_FEAR3_t1 + M_FEAR4_t1 + M_FEAR5_t1 + M_FEAR6_t1
                  M_FEAR3_t1 ~~ M_FEAR5_t1
                  
                  IS_ANGM2 =~ ER_angm2_t1 + 1*ER_angm2_t2
                
                  T1 ~ 0*1
                  T1 ~~ T1
                
                  change21 =~ 1*T2 # introduce change factor
                  T2 ~ 1*T1     # perfect prediction of T2 from T1
                  T2 ~~ 0*T2    # fix residuum at zero
                
                  T1 ~ prolific_e + groupER + groupSE + M_FEAR
                  change21 ~ T1 + prolific_e +  groupER + groupSE + M_FEAR
                  change21 ~ 1
                  change21 ~~ change21
                
                  ER_angm5_t1 + ER_angm5_t2 ~ k*1
                  ER_angm2_t1 + ER_angm2_t2 ~ f*1
                  ER_angm3_t1 + ER_angm3_t2 ~ g*1
                  ER_angm4_t1 + ER_angm4_t2 ~ h*1
                  ER_angm1_t1 + ER_angm1_t2 ~ i*1
                  ER_angm6_t1 + ER_angm6_t2 ~ j*1
                  
                   T1 ~~ 0* IS_ANGM2
                T2 ~~ 0*IS_ANGM2
                change21 ~~ 0*IS_ANGM2"


ER_ANGM_fit2b <- lavaan::sem(ER_ANGM_mod2b, data = data, estimator = "MLR", missing = "fiml")
summary(ER_ANGM_fit2b, fit.measure = T, standardized = T, rsq = T, ci = T)
lavaan::standardizedSolution(ER_ANGM_fit2b, type = "std.lv")


## (4) Impulse regulation ####

### Model 0 ####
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
lavaan::standardizedSolution(ER_IMPU_fit0, type = "std.lv")

### Model 1 ####
ER_IMPU_mod1 <- "T1 =~ ER_impu6_t1 + a*ER_impu2_t1 + b*ER_impu3_t1 + c*ER_impu4_t1 + d*ER_impu1_t1 + e*ER_impu5_t1
                 T2 =~ ER_impu6_t2 + a*ER_impu2_t2 + b*ER_impu3_t2 + c*ER_impu4_t2 + d*ER_impu1_t2 + e*ER_impu5_t2
                
                 IS_IMPU5 =~ ER_impu5_t1 + 1*ER_impu5_t2 # indicator specific factors
                 IS_IMPU4 =~ ER_impu4_t1 + 1*ER_impu4_t2
                 IS_IMPU3 =~ ER_impu3_t1 + 1*ER_impu3_t2
                
                 T1 ~~ T1
                 T1 ~ 0*1
                 T1 ~ prolific_e + groupER + groupSE
                
                change21 =~ 1*T2
                T2 ~ 1*T1
                T2 ~~ 0*T2
                
                change21 ~ T1 + prolific_e + groupER + groupSE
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

ER_IMPU_fit1 <- lavaan::sem(ER_IMPU_mod1, data = data, estimator = "MLR", missing = "fiml")
summary(ER_IMPU_fit1, fit.measure = T, standardized = T, rsq = T, ci = T) 
lavaan::standardizedSolution(ER_IMPU_fit1, type = "std.lv")

### Model 2a: Achievement ####
ER_IMPU_mod2a <- "T1 =~ ER_impu6_t1 + a*ER_impu2_t1 + b*ER_impu3_t1 + c*ER_impu4_t1 + d*ER_impu1_t1 + e*ER_impu5_t1
                  T2 =~ ER_impu6_t2 + a*ER_impu2_t2 + b*ER_impu3_t2 + c*ER_impu4_t2 + d*ER_impu1_t2 + e*ER_impu5_t2
                  M_ACH =~ M_ACH4_t1 + M_ACH2_t1 + M_ACH3_t1 + M_ACH1_t1 + M_ACH5_t1 + M_ACH6_t1
                  M_ACH1_t1 ~~ M_ACH2_t1
                
                IS_IMPU5 =~ ER_impu5_t1 + 1*ER_impu5_t2 # indicator specific factors
                IS_IMPU4 =~ ER_impu4_t1 + 1*ER_impu4_t2
                IS_IMPU3 =~ ER_impu3_t1 + 1*ER_impu3_t2
                
                T1 ~~ T1
                T1 ~ 0*1
                T1 ~ prolific_e + groupER + groupSE + M_ACH
                
                change21 =~ 1*T2
                T2 ~ 1*T1
                T2 ~~ 0*T2
                
                change21 ~ T1 + prolific_e + groupER + groupSE + M_ACH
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

ER_IMPU_fit2a <- lavaan::sem(ER_IMPU_mod2a, data = data, estimator = "MLR", missing = "fiml")
summary(ER_IMPU_fit2a, fit.measure = T, standardized = T, rsq = T, ci = T) 
lavaan::standardizedSolution(ER_IMPU_fit2a, type = "std.lv")


### Model 2b: Fear ####
ER_IMPU_mod2b <- "T1 =~ ER_impu6_t1 + a*ER_impu2_t1 + b*ER_impu3_t1 + c*ER_impu4_t1 + d*ER_impu1_t1 + e*ER_impu5_t1
                  T2 =~ ER_impu6_t2 + a*ER_impu2_t2 + b*ER_impu3_t2 + c*ER_impu4_t2 + d*ER_impu1_t2 + e*ER_impu5_t2
                  M_FEAR =~ M_FEAR1_t1 + M_FEAR2_t1 + M_FEAR3_t1 + M_FEAR4_t1 + M_FEAR5_t1 + M_FEAR6_t1
                  M_FEAR3_t1 ~~ M_FEAR5_t1
                
                IS_IMPU5 =~ ER_impu5_t1 + 1*ER_impu5_t2 # indicator specific factors
                IS_IMPU4 =~ ER_impu4_t1 + 1*ER_impu4_t2
                IS_IMPU3 =~ ER_impu3_t1 + 1*ER_impu3_t2
                
                T1 ~~ T1
                T1 ~ 0*1
                T1 ~ prolific_e + groupER + groupSE + M_FEAR
                
                change21 =~ 1*T2
                T2 ~ 1*T1
                T2 ~~ 0*T2
                
                change21 ~ T1 + prolific_e + groupER + groupSE + M_FEAR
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

ER_IMPU_fit2b <- lavaan::sem(ER_IMPU_mod2b, data = data, estimator = "MLR", missing = "fiml")
summary(ER_IMPU_fit2b, fit.measure = T, standardized = T, rsq = T, ci = T) 
lavaan::standardizedSolution(ER_IMPU_fit2b, type = "std.lv")

## (5) Confidence regulation ####

### Model 0 ####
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
lavaan::standardizedSolution(ER_CONF_fit0, type = "std.lv")

### Model 1 ####
ER_CONF_mod1 <- "T1 =~ ER_conf1_t1 + a*ER_conf2_t1 + b*ER_conf3_t1 + c*ER_conf4_t1 + d*ER_conf5_t1 + e*ER_conf6_t1
                 T2 =~ ER_conf1_t2 + a*ER_conf2_t2 + b*ER_conf3_t2 + c*ER_conf4_t2 + d*ER_conf5_t2 + e*ER_conf6_t2
                
                IS_CONF4 =~ ER_conf4_t1 + 1*ER_conf4_t2 # indicator-specific factors
                IS_CONF2 =~ ER_conf2_t1 + 1*ER_conf2_t2
                IS_CONF56 =~ ER_conf5_t1 + 1*ER_conf5_t2 + 1*ER_conf6_t1 + 1*ER_conf6_t2
                
                T1 ~~ T1
                T1 ~ 0*1
                T1 ~ prolific_e + groupER + groupSE
                
                change21 =~ 1*T2
                T2 ~ 1*T1
                T2 ~~ 0*T2
                
                change21 ~ T1 + prolific_e + groupER + groupSE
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


ER_CONF_fit1 <- lavaan::sem(ER_CONF_mod1, data = data, estimator = "MLR",  missing = "fiml")
summary(ER_CONF_fit1, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) 
lavaan::standardizedSolution(ER_CONF_fit1, type = "std.lv")

### Model 2a: Achievement ####
ER_CONF_mod2a <- "T1 =~ ER_conf1_t1 + a*ER_conf2_t1 + b*ER_conf3_t1 + c*ER_conf4_t1 + d*ER_conf5_t1 + e*ER_conf6_t1
                T2 =~ ER_conf1_t2 + a*ER_conf2_t2 + b*ER_conf3_t2 + c*ER_conf4_t2 + d*ER_conf5_t2 + e*ER_conf6_t2
                M_ACH =~ M_ACH4_t1 + M_ACH2_t1 + M_ACH3_t1 + M_ACH1_t1 + M_ACH5_t1 + M_ACH6_t1
                M_ACH1_t1 ~~ M_ACH2_t1
                
                IS_CONF4 =~ ER_conf4_t1 + 1*ER_conf4_t2 # indicator-specific factors
                IS_CONF2 =~ ER_conf2_t1 + 1*ER_conf2_t2
                IS_CONF56 =~ ER_conf5_t1 + 1*ER_conf5_t2 + 1*ER_conf6_t1 + 1*ER_conf6_t2
                
                T1 ~~ T1
                T1 ~ 0*1
                T1 ~ prolific_e + groupER + groupSE + M_ACH
                
                change21 =~ 1*T2
                T2 ~ 1*T1
                T2 ~~ 0*T2
                
                change21 ~ T1 + prolific_e + groupER + groupSE + M_ACH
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


ER_CONF_fit2a <- lavaan::sem(ER_CONF_mod2a, data = data, estimator = "MLR",  missing = "fiml")
summary(ER_CONF_fit2a, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T)
lavaan::standardizedSolution(ER_CONF_fit2a, type = "std.lv")


### Model 2b: Fear ####
ER_CONF_mod2b <- "T1 =~ ER_conf1_t1 + a*ER_conf2_t1 + b*ER_conf3_t1 + c*ER_conf4_t1 + d*ER_conf5_t1 + e*ER_conf6_t1
                  T2 =~ ER_conf1_t2 + a*ER_conf2_t2 + b*ER_conf3_t2 + c*ER_conf4_t2 + d*ER_conf5_t2 + e*ER_conf6_t2
                  M_FEAR =~ M_FEAR1_t1 + M_FEAR2_t1 + M_FEAR3_t1 + M_FEAR4_t1 + M_FEAR5_t1 + M_FEAR6_t1
                  M_FEAR3_t1 ~~ M_FEAR5_t1
                
                  IS_CONF4 =~ ER_conf4_t1 + 1*ER_conf4_t2 # indicator-specific factors
                  IS_CONF2 =~ ER_conf2_t1 + 1*ER_conf2_t2
                  IS_CONF56 =~ ER_conf5_t1 + 1*ER_conf5_t2 + 1*ER_conf6_t1 + 1*ER_conf6_t2
                
                  T1 ~~ T1
                  T1 ~ 0*1
                  T1 ~ prolific_e + groupER + groupSE + M_FEAR
                
                  change21 =~ 1*T2
                  T2 ~ 1*T1
                  T2 ~~ 0*T2
                
                  change21 ~ T1 + prolific_e + groupER + groupSE + M_FEAR
                  change21 ~ 1
                  change21 ~~ change21
                  
                  ER_conf1_t1 + ER_conf1_t2 ~ k*1
                  ER_conf2_t1 + ER_conf2_t2 ~ f*1
                  ER_conf3_t1 +  ER_conf3_t2 ~ g*1
                  ER_conf4_t1 + ER_conf4_t2 ~ h*1
                  ER_conf5_t1 + ER_conf5_t2 ~ i*1
                  ER_conf6_t1 + ER_conf6_t2 ~ j*1
                
                  T1 ~~ 0*IS_CONF4 + 0*IS_CONF2 + 0*IS_CONF56
                  T2 ~~ 0*IS_CONF4 + 0*IS_CONF2 + 0*IS_CONF56"


ER_CONF_fit2b <- lavaan::sem(ER_CONF_mod2b, data = data, estimator = "MLR",  missing = "fiml")
summary(ER_CONF_fit2b, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T)
lavaan::standardizedSolution(ER_CONF_fit2b, type = "std.lv")
lavaan::standardizedSolution(ER_CONF_fit2b, type = "std.all")
lavaan::standardizedSolution(ER_CONF_fit2b, type = "std.nox")


## 1B Social engagement skills ####
### Model 0 ####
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
           
           
           SE_LEAD1 ~ g*1       
           SE_LEAD2 ~ g*1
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
standardizedSolution(SE_fit0, type = "std.lv")

### Model 1 ####
SE_mod1 <- "T1 =~ SE_LEAD1 + a*SE_CONV1 + b*SE_PERS1 + c*SE_EXPR1
            T2 =~ SE_LEAD2 + a*SE_CONV2 + b*SE_PERS2 + c*SE_EXPR2
           
           IS_CONV =~ SE_CONV1 + 1*SE_CONV2      # indicator-specific factors
           IS_PERS =~ SE_PERS1 + 1*SE_PERS2
           IS_EXPR =~ SE_EXPR1 + 1*SE_EXPR2
           
           T1 ~ 0*1
           T1 ~ prolific_e + groupER + groupSE
           T1 ~~ T1           # latent factor variance at Time 1
           
           change21 =~ 1*T2    # introduce latent change variable
           T2 ~ 1*T1          # latent regression coefficient (= 1)
           T2 ~~ 0*T2         # latent residuum of T2 (= 0)
           
           change21 ~ T1 + prolific_e + groupER + groupSE      # regress change score on previous variable (slope)
           change21 ~ 1         # latent intercept of change variable
           change21 ~~ change21 #latent change residual variance
           
           
           SE_LEAD2 ~ g*1
           SE_CONV1 ~ d*1
           SE_CONV2 ~ d*1
           SE_PERS1 ~ e*1
           SE_PERS2 ~ e*1
           SE_EXPR1 ~ f*1
           SE_EXPR2 ~ f*1
           
           T1 ~~ 0*IS_CONV + 0*IS_PERS + 0*IS_EXPR #latent variables are uncorrelated with IS factors
           T2 ~~ 0*IS_CONV + 0*IS_PERS + 0*IS_EXPR
           change21 ~~ 0*IS_CONV + 0*IS_PERS + 0*IS_EXPR"

SE_fit1 <- lavaan::sem(SE_mod1, data = data, estimator = "MLR",  missing = "fiml")
summary(SE_fit1, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = TRUE)
standardizedSolution(SE_fit1, type = "std.lv")

### Model 2a: Affiliation ####
SE_mod2a <- "T1 =~ SE_LEAD1 + a*SE_CONV1 + b*SE_PERS1 + c*SE_EXPR1
            T2 =~ SE_LEAD2 + a*SE_CONV2 + b*SE_PERS2 + c*SE_EXPR2
            M_AFF =~ M_AFF1_t1 + M_AFF2_t1 + M_AFF3_t1 + M_AFF4_t1 + M_AFF5_t1 + M_AFF6_t1
           
           IS_CONV =~ SE_CONV1 + 1*SE_CONV2      # indicator-specific factors
           IS_PERS =~ SE_PERS1 + 1*SE_PERS2
           IS_EXPR =~ SE_EXPR1 + 1*SE_EXPR2
           
           T1 ~ 0*1
           T1 ~ prolific_e + groupER + groupSE + M_AFF
           T1 ~~ T1           # latent factor variance at Time 1
           
           change21 =~ 1*T2    # introduce latent change variable
           T2 ~ 1*T1          # latent regression coefficient (= 1)
           T2 ~~ 0*T2         # latent residuum of T2 (= 0)
           
           change21 ~ T1 + prolific_e + groupER + groupSE + M_AFF     # regress change score on previous variable (slope)
           change21 ~ 1         # latent intercept of change variable
           change21 ~~ change21 #latent change residual variance
           
           
           SE_LEAD1 ~ g*1       
           SE_LEAD2 ~ g*1
           SE_CONV1 ~ d*1
           SE_CONV2 ~ d*1
           SE_PERS1 ~ e*1
           SE_PERS2 ~ e*1
           SE_EXPR1 ~ f*1
           SE_EXPR2 ~ f*1
           
           T1 ~~ 0*IS_CONV + 0*IS_PERS + 0*IS_EXPR #latent variables are uncorrelated with IS factors
           T2 ~~ 0*IS_CONV + 0*IS_PERS + 0*IS_EXPR
           change21 ~~ 0*IS_CONV + 0*IS_PERS + 0*IS_EXPR"

SE_fit2a <- lavaan::sem(SE_mod2a, data = data, estimator = "MLR",  missing = "fiml")
summary(SE_fit2a, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = TRUE)
standardizedSolution(SE_fit2a, type = "std.lv")


### Model 2b: Power ####
SE_mod2b <- "T1 =~ SE_LEAD1 + a*SE_CONV1 + b*SE_PERS1 + c*SE_EXPR1
             T2 =~ SE_LEAD2 + a*SE_CONV2 + b*SE_PERS2 + c*SE_EXPR2
             M_PW =~ M_PW1_t1 + M_PW2_t1 + M_PW3_t1 + M_PW4_t1 + M_PW5_t1 + M_PW6_t1
             M_PW3_t1 ~~ M_PW5_t1
           
           IS_CONV =~ SE_CONV1 + 1*SE_CONV2      # indicator-specific factors
           IS_PERS =~ SE_PERS1 + 1*SE_PERS2
           IS_EXPR =~ SE_EXPR1 + 1*SE_EXPR2
           
           T1 ~ 0*1
           T1 ~ prolific_e + groupER + groupSE + M_PW
           T1 ~~ T1           # latent factor variance at Time 1
           
           change21 =~ 1*T2    # introduce latent change variable
           T2 ~ 1*T1          # latent regression coefficient (= 1)
           T2 ~~ 0*T2         # latent residuum of T2 (= 0)
           
           change21 ~ T1 + prolific_e + groupER + groupSE + M_PW     # regress change score on previous variable (slope)
           change21 ~ 1         # latent intercept of change variable
           change21 ~~ change21 #latent change residual variance
           
           
           SE_LEAD1 ~ g*1       
           SE_LEAD2 ~ g*1
           SE_CONV1 ~ d*1
           SE_CONV2 ~ d*1
           SE_PERS1 ~ e*1
           SE_PERS2 ~ e*1
           SE_EXPR1 ~ f*1
           SE_EXPR2 ~ f*1
           
           T1 ~~ 0*IS_CONV + 0*IS_PERS + 0*IS_EXPR #latent variables are uncorrelated with IS factors
           T2 ~~ 0*IS_CONV + 0*IS_PERS + 0*IS_EXPR
           change21 ~~ 0*IS_CONV + 0*IS_PERS + 0*IS_EXPR"

SE_fit2b <- lavaan::sem(SE_mod2b, data = data, estimator = "MLR",  missing = "fiml")
summary(SE_fit2b, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = TRUE) 
standardizedSolution(SE_fit2b, type = "std.lv")


### Model 2c: FEAR ####
SE_mod2c <- "T1 =~ SE_LEAD1 + a*SE_CONV1 + b*SE_PERS1 + c*SE_EXPR1
            T2 =~ SE_LEAD2 + a*SE_CONV2 + b*SE_PERS2 + c*SE_EXPR2
            M_FEAR =~ M_FEAR1_t1 + M_FEAR2_t1 + M_FEAR3_t1 + M_FEAR4_t1 + M_FEAR5_t1 + M_FEAR6_t1
               M_FEAR3_t1 ~~ M_FEAR5_t1
           
           IS_CONV =~ SE_CONV1 + 1*SE_CONV2      # indicator-specific factors
           IS_PERS =~ SE_PERS1 + 1*SE_PERS2
           IS_EXPR =~ SE_EXPR1 + 1*SE_EXPR2
           
           T1 ~ 0*1
           T1 ~ prolific_e + groupER + groupSE + M_FEAR
           T1 ~~ T1           # latent factor variance at Time 1
           
           change21 =~ 1*T2    # introduce latent change variable
           T2 ~ 1*T1          # latent regression coefficient (= 1)
           T2 ~~ 0*T2         # latent residuum of T2 (= 0)
           
           change21 ~ T1 + prolific_e + groupER + groupSE + M_FEAR     # regress change score on previous variable (slope)
           change21 ~ 1         # latent intercept of change variable
           change21 ~~ change21 #latent change residual variance
           
           
           SE_LEAD1 ~ g*1       
           SE_LEAD2 ~ g*1
           SE_CONV1 ~ d*1
           SE_CONV2 ~ d*1
           SE_PERS1 ~ e*1
           SE_PERS2 ~ e*1
           SE_EXPR1 ~ f*1
           SE_EXPR2 ~ f*1
           
           T1 ~~ 0*IS_CONV + 0*IS_PERS + 0*IS_EXPR #latent variables are uncorrelated with IS factors
           T2 ~~ 0*IS_CONV + 0*IS_PERS + 0*IS_EXPR
           change21 ~~ 0*IS_CONV + 0*IS_PERS + 0*IS_EXPR"

SE_fit2c <- lavaan::sem(SE_mod2c, data = data, estimator = "MLR",  missing = "fiml")
summary(SE_fit2c, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = TRUE) 
standardizedSolution(SE_fit2c, type = "std.lv")


# SE Facets ####
## (1) Leadership skill ####
### Model 0 ####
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
lavaan::standardizedSolution(SE_LEAD_fit0, type = "std.lv")


### Model 1 ####
SE_LEAD_mod1 <- "T1 =~ SE_lead3_t1 + a*SE_lead2_t1 + b*SE_lead1_t1 + c*SE_lead4_t1 + d*SE_lead5_t1 + e*SE_lead6_t1
                 T2 =~ SE_lead3_t2 + a*SE_lead2_t2 + b*SE_lead1_t2 + c*SE_lead4_t2 + d*SE_lead5_t2 + e*SE_lead6_t2
                
                 IS_LEAD5 =~ SE_lead5_t1 + 1*SE_lead5_t2
                 IS_LEAD4 =~ SE_lead4_t1 + 1*SE_lead4_t2
                
                T1 ~~ T1
                T1 ~ 0*1
                T1 ~ prolific_e + groupER + groupSE
                
                change21 =~ 1*T2
                T2 ~ 1*T1
                T2 ~~ 0*T2
                
                change21 ~ T1 + prolific_e +  groupER + groupSE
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

SE_LEAD_fit1 <- lavaan::sem(SE_LEAD_mod1, data = data, estimator = "MLR",  missing = "fiml")
summary(SE_LEAD_fit1, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T)
lavaan::standardizedSolution(SE_LEAD_fit1, type = "std.lv")

### Model 2a: Affiliation ####

SE_LEAD_mod2a <- "T1 =~ SE_lead3_t1 + a*SE_lead2_t1 + b*SE_lead1_t1 + c*SE_lead4_t1 + d*SE_lead5_t1 + e*SE_lead6_t1
                  T2 =~ SE_lead3_t2 + a*SE_lead2_t2 + b*SE_lead1_t2 + c*SE_lead4_t2 + d*SE_lead5_t2 + e*SE_lead6_t2
                  M_AFF =~ M_AFF1_t1 + M_AFF2_t1 + M_AFF3_t1 + M_AFF4_t1 + M_AFF5_t1 + M_AFF6_t1
                
                  IS_LEAD5 =~ SE_lead5_t1 + 1*SE_lead5_t2
                  IS_LEAD4 =~ SE_lead4_t1 + 1*SE_lead4_t2
                
                  T1 ~~ T1
                  T1 ~ 0*1
                  T1 ~ prolific_e + groupER + groupSE + M_AFF
                
                  change21 =~ 1*T2
                  T2 ~ 1*T1
                  T2 ~~ 0*T2
                
                  change21 ~ T1 + prolific_e +  groupER + groupSE + M_AFF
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

SE_LEAD_fit2a <- lavaan::sem(SE_LEAD_mod2a, data = data, estimator = "MLR",  missing = "fiml")
summary(SE_LEAD_fit2a, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) 
lavaan::standardizedSolution(SE_LEAD_fit2a, type = "std.lv")


### Model 2b: Power ####
SE_LEAD_mod2b <- "T1 =~ SE_lead3_t1 + a*SE_lead2_t1 + b*SE_lead1_t1 + c*SE_lead4_t1 + d*SE_lead5_t1 + e*SE_lead6_t1
                  T2 =~ SE_lead3_t2 + a*SE_lead2_t2 + b*SE_lead1_t2 + c*SE_lead4_t2 + d*SE_lead5_t2 + e*SE_lead6_t2
                  M_PW =~ M_PW1_t1 + M_PW2_t1 + M_PW3_t1 + M_PW4_t1 + M_PW5_t1 + M_PW6_t1
                  M_PW3_t1 ~~ M_PW5_t1
                
                  IS_LEAD5 =~ SE_lead5_t1 + 1*SE_lead5_t2
                  IS_LEAD4 =~ SE_lead4_t1 + 1*SE_lead4_t2
                
                  T1 ~~ T1
                  T1 ~ 0*1
                  T1 ~ prolific_e + groupER + groupSE + M_PW
                
                  change21 =~ 1*T2
                  T2 ~ 1*T1
                  T2 ~~ 0*T2
                
                  change21 ~ T1 + prolific_e +  groupER + groupSE + M_PW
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

SE_LEAD_fit2b <- lavaan::sem(SE_LEAD_mod2b, data = data, estimator = "MLR",  missing = "fiml")
summary(SE_LEAD_fit2b, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) 
lavaan::standardizedSolution(SE_LEAD_fit2b, type = "std.lv")


### Model 2c: Fear ####
SE_LEAD_mod2c <- "T1 =~ SE_lead3_t1 + a*SE_lead2_t1 + b*SE_lead1_t1 + c*SE_lead4_t1 + d*SE_lead5_t1 + e*SE_lead6_t1
                  T2 =~ SE_lead3_t2 + a*SE_lead2_t2 + b*SE_lead1_t2 + c*SE_lead4_t2 + d*SE_lead5_t2 + e*SE_lead6_t2
                  M_FEAR =~ M_FEAR1_t1 + M_FEAR2_t1 + M_FEAR3_t1 + M_FEAR4_t1 + M_FEAR5_t1 + M_FEAR6_t1
                  M_FEAR3_t1 ~~ M_FEAR5_t1
                
                  IS_LEAD5 =~ SE_lead5_t1 + 1*SE_lead5_t2
                  IS_LEAD4 =~ SE_lead4_t1 + 1*SE_lead4_t2
                
                  T1 ~~ T1
                  T1 ~ 0*1
                  T1 ~ prolific_e + groupER + groupSE + M_FEAR
                
                  change21 =~ 1*T2
                  T2 ~ 1*T1
                  T2 ~~ 0*T2
                
                  change21 ~ T1 + prolific_e +  groupER + groupSE + M_FEAR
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

SE_LEAD_fit2c <- lavaan::sem(SE_LEAD_mod2c, data = data, estimator = "MLR",  missing = "fiml")
summary(SE_LEAD_fit2c, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) 
lavaan::standardizedSolution(SE_LEAD_fit2c, type = "std.lv")

## (2) Conversational skill ####
### Model 0 ####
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
lavaan::standardizedSolution(SE_CONV_fit0, type = "std.lv")

### Model 1 ####
SE_CONV_mod1 <- "T1 =~ SE_conv5_t1 + a*SE_conv2_t1 + b*SE_conv1_t1 + c*SE_conv4_t1 + d*SE_conv3_t1 + e*SE_conv6_t1
                 T2 =~ SE_conv5_t2 + a*SE_conv2_t2 + b*SE_conv1_t2 + c*SE_conv4_t2 + d*SE_conv3_t2 + e*SE_conv6_t2
                
                 IS_CONV6 =~ SE_conv6_t1 + 1*SE_conv6_t2

                 T1 ~ 0*1
                 T1 ~ prolific_e + groupER + groupSE
                 T1 ~~ T1
                
                 change21 =~ T2
                 T2 ~ 1*T1
                 T2 ~~ 0*T2
                
                 change21 ~ 1
                 change21 ~ T1 + prolific_e +  groupER + groupSE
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

SE_CONV_fit1 <- lavaan::sem(SE_CONV_mod1, data = data, estimator = "MLR",  missing = "fiml")
summary(SE_CONV_fit1, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T)
lavaan::standardizedSolution(SE_CONV_fit1, type = "std.lv")

### Model 2a: Affiliation ####
SE_CONV_mod2a <- "T1 =~ SE_conv5_t1 + a*SE_conv2_t1 + b*SE_conv1_t1 + c*SE_conv4_t1 + d*SE_conv3_t1 + e*SE_conv6_t1
                  T2 =~ SE_conv5_t2 + a*SE_conv2_t2 + b*SE_conv1_t2 + c*SE_conv4_t2 + d*SE_conv3_t2 + e*SE_conv6_t2
                  M_AFF =~ M_AFF1_t1 + M_AFF2_t1 + M_AFF3_t1 + M_AFF4_t1 + M_AFF5_t1 + M_AFF6_t1
                
                  IS_CONV6 =~ SE_conv6_t1 + 1*SE_conv6_t2

                  T1 ~ 0*1
                  T1 ~ prolific_e + groupER + groupSE + M_AFF
                  T1 ~~ T1
                
                  change21 =~ T2
                  T2 ~ 1*T1
                  T2 ~~ 0*T2
                
                  change21 ~ 1
                  change21 ~ T1 + prolific_e +  groupER + groupSE + M_AFF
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

SE_CONV_fit2a <- lavaan::sem(SE_CONV_mod2a, data = data, estimator = "MLR",  missing = "fiml")
summary(SE_CONV_fit2a, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T)
lavaan::standardizedSolution(SE_CONV_fit2a, type = "std.lv")

### Model 2b: Power ####
SE_CONV_mod2b <- "T1 =~ SE_conv5_t1 + a*SE_conv2_t1 + b*SE_conv1_t1 + c*SE_conv4_t1 + d*SE_conv3_t1 + e*SE_conv6_t1
                  T2 =~ SE_conv5_t2 + a*SE_conv2_t2 + b*SE_conv1_t2 + c*SE_conv4_t2 + d*SE_conv3_t2 + e*SE_conv6_t2
                  M_PW =~ M_PW1_t1 + M_PW2_t1 + M_PW3_t1 + M_PW4_t1 + M_PW5_t1 + M_PW6_t1
                  M_PW3_t1 ~~ M_PW5_t1
                
                  IS_CONV6 =~ SE_conv6_t1 + 1*SE_conv6_t2

                  T1 ~ 0*1
                  T1 ~ prolific_e + groupER + groupSE + M_PW
                  T1 ~~ T1
                
                  change21 =~ T2
                  T2 ~ 1*T1
                  T2 ~~ 0*T2
                
                  change21 ~ 1
                  change21 ~ T1 + prolific_e +  groupER + groupSE + M_PW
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

SE_CONV_fit2b <- lavaan::sem(SE_CONV_mod2b, data = data, estimator = "MLR",  missing = "fiml")
summary(SE_CONV_fit2b, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T)
lavaan::standardizedSolution(SE_CONV_fit2b, type = "std.lv")

### Model 2c: Fear ####
SE_CONV_mod2c <- "T1 =~ SE_conv5_t1 + a*SE_conv2_t1 + b*SE_conv1_t1 + c*SE_conv4_t1 + d*SE_conv3_t1 + e*SE_conv6_t1
                  T2 =~ SE_conv5_t2 + a*SE_conv2_t2 + b*SE_conv1_t2 + c*SE_conv4_t2 + d*SE_conv3_t2 + e*SE_conv6_t2
                  M_FEAR =~ M_FEAR1_t1 + M_FEAR2_t1 + M_FEAR3_t1 + M_FEAR4_t1 + M_FEAR5_t1 + M_FEAR6_t1
                  M_FEAR3_t1 ~~ M_FEAR5_t1
                
                  IS_CONV6 =~ SE_conv6_t1 + 1*SE_conv6_t2

                  T1 ~ 0*1
                  T1 ~ prolific_e + groupER + groupSE + M_FEAR
                  T1 ~~ T1
                
                  change21 =~ T2
                  T2 ~ 1*T1
                  T2 ~~ 0*T2
                
                  change21 ~ 1
                  change21 ~ T1 + prolific_e +  groupER + groupSE + M_FEAR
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

SE_CONV_fit2c <- lavaan::sem(SE_CONV_mod2c, data = data, estimator = "MLR",  missing = "fiml")
summary(SE_CONV_fit2c, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T)
lavaan::standardizedSolution(SE_CONV_fit2c, type = "std.lv")


## (3) Expressive skill ####
### Model 0 ####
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
lavaan::standardizedSolution(SE_EXPR_fit0, type = "std.lv")

### Model 1 ####
SE_EXPR_mod1 <- "T1 =~ SE_expr3_t1 + a*SE_expr2_t1 + b*SE_expr4_t1 + c*SE_expr5_t1 + d*SE_expr6_t1 + e*SE_expr1_t1
                 T2 =~ SE_expr3_t2 + a*SE_expr2_t2 + b*SE_expr4_t2 + c*SE_expr5_t2 + d*SE_expr6_t2 + e*SE_expr1_t2
                
                 IS_EXPR45 =~ SE_expr4_t1 + 1* SE_expr4_t2 + 1*SE_expr5_t1 + 1*SE_expr5_t2
                
                 T1 ~ 0*1
                 T1 ~ prolific_e + groupER + groupSE
                 T1 ~~ T1
                
                 change21 =~ 1*T2
                 T2 ~ 1*T1
                 T2 ~~ 0*T2
                
                 change21 ~ 1
                 change21 ~ T1 + prolific_e + groupER + groupSE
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


SE_EXPR_fit1 <- lavaan::sem(SE_EXPR_mod1, data = data, estimator = "MLR",  missing = "fiml")
summary(SE_EXPR_fit1, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T)
lavaan::standardizedSolution(SE_EXPR_fit1, type = "std.lv")

### Model 2a: Affiliation ####
SE_EXPR_mod2a <- "T1 =~ SE_expr3_t1 + a*SE_expr2_t1 + b*SE_expr4_t1 + c*SE_expr5_t1 + d*SE_expr6_t1 + e*SE_expr1_t1
                  T2 =~ SE_expr3_t2 + a*SE_expr2_t2 + b*SE_expr4_t2 + c*SE_expr5_t2 + d*SE_expr6_t2 + e*SE_expr1_t2
                  M_AFF =~ M_AFF1_t1 + M_AFF2_t1 + M_AFF3_t1 + M_AFF4_t1 + M_AFF5_t1 + M_AFF6_t1
                
                  IS_EXPR45 =~ SE_expr4_t1 + 1* SE_expr4_t2 + 1*SE_expr5_t1 + 1*SE_expr5_t2
                
                  T1 ~ 0*1
                  T1 ~ prolific_e + groupER + groupSE + M_AFF
                  T1 ~~ T1
                
                  change21 =~ 1*T2
                  T2 ~ 1*T1
                  T2 ~~ 0*T2
                
                  change21 ~ 1
                  change21 ~ T1 + prolific_e + groupER + groupSE + M_AFF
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


SE_EXPR_fit2a <- lavaan::sem(SE_EXPR_mod2a, data = data, estimator = "MLR",  missing = "fiml")
summary(SE_EXPR_fit2a, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) 
lavaan::standardizedSolution(SE_EXPR_fit2a, type = "std.lv")

### Model 2b: Power ####
SE_EXPR_mod2b <- "T1 =~ SE_expr3_t1 + a*SE_expr2_t1 + b*SE_expr4_t1 + c*SE_expr5_t1 + d*SE_expr6_t1 + e*SE_expr1_t1
                  T2 =~ SE_expr3_t2 + a*SE_expr2_t2 + b*SE_expr4_t2 + c*SE_expr5_t2 + d*SE_expr6_t2 + e*SE_expr1_t2
                  M_PW =~ M_PW1_t1 + M_PW2_t1 + M_PW3_t1 + M_PW4_t1 + M_PW5_t1 + M_PW6_t1
                  M_PW3_t1 ~~ M_PW5_t1
                
                  IS_EXPR45 =~ SE_expr4_t1 + 1* SE_expr4_t2 + 1*SE_expr5_t1 + 1*SE_expr5_t2
                
                  T1 ~ 0*1
                  T1 ~ prolific_e + groupER + groupSE + M_PW
                  T1 ~~ T1
                
                  change21 =~ 1*T2
                  T2 ~ 1*T1
                  T2 ~~ 0*T2
                 
                  change21 ~ 1
                  change21 ~ T1 + prolific_e + groupER + groupSE + M_PW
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


SE_EXPR_fit2b <- lavaan::sem(SE_EXPR_mod2b, data = data, estimator = "MLR",  missing = "fiml")
summary(SE_EXPR_fit2b, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) 
lavaan::standardizedSolution(SE_EXPR_fit2b, type = "std.lv")

### Model 2c: Fear ####
SE_EXPR_mod2c <- "T1 =~ SE_expr3_t1 + a*SE_expr2_t1 + b*SE_expr4_t1 + c*SE_expr5_t1 + d*SE_expr6_t1 + e*SE_expr1_t1
                  T2 =~ SE_expr3_t2 + a*SE_expr2_t2 + b*SE_expr4_t2 + c*SE_expr5_t2 + d*SE_expr6_t2 + e*SE_expr1_t2
                  M_FEAR =~ M_FEAR1_t1 + M_FEAR2_t1 + M_FEAR3_t1 + M_FEAR4_t1 + M_FEAR5_t1 + M_FEAR6_t1
                  M_FEAR3_t1 ~~ M_FEAR5_t1
                
                  IS_EXPR45 =~ SE_expr4_t1 + 1* SE_expr4_t2 + 1*SE_expr5_t1 + 1*SE_expr5_t2
                
                  T1 ~ 0*1
                  T1 ~ prolific_e + groupER + groupSE + M_FEAR
                  T1 ~~ T1
                
                  change21 =~ 1*T2
                  T2 ~ 1*T1
                  T2 ~~ 0*T2
                  
                  change21 ~ 1
                  change21 ~ T1 + prolific_e + groupER + groupSE + M_FEAR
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


SE_EXPR_fit2c <- lavaan::sem(SE_EXPR_mod2c, data = data, estimator = "MLR",  missing = "fiml")
summary(SE_EXPR_fit2c, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T)
lavaan::standardizedSolution(SE_EXPR_fit2c, type = "std.lv")


## (4) Persuasion skill ####
### Model 0 ####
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
lavaan::standardizedSolution(SE_PERS_fit0, type = "std.lv")

### Model 1 ####
SE_PERS_mod1 <- "T1 =~ SE_pers4_t1 + a*SE_pers2_t1 + b*SE_pers1_t1 + c*SE_pers5_t1 + d*SE_pers3_t1 + e*SE_pers6_t1
                 T2 =~ SE_pers4_t2 + a*SE_pers2_t2 + b*SE_pers1_t2 + c*SE_pers5_t2 + d*SE_pers3_t2 + e*SE_pers6_t2
                
                 IS_PERS15 =~ SE_pers1_t1 + 1*SE_pers1_t2 + 1*SE_pers5_t1 + 1*SE_pers5_t2
                 IS_PERS3 =~ SE_pers3_t1 + 1*SE_pers3_t2
                
                 T1 ~ 0*1
                 T1 ~ prolific_e + groupER + groupSE
                 T1 ~~ T1
                
                 change21 =~ 1*T2
                 T2 ~ 1*T1
                 T2 ~~ 0*T2
                
                 change21 ~ 1
                 change21 ~ T1 + prolific_e + groupER + groupSE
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


SE_PERS_fit1 <- lavaan::sem(SE_PERS_mod1, data = data, estimator = "MLR",  missing = "fiml")
summary(SE_PERS_fit1, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T)
lavaan::standardizedSolution(SE_PERS_fit1, type = "std.lv")

### Model 2a: Affiliation ####

SE_PERS_mod2a <- "T1 =~ SE_pers4_t1 + a*SE_pers2_t1 + b*SE_pers1_t1 + c*SE_pers5_t1 + d*SE_pers3_t1 + e*SE_pers6_t1
                  T2 =~ SE_pers4_t2 + a*SE_pers2_t2 + b*SE_pers1_t2 + c*SE_pers5_t2 + d*SE_pers3_t2 + e*SE_pers6_t2
                   M_AFF =~ M_AFF1_t1 + M_AFF2_t1 + M_AFF3_t1 + M_AFF4_t1 + M_AFF5_t1 + M_AFF6_t1
                
                  IS_PERS15 =~ SE_pers1_t1 + 1*SE_pers1_t2 + 1*SE_pers5_t1 + 1*SE_pers5_t2
                  IS_PERS3 =~ SE_pers3_t1 + 1*SE_pers3_t2
                
                  T1 ~ 0*1
                  T1 ~ prolific_e + groupER + groupSE + M_AFF
                  T1 ~~ T1
                
                  change21 =~ 1*T2
                  T2 ~ 1*T1
                  T2 ~~ 0*T2
                
                  change21 ~ 1
                  change21 ~ T1 + prolific_e + groupER + groupSE + M_AFF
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


SE_PERS_fit2a <- lavaan::sem(SE_PERS_mod2a, data = data, estimator = "MLR",  missing = "fiml")
summary(SE_PERS_fit2a, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T)
lavaan::standardizedSolution(SE_PERS_fit2a, type = "std.lv")

### Model 2b: Power ####
SE_PERS_mod2b <- "T1 =~ SE_pers4_t1 + a*SE_pers2_t1 + b*SE_pers1_t1 + c*SE_pers5_t1 + d*SE_pers3_t1 + e*SE_pers6_t1
                  T2 =~ SE_pers4_t2 + a*SE_pers2_t2 + b*SE_pers1_t2 + c*SE_pers5_t2 + d*SE_pers3_t2 + e*SE_pers6_t2
                  M_PW =~ M_PW1_t1 + M_PW2_t1 + M_PW3_t1 + M_PW4_t1 + M_PW5_t1 + M_PW6_t1
                  M_PW3_t1 ~~ M_PW5_t1
                
                  IS_PERS15 =~ SE_pers1_t1 + 1*SE_pers1_t2 + 1*SE_pers5_t1 + 1*SE_pers5_t2
                  IS_PERS3 =~ SE_pers3_t1 + 1*SE_pers3_t2
                
                  T1 ~ 0*1
                  T1 ~ prolific_e + groupER + groupSE + M_PW
                  T1 ~~ T1
                
                  change21 =~ 1*T2
                  T2 ~ 1*T1
                  T2 ~~ 0*T2
                  
                  change21 ~ 1
                  change21 ~ T1 + prolific_e + groupER + groupSE + M_PW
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


SE_PERS_fit2b <- lavaan::sem(SE_PERS_mod2b, data = data, estimator = "MLR",  missing = "fiml")
summary(SE_PERS_fit2b, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T)
lavaan::standardizedSolution(SE_PERS_fit2b, type = "std.lv")

### Model 2c: Fear ####
SE_PERS_mod2c <- "T1 =~ SE_pers4_t1 + a*SE_pers2_t1 + b*SE_pers1_t1 + c*SE_pers5_t1 + d*SE_pers3_t1 + e*SE_pers6_t1
                  T2 =~ SE_pers4_t2 + a*SE_pers2_t2 + b*SE_pers1_t2 + c*SE_pers5_t2 + d*SE_pers3_t2 + e*SE_pers6_t2
                  M_FEAR =~ M_FEAR1_t1 + M_FEAR2_t1 + M_FEAR3_t1 + M_FEAR4_t1 + M_FEAR5_t1 + M_FEAR6_t1
                  M_FEAR3_t1 ~~ M_FEAR5_t1
                  
                  IS_PERS15 =~ SE_pers1_t1 + 1*SE_pers1_t2 + 1*SE_pers5_t1 + 1*SE_pers5_t2
                  IS_PERS3 =~ SE_pers3_t1 + 1*SE_pers3_t2
                  
                  T1 ~ 0*1
                  T1 ~ prolific_e + groupER + groupSE + M_FEAR
                  T1 ~~ T1
                  
                  change21 =~ 1*T2
                  T2 ~ 1*T1
                  T2 ~~ 0*T2
                  
                  change21 ~ 1
                  change21 ~ T1 + prolific_e + groupER + groupSE + M_FEAR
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


SE_PERS_fit2c <- lavaan::sem(SE_PERS_mod2c, data = data, estimator = "MLR",  missing = "fiml")
summary(SE_PERS_fit2c, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) 
lavaan::standardizedSolution(SE_PERS_fit2c, type = "std.lv")



# 2 Big Five domains ####
## 2A Emotional stability ####
### Model 0 ####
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
           
           EST_ANX1 + EST_ANX2 ~ c*1
           EST_EMO1 + EST_EMO2 ~ e*1
           EST_DEPR1 + EST_DEPR2 ~ f*1
           
           T1 ~~ 0*IS_EMO + 0*IS_DEPR
           T2 ~~ 0*IS_EMO + 0*IS_DEPR
           change21 ~~ 0*IS_EMO + 0*IS_DEPR"

EST_fit0 <- lavaan::sem(EST_mod0, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(EST_fit0, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) # CFI = 1 , RMSEA = 000 , SRMR = .019

standardizedSolution(EST_fit0, type = "std.lv")


### Model 1 ####
EST_mod1 <- "T1 =~ EST_ANX1 + a*EST_DEPR1 + b*EST_EMO1
           T2 =~ EST_ANX2 + a*EST_DEPR2 + b*EST_EMO2
           
           IS_EMO  =~ EST_EMO1  + 1*EST_EMO2
           IS_DEPR =~ EST_DEPR1 + 1*EST_DEPR2
           
           T1 ~ 0*1
           T1 ~ prolific_e + groupER + groupSE
           T1 ~~ T1
           
           change21 =~ 1*T2
           T2 ~ 1*T1
           T2 ~~ 0*T2
           
           change21 ~ T1 + prolific_e + groupER + groupSE
           change21 ~ 1
           change21 ~~ change21
           
           EST_ANX1 + EST_ANX2 ~ c*1
           EST_EMO1 + EST_EMO2 ~ e*1
           EST_DEPR1 + EST_DEPR2 ~ f*1
           
           T1 ~~ 0*IS_EMO + 0*IS_DEPR
           T2 ~~ 0*IS_EMO + 0*IS_DEPR
           change21 ~~ 0*IS_EMO + 0*IS_DEPR"

EST_fit1 <- lavaan::sem(EST_mod1, data = data, estimator = "MLR",  missing = "fiml")
summary(EST_fit1, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) 
standardizedSolution(EST_fit1, type = "std.lv")

#EST Facets ####
## (1) Anxiety ####
### Model 0 ####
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
               
               EST_anx4_t1 + EST_anx4_t2 ~ g*1
               EST_anx1_t1 + EST_anx1_t2 ~ d*1
               EST_anx3_t1 + EST_anx3_t2 ~ e*1
               EST_anx2_t1 + EST_anx2_t2 ~ f*1
               
               T1 ~~ 0*IS_ANX3 + 0*IS_ANX1 + 0*IS_ANX2
               T2 ~~ 0*IS_ANX3 + 0*IS_ANX1 + 0*IS_ANX2
               change21 ~~ 0*IS_ANX3 + 0*IS_ANX1 + 0*IS_ANX2"


EST_ANX_fit0 <- lavaan::sem(EST_ANX_mod0, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(EST_ANX_fit0, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) 
standardizedSolution(EST_ANX_fit0, type = "std.lv")

### Model 1 ####
EST_ANX_mod1 <- "T1 =~ EST_anx4_t1 + a*EST_anx1_t1 + b*EST_anx3_t1 + c*EST_anx2_t1
               T2 =~ EST_anx4_t2 + a*EST_anx1_t2 + b*EST_anx3_t2 + c*EST_anx2_t2
               
               IS_ANX3 =~ EST_anx3_t1 + 1*EST_anx3_t2
               IS_ANX1 =~ EST_anx1_t1 + 1*EST_anx1_t2
               IS_ANX2 =~ EST_anx2_t1 + 1*EST_anx2_t2
               
               T1 ~ 0*1
               T1 ~ prolific_e + groupER + groupSE
               T1 ~~ T1
               
               change21 =~ 1*T2
               T2 ~ 1*T1
               T2 ~~ 0*T2
               
               change21 ~ 1
               change21 ~ T1 + prolific_e + groupER + groupSE
               change21 ~~ change21
               
               EST_anx4_t1 + EST_anx4_t2 ~ g*1
               EST_anx1_t1 + EST_anx1_t2 ~ d*1
               EST_anx3_t1 + EST_anx3_t2 ~ e*1
               EST_anx2_t1 + EST_anx2_t2 ~ f*1
               
               T1 ~~ 0*IS_ANX3 + 0*IS_ANX1 + 0*IS_ANX2
               T2 ~~ 0*IS_ANX3 + 0*IS_ANX1 + 0*IS_ANX2
               change21 ~~ 0*IS_ANX3 + 0*IS_ANX1 + 0*IS_ANX2"


EST_ANX_fit1 <- lavaan::sem(EST_ANX_mod1, data = data, estimator = "MLR",  missing = "fiml")
summary(EST_ANX_fit1, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) 
standardizedSolution(EST_ANX_fit1, type = "std.lv")

## (2) Depressiveness ####
### Model 0 ####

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

                EST_depr3_t1 + EST_depr3_t2 ~ g*1
                EST_depr1_t1 + EST_depr1_t2 ~ d*1
                EST_depr2_t1 + EST_depr2_t2 ~ e*1
                EST_depr4_t1 + EST_depr4_t2 ~ f*1
                
                                
                T1 ~~ 0*IS_DEPR2 + 0*IS_DEPR1
                T2 ~~ 0*IS_DEPR2 + 0*IS_DEPR1
                change21 ~~ 0*IS_DEPR2 + 0*IS_DEPR1"


EST_DEPR_fit0 <- lavaan::sem(EST_DEPR_mod0, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(EST_DEPR_fit0, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) 
standardizedSolution(EST_DEPR_fit0, type = "std.lv")

### Model 1 ####
EST_DEPR_mod1 <- "T1 =~ EST_depr3_t1 + a*EST_depr1_t1 + b*EST_depr2_t1 + c*EST_depr4_t1
                T2 =~ EST_depr3_t2 + a*EST_depr1_t2 + b*EST_depr2_t2 + c*EST_depr4_t2
                
                IS_DEPR2 =~ EST_depr2_t1 + 1*EST_depr2_t2
                IS_DEPR1 =~ EST_depr1_t1 + 1*EST_depr1_t2
                
                T1 ~ 0*1
                T1 ~ prolific_e + groupER + groupSE
                T1 ~~ T1
                
                change21 =~ 1*T2
                T2 ~ 1*T1
                T2 ~~ 0*T2
                
                change21 ~ 1
                change21 ~ T1 + prolific_e + groupER + groupSE
                change21 ~~ change21

                EST_depr3_t1 + EST_depr3_t2 ~ g*1
                EST_depr1_t1 + EST_depr1_t2 ~ d*1
                EST_depr2_t1 + EST_depr2_t2 ~ e*1
                EST_depr4_t1 + EST_depr4_t2 ~ f*1
                
                                
                T1 ~~ 0*IS_DEPR2 + 0*IS_DEPR1
                T2 ~~ 0*IS_DEPR2 + 0*IS_DEPR1
                change21 ~~ 0*IS_DEPR2 + 0*IS_DEPR1"


EST_DEPR_fit1 <- lavaan::sem(EST_DEPR_mod1, data = data, estimator = "MLR",  missing = "fiml")
summary(EST_DEPR_fit1, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T)
standardizedSolution(EST_DEPR_fit1, type = "std.lv")

## (3) Emotional volatility ####
### Model 0 ####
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
               
               EST_emo3_t1 + EST_emo3_t2 ~ g*1
               EST_emo1_t1 + EST_emo1_t2 ~ d*1
               EST_emo2_t1 + EST_emo2_t2 ~ e*1
               EST_emo4_t1 + EST_emo4_t2 ~ f*1
               
               T1 ~~ 0*IS_EMO1 + 0*IS_EMO2
               T2 ~~ 0*IS_EMO1 + 0*IS_EMO2
               change21 ~~ 0*IS_EMO1 + 0*IS_EMO2"


EST_EMO_fit0 <- lavaan::sem(EST_EMO_mod0, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(EST_EMO_fit0, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) 
standardizedSolution(EST_EMO_fit0, type = "std.lv")


### Model 1 ####
EST_EMO_mod1 <- "T1 =~ EST_emo3_t1 + a*EST_emo1_t1 + b*EST_emo2_t1 + c*EST_emo4_t1
                 T2 =~ EST_emo3_t2 + a*EST_emo1_t2 + b*EST_emo2_t2 + c*EST_emo4_t2
               
               IS_EMO1 =~ EST_emo1_t1 + 1*EST_emo1_t2
               IS_EMO2 =~ EST_emo2_t1 + 1*EST_emo2_t2
               
               
               T1 ~ 0*1
               T1 ~ prolific_e + groupER + groupSE
               T1 ~~ T1
               
               change21 =~ T2
               T2 ~ 1*T1
               T2 ~~ 0*T2
               
               change21 ~ 1
               change21 ~ T1 + prolific_e + groupER + groupSE
               change21 ~~ change21
               
               EST_emo3_t1 + EST_emo3_t2 ~ g*1
               EST_emo1_t1 + EST_emo1_t2 ~ d*1
               EST_emo2_t1 + EST_emo2_t2 ~ e*1
               EST_emo4_t1 + EST_emo4_t2 ~ f*1
               
               T1 ~~ 0*IS_EMO1 + 0*IS_EMO2
               T2 ~~ 0*IS_EMO1 + 0*IS_EMO2
               change21 ~~ 0*IS_EMO1 + 0*IS_EMO2"


EST_EMO_fit1 <- lavaan::sem(EST_EMO_mod1, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(EST_EMO_fit1, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) 
standardizedSolution(EST_EMO_fit1, type = "std.lv")


## 2B Extraversion ####
### Model 0 ####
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
            
            EX_ENER1 + EX_ENER2 ~ e*1
            EX_ASS1  + EX_ASS2  ~ c*1
            EX_SO1   + EX_SO2   ~ d*1
            
            T1 ~~ 0*IS_ASS + 0*IS_SO
            T2 ~~ 0*IS_ASS + 0*IS_SO
            change21 ~~ 0*IS_ASS + 0*IS_SO"

EXT_fit0 <- lavaan::sem(EXT_mod0, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(EXT_fit0, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T)
standardizedSolution(EXT_fit0, type = "std.lv")

### Model 1 ####
EXT_mod1 <- "T1 =~ EX_ENER1 + a*EX_ASS1 + b*EX_SO1
            T2 =~ EX_ENER2 + a*EX_ASS2 + b*EX_SO2
            
            IS_ASS =~ EX_ASS1 + 1*EX_ASS2
            IS_SO  =~ EX_SO1 +  1*EX_SO2
            
            T1 ~ 0*1
            T1 ~ prolific_e + groupER + groupSE
            T1 ~~ T1
            
            change21 =~ 1*T2
            T2 ~ 1*T1
            T2 ~~ 0*T2
            
            change21 ~ 1
            change21 ~ T1 + prolific_e + groupER + groupSE
            change21 ~~ change21
            
            EX_ENER1 + EX_ENER2 ~ e*1
            EX_ASS1  + EX_ASS2  ~ c*1
            EX_SO1   + EX_SO2   ~ d*1
            
            T1 ~~ 0*IS_ASS + 0*IS_SO
            T2 ~~ 0*IS_ASS + 0*IS_SO
            change21 ~~ 0*IS_ASS + 0*IS_SO"

EXT_fit1 <- lavaan::sem(EXT_mod1, data = data, estimator = "MLR",  missing = "fiml")
summary(EXT_fit1, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T)
standardizedSolution(EXT_fit1, type = "std.lv")


# EXT Facets ####
## (1)  Energy level ####
### Model 0 ####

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
               
               EX_ener4_t1 + EX_ener4_t2 ~ g*1
               EX_ener1_t1 + EX_ener1_t2 ~ d*1
               EX_ener2_t1 + EX_ener2_t2 ~ e*1
               EX_ener3_t1 + EX_ener3_t2 ~ f*1
               
               T1 ~~ 0*IS_ENER3 + 0*IS_ENER2
               T2 ~~ 0*IS_ENER3 + 0*IS_ENER2
               change21 ~~ 0*IS_ENER3 + 0*IS_ENER2"


EXT_ENER_fit0 <- lavaan::sem(EXT_ENER_mod0, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(EXT_ENER_fit0, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) 
standardizedSolution(EXT_ENER_fit0, type = "std.lv")


### Model 1 ####
EXT_ENER_mod1 <- "T1 =~ EX_ener4_t1 + a*EX_ener1_t1 + b*EX_ener2_t1 + c*EX_ener3_t1
               T2 =~ EX_ener4_t2 + a*EX_ener1_t2 + b*EX_ener2_t2 + c*EX_ener3_t2
                
               IS_ENER3 =~ EX_ener3_t1 + 1*EX_ener3_t2
               IS_ENER2 =~ EX_ener2_t1 + 1*EX_ener2_t2
               
               T1 ~ 0*1
               T1 ~ prolific_e + groupER + groupSE
               T1 ~~ T1
               
               change21 =~ 1*T2
               T2 ~ 1*T1
               T2 ~~ 0*T2
               
               change21 ~ 1
               change21 ~ T1 + prolific_e + groupER + groupSE
               change21 ~~ change21
               
               EX_ener4_t1 + EX_ener4_t2 ~ g*1
               EX_ener1_t1 + EX_ener1_t2 ~ d*1
               EX_ener2_t1 + EX_ener2_t2 ~ e*1
               EX_ener3_t1 + EX_ener3_t2 ~ f*1
               
               T1 ~~ 0*IS_ENER3 + 0*IS_ENER2
               T2 ~~ 0*IS_ENER3 + 0*IS_ENER2
               change21 ~~ 0*IS_ENER3 + 0*IS_ENER2"


EXT_ENER_fit1 <- lavaan::sem(EXT_ENER_mod1, data = data, estimator = "MLR",  missing = "fiml")
summary(EXT_ENER_fit1, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) 
standardizedSolution(EXT_ENER_fit1, type = "std.lv")

## (2) Assertiveness ####
### Model 0 ####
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
               
               EX_ass2_t1 + EX_ass2_t2 ~ g*1
               EX_ass1_t1 + EX_ass1_t2 ~ d*1
               EX_ass4_t1 + EX_ass4_t2 ~ e*1
               EX_ass3_t1 + EX_ass3_t2 ~ f*1
               
               T1 ~~ 0*IS_ASS3 + 0*IS_ASS1
               T2 ~~ 0*IS_ASS3 + 0*IS_ASS1
               change21 ~~ 0*IS_ASS3 + 0*IS_ASS1"


EXT_ASS_fit0 <- lavaan::sem(EXT_ASS_mod0, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(EXT_ASS_fit0, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T)
standardizedSolution(EXT_ASS_fit0, type = "std.lv")

### Model 1 ####
EXT_ASS_mod1 <- "T1 =~ EX_ass2_t1 + a*EX_ass1_t1 + b*EX_ass4_t1 + c*EX_ass3_t1
               T2 =~ EX_ass2_t2 + a*EX_ass1_t2 + b*EX_ass4_t2 + c*EX_ass3_t2
                
               IS_ASS3 =~ EX_ass3_t1 + 1*EX_ass3_t2
               IS_ASS1 =~ EX_ass1_t1 + 1*EX_ass1_t2
               
               T1 ~ 0*1
               T1 ~ prolific_e + groupER + groupSE
               T1 ~~ T1
               
               change21 =~ 1*T2
               T2 ~ 1*T1
               T2 ~~ 0*T2
               
               change21 ~ 1
               change21 ~ T1 + prolific_e + groupER + groupSE
               change21 ~~ change21
               
               EX_ass2_t1 + EX_ass2_t2 ~ g*1
               EX_ass1_t1 + EX_ass1_t2 ~ d*1
               EX_ass4_t1 + EX_ass4_t2 ~ e*1
               EX_ass3_t1 + EX_ass3_t2 ~ f*1
               
               T1 ~~ 0*IS_ASS3 + 0*IS_ASS1
               T2 ~~ 0*IS_ASS3 + 0*IS_ASS1
               change21 ~~ 0*IS_ASS3 + 0*IS_ASS1"


EXT_ASS_fit1 <- lavaan::sem(EXT_ASS_mod1, data = data, estimator = "MLR",  missing = "fiml")
summary(EXT_ASS_fit1, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T)
standardizedSolution(EXT_ASS_fit1, type = "std.lv")

## (3) Sociability ####
### Model 0 ####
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
              
              EX_so1_t1 + EX_so1_t2 ~ g*1
              EX_so2_t1 + EX_so2_t2 ~ d*1
              EX_so3_t1 + EX_so3_t2 ~ e*1
              EX_so4_t1 + EX_so4_t2 ~ f*1
              
              T1 ~~ 0*IS_SO3 + 0*IS_SO2
              T2 ~~ 0*IS_SO3 + 0*IS_SO2
              change21 ~~ 0*IS_SO3 + 0*IS_SO2"


EXT_SO_fit0 <- lavaan::sem(EXT_SO_mod0, data = subset(data, subset = !is.na(group)), estimator = "MLR",  missing = "fiml")
summary(EXT_SO_fit0, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) 
standardizedSolution(EXT_SO_fit0, type = "std.lv")

### Model 1 #### 
EXT_SO_mod1 <- "T1 =~ EX_so1_t1 + a*EX_so2_t1 + b*EX_so3_t1 + c*EX_so4_t1
              T2 =~ EX_so1_t2 + a*EX_so2_t2 + b*EX_so3_t2 + c*EX_so4_t2
              
              IS_SO3 =~ EX_so3_t1 + 1*EX_so3_t2
              IS_SO2 =~ EX_so2_t1 + 1*EX_so2_t2
              
              T1 ~ 0*1
              T1 ~ prolific_e + groupER + groupSE
              T1 ~~ T1
              
              change21 =~ 1*T2
              T2 ~ 1*T1
              T2 ~~ 0*T2
              
              change21 ~ 1
              change21 ~ T1 + prolific_e + groupER + groupSE
              change21 ~~ change21
              
              EX_so1_t1 + EX_so1_t2 ~ g*1
              EX_so2_t1 + EX_so2_t2 ~ d*1
              EX_so3_t1 + EX_so3_t2 ~ e*1
              EX_so4_t1 + EX_so4_t2 ~ f*1
              
              T1 ~~ 0*IS_SO3 + 0*IS_SO2
              T2 ~~ 0*IS_SO3 + 0*IS_SO2
              change21 ~~ 0*IS_SO3 + 0*IS_SO2"


EXT_SO_fit1 <- lavaan::sem(EXT_SO_mod1, data = data, estimator = "MLR",  missing = "fiml")
summary(EXT_SO_fit1, fit.measures = TRUE, standardized = TRUE, rsq=TRUE, ci = T) 
standardizedSolution(EXT_SO_fit1, type = "std.lv")


# END ####
rm(list = ls())
