# Title: SKIPPER - Main study ####
# Script: Latent state models: Longitudinal measurement invariance of traits and skills
# Author: [removed]

# 0 Load packages and data at T1 and T2####
library(lavaan)
library(dplyr)

load("data/data.Rda")
data$duration <- data$ended_bessi_t2-data$ended_bessi_t1


## Pretests of used data ####
er_items <- c(
  "ER_STRE1", "ER_STRE2",
  "ER_IMPU1", "ER_IMPU2",
  "ER_OPTI1", "ER_OPTI2",
  "ER_CONF1", "ER_CONF2",
  "ER_ANGM1", "ER_ANGM2"
)

# participants with at least one available information
sum(rowSums(!is.na(data[, er_items])) > 0)

# only missing values
sum(rowSums(!is.na(data[, er_items])) == 0)


# Latent state models ####
# 1A Skill domains ####
## Emotional resilience skills ####

### Configural invariance
#ER_mod <- "ER1 =~ ER_OPTI1 + ER_IMPU1 + ER_STRE1 + ER_CONF1 + ER_ANGM1
#           ER2 =~ ER_OPTI2 + ER_IMPU2 + ER_STRE2 + ER_CONF2 + ER_ANGM2"

#ER_conf_fit <- lavaan::sem(ER_mod, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
#summary(ER_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE)
#modificationindices(ER_conf_fit, sort = T)


### Plus 1 indicator specific factor ####
### Configural invariance ##

#ER_mod <- "ER1 =~ ER_STRE1 + ER_IMPU1 + ER_OPTI1 + ER_CONF1 + ER_ANGM1
#           ER2 =~ ER_STRE2 + ER_IMPU2 + ER_OPTI2 + ER_CONF2 + ER_ANGM2
#           IS_CONF =~ ER_CONF1 + 1*ER_CONF2

#           ER1 ~~ 0*IS_CONF
#           ER2 ~~ 0*IS_CONF"

#ER_conf_fit <- lavaan::sem(ER_mod, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
#summary(ER_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 


### Plus 2 indicator specific factors ####
### Configural invariance ##

#ER_mod <- "ER1 =~ ER_STRE1 + ER_IMPU1 + ER_OPTI1 + ER_CONF1 + ER_ANGM1
#           ER2 =~ ER_STRE2 + ER_IMPU2 + ER_OPTI2 + ER_CONF2 + ER_ANGM2
#           IS_CONF =~ ER_CONF1 + 1*ER_CONF2
#           IS_IMPU =~ ER_IMPU1 + 1*ER_IMPU2

#           ER1 ~~ 0*IS_CONF + 0*IS_IMPU
#           ER2 ~~ 0*IS_CONF + 0*IS_IMPU"

#ER_conf_fit <- lavaan::sem(ER_mod, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
#summary(ER_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 


### Plus 3 indicator specific factors ####
### Configural invariance ##

ER_mod <- "ER1 =~ ER_STRE1 + ER_IMPU1 + ER_OPTI1 + ER_CONF1 + ER_ANGM1
           ER2 =~ ER_STRE2 + ER_IMPU2 + ER_OPTI2 + ER_CONF2 + ER_ANGM2
           IS_CONF =~ ER_CONF1 + 1*ER_CONF2
           IS_IMPU =~ ER_IMPU1 + 1*ER_IMPU2
           IS_OPTI =~ ER_OPTI1 + 1*ER_OPTI2
           ER1 ~~ 0*IS_CONF + 0*IS_IMPU + 0*IS_OPTI
           ER2 ~~ 0*IS_CONF + 0*IS_IMPU + 0*IS_OPTI"

ER_conf_fit <- lavaan::sem(ER_mod, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

### Plus 4 indicator specific factors ####
### Configural invariance ###

ER_mod <- "ER1 =~ ER_STRE1 + ER_IMPU1 + ER_OPTI1 + ER_CONF1 + ER_ANGM1
           ER2 =~ ER_STRE2 + ER_IMPU2 + ER_OPTI2 + ER_CONF2 + ER_ANGM2
           IS_OPTI =~ ER_OPTI1 + 1*ER_OPTI2
           IS_IMPU =~ ER_IMPU1 + 1*ER_IMPU2
           IS_CONF =~ ER_CONF1 + 1*ER_CONF2
           IS_ANGM =~ ER_ANGM1 + 1*ER_ANGM2
           ER1 ~~ 0*IS_OPTI + 0*IS_IMPU + 0*IS_CONF + 0*IS_ANGM
           ER2 ~~ 0*IS_OPTI + 0*IS_IMPU + 0*IS_CONF + 0*IS_ANGM"


ER_conf_fit <- lavaan::sem(ER_mod, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 


### Metric invariance ###
ER_mod <- "ER1 =~ ER_STRE1 + a*ER_IMPU1 + b*ER_OPTI1 + c*ER_CONF1 + d*ER_ANGM1
           ER2 =~ ER_STRE2 + a*ER_IMPU2 + b*ER_OPTI2 + c*ER_CONF2 + d*ER_ANGM2
           IS_OPTI =~ ER_OPTI1 + 1*ER_OPTI2
           IS_IMPU =~ ER_IMPU1 + 1*ER_IMPU2
           IS_CONF =~ ER_CONF1 + 1*ER_CONF2
           IS_ANGM =~ ER_ANGM1 + 1*ER_ANGM2
           ER1 ~~ 0*IS_OPTI + 0*IS_IMPU + 0*IS_CONF + 0*IS_ANGM
           ER2 ~~ 0*IS_OPTI + 0*IS_IMPU + 0*IS_CONF + 0*IS_ANGM"


ER_metr_fit <- lavaan::sem(ER_mod, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_metr_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(ER_conf_fit, ER_metr_fit, method = "satorra.bentler.2001") 


### Scalar invariance ###
ER_mod <- "ER1 =~ ER_STRE1 + a*ER_IMPU1 + b*ER_OPTI1 + c*ER_CONF1 + d*ER_ANGM1
           ER2 =~ ER_STRE2 + a*ER_IMPU2 + b*ER_OPTI2 + c*ER_CONF2 + d*ER_ANGM2
           IS_OPTI =~ ER_OPTI1 + 1*ER_OPTI2
           IS_IMPU =~ ER_IMPU1 + 1*ER_IMPU2
           IS_CONF =~ ER_CONF1 + 1*ER_CONF2
           IS_ANGM =~ ER_ANGM1 + 1*ER_ANGM2
           ER1 ~~ 0*IS_OPTI + 0*IS_IMPU + 0*IS_CONF + 0*IS_ANGM
           ER2 ~~ 0*IS_OPTI + 0*IS_IMPU + 0*IS_CONF + 0*IS_ANGM
           ER_STRE1 ~ 0*1
           ER_STRE2 ~ 0*1
           ER_CONF1 ~ e*1
           ER_CONF2 ~ e*1
           ER_OPTI1 ~ f*1
           ER_OPTI2 ~ f*1
           ER_IMPU1 ~ g*1
           ER_IMPU2 ~ g*1
           ER_ANGM1 ~ h*1
           ER_ANGM2 ~ h*1
           ER1 ~ 1
           ER2 ~ 1"

ER_scal_fit <- lavaan::sem(ER_mod, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_scal_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(ER_metr_fit, ER_scal_fit, method = "satorra.bentler.2001") 


## Social engagement skills ####

#SE_mod <- "SE1 =~ SE_LEAD1 + SE_CONV1 + SE_PERS1 + SE_EXPR1
#           SE2 =~ SE_LEAD2 + SE_CONV2 + SE_PERS2 + SE_EXPR2
#           IS_CONV =~ SE_CONV1 + SE_CONV2
#           IS_EXPR =~ SE_EXPR1 + SE_EXPR2
#           SE1 ~~ 0*IS_CONV + 0*IS_EXPR
#           SE2 ~~ 0*IS_CONV + 0*IS_EXPR"
#SE_conf_fit <- lavaan::sem(SE_mod, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T) # covariance matrix is not positive definite
#summary(SE_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 
#modindices(SE_conf_fit, sort = T)


### Plus 3 indicator-specifc factors ####
#### Configural invariance ###

SE_mod <- "SE1 =~ SE_LEAD1 + SE_CONV1 + SE_PERS1 + SE_EXPR1
           SE2 =~ SE_LEAD2 + SE_CONV2 + SE_PERS2 + SE_EXPR2
           IS_CONV =~ SE_CONV1 + 1*SE_CONV2
           IS_EXPR =~ SE_EXPR1 + 1*SE_EXPR2
           IS_PERS =~ SE_PERS1 + 1*SE_PERS2
           SE1 ~~ 0*IS_CONV + 0*IS_EXPR + 0*IS_PERS
           SE2 ~~ 0*IS_CONV + 0*IS_EXPR + 0*IS_PERS"

SE_conf_fit <- lavaan::sem(SE_mod, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 


#### Metric invariance ###
SE_mod <- "SE1 =~ SE_LEAD1 + a*SE_CONV1 + b*SE_PERS1 + c*SE_EXPR1
           SE2 =~ SE_LEAD2 + a*SE_CONV2 + b*SE_PERS2 + c*SE_EXPR2
           IS_CONV =~ SE_CONV1 + 1*SE_CONV2
           IS_EXPR =~ SE_EXPR1 + 1*SE_EXPR2
           IS_PERS =~ SE_PERS1 + 1*SE_PERS2
           SE1 ~~ 0*IS_EXPR + 0*IS_CONV + 0*IS_PERS
           SE2 ~~ 0*IS_EXPR + 0*IS_CONV + 0*IS_PERS"

SE_metr_fit <- lavaan::sem(SE_mod, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_metr_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(SE_conf_fit, SE_metr_fit, method = "satorra.bentler.2001")

#### Scalar invariance ###
SE_mod <- "SE1 =~ SE_LEAD1 + a*SE_CONV1 + b*SE_PERS1 + c*SE_EXPR1
           SE2 =~ SE_LEAD2 + a*SE_CONV2 + b*SE_PERS2 + c*SE_EXPR2
           IS_CONV =~ SE_CONV1 + 1*SE_CONV2
           IS_EXPR =~ SE_EXPR1 + 1*SE_EXPR2
           IS_PERS =~ SE_PERS1 + 1*SE_PERS2
           SE1 ~~ 0*IS_EXPR + 0*IS_CONV + 0*IS_PERS
           SE2 ~~ 0*IS_EXPR + 0*IS_CONV + 0*IS_PERS
           SE_LEAD1 ~ 0*1
           SE_LEAD2 ~ 0*1
           SE_CONV1 ~ d*1
           SE_CONV2 ~ d*1
           SE_PERS1 ~ e*1
           SE_PERS2 ~ e*1
           SE_EXPR1 ~ f*1
           SE_EXPR2 ~ f*1
           SE1 ~ 1
           SE2 ~ 1"

SE_scal_fit <- lavaan::sem(SE_mod, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_scal_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(SE_metr_fit, SE_scal_fit, method = "satorra.bentler.2001")

# 1B Big Five domains ####
## Emotional stability ####
#EST1_mod <- "ES1 =~ EST_ANX1s + a*EST_DEPR1s + a*EST_EMO1s"
#EST1_fit <- lavaan::sem(EST1_mod, data = data, estimator = "MLR",  missing = "fiml")
#summary(EST1_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

#EST2_mod <- "ES2 =~ EST_ANX2s + a*EST_DEPR2s + a*EST_EMO2s"
#EST2_fit <- lavaan::sem(EST2_mod, data = data, estimator = "MLR",  missing = "fiml")
#summary(EST2_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 


#EST_mod <- "ES1 =~ EST_ANX1 + EST_DEPR1 + EST_EMO1
#            ES2 =~ EST_ANX2 + EST_DEPR2 + EST_EMO2"


#EST_conf_fit <- lavaan::sem(EST_mod, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
#lavInspect(EST_conf_fit, "cor.lv") # Correlation between T1 and T2 > 1.00
#summary(EST_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) #
#modificationindices(EST_conf_fit, sort = T)


### Plus 2 indicator specific factors ####
### Configural invariance ###

EST_mod <- "ES1 =~ EST_ANX1 + EST_DEPR1 + EST_EMO1
           ES2 =~ EST_ANX2 + EST_DEPR2 + EST_EMO2
           IS_DEPR =~ EST_DEPR1 + 1*EST_DEPR2
           IS_EMO =~ EST_EMO1 + 1*EST_EMO2
           ES1 ~~ 0*IS_DEPR + 0*IS_EMO
           ES2 ~~ 0*IS_DEPR + 0*IS_EMO"

EST_conf_fit <- lavaan::sem(EST_mod, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(EST_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 


### Metric invariance ###

EST_mod <- "ES1 =~ EST_ANX1 + a*EST_DEPR1 + b*EST_EMO1
           ES2 =~ EST_ANX2 +  a*EST_DEPR2 + b*EST_EMO2
           IS_DEPR =~ EST_DEPR1 + 1*EST_DEPR2
           IS_EMO =~ EST_EMO1 + 1*EST_EMO2
           ES1 ~~ 0*IS_DEPR + 0*IS_EMO
           ES2 ~~ 0*IS_DEPR + 0*IS_EMO"

EST_metr_fit <- lavaan::sem(EST_mod, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(EST_metr_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(EST_conf_fit, EST_metr_fit, method = "satorra.bentler.2001") 

### Scalar invariance ###

EST_mod <- "ES1 =~ EST_ANX1 + a*EST_DEPR1 + b*EST_EMO1
           ES2 =~ EST_ANX2 +  a*EST_DEPR2 + b*EST_EMO2
           IS_DEPR =~ EST_DEPR1 + 1*EST_DEPR2
           IS_EMO =~ EST_EMO1 + 1*EST_EMO2
           ES1 ~~ 0*IS_DEPR + 0*IS_EMO
           ES2 ~~ 0*IS_DEPR + 0*IS_EMO
           EST_ANX1 + EST_ANX2 ~ 0*1
           EST_DEPR1 + EST_DEPR2 ~ e*1
           EST_EMO1 + EST_EMO2 ~ f*1
           ES1 ~ 1
           ES2 ~ 1"

EST_scal_fit <- lavaan::sem(EST_mod, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(EST_scal_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(EST_metr_fit, EST_scal_fit, method = "satorra.bentler.2001")


## Extraversion ####
### COnfigural invariance ###

#EXT1_mod <- "EXT1 =~ EX_ASS1 + a*EX_ENER1 + a*EX_SO1"
#EXT1_fit <- lavaan::sem(EXT1_mod, data = data, estimator = "MLR",  missing = "fiml")
#summary(EXT1_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

#EXT2_mod <- "EXT2 =~ EX_ASS2 + a*EX_ENER2 + a*EX_SO2"
#EXT2_fit <- lavaan::sem(EXT2_mod, data = data, estimator = "MLR",  missing = "fiml")
#summary(EXT2_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

#EXT_mod <- "EXT1 =~ EX_ASS1 + EX_ENER1 + EX_SO1
#            EXT2 =~ EX_ASS2 + EX_ENER2 + EX_SO2"

#EXT_conf_fit <- lavaan::sem(EXT_mod, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
#lavInspect(EXT_conf_fit, "cor.lv")

#summary(EXT_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 
#modificationindices(EXT_conf_fit, sort = T)


### Plus 2 indicator-specifc factors ####
#### Configural invariance ###

EXT_mod <- "EXT1 =~ EX_ENER1 + EX_SO1 + EX_ASS1
            EXT2 =~ EX_ENER2 + EX_SO2 + EX_ASS2
            IS_SO =~ EX_SO1 + 1*EX_SO2
            IS_ASS  =~ EX_ASS1  + 1*EX_ASS2
            EXT1 ~~ 0*IS_SO + 0*IS_ASS
            EXT2 ~~ 0*IS_SO + 0*IS_ASS"

EXT_conf_fit <- lavaan::sem(EXT_mod, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(EXT_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 


#### Metric invariance ###
EXT_mod <- "EXT1 =~ EX_ENER1 + a*EX_SO1 + b*EX_ASS1
            EXT2 =~ EX_ENER2 + a*EX_SO2 + b*EX_ASS2
            IS_SO =~ EX_SO1 + 1*EX_SO2
            IS_ASS  =~ EX_ASS1  + 1*EX_ASS2
            EXT1 ~~ 0*IS_SO + 0*IS_ASS
            EXT2 ~~ 0*IS_SO + 0*IS_ASS"

EXT_metr_fit <- lavaan::sem(EXT_mod, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(EXT_metr_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(EXT_conf_fit, EXT_metr_fit, method = "satorra.bentler.2001")

#### Scalar invariance ###
EXT_mod <- "EXT1 =~ EX_ENER1 + a*EX_SO1 + b*EX_ASS1
            EXT2 =~ EX_ENER2 + a*EX_SO2 + b*EX_ASS2
            IS_SO =~ EX_SO1 + 1*EX_SO2
            IS_ASS  =~ EX_ASS1  + 1*EX_ASS2
            EXT1 ~~ 0*IS_SO + 0*IS_ASS
            EXT2 ~~ 0*IS_SO + 0*IS_ASS
            EX_ENER1 + EX_ENER2 ~ 0*1
            EX_SO1  + EX_SO2  ~ c*1
            EX_ASS1 + EX_ASS2 ~ d*1
            EXT1 ~ 1
            EXT2 ~ 1"

EXT_scal_fit <- lavaan::sem(EXT_mod, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(EXT_scal_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(EXT_metr_fit, EXT_scal_fit, method = "satorra.bentler.2001")



# 1B Skill facets ####
# Emotional resilience skills ####
## 1 Capacity for optimism ####

### Configural invariance ###
ER_OPT_mod_conf <- "OPT1 =~ ER_opti6_t1 + ER_opti2_t1 + ER_opti3_t1 + ER_opti4_t1 + ER_opti5_t1 + ER_opti1_t1
               OPT2 =~ ER_opti6_t2 + ER_opti2_t2 + ER_opti3_t2 + ER_opti4_t2 + ER_opti5_t2 + ER_opti1_t2"


ER_OPT_conf_fit <- lavaan::sem(ER_OPT_mod_conf, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_OPT_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 
#modificationindices(ER_OPT_conf_fit, sort = T)

### Metric invariance ###
ER_OPT_mod_metr <- "OPT1 =~ ER_opti6_t1 + a*ER_opti2_t1 + b*ER_opti3_t1 + c*ER_opti4_t1 + d*ER_opti5_t1 + e*ER_opti1_t1
               OPT2 =~ ER_opti6_t2 + a*ER_opti2_t2 + b*ER_opti3_t2 + c*ER_opti4_t2 + d*ER_opti5_t2 + e*ER_opti1_t2"


ER_OPT_metr_fit <- lavaan::sem(ER_OPT_mod_metr, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_OPT_metr_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE)

anova(ER_OPT_conf_fit, ER_OPT_metr_fit, method = "satorra.bentler.2001")

### Scalar invariance ###
ER_OPT_mod_scal <- "OPT1 =~ ER_opti6_t1 + a*ER_opti2_t1 + b*ER_opti3_t1 + c*ER_opti4_t1 + d*ER_opti5_t1 + e*ER_opti1_t1
            OPT2 =~ ER_opti6_t2 + a*ER_opti2_t2 + b*ER_opti3_t2 + c*ER_opti4_t2 + d*ER_opti5_t2 + e*ER_opti1_t2
            ER_opti6_t1 + ER_opti6_t2 ~ 0*1
            ER_opti2_t1 + ER_opti2_t2 ~ f*1
            ER_opti3_t1 +  ER_opti3_t2 ~ g*1
            ER_opti4_t1 + ER_opti4_t2 ~ h*1
            ER_opti5_t1 + ER_opti5_t2 ~ i*1
            ER_opti1_t1 + ER_opti1_t2 ~ j*1
            OPT1 ~ 1
            OPT2 ~ 1"


ER_OPT_scal_fit <- lavaan::sem(ER_OPT_mod_scal, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_OPT_scal_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE)

anova(ER_OPT_metr_fit, ER_OPT_scal_fit, method = "satorra.bentler.2001")
modificationindices(ER_OPT_scal_fit, sort = T)

### Plus 1 indicator specific factor ####
### Configural invariance ###

ER_OPT_mod_conf1 <- "OPT1 =~ ER_opti6_t1 + ER_opti2_t1 + ER_opti3_t1 + ER_opti4_t1 + ER_opti5_t1 + ER_opti1_t1
               OPT2 =~ ER_opti6_t2 + ER_opti2_t2 + ER_opti3_t2 + ER_opti4_t2 + ER_opti5_t2 + ER_opti1_t2
               IS_OPT4 =~ ER_opti4_t1 + 1*ER_opti4_t2
               OPT1 ~~ 0*IS_OPT4
               OPT2 ~~ 0*IS_OPT4"


ER_OPT_1IS_conf_fit <- lavaan::sem(ER_OPT_mod_conf1, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_OPT_1IS_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

### Metric invariance ###
ER_OPT_mod_metr1 <- "OPT1 =~ ER_opti6_t1 + a*ER_opti2_t1 + b*ER_opti3_t1 + c*ER_opti4_t1 + d*ER_opti5_t1 + e*ER_opti1_t1
               OPT2 =~ ER_opti6_t2 + a*ER_opti2_t2 + b*ER_opti3_t2 + c*ER_opti4_t2 + d*ER_opti5_t2 + e*ER_opti1_t2
               IS_OPT4 =~ ER_opti4_t1 + 1*ER_opti4_t2
               OPT1 ~~ 0*IS_OPT4
               OPT2 ~~ 0*IS_OPT4"

ER_OPT_1IS_metr_fit <- lavaan::sem(ER_OPT_mod_metr1, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_OPT_1IS_metr_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(ER_OPT_1IS_conf_fit, ER_OPT_1IS_metr_fit, method = "satorra.bentler.2001")


### Scalar invariance ###
ER_OPT_mod_scal1 <- "OPT1 =~ ER_opti6_t1 + a*ER_opti2_t1 + b*ER_opti3_t1 + c*ER_opti4_t1 + d*ER_opti5_t1 + e*ER_opti1_t1
               OPT2 =~ ER_opti6_t2 + a*ER_opti2_t2 + b*ER_opti3_t2 + c*ER_opti4_t2 + d*ER_opti5_t2 + e*ER_opti1_t2
               IS_OPT4 =~ ER_opti4_t1 + 1*ER_opti4_t2
               OPT1 ~~ 0*IS_OPT4
               OPT2 ~~ 0*IS_OPT4
               ER_opti6_t1 + ER_opti6_t2 ~ 0*1
               ER_opti2_t1 + ER_opti2_t2 ~ f*1
               ER_opti3_t1 + ER_opti3_t2 ~ g*1
               ER_opti4_t1 + ER_opti4_t2 ~ h*1
               ER_opti1_t1 + ER_opti1_t2 ~ i*1
               ER_opti5_t1 + ER_opti5_t2 ~ j*1
               OPT1 ~ 1
               OPT2 ~ 1"

ER_OPT_1IS_scal_fit <- lavaan::sem(ER_OPT_mod_scal1, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_OPT_1IS_scal_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(ER_OPT_1IS_metr_fit, ER_OPT_1IS_scal_fit, method = "satorra.bentler.2001")
modificationindices(ER_OPT_1IS_scal_fit, sort = T)
modificationindices(ER_OPT_1IS_conf_fit, sort = T)


### Plus 2 indicator specific factors ####
### Configural invariance ###

ER_OPT_mod_conf2 <- "OPT1 =~ ER_opti6_t1 + ER_opti2_t1 + ER_opti3_t1 + ER_opti4_t1 + ER_opti5_t1 + ER_opti1_t1
               OPT2 =~ ER_opti6_t2 + ER_opti2_t2 + ER_opti3_t2 + ER_opti4_t2 + ER_opti5_t2 + ER_opti1_t2
               IS_OPT4 =~ ER_opti4_t1 + 1*ER_opti4_t2
               IS_OPT2 =~ ER_opti2_t1 + 1*ER_opti2_t2
               OPT1 ~~ 0*IS_OPT2 + 0*IS_OPT4
               OPT2 ~~ 0*IS_OPT2 + 0*IS_OPT4"


ER_OPT_2IS_conf_fit <- lavaan::sem(ER_OPT_mod_conf2, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_OPT_2IS_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

### Metric invariance ###
ER_OPT_mod_metr2 <- "OPT1 =~ ER_opti6_t1 + a*ER_opti2_t1 + b*ER_opti3_t1 + c*ER_opti4_t1 + d*ER_opti5_t1 + e*ER_opti1_t1
               OPT2 =~ ER_opti6_t2 + a*ER_opti2_t2 + b*ER_opti3_t2 + c*ER_opti4_t2 + d*ER_opti5_t2 + e*ER_opti1_t2
               IS_OPT4 =~ ER_opti4_t1 + 1*ER_opti4_t2
               IS_OPT2 =~ ER_opti2_t1 + 1*ER_opti2_t2
               OPT1 ~~ 0*IS_OPT2 + 0*IS_OPT4
               OPT2 ~~ 0*IS_OPT2 + 0*IS_OPT4"


ER_OPT_2IS_metr_fit <- lavaan::sem(ER_OPT_mod_metr2, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_OPT_2IS_metr_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(ER_OPT_2IS_conf_fit, ER_OPT_2IS_metr_fit, method = "satorra.bentler.2001")


### Scalar invariance ###
ER_OPT_mod_scal2 <- "OPT1 =~ ER_opti6_t1 + a*ER_opti2_t1 + b*ER_opti3_t1 + c*ER_opti4_t1 + d*ER_opti5_t1 + e*ER_opti1_t1
               OPT2 =~ ER_opti6_t2 + a*ER_opti2_t2 + b*ER_opti3_t2 + c*ER_opti4_t2 + d*ER_opti5_t2 + e*ER_opti1_t2
               IS_OPT4 =~ ER_opti4_t1 + 1*ER_opti4_t2
               IS_OPT2 =~ ER_opti2_t1 + 1*ER_opti2_t2
               OPT1 ~~ 0*IS_OPT2 + 0*IS_OPT4
               OPT2 ~~ 0*IS_OPT2 + 0*IS_OPT4
               ER_opti5_t1 + ER_opti5_t2 ~ 0*1
               ER_opti2_t1 + ER_opti2_t2 ~ f*1
               ER_opti3_t1 + ER_opti3_t2 ~ g*1
               ER_opti4_t1 + ER_opti4_t2 ~ h*1
               ER_opti1_t1 + ER_opti1_t2 ~ i*1
               ER_opti6_t1 + ER_opti6_t2 ~ j*1
               OPT1 ~ 1
               OPT2 ~ 1"

ER_OPT_2IS_scal_fit <- lavaan::sem(ER_OPT_mod_scal2, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_OPT_2IS_scal_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(ER_OPT_2IS_metr_fit, ER_OPT_2IS_scal_fit, method = "satorra.bentler.2001")
modificationindices(ER_OPT_2IS_scal_fit, sort = T)
modificationindices(ER_OPT_2IS_conf_fit, sort = T)


### Plus 3 indicator specific factors ####
### Configural invariance ###

ER_OPT_mod_conf3 <- "OPT1 =~ ER_opti6_t1 + ER_opti2_t1 + ER_opti3_t1 + ER_opti4_t1 + ER_opti1_t1 + ER_opti5_t1
               OPT2 =~ ER_opti6_t2 + ER_opti2_t2 + ER_opti3_t2 + ER_opti4_t2 + ER_opti1_t2 + ER_opti5_t2
               IS_OPT2 =~ ER_opti2_t1 + 1*ER_opti2_t2
               IS_OPT4 =~ ER_opti4_t1 + 1*ER_opti4_t2
               IS_OPT1 =~ ER_opti1_t1 + 1*ER_opti1_t2
               OPT1 ~~ 0*IS_OPT2 + 0*IS_OPT4 + 0*IS_OPT1
               OPT2 ~~ 0*IS_OPT2 + 0*IS_OPT4 + 0*IS_OPT1"


ER_OPT_3IS_conf_fit <- lavaan::sem(ER_OPT_mod_conf3, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_OPT_3IS_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

### Metric invariance ###
ER_OPT_mod_metr3 <- "OPT1 =~ ER_opti6_t1 + a*ER_opti2_t1 + b*ER_opti3_t1 + c*ER_opti4_t1 + d*ER_opti1_t1 + e*ER_opti5_t1
               OPT2 =~ ER_opti6_t2 + a*ER_opti2_t2 + b*ER_opti3_t2 + c*ER_opti4_t2 + d*ER_opti1_t2 + e*ER_opti5_t2
               IS_OPT2 =~ ER_opti2_t1 + 1*ER_opti2_t2
               IS_OPT4 =~ ER_opti4_t1 + 1*ER_opti4_t2
               IS_OPT1 =~ ER_opti1_t1 + 1*ER_opti1_t2
               OPT1 ~~ 0*IS_OPT2 + 0*IS_OPT4 + 0*IS_OPT1
               OPT2 ~~ 0*IS_OPT2 + 0*IS_OPT4 + 0*IS_OPT1"


ER_OPT_3IS_metr_fit <- lavaan::sem(ER_OPT_mod_metr3, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_OPT_3IS_metr_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(ER_OPT_3IS_conf_fit, ER_OPT_3IS_metr_fit, method = "satorra.bentler.2001")

### Scalar invariance ###
ER_OPT_mod_scal3 <- "OPT1 =~ ER_opti6_t1 + a*ER_opti2_t1 + b*ER_opti3_t1 + c*ER_opti4_t1 + d*ER_opti1_t1 + e*ER_opti5_t1
               OPT2 =~ ER_opti6_t2 + a*ER_opti2_t2 + b*ER_opti3_t2 + c*ER_opti4_t2 + d*ER_opti1_t2 + e*ER_opti5_t2
               IS_OPT2 =~ ER_opti2_t1 + 1*ER_opti2_t2
               IS_OPT4 =~ ER_opti4_t1 + 1*ER_opti4_t2
               IS_OPT1 =~ ER_opti1_t1 + 1*ER_opti1_t2
               OPT1 ~~ 0*IS_OPT2 + 0*IS_OPT4 + 0*IS_OPT1
               OPT2 ~~ 0*IS_OPT2 + 0*IS_OPT4 + 0*IS_OPT1
               ER_opti6_t1 + ER_opti6_t2 ~ 0*1
               ER_opti2_t1 + ER_opti2_t2 ~ f*1
               ER_opti3_t1 + ER_opti3_t2 ~ g*1
               ER_opti4_t1 + ER_opti4_t2 ~ h*1
               ER_opti1_t1 + ER_opti1_t2 ~ i*1
               ER_opti5_t1 + ER_opti5_t2 ~ j*1
               OPT1 ~ 1
               OPT2 ~ 1"

ER_OPT_3IS_scal_fit <- lavaan::sem(ER_OPT_mod_scal3, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_OPT_3IS_scal_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(ER_OPT_3IS_metr_fit, ER_OPT_3IS_scal_fit, method = "satorra.bentler.2001")
#modificationindices(ER_OPT_3IS_scal_fit, sort = T)


## 2 Stress regulation ####

### Configural invariance ###
ER_STRE_mod_conf <- "STRE1 =~ ER_stre3_t1 + ER_stre2_t1 + ER_stre1_t1 + ER_stre4_t1 + ER_stre5_t1 + ER_stre6_t1
                STRE2 =~ ER_stre3_t2 + ER_stre2_t2 + ER_stre1_t2 + ER_stre4_t2 + ER_stre5_t2 + ER_stre6_t2"

ER_STRE_conf_fit <- lavaan::sem(ER_STRE_mod_conf, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_STRE_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 
modificationindices(ER_STRE_conf_fit, sort = T)


### Plus 1 indicator specific factors ####
### Configural invariance ###

ER_STRE_mod_conf1 <-"STRE1 =~ ER_stre3_t1 + ER_stre2_t1 + ER_stre1_t1 + ER_stre4_t1 + ER_stre5_t1 + ER_stre6_t1
               STRE2 =~ ER_stre3_t2 + ER_stre2_t2 + ER_stre1_t2 + ER_stre4_t2 + ER_stre5_t2 + ER_stre6_t2
               IS_STRE1 =~ ER_stre1_t1 + 1*ER_stre1_t2
               STRE1 ~~ 0*IS_STRE1
               STRE2 ~~ 0*IS_STRE1"


ER_STRE_1IS_conf_fit <- lavaan::sem(ER_STRE_mod_conf1, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_STRE_1IS_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

### Metric invariance ###
ER_STRE_mod_metr1 <- "STRE1 =~ ER_stre3_t1 + a*ER_stre2_t1 + b*ER_stre1_t1 + c*ER_stre4_t1 + d*ER_stre5_t1 + e*ER_stre6_t1
                STRE2 =~ ER_stre3_t2 + a*ER_stre2_t2 + b*ER_stre1_t2 + c*ER_stre4_t2 + d*ER_stre5_t2 + e*ER_stre6_t2
                IS_STRE1 =~ ER_stre1_t1 + 1*ER_stre1_t2
                STRE1 ~~ 0*IS_STRE1
                STRE2 ~~ 0*IS_STRE1"

ER_STRE_1IS_metr_fit <- lavaan::sem(ER_STRE_mod_metr1, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_STRE_1IS_metr_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE)
anova(ER_STRE_1IS_conf_fit, ER_STRE_1IS_metr_fit, method = "satorra.bentler.2001")

### Scalar invariance ###
ER_STRE_mod_scal1 <- "STRE1 =~ ER_stre3_t1 + a*ER_stre2_t1 + b*ER_stre1_t1 + c*ER_stre4_t1 + d*ER_stre5_t1 + e*ER_stre6_t1
                STRE2 =~ ER_stre3_t2 + a*ER_stre2_t2 + b*ER_stre1_t2 + c*ER_stre4_t2 + d*ER_stre5_t2 + e*ER_stre6_t2
                IS_STRE1 =~ ER_stre1_t1 + 1*ER_stre1_t2
                STRE1 ~~ 0*IS_STRE1
                STRE2 ~~ 0*IS_STRE1
                ER_stre3_t1 + ER_stre3_t2 ~ 0*1
                ER_stre2_t1 + ER_stre2_t2 ~ f*1
                ER_stre1_t1 + ER_stre1_t2 ~ g*1
                ER_stre4_t1 + ER_stre4_t2 ~ h*1
                ER_stre5_t1 + ER_stre5_t2 ~ i*1
                ER_stre6_t1 + ER_stre6_t2 ~ j*1
                STRE1 ~ 1
                STRE2 ~ 1"

ER_STRE_1IS_scal_fit <- lavaan::sem(ER_STRE_mod_scal1, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_STRE_1IS_scal_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(ER_STRE_1IS_metr_fit, ER_STRE_1IS_scal_fit, method = "satorra.bentler.2001")
modificationindices(ER_STRE_1IS_scal_fit, sort = T)


### Plus 2 indicator specific factors ####
### Configural invariance ###

ER_STRE_mod_conf2 <-"STRE1 =~ ER_stre6_t1 + ER_stre2_t1 + ER_stre1_t1 + ER_stre4_t1 + ER_stre5_t1 + ER_stre3_t1
               STRE2 =~ ER_stre6_t2 + ER_stre2_t2 + ER_stre1_t2 + ER_stre4_t2 + ER_stre5_t2 + ER_stre3_t2
               IS_STRE1 =~ ER_stre1_t1 + 1*ER_stre1_t2
               IS_STRE3 =~ ER_stre3_t1 + 1*ER_stre3_t2
               STRE1 ~~ 0*IS_STRE1 + 0*IS_STRE3
               STRE2 ~~ 0*IS_STRE1 + 0*IS_STRE3"

ER_STRE_2IS_conf_fit <- lavaan::sem(ER_STRE_mod_conf2, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_STRE_2IS_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

### Metric invariance ###
ER_STRE_mod_metr2 <- "STRE1 =~ ER_stre6_t1 + a*ER_stre2_t1 + b*ER_stre3_t1 + c*ER_stre4_t1 + d*ER_stre5_t1 + e*ER_stre1_t1
               STRE2 =~ ER_stre6_t2 + a*ER_stre2_t2 + b*ER_stre3_t2 + c*ER_stre4_t2 + d*ER_stre5_t2 + e*ER_stre1_t2
               IS_STRE1 =~ ER_stre1_t1 + 1*ER_stre1_t2
               IS_STRE3 =~ ER_stre3_t1 + 1*ER_stre3_t2
               STRE1 ~~ 0*IS_STRE1 + 0*IS_STRE3
               STRE2 ~~ 0*IS_STRE1 + 0*IS_STRE3"

ER_STRE_2IS_metr_fit <- lavaan::sem(ER_STRE_mod_metr2, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_STRE_2IS_metr_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE)

anova(ER_STRE_2IS_conf_fit, ER_STRE_2IS_metr_fit, method = "satorra.bentler.2001")

### Scalar invariance ###
ER_STRE_mod_scal2 <- "STRE1 =~ ER_stre6_t1 + a*ER_stre2_t1 + b*ER_stre3_t1 + c*ER_stre4_t1 + d*ER_stre5_t1 + e*ER_stre1_t1
                STRE2 =~ ER_stre6_t2 + a*ER_stre2_t2 + b*ER_stre3_t2 + c*ER_stre4_t2 + d*ER_stre5_t2 + e*ER_stre1_t2
                IS_STRE1 =~ ER_stre1_t1 + 1*ER_stre1_t2
                IS_STRE3 =~ ER_stre3_t1 + 1*ER_stre3_t2
                STRE1 ~~ 0*IS_STRE1 + 0*IS_STRE3
                STRE2 ~~ 0*IS_STRE1 + 0*IS_STRE3
                ER_stre6_t1 + ER_stre6_t2 ~ 0*1
                ER_stre2_t1 + ER_stre2_t2 ~ f*1
                ER_stre3_t1 + ER_stre3_t2 ~ g*1
                ER_stre4_t1 + ER_stre4_t2 ~ h*1
                ER_stre5_t1 + ER_stre5_t2 ~ i*1
                ER_stre1_t1 + ER_stre1_t2 ~ j*1
                STRE1 ~ 1
                STRE2 ~ 1"

ER_STRE_2IS_scal_fit <- lavaan::sem(ER_STRE_mod_scal2, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_STRE_2IS_scal_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(ER_STRE_2IS_metr_fit, ER_STRE_2IS_scal_fit, method = "satorra.bentler.2001")
modificationindices(ER_STRE_2IS_scal_fit, sort = T)


### Plus 1 method factors ####
### Configural invariance ###

ER_STRE_mod_conf12 <-"STRE1 =~ ER_stre6_t1 + ER_stre2_t1 + ER_stre1_t1 + ER_stre4_t1 + ER_stre5_t1 + ER_stre3_t1
               STRE2 =~ ER_stre6_t2 + ER_stre2_t2 + ER_stre1_t2 + ER_stre4_t2 + ER_stre5_t2 + ER_stre3_t2
               MF_STRE13 =~ ER_stre1_t1 + 1*ER_stre1_t2 + 1*ER_stre3_t1 + 1*ER_stre3_t2
               
               STRE1 ~~ 0*MF_STRE13
               STRE2 ~~ 0*MF_STRE13"


ER_STRE_1MF_conf_fit <- lavaan::sem(ER_STRE_mod_conf12, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_STRE_1MF_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

### Metric invariance ###
ER_STRE_mod_metr12 <- "STRE1 =~ ER_stre6_t1 + a*ER_stre2_t1 + b*ER_stre3_t1 + c*ER_stre4_t1 + d*ER_stre5_t1 + e*ER_stre1_t1
               STRE2 =~ ER_stre6_t2 + a*ER_stre2_t2 + b*ER_stre3_t2 + c*ER_stre4_t2 + d*ER_stre5_t2 + e*ER_stre1_t2
               MF_STRE13 =~ ER_stre1_t1 + 1*ER_stre1_t2 + 1*ER_stre3_t1 + 1*ER_stre3_t2

               STRE1 ~~ 0*MF_STRE13
               STRE2 ~~ 0*MF_STRE13"


ER_STRE_1MF_metr_fit <- lavaan::sem(ER_STRE_mod_metr12, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_STRE_1MF_metr_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE)

anova(ER_STRE_1MF_conf_fit, ER_STRE_1MF_metr_fit, method = "satorra.bentler.2001")


### Scalar invariance ###
ER_STRE_mod_scal12 <- "STRE1 =~ ER_stre6_t1 + a*ER_stre2_t1 + b*ER_stre3_t1 + c*ER_stre4_t1 + d*ER_stre5_t1 + e*ER_stre1_t1
                STRE2 =~ ER_stre6_t2 + a*ER_stre2_t2 + b*ER_stre3_t2 + c*ER_stre4_t2 + d*ER_stre5_t2 + e*ER_stre1_t2
                MF_STRE13 =~ ER_stre1_t1 + 1*ER_stre1_t2 + 1*ER_stre3_t1 + 1*ER_stre3_t2

                STRE1 ~~ 0*MF_STRE13
                STRE2 ~~ 0*MF_STRE13
                ER_stre6_t1 + ER_stre6_t2 ~ 0*1
                ER_stre2_t1 + ER_stre2_t2 ~ f*1
                ER_stre3_t1 + ER_stre3_t2 ~ g*1
                ER_stre4_t1 + ER_stre4_t2 ~ h*1
                ER_stre5_t1 + ER_stre5_t2 ~ i*1
                ER_stre1_t1 + ER_stre1_t2 ~ j*1
                STRE1 ~ 1
                STRE2 ~ 1"

ER_STRE_1MF_scal_fit <- lavaan::sem(ER_STRE_mod_scal12, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_STRE_1MF_scal_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(ER_STRE_1MF_metr_fit, ER_STRE_1MF_scal_fit, method = "satorra.bentler.2001")
modificationindices(ER_STRE_1MF_scal_fit, sort = T)


### Plus 3 indicator specific factors ####
### Configural invariance ###

ER_STRE_mod_conf3 <-"STRE1 =~ ER_stre6_t1 + ER_stre2_t1 + ER_stre3_t1 + ER_stre4_t1 + ER_stre5_t1 + ER_stre1_t1
               STRE2 =~ ER_stre6_t2 + ER_stre2_t2 + ER_stre3_t2 + ER_stre4_t2 + ER_stre5_t2 + ER_stre1_t2
               IS_STRE1 =~ ER_stre1_t1 + 1*ER_stre1_t2
               IS_STRE3 =~ ER_stre3_t1 + 1*ER_stre3_t2
               IS_STRE4 =~ ER_stre4_t1 + 1*ER_stre4_t2
               STRE1 ~~ 0*IS_STRE1 + 0*IS_STRE3 + 0*IS_STRE4
               STRE2 ~~ 0*IS_STRE1 + 0*IS_STRE3 + 0*IS_STRE4"

ER_STRE_3IS_conf_fit <- lavaan::sem(ER_STRE_mod_conf3, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_STRE_3IS_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

### Metric invariance ###
ER_STRE_mod_metr3 <- "STRE1 =~ ER_stre6_t1 + a*ER_stre2_t1 + b*ER_stre3_t1 + c*ER_stre4_t1 + d*ER_stre5_t1 + e*ER_stre1_t1
               STRE2 =~ ER_stre6_t2 + a*ER_stre2_t2 + b*ER_stre3_t2 + c*ER_stre4_t2 + d*ER_stre5_t2 + e*ER_stre1_t2
               IS_STRE1 =~ ER_stre1_t1 + 1*ER_stre1_t2
               IS_STRE3 =~ ER_stre3_t1 + 1*ER_stre3_t2
               IS_STRE4 =~ ER_stre4_t1 + 1*ER_stre4_t2
               STRE1 ~~ 0*IS_STRE1 + 0*IS_STRE3 + 0*IS_STRE4
               STRE2 ~~ 0*IS_STRE1 + 0*IS_STRE3 + 0*IS_STRE4"

ER_STRE_3IS_metr_fit <- lavaan::sem(ER_STRE_mod_metr3, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_STRE_3IS_metr_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(ER_STRE_3IS_conf_fit, ER_STRE_3IS_metr_fit, method = "satorra.bentler.2001")

### Scalar invariance ###
ER_STRE_mod_scal3 <- "STRE1 =~ ER_stre6_t1 + a*ER_stre2_t1 + b*ER_stre3_t1 + c*ER_stre4_t1 + d*ER_stre5_t1 + e*ER_stre1_t1
               STRE2 =~ ER_stre6_t2 + a*ER_stre2_t2 + b*ER_stre3_t2 + c*ER_stre4_t2 + d*ER_stre5_t2 + e*ER_stre1_t2
               IS_STRE1 =~ ER_stre1_t1 + 1*ER_stre1_t2
               IS_STRE3 =~ ER_stre3_t1 + 1*ER_stre3_t2
               IS_STRE4 =~ ER_stre4_t1 + 1*ER_stre4_t2
               STRE1 ~~ 0*IS_STRE1 + 0*IS_STRE3 + 0*IS_STRE4
               STRE2 ~~ 0*IS_STRE1 + 0*IS_STRE3 + 0*IS_STRE4
               ER_stre6_t1 + ER_stre6_t2 ~ 0*1
               ER_stre2_t1 + ER_stre2_t2 ~ f*1
               ER_stre3_t1 + ER_stre3_t2 ~ g*1
               ER_stre4_t1 + ER_stre4_t2 ~ h*1
               ER_stre5_t1 + ER_stre5_t2 ~ i*1
               ER_stre1_t1 + ER_stre1_t2 ~ j*1
               STRE1 ~ 1
               STRE2 ~ 1"

ER_STRE_3IS_scal_fit <- lavaan::sem(ER_STRE_mod_scal3, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_STRE_3IS_scal_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(ER_STRE_3IS_metr_fit, ER_STRE_3IS_scal_fit, method = "satorra.bentler.2001")


## 3 Anger management ####

### Configural invariance ###
ER_ANGM_mod_conf <- "ANGM1 =~ ER_angm5_t1 + ER_angm2_t1 + ER_angm3_t1 + ER_angm4_t1 + ER_angm1_t1 + ER_angm6_t1
                ANGM2 =~ ER_angm5_t2 + ER_angm2_t2 + ER_angm3_t2 + ER_angm4_t2 + ER_angm1_t2 + ER_angm6_t2"

ER_ANGM_conf_fit <- lavaan::sem(ER_ANGM_mod_conf, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_ANGM_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 


### Metric invariance ###
ER_ANGM_mod_metr <- "ANGM1 =~ ER_angm5_t1 + a*ER_angm2_t1 + b*ER_angm3_t1 + c*ER_angm4_t1 + d*ER_angm1_t1 + e*ER_angm6_t1
                ANGM2 =~ ER_angm5_t2 + a*ER_angm2_t2 + b*ER_angm3_t2 + c*ER_angm4_t2 + d*ER_angm1_t2 + e*ER_angm6_t2"


ER_ANGM_metr_fit <- lavaan::sem(ER_ANGM_mod_metr, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_ANGM_metr_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(ER_ANGM_conf_fit, ER_ANGM_metr_fit, method = "satorra.bentler.2001")

### Scalar invariance ###
ER_ANGM_mod_scal <- 
  "ANGM1 =~ ER_angm5_t1 + a*ER_angm2_t1 + b*ER_angm3_t1 + c*ER_angm4_t1 + d*ER_angm1_t1 + e*ER_angm6_t1
   ANGM2 =~ ER_angm5_t2 + a*ER_angm2_t2 + b*ER_angm3_t2 + c*ER_angm4_t2 + d*ER_angm1_t2 + e*ER_angm6_t2
   ER_angm5_t1 + ER_angm5_t2 ~ 0*1
   ER_angm2_t1 + ER_angm2_t2 ~ f*1
   ER_angm3_t1 +  ER_angm3_t2 ~ g*1
   ER_angm4_t1 + ER_angm4_t2 ~ h*1
   ER_angm1_t1 + ER_angm1_t2 ~ i*1
   ER_angm6_t1 + ER_angm6_t2 ~ j*1
   ANGM1 ~ 1
   ANGM2 ~ 1"


ER_ANGM_scal_fit <- lavaan::sem(ER_ANGM_mod_scal, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_ANGM_scal_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(ER_ANGM_metr_fit, ER_ANGM_scal_fit, method = "satorra.bentler.2001")
modificationindices(ER_ANGM_conf_fit, sort = T)
modificationindices(ER_ANGM_scal_fit, sort = T)

### Plus 1 indicator specific factor ####
### Configural invariance ###

ER_ANGM_mod_conf1 <- "ANGM1 =~ ER_angm5_t1 + ER_angm2_t1 + ER_angm3_t1 + ER_angm4_t1 + ER_angm1_t1 + ER_angm6_t1
                ANGM2 =~ ER_angm5_t2 + ER_angm2_t2 + ER_angm3_t2 + ER_angm4_t2 + ER_angm1_t2 + ER_angm6_t2
                IS_ANGM2 =~ ER_angm2_t1 + 1*ER_angm2_t2
                ANGM1 ~~ 0*IS_ANGM2
                ANGM2 ~~ 0*IS_ANGM2"


ER_ANGM_1IS_conf_fit <- lavaan::sem(ER_ANGM_mod_conf1, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_ANGM_1IS_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE)

### Metric invariance ###

ER_ANGM_mod_metr1 <- "ANGM1 =~ ER_angm5_t1 + a*ER_angm2_t1 + b*ER_angm3_t1 + c*ER_angm4_t1 + d*ER_angm1_t1 + e*ER_angm6_t1
                ANGM2 =~ ER_angm5_t2 + a*ER_angm2_t2 + b*ER_angm3_t2 + c*ER_angm4_t2 + d*ER_angm1_t2 + e*ER_angm6_t2
                IS_ANGM2 =~ ER_angm2_t1 + 1*ER_angm2_t2
                ANGM1 ~~ 0*IS_ANGM2
                ANGM2 ~~ 0*IS_ANGM2"


ER_ANGM_1IS_metr_fit <- lavaan::sem(ER_ANGM_mod_metr1, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_ANGM_1IS_metr_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(ER_ANGM_1IS_conf_fit, ER_ANGM_1IS_metr_fit, method = "satorra.bentler.2001")

### Scalar invariance ###

ER_ANGM_mod_scal1 <- "ANGM1 =~ ER_angm5_t1 + a*ER_angm2_t1 + b*ER_angm3_t1 + c*ER_angm4_t1 + d*ER_angm1_t1 + e*ER_angm6_t1
                ANGM2 =~ ER_angm5_t2 + a*ER_angm2_t2 + b*ER_angm3_t2 + c*ER_angm4_t2 + d*ER_angm1_t2 + e*ER_angm6_t2
                IS_ANGM2 =~ ER_angm2_t1 + 1*ER_angm2_t2
                ANGM1 ~~ 0*IS_ANGM2
                ANGM2 ~~ 0*IS_ANGM2
                ER_angm5_t1 + ER_angm5_t2 ~ 0*1
                ER_angm2_t1 + ER_angm2_t2 ~ f*1
                ER_angm3_t1 + ER_angm3_t2 ~ g*1
                ER_angm4_t1 + ER_angm4_t2 ~ h*1
                ER_angm1_t1 + ER_angm1_t2 ~ i*1
                ER_angm6_t1 + ER_angm6_t2 ~ j*1
                ANGM1 ~ 1
                ANGM2 ~ 1"

ER_ANGM_1IS_scal_fit <- lavaan::sem(ER_ANGM_mod_scal1, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_ANGM_1IS_scal_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(ER_ANGM_1IS_metr_fit, ER_ANGM_1IS_scal_fit, method = "satorra.bentler.2001")


## 4 Impulse regulation ####

### Configural invariance ###
ER_IMPU_mod_conf <- "IMPU1 =~ ER_impu5_t1 + ER_impu2_t1 + ER_impu3_t1 + ER_impu4_t1 + ER_impu1_t1 + ER_impu6_t1
                IMPU2 =~ ER_impu5_t2 + ER_impu2_t2 + ER_impu3_t2 + ER_impu4_t2 + ER_impu1_t2 + ER_impu6_t2"

ER_IMPU_conf_fit <- lavaan::sem(ER_IMPU_mod_conf, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_IMPU_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 
modificationindices(ER_IMPU_conf_fit, sort = T) 

### Plus 1 indicator specific factor ####
### Configural invariance ###

ER_IMPU_mod_conf1 <- "IMPU1 =~ ER_impu2_t1 + ER_impu6_t1 + ER_impu3_t1 + ER_impu4_t1 + ER_impu1_t1 + ER_impu5_t1
                IMPU2 =~ ER_impu2_t2 + ER_impu6_t2 + ER_impu3_t2 + ER_impu4_t2 + ER_impu1_t2 + ER_impu5_t2
                IS_IMPU5 =~ ER_impu5_t1 + 1*ER_impu5_t2

                IMPU1 ~~ 0*IS_IMPU5
                IMPU2 ~~ 0*IS_IMPU5"


ER_IMPU_1IS_conf_fit <- lavaan::sem(ER_IMPU_mod_conf1, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_IMPU_1IS_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE)
modificationindices(ER_IMPU_1IS_conf_fit, sort = T)

### Plus 2 indicator specific factors ####
### Configural invariance ###

ER_IMPU_mod_conf2 <- "IMPU1 =~ ER_impu2_t1 + ER_impu6_t1 + ER_impu3_t1 + ER_impu4_t1 + ER_impu1_t1 + ER_impu5_t1
                IMPU2 =~ ER_impu2_t2 + ER_impu6_t2 + ER_impu3_t2 + ER_impu4_t2 + ER_impu1_t2 + ER_impu5_t2
                IS_IMPU5 =~ ER_impu5_t1 + 1*ER_impu5_t2
                IS_IMPU4 =~ ER_impu4_t1 + 1*ER_impu4_t2
                IMPU1 ~~ 0*IS_IMPU5 + 0*IS_IMPU4
                IMPU2 ~~ 0*IS_IMPU5 + 0*IS_IMPU4"


ER_IMPU_2IS_conf_fit <- lavaan::sem(ER_IMPU_mod_conf2, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_IMPU_2IS_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE)


### Metric invariance ###

ER_IMPU_mod_metr2 <- "IMPU1 =~ ER_impu2_t1 + a*ER_impu6_t1 + b*ER_impu3_t1 + c*ER_impu4_t1 + d*ER_impu1_t1 + e*ER_impu5_t1
                IMPU2 =~ ER_impu2_t2 + a*ER_impu6_t2 + b*ER_impu3_t2 + c*ER_impu4_t2 + d*ER_impu1_t2 + e*ER_impu5_t2
                IS_IMPU5 =~ ER_impu5_t1 + 1*ER_impu5_t2
                IS_IMPU4 =~ ER_impu4_t1 + 1*ER_impu4_t2
                IMPU1 ~~ 0*IS_IMPU5 + 0*IS_IMPU4 
                IMPU2 ~~ 0*IS_IMPU5 + 0*IS_IMPU4"


ER_IMPU_2IS_metr_fit <- lavaan::sem(ER_IMPU_mod_metr2, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_IMPU_2IS_metr_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(ER_IMPU_2IS_conf_fit, ER_IMPU_2IS_metr_fit, method = "satorra.bentler.2001")

### Scalar invariance ###

ER_IMPU_mod_scal2 <- "IMPU1 =~ ER_impu2_t1 + a*ER_impu6_t1 + b*ER_impu3_t1 + c*ER_impu4_t1 + d*ER_impu1_t1 + e*ER_impu5_t1
                IMPU2 =~ ER_impu2_t2 + a*ER_impu6_t2 + b*ER_impu3_t2 + c*ER_impu4_t2 + d*ER_impu1_t2 + e*ER_impu5_t2
                IS_IMPU5 =~ ER_impu5_t1 + 1*ER_impu5_t2
                IS_IMPU4 =~ ER_impu4_t1 + 1*ER_impu4_t2
                IMPU1 ~~ 0*IS_IMPU5 + 0*IS_IMPU4
                IMPU2 ~~ 0*IS_IMPU5 + 0*IS_IMPU4
                ER_impu2_t1 + ER_impu2_t2 ~ 0*1
                ER_impu6_t1 + ER_impu6_t2 ~ f*1
                ER_impu3_t1 + ER_impu3_t2 ~ g*1
                ER_impu4_t1 + ER_impu4_t2 ~ h*1
                ER_impu1_t1 + ER_impu1_t2 ~ i*1
                ER_impu5_t1 + ER_impu5_t2 ~ j*1
                IMPU1 ~ 1
                IMPU2 ~ 1"

ER_IMPU_2IS_scal_fit <- lavaan::sem(ER_IMPU_mod_scal2, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_IMPU_2IS_scal_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE)

anova(ER_IMPU_2IS_metr_fit, ER_IMPU_2IS_scal_fit, method = "satorra.bentler.2001")

modificationindices(ER_IMPU_2IS_conf_fit, sort = T)

### Plus 1 method factors ####
### Configural invariance ###

ER_IMPU_mod_conf12 <- "IMPU1 =~ ER_impu2_t1 + ER_impu6_t1 + ER_impu3_t1 + ER_impu4_t1 + ER_impu1_t1 + ER_impu5_t1
                IMPU2 =~ ER_impu2_t2 + ER_impu6_t2 + ER_impu3_t2 + ER_impu4_t2 + ER_impu1_t2 + ER_impu5_t2
                IS_IMPU45 =~ ER_impu4_t1 + 1*ER_impu4_t2 + 1*ER_impu5_t1 + 1*ER_impu5_t2
                IMPU1 ~~ 0*IS_IMPU45
                IMPU2 ~~ 0*IS_IMPU45"


ER_IMPU_1MF_conf_fit <- lavaan::sem(ER_IMPU_mod_conf12, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_IMPU_1MF_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE)


### Metric invariance ###

ER_IMPU_mod_metr12 <- "IMPU1 =~ ER_impu2_t1 + a*ER_impu6_t1 + b*ER_impu3_t1 + c*ER_impu4_t1 + d*ER_impu1_t1 + e*ER_impu5_t1
                IMPU2 =~ ER_impu2_t2 + a*ER_impu6_t2 + b*ER_impu3_t2 + c*ER_impu4_t2 + d*ER_impu1_t2 + e*ER_impu5_t2
                IS_IMPU45 =~ ER_impu4_t1 + 1*ER_impu4_t2 + 1*ER_impu5_t1 + 1*ER_impu5_t2
                IMPU1 ~~ 0*IS_IMPU45
                IMPU2 ~~ 0*IS_IMPU45"


ER_IMPU_1MF_metr_fit <- lavaan::sem(ER_IMPU_mod_metr12, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_IMPU_1MF_metr_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(ER_IMPU_1MF_conf_fit, ER_IMPU_1MF_metr_fit, method = "satorra.bentler.2001")

### Scalar invariance ###

ER_IMPU_mod_scal12 <- "IMPU1 =~ ER_impu2_t1 + a*ER_impu6_t1 + b*ER_impu3_t1 + c*ER_impu4_t1 + d*ER_impu1_t1 + e*ER_impu5_t1
                IMPU2 =~ ER_impu2_t2 + a*ER_impu6_t2 + b*ER_impu3_t2 + c*ER_impu4_t2 + d*ER_impu1_t2 + e*ER_impu5_t2
                IS_IMPU45 =~ ER_impu4_t1 + 1*ER_impu4_t2 + 1*ER_impu5_t1 + 1*ER_impu5_t2
                IMPU1 ~~ 0*IS_IMPU45
                IMPU2 ~~ 0*IS_IMPU45
                ER_impu2_t1 + ER_impu2_t2 ~ 0*1
                ER_impu6_t1 + ER_impu6_t2 ~ f*1
                ER_impu3_t1 + ER_impu3_t2 ~ g*1
                ER_impu4_t1 + ER_impu4_t2 ~ h*1
                ER_impu1_t1 + ER_impu1_t2 ~ i*1
                ER_impu5_t1 + ER_impu5_t2 ~ j*1
                IMPU1 ~ 1
                IMPU2 ~ 1"

ER_IMPU_1MF_scal_fit <- lavaan::sem(ER_IMPU_mod_scal12, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_IMPU_1MF_scal_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE)

anova(ER_IMPU_1MF_metr_fit, ER_IMPU_1MF_scal_fit, method = "satorra.bentler.2001")


### Plus 3 indicator specific factors ####
### Configural invariance ###

ER_IMPU_mod_conf3 <- "IMPU1 =~ ER_impu2_t1 + ER_impu6_t1 + ER_impu3_t1 + ER_impu4_t1 + ER_impu1_t1 + ER_impu5_t1
                IMPU2 =~ ER_impu2_t2 + ER_impu6_t2 + ER_impu3_t2 + ER_impu4_t2 + ER_impu1_t2 + ER_impu5_t2
                IS_IMPU5 =~ ER_impu5_t1 + 1*ER_impu5_t2
                IS_IMPU4 =~ ER_impu4_t1 + 1*ER_impu4_t2
                IS_IMPU3 =~ ER_impu3_t1 + 1*ER_impu3_t2
                IMPU1 ~~ 0*IS_IMPU5 + 0*IS_IMPU4 + 0*IS_IMPU3
                IMPU2 ~~ 0*IS_IMPU5 + 0*IS_IMPU4 + 0*IS_IMPU3"


ER_IMPU_3IS_conf_fit <- lavaan::sem(ER_IMPU_mod_conf3, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_IMPU_3IS_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE)
 

### Metric invariance ###
ER_IMPU_mod_metr3 <- "IMPU1 =~ ER_impu2_t1 + a*ER_impu6_t1 + b*ER_impu3_t1 + c*ER_impu4_t1 + d*ER_impu1_t1 + e*ER_impu5_t1
                IMPU2 =~ ER_impu2_t2 + a*ER_impu6_t2 + b*ER_impu3_t2 + c*ER_impu4_t2 + d*ER_impu1_t2 + e*ER_impu5_t2
                IS_IMPU5 =~ ER_impu5_t1 + 1*ER_impu5_t2
                IS_IMPU4 =~ ER_impu4_t1 + 1*ER_impu4_t2
                IS_IMPU3 =~ ER_impu3_t1 + 1*ER_impu3_t2
                IMPU1 ~~ 0*IS_IMPU5 + 0*IS_IMPU4 + 0*IS_IMPU3
                IMPU2 ~~ 0*IS_IMPU5 + 0*IS_IMPU4 + 0*IS_IMPU3"


ER_IMPU_3IS_metr_fit <- lavaan::sem(ER_IMPU_mod_metr3, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_IMPU_3IS_metr_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(ER_IMPU_3IS_conf_fit, ER_IMPU_3IS_metr_fit, method = "satorra.bentler.2001")

### Scalar invariance ###

ER_IMPU_mod_scal3 <- "IMPU1 =~ ER_impu2_t1 + a*ER_impu6_t1 + b*ER_impu3_t1 + c*ER_impu4_t1 + d*ER_impu1_t1 + e*ER_impu5_t1
                IMPU2 =~ ER_impu2_t2 + a*ER_impu6_t2 + b*ER_impu3_t2 + c*ER_impu4_t2 + d*ER_impu1_t2 + e*ER_impu5_t2
                IS_IMPU5 =~ ER_impu5_t1 + 1*ER_impu5_t2
                IS_IMPU4 =~ ER_impu4_t1 + 1*ER_impu4_t2
                IS_IMPU3 =~ ER_impu3_t1 + 1*ER_impu3_t2
                IMPU1 ~~ 0*IS_IMPU5 + 0*IS_IMPU4 + 0*IS_IMPU3
                IMPU2 ~~ 0*IS_IMPU5 + 0*IS_IMPU4 + 0*IS_IMPU3
                ER_impu2_t1 + ER_impu2_t2 ~ 0*1
                ER_impu6_t1 + ER_impu6_t2 ~ f*1
                ER_impu3_t1 + ER_impu3_t2 ~ g*1
                ER_impu4_t1 + ER_impu4_t2 ~ h*1
                ER_impu1_t1 + ER_impu1_t2 ~ i*1
                ER_impu5_t1 + ER_impu5_t2 ~ j*1
                IMPU1 ~ 1
                IMPU2 ~ 1"

ER_IMPU_3IS_scal_fit <- lavaan::sem(ER_IMPU_mod_scal3, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_IMPU_3IS_scal_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE)

anova(ER_IMPU_3IS_metr_fit, ER_IMPU_3IS_scal_fit, method = "satorra.bentler.2001")

## 5 Confidence regulation ####


### Configural invariance ###
ER_CONF_mod_conf <- "CONF1 =~ ER_conf3_t1 + ER_conf2_t1 + ER_conf1_t1 + ER_conf4_t1 + ER_conf5_t1 + ER_conf6_t1
                CONF2 =~ ER_conf3_t2 + ER_conf2_t2 + ER_conf1_t2 + ER_conf4_t2 + ER_conf5_t2 + ER_conf6_t2"

ER_CONF_conf_fit <- lavaan::sem(ER_CONF_mod_conf, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_CONF_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 
modificationindices(ER_CONF_conf_fit, sort = T) 

### Plus 1 indicator specific factor ####
### Configural invariance ###
ER_CONF_mod_conf1 <- "CONF1 =~ ER_conf3_t1 + ER_conf2_t1 + ER_conf1_t1 + ER_conf4_t1 + ER_conf5_t1 + ER_conf6_t1
                CONF2 =~ ER_conf3_t2 + ER_conf2_t2 + ER_conf1_t2 + ER_conf4_t2 + ER_conf5_t2 + ER_conf6_t2
                IS_CONF2 =~ ER_conf2_t1 + 1*ER_conf2_t2
                CONF1 ~~ 0*IS_CONF2
                CONF2 ~~ 0*IS_CONF2"


ER_CONF_1IS_conf_fit <- lavaan::sem(ER_CONF_mod_conf1, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_CONF_1IS_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 
modificationindices(ER_CONF_1IS_conf_fit, sort = T) 


### Plus 2 indicator specific factor ####
### Configural invariance ###
ER_CONF_mod_conf2 <- "CONF1 =~ ER_conf3_t1 + ER_conf2_t1 + ER_conf1_t1 + ER_conf4_t1 + ER_conf5_t1 + ER_conf6_t1
                CONF2 =~ ER_conf3_t2 + ER_conf2_t2 + ER_conf1_t2 + ER_conf4_t2 + ER_conf5_t2 + ER_conf6_t2
                IS_CONF4 =~ ER_conf4_t1 + 1*ER_conf4_t2
                IS_CONF2 =~ ER_conf2_t1 + 1*ER_conf2_t2
                CONF1 ~~ 0*IS_CONF4 + 0*IS_CONF2
                CONF2 ~~ 0*IS_CONF4 + 0*IS_CONF2"

ER_CONF_2IS_conf_fit <- lavaan::sem(ER_CONF_mod_conf2, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_CONF_2IS_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE)


### Metric invariance ###
ER_CONF_mod_metr2 <- "CONF1 =~ ER_conf3_t1 + a*ER_conf2_t1 + b*ER_conf1_t1 + c*ER_conf4_t1 + d*ER_conf5_t1 + e*ER_conf6_t1
                CONF2 =~ ER_conf3_t2 + a*ER_conf2_t2 + b*ER_conf1_t2 + c*ER_conf4_t2 + d*ER_conf5_t2 + e*ER_conf6_t2
                IS_CONF4 =~ ER_conf4_t1 + 1*ER_conf4_t2
                IS_CONF2 =~ ER_conf2_t1 + 1*ER_conf2_t2
                CONF1 ~~ 0*IS_CONF4 + 0*IS_CONF2
                CONF2 ~~ 0*IS_CONF4 + 0*IS_CONF2"


ER_CONF_2IS_metr_fit <- lavaan::sem(ER_CONF_mod_metr2, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_CONF_2IS_metr_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(ER_CONF_2IS_conf_fit, ER_CONF_2IS_metr_fit, method = "satorra.bentler.2001")

### Scalar invariance ###
ER_CONF_mod_scal2 <- "CONF1 =~ ER_conf3_t1 + a*ER_conf2_t1 + b*ER_conf1_t1 + c*ER_conf4_t1 + d*ER_conf5_t1 + e*ER_conf6_t1
                CONF2 =~ ER_conf3_t2 + a*ER_conf2_t2 + b*ER_conf1_t2 + c*ER_conf4_t2 + d*ER_conf5_t2 + e*ER_conf6_t2
                IS_CONF4 =~ ER_conf4_t1 + 1*ER_conf4_t2
                IS_CONF2 =~ ER_conf2_t1 + 1*ER_conf2_t2
                CONF1 ~~ 0*IS_CONF4 + 0*IS_CONF2
                CONF2 ~~ 0*IS_CONF4 + 0*IS_CONF2
                ER_conf3_t1 + ER_conf3_t2 ~ 0*1
                ER_conf2_t1 + ER_conf2_t2 ~ f*1
                ER_conf1_t1 +  ER_conf1_t2 ~ g*1
                ER_conf4_t1 + ER_conf4_t2 ~ h*1
                ER_conf5_t1 + ER_conf5_t2 ~ i*1
                ER_conf6_t1 + ER_conf6_t2 ~ j*1
                CONF1 ~ 1
                CONF2 ~ 1"

ER_CONF_2IS_scal_fit <- lavaan::sem(ER_CONF_mod_scal2, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_CONF_2IS_scal_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(ER_CONF_2IS_metr_fit, ER_CONF_2IS_scal_fit, method = "satorra.bentler.2001")
modificationindices(ER_CONF_2IS_conf_fit, sort = T)
modificationindices(ER_CONF_2IS_scal_fit, sort = T)


### Plus 3 indicator specific factor ####
### Configural invariance ###
ER_CONF_mod_conf3 <- "CONF1 =~ ER_conf3_t1 + ER_conf2_t1 + ER_conf1_t1 + ER_conf4_t1 + ER_conf5_t1 + ER_conf6_t1
                CONF2 =~ ER_conf3_t2 + ER_conf2_t2 + ER_conf1_t2 + ER_conf4_t2 + ER_conf5_t2 + ER_conf6_t2
                IS_CONF4 =~ ER_conf4_t1 + 1*ER_conf4_t2
                IS_CONF2 =~ ER_conf2_t1 + 1*ER_conf2_t2
                IS_CONF5 =~ ER_conf5_t1 + 1*ER_conf5_t2
                CONF1 ~~ 0*IS_CONF4 + 0*IS_CONF2 + 0*IS_CONF5
                CONF2 ~~ 0*IS_CONF4 + 0*IS_CONF2 + 0*IS_CONF5"


ER_CONF_3IS_conf_fit <- lavaan::sem(ER_CONF_mod_conf3, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_CONF_3IS_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

### Metric invariance ###
ER_CONF_mod_metr3 <- "CONF1 =~ ER_conf3_t1 + a*ER_conf2_t1 + b*ER_conf1_t1 + c*ER_conf4_t1 + d*ER_conf5_t1 + e*ER_conf6_t1
                CONF2 =~ ER_conf3_t2 + a*ER_conf2_t2 + b*ER_conf1_t2 + c*ER_conf4_t2 + d*ER_conf5_t2 + e*ER_conf6_t2
                IS_CONF4 =~ ER_conf4_t1 + 1*ER_conf4_t2
                IS_CONF2 =~ ER_conf2_t1 + 1*ER_conf2_t2
                IS_CONF5 =~ ER_conf5_t1 + 1*ER_conf5_t2
                CONF1 ~~ 0*IS_CONF4 + 0*IS_CONF2 + 0*IS_CONF5
                CONF2 ~~ 0*IS_CONF4 + 0*IS_CONF2 + 0*IS_CONF5"

ER_CONF_3IS_metr_fit <- lavaan::sem(ER_CONF_mod_metr3, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_CONF_3IS_metr_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(ER_CONF_3IS_conf_fit, ER_CONF_3IS_metr_fit, method = "satorra.bentler.2001")

### Scalar invariance ###
ER_CONF_mod_scal3 <- "CONF1 =~ ER_conf3_t1 + a*ER_conf2_t1 + b*ER_conf1_t1 + c*ER_conf4_t1 + d*ER_conf5_t1 + e*ER_conf6_t1
                CONF2 =~ ER_conf3_t2 + a*ER_conf2_t2 + b*ER_conf1_t2 + c*ER_conf4_t2 + d*ER_conf5_t2 + e*ER_conf6_t2
                IS_CONF4 =~ ER_conf4_t1 + 1*ER_conf4_t2
                IS_CONF2 =~ ER_conf2_t1 + 1*ER_conf2_t2
                IS_CONF5 =~ ER_conf5_t1 + 1*ER_conf5_t2
                CONF1 ~~ 0*IS_CONF4 + 0*IS_CONF2 + 0*IS_CONF5
                CONF2 ~~ 0*IS_CONF4 + 0*IS_CONF2 + 0*IS_CONF5
                ER_conf3_t1 + ER_conf3_t2 ~ 0*1
                ER_conf2_t1 + ER_conf2_t2 ~ f*1
                ER_conf1_t1 +  ER_conf1_t2 ~ g*1
                ER_conf4_t1 + ER_conf4_t2 ~ h*1
                ER_conf5_t1 + ER_conf5_t2 ~ i*1
                ER_conf6_t1 + ER_conf6_t2 ~ j*1
                CONF1 ~ 1
                CONF2 ~ 1"

ER_CONF_3IS_scal_fit <- lavaan::sem(ER_CONF_mod_scal3, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_CONF_3IS_scal_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(ER_CONF_3IS_metr_fit, ER_CONF_3IS_scal_fit, method = "satorra.bentler.2001")
modificationindices(ER_CONF_3IS_scal_fit, sort = T)
modificationindices(ER_CONF_3IS_conf_fit, sort = T)


### 2 IS and 1 method factor ####
### Configural invariance ###
ER_CONF_mod_conf12 <- "CONF1 =~ ER_conf3_t1 + ER_conf2_t1 + ER_conf1_t1 + ER_conf4_t1 + ER_conf5_t1 + ER_conf6_t1
                CONF2 =~ ER_conf3_t2 + ER_conf2_t2 + ER_conf1_t2 + ER_conf4_t2 + ER_conf5_t2 + ER_conf6_t2
                IS_CONF4 =~ ER_conf4_t1 + 1*ER_conf4_t2
                IS_CONF2 =~ ER_conf2_t1 + 1*ER_conf2_t2
                MF_CONF56 =~ ER_conf5_t1 + 1*ER_conf5_t2 + 1*ER_conf6_t1 + 1*ER_conf6_t2
                CONF1 ~~ 0*IS_CONF4 + 0*IS_CONF2 + 0*MF_CONF56
                CONF2 ~~ 0*IS_CONF4 + 0*IS_CONF2 + 0*MF_CONF56"

ER_CONF_2IS_1MF_conf_fit <- lavaan::sem(ER_CONF_mod_conf12, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_CONF_2IS_1MF_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

### Metric invariance ###
ER_CONF_mod_metr12 <- "CONF1 =~ ER_conf3_t1 + a*ER_conf2_t1 + b*ER_conf1_t1 + c*ER_conf4_t1 + d*ER_conf5_t1 + e*ER_conf6_t1
                CONF2 =~ ER_conf3_t2 + a*ER_conf2_t2 + b*ER_conf1_t2 + c*ER_conf4_t2 + d*ER_conf5_t2 + e*ER_conf6_t2
                IS_CONF4 =~ ER_conf4_t1 + 1*ER_conf4_t2
                IS_CONF2 =~ ER_conf2_t1 + 1*ER_conf2_t2
                MF_CONF56 =~ ER_conf5_t1 + 1*ER_conf5_t2 + 1*ER_conf6_t1 + 1*ER_conf6_t2
                CONF1 ~~ 0*IS_CONF4 + 0*IS_CONF2 + 0*MF_CONF56
                CONF2 ~~ 0*IS_CONF4 + 0*IS_CONF2 + 0*MF_CONF56"


ER_CONF_2IS_1MF_metr_fit <- lavaan::sem(ER_CONF_mod_metr12, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_CONF_2IS_1MF_metr_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(ER_CONF_2IS_1MF_conf_fit, ER_CONF_2IS_1MF_metr_fit, method = "satorra.bentler.2001")

### Scalar invariance ###
ER_CONF_mod_scal12 <- "CONF1 =~ ER_conf3_t1 + a*ER_conf2_t1 + b*ER_conf1_t1 + c*ER_conf4_t1 + d*ER_conf5_t1 + e*ER_conf6_t1
                CONF2 =~ ER_conf3_t2 + a*ER_conf2_t2 + b*ER_conf1_t2 + c*ER_conf4_t2 + d*ER_conf5_t2 + e*ER_conf6_t2
                IS_CONF4 =~ ER_conf4_t1 + 1*ER_conf4_t2
                IS_CONF2 =~ ER_conf2_t1 + 1*ER_conf2_t2
                MF_CONF56 =~ ER_conf5_t1 + 1*ER_conf5_t2 + 1*ER_conf6_t1 + 1*ER_conf6_t2
                CONF1 ~~ 0*IS_CONF4 + 0*IS_CONF2 + 0*MF_CONF56
                CONF2 ~~ 0*IS_CONF4 + 0*IS_CONF2 + 0*MF_CONF56
                ER_conf3_t1 + ER_conf3_t2 ~ 0*1
                ER_conf2_t1 + ER_conf2_t2 ~ f*1
                ER_conf1_t1 +  ER_conf1_t2 ~ g*1
                ER_conf4_t1 + ER_conf4_t2 ~ h*1
                ER_conf5_t1 + ER_conf5_t2 ~ i*1
                ER_conf6_t1 + ER_conf6_t2 ~ j*1
                CONF1 ~ 1
                CONF2 ~ 1"


ER_CONF_2IS_1MF_scal_fit <- lavaan::sem(ER_CONF_mod_scal12, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ER_CONF_2IS_1MF_scal_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(ER_CONF_2IS_1MF_metr_fit, ER_CONF_2IS_1MF_scal_fit, method = "satorra.bentler.2001")


# Social engagement skills ####
## 1 Leadership skill ####

### Configural invariance ###
SE_LEAD_mod_conf <- "LEAD1 =~ SE_lead3_t1 + SE_lead2_t1 + SE_lead1_t1 + SE_lead4_t1 + SE_lead5_t1 + SE_lead6_t1
                LEAD2 =~ SE_lead3_t2 + SE_lead2_t2 + SE_lead1_t2 + SE_lead4_t2 + SE_lead5_t2 + SE_lead6_t2"

SE_LEAD_conf_fit <- lavaan::sem(SE_LEAD_mod_conf, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_LEAD_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 
modificationindices(SE_LEAD_conf_fit, sort = T)



### Plus 1 indicator specific factors ####
### Configural invariance ###

SE_LEAD_mod_conf1 <- "LEAD1 =~ SE_lead3_t1 + SE_lead2_t1 + SE_lead1_t1 + SE_lead4_t1 + SE_lead5_t1 + SE_lead6_t1
                LEAD2 =~ SE_lead3_t2 + SE_lead2_t2 + SE_lead1_t2 + SE_lead4_t2 + SE_lead5_t2 + SE_lead6_t2
                IS_LEAD5 =~ SE_lead5_t1 + 1*SE_lead5_t2
                LEAD1 ~~ 0*IS_LEAD5
                LEAD2 ~~ 0*IS_LEAD5"


SE_LEAD_1IS_conf_fit <- lavaan::sem(SE_LEAD_mod_conf1, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_LEAD_1IS_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 
modificationindices(SE_LEAD_1IS_conf_fit, sort = T)

### Metric invariance ###
SE_LEAD_mod_metr1 <- "LEAD1 =~ SE_lead3_t1 + a*SE_lead2_t1 + b*SE_lead1_t1 + c*SE_lead4_t1 + d*SE_lead5_t1 + e*SE_lead6_t1
                LEAD2 =~ SE_lead3_t2 + a*SE_lead2_t2 + b*SE_lead1_t2 + c*SE_lead4_t2 + d*SE_lead5_t2 + e*SE_lead6_t2
                IS_LEAD5 =~ SE_lead5_t1 + 1*SE_lead5_t2
                LEAD1 ~~ 0*IS_LEAD5
                LEAD2 ~~ 0*IS_LEAD5"



SE_LEAD_1IS_metr_fit <- lavaan::sem(SE_LEAD_mod_metr1, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_LEAD_1IS_metr_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(SE_LEAD_1IS_conf_fit, SE_LEAD_1IS_metr_fit, method = "satorra.bentler.2001")


### Scalar invariance ###
SE_LEAD_mod_scal1 <- "LEAD1 =~ SE_lead3_t1 + a*SE_lead2_t1 + b*SE_lead1_t1 + c*SE_lead4_t1 + d*SE_lead5_t1 + e*SE_lead6_t1
                LEAD2 =~ SE_lead3_t2 + a*SE_lead2_t2 + b*SE_lead1_t2 + c*SE_lead4_t2 + d*SE_lead5_t2 + e*SE_lead6_t2
                IS_LEAD5 =~ SE_lead5_t1 + 1*SE_lead5_t2
                LEAD1 ~~ 0*IS_LEAD5
                LEAD2 ~~ 0*IS_LEAD5
                SE_lead3_t1 + SE_lead3_t2 ~ 0*1
                SE_lead2_t1 + SE_lead2_t2 ~ f*1
                SE_lead1_t1 + SE_lead1_t2 ~ g*1
                SE_lead4_t1 + SE_lead4_t2 ~ h*1
                SE_lead5_t1 + SE_lead5_t2 ~ i*1
                SE_lead6_t1 + SE_lead6_t2 ~ j*1
                LEAD1 ~ 1
                LEAD2 ~ 1"

SE_LEAD_1IS_scal_fit <- lavaan::sem(SE_LEAD_mod_scal1, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_LEAD_1IS_scal_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(SE_LEAD_1IS_metr_fit, SE_LEAD_1IS_scal_fit, method = "satorra.bentler.2001")
modificationindices(SE_LEAD_conf_fit, sort = T)

### Plus 2 indicator specific factors ####
### Configural invariance ###

SE_LEAD_mod_conf2 <- "LEAD1 =~ SE_lead3_t1 + SE_lead2_t1 + SE_lead1_t1 + SE_lead4_t1 + SE_lead5_t1 + SE_lead6_t1
                LEAD2 =~ SE_lead3_t2 + SE_lead2_t2 + SE_lead1_t2 + SE_lead4_t2 + SE_lead5_t2 + SE_lead6_t2
                IS_LEAD5 =~ SE_lead5_t1 + 1*SE_lead5_t2
                IS_LEAD4 =~ SE_lead4_t1 + 1*SE_lead4_t2
                LEAD1 ~~ 0*IS_LEAD5 + 0*IS_LEAD4
                LEAD2 ~~ 0*IS_LEAD5 + 0*IS_LEAD4"


SE_LEAD_2IS_conf_fit <- lavaan::sem(SE_LEAD_mod_conf2, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_LEAD_2IS_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

### Metric invariance ###
SE_LEAD_mod_metr2 <- "LEAD1 =~ SE_lead3_t1 + a*SE_lead2_t1 + b*SE_lead1_t1 + c*SE_lead4_t1 + d*SE_lead5_t1 + e*SE_lead6_t1
                LEAD2 =~ SE_lead3_t2 + a*SE_lead2_t2 + b*SE_lead1_t2 + c*SE_lead4_t2 + d*SE_lead5_t2 + e*SE_lead6_t2
                IS_LEAD5 =~ SE_lead5_t1 + 1*SE_lead5_t2
                IS_LEAD4 =~ SE_lead4_t1 + 1*SE_lead4_t2
                LEAD1 ~~ 0*IS_LEAD5 + 0*IS_LEAD4
                LEAD2 ~~ 0*IS_LEAD5 + 0*IS_LEAD4"

SE_LEAD_2IS_metr_fit <- lavaan::sem(SE_LEAD_mod_metr2, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_LEAD_2IS_metr_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(SE_LEAD_2IS_conf_fit, SE_LEAD_2IS_metr_fit, method = "satorra.bentler.2001")

### Scalar invariance ###
SE_LEAD_mod_scal2 <- "LEAD1 =~ SE_lead3_t1 + a*SE_lead2_t1 + b*SE_lead1_t1 + c*SE_lead4_t1 + d*SE_lead5_t1 + e*SE_lead6_t1
                LEAD2 =~ SE_lead3_t2 + a*SE_lead2_t2 + b*SE_lead1_t2 + c*SE_lead4_t2 + d*SE_lead5_t2 + e*SE_lead6_t2
                IS_LEAD5 =~ SE_lead5_t1 + 1*SE_lead5_t2
                IS_LEAD4 =~ SE_lead4_t1 + 1*SE_lead4_t2
                LEAD1 ~~ 0*IS_LEAD5 + 0*IS_LEAD4
                LEAD2 ~~ 0*IS_LEAD5 + 0*IS_LEAD4
                SE_lead3_t1 + SE_lead3_t2 ~ 0*1
                SE_lead2_t1 + SE_lead2_t2 ~ f*1
                SE_lead1_t1 + SE_lead1_t2 ~ g*1
                SE_lead4_t1 + SE_lead4_t2 ~ h*1
                SE_lead5_t1 + SE_lead5_t2 ~ i*1
                SE_lead6_t1 + SE_lead6_t2 ~ j*1
                LEAD1 ~ 1
                LEAD2 ~ 1"

SE_LEAD_2IS_scal_fit <- lavaan::sem(SE_LEAD_mod_scal2, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_LEAD_2IS_scal_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(SE_LEAD_2IS_metr_fit, SE_LEAD_2IS_scal_fit, method = "satorra.bentler.2001")
modificationindices(SE_LEAD_2IS_scal_fit, sort = T)
modificationindices(SE_LEAD_2IS_conf_fit, sort = T)

### Plus 3 indicator specific factors ####
### Configural invariance ###

SE_LEAD_mod_conf3 <- "LEAD1 =~ SE_lead3_t1 + SE_lead2_t1 + SE_lead1_t1 + SE_lead4_t1 + SE_lead5_t1 + SE_lead6_t1
                LEAD2 =~ SE_lead3_t2 + SE_lead2_t2 + SE_lead1_t2 + SE_lead4_t2 + SE_lead5_t2 + SE_lead6_t2
                IS_LEAD5 =~ SE_lead5_t1 + 1*SE_lead5_t2
                IS_LEAD4 =~ SE_lead4_t1 + 1*SE_lead4_t2
                IS_LEAD6 =~ SE_lead6_t1 + 1*SE_lead6_t2
                LEAD1 ~~ 0*IS_LEAD5 + 0*IS_LEAD4 + 0*IS_LEAD6
                LEAD2 ~~ 0*IS_LEAD5 + 0*IS_LEAD4 + 0*IS_LEAD6"

SE_LEAD_3IS_conf_fit <- lavaan::sem(SE_LEAD_mod_conf3, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_LEAD_3IS_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

### Metric invariance ###
SE_LEAD_mod_metr3 <- "LEAD1 =~ SE_lead3_t1 + a*SE_lead2_t1 + b*SE_lead1_t1 + c*SE_lead4_t1 + d*SE_lead5_t1 + e*SE_lead6_t1
                LEAD2 =~ SE_lead3_t2 + a*SE_lead2_t2 + b*SE_lead1_t2 + c*SE_lead4_t2 + d*SE_lead5_t2 + e*SE_lead6_t2
                IS_LEAD5 =~ SE_lead5_t1 + 1*SE_lead5_t2
                IS_LEAD4 =~ SE_lead4_t1 + 1*SE_lead4_t2
                IS_LEAD6 =~ SE_lead6_t1 + 1*SE_lead6_t2
                LEAD1 ~~ 0*IS_LEAD5 + 0*IS_LEAD4 + 0*IS_LEAD6
                LEAD2 ~~ 0*IS_LEAD5 + 0*IS_LEAD4 + 0*IS_LEAD6"

SE_LEAD_3IS_metr_fit <- lavaan::sem(SE_LEAD_mod_metr3, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_LEAD_3IS_metr_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(SE_LEAD_3IS_conf_fit, SE_LEAD_3IS_metr_fit, method = "satorra.bentler.2001")


### Scalar invariance ###
SE_LEAD_mod_scal3 <- "LEAD1 =~ SE_lead3_t1 + a*SE_lead2_t1 + b*SE_lead1_t1 + c*SE_lead4_t1 + d*SE_lead5_t1 + e*SE_lead6_t1
                LEAD2 =~ SE_lead3_t2 + a*SE_lead2_t2 + b*SE_lead1_t2 + c*SE_lead4_t2 + d*SE_lead5_t2 + e*SE_lead6_t2
                IS_LEAD5 =~ SE_lead5_t1 + 1*SE_lead5_t2
                IS_LEAD4 =~ SE_lead4_t1 + 1*SE_lead4_t2
                IS_LEAD6 =~ SE_lead6_t1 + 1*SE_lead6_t2
                LEAD1 ~~ 0*IS_LEAD5 + 0*IS_LEAD4 + 0*IS_LEAD6
                LEAD2 ~~ 0*IS_LEAD5 + 0*IS_LEAD4 + 0*IS_LEAD6
                SE_lead3_t1 + SE_lead3_t2 ~ 0*1
                SE_lead2_t1 + SE_lead2_t2 ~ f*1
                SE_lead1_t1 + SE_lead1_t2 ~ g*1
                SE_lead4_t1 + SE_lead4_t2 ~ h*1
                SE_lead5_t1 + SE_lead5_t2 ~ i*1
                SE_lead6_t1 + SE_lead6_t2 ~ j*1
                LEAD1 ~ 1
                LEAD2 ~ 1"

SE_LEAD_3IS_scal_fit <- lavaan::sem(SE_LEAD_mod_scal3, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_LEAD_3IS_scal_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(SE_LEAD_3IS_metr_fit, SE_LEAD_3IS_scal_fit, method = "satorra.bentler.2001")


## 2 Conversational skill ####

### Configural invariance ###
SE_CONV_mod_conf <- "CONV1 =~ SE_conv3_t1 + SE_conv2_t1 + SE_conv1_t1 + SE_conv4_t1 + SE_conv5_t1 + SE_conv6_t1
                CONV2 =~ SE_conv3_t2 + SE_conv2_t2 + SE_conv1_t2 + SE_conv4_t2 + SE_conv5_t2 + SE_conv6_t2"


SE_CONV_conf_fit <- lavaan::sem(SE_CONV_mod_conf, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_CONV_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE)


### Metric invariance ###
SE_CONV_mod_metr <- "CONV1 =~ SE_conv3_t1 + a*SE_conv2_t1 + b*SE_conv1_t1 + c*SE_conv4_t1 + d*SE_conv5_t1 + e*SE_conv6_t1
                CONV2 =~ SE_conv3_t2 + a*SE_conv2_t2 + b*SE_conv1_t2 + c*SE_conv4_t2 + d*SE_conv5_t2 + e*SE_conv6_t2"


SE_CONV_metr_fit <- lavaan::sem(SE_CONV_mod_metr, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_CONV_metr_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE)

anova(SE_CONV_conf_fit, SE_CONV_metr_fit, method = "satorra.bentler.2001")

### Scalar invariance ###
SE_CONV_mod_scal <- "CONV1 =~ SE_conv3_t1 + a*SE_conv2_t1 + b*SE_conv1_t1 + c*SE_conv4_t1 + d*SE_conv5_t1 + e*SE_conv6_t1
                CONV2 =~ SE_conv3_t2 + a*SE_conv2_t2 + b*SE_conv1_t2 + c*SE_conv4_t2 + d*SE_conv5_t2 + e*SE_conv6_t2
                SE_conv3_t1 + SE_conv3_t2 ~ 0*1
                SE_conv2_t1 + SE_conv2_t2 ~ f*1
                SE_conv1_t1 +  SE_conv1_t2 ~ g*1
                SE_conv4_t1 + SE_conv4_t2 ~ h*1
                SE_conv5_t1 + SE_conv5_t2 ~ i*1
                SE_conv6_t1 + SE_conv6_t2 ~ j*1
                CONV1 ~ 1
                CONV2 ~ 1"


SE_CONV_scal_fit <- lavaan::sem(SE_CONV_mod_scal, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_CONV_scal_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(SE_CONV_metr_fit, SE_CONV_scal_fit, method = "satorra.bentler.2001")
modificationindices(SE_CONV_scal_fit, sort = T) 
modificationindices(SE_CONV_conf_fit, sort = T) 

### Plus 1 indicator specific factor ####
### Configural invariance ###

SE_CONV_mod_conf1 <- "CONV1 =~ SE_conv5_t1 + SE_conv2_t1 + SE_conv1_t1 + SE_conv4_t1 + SE_conv3_t1 + SE_conv6_t1
                CONV2 =~ SE_conv5_t2 + SE_conv2_t2 + SE_conv1_t2 + SE_conv4_t2 + SE_conv3_t2 + SE_conv6_t2
                IS_CONV6 =~ SE_conv6_t1 + 1*SE_conv6_t2
                CONV1 ~~ 0*IS_CONV6
                CONV2 ~~ 0*IS_CONV6"


SE_CONV_1IS_conf_fit <- lavaan::sem(SE_CONV_mod_conf1, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_CONV_1IS_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

### Metric invariance ###
SE_CONV_mod_metr1 <- "CONV1 =~ SE_conv5_t1 + a*SE_conv2_t1 + b*SE_conv1_t1 + c*SE_conv4_t1 + d*SE_conv3_t1 + e*SE_conv6_t1
                CONV2 =~ SE_conv5_t2 + a*SE_conv2_t2 + b*SE_conv1_t2 + c*SE_conv4_t2 + d*SE_conv3_t2 + e*SE_conv6_t2
                IS_CONV6 =~ SE_conv6_t1 + 1*SE_conv6_t2
                CONV1 ~~ 0*IS_CONV6
                CONV2 ~~ 0*IS_CONV6"

SE_CONV_1IS_metr_fit <- lavaan::sem(SE_CONV_mod_metr1, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_CONV_1IS_metr_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(SE_CONV_1IS_conf_fit, SE_CONV_1IS_metr_fit, method = "satorra.bentler.2001")

### Scalar invariance ###
SE_CONV_mod_scal1 <- "CONV1 =~ SE_conv5_t1 + a*SE_conv2_t1 + b*SE_conv1_t1 + c*SE_conv4_t1 + d*SE_conv3_t1 + e*SE_conv6_t1
                CONV2 =~ SE_conv5_t2 + a*SE_conv2_t2 + b*SE_conv1_t2 + c*SE_conv4_t2 + d*SE_conv3_t2 + e*SE_conv6_t2
                IS_CONV6 =~ SE_conv6_t1 + 1*SE_conv6_t2
                CONV1 ~~ 0*IS_CONV6
                CONV2 ~~ 0*IS_CONV6
                SE_conv5_t1 + SE_conv5_t2 ~ 0*1
                SE_conv2_t1 + SE_conv2_t2 ~ f*1
                SE_conv1_t1 + SE_conv1_t2 ~ g*1
                SE_conv4_t1 + SE_conv4_t2 ~ h*1
                SE_conv3_t1 + SE_conv3_t2 ~ i*1
                SE_conv6_t1 + SE_conv6_t2 ~ j*1
                CONV1 ~ 1
                CONV2 ~ 1"

SE_CONV_1IS_scal_fit <- lavaan::sem(SE_CONV_mod_scal1, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_CONV_1IS_scal_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(SE_CONV_1IS_metr_fit, SE_CONV_1IS_scal_fit, method = "satorra.bentler.2001")

modificationindices(SE_CONV_1IS_scal_fit, sort = T)
modificationindices(SE_CONV_1IS_conf_fit, sort = T)

### Plus 2 indicator specific factors ####
### Configural invariance ###

SE_CONV_mod_conf2 <- "CONV1 =~ SE_conv5_t1 + SE_conv2_t1 + SE_conv1_t1 + SE_conv4_t1 + SE_conv3_t1 + SE_conv6_t1
                CONV2 =~ SE_conv5_t2 + SE_conv2_t2 + SE_conv1_t2 + SE_conv4_t2 + SE_conv3_t2 + SE_conv6_t2
                IS_CONV6 =~ SE_conv6_t1 + 1*SE_conv6_t2
                IS_CONV1 =~ SE_conv1_t1 + 1*SE_conv1_t2
                CONV1 ~~ 0*IS_CONV6 + 0*IS_CONV1
                CONV2 ~~ 0*IS_CONV6 + 0*IS_CONV1"

SE_CONV_2IS_conf_fit <- lavaan::sem(SE_CONV_mod_conf2, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_CONV_2IS_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

### Metric invariance ###
SE_CONV_mod_metr2 <- "CONV1 =~ SE_conv5_t1 + a*SE_conv2_t1 + b*SE_conv1_t1 + c*SE_conv4_t1 + d*SE_conv3_t1 + e*SE_conv6_t1
                CONV2 =~ SE_conv5_t2 + a*SE_conv2_t2 + b*SE_conv1_t2 + c*SE_conv4_t2 + d*SE_conv3_t2 + e*SE_conv6_t2
                IS_CONV6 =~ SE_conv6_t1 + 1*SE_conv6_t2
                IS_CONV1 =~ SE_conv1_t1 + 1*SE_conv1_t2
                CONV1 ~~ 0*IS_CONV6 + 0*IS_CONV1
                CONV2 ~~ 0*IS_CONV6 + 0*IS_CONV1"

SE_CONV_2IS_metr_fit <- lavaan::sem(SE_CONV_mod_metr2, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_CONV_2IS_metr_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(SE_CONV_2IS_conf_fit, SE_CONV_2IS_metr_fit, method = "satorra.bentler.2001")

### Scalar invariance ###
SE_CONV_mod_scal2 <- "CONV1 =~ SE_conv5_t1 + a*SE_conv2_t1 + b*SE_conv1_t1 + c*SE_conv4_t1 + d*SE_conv3_t1 + e*SE_conv6_t1
                CONV2 =~ SE_conv5_t2 + a*SE_conv2_t2 + b*SE_conv1_t2 + c*SE_conv4_t2 + d*SE_conv3_t2 + e*SE_conv6_t2
                IS_CONV6 =~ SE_conv6_t1 + 1*SE_conv6_t2
                IS_CONV1 =~ SE_conv1_t1 + 1*SE_conv1_t2
                CONV1 ~~ 0*IS_CONV6 + 0*IS_CONV1
                CONV2 ~~ 0*IS_CONV6 + 0*IS_CONV1
                SE_conv5_t1 + SE_conv5_t2 ~ 0*1
                SE_conv2_t1 + SE_conv2_t2 ~ f*1
                SE_conv1_t1 + SE_conv1_t2 ~ g*1
                SE_conv4_t1 + SE_conv4_t2 ~ h*1
                SE_conv3_t1 + SE_conv3_t2 ~ i*1
                SE_conv6_t1 + SE_conv6_t2 ~ j*1
                CONV1 ~ 1
                CONV2 ~ 1"

SE_CONV_2IS_scal_fit <- lavaan::sem(SE_CONV_mod_scal2, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_CONV_2IS_scal_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(SE_CONV_2IS_metr_fit, SE_CONV_2IS_scal_fit, method = "satorra.bentler.2001")
modificationindices(SE_CONV_2IS_scal_fit, sort = T)
modificationindices(SE_CONV_2IS_conf_fit, sort = T)

### Plus 3 indicator specific factors ####
### Configural invariance ###

SE_CONV_mod_conf3 <- "CONV1 =~ SE_conv5_t1 + SE_conv2_t1 + SE_conv1_t1 + SE_conv4_t1 + SE_conv3_t1 + SE_conv6_t1
                CONV2 =~ SE_conv5_t2 + SE_conv2_t2 + SE_conv1_t2 + SE_conv4_t2 + SE_conv3_t2 + SE_conv6_t2
                IS_CONV6 =~ SE_conv6_t1 + 1*SE_conv6_t2
                IS_CONV1 =~ SE_conv1_t1 + 1*SE_conv1_t2
                IS_CONV2 =~ SE_conv2_t1 + 1*SE_conv2_t2
                CONV1 ~~ 0*IS_CONV6 + 0*IS_CONV1 + 0*IS_CONV2
                CONV2 ~~ 0*IS_CONV6 + 0*IS_CONV1 + 0*IS_CONV2"


SE_CONV_3IS_conf_fit <- lavaan::sem(SE_CONV_mod_conf3, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_CONV_3IS_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

### Metric invariance ###
SE_CONV_mod_metr3 <- "CONV1 =~ SE_conv5_t1 + a*SE_conv2_t1 + b*SE_conv1_t1 + c*SE_conv4_t1 + d*SE_conv3_t1 + e*SE_conv6_t1
                CONV2 =~ SE_conv5_t2 + a*SE_conv2_t2 + b*SE_conv1_t2 + c*SE_conv4_t2 + d*SE_conv3_t2 + e*SE_conv6_t2
                IS_CONV6 =~ SE_conv6_t1 + 1*SE_conv6_t2
                IS_CONV1 =~ SE_conv1_t1 + 1*SE_conv1_t2
                IS_CONV2 =~ SE_conv2_t1 + 1*SE_conv2_t2
                CONV1 ~~ 0*IS_CONV6 + 0*IS_CONV1 + 0*IS_CONV2
                CONV2 ~~ 0*IS_CONV6 + 0*IS_CONV1 + 0*IS_CONV2"

SE_CONV_3IS_metr_fit <- lavaan::sem(SE_CONV_mod_metr3, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_CONV_3IS_metr_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(SE_CONV_3IS_conf_fit, SE_CONV_3IS_metr_fit, method = "satorra.bentler.2001")


### Scalar invariance ###
SE_CONV_mod_scal3 <- "CONV1 =~ SE_conv5_t1 + a*SE_conv2_t1 + b*SE_conv1_t1 + c*SE_conv4_t1 + d*SE_conv3_t1 + e*SE_conv6_t1
                CONV2 =~ SE_conv5_t2 + a*SE_conv2_t2 + b*SE_conv1_t2 + c*SE_conv4_t2 + d*SE_conv3_t2 + e*SE_conv6_t2
                IS_CONV6 =~ SE_conv6_t1 + 1*SE_conv6_t2
                IS_CONV1 =~ SE_conv1_t1 + 1*SE_conv1_t2
                IS_CONV2 =~ SE_conv2_t1 + 1*SE_conv2_t2
                CONV1 ~~ 0*IS_CONV6 + 0*IS_CONV1 + 0*IS_CONV2
                CONV2 ~~ 0*IS_CONV6 + 0*IS_CONV1 + 0*IS_CONV2
                SE_conv5_t1 + SE_conv5_t2 ~ 0*1
                SE_conv2_t1 + SE_conv2_t2 ~ f*1
                SE_conv1_t1 + SE_conv1_t2 ~ g*1
                SE_conv4_t1 + SE_conv4_t2 ~ h*1
                SE_conv3_t1 + SE_conv3_t2 ~ i*1
                SE_conv6_t1 + SE_conv6_t2 ~ j*1
                CONV1 ~ 1
                CONV2 ~ 1"

SE_CONV_3IS_scal_fit <- lavaan::sem(SE_CONV_mod_scal3, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_CONV_3IS_scal_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(SE_CONV_3IS_metr_fit, SE_CONV_3IS_scal_fit, method = "satorra.bentler.2001")
#modificationindices(SE_CONV_3IS_scal_fit, sort = T)


## 3 Expressive skill ####
### Configural invariance ###
SE_EXPR_mod_conf <- "EXPR1 =~ SE_expr2_t1 + SE_expr1_t1 + SE_expr3_t1 + SE_expr4_t1 + SE_expr5_t1 + SE_expr6_t1
                EXPR2 =~ SE_expr2_t2 + SE_expr1_t2 + SE_expr3_t2 + SE_expr4_t2 + SE_expr5_t2 + SE_expr6_t2"

SE_EXPR_conf_fit <- lavaan::sem(SE_EXPR_mod_conf, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_EXPR_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

### Metric invariance ###
SE_EXPR_mod_metr <- "EXPR1 =~ SE_expr6_t1 + a*SE_expr2_t1 + b*SE_expr3_t1 + c*SE_expr4_t1 + d*SE_expr5_t1 + e*SE_expr1_t1
                EXPR2 =~ SE_expr6_t2 + a*SE_expr2_t2 + b*SE_expr3_t2 + c*SE_expr4_t2 + d*SE_expr5_t2 + e*SE_expr1_t2"


SE_EXPR_metr_fit <- lavaan::sem(SE_EXPR_mod_metr, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_EXPR_metr_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(SE_EXPR_conf_fit, SE_EXPR_metr_fit, method = "satorra.bentler.2001")

### Scalar invariance ###
SE_EXPR_mod_scal <- "EXPR1 =~ SE_expr6_t1 + a*SE_expr2_t1 + b*SE_expr3_t1 + c*SE_expr4_t1 + d*SE_expr5_t1 + e*SE_expr1_t1
                EXPR2 =~ SE_expr6_t2 + a*SE_expr2_t2 + b*SE_expr3_t2 + c*SE_expr4_t2 + d*SE_expr5_t2 + e*SE_expr1_t2
                SE_expr6_t1 + SE_expr6_t2 ~ 0*1
                SE_expr2_t1 + SE_expr2_t2 ~ f*1
                SE_expr3_t1 +  SE_expr3_t2 ~ g*1
                SE_expr4_t1 + SE_expr4_t2 ~ h*1
                SE_expr5_t1 + SE_expr5_t2 ~ i*1
                SE_expr1_t1 + SE_expr1_t2 ~ j*1
                EXPR1 ~ 1
                EXPR2 ~ 1"

SE_EXPR_scal_fit <- lavaan::sem(SE_EXPR_mod_scal, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_EXPR_scal_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(SE_EXPR_metr_fit, SE_EXPR_scal_fit, method = "satorra.bentler.2001")
modificationindices(SE_EXPR_scal_fit, sort = T) 
modificationindices(SE_EXPR_conf_fit, sort = T) 

### Plus 1 indicator specific factor ####
### Configural invariance ###

SE_EXPR_mod_conf1 <- "EXPR1 =~ SE_expr3_t1 + SE_expr2_t1 + SE_expr4_t1 + SE_expr5_t1 + SE_expr6_t1 + SE_expr1_t1
                EXPR2 =~ SE_expr3_t2 + SE_expr2_t2 + SE_expr4_t2 + SE_expr5_t2 + SE_expr6_t2 + SE_expr1_t2
                IS_EXPR2 =~ SE_expr2_t1 + 1*SE_expr2_t2
                EXPR1 ~~ 0*IS_EXPR2
                EXPR2 ~~ 0*IS_EXPR2"


SE_EXPR_1IS_conf_fit <- lavaan::sem(SE_EXPR_mod_conf1, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_EXPR_1IS_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

### Metric invariance ###
SE_EXPR_mod_metr1 <- "EXPR1 =~ SE_expr3_t1 + a*SE_expr2_t1 + b*SE_expr4_t1 + c*SE_expr5_t1 + d*SE_expr6_t1 + e*SE_expr1_t1
                EXPR2 =~ SE_expr3_t2 + a*SE_expr2_t2 + b*SE_expr4_t2 + c*SE_expr5_t2 + d*SE_expr6_t2 + e*SE_expr1_t2
                IS_EXPR2 =~ SE_expr2_t1 + 1*SE_expr2_t2
                EXPR1 ~~ 0*IS_EXPR2
                EXPR2 ~~ 0*IS_EXPR2"

SE_EXPR_1IS_metr_fit <- lavaan::sem(SE_EXPR_mod_metr1, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_EXPR_1IS_metr_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(SE_EXPR_1IS_conf_fit, SE_EXPR_1IS_metr_fit, method = "satorra.bentler.2001")


### Scalar invariance ###
SE_EXPR_mod_scal1 <- "EXPR1 =~ SE_expr3_t1 + a*SE_expr2_t1 + b*SE_expr4_t1 + c*SE_expr5_t1 + d*SE_expr6_t1 + e*SE_expr1_t1
                EXPR2 =~ SE_expr3_t2 + a*SE_expr2_t2 + b*SE_expr4_t2 + c*SE_expr5_t2 + d*SE_expr6_t2 + e*SE_expr1_t2
                IS_EXPR2 =~ SE_expr2_t1 + 1*SE_expr2_t2
                EXPR1 ~~ 0*IS_EXPR2
                EXPR2 ~~ 0*IS_EXPR2
                SE_expr3_t1 + SE_expr3_t2 ~ 0*1
                SE_expr2_t1 + SE_expr2_t2 ~ f*1
                SE_expr4_t1 + SE_expr4_t2 ~ g*1
                SE_expr5_t1 + SE_expr5_t2 ~ h*1
                SE_expr6_t1 + SE_expr6_t2 ~ i*1
                SE_expr1_t1 + SE_expr1_t2 ~ j*1
                EXPR1 ~ 1
                EXPR2 ~ 1"

SE_EXPR_1IS_scal_fit <- lavaan::sem(SE_EXPR_mod_scal1, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_EXPR_1IS_scal_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE)

anova(SE_EXPR_1IS_metr_fit, SE_EXPR_1IS_scal_fit, method = "satorra.bentler.2001")
modificationindices(SE_EXPR_1IS_scal_fit, sort = T)
modificationindices(SE_EXPR_1IS_conf_fit, sort = T)

### Plus 2 indicator specific factors ####
### Configural invariance ###

SE_EXPR_mod_conf2 <- "EXPR1 =~ SE_expr3_t1 + SE_expr2_t1 + SE_expr4_t1 + SE_expr5_t1 + SE_expr6_t1 + SE_expr1_t1
                EXPR2 =~ SE_expr3_t2 + SE_expr2_t2 + SE_expr4_t2 + SE_expr5_t2 + SE_expr6_t2 + SE_expr1_t2
                IS_EXPR2 =~ SE_expr2_t1 + 1*SE_expr2_t2
                IS_EXPR5 =~ SE_expr5_t1 + 1*SE_expr5_t2
                EXPR1 ~~ 0*IS_EXPR2 + 0*IS_EXPR5
                EXPR2 ~~ 0*IS_EXPR2 + 0*IS_EXPR5"


SE_EXPR_2IS_conf_fit <- lavaan::sem(SE_EXPR_mod_conf2, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_EXPR_2IS_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

### Metric invariance ###
SE_EXPR_mod_metr2 <- "EXPR1 =~ SE_expr3_t1 + a*SE_expr2_t1 + b*SE_expr4_t1 + c*SE_expr5_t1 + d*SE_expr6_t1 + e*SE_expr1_t1
                EXPR2 =~ SE_expr3_t2 + a*SE_expr2_t2 + b*SE_expr4_t2 + c*SE_expr5_t2 + d*SE_expr6_t2 + e*SE_expr1_t2
                IS_EXPR2 =~ SE_expr2_t1 + 1*SE_expr2_t2
                IS_EXPR5 =~ SE_expr5_t1 + 1*SE_expr5_t2
                EXPR1 ~~ 0*IS_EXPR2 + 0*IS_EXPR5
                EXPR2 ~~ 0*IS_EXPR2 + 0*IS_EXPR5"

SE_EXPR_2IS_metr_fit <- lavaan::sem(SE_EXPR_mod_metr2, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_EXPR_2IS_metr_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(SE_EXPR_2IS_conf_fit, SE_EXPR_2IS_metr_fit, method = "satorra.bentler.2001")

### Scalar invariance ###
SE_EXPR_mod_scal2 <- "EXPR1 =~ SE_expr3_t1 + a*SE_expr2_t1 + b*SE_expr4_t1 + c*SE_expr5_t1 + d*SE_expr6_t1 + e*SE_expr1_t1
                EXPR2 =~ SE_expr3_t2 + a*SE_expr2_t2 + b*SE_expr4_t2 + c*SE_expr5_t2 + d*SE_expr6_t2 + e*SE_expr1_t2
                IS_EXPR2 =~ SE_expr2_t1 + 1*SE_expr2_t2
                IS_EXPR5 =~ SE_expr5_t1 + 1*SE_expr5_t2
                EXPR1 ~~ 0*IS_EXPR2 + 0*IS_EXPR5
                EXPR2 ~~ 0*IS_EXPR2 + 0*IS_EXPR5
                SE_expr3_t1 + SE_expr3_t2 ~ 0*1
                SE_expr2_t1 + SE_expr2_t2 ~ f*1
                SE_expr4_t1 + SE_expr4_t2 ~ g*1
                SE_expr5_t1 + SE_expr5_t2 ~ h*1
                SE_expr6_t1 + SE_expr6_t2 ~ i*1
                SE_expr1_t1 + SE_expr1_t2 ~ j*1
                EXPR1 ~ 1
                EXPR2 ~ 1"

SE_EXPR_2IS_scal_fit <- lavaan::sem(SE_EXPR_mod_scal2, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_EXPR_2IS_scal_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(SE_EXPR_2IS_metr_fit, SE_EXPR_2IS_scal_fit, method = "satorra.bentler.2001")
modificationindices(SE_EXPR_2IS_scal_fit, sort = T)


### Plus 1 method factor: four items ####
### Configural invariance ###

SE_EXPR_mod_conf12 <- "EXPR1 =~ SE_expr2_t1 + SE_expr1_t1 + SE_expr3_t1 + SE_expr4_t1 + SE_expr5_t1 + SE_expr6_t1
                EXPR2 =~ SE_expr2_t2 + SE_expr1_t2 + SE_expr3_t2 + SE_expr4_t2 + SE_expr5_t2 + SE_expr6_t2
                MF_EXPR45 =~ SE_expr4_t1 + 1*SE_expr4_t2 + 1*SE_expr5_t1 + 1*SE_expr5_t2
                EXPR1 ~~ 0*MF_EXPR45
                EXPR2 ~~ 0*MF_EXPR45"

SE_EXPR_1MF_conf_fit <- lavaan::sem(SE_EXPR_mod_conf12, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_EXPR_1MF_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 
#modificationindices(SE_EXPR_conf_fit, sort = T)

### Metric invariance ###
SE_EXPR_mod_metr12 <- "EXPR1 =~ SE_expr2_t1 + a*SE_expr1_t1 + b*SE_expr3_t1 + c*SE_expr4_t1 + d*SE_expr5_t1 + e*SE_expr6_t1
                EXPR2 =~ SE_expr2_t2 + a*SE_expr1_t2 + b*SE_expr3_t2 + c*SE_expr4_t2 + d*SE_expr5_t2 + e*SE_expr6_t2
                MF_EXPR45 =~ SE_expr4_t1 + 1*SE_expr4_t2 + 1*SE_expr5_t1 + 1*SE_expr5_t2
                EXPR1 ~~ 0*MF_EXPR45
                EXPR2 ~~ 0*MF_EXPR45"


SE_EXPR_1MF_metr_fit <- lavaan::sem(SE_EXPR_mod_metr12, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_EXPR_1MF_metr_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(SE_EXPR_1MF_conf_fit, SE_EXPR_1MF_metr_fit, method = "satorra.bentler.2001")


### Scalar invariance ###
SE_EXPR_mod_scal12 <- "EXPR1 =~ SE_expr2_t1 + a*SE_expr1_t1 + b*SE_expr3_t1 + c*SE_expr4_t1 + d*SE_expr5_t1 + e*SE_expr6_t1
                EXPR2 =~ SE_expr2_t2 + a*SE_expr1_t2 + b*SE_expr3_t2 + c*SE_expr4_t2 + d*SE_expr5_t2 + e*SE_expr6_t2
                MF_EXPR45 =~ SE_expr4_t1 + 1*SE_expr4_t2 + 1*SE_expr5_t1 + 1*SE_expr5_t2
                EXPR1 ~~ 0*MF_EXPR45
                EXPR2 ~~ 0*MF_EXPR45
                SE_expr2_t1 + SE_expr2_t2 ~ 0*1
                SE_expr1_t1 + SE_expr1_t2 ~ f*1
                SE_expr3_t1 + SE_expr3_t2 ~ g*1
                SE_expr4_t1 + SE_expr4_t2 ~ h*1
                SE_expr5_t1 + SE_expr5_t2 ~ i*1
                SE_expr6_t1 + SE_expr6_t2 ~ j*1
                EXPR1 ~ 1
                EXPR2 ~ 1"

SE_EXPR_1MF_scal_fit <- lavaan::sem(SE_EXPR_mod_scal12, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_EXPR_1MF_scal_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(SE_EXPR_1MF_metr_fit, SE_EXPR_1MF_scal_fit, method = "satorra.bentler.2001")
#modificationindices(SE_EXPR_1MF_scal_fit, sort = T)


## 4 Persuasive skill ####

### Configural invariance ###
SE_PERS_mod_conf <- "PERS1 =~ SE_pers3_t1 + SE_pers2_t1 + SE_pers1_t1 + SE_pers4_t1 + SE_pers5_t1 + SE_pers6_t1
                PERS2 =~ SE_pers3_t2 + SE_pers2_t2 + SE_pers1_t2 + SE_pers4_t2 + SE_pers5_t2 + SE_pers6_t2"

SE_PERS_conf_fit <- lavaan::sem(SE_PERS_mod_conf, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_PERS_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 
modificationindices(SE_PERS_conf_fit, sort = T)

### Metric invariance ###
#SE_PERS_mod <- "PERS1 =~ SE_pers3_t1 + a*SE_pers2_t1 + b*SE_pers1_t1 + c*SE_pers4_t1 + d*SE_pers5_t1 + e*SE_pers6_t1
#                PERS2 =~ SE_pers3_t2 + a*SE_pers2_t2 + b*SE_pers1_t2 + c*SE_pers4_t2 + d*SE_pers5_t2 + e*SE_pers6_t2"


#SE_PERS_metr_fit <- lavaan::sem(SE_PERS_mod, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
#summary(SE_PERS_metr_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE)

#anova(SE_PERS_conf_fit, SE_PERS_metr_fit, method = "satorra.bentler.2001")

### Scalar invariance ###
#SE_PERS_mod <- "PERS1 =~ SE_pers3_t1 + a*SE_pers2_t1 + b*SE_pers1_t1 + c*SE_pers4_t1 + d*SE_pers5_t1 + e*SE_pers6_t1
#                PERS2 =~ SE_pers3_t2 + a*SE_pers2_t2 + b*SE_pers1_t2 + c*SE_pers4_t2 + d*SE_pers5_t2 + e*SE_pers6_t2
#                SE_pers3_t1 + SE_pers3_t2 ~ 0*1
#                SE_pers2_t1 + SE_pers2_t2 ~ f*1
#                SE_pers1_t1 +  SE_pers1_t2 ~ g*1
#                SE_pers4_t1 + SE_pers4_t2 ~ h*1
#                SE_pers5_t1 + SE_pers5_t2 ~ i*1
#                SE_pers6_t1 + SE_pers6_t2 ~ j*1
#                PERS1 ~ 1
#                PERS2 ~ 1"


#SE_PERS_scal_fit <- lavaan::sem(SE_PERS_mod, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
#summary(SE_PERS_scal_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 
#anova(SE_PERS_metr_fit, SE_PERS_scal_fit, method = "satorra.bentler.2001")
#modificationindices(SE_PERS_scal_fit, sort = T) # 6-6, 1-1, 2-6, 2-2

### Plus 1 indicator specific factor ####
### Configural invariance ###

SE_PERS_mod_conf1 <- "PERS1 =~ SE_pers4_t1 + SE_pers2_t1 + SE_pers1_t1 + SE_pers5_t1 + SE_pers3_t1 + SE_pers6_t1
                PERS2 =~ SE_pers4_t2 + SE_pers2_t2 + SE_pers1_t2 + SE_pers5_t2 + SE_pers3_t2 + SE_pers6_t2
                IS_PERS5 =~ SE_pers5_t1 + 1*SE_pers5_t2
                PERS1 ~~ 0*IS_PERS5
                PERS2 ~~ 0*IS_PERS5"


SE_PERS_1IS_conf_fit <- lavaan::sem(SE_PERS_mod_conf1, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_PERS_1IS_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 
modificationindices(SE_PERS_1IS_conf_fit, sort = T)

### Plus 1 method factor ####
### Configural invariance ###

SE_PERS_mod_conf12 <- "PERS1 =~ SE_pers4_t1 + SE_pers2_t1 + SE_pers1_t1 + SE_pers5_t1 + SE_pers3_t1 + SE_pers6_t1
                PERS2 =~ SE_pers4_t2 + SE_pers2_t2 + SE_pers1_t2 + SE_pers5_t2 + SE_pers3_t2 + SE_pers6_t2
                MF_PERS15 =~ SE_pers1_t1 + 1*SE_pers1_t2 + 1*SE_pers5_t1 + 1*SE_pers5_t2
                PERS1 ~~ 0*MF_PERS15
                PERS2 ~~ 0*MF_PERS15"


SE_PERS_1MF_conf_fit <- lavaan::sem(SE_PERS_mod_conf12, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_PERS_1MF_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 


### Metric invariance ###

SE_PERS_mod_metr12 <- "PERS1 =~ SE_pers4_t1 + a*SE_pers2_t1 + b*SE_pers1_t1 + c*SE_pers5_t1 + d*SE_pers3_t1 + e*SE_pers6_t1
                PERS2 =~ SE_pers4_t2 + a*SE_pers2_t2 + b*SE_pers1_t2 + c*SE_pers5_t2 + d*SE_pers3_t2 + e*SE_pers6_t2
                MF_PERS15 =~ SE_pers1_t1 + 1*SE_pers1_t2 + 1*SE_pers5_t1 + 1*SE_pers5_t2
                PERS1 ~~ 0*MF_PERS15
                PERS2 ~~ 0*MF_PERS15"

SE_PERS_1MF_metr_fit <- lavaan::sem(SE_PERS_mod_metr12, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_PERS_1MF_metr_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(SE_PERS_1MF_conf_fit, SE_PERS_1MF_metr_fit, method = "satorra.bentler.2001")

### Scalar invariance ###

SE_PERS_mod_scal12 <- "PERS1 =~ SE_pers4_t1 + a*SE_pers2_t1 + b*SE_pers1_t1 + c*SE_pers5_t1 + d*SE_pers3_t1 + e*SE_pers6_t1
                PERS2 =~ SE_pers4_t2 + a*SE_pers2_t2 + b*SE_pers1_t2 + c*SE_pers5_t2 + d*SE_pers3_t2 + e*SE_pers6_t2
                MF_PERS15 =~ SE_pers1_t1 + 1*SE_pers1_t2 + 1*SE_pers5_t1 + 1*SE_pers5_t2
                PERS1 ~~ 0*MF_PERS15
                PERS2 ~~ 0*MF_PERS15
                SE_pers4_t1 + SE_pers4_t2 ~ 0*1
                SE_pers2_t1 + SE_pers2_t2 ~ f*1
                SE_pers1_t1 + SE_pers1_t2 ~ g*1
                SE_pers5_t1 + SE_pers5_t2 ~ h*1
                SE_pers3_t1 + SE_pers3_t2 ~ i*1
                SE_pers6_t1 + SE_pers6_t2 ~ j*1
                PERS1 ~ 1
                PERS2 ~ 1"

SE_PERS_1MF_scal_fit <- lavaan::sem(SE_PERS_mod_scal12, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_PERS_1MF_scal_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(SE_PERS_1MF_metr_fit, SE_PERS_1MF_scal_fit, method = "satorra.bentler.2001")

### Plus 2 indicator specific factors####
### Configural invariance ###

SE_PERS_mod_conf2 <- "PERS1 =~ SE_pers4_t1 + SE_pers2_t1 + SE_pers1_t1 + SE_pers5_t1 + SE_pers3_t1 + SE_pers6_t1
                PERS2 =~ SE_pers4_t2 + SE_pers2_t2 + SE_pers1_t2 + SE_pers5_t2 + SE_pers3_t2 + SE_pers6_t2
                IS_PERS5 =~ SE_pers5_t1 + 1*SE_pers5_t2
                IS_PERS1 =~ SE_pers1_t1 + 1*SE_pers1_t2
                PERS1 ~~ 0*IS_PERS5 + 0*IS_PERS1
                PERS2 ~~ 0*IS_PERS5 + 0*IS_PERS1"

SE_PERS_2IS_conf_fit <- lavaan::sem(SE_PERS_mod_conf2, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_PERS_2IS_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 
modificationindices(SE_PERS_2IS_conf_fit, sort = T)

### Metric invariance ###

SE_PERS_mod_metr2 <- "PERS1 =~ SE_pers4_t1 + a*SE_pers2_t1 + b*SE_pers1_t1 + c*SE_pers5_t1 + d*SE_pers3_t1 + e*SE_pers6_t1
                PERS2 =~ SE_pers4_t2 + a*SE_pers2_t2 + b*SE_pers1_t2 + c*SE_pers5_t2 + d*SE_pers3_t2 + e*SE_pers6_t2
                IS_PERS5 =~ SE_pers5_t1 + 1*SE_pers5_t2
                IS_PERS1 =~ SE_pers1_t1 + 1*SE_pers1_t2
                PERS1 ~~ 0*IS_PERS5 + 0*IS_PERS1
                PERS2 ~~ 0*IS_PERS5 + 0*IS_PERS1"

SE_PERS_2IS_metr_fit <- lavaan::sem(SE_PERS_mod_metr2, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_PERS_2IS_metr_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(SE_PERS_2IS_conf_fit, SE_PERS_2IS_metr_fit, method = "satorra.bentler.2001")

### Full invariance ###

SE_PERS_mod_scal2 <- "PERS1 =~ SE_pers4_t1 + a*SE_pers2_t1 + b*SE_pers1_t1 + c*SE_pers5_t1 + d*SE_pers3_t1 + e*SE_pers6_t1
                PERS2 =~ SE_pers4_t2 + a*SE_pers2_t2 + b*SE_pers1_t2 + c*SE_pers5_t2 + d*SE_pers3_t2 + e*SE_pers6_t2
                IS_PERS5 =~ SE_pers5_t1 + 1*SE_pers5_t2
                IS_PERS1 =~ SE_pers1_t1 + 1*SE_pers1_t2
                PERS1 ~~ 0*IS_PERS5 + 0*IS_PERS1
                PERS2 ~~ 0*IS_PERS5 + 0*IS_PERS1
                SE_pers4_t1 + SE_pers4_t2 ~ 0*1
                SE_pers2_t1 + SE_pers2_t2 ~ f*1
                SE_pers1_t1 + SE_pers1_t2 ~ g*1
                SE_pers5_t1 + SE_pers5_t2 ~ h*1
                SE_pers3_t1 + SE_pers3_t2 ~ i*1
                SE_pers6_t1 + SE_pers6_t2 ~ j*1
                PERS1 ~ 1
                PERS2 ~ 1"

SE_PERS_2IS_scal_fit <- lavaan::sem(SE_PERS_mod_scal2, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_PERS_2IS_scal_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(SE_PERS_2IS_metr_fit, SE_PERS_2IS_scal_fit, method = "satorra.bentler.2001")


### Plus 1 indicator specific factor & 1 method factor ####
### Configural invariance ###

SE_PERS_mod_conf13 <- "PERS1 =~ SE_pers4_t1 + SE_pers2_t1 + SE_pers1_t1 + SE_pers5_t1 + SE_pers3_t1 + SE_pers6_t1
                PERS2 =~ SE_pers4_t2 + SE_pers2_t2 + SE_pers1_t2 + SE_pers5_t2 + SE_pers3_t2 + SE_pers6_t2
                MF_PERS15 =~ SE_pers1_t1 + 1*SE_pers1_t2 + 1*SE_pers5_t1 + 1*SE_pers5_t2
                IS_PERS3 =~ SE_pers3_t1 + 1*SE_pers3_t2
                PERS1 ~~ 0*MF_PERS15 + 0*IS_PERS3
                PERS2 ~~ 0*MF_PERS15 + 0*IS_PERS3"


SE_PERS_1IS_1MF_conf_fit <- lavaan::sem(SE_PERS_mod_conf13, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_PERS_1IS_1MF_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 


### Metric invariance ###
SE_PERS_mod_metr13 <- "PERS1 =~ SE_pers4_t1 + a*SE_pers2_t1 + b*SE_pers1_t1 + c*SE_pers5_t1 + d*SE_pers3_t1 + e*SE_pers6_t1
                PERS2 =~ SE_pers4_t2 + a*SE_pers2_t2 + b*SE_pers1_t2 + c*SE_pers5_t2 + d*SE_pers3_t2 + e*SE_pers6_t2
                MF_PERS15 =~ SE_pers1_t1 + 1*SE_pers1_t2 + 1*SE_pers5_t1 + 1*SE_pers5_t2
                IS_PERS3 =~ SE_pers3_t1 + 1*SE_pers3_t2
                PERS1 ~~ 0*MF_PERS15 + 0*IS_PERS3
                PERS2 ~~ 0*MF_PERS15 + 0*IS_PERS3"

SE_PERS_1IS_1MF_metr_fit <- lavaan::sem(SE_PERS_mod_metr13, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_PERS_1IS_1MF_metr_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(SE_PERS_1IS_1MF_conf_fit, SE_PERS_1IS_1MF_metr_fit, method = "satorra.bentler.2001")


### Scalar invariance ###
SE_PERS_mod_scal13 <- "PERS1 =~ SE_pers4_t1 + a*SE_pers2_t1 + b*SE_pers1_t1 + c*SE_pers5_t1 + d*SE_pers3_t1 + e*SE_pers6_t1
                PERS2 =~ SE_pers4_t2 + a*SE_pers2_t2 + b*SE_pers1_t2 + c*SE_pers5_t2 + d*SE_pers3_t2 + e*SE_pers6_t2
                MF_PERS15 =~ SE_pers1_t1 + 1*SE_pers1_t2 + 1*SE_pers5_t1 + 1*SE_pers5_t2
                IS_PERS3 =~ SE_pers3_t1 + 1*SE_pers3_t2
                PERS1 ~~ 0*MF_PERS15 + 0*IS_PERS3
                PERS2 ~~ 0*MF_PERS15 + 0*IS_PERS3
                SE_pers4_t1 + SE_pers4_t2 ~ 0*1
                SE_pers2_t1 + SE_pers2_t2 ~ f*1
                SE_pers1_t1 + SE_pers1_t2 ~ g*1
                SE_pers5_t1 + SE_pers5_t2 ~ h*1
                SE_pers3_t1 + SE_pers3_t2 ~ i*1
                SE_pers6_t1 + SE_pers6_t2 ~ j*1
                PERS1 ~ 1
                PERS2 ~ 1"

SE_PERS_1IS_1MF_scal_fit <- lavaan::sem(SE_PERS_mod_scal13, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_PERS_1IS_1MF_scal_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(SE_PERS_1IS_1MF_metr_fit, SE_PERS_1IS_1MF_scal_fit, method = "satorra.bentler.2001")


### Plus 3 indicator specific factors ####
### Configural invariance ###

SE_PERS_mod_conf3 <- "PERS1 =~ SE_pers4_t1 + SE_pers2_t1 + SE_pers1_t1 + SE_pers5_t1 + SE_pers3_t1 + SE_pers6_t1
                PERS2 =~ SE_pers4_t2 + SE_pers2_t2 + SE_pers1_t2 + SE_pers5_t2 + SE_pers3_t2 + SE_pers6_t2
                IS_PERS5 =~ SE_pers5_t1 + 1*SE_pers5_t2
                IS_PERS3 =~ SE_pers3_t1 + 1*SE_pers3_t2
                IS_PERS1 =~ SE_pers1_t1 + 1*SE_pers1_t2
                PERS1 ~~ 0*IS_PERS5 + 0*IS_PERS3 + 0*IS_PERS1
                PERS2 ~~ 0*IS_PERS5 + 0*IS_PERS3 + 0*IS_PERS1"

SE_PERS_3IS_conf_fit <- lavaan::sem(SE_PERS_mod_conf3, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_PERS_3IS_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 


### Metric invariance ###
SE_PERS_mod_metr3 <- "PERS1 =~ SE_pers4_t1 + a*SE_pers2_t1 + b*SE_pers1_t1 + c*SE_pers5_t1 + d*SE_pers3_t1 + e*SE_pers6_t1
                PERS2 =~ SE_pers4_t2 + a*SE_pers2_t2 + b*SE_pers1_t2 + c*SE_pers5_t2 + d*SE_pers3_t2 + e*SE_pers6_t2
                IS_PERS5 =~ SE_pers5_t1 + 1*SE_pers5_t2
                IS_PERS3 =~ SE_pers3_t1 + 1*SE_pers3_t2
                IS_PERS1 =~ SE_pers1_t1 + 1*SE_pers1_t2
                PERS1 ~~ 0*IS_PERS5 + 0*IS_PERS3 + 0*IS_PERS1
                PERS2 ~~ 0*IS_PERS5 + 0*IS_PERS3 + 0*IS_PERS1"

SE_PERS_3IS_metr_fit <- lavaan::sem(SE_PERS_mod_metr3, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_PERS_3IS_metr_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(SE_PERS_3IS_conf_fit, SE_PERS_3IS_metr_fit, method = "satorra.bentler.2001")


### Scalar invariance ###
SE_PERS_mod_scal3 <- "PERS1 =~ SE_pers4_t1 + a*SE_pers2_t1 + b*SE_pers1_t1 + c*SE_pers5_t1 + d*SE_pers3_t1 + e*SE_pers6_t1
                PERS2 =~ SE_pers4_t2 + a*SE_pers2_t2 + b*SE_pers1_t2 + c*SE_pers5_t2 + d*SE_pers3_t2 + e*SE_pers6_t2
                IS_PERS5 =~ SE_pers5_t1 + 1*SE_pers5_t2
                IS_PERS3 =~ SE_pers3_t1 + 1*SE_pers3_t2
                IS_PERS1 =~ SE_pers1_t1 + 1*SE_pers1_t2
                PERS1 ~~ 0*IS_PERS5 + 0*IS_PERS3 + 0*IS_PERS1
                PERS2 ~~ 0*IS_PERS5 + 0*IS_PERS3 + 0*IS_PERS1
                SE_pers4_t1 + SE_pers4_t2 ~ 0*1
                SE_pers2_t1 + SE_pers2_t2 ~ f*1
                SE_pers1_t1 + SE_pers1_t2 ~ g*1
                SE_pers5_t1 + SE_pers5_t2 ~ h*1
                SE_pers3_t1 + SE_pers3_t2 ~ i*1
                SE_pers6_t1 + SE_pers6_t2 ~ j*1
                PERS1 ~ 1
                PERS2 ~ 1"

SE_PERS_3IS_scal_fit <- lavaan::sem(SE_PERS_mod_scal3, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(SE_PERS_3IS_scal_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 
anova(SE_PERS_3IS_metr_fit, SE_PERS_3IS_scal_fit, method = "satorra.bentler.2001")


# 2B Big Five facets ####
# Emotional stability / Neuroticism ####
## 1 Anxiety ####

### Configural invariance ###
ES_ANX_mod_conf <- "ES1 =~ EST_anx1_t1 + EST_anx2_t1 + EST_anx3_t1 + EST_anx4_t1
               ES2 =~ EST_anx1_t2 + EST_anx2_t2 + EST_anx3_t2 + EST_anx4_t2"

ES_ANX_conf_fit <- lavaan::sem(ES_ANX_mod_conf, data = data, estimator = "MLR",  missing = "fiml")
lavInspect(ES_ANX_conf_fit, "cor.lv")
summary(ES_ANX_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 
modificationindices(ES_ANX_conf_fit, sort = T)

### Plus 1 indicator-specific factor ####
### Configural invariance ###
ES_ANX_mod_conf1 <- "ANX1 =~ EST_anx4_t1 + EST_anx1_t1 + EST_anx2_t1 + EST_anx3_t1
               ANX2 =~ EST_anx4_t2 + EST_anx1_t2 + EST_anx2_t2 + EST_anx3_t2
               IS_ANX3 =~ EST_anx3_t1 + 1*EST_anx3_t2

               ANX1 ~~ 0*IS_ANX3
               ANX2 ~~ 0*IS_ANX3"

ES_ANX_1IS_conf_fit <- lavaan::sem(ES_ANX_mod_conf1, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ES_ANX_1IS_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 
modificationindices(ES_ANX_1IS_conf_fit, sort = T)


### Plus 2 indicator-specific factors ####
### Configural invariance ###
ES_ANX_mod_conf2 <- "ANX1 =~ EST_anx4_t1 + EST_anx1_t1 + EST_anx2_t1 + EST_anx3_t1
               ANX2 =~ EST_anx4_t2 + EST_anx1_t2 + EST_anx2_t2 + EST_anx3_t2
               IS_ANX3 =~ EST_anx3_t1 + 1*EST_anx3_t2
               IS_ANX1 =~ EST_anx1_t1 + 1*EST_anx1_t2
               
               ANX1 ~~ 0*IS_ANX3 + 0*IS_ANX1
               ANX2 ~~ 0*IS_ANX3 + 0*IS_ANX1"

ES_ANX_2IS_conf_fit <- lavaan::sem(ES_ANX_mod_conf2, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ES_ANX_2IS_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 


### Metric invariance ###
ES_ANX_mod_metr2 <- "ANX1 =~ EST_anx4_t1 + a*EST_anx1_t1 + b*EST_anx2_t1 + c*EST_anx3_t1
               ANX2 =~ EST_anx4_t2 + a*EST_anx1_t2 + b*EST_anx2_t2 + c*EST_anx3_t2
               IS_ANX3 =~ EST_anx3_t1 + 1*EST_anx3_t2
               IS_ANX1 =~ EST_anx1_t1 + 1*EST_anx1_t2
               ANX1 ~~ 0*IS_ANX3 + 0*IS_ANX1
               ANX2 ~~ 0*IS_ANX3 + 0*IS_ANX1"

ES_ANX_2IS_metr_fit <- lavaan::sem(ES_ANX_mod_metr2, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ES_ANX_2IS_metr_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 
anova(ES_ANX_2IS_conf_fit, ES_ANX_2IS_metr_fit, method = "satorra.bentler.2001")

### Sclalar invariance ###
ES_ANX_mod_scal2 <- "ANX1 =~ EST_anx4_t1 + a*EST_anx1_t1 + b*EST_anx2_t1 + c*EST_anx3_t1
               ANX2 =~ EST_anx4_t2 + a*EST_anx1_t2 + b*EST_anx2_t2 + c*EST_anx3_t2
               IS_ANX3 =~ EST_anx3_t1 + 1*EST_anx3_t2
               IS_ANX1 =~ EST_anx1_t1 + 1*EST_anx1_t2
               ANX1 ~~ 0*IS_ANX3 + 0*IS_ANX1
               ANX2 ~~ 0*IS_ANX3 + 0*IS_ANX1
               EST_anx4_t1 + EST_anx4_t2 ~ 0*1
               EST_anx1_t1 + EST_anx1_t2 ~ d*1
               EST_anx2_t1 + EST_anx2_t2 ~ e*1
               EST_anx3_t1 + EST_anx3_t2 ~ f*1
               ANX1 ~ 1
               ANX2 ~ 1"

ES_ANX_2IS_scal_fit <- lavaan::sem(ES_ANX_mod_scal2, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ES_ANX_2IS_scal_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(ES_ANX_2IS_metr_fit, ES_ANX_2IS_scal_fit, method = "satorra.bentler.2001")

### Plus 3 indicator-specific factors ####
### Configural invariance ###
ES_ANX_mod_conf3 <- "ANX1 =~ EST_anx4_t1 + EST_anx1_t1 + EST_anx2_t1 + EST_anx3_t1
               ANX2 =~ EST_anx4_t2 + EST_anx1_t2 + EST_anx2_t2 + EST_anx3_t2
               IS_ANX3 =~ EST_anx3_t1 + 1*EST_anx3_t2
               IS_ANX1 =~ EST_anx1_t1 + 1*EST_anx1_t2
               IS_ANX2 =~ EST_anx2_t1 + 1*EST_anx2_t2
               ANX1 ~~ 0*IS_ANX3 + 0*IS_ANX1 + 0*IS_ANX2
               ANX2 ~~ 0*IS_ANX3 + 0*IS_ANX1 + 0*IS_ANX2"

ES_ANX_3IS_conf_fit <- lavaan::sem(ES_ANX_mod_conf3, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ES_ANX_3IS_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

### Metric invariance ###
ES_ANX_mod_metr3 <- "ANX1 =~ EST_anx4_t1 + a*EST_anx1_t1 + b*EST_anx2_t1 + c*EST_anx3_t1
               ANX2 =~ EST_anx4_t2 + a*EST_anx1_t2 + b*EST_anx2_t2 + c*EST_anx3_t2
               IS_ANX3 =~ EST_anx3_t1 + 1*EST_anx3_t2
               IS_ANX1 =~ EST_anx1_t1 + 1*EST_anx1_t2
               IS_ANX2 =~ EST_anx2_t1 + 1*EST_anx2_t2
               ANX1 ~~ 0*IS_ANX3 + 0*IS_ANX1 + 0*IS_ANX2
               ANX2 ~~ 0*IS_ANX3 + 0*IS_ANX1 + 0*IS_ANX2"

ES_ANX_3IS_metr_fit <- lavaan::sem(ES_ANX_mod_metr3, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ES_ANX_3IS_metr_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(ES_ANX_3IS_conf_fit, ES_ANX_3IS_metr_fit, method = "satorra.bentler.2001")

### Scalar invariance ###
ES_ANX_mod_scal3 <- "ANX1 =~ EST_anx4_t1 + a*EST_anx1_t1 + b*EST_anx2_t1 + c*EST_anx3_t1
               ANX2 =~ EST_anx4_t2 + a*EST_anx1_t2 + b*EST_anx2_t2 + c*EST_anx3_t2
               IS_ANX3 =~ EST_anx3_t1 + 1*EST_anx3_t2
               IS_ANX1 =~ EST_anx1_t1 + 1*EST_anx1_t2
               IS_ANX2 =~ EST_anx2_t1 + 1*EST_anx2_t2
               ANX1 ~~ 0*IS_ANX3 + 0*IS_ANX1 + 0*IS_ANX2
               ANX2 ~~ 0*IS_ANX3 + 0*IS_ANX1 + 0*IS_ANX2
               EST_anx4_t1 + EST_anx4_t2 ~ 0*1
               EST_anx1_t1 + EST_anx1_t2 ~ d*1
               EST_anx2_t1 + EST_anx2_t2 ~ e*1
               EST_anx3_t1 + EST_anx3_t2 ~ f*1
               ANX1 ~ 1
               ANX2 ~ 2"


ES_ANX_3IS_scal_fit <- lavaan::sem(ES_ANX_mod_scal3, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ES_ANX_3IS_scal_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 
anova(ES_ANX_3IS_metr_fit, ES_ANX_3IS_scal_fit, method = "satorra.bentler.2001")


## 2 Depressiveness ####

### Configural invariance ###
ES_DEPR_mod_conf <- "DEPR1 =~ EST_depr1_t1 + EST_depr2_t1 + EST_depr3_t1 + EST_depr4_t1
                DEPR2 =~ EST_depr1_t2 + EST_depr2_t2 + EST_depr3_t2 + EST_depr4_t2"

ES_DEPR_conf_fit <- lavaan::sem(ES_DEPR_mod_conf, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ES_DEPR_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 
modificationindices(ES_DEPR_conf_fit, sort = T)

### Plus 1 indicator-specific factor ####
### Configural invariance ###
ES_DEPR_mod_conf1 <- "DEPR1 =~ EST_depr3_t1 + EST_depr2_t1 + EST_depr1_t1 + EST_depr4_t1
                DEPR2 =~ EST_depr3_t2 + EST_depr2_t2 + EST_depr1_t2 + EST_depr4_t2
                IS_DEPR1 =~ EST_depr1_t1 + 1*EST_depr1_t2

                DEPR1 ~~ 0*IS_DEPR1 
                DEPR2 ~~ 0*IS_DEPR1"

ES_DEPR_1IS_conf_fit <- lavaan::sem(ES_DEPR_mod_conf1, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ES_DEPR_1IS_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 
modificationindices(ES_DEPR_1IS_conf_fit, sort = T)


### Plus 2 indicator-specific factors ####
### Configural invariance ###
ES_DEPR_mod_conf2 <- "DEPR1 =~ EST_depr3_t1 + EST_depr2_t1 + EST_depr1_t1 + EST_depr4_t1
                DEPR2 =~ EST_depr3_t2 + EST_depr2_t2 + EST_depr1_t2 + EST_depr4_t2
                IS_DEPR1 =~ EST_depr1_t1 + 1*EST_depr1_t2
                IS_DEPR2 =~ EST_depr2_t1 + 1*EST_depr2_t2
                DEPR1 ~~ 0*IS_DEPR1 + 0*IS_DEPR2
                DEPR2 ~~ 0*IS_DEPR1 + 0*IS_DEPR2"

ES_DEPR_2IS_conf_fit <- lavaan::sem(ES_DEPR_mod_conf2, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ES_DEPR_2IS_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

### Metric invariance ###
ES_DEPR_mod_metr2 <- "DEPR1 =~ EST_depr3_t1 + a*EST_depr2_t1 + b*EST_depr1_t1 + c*EST_depr4_t1
                DEPR2 =~ EST_depr3_t2 + a*EST_depr2_t2 + b*EST_depr1_t2 + c*EST_depr4_t2
                IS_DEPR1 =~ EST_depr1_t1 + 1*EST_depr1_t2
                IS_DEPR2 =~ EST_depr2_t1 + 1*EST_depr2_t2
                DEPR1 ~~ 0*IS_DEPR1 + 0*IS_DEPR2
                DEPR2 ~~ 0*IS_DEPR1 + 0*IS_DEPR2"

ES_DEPR_2IS_metr_fit <- lavaan::sem(ES_DEPR_mod_metr2, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ES_DEPR_2IS_metr_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(ES_DEPR_2IS_conf_fit, ES_DEPR_2IS_metr_fit, method = "satorra.bentler.2001")

### Scalar invariance ###
ES_DEPR_mod_scal2 <- "DEPR1 =~ EST_depr3_t1 + a*EST_depr2_t1 + b*EST_depr1_t1 + c*EST_depr4_t1
                DEPR2 =~ EST_depr3_t2 + a*EST_depr2_t2 + b*EST_depr1_t2 + c*EST_depr4_t2
                IS_DEPR1 =~ EST_depr1_t1 + 1*EST_depr1_t2
                IS_DEPR2 =~ EST_depr2_t1 + 1*EST_depr2_t2
                DEPR1 ~~ 0*IS_DEPR1 + 0*IS_DEPR2
                DEPR2 ~~ 0*IS_DEPR1 + 0*IS_DEPR2
                EST_depr3_t1 + EST_depr3_t2 ~ 0*1
                EST_depr1_t1 + EST_depr1_t2 ~ d*1
                EST_depr2_t1 + EST_depr2_t2 ~ e*1
                EST_depr4_t1 + EST_depr4_t2 ~ f*1
                DEPR1 ~ 1
                DEPR2 ~ 1"

ES_DEPR_2IS_scal_fit <- lavaan::sem(ES_DEPR_mod_scal2, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ES_DEPR_2IS_scal_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE)

anova(ES_DEPR_2IS_metr_fit, ES_DEPR_2IS_scal_fit, method = "satorra.bentler.2001")
modificationindices(ES_DEPR_2IS_scal_fit, sort = T)


## 3 Emotional volatility  ####

### Configural invariance ###
ES_EMO_mod_conf <- "EMO1 =~ EST_emo1_t1 + EST_emo2_t1 + EST_emo3_t1 + EST_emo4_t1
               EMO2 =~ EST_emo1_t2 + EST_emo2_t2 + EST_emo3_t2 + EST_emo4_t2"

ES_EMO_conf_fit <- lavaan::sem(ES_EMO_mod_conf, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ES_EMO_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 
modificationindices(ES_EMO_conf_fit, sort = T)

### Plus 1 indicator-specific factor ####
### Configural invariance ###
ES_EMO_mod_conf1 <- "EMO1 =~ EST_emo3_t1 + EST_emo2_t1 + EST_emo1_t1 + EST_emo4_t1
               EMO2 =~ EST_emo3_t2 + EST_emo2_t2 + EST_emo1_t2 + EST_emo4_t2
               IS_EMO1 =~ EST_emo1_t1 + 1*EST_emo1_t2
               EMO1 ~~ 0*IS_EMO1
               EMO2 ~~ 0*IS_EMO1"

ES_EMO_1IS_conf_fit <- lavaan::sem(ES_EMO_mod_conf1, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ES_EMO_1IS_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE)
modificationindices(ES_EMO_1IS_conf_fit, sort = T) 

### Metric invariance ###
ES_EMO_mod_metr1 <- "EMO1 =~ EST_emo3_t1 + a*EST_emo2_t1 + b*EST_emo1_t1 + c*EST_emo4_t1
               EMO2 =~ EST_emo3_t2 + a*EST_emo2_t2 + b*EST_emo1_t2 + c*EST_emo4_t2
               IS_EMO1 =~ EST_emo1_t1 + 1*EST_emo1_t2
               EMO1 ~~ 0*IS_EMO1
               EMO2 ~~ 0*IS_EMO1"


ES_EMO_1IS_metr_fit <- lavaan::sem(ES_EMO_mod_metr1, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ES_EMO_1IS_metr_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(ES_EMO_1IS_conf_fit, ES_EMO_1IS_metr_fit, method = "satorra.bentler.2001")

### Scalar invariance ###
ES_EMO_mod_scal1 <- "EMO1 =~ EST_emo3_t1 + a*EST_emo2_t1 + b*EST_emo1_t1 + c*EST_emo4_t1
               EMO2 =~ EST_emo3_t2 + a*EST_emo2_t2 + b*EST_emo1_t2 + c*EST_emo4_t2
               IS_EMO1 =~ EST_emo1_t1 + 1*EST_emo1_t2
               EMO1 ~~ 0*IS_EMO1
               EMO2 ~~ 0*IS_EMO1
               EST_emo3_t1 + EST_emo3_t2 ~ 0*1
               EST_emo1_t1 + EST_emo1_t2 ~ d*1
               EST_emo2_t1 + EST_emo2_t2 ~ e*1
               EST_emo4_t1 + EST_emo4_t2 ~ f*1
               EMO1 ~ 1
               EMO2 ~ 1"


ES_EMO_1IS_scal_fit <- lavaan::sem(ES_EMO_mod_scal1, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ES_EMO_1IS_scal_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(ES_EMO_1IS_metr_fit, ES_EMO_1IS_scal_fit, method = "satorra.bentler.2001")

### Plus 2 indicator-specific factor ####
### Configural invariance ###
ES_EMO_mod_conf2 <- "EMO1 =~ EST_emo3_t1 + EST_emo2_t1 + EST_emo1_t1 + EST_emo4_t1
               EMO2 =~ EST_emo3_t2 + EST_emo2_t2 + EST_emo1_t2 + EST_emo4_t2
               IS_EMO1 =~ EST_emo1_t1 + 1*EST_emo1_t2
               IS_EMO2 =~ EST_emo2_t1 + 1*EST_emo2_t2
               EMO1 ~~ 0*IS_EMO1 + 0*IS_EMO2
               EMO2 ~~ 0*IS_EMO1 + 0*IS_EMO2"

ES_EMO_2IS_conf_fit <- lavaan::sem(ES_EMO_mod_conf2, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ES_EMO_2IS_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE)
#modificationindices(ES_EMO_2IS_conf_fit, sort = T) 


### Metric invariance ###
ES_EMO_mod_metr2 <- "EMO1 =~ EST_emo3_t1 + a*EST_emo2_t1 + b*EST_emo1_t1 + c*EST_emo4_t1
               EMO2 =~ EST_emo3_t2 + a*EST_emo2_t2 + b*EST_emo1_t2 + c*EST_emo4_t2
               IS_EMO1 =~ EST_emo1_t1 + 1*EST_emo1_t2
               IS_EMO2 =~ EST_emo2_t1 + 1*EST_emo2_t2
               EMO1 ~~ 0*IS_EMO1 + 0*IS_EMO2
               EMO2 ~~ 0*IS_EMO1 + 0*IS_EMO2"


ES_EMO_2IS_metr_fit <- lavaan::sem(ES_EMO_mod_metr2, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ES_EMO_2IS_metr_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(ES_EMO_2IS_conf_fit, ES_EMO_2IS_metr_fit, method = "satorra.bentler.2001")

### Scalar invariance ###
ES_EMO_mod_scal2 <- "EMO1 =~ EST_emo3_t1 + a*EST_emo2_t1 + b*EST_emo1_t1 + c*EST_emo4_t1
               EMO2 =~ EST_emo3_t2 + a*EST_emo2_t2 + b*EST_emo1_t2 + c*EST_emo4_t2
               IS_EMO1 =~ EST_emo1_t1 + 1*EST_emo1_t2
               IS_EMO2 =~ EST_emo2_t1 + 1*EST_emo2_t2
               EMO1 ~~ 0*IS_EMO1 + 0*IS_EMO2
               EMO2 ~~ 0*IS_EMO1 + 0*IS_EMO2
               EST_emo3_t1 + EST_emo3_t2 ~ 0*1
               EST_emo1_t1 + EST_emo1_t2 ~ d*1
               EST_emo2_t1 + EST_emo2_t2 ~ e*1
               EST_emo4_t1 + EST_emo4_t2 ~ f*1
               EMO1 ~ 1
               EMO2 ~ 1"

ES_EMO_2IS_scal_fit <- lavaan::sem(ES_EMO_mod_scal2, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(ES_EMO_2IS_scal_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(ES_EMO_2IS_metr_fit, ES_EMO_2IS_scal_fit, method = "satorra.bentler.2001")


# Extraversion ####
## 1 Energy level ####

### Configural invariance ###
EX_ENER_mod_conf <- "ENER1 =~ EX_ener1_t1 + EX_ener2_t1 + EX_ener3_t1 + EX_ener4_t1
                ENER2 =~ EX_ener1_t2 + EX_ener2_t2 + EX_ener3_t2 + EX_ener4_t2"

EX_ENER_conf_fit <- lavaan::sem(EX_ENER_mod_conf, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
lavInspect(EX_ENER_conf_fit, "cor.lv")
summary(EX_ENER_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 
modificationindices(EX_ENER_conf_fit, sort = T)


### Plus 1 indicator-specific factor ####
### Configural invariance ###
EX_ENER_mod_conf1 <- "ENER1 =~ EX_ener4_t1 + EX_ener2_t1 + EX_ener3_t1 + EX_ener1_t1
                ENER2 =~ EX_ener4_t2 + EX_ener2_t2 + EX_ener3_t2 + EX_ener1_t2
                IS_ENER3 =~ EX_ener3_t1 + 1*EX_ener3_t2

                ENER1 ~~ 0*IS_ENER3 
                ENER2 ~~ 0*IS_ENER3"

EX_ENER_1IS_conf_fit <- lavaan::sem(EX_ENER_mod_conf1, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(EX_ENER_1IS_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 
modificationindices(EX_ENER_1IS_conf_fit, sort = T)

### Plus 2 indicator-specific factors ####
### Configural invariance ###
EX_ENER_mod_conf2 <- "ENER1 =~ EX_ener4_t1 + EX_ener2_t1 + EX_ener3_t1 + EX_ener1_t1
                ENER2 =~ EX_ener4_t2 + EX_ener2_t2 + EX_ener3_t2 + EX_ener1_t2
                IS_ENER3 =~ EX_ener3_t1 + 1*EX_ener3_t2
                IS_ENER2 =~ EX_ener2_t1 + 1*EX_ener2_t2
                ENER1 ~~ 0*IS_ENER3 + 0*IS_ENER2
                ENER2 ~~ 0*IS_ENER3 + 0*IS_ENER2"

EX_ENER_2IS_conf_fit <- lavaan::sem(EX_ENER_mod_conf2, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(EX_ENER_2IS_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 
#modificationindices(EX_ENER_2IS_conf_fit, sort = T)


### Metric invariance ###
EX_ENER_mod_metr2 <- "ENER1 =~ EX_ener4_t1 + a*EX_ener2_t1 + b*EX_ener3_t1 + c*EX_ener1_t1
                ENER2 =~ EX_ener4_t2 + a*EX_ener2_t2 + b*EX_ener3_t2 + c*EX_ener1_t2
                IS_ENER2 =~ EX_ener2_t1 + 1*EX_ener2_t2
                IS_ENER3 =~ EX_ener3_t1 + 1*EX_ener3_t2
                ENER1 ~~ 0*IS_ENER2 + 0*IS_ENER3
                ENER2 ~~ 0*IS_ENER2 + 0*IS_ENER3"

EX_ENER_2IS_metr_fit <- lavaan::sem(EX_ENER_mod_metr2, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(EX_ENER_2IS_metr_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(EX_ENER_2IS_conf_fit, EX_ENER_2IS_metr_fit, method = "satorra.bentler.2001")

### Scalar invariance ###
EX_ENER_mod_scal2 <- "ENER1 =~ EX_ener4_t1 + a*EX_ener2_t1 + b*EX_ener3_t1 + c*EX_ener1_t1
                ENER2 =~ EX_ener4_t2 + a*EX_ener2_t2 + b*EX_ener3_t2 + c*EX_ener1_t2
                IS_ENER2 =~ EX_ener2_t1 + 1*EX_ener2_t2
                IS_ENER3 =~ EX_ener3_t1 + 1*EX_ener3_t2
                ENER1 ~~ 0*IS_ENER2 + 0*IS_ENER3
                ENER2 ~~ 0*IS_ENER2 + 0*IS_ENER3
                EX_ener1_t1 + EX_ener1_t2 ~ 0*1
                EX_ener2_t1 + EX_ener2_t2 ~ d*1
                EX_ener3_t1 + EX_ener3_t2 ~ e*1
                EX_ener4_t1 + EX_ener4_t2 ~ f*1
                ENER1 ~ 1
                ENER2 ~ 1"

EX_ENER_2IS_scal_fit <- lavaan::sem(EX_ENER_mod_scal2, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(EX_ENER_2IS_scal_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(EX_ENER_2IS_metr_fit, EX_ENER_2IS_scal_fit, method = "satorra.bentler.2001")

## 2 Assertiveness ####

### Configural invariance ###
EX_ASS_mod_conf <- "ASS1 =~ EX_ass1_t1 + EX_ass2_t1 + EX_ass3_t1 + EX_ass4_t1
               ASS2 =~ EX_ass1_t2 + EX_ass2_t2 + EX_ass3_t2 + EX_ass4_t2"

EX_ASS_conf_fit <- lavaan::sem(EX_ASS_mod_conf, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
lavInspect(EX_ASS_conf_fit, "cor.lv")
summary(EX_ASS_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 
modificationindices(EX_ASS_conf_fit, sort = T)

### Plus 1 indicator-specific factor ####
### Configural invariance ###
EX_ASS_mod_conf1 <- "ASS1 =~ EX_ass2_t1 + EX_ass1_t1 + EX_ass4_t1 + EX_ass3_t1
               ASS2 =~ EX_ass2_t2 + EX_ass1_t2 + EX_ass4_t2 + EX_ass3_t2
               IS_ASS1 =~ EX_ass1_t1 + 1*EX_ass1_t2
               ASS1 ~~ 0*IS_ASS1
               ASS2 ~~ 0*IS_ASS1"

EX_ASS_1IS_conf_fit <- lavaan::sem(EX_ASS_mod_conf1, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(EX_ASS_1IS_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 
modificationindices(EX_ASS_1IS_conf_fit, sort = T)


### Plus 2 indicator-specific factors ####
### Configural invariance ###
EX_ASS_mod_conf2 <- "ASS1 =~ EX_ass2_t1 + EX_ass1_t1 + EX_ass4_t1 + EX_ass3_t1
               ASS2 =~ EX_ass2_t2 + EX_ass1_t2 + EX_ass4_t2 + EX_ass3_t2
               IS_ASS3 =~ EX_ass3_t1 + 1*EX_ass3_t2
               IS_ASS1 =~ EX_ass1_t1 + 1*EX_ass1_t2
               ASS1 ~~ 0*IS_ASS3 + 0*IS_ASS1
               ASS2 ~~ 0*IS_ASS3 + 0*IS_ASS1"

EX_ASS_2IS_conf_fit <- lavaan::sem(EX_ASS_mod_conf2, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(EX_ASS_2IS_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

### Metric invariance ###
EX_ASS_mod_metr2 <- "ASS1 =~ EX_ass2_t1 + a*EX_ass1_t1 + b*EX_ass4_t1 + c*EX_ass3_t1
               ASS2 =~ EX_ass2_t2 + a*EX_ass1_t2 + b*EX_ass4_t2 + c*EX_ass3_t2
               IS_ASS3 =~ EX_ass3_t1 + 1*EX_ass3_t2
               IS_ASS1 =~ EX_ass1_t1 + 1*EX_ass1_t2
               ASS1 ~~ 0*IS_ASS3 + 0*IS_ASS1
               ASS2 ~~ 0*IS_ASS3 + 0*IS_ASS1"

EX_ASS_2IS_metr_fit <- lavaan::sem(EX_ASS_mod_metr2, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(EX_ASS_2IS_metr_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE)

anova(EX_ASS_2IS_conf_fit, EX_ASS_2IS_metr_fit, method = "satorra.bentler.2001")

### Scalar invariance ###
EX_ASS_mod_scal2 <- "ASS1 =~ EX_ass2_t1 + a*EX_ass1_t1 + b*EX_ass4_t1 + c*EX_ass3_t1
                ASS2 =~ EX_ass2_t2 + a*EX_ass1_t2 + b*EX_ass4_t2 + c*EX_ass3_t2
                IS_ASS3 =~ EX_ass3_t1 + 1*EX_ass3_t2
                IS_ASS1 =~ EX_ass1_t1 + 1*EX_ass1_t2
                ASS1 ~~ 0*IS_ASS3 + 0*IS_ASS1
                ASS2 ~~ 0*IS_ASS3 + 0*IS_ASS1
                EX_ass4_t1 + EX_ass4_t2 ~ 0*1
                EX_ass1_t1 + EX_ass1_t2 ~ d*1
                EX_ass2_t1 + EX_ass2_t2 ~ e*1
                EX_ass3_t1 + EX_ass3_t2 ~ f*1
                ASS1 ~ 1
                ASS2 ~ 1"

EX_ASS_2IS_scal_fit <- lavaan::sem(EX_ASS_mod_scal2, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(EX_ASS_2IS_scal_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 
anova(EX_ASS_2IS_metr_fit, EX_ASS_2IS_scal_fit, method = "satorra.bentler.2001")


## 3 Socialbility  ####

### Configural invariance ###
EX_SO_mod_conf <- "SO1 =~ EX_so1_t1 + EX_so2_t1 + EX_so3_t1 + EX_so4_t1
              SO2 =~ EX_so1_t2 + EX_so2_t2 + EX_so3_t2 + EX_so4_t2"

EX_SO_conf_fit <- lavaan::sem(EX_SO_mod_conf, data = data, estimator = "MLR",  missing = "fiml", meanstructure = TRUE)
lavInspect(EX_SO_conf_fit, "cor.lv")
summary(EX_SO_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE )
modificationindices(EX_SO_conf_fit, sort = T)

### Plus 1 indicator-specific factor ####
### Configural invariance ###
EX_SO_mod_conf1 <- "SO1 =~ EX_so1_t1 + EX_so2_t1 + EX_so3_t1 + EX_so4_t1
              SO2 =~ EX_so1_t2 + EX_so2_t2 + EX_so3_t2 + EX_so4_t2
              IS_SO3 =~ EX_so3_t1 + 1*EX_so3_t2
              SO1 ~~ 0*IS_SO3
              SO2 ~~ 0*IS_SO3"

EX_SO_1IS_conf_fit <- lavaan::sem(EX_SO_mod_conf1, data = data, estimator = "MLR",  missing = "fiml", meanstructure = TRUE)
summary(EX_SO_1IS_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 
modificationindices(EX_SO_1IS_conf_fit, sort = T)

### Plus 2 indicator-specific factors ####
### Configural invariance ###
EX_SO_mod_conf2 <- "SO1 =~ EX_so1_t1 + EX_so2_t1 + EX_so3_t1 + EX_so4_t1
              SO2 =~ EX_so1_t2 + EX_so2_t2 + EX_so3_t2 + EX_so4_t2
              IS_SO3 =~ EX_so3_t1 + 1*EX_so3_t2
              IS_SO2 =~ EX_so2_t1 + 1*EX_so2_t2
              SO1 ~~ 0*IS_SO3 + 0*IS_SO2
              SO2 ~~ 0*IS_SO3 + 0*IS_SO2"

EX_SO_2IS_conf_fit <- lavaan::sem(EX_SO_mod_conf2, data = data, estimator = "MLR",  missing = "fiml", meanstructure = TRUE)
summary(EX_SO_2IS_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 


### Metric invariance ###
EX_SO_mod_metr2 <- "SO1 =~ EX_so1_t1 + a*EX_so2_t1 + b*EX_so3_t1 + c*EX_so4_t1
              SO2 =~ EX_so1_t2 + a*EX_so2_t2 + b*EX_so3_t2 + c*EX_so4_t2
              IS_SO3 =~ EX_so3_t1 + 1*EX_so3_t2
              IS_SO2 =~ EX_so2_t1 + 1*EX_so2_t2
              SO1 ~~ 0*IS_SO3 + 0*IS_SO2
              SO2 ~~ 0*IS_SO3 + 0*IS_SO2"

EX_SO_2IS_metr_fit <- lavaan::sem(EX_SO_mod_metr2, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(EX_SO_2IS_metr_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(EX_SO_2IS_conf_fit, EX_SO_2IS_metr_fit, method = "satorra.bentler.2001")

### Scalar invariance ###
EX_SO_mod_scal2 <- "SO1 =~ EX_so1_t1 + a*EX_so2_t1 + b*EX_so3_t1 + c*EX_so4_t1
              SO2 =~ EX_so1_t2 + a*EX_so2_t2 + b*EX_so3_t2 + c*EX_so4_t2
              IS_SO3 =~ EX_so3_t1 + 1*EX_so3_t2
              IS_SO2 =~ EX_so2_t1 + 1*EX_so2_t2
              SO1 ~~ 0*IS_SO3 + 0*IS_SO2
              SO2 ~~ 0*IS_SO3 + 0*IS_SO2
              EX_so1_t1 + EX_so1_t2 ~ 0*1
              EX_so2_t1 + EX_so2_t2 ~ d*1
              EX_so3_t1 + EX_so3_t2 ~ e*1
              EX_so4_t1 + EX_so4_t2 ~ f*1
              SO1 ~ 1
              SO2 ~ 1"

EX_SO_2IS_scal_fit <- lavaan::sem(EX_SO_mod_scal2, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(EX_SO_2IS_scal_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

anova(EX_SO_2IS_metr_fit, EX_SO_2IS_scal_fit, method = "satorra.bentler.2001")


# END ####

rm(list = ls())

