# Title: SKIPPER - Changes in social engagement and emotional resilience skills following interventions ####
# Script: Measurement models and measurement invariance of motives across groups
# Author of the script: Maria Jalynskij


# 0 Load packages and data at T1 and T2####
library(lavaan)
library(dplyr)
library(semTools)


load("data/data.Rda")


# 1 Measurement models: Motives ####
## Achievement ####

M_ACH_mod <- "M_ACH =~ M_ACH1_t1 + M_ACH2_t1 + M_ACH3_t1 + M_ACH4_t1 + M_ACH5_t1 + M_ACH6_t1"
M_ACH_fit <- lavaan::sem(M_ACH_mod, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(M_ACH_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 
modificationindices(M_ACH_fit, sort = T) 

M_ACH_mod <- "M_ACH =~ M_ACH4_t1 + M_ACH2_t1 + M_ACH3_t1 + M_ACH1_t1 + M_ACH5_t1 + M_ACH6_t1
              M_ACH1_t1 ~~ M_ACH2_t1" 

# M_ACH1: Meine Leistung stets auf hohem Niveau halten.
# M_ACH2: Arbeit von hoher Qualität leisten.

M_ACH_fit <- lavaan::sem(M_ACH_mod, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(M_ACH_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 


## Affiliation ####
M_AFF_mod <- "M_AFF =~ M_AFF1_t1 + M_AFF2_t1 + M_AFF3_t1 + M_AFF4_t1 + M_AFF5_t1 + M_AFF6_t1"
M_AFF_fit <- lavaan::sem(M_AFF_mod, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(M_AFF_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 


## Power ####
M_PW_mod <- "M_PW =~ M_PW1_t1 + M_PW2_t1 + M_PW3_t1 + M_PW4_t1 + M_PW5_t1 + M_PW6_t1"
M_PW_fit <- lavaan::sem(M_PW_mod, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(M_PW_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 
modificationindices(M_PW_fit, sort = T)

M_PW_mod <- "M_PW =~ M_PW1_t1 + M_PW2_t1 + M_PW3_t1 + M_PW4_t1 + M_PW5_t1 + M_PW6_t1
             M_PW3_t1 ~~ M_PW5_t1"

# M_PW1: Ueber eine Gruppe oder Organisation Kontrolle ausüben zu können.
# M_PW3: Ich habe gern das Sagen.
# M_PW5: In einer Führungsposition sein, wo andere für mich arbeiten und von mir Anweisungen erhalten.

M_PW_fit <- lavaan::sem(M_PW_mod, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(M_PW_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

## Intimacy ####
M_INT_mod <- "M_INT =~ M_INT1_t1 + M_INT2_t1 + M_INT3_t1 + M_INT4_t1 + M_INT5_t1 + M_INT6_t1"
M_INT_fit <- lavaan::sem(M_INT_mod, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(M_INT_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 


## Fear ####
M_FEAR_mod <- "M_FEAR =~ M_FEAR1_t1 + M_FEAR2_t1 + M_FEAR3_t1 + M_FEAR4_t1 + M_FEAR5_t1 + M_FEAR6_t1"
M_FEAR_fit <- lavaan::sem(M_FEAR_mod, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(M_FEAR_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 
modificationindices(M_FEAR_fit, sort = T)

# M_FEAR3: Wenn ich jemanden neu kennenlerne, habe ich oft Angst, abgelehnt zu werden.
# M_FEAR5: Wenn ich Kontakt zu Fremden aufnehme und die zeigen mir die kalte Schulter, dann fühle ich mich unsicher.

M_FEAR_mod <- "M_FEAR =~ M_FEAR1_t1 + M_FEAR2_t1 + M_FEAR3_t1 + M_FEAR4_t1 + M_FEAR5_t1 + M_FEAR6_t1
               M_FEAR3_t1 ~~ M_FEAR5_t1"
M_FEAR_fit <- lavaan::sem(M_FEAR_mod, data = data, estimator = "MLR",  missing = "fiml", meanstructure = T)
summary(M_FEAR_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 


# 2 Measurement invariance across groups ####
## 2.1 Motives ####
###  Achievement motive ####
#### Measurement model ###
### Configural invariance ###

M_ACH_conf_fit <- lavaan::sem(M_ACH_mod, data = data, estimator = "MLR",  missing = "fiml", group = "group", meanstructure = T, group.label = c("0","1","2"))
summary(M_ACH_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 


### Metric invariance ###

M_ACH_metr_fit <- lavaan::sem(M_ACH_mod, data = data, estimator = "MLR",  missing = "fiml", group = "group",
                              group.equal=c("loadings"), meanstructure = T, group.label = c("0", "1", "2"))

summary(M_ACH_metr_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 
anova(M_ACH_conf_fit, M_ACH_metr_fit, method = "satorra.bentler.2001")

### Scalar invariance ###

M_ACH_scal_fit <- lavaan::sem(M_ACH_mod, data = data, estimator = "MLR",  missing = "fiml", group = "group",
                              group.equal=c("loadings", "intercepts"), meanstructure = T, group.label = c("0", "1", "2"))

summary(M_ACH_scal_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 
anova(M_ACH_metr_fit, M_ACH_scal_fit, method = "satorra.bentler.2001")


### Affiliation ####
### Configural invariance ###

M_AFF_conf_fit <- lavaan::sem(M_AFF_mod, data = data, estimator = "MLR",  missing = "fiml", group = "group", meanstructure = T, group.label = c("0","1","2"))
summary(M_AFF_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 


### Metric invariance ###
M_AFF_metr_fit <- lavaan::sem(M_AFF_mod, data = data, estimator = "MLR",  missing = "fiml", group = "group",
                              group.equal=c("loadings"), meanstructure = T, group.label = c("0", "1", "2"))

summary(M_AFF_metr_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 
anova(M_AFF_conf_fit, M_AFF_metr_fit, method = "satorra.bentler.2001")

### Scalar invariance ###

M_AFF_scal_fit <- lavaan::sem(M_AFF_mod, data = data, estimator = "MLR",  missing = "fiml", group = "group",
                              group.equal=c("loadings", "intercepts"), meanstructure = T, group.label = c("0", "1", "2"))

summary(M_AFF_scal_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 
anova(M_AFF_metr_fit, M_AFF_scal_fit, method = "satorra.bentler.2001")


### Power ####
### Configural invariance ###
#M_PW_mod <- "M_PW =~ M_PW1_t1 + M_PW2_t1 + M_PW3_t1 + M_PW4_t1 + M_PW5_t1 + M_PW6_t1"
M_PW_conf_fit <- lavaan::sem(M_PW_mod, data = data, estimator = "MLR",  missing = "fiml", group = "group", meanstructure = T, group.label = c("0","1","2"))
summary(M_PW_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

### Metric invariance ###

M_PW_metr_fit <- lavaan::sem(M_PW_mod, data = data, estimator = "MLR",  missing = "fiml", group = "group",
                             group.equal=c("loadings"), meanstructure = T, group.label = c("0", "1", "2"))

summary(M_PW_metr_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 
anova(M_PW_conf_fit, M_PW_metr_fit, method = "satorra.bentler.2001")

### Scalar invariance ###

M_PW_scal_fit <- lavaan::sem(M_PW_mod, data = data, estimator = "MLR",  missing = "fiml", group = "group",
                             group.equal=c("loadings", "intercepts"), meanstructure = T, group.label = c("0", "1", "2"))

summary(M_PW_scal_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 
anova(M_PW_metr_fit, M_PW_scal_fit, method = "satorra.bentler.2001")

### Intimacy ####
### Configural invariance ###
M_INT_conf_fit <- lavaan::sem(M_INT_mod, data = data, estimator = "MLR",  missing = "fiml", group = "group", meanstructure = T, group.label = c("0","1","2"))
summary(M_INT_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

### Metric invariance ###
M_INT_metr_fit <- lavaan::sem(M_INT_mod, data = data, estimator = "MLR",  missing = "fiml", group = "group",
                              group.equal=c("loadings"), meanstructure = T, group.label = c("0", "1", "2"))

summary(M_INT_metr_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 
anova(M_INT_conf_fit, M_INT_metr_fit, method = "satorra.bentler.2001")


### Scalar invariance ###

M_INT_scal_fit <- lavaan::sem(M_INT_mod, data = data, estimator = "MLR",  missing = "fiml", group = "group",
                              group.equal=c("loadings", "intercepts"), meanstructure = T, group.label = c("0", "1", "2"))

summary(M_INT_scal_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 
anova(M_INT_metr_fit, M_INT_scal_fit, method = "satorra.bentler.2001")


### Fear motive ####
M_FEAR_mod <- "M_FEAR =~ M_FEAR1_t1 + M_FEAR2_t1 + M_FEAR3_t1 + M_FEAR4_t1 + M_FEAR5_t1 + M_FEAR6_t1"

### Configural invariance ###

M_FEAR_conf_fit <- lavaan::sem(M_FEAR_mod, data = data, estimator = "MLR",  missing = "fiml", group = "group", meanstructure = T, group.label = c("0","1","2"))
summary(M_FEAR_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

### Metric invariance ###

M_FEAR_metr_fit <- lavaan::sem(M_FEAR_mod, data = data, estimator = "MLR",  missing = "fiml", group = "group",
                               group.equal=c("loadings"), meanstructure = T, group.label = c("0", "1", "2"))

summary(M_FEAR_metr_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 
anova(M_FEAR_conf_fit, M_FEAR_metr_fit, method = "satorra.bentler.2001")

### Scalar invariance ###

M_FEAR_scal_fit <- lavaan::sem(M_FEAR_mod, data = data, estimator = "MLR",  missing = "fiml", group = "group",
                               group.equal=c("loadings", "intercepts"), meanstructure = T, group.label = c("0", "1", "2"))

summary(M_FEAR_scal_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 
anova(M_FEAR_metr_fit, M_FEAR_scal_fit, method = "satorra.bentler.2001")

modificationindices(M_FEAR_scal_fit, sort = T)


### Configural invariance ###
M_FEAR_mod <- "M_FEAR =~ M_FEAR1_t1 + M_FEAR2_t1 + M_FEAR3_t1 + M_FEAR4_t1 + M_FEAR5_t1 + M_FEAR6_t1
               M_FEAR3_t1 ~~ M_FEAR5_t1"


M_FEAR_conf_fit <- lavaan::sem(M_FEAR_mod, data = data, estimator = "MLR",  missing = "fiml", group = "group", meanstructure = T, group.label = c("0","1","2"))
summary(M_FEAR_conf_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 

### Metric invariance ###

M_FEAR_metr_fit <- lavaan::sem(M_FEAR_mod, data = data, estimator = "MLR",  missing = "fiml", group = "group",
                               group.equal=c("loadings"), meanstructure = T, group.label = c("0", "1", "2"))

summary(M_FEAR_metr_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 
anova(M_FEAR_conf_fit, M_FEAR_metr_fit, method = "satorra.bentler.2001")

### Scalar invariance ###

M_FEAR_scal_fit <- lavaan::sem(M_FEAR_mod, data = data, estimator = "MLR",  missing = "fiml", group = "group",
                               group.equal=c("loadings", "intercepts"), meanstructure = T, group.label = c("0", "1", "2"))

summary(M_FEAR_scal_fit, fit.measures = TRUE, standardized = TRUE, rsq=TRUE) 
anova(M_FEAR_metr_fit, M_FEAR_scal_fit, method = "satorra.bentler.2001")



# END ####
rm(list = ls())
