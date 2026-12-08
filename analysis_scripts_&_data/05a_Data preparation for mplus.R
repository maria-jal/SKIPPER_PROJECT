# Title: SKIPPER - Changes in social engagement and emotional resilience skills following interventions ####
# Script: Data preparation for mplus
# Author of the script: Maria Jalynskij


# 0) Load data and packages ####

# Load packages
library(MplusAutomation)

# Load data
load("data/data.Rda")
data <- subset(data, subset = !is.na(group))

# 1 Prepare data for mplus ####
## Shorten the variable names ####
## 1.1 Skill domains ####

### Emotional resilience skills #### 
names(data)[names(data) == "ER_STRE1"] <- "STRE1"
names(data)[names(data) == "ER_IMPU1"] <- "IMPU1"
names(data)[names(data) == "ER_OPTI1"] <- "OPTI1"
names(data)[names(data) == "ER_CONF1"] <- "CONF1"
names(data)[names(data) == "ER_ANGM1"] <- "ANGM1"

names(data)[names(data) == "ER_STRE2"] <- "STRE2"
names(data)[names(data) == "ER_IMPU2"] <- "IMPU2"
names(data)[names(data) == "ER_OPTI2"] <- "OPTI2"
names(data)[names(data) == "ER_CONF2"] <- "CONF2"
names(data)[names(data) == "ER_ANGM2"] <- "ANGM2"

### Social engagement skills ####
names(data)[names(data) == "SE_LEAD1"] <- "LEAD1"
names(data)[names(data) == "SE_CONV1"] <- "CONV1"
names(data)[names(data) == "SE_PERS1"] <- "PERS1"
names(data)[names(data) == "SE_EXPR1"] <- "EXPR1"

names(data)[names(data) == "SE_LEAD2"] <- "LEAD2"
names(data)[names(data) == "SE_CONV2"] <- "CONV2"
names(data)[names(data) == "SE_PERS2"] <- "PERS2"
names(data)[names(data) == "SE_EXPR2"] <- "EXPR2"


## 1.2 Skill facets ####
### Emotional resilience skills ####
#### (1) Capacity for optimism ####
names(data)[names(data) == "ER_opti1_t1"] <- "opt1_t1"
names(data)[names(data) == "ER_opti2_t1"] <- "opt2_t1"
names(data)[names(data) == "ER_opti3_t1"] <- "opt3_t1"
names(data)[names(data) == "ER_opti4_t1"] <- "opt4_t1"
names(data)[names(data) == "ER_opti5_t1"] <- "opt5_t1"
names(data)[names(data) == "ER_opti6_t1"] <- "opt6_t1"

names(data)[names(data) == "ER_opti1_t2"] <- "opt1_t2"
names(data)[names(data) == "ER_opti2_t2"] <- "opt2_t2"
names(data)[names(data) == "ER_opti3_t2"] <- "opt3_t2"
names(data)[names(data) == "ER_opti4_t2"] <- "opt4_t2"
names(data)[names(data) == "ER_opti5_t2"] <- "opt5_t2"
names(data)[names(data) == "ER_opti6_t2"] <- "opt6_t2"


#### (2) Stress regulation ####
names(data)[names(data) == "ER_stre1_t1"] <- "stre1_t1"
names(data)[names(data) == "ER_stre2_t1"] <- "stre2_t1"
names(data)[names(data) == "ER_stre3_t1"] <- "stre3_t1"
names(data)[names(data) == "ER_stre4_t1"] <- "stre4_t1"
names(data)[names(data) == "ER_stre5_t1"] <- "stre5_t1"
names(data)[names(data) == "ER_stre6_t1"] <- "stre6_t1"

names(data)[names(data) == "ER_stre1_t2"] <- "stre1_t2"
names(data)[names(data) == "ER_stre2_t2"] <- "stre2_t2"
names(data)[names(data) == "ER_stre3_t2"] <- "stre3_t2"
names(data)[names(data) == "ER_stre4_t2"] <- "stre4_t2"
names(data)[names(data) == "ER_stre5_t2"] <- "stre5_t2"
names(data)[names(data) == "ER_stre6_t2"] <- "stre6_t2"


#### (3) Anger management ####
names(data)[names(data) == "ER_angm1_t1"] <- "angm1_t1"
names(data)[names(data) == "ER_angm2_t1"] <- "angm2_t1"
names(data)[names(data) == "ER_angm3_t1"] <- "angm3_t1"
names(data)[names(data) == "ER_angm4_t1"] <- "angm4_t1"
names(data)[names(data) == "ER_angm5_t1"] <- "angm5_t1"
names(data)[names(data) == "ER_angm6_t1"] <- "angm6_t1"

names(data)[names(data) == "ER_angm1_t2"] <- "angm1_t2"
names(data)[names(data) == "ER_angm2_t2"] <- "angm2_t2"
names(data)[names(data) == "ER_angm3_t2"] <- "angm3_t2"
names(data)[names(data) == "ER_angm4_t2"] <- "angm4_t2"
names(data)[names(data) == "ER_angm5_t2"] <- "angm5_t2"
names(data)[names(data) == "ER_angm6_t2"] <- "angm6_t2"

#### (4) Impulse regulation ####
names(data)[names(data) == "ER_impu1_t1"] <- "impu1_t1"
names(data)[names(data) == "ER_impu2_t1"] <- "impu2_t1"
names(data)[names(data) == "ER_impu3_t1"] <- "impu3_t1"
names(data)[names(data) == "ER_impu4_t1"] <- "impu4_t1"
names(data)[names(data) == "ER_impu5_t1"] <- "impu5_t1"
names(data)[names(data) == "ER_impu6_t1"] <- "impu6_t1"

names(data)[names(data) == "ER_impu1_t2"] <- "impu1_t2"
names(data)[names(data) == "ER_impu2_t2"] <- "impu2_t2"
names(data)[names(data) == "ER_impu3_t2"] <- "impu3_t2"
names(data)[names(data) == "ER_impu4_t2"] <- "impu4_t2"
names(data)[names(data) == "ER_impu5_t2"] <- "impu5_t2"
names(data)[names(data) == "ER_impu6_t2"] <- "impu6_t2"


#### (5) Confidence regulation ####
names(data)[names(data) == "ER_conf1_t1"] <- "conf1_t1"
names(data)[names(data) == "ER_conf2_t1"] <- "conf2_t1"
names(data)[names(data) == "ER_conf3_t1"] <- "conf3_t1"
names(data)[names(data) == "ER_conf4_t1"] <- "conf4_t1"
names(data)[names(data) == "ER_conf5_t1"] <- "conf5_t1"
names(data)[names(data) == "ER_conf6_t1"] <- "conf6_t1"

names(data)[names(data) == "ER_conf1_t2"] <- "conf1_t2"
names(data)[names(data) == "ER_conf2_t2"] <- "conf2_t2"
names(data)[names(data) == "ER_conf3_t2"] <- "conf3_t2"
names(data)[names(data) == "ER_conf4_t2"] <- "conf4_t2"
names(data)[names(data) == "ER_conf5_t2"] <- "conf5_t2"
names(data)[names(data) == "ER_conf6_t2"] <- "conf6_t2"

### Social engagement skills ####
#### (1) Leadership skill ####
names(data)[names(data) == "SE_lead1_t1"] <- "lead1_t1"
names(data)[names(data) == "SE_lead2_t1"] <- "lead2_t1"
names(data)[names(data) == "SE_lead3_t1"] <- "lead3_t1"
names(data)[names(data) == "SE_lead4_t1"] <- "lead4_t1"
names(data)[names(data) == "SE_lead5_t1"] <- "lead5_t1"
names(data)[names(data) == "SE_lead6_t1"] <- "lead6_t1"

names(data)[names(data) == "SE_lead1_t2"] <- "lead1_t2"
names(data)[names(data) == "SE_lead2_t2"] <- "lead2_t2"
names(data)[names(data) == "SE_lead3_t2"] <- "lead3_t2"
names(data)[names(data) == "SE_lead4_t2"] <- "lead4_t2"
names(data)[names(data) == "SE_lead5_t2"] <- "lead5_t2"
names(data)[names(data) == "SE_lead6_t2"] <- "lead6_t2"

#### (2) Conversational skill ####
names(data)[names(data) == "SE_conv1_t1"] <- "conv1_t1"
names(data)[names(data) == "SE_conv2_t1"] <- "conv2_t1"
names(data)[names(data) == "SE_conv3_t1"] <- "conv3_t1"
names(data)[names(data) == "SE_conv4_t1"] <- "conv4_t1"
names(data)[names(data) == "SE_conv5_t1"] <- "conv5_t1"
names(data)[names(data) == "SE_conv6_t1"] <- "conv6_t1"

names(data)[names(data) == "SE_conv1_t2"] <- "conv1_t2"
names(data)[names(data) == "SE_conv2_t2"] <- "conv2_t2"
names(data)[names(data) == "SE_conv3_t2"] <- "conv3_t2"
names(data)[names(data) == "SE_conv4_t2"] <- "conv4_t2"
names(data)[names(data) == "SE_conv5_t2"] <- "conv5_t2"
names(data)[names(data) == "SE_conv6_t2"] <- "conv6_t2"


#### (3) Expressive skill ####
names(data)[names(data) == "SE_expr1_t1"] <- "expr1_t1"
names(data)[names(data) == "SE_expr2_t1"] <- "expr2_t1"
names(data)[names(data) == "SE_expr3_t1"] <- "expr3_t1"
names(data)[names(data) == "SE_expr4_t1"] <- "expr4_t1"
names(data)[names(data) == "SE_expr5_t1"] <- "expr5_t1"
names(data)[names(data) == "SE_expr6_t1"] <- "expr6_t1"

names(data)[names(data) == "SE_expr1_t2"] <- "expr1_t2"
names(data)[names(data) == "SE_expr2_t2"] <- "expr2_t2"
names(data)[names(data) == "SE_expr3_t2"] <- "expr3_t2"
names(data)[names(data) == "SE_expr4_t2"] <- "expr4_t2"
names(data)[names(data) == "SE_expr5_t2"] <- "expr5_t2"
names(data)[names(data) == "SE_expr6_t2"] <- "expr6_t2"

#### (4) Persuasion skill ####
names(data)[names(data) == "SE_pers1_t1"] <- "pers1_t1"
names(data)[names(data) == "SE_pers2_t1"] <- "pers2_t1"
names(data)[names(data) == "SE_pers3_t1"] <- "pers3_t1"
names(data)[names(data) == "SE_pers4_t1"] <- "pers4_t1"
names(data)[names(data) == "SE_pers5_t1"] <- "pers5_t1"
names(data)[names(data) == "SE_pers6_t1"] <- "pers6_t1"

names(data)[names(data) == "SE_pers1_t2"] <- "pers1_t2"
names(data)[names(data) == "SE_pers2_t2"] <- "pers2_t2"
names(data)[names(data) == "SE_pers3_t2"] <- "pers3_t2"
names(data)[names(data) == "SE_pers4_t2"] <- "pers4_t2"
names(data)[names(data) == "SE_pers5_t2"] <- "pers5_t2"
names(data)[names(data) == "SE_pers6_t2"] <- "pers6_t2"


## 1.3 Motive dispositions ####
### (1) Achievement motive ####
names(data)[names(data) == "M_ACH1_t1"] <- "ACH1_t1"
names(data)[names(data) == "M_ACH2_t1"] <- "ACH2_t1"
names(data)[names(data) == "M_ACH3_t1"] <- "ACH3_t1"
names(data)[names(data) == "M_ACH4_t1"] <- "ACH4_t1"
names(data)[names(data) == "M_ACH5_t1"] <- "ACH5_t1"
names(data)[names(data) == "M_ACH6_t1"] <- "ACH6_t1"

### (2) Affiliation motive ####
names(data)[names(data) == "M_AFF1_t1"] <- "AFF1_t1"
names(data)[names(data) == "M_AFF2_t1"] <- "AFF2_t1"
names(data)[names(data) == "M_AFF3_t1"] <- "AFF3_t1"
names(data)[names(data) == "M_AFF4_t1"] <- "AFF4_t1"
names(data)[names(data) == "M_AFF5_t1"] <- "AFF5_t1"
names(data)[names(data) == "M_AFF6_t1"] <- "AFF6_t1"

### (3) Fear motive ####
names(data)[names(data) == "M_FEAR1_t1"] <- "FEAR1_t1"
names(data)[names(data) == "M_FEAR2_t1"] <- "FEAR2_t1"
names(data)[names(data) == "M_FEAR3_t1"] <- "FEAR3_t1"
names(data)[names(data) == "M_FEAR4_t1"] <- "FEAR4_t1"
names(data)[names(data) == "M_FEAR5_t1"] <- "FEAR5_t1"
names(data)[names(data) == "M_FEAR6_t1"] <- "FEAR6_t1"

### (4) Power motive ####
names(data)[names(data) == "M_PW1_t1"] <- "PW1_t1"
names(data)[names(data) == "M_PW2_t1"] <- "PW2_t1"
names(data)[names(data) == "M_PW3_t1"] <- "PW3_t1"
names(data)[names(data) == "M_PW4_t1"] <- "PW4_t1"
names(data)[names(data) == "M_PW5_t1"] <- "PW5_t1"
names(data)[names(data) == "M_PW6_t1"] <- "PW6_t1"

## 1.4 Prolific variable ####
names(data)[names(data) == "prolific_e"] <- "sample"


## 1B Keep only variables that are necessary for the research questions ####
data1 <- subset(data, select = c(groupER, groupSE, sample,                     
                                 
                                 STRE1, IMPU1, OPTI1, CONF1, ANGM1,             
                                 STRE2, IMPU2, OPTI2, CONF2, ANGM2,
                                 
                                 opt1_t1, opt2_t1, opt3_t1, opt4_t1, opt5_t1, opt6_t1,
                                 opt1_t2, opt2_t2, opt3_t2, opt4_t2, opt5_t2, opt6_t2,
                                 
                                 stre1_t1, stre2_t1, stre3_t1, stre4_t1, stre5_t1, stre6_t1,
                                 stre1_t2, stre2_t2, stre3_t2, stre4_t2, stre5_t2, stre6_t2,
                                 
                                 angm1_t1, angm2_t1, angm3_t1, angm4_t1, angm5_t1, angm6_t1,
                                 angm1_t2, angm2_t2, angm3_t2, angm4_t2, angm5_t2, angm6_t2,
                                 
                                 impu1_t1, impu2_t1, impu3_t1, impu4_t1, impu5_t1, impu6_t1,
                                 impu1_t2, impu2_t2, impu3_t2, impu4_t2, impu5_t2, impu6_t2,
                                 
                                 conf1_t1, conf2_t1, conf3_t1, conf4_t1, conf5_t1, conf6_t1,
                                 conf1_t2, conf2_t2, conf3_t2, conf4_t2, conf5_t2, conf6_t2,
                                 
                                 
                                 LEAD1, CONV1, PERS1, EXPR1,                    
                                 LEAD2, CONV2, PERS2, EXPR2,
                                 
                                 lead1_t1, lead2_t1, lead3_t1, lead4_t1, lead5_t1, lead6_t1,
                                 lead1_t2, lead2_t2, lead3_t2, lead4_t2, lead5_t2, lead6_t2,
                                 
                                 conv1_t1, conv2_t1, conv3_t1, conv4_t1, conv5_t1, conv6_t1,
                                 conv1_t2, conv2_t2, conv3_t2, conv4_t2, conv5_t2, conv6_t2,
                                 
                                 expr1_t1, expr2_t1, expr3_t1, expr4_t1, expr5_t1, expr6_t1,
                                 expr1_t2, expr2_t2, expr3_t2, expr4_t2, expr5_t2, expr6_t2,
                                 
                                 pers1_t1, pers2_t1, pers3_t1, pers4_t1, pers5_t1, pers6_t1,
                                 pers1_t2, pers2_t2, pers3_t2, pers4_t2, pers5_t2, pers6_t2,
                                 
                                 ACH1_t1, ACH2_t1, ACH3_t1, ACH4_t1, ACH5_t1, ACH6_t1,
                                 AFF1_t1, AFF2_t1, AFF3_t1, AFF4_t1, AFF5_t1, AFF6_t1,
                                 FEAR1_t1, FEAR2_t1, FEAR3_t1, FEAR4_t1, FEAR5_t1, FEAR6_t1,
                                 PW1_t1, PW2_t1, PW3_t1, PW4_t1, PW5_t1, PW6_t1))


# 2 Prepare data for mplus ####

data1[is.na(data1)] <- -999

prepareMplusData(data1, filename = "Mplus/data.dat")

# END ####
rm(list = ls())


