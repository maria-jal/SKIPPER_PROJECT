# Title: SKIPPER - Main study ####
# Script: Descriptive statistics
# Author: [removed]


# 0 Load packages and data at T1 ####
## Load packages
packages <- c("readr", "tidyverse", "purrr", "psych", "dplyr", "lavaan", "openxlsx", "lubridate")
lapply(packages, library, character.only = TRUE)
rm(packages)

## Load data
load("data/data.Rda")


# 1 Demographics and training preferences####
## 1A Age, sex, state

## Age ####
describe(subset(data, select = age, subset = participated_t1 == 1 & (!is.na(IN_cult6_t1) | !is.na(AG_tru4_t1) | !is.na(M_ACH6_t1))))
describe(subset(data, select = age, subset = !is.na(group))) 

describe(subset(data, select = age, subset = (group == 0 & participated_t1 == 1)))
describe(subset(data, select = age, subset = (group == 1 & participated_t1 == 1))) 
describe(subset(data, select = age, subset = (group == 2 & participated_t1 == 1)))


## sex ####
# 1 = male, 2 = female, 3 = diverse
round(prop.table(table(subset(data, select = sex, subset =  participated_t1 == 1  & (!is.na(data$IN_cult6_t1) | !is.na(AG_tru4_t1) | !is.na(M_ACH6_t1)))))*100,2)
round(prop.table(table(subset(data, select = sex, subset =  !is.na(group))))*100,2)

round(prop.table(table(subset(data, select = sex, subset = (group == 0 & participated_t1 == 1))))*100,2)
round(prop.table(table(subset(data, select = sex, subset = (group == 1 & participated_t1 == 1))))*100,2)
round(prop.table(table(subset(data, select = sex, subset = (group == 2 & participated_t1 == 1))))*100,2)


## marital status ####
round(prop.table(table(subset(data, select = marital, subset =  participated_t1 == 1  & (!is.na(IN_cult6_t1) | !is.na(AG_tru4_t1) | !is.na(M_ACH6_t1)))))*100,2)
round(prop.table(table(subset(data, select = marital, subset =  !is.na(group))))*100,2)

round(prop.table(table(subset(data, select = marital, subset = (group == 0 & participated_t1 == 1))))*100, 2)
round(prop.table(table(subset(data, select = marital, subset = (group == 1 & participated_t1 == 1))))*100, 2)
round(prop.table(table(subset(data, select = marital, subset = (group == 2 & participated_t1 == 1))))*100, 2)


## relationship and cohabitation status ####
# 1 = yes, 2 = no
round(prop.table(table(subset(data, select = relation_status, subset = participated_t1 == 1  & (!is.na(IN_cult6_t1) | !is.na(AG_tru4_t1) | !is.na(M_ACH6_t1)))))*100,2) # 1 = y, 2 = n
round(prop.table(table(subset(data, select = relation_cohab, subset = participated_t1 == 1 & (!is.na(IN_cult6_t1) | !is.na(AG_tru4_t1) | !is.na(M_ACH6_t1)))))*100,2) 

round(prop.table(table(subset(data, select = relation_status, subset = !is.na(group))))*100,2) # 1 = y, 2 = n
round(prop.table(table(subset(data, select = relation_cohab, subset = !is.na(group))))*100,2) 

round(prop.table(table(subset(data, select = relation_status, subset = (group == 0 & participated_t1 == 1))))*100,2)
round(prop.table(table(subset(data, select = relation_cohab, subset = (group == 0 & participated_t1 == 1))))*100,2) 

round(prop.table(table(subset(data, select = relation_status, subset = (group == 1 & participated_t1 == 1))))*100,2)
round(prop.table(table(subset(data, select = relation_cohab, subset = (group == 1 & participated_t1 == 1))))*100,2) 

round(prop.table(table(subset(data, select = relation_status, subset = (group == 2 & participated_t1 == 1))))*100,2)
round(prop.table(table(subset(data, select = relation_cohab, subset = (group == 2 & participated_t1 == 1))))*100,2) 



## Education and employment status ####
## Highest educational level
round(prop.table(table(subset(data, select = edu, subset =  participated_t1 == 1 & (!is.na(IN_cult6_t1) | !is.na(AG_tru4_t1) | !is.na(M_ACH6_t1)))))*100,2)
round(prop.table(table(subset(data, select = edu, subset =  !is.na(group) & participated_t1 == 1)))*100,2)

round(prop.table(table(subset(data, select = edu, subset = (group == 0 & participated_t1 == 1))))*100,2)
round(prop.table(table(subset(data, select = edu, subset = (group == 1 & participated_t1 == 1))))*100,2)
round(prop.table(table(subset(data, select = edu, subset = (group == 2 & participated_t1 == 1))))*100,2)


## Employment status ####
round(prop.table(table(subset(data, select = status, subset =  participated_t1 == 1 & (!is.na(IN_cult6_t1) | !is.na(AG_tru4_t1) | !is.na(M_ACH6_t1)))))*100,2)
round(prop.table(table(subset(data, select = status, subset =  !is.na(group))))*100,2)

round(prop.table(table(subset(data, select = status, subset = (group == 0 & participated_t1 == 1))))*100,2)
round(prop.table(table(subset(data, select = status, subset = (group == 1 & participated_t1 == 1))))*100,2)
round(prop.table(table(subset(data, select = status, subset = (group == 2 & participated_t1 == 1))))*100,2)


## State ####
data$state <- ifelse(!is.na(data$country) & is.na(data$state), 17, data$state)

round(prop.table(table(subset(data, select = state, subset =  participated_t1 == 1 & (!is.na(IN_cult6_t1) | !is.na(AG_tru4_t1) | !is.na(M_ACH6_t1)))))*100,2)
round(prop.table(table(subset(data, select = state, subset = (participated_t1 == 1 & !is.na(group)))))*100,2)

round(prop.table(table(subset(data, select = state, subset = (group == 0 & participated_t1 == 1))))*100,2)
round(prop.table(table(subset(data, select = state, subset = (group == 1 & participated_t1 == 1))))*100,2)
round(prop.table(table(subset(data, select = state, subset = (group == 2 & participated_t1 == 1))))*100,2)

# 1 = Baden-Wuerttemberg, 2 = Bavaria, 3 = Berlin, 4 = Brandenburg, 5 = Bremen
# 6 = Hamburg, 7 = Hessen, 8 = Mecklenburg-Western Pomerania, 9 = Lower Saxony, 10 = North Rjine-Westphalia
# 11 = Rhineland-Palatinate, 12 = Saarland, 13 = Saxony, 14 = Saxony-Anhalt, 15 = Schleswig-Holstein
# 16 = Thuringia, 17 = Keins davon

## Prefered training group ####
sum(!is.na(data$group))

table(data$group)
table(subset(data, select = group, subset = (group == 0)))
table(subset(data, select = group, subset = (group == 1)))
table(subset(data, select = group, subset = (group == 2)))


# 2 Descriptive statistics: Skills, traits and motives ####
## T1 ####
### Final sample (information on skill training preference available) ####
descriptives1G <- describe(
  subset(data,
         select = c(
           "age",
           "ERD1", "ER_STRE1", "ER_OPTI1", "ER_ANGM1", "ER_CONF1", "ER_IMPU1",
           "SED1", "SE_LEAD1", "SE_CONV1", "SE_EXPR1", "SE_PERS1",
           "EST1", "EST_ANX1", "EST_DEPR1", "EST_EMO1",
           "EX1", "EX_SO1", "EX_ASS1", "EX_ENER1",
           "M_ACH1", "M_AFF1", "M_PW1", "M_INT1", "M_FEAR1", 
           "ER_motivation_t1", "SE_motivation_t1"),
         subset = !is.na(group)),
  na.rm = TRUE
)

descriptives1G[, sapply(descriptives1G, is.numeric)] <-
  round(descriptives1G[, sapply(descriptives1G, is.numeric)], 2)

descriptives1G[] <- lapply(descriptives1G, function(x) {
  if (is.numeric(x)) sprintf("%.2f", x) else x
})



### CG ####
descriptives1_cg <- describe(
  subset(data,
         select = c(
           "age",
           "ERD1", "ER_STRE1", "ER_OPTI1", "ER_ANGM1", "ER_CONF1", "ER_IMPU1",
           "SED1", "SE_LEAD1", "SE_CONV1", "SE_EXPR1", "SE_PERS1",
           "EST1", "EST_ANX1", "EST_DEPR1", "EST_EMO1",
           "EX1", "EX_SO1", "EX_ASS1", "EX_ENER1",
           "M_ACH1", "M_AFF1", "M_PW1", "M_INT1", "M_FEAR1", 
           "ER_motivation_t1", "SE_motivation_t1"), subset = (group == 0)),
  na.rm = TRUE
)

descriptives1_cg[, sapply(descriptives1_cg, is.numeric)] <-
  round(descriptives1_cg[, sapply(descriptives1_cg, is.numeric)], 2)

descriptives1_cg[] <- lapply(descriptives1_cg, function(x) {
  if (is.numeric(x)) sprintf("%.2f", x) else x
})



### ER ####
descriptives1_er <- describe(
  subset(data,
         select = c(
           "age",
           "ERD1", "ER_STRE1", "ER_OPTI1", "ER_ANGM1", "ER_CONF1", "ER_IMPU1",
           "SED1", "SE_LEAD1", "SE_CONV1", "SE_EXPR1", "SE_PERS1",
           "EST1", "EST_ANX1", "EST_DEPR1", "EST_EMO1",
           "EX1", "EX_SO1", "EX_ASS1", "EX_ENER1",
           "M_ACH1", "M_AFF1", "M_PW1", "M_INT1", "M_FEAR1",
           "ER_motivation_t1"), subset = (group == 1)),
  na.rm = TRUE
)

descriptives1_er[, sapply(descriptives1_er, is.numeric)] <-
  round(descriptives1_er[, sapply(descriptives1_er, is.numeric)], 2)

descriptives1_er[] <- lapply(descriptives1_er, function(x) {
  if (is.numeric(x)) sprintf("%.2f", x) else x
})



### SE ####
descriptives1_se <- describe(
  subset(data,
         select = c(
           "age",
           "ERD1", "ER_STRE1", "ER_OPTI1", "ER_ANGM1", "ER_CONF1", "ER_IMPU1",
           "SED1", "SE_LEAD1", "SE_CONV1", "SE_EXPR1", "SE_PERS1",
           "EST1", "EST_ANX1", "EST_DEPR1", "EST_EMO1",
           "EX1", "EX_SO1", "EX_ASS1", "EX_ENER1",
           "M_ACH1", "M_AFF1", "M_PW1", "M_INT1", "M_FEAR1",
           "SE_motivation_t1"), subset = (group == 2)),
  na.rm = TRUE
)

descriptives1_se[, sapply(descriptives1_se, is.numeric)] <-
  round(descriptives1_se[, sapply(descriptives1_se, is.numeric)], 2)

descriptives1_se[] <- lapply(descriptives1_se, function(x) {
  if (is.numeric(x)) sprintf("%.2f", x) else x
})


psych::alpha(subset(data, select = c(ER_STRE1, ER_OPTI1, ER_ANGM1, ER_CONF1, ER_IMPU1), subset = ), check.keys = T, na.rm = T)
psych::alpha(subset(data, select = c(ER_stre1_t1, ER_stre2_t1, ER_stre3_t1, ER_stre4_t1, ER_stre5_t1, ER_stre6_t1), subset = ), check.keys = T)
psych::alpha(subset(data, select = c(ER_opti1_t1, ER_opti2_t1, ER_opti3_t1, ER_opti4_t1, ER_opti5_t1, ER_opti6_t1), subset = ), check.keys = T)
psych::alpha(subset(data, select = c(ER_angm1_t1, ER_angm2_t1, ER_angm3_t1, ER_angm4_t1, ER_angm5_t1, ER_angm6_t1), subset = ), check.keys = T)
psych::alpha(subset(data, select = c(ER_conf1_t1, ER_conf2_t1, ER_conf3_t1, ER_conf4_t1, ER_conf5_t1, ER_conf6_t1), subset = ), check.keys = T)
psych::alpha(subset(data, select = c(ER_impu1_t1, ER_impu2_t1, ER_impu3_t1, ER_impu4_t1, ER_impu5_t1, ER_impu6_t1), subset = ), check.keys = T)

psych::alpha(subset(data, select = c(SE_CONV1, SE_LEAD1, SE_PERS1, SE_EXPR1), subset = ), check.keys = T, na.rm = T)
psych::alpha(subset(data, select = c(SE_lead1_t1, SE_lead2_t1, SE_lead3_t1, SE_lead4_t1, SE_lead5_t1, SE_lead6_t1), subset = ), check.keys = T)
psych::alpha(subset(data, select = c(SE_conv1_t1, SE_conv2_t1, SE_conv3_t1, SE_conv4_t1, SE_conv5_t1, SE_conv6_t1), subset = ), check.keys = T)
psych::alpha(subset(data, select = c(SE_expr1_t1, SE_expr2_t1, SE_expr3_t1, SE_expr4_t1, SE_expr5_t1, SE_expr6_t1), subset = ), check.keys = T)
psych::alpha(subset(data, select = c(SE_pers1_t1, SE_pers2_t1, SE_pers3_t1, SE_pers4_t1, SE_pers5_t1, SE_pers6_t1), subset = ), check.keys = T)


psych::alpha(subset(data, select = c(EST_ANX1, EST_DEPR1, EST_EMO1), subset = ), check.keys = T, na.rm = T)
psych::alpha(subset(data, select = c(EST_anx1_t1, EST_anx2_t1, EST_anx3_t1, EST_anx4_t1), subset = ), check.keys = T, na.rm = T)
psych::alpha(subset(data, select = c(EST_depr1_t1, EST_depr2_t1, EST_depr3_t1, EST_depr4_t1), subset = ), check.keys = T, na.rm = T)
psych::alpha(subset(data, select = c(EST_emo1_t1, EST_emo2_t1, EST_emo3_t1, EST_emo4_t1), subset = ), check.keys = T, na.rm = T)


psych::alpha(subset(data, select = c(EX_SO1, EX_ASS1, EX_ENER1), subset = ), check.keys = T, na.rm = T)
psych::alpha(subset(data, select = c(EX_so1_t1, EX_so2_t1, EX_so3_t1, EX_so4_t1), subset = ), check.keys = T, na.rm = T)
psych::alpha(subset(data, select = c(EX_ass1_t1, EX_ass2_t1, EX_ass3_t1, EX_ass4_t1), subset = ), check.keys = T, na.rm = T)
psych::alpha(subset(data, select = c(EX_ener1_t1, EX_ener2_t1, EX_ener3_t1, EX_ener4_t1), subset = ), check.keys = T, na.rm = T)


psych::alpha(subset(data, select = c(M_ACH1_t1, M_ACH2_t1, M_ACH3_t1, M_ACH4_t1, M_ACH5_t1, M_ACH6_t1), subset = ), check.keys = T, na.rm = T)
psych::alpha(subset(data, select = c(M_AFF1_t1, M_AFF2_t1, M_AFF3_t1, M_AFF4_t1, M_AFF5_t1, M_AFF6_t1), subset = ), check.keys = T, na.rm = T)
psych::alpha(subset(data, select = c(M_PW1_t1, M_PW2_t1, M_PW3_t1, M_PW4_t1, M_PW5_t1, M_PW6_t1), subset = ), check.keys = T, na.rm = T)
psych::alpha(subset(data, select = c(M_INT1_t1, M_INT2_t1, M_INT3_t1, M_INT4_t1, M_INT5_t1, M_INT6_t1)), check.keys = T, na.rm = T)
psych::alpha(subset(data, select = c(M_FEAR1_t1, M_FEAR2_t1, M_FEAR3_t1, M_FEAR4_t1, M_FEAR5_t1, M_FEAR6_t1), subset = ), check.keys = T, na.rm = T)


psych::alpha(subset(data, select = c(ER_STRE1, ER_OPTI1, ER_ANGM1, ER_CONF1, ER_IMPU1), subset = !is.na(group)), check.keys = T, na.rm = T)
psych::alpha(subset(data, select = c(ER_stre1_t1, ER_stre2_t1, ER_stre3_t1, ER_stre4_t1, ER_stre5_t1, ER_stre6_t1), subset = !is.na(group)), check.keys = T)
psych::alpha(subset(data, select = c(ER_opti1_t1, ER_opti2_t1, ER_opti3_t1, ER_opti4_t1, ER_opti5_t1, ER_opti6_t1), subset = !is.na(group)), check.keys = T)
psych::alpha(subset(data, select = c(ER_angm1_t1, ER_angm2_t1, ER_angm3_t1, ER_angm4_t1, ER_angm5_t1, ER_angm6_t1), subset = !is.na(group)), check.keys = T)
psych::alpha(subset(data, select = c(ER_conf1_t1, ER_conf2_t1, ER_conf3_t1, ER_conf4_t1, ER_conf5_t1, ER_conf6_t1), subset = !is.na(group)), check.keys = T)
psych::alpha(subset(data, select = c(ER_impu1_t1, ER_impu2_t1, ER_impu3_t1, ER_impu4_t1, ER_impu5_t1, ER_impu6_t1), subset = !is.na(group)), check.keys = T)

psych::alpha(subset(data, select = c(SE_CONV1, SE_LEAD1, SE_PERS1, SE_EXPR1), subset = !is.na(group)), check.keys = T, na.rm = T)
psych::alpha(subset(data, select = c(SE_lead1_t1, SE_lead2_t1, SE_lead3_t1, SE_lead4_t1, SE_lead5_t1, SE_lead6_t1), subset = !is.na(group)), check.keys = T)
psych::alpha(subset(data, select = c(SE_conv1_t1, SE_conv2_t1, SE_conv3_t1, SE_conv4_t1, SE_conv5_t1, SE_conv6_t1), subset = !is.na(group)), check.keys = T)
psych::alpha(subset(data, select = c(SE_expr1_t1, SE_expr2_t1, SE_expr3_t1, SE_expr4_t1, SE_expr5_t1, SE_expr6_t1), subset = !is.na(group)), check.keys = T)
psych::alpha(subset(data, select = c(SE_pers1_t1, SE_pers2_t1, SE_pers3_t1, SE_pers4_t1, SE_pers5_t1, SE_pers6_t1), subset = !is.na(group)), check.keys = T)


psych::alpha(subset(data, select = c(EST_ANX1, EST_DEPR1, EST_EMO1), subset = !is.na(group)), check.keys = T, na.rm = T)
psych::alpha(subset(data, select = c(EST_anx1_t1, EST_anx2_t1, EST_anx3_t1, EST_anx4_t1), subset = !is.na(group)), check.keys = T, na.rm = T)
psych::alpha(subset(data, select = c(EST_depr1_t1, EST_depr2_t1, EST_depr3_t1, EST_depr4_t1), subset = !is.na(group)), check.keys = T, na.rm = T)
psych::alpha(subset(data, select = c(EST_emo1_t1, EST_emo2_t1, EST_emo3_t1, EST_emo4_t1), subset = !is.na(group)), check.keys = T, na.rm = T)


psych::alpha(subset(data, select = c(EX_SO1, EX_ASS1, EX_ENER1), subset = !is.na(group)), check.keys = T, na.rm = T)
psych::alpha(subset(data, select = c(EX_so1_t1, EX_so2_t1, EX_so3_t1, EX_so4_t1), subset = !is.na(group)), check.keys = T, na.rm = T)
psych::alpha(subset(data, select = c(EX_ass1_t1, EX_ass2_t1, EX_ass3_t1, EX_ass4_t1), subset = !is.na(group)), check.keys = T, na.rm = T)
psych::alpha(subset(data, select = c(EX_ener1_t1, EX_ener2_t1, EX_ener3_t1, EX_ener4_t1), subset = !is.na(group)), check.keys = T, na.rm = T)


psych::alpha(subset(data, select = c(M_ACH1_t1, M_ACH2_t1, M_ACH3_t1, M_ACH4_t1, M_ACH5_t1, M_ACH6_t1), subset = !is.na(group)), check.keys = T, na.rm = T)
psych::alpha(subset(data, select = c(M_AFF1_t1, M_AFF2_t1, M_AFF3_t1, M_AFF4_t1, M_AFF5_t1, M_AFF6_t1), subset = !is.na(group)), check.keys = T, na.rm = T)
psych::alpha(subset(data, select = c(M_PW1_t1, M_PW2_t1, M_PW3_t1, M_PW4_t1, M_PW5_t1, M_PW6_t1), subset = !is.na(group)), check.keys = T, na.rm = T)
psych::alpha(subset(data, select = c(M_INT1_t1, M_INT2_t1, M_INT3_t1, M_INT4_t1, M_INT5_t1, M_INT6_t1)), check.keys = T, na.rm = T)
psych::alpha(subset(data, select = c(M_FEAR1_t1, M_FEAR2_t1, M_FEAR3_t1, M_FEAR4_t1, M_FEAR5_t1, M_FEAR6_t1), subset = !is.na(group)), check.keys = T, na.rm = T)


## T2 ####

### Final sample (information on skill training preference available) ####
descriptives2G <- describe(
  subset(data,
         select = c(
           "ERD2", "ER_STRE2", "ER_OPTI2", "ER_ANGM2", "ER_CONF2", "ER_IMPU2",
           "SED2", "SE_LEAD2", "SE_CONV2", "SE_EXPR2", "SE_PERS2",
           "EST2", "EST_ANX2", "EST_DEPR2", "EST_EMO2",
           "EX2", "EX_SO2", "EX_ASS2", "EX_ENER2"),
  subset = !is.na(group)),
  na.rm = TRUE)

descriptives2G[, sapply(descriptives2G, is.numeric)] <-
  round(descriptives2G[, sapply(descriptives2G, is.numeric)], 2)

descriptives2G[] <- lapply(descriptives2G, function(x) {
  if (is.numeric(x)) sprintf("%.2f", x) else x
})


### CG ####
descriptives2_cg <- describe(
  subset(data,
         select = c(
           "ERD2", "ER_STRE2", "ER_OPTI2", "ER_ANGM2", "ER_CONF2", "ER_IMPU2",
           "SED2", "SE_LEAD2", "SE_CONV2", "SE_EXPR2", "SE_PERS2",
           "EST2", "EST_ANX2", "EST_DEPR2", "EST_EMO2",
           "EX2", "EX_SO2", "EX_ASS2", "EX_ENER2"), 
         subset = (group == 0)),
  na.rm = TRUE
)

descriptives2_cg[, sapply(descriptives2_cg, is.numeric)] <-
  round(descriptives2_cg[, sapply(descriptives2_cg, is.numeric)], 2)

descriptives2_cg[] <- lapply(descriptives2_cg, function(x) {
  if (is.numeric(x)) sprintf("%.2f", x) else x
})


### ER ####
descriptives2_er <- describe(
  subset(data,
         select = c(
           "ERD2", "ER_STRE2", "ER_OPTI2", "ER_ANGM2", "ER_CONF2", "ER_IMPU2",
           "SED2", "SE_LEAD2", "SE_CONV2", "SE_EXPR2", "SE_PERS2",
           "EST2", "EST_ANX2", "EST_DEPR2", "EST_EMO2",
           "EX2", "EX_SO2", "EX_ASS2", "EX_ENER2"), 
         subset = (group == 1)),
  na.rm = TRUE
)

descriptives2_er[, sapply(descriptives2_er, is.numeric)] <-
  round(descriptives2_er[, sapply(descriptives2_er, is.numeric)], 2)

descriptives2_er[] <- lapply(descriptives2_er, function(x) {
  if (is.numeric(x)) sprintf("%.2f", x) else x
})

### SE ####
descriptives2_se <- describe(
  subset(data,
         select = c(
           "ERD2", "ER_STRE2", "ER_OPTI2", "ER_ANGM2", "ER_CONF2", "ER_IMPU2",
           "SED2", "SE_LEAD2", "SE_CONV2", "SE_EXPR2", "SE_PERS2",
           "EST2", "EST_ANX2", "EST_DEPR2", "EST_EMO2",
           "EX2", "EX_SO2", "EX_ASS2", "EX_ENER2"), subset = (group == 2)),
  na.rm = TRUE
)

descriptives2_se[, sapply(descriptives2_se, is.numeric)] <-
  round(descriptives2_se[, sapply(descriptives2_se, is.numeric)], 2)

descriptives2_se[] <- lapply(descriptives2_se, function(x) {
  if (is.numeric(x)) sprintf("%.2f", x) else x
})


psych::alpha(subset(data, select = c(ER_STRE2, ER_OPTI2, ER_ANGM2, ER_CONF2, ER_IMPU2)), check.keys = T, na.rm = T)
psych::alpha(subset(data, select = c(ER_stre1_t2, ER_stre2_t2, ER_stre3_t2, ER_stre4_t2, ER_stre5_t2, ER_stre6_t2)), check.keys = T)
psych::alpha(subset(data, select = c(ER_opti1_t2, ER_opti2_t2, ER_opti3_t2, ER_opti4_t2, ER_opti5_t2, ER_opti6_t2)), check.keys = T)
psych::alpha(subset(data, select = c(ER_angm1_t2, ER_angm2_t2, ER_angm3_t2, ER_angm4_t2, ER_angm5_t2, ER_angm6_t2)), check.keys = T)
psych::alpha(subset(data, select = c(ER_conf1_t2, ER_conf2_t2, ER_conf3_t2, ER_conf4_t2, ER_conf5_t2, ER_conf6_t2)), check.keys = T)
psych::alpha(subset(data, select = c(ER_impu1_t2, ER_impu2_t2, ER_impu3_t2, ER_impu4_t2, ER_impu5_t2, ER_impu6_t2)), check.keys = T)

psych::alpha(subset(data, select = c(SE_CONV2, SE_LEAD2, SE_PERS2, SE_EXPR2)), check.keys = T, na.rm = T)
psych::alpha(subset(data, select = c(SE_lead1_t2, SE_lead2_t2, SE_lead3_t2, SE_lead4_t2, SE_lead5_t2, SE_lead6_t2)), check.keys = T)
psych::alpha(subset(data, select = c(SE_conv1_t2, SE_conv2_t2, SE_conv3_t2, SE_conv4_t2, SE_conv5_t2, SE_conv6_t2)), check.keys = T)
psych::alpha(subset(data, select = c(SE_expr1_t2, SE_expr2_t2, SE_expr3_t2, SE_expr4_t2, SE_expr5_t2, SE_expr6_t2)), check.keys = T)
psych::alpha(subset(data, select = c(SE_pers1_t2, SE_pers2_t2, SE_pers3_t2, SE_pers4_t2, SE_pers5_t2, SE_pers6_t2)), check.keys = T)

psych::alpha(subset(data, select = c(EST_ANX2, EST_DEPR2, EST_EMO2)), check.keys = T, na.rm = T)
psych::alpha(subset(data, select = c(EST_anx1_t2, EST_anx2_t2, EST_anx3_t2, EST_anx4_t2)), check.keys = T, na.rm = T)
psych::alpha(subset(data, select = c(EST_depr1_t2, EST_depr2_t2, EST_depr3_t2, EST_depr4_t2)), check.keys = T, na.rm = T)
psych::alpha(subset(data, select = c(EST_emo1_t2, EST_emo2_t2, EST_emo3_t2, EST_emo4_t2)), check.keys = T, na.rm = T)


psych::alpha(subset(data, select = c(EX_SO2, EX_ASS2, EX_ENER2)), check.keys = T, na.rm = T)
psych::alpha(subset(data, select = c(EX_so1_t2, EX_so2_t2, EX_so3_t2, EX_so4_t2)), check.keys = T, na.rm = T)
psych::alpha(subset(data, select = c(EX_ass1_t2, EX_ass2_t2, EX_ass3_t2, EX_ass4_t2)), check.keys = T, na.rm = T)
psych::alpha(subset(data, select = c(EX_ener1_t2, EX_ener2_t2, EX_ener3_t2, EX_ener4_t2)), check.keys = T, na.rm = T)



psych::alpha(subset(data, select = c(ER_STRE2, ER_OPTI2, ER_ANGM2, ER_CONF2, ER_IMPU2), subset = !is.na(group)), check.keys = T, na.rm = T)
psych::alpha(subset(data, select = c(ER_stre1_t2, ER_stre2_t2, ER_stre3_t2, ER_stre4_t2, ER_stre5_t2, ER_stre6_t2), subset = !is.na(group)), check.keys = T)
psych::alpha(subset(data, select = c(ER_opti1_t2, ER_opti2_t2, ER_opti3_t2, ER_opti4_t2, ER_opti5_t2, ER_opti6_t2), subset = !is.na(group)), check.keys = T)
psych::alpha(subset(data, select = c(ER_angm1_t2, ER_angm2_t2, ER_angm3_t2, ER_angm4_t2, ER_angm5_t2, ER_angm6_t2), subset = !is.na(group)), check.keys = T)
psych::alpha(subset(data, select = c(ER_conf1_t2, ER_conf2_t2, ER_conf3_t2, ER_conf4_t2, ER_conf5_t2, ER_conf6_t2), subset = !is.na(group)), check.keys = T)
psych::alpha(subset(data, select = c(ER_impu1_t2, ER_impu2_t2, ER_impu3_t2, ER_impu4_t2, ER_impu5_t2, ER_impu6_t2), subset = !is.na(group)), check.keys = T)

psych::alpha(subset(data, select = c(SE_CONV2, SE_LEAD2, SE_PERS2, SE_EXPR2), subset = !is.na(group)), check.keys = T, na.rm = T)
psych::alpha(subset(data, select = c(SE_lead1_t2, SE_lead2_t2, SE_lead3_t2, SE_lead4_t2, SE_lead5_t2, SE_lead6_t2), subset = !is.na(group)), check.keys = T)
psych::alpha(subset(data, select = c(SE_conv1_t2, SE_conv2_t2, SE_conv3_t2, SE_conv4_t2, SE_conv5_t2, SE_conv6_t2), subset = !is.na(group)), check.keys = T)
psych::alpha(subset(data, select = c(SE_expr1_t2, SE_expr2_t2, SE_expr3_t2, SE_expr4_t2, SE_expr5_t2, SE_expr6_t2), subset = !is.na(group)), check.keys = T)
psych::alpha(subset(data, select = c(SE_pers1_t2, SE_pers2_t2, SE_pers3_t2, SE_pers4_t2, SE_pers5_t2, SE_pers6_t2), subset = !is.na(group)), check.keys = T)

psych::alpha(subset(data, select = c(EST_ANX2, EST_DEPR2, EST_EMO2), subset = !is.na(group)), check.keys = T, na.rm = T)
psych::alpha(subset(data, select = c(EST_anx1_t2, EST_anx2_t2, EST_anx3_t2, EST_anx4_t2), subset = !is.na(group)), check.keys = T, na.rm = T)
psych::alpha(subset(data, select = c(EST_depr1_t2, EST_depr2_t2, EST_depr3_t2, EST_depr4_t2), subset = !is.na(group)), check.keys = T, na.rm = T)
psych::alpha(subset(data, select = c(EST_emo1_t2, EST_emo2_t2, EST_emo3_t2, EST_emo4_t2), subset = !is.na(group)), check.keys = T, na.rm = T)

psych::alpha(subset(data, select = c(EX_SO2, EX_ASS2, EX_ENER2), subset = !is.na(group)), check.keys = T, na.rm = T)
psych::alpha(subset(data, select = c(EX_so1_t2, EX_so2_t2, EX_so3_t2, EX_so4_t2), subset = !is.na(group)), check.keys = T, na.rm = T)
psych::alpha(subset(data, select = c(EX_ass1_t2, EX_ass2_t2, EX_ass3_t2, EX_ass4_t2), subset = !is.na(group)), check.keys = T, na.rm = T)
psych::alpha(subset(data, select = c(EX_ener1_t2, EX_ener2_t2, EX_ener3_t2, EX_ener4_t2), subset = !is.na(group)), check.keys = T, na.rm = T)


# 3 Correlations and descriptive statistics for variables of interest - FIML ####
### Domains: T1 and T2 ####
options(scipen =999)
fit_domains <- lavCor(subset(data,
                              select = c("age", 
                                         "ERD1", "SED1", "EST1", "EX1",
                                         "ERD2", "SED2", "EST2", "EX2",
                                         "M_ACH1", "M_AFF1", "M_PW1", "M_INT1", "M_FEAR1"),
                             subset = !is.na(group)),
                       output = "lavaan", 
                       missing = "fiml",
                       se = "standard", 
                       h1.information = "structured" )

#pe <- parameterEstimates(fit_Domains, standardized = TRUE)
std <- standardizedSolution(fit_domains, ci = T)

cor_domains <- subset(
  std,
  op == "~~" & lhs != rhs,
  select = c("lhs", "rhs", "est.std", "pvalue", "ci.lower", "ci.upper")
)

names(cor_domains)[5:6] <- c("lower", "upper")
names(cor_domains)[3] <- "r"


cor_domains <- within(cor_domains, {
  r        <- round(r, 3)
  pvalue   <- round(pvalue, 4)
  lower <- round(lower, 2)
  upper <- round(upper, 2)
})


fmt_cor <- function(r, low, up){
  
  fmt_r <- function(x){
    x <- sprintf("%.3f", x)
    sub("^0\\.", ".", sub("^-0\\.", "-.", x))
  }
  
  fmt_ci <- function(x){
    x <- sprintf("%.2f", x)
    sub("^0\\.", ".", sub("^-0\\.", "-.", x))
  }
  
  paste0(
    fmt_r(r), "\n[",
    fmt_ci(low), ", ",
    fmt_ci(up), "]"
  )
}


vars_t1 <- c(
  "age",
  "ERD1","SED1","EST1","EX1",
  "M_ACH1","M_AFF1","M_PW1","M_INT1","M_FEAR1"
)

vars_t2 <- c(
  "",
  "ERD2","SED2","EST2","EX2"
)

labels <- c(
  "Age",
  "Emotional resilience skills",
  "Social engagement skills",
  "Emotional stability",
  "Extraversion",
  "Achievement motive",
  "Affiliation motive",
  "Power motive",
  "Intimacy motive",
  "Fear motive"
)

get_cor <- function(v1, v2, dat){
  
  out <- dat %>%
    filter(
      (lhs == v1 & rhs == v2) |
        (lhs == v2 & rhs == v1)
    )
  
  if(nrow(out) == 0) return("")
  
  fmt_cor(out$r, out$lower, out$upper)
}

n <- length(labels)

tab <- matrix("", nrow = n, ncol = n)
rownames(tab) <- labels
colnames(tab) <- seq_len(n)

for(i in seq_len(n)){
  
  # Diagonal
  tab[i,i] <- get_cor(vars_t1[i], vars_t2[i], cor_domains)

  # T1
  if(i > 1){
    
    for(j in 1:(i-1)){
      
      tab[i,j] <- get_cor(
        vars_t1[i],
        vars_t1[j],
        cor_domains
      )
    }
  }
  
  # T2
  if(i < n){
    
    for(j in (i+1):n){
      
      tab[i,j] <- get_cor(
        vars_t2[i],
        vars_t2[j],
        cor_domains
      )
    }
  }
}

tab <- as.data.frame(tab)
tab <- cbind(Variable = labels, tab)

#wb <- createWorkbook()
#addWorksheet(wb, "Table")
#
#writeData(wb, "Table", tab)
#
#wrap_style <- createStyle(wrapText = TRUE)
#
#addStyle(
#  wb,
#  sheet = "Table",
#  style = wrap_style,
#  rows = 1:(nrow(tab) + 1),  # +1 für Header
#  cols = 1:ncol(tab),
#  gridExpand = TRUE,
#  stack = TRUE
#)
#
#setRowHeights(
#  wb,
#  sheet = "Table",
#  rows = 1:(nrow(tab) + 1),
#  heights = "auto"
#)
#
#saveWorkbook(
#  wb,
#  "results/tables/Table_S4a.xlsx",
#  overwrite = TRUE
#)


### Facets ####
fit_facets <- lavCor(subset(data,
                             select = c("age",
                                        "ER_STRE1", "ER_OPTI1", "ER_ANGM1", "ER_CONF1", "ER_IMPU1",
                                        "SE_LEAD1", "SE_CONV1", "SE_EXPR1", "SE_PERS1",
                                        "EST_ANX1", "EST_DEPR1", "EST_EMO1",
                                        "EX_SO1", "EX_ASS1", "EX_ENER1",
                                        "M_ACH1","M_AFF1", "M_PW1", "M_INT1", "M_FEAR1",
                                        "ER_STRE2", "ER_OPTI2", "ER_ANGM2", "ER_CONF2", "ER_IMPU2",
                                        "SE_LEAD2", "SE_CONV2", "SE_EXPR2", "SE_PERS2",
                                        "EST_ANX2", "EST_DEPR2", "EST_EMO2",
                                        "EX_SO2", "EX_ASS2", "EX_ENER2"),
                            subset = !is.na(group)),
                      output = "lavaan", 
                      missing = "fiml",
                      se = "standard", 
                      h1.information = "structured" )

#pe <- parameterEstimates(fit_Domains, standardized = TRUE)
std <- standardizedSolution(fit_facets, ci = T)

cor_facets <- subset(
  std,
  op == "~~" & lhs != rhs,
  select = c("lhs", "rhs", "est.std", "pvalue", "ci.lower", "ci.upper")
)

names(cor_facets)[5:6] <- c("lower", "upper")
names(cor_facets)[3] <- "r"

cor_facets <- within(cor_facets, {
  r        <- round(r, 3)
  pvalue   <- round(pvalue, 3)
  lower <- round(lower, 2)
  upper <- round(upper, 2)
})


vars_t1 <- c("age", "",
             "ER_STRE1", "ER_OPTI1", "ER_ANGM1", "ER_CONF1", "ER_IMPU1", "",
             "SE_LEAD1", "SE_CONV1", "SE_EXPR1", "SE_PERS1", "",
             "EST_ANX1", "EST_DEPR1", "EST_EMO1", "",
             "EX_SO1", "EX_ASS1", "EX_ENER1", "",
             "M_ACH1","M_AFF1", "M_PW1", "M_INT1", "M_FEAR1"
)

vars_t2 <- c("", 
             "", "ER_STRE2", "ER_OPTI2", "ER_ANGM2", "ER_CONF2", "ER_IMPU2",
             "", "SE_LEAD2", "SE_CONV2", "SE_EXPR2", "SE_PERS2",
             "", "EST_ANX2", "EST_DEPR2", "EST_EMO2",
             "", "EX_SO2", "EX_ASS2", "EX_ENER2"
)

labels <- c(
  "Age",
  "Emotional resilience skills",
  "Stress regulation",
  "Capacity for optimism",
  "Anger management skill",
  "Confidence regulation",
  "Impulse regulation",
  "Social engagement skills",
  "Leadership skill",
  "Conversation skill",
  "Expressive skill",
  "Persuation skill",
  "Emotional stability",
  "Anxiety (R)",
  "Depressiveness (R)",
  "Emotional volatility (R)",
  "Extraversion",
  "Sociability",
  "Assertiveness",
  "Energy level",
  "Motive dispositions",
  "Achievement motive",
  "Affiliation motive",
  "Power motive",
  "Intimate motive",
  "Fear motive"
)

n <- length(labels)

tab <- matrix("", nrow = n, ncol = n)
rownames(tab) <- labels
colnames(tab) <- seq_len(n)

for(i in seq_len(n)){

  # Diagonal
  tab[i,i] <- get_cor(vars_t1[i], vars_t2[i], cor_facets)
  
  # T1
  if(i > 1){
    
    for(j in 1:(i-1)){
      
      tab[i,j] <- get_cor(
        vars_t1[i],
        vars_t1[j],
        cor_facets
      )
    }
  }

  # T2
  if(i < n){
  
    for(j in (i+1):n){
    
      tab[i,j] <- get_cor(
        vars_t2[i],
        vars_t2[j],
        cor_facets
      )
    }
  }
}

tab <- as.data.frame(tab)
tab <- cbind(Variable = labels, tab)

#wb <- createWorkbook()
#addWorksheet(wb, "Table")
#
#writeData(wb, "Table", tab)
#
#wrap_style <- createStyle(wrapText = TRUE)
#
#addStyle(
#  wb,
#  sheet = "Table",
#  style = wrap_style,
#  rows = 1:(nrow(tab) + 1),  # +1 für Header
#  cols = 1:ncol(tab),
#  gridExpand = TRUE,
#  stack = TRUE
#)
#
#setRowHeights(
#  wb,
#  sheet = "Table",
#  rows = 1:(nrow(tab) + 1),
#  heights = "auto"
#)
#
#saveWorkbook(
#  wb,
#  "results/tables/Table_S4b.xlsx",
#  overwrite = TRUE
#)


# 4 Mean-centered indicator variables of the latent change models ####
idx <- !is.na(data$group)


vars <- c(
  "ER_STRE1c",  "ER_STRE2c", "ER_STRE21c",
  "ER_IMPU1c", "ER_IMPU2c", "ER_IMPU21c", 
  "ER_OPTI1c", "ER_OPTI2c", "ER_OPTI21c", 
  "ER_CONF1c", "ER_CONF2c", "ER_CONF21c", 
  "ER_ANGM1c", "ER_ANGM2c", "ER_ANGM21c", 
  
  "ER_opti1c_t1", "ER_opti1c_t2", "ER_opti11c_t2", 
  "ER_opti2c_t1", "ER_opti2c_t2", "ER_opti21c_t2",
  "ER_opti3c_t1", "ER_opti3c_t2", "ER_opti31c_t2",
  "ER_opti4c_t1", "ER_opti4c_t2", "ER_opti41c_t2",
  "ER_opti5c_t1", "ER_opti5c_t2", "ER_opti51c_t2",
  "ER_opti6c_t1", "ER_opti6c_t2", "ER_opti61c_t2", 
  
  "ER_stre1c_t1", "ER_stre1c_t2", "ER_stre11c_t2",
  "ER_stre2c_t1", "ER_stre2c_t2", "ER_stre21c_t2",
  "ER_stre3c_t1", "ER_stre3c_t2", "ER_stre31c_t2",
  "ER_stre4c_t1", "ER_stre4c_t2", "ER_stre41c_t2",
  "ER_stre5c_t1", "ER_stre5c_t2", "ER_stre51c_t2",
  "ER_stre6c_t1", "ER_stre6c_t2", "ER_stre61c_t2", 
  
  "ER_angm1c_t1", "ER_angm1c_t2", "ER_angm11c_t2",
  "ER_angm2c_t1", "ER_angm2c_t2", "ER_angm21c_t2",
  "ER_angm3c_t1", "ER_angm3c_t2", "ER_angm31c_t2",
  "ER_angm4c_t1", "ER_angm4c_t2", "ER_angm41c_t2",
  "ER_angm5c_t1", "ER_angm5c_t2", "ER_angm51c_t2",
  "ER_angm6c_t1", "ER_angm6c_t2", "ER_angm61c_t2", 
  
  "ER_impu1c_t1", "ER_impu1c_t2", "ER_impu11c_t2",
  "ER_impu2c_t1", "ER_impu2c_t2", "ER_impu21c_t2",
  "ER_impu3c_t1", "ER_impu3c_t2", "ER_impu31c_t2",
  "ER_impu4c_t1", "ER_impu4c_t2", "ER_impu41c_t2",
  "ER_impu5c_t1", "ER_impu5c_t2", "ER_impu51c_t2",
  "ER_impu6c_t1", "ER_impu6c_t2", "ER_impu61c_t2", 
  
  "ER_conf1c_t1", "ER_conf1c_t2", "ER_conf11c_t2",
  "ER_conf2c_t1", "ER_conf2c_t2", "ER_conf21c_t2",
  "ER_conf3c_t1", "ER_conf3c_t2", "ER_conf31c_t2",
  "ER_conf4c_t1", "ER_conf4c_t2", "ER_conf41c_t2",
  "ER_conf5c_t1", "ER_conf5c_t2", "ER_conf51c_t2",
  "ER_conf6c_t1", "ER_conf6c_t2", "ER_conf61c_t2", 
  
  "SE_LEAD1c", "SE_LEAD2c", "SE_LEAD21c", 
  "SE_CONV1c", "SE_CONV2c", "SE_CONV21c",
  "SE_PERS1c", "SE_PERS2c", "SE_PERS21c",
  "SE_EXPR1c", "SE_EXPR2c", "SE_EXPR21c", 
  
  "SE_lead1c_t1", "SE_lead1c_t2", "SE_lead11c_t2",
  "SE_lead2c_t1", "SE_lead2c_t2", "SE_lead21c_t2",
  "SE_lead3c_t1", "SE_lead3c_t2", "SE_lead31c_t2",
  "SE_lead4c_t1", "SE_lead4c_t2", "SE_lead41c_t2",
  "SE_lead5c_t1", "SE_lead5c_t2", "SE_lead51c_t2",
  "SE_lead6c_t1", "SE_lead6c_t2", "SE_lead61c_t2", 
  
  "SE_conv1c_t1", "SE_conv1c_t2", "SE_conv11c_t2",
  "SE_conv2c_t1", "SE_conv2c_t2", "SE_conv21c_t2",
  "SE_conv3c_t1", "SE_conv3c_t2", "SE_conv31c_t2",
  "SE_conv4c_t1", "SE_conv4c_t2", "SE_conv41c_t2",
  "SE_conv5c_t1", "SE_conv5c_t2", "SE_conv51c_t2",
  "SE_conv6c_t1", "SE_conv6c_t2", "SE_conv61c_t2", 
  
  "SE_expr1c_t1", "SE_expr1c_t2", "SE_expr11c_t2",
  "SE_expr2c_t1", "SE_expr2c_t2", "SE_expr21c_t2",
  "SE_expr3c_t1", "SE_expr3c_t2", "SE_expr31c_t2",
  "SE_expr4c_t1", "SE_expr4c_t2", "SE_expr41c_t2",
  "SE_expr5c_t1", "SE_expr5c_t2", "SE_expr51c_t2",
  "SE_expr6c_t1", "SE_expr6c_t2", "SE_expr61c_t2", 
  
  "SE_pers1c_t1", "SE_pers1c_t2", "SE_pers11c_t2",
  "SE_pers2c_t1", "SE_pers2c_t2", "SE_pers21c_t2",
  "SE_pers3c_t1", "SE_pers3c_t2", "SE_pers31c_t2",
  "SE_pers4c_t1", "SE_pers4c_t2", "SE_pers41c_t2",
  "SE_pers5c_t1", "SE_pers5c_t2", "SE_pers51c_t2",
  "SE_pers6c_t1", "SE_pers6c_t2", "SE_pers61c_t2",
  
  "EST_ANX1c", "EST_ANX2c", "EST_ANX21c", 
  "EST_DEPR1c", "EST_DEPR2c", "EST_DEPR21c",
  "EST_EMO1c", "EST_EMO2c", "EST_EMO21c", 
  "NE_ANX1c", "NE_ANX2c", "NE_ANX21c", 
  "NE_DEPR1c", "NE_DEPR2c", "NE_DEPR21c",
  "NE_EMO1c", "NE_EMO2c", "NE_EMO21c", 
  
  "EST_anx1c_t1", "EST_anx1c_t2", "EST_anx11c_t2", 
  "EST_anx2c_t1", "EST_anx2c_t2", "EST_anx21c_t2",
  "EST_anx3c_t1", "EST_anx3c_t2", "EST_anx31c_t2",
  "EST_anx4c_t1", "EST_anx4c_t2", "EST_anx41c_t2",
  "NE_anx1c_t1", "NE_anx1c_t2", "NE_anx11c_t2",
  "NE_anx2c_t1", "NE_anx2c_t2", "NE_anx21c_t2",
  "NE_anx3c_t1", "NE_anx3c_t2", "NE_anx31c_t2",
  "NE_anx4c_t1", "NE_anx4c_t2", "NE_anx41c_t2", 
  
  "EST_depr1c_t1", "EST_depr1c_t2", "EST_depr11c_t2",
  "EST_depr2c_t1", "EST_depr2c_t2", "EST_depr21c_t2",
  "EST_depr3c_t1", "EST_depr3c_t2", "EST_depr31c_t2",
  "EST_depr4c_t1", "EST_depr4c_t2", "EST_depr41c_t2",
  "NE_depr1c_t1", "NE_depr1c_t2", "NE_depr11c_t2",
  "NE_depr2c_t1", "NE_depr2c_t2", "NE_depr21c_t2",
  "NE_depr3c_t1", "NE_depr3c_t2", "NE_depr31c_t2",
  "NE_depr4c_t1", "NE_depr4c_t2", "NE_depr41c_t2", 
  
  "EST_emo1c_t1", "EST_emo1c_t2", "EST_emo11c_t2",
  "EST_emo2c_t1", "EST_emo2c_t2", "EST_emo21c_t2",
  "EST_emo3c_t1", "EST_emo3c_t2", "EST_emo31c_t2",
  "EST_emo4c_t1", "EST_emo4c_t2", "EST_emo41c_t2",
  "NE_emo1c_t1", "NE_emo1c_t2", "NE_emo11c_t2",
  "NE_emo2c_t1", "NE_emo2c_t2", "NE_emo21c_t2",
  "NE_emo3c_t1", "NE_emo3c_t2", "NE_emo31c_t2",
  "NE_emo4c_t1", "NE_emo4c_t2", "NE_emo41c_t2", 
  
  "EX_ASS1c", "EX_ASS2c", "EX_ASS21c",
  "EX_ENER1c", "EX_ENER2c", "EX_ENER21c",
  "EX_SO1c", "EX_SO2c", "EX_SO21c", 
  
  "EX_ener1c_t1", "EX_ener1c_t2", "EX_ener11c_t2",
  "EX_ener2c_t1", "EX_ener2c_t2", "EX_ener21c_t2",
  "EX_ener3c_t1", "EX_ener3c_t2", "EX_ener31c_t2",
  "EX_ener4c_t1", "EX_ener4c_t2", "EX_ener41c_t2", 
  
  "EX_ass1c_t1", "EX_ass1c_t2", "EX_ass11c_t2",
  "EX_ass2c_t1", "EX_ass2c_t2", "EX_ass21c_t2",
  "EX_ass3c_t1", "EX_ass3c_t2", "EX_ass31c_t2",
  "EX_ass4c_t1", "EX_ass4c_t2", "EX_ass41c_t2", 
  
  "EX_so1c_t1", "EX_so1c_t2", "EX_so11c_t2",
  "EX_so2c_t1", "EX_so2c_t2", "EX_so21c_t2",
  "EX_so3c_t1", "EX_so3c_t2", "EX_so31c_t2",
  "EX_so4c_t1", "EX_so4c_t2", "EX_so41c_t2", 
  
  "M_ACH1c", "M_ACH1c_t1", "M_ACH2c_t1", "M_ACH3c_t1", "M_ACH4c_t1", "M_ACH5c_t1", "M_ACH6c_t1", 
  "M_AFF1c", "M_AFF1c_t1", "M_AFF2c_t1", "M_AFF3c_t1", "M_AFF4c_t1", "M_AFF5c_t1", "M_AFF6c_t1",
  "M_PW1c",  "M_PW1c_t1",  "M_PW2c_t1",  "M_PW3c_t1",  "M_PW4c_t1",  "M_PW5c_t1",  "M_PW6c_t1",
  "M_FEAR1c", "M_FEAR1c_t1", "M_FEAR2c_t1", "M_FEAR3c_t1", "M_FEAR4c_t1", "M_FEAR5c_t1", "M_FEAR6c_t1",
  "M_INT1c", "M_INT1c_t1", "M_INT2c_t1", "M_INT3c_t1", "M_INT4c_t1", "M_INT5c_t1", "M_INT6c_t1" #5*7
)

#vars[duplicated(vars)]
#anyDuplicated(vars)

data[vars] <- lapply(vars, function(x) NA_real_)


## Emotional resilience skills ####
data$ER_STRE1c[idx] <- scale(data$ER_STRE1[idx], center = TRUE, scale = FALSE)
data$ER_STRE2c[idx] <- scale(data$ER_STRE2[idx], center = TRUE, scale = FALSE)
data$ER_STRE21c[idx] <- data$ER_STRE2[idx] - mean(data$ER_STRE1[idx], na.rm = TRUE)

data$ER_IMPU1c[idx] <- scale(data$ER_IMPU1[idx], center = TRUE, scale = FALSE)
data$ER_IMPU2c[idx] <- scale(data$ER_IMPU2[idx], center = TRUE, scale = FALSE)
data$ER_IMPU21c[idx] <- data$ER_IMPU2[idx] - mean(data$ER_IMPU1[idx], na.rm = TRUE)

data$ER_OPTI1c[idx] <- scale(data$ER_OPTI1[idx], center = TRUE, scale = FALSE)
data$ER_OPTI2c[idx] <- scale(data$ER_OPTI2[idx], center = TRUE, scale = FALSE)
data$ER_OPTI21c[idx] <- data$ER_OPTI2[idx] - mean(data$ER_OPTI1[idx], na.rm = TRUE)

data$ER_CONF1c[idx] <- scale(data$ER_CONF1[idx], center = TRUE, scale = FALSE)
data$ER_CONF2c[idx] <- scale(data$ER_CONF2[idx], center = TRUE, scale = FALSE)
data$ER_CONF21c[idx] <- data$ER_CONF2[idx] - mean(data$ER_CONF1[idx], na.rm = TRUE)

data$ER_ANGM1c[idx] <- scale(data$ER_ANGM1[idx], center = TRUE, scale = FALSE)
data$ER_ANGM2c[idx] <- scale(data$ER_ANGM2[idx], center = TRUE, scale = FALSE)
data$ER_ANGM21c[idx] <- data$ER_ANGM2[idx] - mean(data$ER_ANGM1[idx], na.rm = TRUE)


### Capacity for optimism ####
data$ER_opti1c_t1[idx] <- scale(data$ER_opti1_t1[idx], center = TRUE, scale = FALSE)
data$ER_opti1c_t2[idx] <- scale(data$ER_opti1_t2[idx], center = TRUE, scale = FALSE)
data$ER_opti11c_t2[idx] <- data$ER_opti1_t2[idx] - mean(data$ER_opti1_t1[idx], na.rm = TRUE)

data$ER_opti2c_t1[idx] <- scale(data$ER_opti2_t1[idx], center = TRUE, scale = FALSE)
data$ER_opti2c_t2[idx] <- scale(data$ER_opti2_t2[idx], center = TRUE, scale = FALSE)
data$ER_opti21c_t2[idx] <- data$ER_opti2_t2[idx] - mean(data$ER_opti2_t1[idx], na.rm = TRUE)

data$ER_opti3c_t1[idx] <- scale(data$ER_opti3_t1[idx], center = TRUE, scale = FALSE)
data$ER_opti3c_t2[idx] <- scale(data$ER_opti3_t2[idx], center = TRUE, scale = FALSE)
data$ER_opti31c_t2[idx] <- data$ER_opti3_t2[idx] - mean(data$ER_opti3_t1[idx], na.rm = TRUE)

data$ER_opti4c_t1[idx] <- scale(data$ER_opti4_t1[idx], center = TRUE, scale = FALSE)
data$ER_opti4c_t2[idx] <- scale(data$ER_opti4_t2[idx], center = TRUE, scale = FALSE)
data$ER_opti41c_t2[idx] <- data$ER_opti4_t2[idx] - mean(data$ER_opti4_t1[idx], na.rm = TRUE)

data$ER_opti5c_t1[idx] <- scale(data$ER_opti5_t1[idx], center = TRUE, scale = FALSE)
data$ER_opti5c_t2[idx] <- scale(data$ER_opti5_t2[idx], center = TRUE, scale = FALSE)
data$ER_opti51c_t2[idx] <- data$ER_opti5_t2[idx] - mean(data$ER_opti5_t1[idx], na.rm = TRUE)

data$ER_opti6c_t1[idx] <- scale(data$ER_opti6_t1[idx], center = TRUE, scale = FALSE)
data$ER_opti6c_t2[idx] <- scale(data$ER_opti6_t2[idx], center = TRUE, scale = FALSE)
data$ER_opti61c_t2[idx] <- data$ER_opti6_t2[idx] - mean(data$ER_opti6_t1[idx], na.rm = TRUE)


### Stress regulation skill ####
data$ER_stre1c_t1[idx] <- scale(data$ER_stre1_t1[idx], center = TRUE, scale = FALSE)
data$ER_stre1c_t2[idx] <- scale(data$ER_stre1_t2[idx], center = TRUE, scale = FALSE)
data$ER_stre11c_t2[idx] <- data$ER_stre1_t2[idx] - mean(data$ER_stre1_t1[idx], na.rm = TRUE)

data$ER_stre2c_t1[idx] <- scale(data$ER_stre2_t1[idx], center = TRUE, scale = FALSE)
data$ER_stre2c_t2[idx] <- scale(data$ER_stre2_t2[idx], center = TRUE, scale = FALSE)
data$ER_stre21c_t2[idx] <- data$ER_stre2_t2[idx] - mean(data$ER_stre2_t1[idx], na.rm = TRUE)

data$ER_stre3c_t1[idx] <- scale(data$ER_stre3_t1[idx], center = TRUE, scale = FALSE)
data$ER_stre3c_t2[idx] <- scale(data$ER_stre3_t2[idx], center = TRUE, scale = FALSE)
data$ER_stre31c_t2[idx] <- data$ER_stre3_t2[idx] - mean(data$ER_stre3_t1[idx], na.rm = TRUE)

data$ER_stre4c_t1[idx] <- scale(data$ER_stre4_t1[idx], center = TRUE, scale = FALSE)
data$ER_stre4c_t2[idx] <- scale(data$ER_stre4_t2[idx], center = TRUE, scale = FALSE)
data$ER_stre41c_t2[idx] <- data$ER_stre4_t2[idx] - mean(data$ER_stre4_t1[idx], na.rm = TRUE)

data$ER_stre5c_t1[idx] <- scale(data$ER_stre5_t1[idx], center = TRUE, scale = FALSE)
data$ER_stre5c_t2[idx] <- scale(data$ER_stre5_t2[idx], center = TRUE, scale = FALSE)
data$ER_stre51c_t2[idx] <- data$ER_stre5_t2[idx] - mean(data$ER_stre5_t1[idx], na.rm = TRUE)

data$ER_stre6c_t1[idx] <- scale(data$ER_stre6_t1[idx], center = TRUE, scale = FALSE)
data$ER_stre6c_t2[idx] <- scale(data$ER_stre6_t2[idx], center = TRUE, scale = FALSE)
data$ER_stre61c_t2[idx] <- data$ER_stre6_t2[idx] - mean(data$ER_stre6_t1[idx], na.rm = TRUE)


### Anger management skill ####
data$ER_angm1c_t1[idx] <- scale(data$ER_angm1_t1[idx], center = TRUE, scale = FALSE)
data$ER_angm1c_t2[idx] <- scale(data$ER_angm1_t2[idx], center = TRUE, scale = FALSE)
data$ER_angm11c_t2[idx] <- data$ER_angm1_t2[idx] - mean(data$ER_angm1_t1[idx], na.rm = TRUE)

data$ER_angm2c_t1[idx] <- scale(data$ER_angm2_t1[idx], center = TRUE, scale = FALSE)
data$ER_angm2c_t2[idx] <- scale(data$ER_angm2_t2[idx], center = TRUE, scale = FALSE)
data$ER_angm21c_t2[idx] <- data$ER_angm2_t2[idx] - mean(data$ER_angm2_t1[idx], na.rm = TRUE)

data$ER_angm3c_t1[idx] <- scale(data$ER_angm3_t1[idx], center = TRUE, scale = FALSE)
data$ER_angm3c_t2[idx] <- scale(data$ER_angm3_t2[idx], center = TRUE, scale = FALSE)
data$ER_angm31c_t2[idx] <- data$ER_angm3_t2[idx] - mean(data$ER_angm3_t1[idx], na.rm = TRUE)

data$ER_angm4c_t1[idx] <- scale(data$ER_angm4_t1[idx], center = TRUE, scale = FALSE)
data$ER_angm4c_t2[idx] <- scale(data$ER_angm4_t2[idx], center = TRUE, scale = FALSE)
data$ER_angm41c_t2[idx] <- data$ER_angm4_t2[idx] - mean(data$ER_angm4_t1[idx], na.rm = TRUE)

data$ER_angm5c_t1[idx] <- scale(data$ER_angm5_t1[idx], center = TRUE, scale = FALSE)
data$ER_angm5c_t2[idx] <- scale(data$ER_angm5_t2[idx], center = TRUE, scale = FALSE)
data$ER_angm51c_t2[idx] <- data$ER_angm5_t2[idx] - mean(data$ER_angm5_t1[idx], na.rm = TRUE)

data$ER_angm6c_t1[idx] <- scale(data$ER_angm6_t1[idx], center = TRUE, scale = FALSE)
data$ER_angm6c_t2[idx] <- scale(data$ER_angm6_t2[idx], center = TRUE, scale = FALSE)
data$ER_angm61c_t2[idx] <- data$ER_angm6_t2[idx] - mean(data$ER_angm6_t1[idx], na.rm = TRUE)


### Impulse regulation skill ####
data$ER_impu1c_t1[idx] <- scale(data$ER_impu1_t1[idx], center = TRUE, scale = FALSE)
data$ER_impu1c_t2[idx] <- scale(data$ER_impu1_t2[idx], center = TRUE, scale = FALSE)
data$ER_impu11c_t2[idx] <- data$ER_impu1_t2[idx] - mean(data$ER_impu1_t1[idx], na.rm = TRUE)

data$ER_impu2c_t1[idx] <- scale(data$ER_impu2_t1[idx], center = TRUE, scale = FALSE)
data$ER_impu2c_t2[idx] <- scale(data$ER_impu2_t2[idx], center = TRUE, scale = FALSE)
data$ER_impu21c_t2[idx] <- data$ER_impu2_t2[idx] - mean(data$ER_impu2_t1[idx], na.rm = TRUE)

data$ER_impu3c_t1[idx] <- scale(data$ER_impu3_t1[idx], center = TRUE, scale = FALSE)
data$ER_impu3c_t2[idx] <- scale(data$ER_impu3_t2[idx], center = TRUE, scale = FALSE)
data$ER_impu31c_t2[idx] <- data$ER_impu3_t2[idx] - mean(data$ER_impu3_t1[idx], na.rm = TRUE)

data$ER_impu4c_t1[idx] <- scale(data$ER_impu4_t1[idx], center = TRUE, scale = FALSE)
data$ER_impu4c_t2[idx] <- scale(data$ER_impu4_t2[idx], center = TRUE, scale = FALSE)
data$ER_impu41c_t2[idx] <- data$ER_impu4_t2[idx] - mean(data$ER_impu4_t1[idx], na.rm = TRUE)

data$ER_impu5c_t1[idx] <- scale(data$ER_impu5_t1[idx], center = TRUE, scale = FALSE)
data$ER_impu5c_t2[idx] <- scale(data$ER_impu5_t2[idx], center = TRUE, scale = FALSE)
data$ER_impu51c_t2[idx] <- data$ER_impu5_t2[idx] - mean(data$ER_impu5_t1[idx], na.rm = TRUE)

data$ER_impu6c_t1[idx] <- scale(data$ER_impu6_t1[idx], center = TRUE, scale = FALSE)
data$ER_impu6c_t2[idx] <- scale(data$ER_impu6_t2[idx], center = TRUE, scale = FALSE)
data$ER_impu61c_t2[idx] <- data$ER_impu6_t2[idx] - mean(data$ER_impu6_t1[idx], na.rm = TRUE)


### Confidence regulation skill ####
data$ER_conf1c_t1[idx] <- scale(data$ER_conf1_t1[idx], center = TRUE, scale = FALSE)
data$ER_conf1c_t2[idx] <- scale(data$ER_conf1_t2[idx], center = TRUE, scale = FALSE)
data$ER_conf11c_t2[idx] <- data$ER_conf1_t2[idx] - mean(data$ER_conf1_t1[idx], na.rm = TRUE)

data$ER_conf2c_t1[idx] <- scale(data$ER_conf2_t1[idx], center = TRUE, scale = FALSE)
data$ER_conf2c_t2[idx] <- scale(data$ER_conf2_t2[idx], center = TRUE, scale = FALSE)
data$ER_conf21c_t2[idx] <- data$ER_conf2_t2[idx] - mean(data$ER_conf2_t1[idx], na.rm = TRUE)

data$ER_conf3c_t1[idx] <- scale(data$ER_conf3_t1[idx], center = TRUE, scale = FALSE)
data$ER_conf3c_t2[idx] <- scale(data$ER_conf3_t2[idx], center = TRUE, scale = FALSE)
data$ER_conf31c_t2[idx] <-  data$ER_conf3_t2[idx] - mean(data$ER_conf3_t1[idx], na.rm = TRUE)

data$ER_conf4c_t1[idx] <- scale(data$ER_conf4_t1[idx], center = TRUE, scale = FALSE)
data$ER_conf4c_t2[idx] <- scale(data$ER_conf4_t2[idx], center = TRUE, scale = FALSE)
data$ER_conf41c_t2[idx] <-  data$ER_conf4_t2[idx] - mean(data$ER_conf4_t1[idx], na.rm = TRUE)

data$ER_conf5c_t1[idx] <- scale(data$ER_conf5_t1[idx], center = TRUE, scale = FALSE)
data$ER_conf5c_t2[idx] <- scale(data$ER_conf5_t2[idx], center = TRUE, scale = FALSE)
data$ER_conf51c_t2[idx] <-  data$ER_conf5_t2[idx] - mean(data$ER_conf5_t1[idx], na.rm = TRUE)

data$ER_conf6c_t1[idx] <- scale(data$ER_conf6_t1[idx], center = TRUE, scale = FALSE)
data$ER_conf6c_t2[idx] <- scale(data$ER_conf6_t2[idx], center = TRUE, scale = FALSE)
data$ER_conf61c_t2[idx] <- data$ER_conf6_t2[idx] - mean(data$ER_conf6_t1[idx], na.rm = TRUE)

## Social Engagement skills ####
data$SE_LEAD1c[idx] <- scale(data$SE_LEAD1[idx], center = TRUE, scale = FALSE)
data$SE_LEAD2c[idx] <- scale(data$SE_LEAD2[idx], center = TRUE, scale = FALSE)
data$SE_LEAD21c[idx] <- data$SE_LEAD2[idx] - mean(data$SE_LEAD1[idx], na.rm = TRUE)

data$SE_CONV1c[idx] <- scale(data$SE_CONV1[idx], center = TRUE, scale = FALSE)
data$SE_CONV2c[idx] <- scale(data$SE_CONV2[idx], center = TRUE, scale = FALSE)
data$SE_CONV21c[idx] <- data$SE_CONV2[idx] - mean(data$SE_CONV1[idx], na.rm = TRUE)

data$SE_PERS1c[idx] <- scale(data$SE_PERS1[idx], center = TRUE, scale = FALSE)
data$SE_PERS2c[idx] <- scale(data$SE_PERS2[idx], center = TRUE, scale = FALSE)
data$SE_PERS21c[idx] <- data$SE_PERS2[idx] - mean(data$SE_PERS1[idx], na.rm = TRUE)

data$SE_EXPR1c[idx] <- scale(data$SE_EXPR1[idx], center = TRUE, scale = FALSE)
data$SE_EXPR2c[idx] <- scale(data$SE_EXPR2[idx], center = TRUE, scale = FALSE)
data$SE_EXPR21c[idx] <- data$SE_EXPR2[idx] - mean(data$SE_EXPR1[idx], na.rm = TRUE)

### Leadership skill ####
data$SE_lead1c_t1[idx] <- scale(data$SE_lead1_t1[idx], center = TRUE, scale = FALSE)
data$SE_lead1c_t2[idx] <- scale(data$SE_lead1_t2[idx], center = TRUE, scale = FALSE)
data$SE_lead11c_t2[idx] <- data$SE_lead1_t2[idx] - mean(data$SE_lead1_t1[idx], na.rm = TRUE)

data$SE_lead2c_t1[idx] <- scale(data$SE_lead2_t1[idx], center = TRUE, scale = FALSE)
data$SE_lead2c_t2[idx] <- scale(data$SE_lead2_t2[idx], center = TRUE, scale = FALSE)
data$SE_lead21c_t2[idx] <- data$SE_lead2_t2[idx] - mean(data$SE_lead2_t1[idx], na.rm = TRUE)

data$SE_lead3c_t1[idx] <- scale(data$SE_lead3_t1[idx], center = TRUE, scale = FALSE)
data$SE_lead3c_t2[idx] <- scale(data$SE_lead3_t2[idx], center = TRUE, scale = FALSE)
data$SE_lead31c_t2[idx] <- data$SE_lead3_t2[idx] - mean(data$SE_lead3_t1[idx], na.rm = TRUE)

data$SE_lead4c_t1[idx] <- scale(data$SE_lead4_t1[idx], center = TRUE, scale = FALSE)
data$SE_lead4c_t2[idx] <- scale(data$SE_lead4_t2[idx], center = TRUE, scale = FALSE)
data$SE_lead41c_t2[idx] <- data$SE_lead4_t2[idx] - mean(data$SE_lead4_t1[idx], na.rm = TRUE)

data$SE_lead5c_t1[idx] <- scale(data$SE_lead5_t1[idx], center = TRUE, scale = FALSE)
data$SE_lead5c_t2[idx] <- scale(data$SE_lead5_t2[idx], center = TRUE, scale = FALSE)
data$SE_lead51c_t2[idx] <- data$SE_lead5_t2[idx] - mean(data$SE_lead5_t1[idx], na.rm = TRUE)

data$SE_lead6c_t1[idx] <- scale(data$SE_lead6_t1[idx], center = TRUE, scale = FALSE)
data$SE_lead6c_t2[idx] <- scale(data$SE_lead6_t2[idx], center = TRUE, scale = FALSE)
data$SE_lead61c_t2[idx] <- data$SE_lead6_t2[idx] - mean(data$SE_lead6_t1[idx], na.rm = TRUE)

### Conversational skill ####
data$SE_conv1c_t1[idx] <- scale(data$SE_conv1_t1[idx], center = TRUE, scale = FALSE)
data$SE_conv1c_t2[idx] <- scale(data$SE_conv1_t2[idx], center = TRUE, scale = FALSE)
data$SE_conv11c_t2[idx] <- data$SE_conv1_t2[idx] - mean(data$SE_conv1_t1[idx], na.rm = TRUE)

data$SE_conv2c_t1[idx] <- scale(data$SE_conv2_t1[idx], center = TRUE, scale = FALSE)
data$SE_conv2c_t2[idx] <- scale(data$SE_conv2_t2[idx], center = TRUE, scale = FALSE)
data$SE_conv21c_t2[idx] <- data$SE_conv2_t2[idx] - mean(data$SE_conv2_t1[idx], na.rm = TRUE)

data$SE_conv3c_t1[idx] <- scale(data$SE_conv3_t1[idx], center = TRUE, scale = FALSE)
data$SE_conv3c_t2[idx] <- scale(data$SE_conv3_t2[idx], center = TRUE, scale = FALSE)
data$SE_conv31c_t2[idx] <- data$SE_conv3_t2[idx] - mean(data$SE_conv3_t1[idx], na.rm = TRUE)

data$SE_conv4c_t1[idx] <- scale(data$SE_conv4_t1[idx], center = TRUE, scale = FALSE)
data$SE_conv4c_t2[idx] <- scale(data$SE_conv4_t2[idx], center = TRUE, scale = FALSE)
data$SE_conv41c_t2[idx] <- data$SE_conv4_t2[idx] - mean(data$SE_conv4_t1[idx], na.rm = TRUE)

data$SE_conv5c_t1[idx] <- scale(data$SE_conv5_t1[idx], center = TRUE, scale = FALSE)
data$SE_conv5c_t2[idx] <- scale(data$SE_conv5_t2[idx], center = TRUE, scale = FALSE)
data$SE_conv51c_t2[idx] <- data$SE_conv5_t2[idx] - mean(data$SE_conv5_t1[idx], na.rm = TRUE)

data$SE_conv6c_t1[idx] <- scale(data$SE_conv6_t1[idx], center = TRUE, scale = FALSE)
data$SE_conv6c_t2[idx] <- scale(data$SE_conv6_t2[idx], center = TRUE, scale = FALSE)
data$SE_conv61c_t2[idx] <- data$SE_conv6_t2[idx] - mean(data$SE_conv6_t1[idx], na.rm = TRUE)


### Expressive skill ####
data$SE_expr1c_t1[idx] <- scale(data$SE_expr1_t1[idx], center = TRUE, scale = FALSE)
data$SE_expr1c_t2[idx] <- scale(data$SE_expr1_t2[idx], center = TRUE, scale = FALSE)
data$SE_expr11c_t2[idx] <- data$SE_expr1_t2[idx] - mean(data$SE_expr1_t1[idx], na.rm = TRUE)

data$SE_expr2c_t1[idx] <- scale(data$SE_expr2_t1[idx], center = TRUE, scale = FALSE)
data$SE_expr2c_t2[idx] <- scale(data$SE_expr2_t2[idx], center = TRUE, scale = FALSE)
data$SE_expr21c_t2[idx] <- data$SE_expr2_t2[idx] - mean(data$SE_expr2_t1[idx], na.rm = TRUE)

data$SE_expr3c_t1[idx] <- scale(data$SE_expr3_t1[idx], center = TRUE, scale = FALSE)
data$SE_expr3c_t2[idx] <- scale(data$SE_expr3_t2[idx], center = TRUE, scale = FALSE)
data$SE_expr31c_t2[idx] <- data$SE_expr3_t2[idx] - mean(data$SE_expr3_t1[idx], na.rm = TRUE)

data$SE_expr4c_t1[idx] <- scale(data$SE_expr4_t1[idx], center = TRUE, scale = FALSE)
data$SE_expr4c_t2[idx] <- scale(data$SE_expr4_t2[idx], center = TRUE, scale = FALSE)
data$SE_expr41c_t2[idx] <- data$SE_expr4_t2[idx] - mean(data$SE_expr4_t1[idx], na.rm = TRUE)

data$SE_expr5c_t1[idx] <- scale(data$SE_expr5_t1[idx], center = TRUE, scale = FALSE)
data$SE_expr5c_t2[idx] <- scale(data$SE_expr5_t2[idx], center = TRUE, scale = FALSE)
data$SE_expr51c_t2[idx] <- data$SE_expr5_t2[idx] - mean(data$SE_expr5_t1[idx], na.rm = TRUE)

data$SE_expr6c_t1[idx] <- scale(data$SE_expr6_t1[idx], center = TRUE, scale = FALSE)
data$SE_expr6c_t2[idx] <- scale(data$SE_expr6_t2[idx], center = TRUE, scale = FALSE)
data$SE_expr61c_t2[idx] <- data$SE_expr6_t2[idx] - mean(data$SE_expr6_t1[idx], na.rm = TRUE)


### Persuasion skill ####
data$SE_pers1c_t1[idx] <- scale(data$SE_pers1_t1[idx], center = TRUE, scale = FALSE)
data$SE_pers1c_t2[idx] <- scale(data$SE_pers1_t2[idx], center = TRUE, scale = FALSE)
data$SE_pers11c_t2[idx] <- data$SE_pers1_t2[idx] - mean(data$SE_pers1_t1[idx], na.rm = TRUE)

data$SE_pers2c_t1[idx] <- scale(data$SE_pers2_t1[idx], center = TRUE, scale = FALSE)
data$SE_pers2c_t2[idx] <- scale(data$SE_pers2_t2[idx], center = TRUE, scale = FALSE)
data$SE_pers21c_t2[idx] <- data$SE_pers2_t2[idx] - mean(data$SE_pers2_t1[idx], na.rm = TRUE)

data$SE_pers3c_t1[idx] <- scale(data$SE_pers3_t1[idx], center = TRUE, scale = FALSE)
data$SE_pers3c_t2[idx] <- scale(data$SE_pers3_t2[idx], center = TRUE, scale = FALSE)
data$SE_pers31c_t2[idx] <- data$SE_pers3_t2[idx] - mean(data$SE_pers3_t1[idx], na.rm = TRUE)

data$SE_pers4c_t1[idx] <- scale(data$SE_pers4_t1[idx], center = TRUE, scale = FALSE)
data$SE_pers4c_t2[idx] <- scale(data$SE_pers4_t2[idx], center = TRUE, scale = FALSE)
data$SE_pers41c_t2[idx] <- data$SE_pers4_t2[idx] - mean(data$SE_pers4_t1[idx], na.rm = TRUE)

data$SE_pers5c_t1[idx] <- scale(data$SE_pers5_t1[idx], center = TRUE, scale = FALSE)
data$SE_pers5c_t2[idx] <- scale(data$SE_pers5_t2[idx], center = TRUE, scale = FALSE)
data$SE_pers51c_t2[idx] <- data$SE_pers5_t2[idx] - mean(data$SE_pers5_t1[idx], na.rm = TRUE)

data$SE_pers6c_t1[idx] <- scale(data$SE_pers6_t1[idx], center = TRUE, scale = FALSE)
data$SE_pers6c_t2[idx] <- scale(data$SE_pers6_t2[idx], center = TRUE, scale = FALSE)
data$SE_pers61c_t2[idx] <- data$SE_pers6_t2[idx] - mean(data$SE_pers6_t1[idx], na.rm = TRUE)


## Emotional stability ####
data$EST_ANX1c[idx] <- scale(data$EST_ANX1[idx], center = TRUE, scale = FALSE)
data$EST_ANX2c[idx] <- scale(data$EST_ANX2[idx], center = TRUE, scale = FALSE)
data$EST_ANX21c[idx] <- data$EST_ANX2[idx] - mean(data$EST_ANX1[idx], na.rm = TRUE)

data$EST_DEPR1c[idx] <- scale(data$EST_DEPR1[idx], center = TRUE, scale = FALSE)
data$EST_DEPR2c[idx] <- scale(data$EST_DEPR2[idx], center = TRUE, scale = FALSE)
data$EST_DEPR21c[idx] <- data$EST_DEPR2[idx] - mean(data$EST_DEPR1[idx], na.rm = TRUE)

data$EST_EMO1c[idx] <- scale(data$EST_EMO1[idx], center = TRUE, scale = FALSE)
data$EST_EMO2c[idx] <- scale(data$EST_EMO2[idx], center = TRUE, scale = FALSE)
data$EST_EMO21c[idx] <- data$EST_EMO2[idx] - mean(data$EST_EMO1[idx], na.rm = TRUE)


data$NE_ANX1c[idx] <- scale(data$NE_ANX1[idx], center = TRUE, scale = FALSE)
data$NE_ANX2c[idx] <- scale(data$NE_ANX2[idx], center = TRUE, scale = FALSE)
data$NE_ANX21c[idx] <- data$NE_ANX2[idx] - mean(data$NE_ANX1[idx], na.rm = TRUE)

data$NE_DEPR1c[idx] <- scale(data$NE_DEPR1[idx], center = TRUE, scale = FALSE)
data$NE_DEPR2c[idx] <- scale(data$NE_DEPR2[idx], center = TRUE, scale = FALSE)
data$NE_DEPR21c[idx] <- data$NE_DEPR2[idx] - mean(data$NE_DEPR1[idx], na.rm = TRUE)

data$NE_EMO1c[idx] <- scale(data$NE_EMO1[idx], center = TRUE, scale = FALSE)
data$NE_EMO2c[idx] <- scale(data$NE_EMO2[idx], center = TRUE, scale = FALSE)
data$NE_EMO21c[idx] <- data$NE_EMO2[idx] - mean(data$NE_EMO1[idx], na.rm = TRUE)


### Anxiety ####
data$EST_anx1c_t1[idx] <- scale(data$EST_anx1_t1[idx], center = TRUE, scale = FALSE)
data$EST_anx1c_t2[idx] <- scale(data$EST_anx1_t2[idx], center = TRUE, scale = FALSE)
data$EST_anx11c_t2[idx] <- data$EST_anx1_t2[idx] - mean(data$EST_anx1_t1[idx], na.rm = TRUE)

data$EST_anx2c_t1[idx] <- scale(data$EST_anx2_t1[idx], center = TRUE, scale = FALSE)
data$EST_anx2c_t2[idx] <- scale(data$EST_anx2_t2[idx], center = TRUE, scale = FALSE)
data$EST_anx21c_t2[idx] <- data$EST_anx2_t2[idx] - mean(data$EST_anx2_t1[idx], na.rm = TRUE)

data$EST_anx3c_t1[idx] <- scale(data$EST_anx3_t1[idx], center = TRUE, scale = FALSE)
data$EST_anx3c_t2[idx] <- scale(data$EST_anx3_t2[idx], center = TRUE, scale = FALSE)
data$EST_anx31c_t2[idx] <- data$EST_anx3_t2[idx] - mean(data$EST_anx3_t1[idx], na.rm = TRUE)

data$EST_anx4c_t1[idx] <- scale(data$EST_anx4_t1[idx], center = TRUE, scale = FALSE)
data$EST_anx4c_t2[idx] <- scale(data$EST_anx4_t2[idx], center = TRUE, scale = FALSE)
data$EST_anx41c_t2[idx] <- data$EST_anx4_t2[idx] - mean(data$EST_anx4_t1[idx], na.rm = TRUE)


data$NE_anx1c_t1[idx] <- scale(data$NE_anx1_t1[idx], center = TRUE, scale = FALSE)
data$NE_anx1c_t2[idx] <- scale(data$NE_anx1_t2[idx], center = TRUE, scale = FALSE)
data$NE_anx11c_t2[idx] <- data$NE_anx1_t2[idx] - mean(data$NE_anx1_t1[idx], na.rm = TRUE)

data$NE_anx2c_t1[idx] <- scale(data$NE_anx2_t1[idx], center = TRUE, scale = FALSE)
data$NE_anx2c_t2[idx] <- scale(data$NE_anx2_t2[idx], center = TRUE, scale = FALSE)
data$NE_anx21c_t2[idx] <- data$NE_anx2_t2[idx] - mean(data$NE_anx2_t1[idx], na.rm = TRUE)

data$NE_anx3c_t1[idx] <- scale(data$NE_anx3_t1[idx], center = TRUE, scale = FALSE)
data$NE_anx3c_t2[idx] <- scale(data$NE_anx3_t2[idx], center = TRUE, scale = FALSE)
data$NE_anx31c_t2[idx] <- data$NE_anx3_t2[idx] - mean(data$NE_anx3_t1[idx], na.rm = TRUE)

data$NE_anx4c_t1[idx] <- scale(data$NE_anx4_t1[idx], center = TRUE, scale = FALSE)
data$NE_anx4c_t2[idx] <- scale(data$NE_anx4_t2[idx], center = TRUE, scale = FALSE)
data$NE_anx41c_t2[idx] <- data$NE_anx4_t2[idx] - mean(data$NE_anx4_t1[idx], na.rm = TRUE)


### Depressiveness ####
data$EST_depr1c_t1[idx] <- scale(data$EST_depr1_t1[idx], center = TRUE, scale = FALSE)
data$EST_depr1c_t2[idx] <- scale(data$EST_depr1_t2[idx], center = TRUE, scale = FALSE)
data$EST_depr11c_t2[idx] <- data$EST_depr1_t2[idx] - mean(data$EST_depr1_t1[idx], na.rm = TRUE)

data$EST_depr2c_t1[idx] <- scale(data$EST_depr2_t1[idx], center = TRUE, scale = FALSE)
data$EST_depr2c_t2[idx] <- scale(data$EST_depr2_t2[idx], center = TRUE, scale = FALSE)
data$EST_depr21c_t2[idx] <- data$EST_depr2_t2[idx] - mean(data$EST_depr2_t1[idx], na.rm = TRUE)

data$EST_depr3c_t1[idx] <- scale(data$EST_depr3_t1[idx], center = TRUE, scale = FALSE)
data$EST_depr3c_t2[idx] <- scale(data$EST_depr3_t2[idx], center = TRUE, scale = FALSE)
data$EST_depr31c_t2[idx] <- data$EST_depr3_t2[idx] - mean(data$EST_depr3_t1[idx], na.rm = TRUE)

data$EST_depr4c_t1[idx] <- scale(data$EST_depr4_t1[idx], center = TRUE, scale = FALSE)
data$EST_depr4c_t2[idx] <- scale(data$EST_depr4_t2[idx], center = TRUE, scale = FALSE)
data$EST_depr41c_t2[idx] <- data$EST_depr4_t2[idx] - mean(data$EST_depr4_t1[idx], na.rm = TRUE)


data$NE_depr1c_t1[idx] <- scale(data$NE_depr1_t1[idx], center = TRUE, scale = FALSE)
data$NE_depr1c_t2[idx] <- scale(data$NE_depr1_t2[idx], center = TRUE, scale = FALSE)
data$NE_depr11c_t2[idx] <- data$NE_depr1_t2[idx] - mean(data$NE_depr1_t1[idx], na.rm = TRUE)

data$NE_depr2c_t1[idx] <- scale(data$NE_depr2_t1[idx], center = TRUE, scale = FALSE)
data$NE_depr2c_t2[idx] <- scale(data$NE_depr2_t2[idx], center = TRUE, scale = FALSE)
data$NE_depr21c_t2[idx] <- data$NE_depr2_t2[idx] - mean(data$NE_depr2_t1[idx], na.rm = TRUE)

data$NE_depr3c_t1[idx] <- scale(data$NE_depr3_t1[idx], center = TRUE, scale = FALSE)
data$NE_depr3c_t2[idx] <- scale(data$NE_depr3_t2[idx], center = TRUE, scale = FALSE)
data$NE_depr31c_t2[idx] <- data$NE_depr3_t2[idx] - mean(data$NE_depr3_t1[idx], na.rm = TRUE)

data$NE_depr4c_t1[idx] <- scale(data$NE_depr4_t1[idx], center = TRUE, scale = FALSE)
data$NE_depr4c_t2[idx] <- scale(data$NE_depr4_t2[idx], center = TRUE, scale = FALSE)
data$NE_depr41c_t2[idx] <- data$NE_depr4_t2[idx] - mean(data$NE_depr4_t1[idx], na.rm = TRUE)


### Emotional volatility ####
data$EST_emo1c_t1[idx] <- scale(data$EST_emo1_t1[idx], center = TRUE, scale = FALSE)
data$EST_emo1c_t2[idx] <- scale(data$EST_emo1_t2[idx], center = TRUE, scale = FALSE)
data$EST_emo11c_t2[idx] <- data$EST_emo1_t2[idx] - mean(data$EST_emo1_t1[idx], na.rm = TRUE)

data$EST_emo2c_t1[idx] <- scale(data$EST_emo2_t1[idx], center = TRUE, scale = FALSE)
data$EST_emo2c_t2[idx] <- scale(data$EST_emo2_t2[idx], center = TRUE, scale = FALSE)
data$EST_emo21c_t2[idx] <- data$EST_emo2_t2[idx] - mean(data$EST_emo2_t1[idx], na.rm = TRUE)

data$EST_emo3c_t1[idx] <- scale(data$EST_emo3_t1[idx], center = TRUE, scale = FALSE)
data$EST_emo3c_t2[idx] <- scale(data$EST_emo3_t2[idx], center = TRUE, scale = FALSE)
data$EST_emo31c_t2[idx] <- data$EST_emo3_t2[idx] - mean(data$EST_emo3_t1[idx], na.rm = TRUE)

data$EST_emo4c_t1[idx] <- scale(data$EST_emo4_t1[idx], center = TRUE, scale = FALSE)
data$EST_emo4c_t2[idx] <- scale(data$EST_emo4_t2[idx], center = TRUE, scale = FALSE)
data$EST_emo41c_t2[idx] <- data$EST_emo4_t2[idx] - mean(data$EST_emo4_t1[idx], na.rm = TRUE)


data$NE_emo1c_t1[idx] <- scale(data$NE_emo1_t1[idx], center = TRUE, scale = FALSE)
data$NE_emo1c_t2[idx] <- scale(data$NE_emo1_t2[idx], center = TRUE, scale = FALSE)
data$NE_emo11c_t2[idx] <- data$NE_emo1_t2[idx] - mean(data$NE_emo1_t1[idx], na.rm = TRUE)

data$NE_emo2c_t1[idx] <- scale(data$NE_emo2_t1[idx], center = TRUE, scale = FALSE)
data$NE_emo2c_t2[idx] <- scale(data$NE_emo2_t2[idx], center = TRUE, scale = FALSE)
data$NE_emo21c_t2[idx] <- data$NE_emo2_t2[idx] - mean(data$NE_emo2_t1[idx], na.rm = TRUE)

data$NE_emo3c_t1[idx] <- scale(data$NE_emo3_t1[idx], center = TRUE, scale = FALSE)
data$NE_emo3c_t2[idx] <- scale(data$NE_emo3_t2[idx], center = TRUE, scale = FALSE)
data$NE_emo31c_t2[idx] <- data$NE_emo3_t2[idx] - mean(data$NE_emo3_t1[idx], na.rm = TRUE)

data$NE_emo4c_t1[idx] <- scale(data$NE_emo4_t1[idx], center = TRUE, scale = FALSE)
data$NE_emo4c_t2[idx] <- scale(data$NE_emo4_t2[idx], center = TRUE, scale = FALSE)
data$NE_emo41c_t2[idx] <- data$NE_emo4_t2[idx] - mean(data$NE_emo4_t1[idx], na.rm = TRUE)


## Extraversion ####
data$EX_ASS1c[idx] <- scale(data$EX_ASS1[idx], center = TRUE, scale = FALSE)
data$EX_ASS2c[idx] <- scale(data$EX_ASS2[idx], center = TRUE, scale = FALSE)
data$EX_ASS21c[idx] <- data$EX_ASS2[idx] - mean(data$EX_ASS1[idx], na.rm = TRUE)

data$EX_ENER1c[idx] <- scale(data$EX_ENER1[idx], center = TRUE, scale = FALSE)
data$EX_ENER2c[idx] <- scale(data$EX_ENER2[idx], center = TRUE, scale = FALSE)
data$EX_ENER21c[idx] <- data$EX_ENER2[idx] - mean(data$EX_ENER1[idx], na.rm = TRUE)

data$EX_SO1c[idx] <- scale(data$EX_SO1[idx], center = TRUE, scale = FALSE)
data$EX_SO2c[idx] <- scale(data$EX_SO2[idx], center = TRUE, scale = FALSE)
data$EX_SO21c[idx] <- data$EX_SO2[idx] - mean(data$EX_SO1[idx], na.rm= TRUE)

### Energy level ####
data$EX_ener1c_t1[idx] <- scale(data$EX_ener1_t1[idx], center = TRUE, scale = FALSE)
data$EX_ener1c_t2[idx] <- scale(data$EX_ener1_t2[idx], center = TRUE, scale = FALSE)
data$EX_ener11c_t2[idx] <- data$EX_ener1_t2[idx] - mean(data$EX_ener1_t1[idx], na.rm = TRUE)

data$EX_ener2c_t1[idx] <- scale(data$EX_ener2_t1[idx], center = TRUE, scale = FALSE)
data$EX_ener2c_t2[idx] <- scale(data$EX_ener2_t2[idx], center = TRUE, scale = FALSE)
data$EX_ener21c_t2[idx] <- data$EX_ener2_t2[idx] - mean(data$EX_ener2_t1[idx], na.rm = TRUE)

data$EX_ener3c_t1[idx] <- scale(data$EX_ener3_t1[idx], center = TRUE, scale = FALSE)
data$EX_ener3c_t2[idx] <- scale(data$EX_ener3_t2[idx], center = TRUE, scale = FALSE)
data$EX_ener31c_t2[idx] <- data$EX_ener3_t2[idx] - mean(data$EX_ener3_t1[idx], na.rm = TRUE)

data$EX_ener4c_t1[idx] <- scale(data$EX_ener4_t1[idx], center = TRUE, scale = FALSE)
data$EX_ener4c_t2[idx] <- scale(data$EX_ener4_t2[idx], center = TRUE, scale = FALSE)
data$EX_ener41c_t2[idx] <-  data$EX_ener4_t2[idx] - mean(data$EX_ener4_t1[idx], na.rm = TRUE)

### Assertiveness ####
data$EX_ass1c_t1[idx] <- scale(data$EX_ass1_t1[idx], center = TRUE, scale = FALSE)
data$EX_ass1c_t2[idx] <- scale(data$EX_ass1_t2[idx], center = TRUE, scale = FALSE)
data$EX_ass11c_t2[idx] <- data$EX_ass1_t2[idx] - mean(data$EX_ass1_t1[idx], na.rm = TRUE)

data$EX_ass2c_t1[idx] <- scale(data$EX_ass2_t1[idx], center = TRUE, scale = FALSE)
data$EX_ass2c_t2[idx] <- scale(data$EX_ass2_t2[idx], center = TRUE, scale = FALSE)
data$EX_ass21c_t2[idx] <- data$EX_ass2_t2[idx] - mean(data$EX_ass2_t1[idx], na.rm = TRUE)

data$EX_ass3c_t1[idx] <- scale(data$EX_ass3_t1[idx], center = TRUE, scale = FALSE)
data$EX_ass3c_t2[idx] <- scale(data$EX_ass3_t2[idx], center = TRUE, scale = FALSE)
data$EX_ass31c_t2[idx] <- data$EX_ass3_t2[idx] - mean(data$EX_ass3_t1[idx], na.rm = TRUE)

data$EX_ass4c_t1[idx] <- scale(data$EX_ass4_t1[idx], center = TRUE, scale = FALSE)
data$EX_ass4c_t2[idx] <- scale(data$EX_ass4_t2[idx], center = TRUE, scale = FALSE)
data$EX_ass41c_t2[idx] <- data$EX_ass4_t2[idx] - mean(data$EX_ass4_t1[idx], na.rm = TRUE)

### Socialbility ####
data$EX_so1c_t1[idx] <- scale(data$EX_so1_t1[idx], center = TRUE, scale = FALSE)
data$EX_so1c_t2[idx] <- scale(data$EX_so1_t2[idx], center = TRUE, scale = FALSE)
data$EX_so11c_t2[idx] <- data$EX_so1_t2[idx] - mean(data$EX_so1_t1[idx], na.rm = TRUE)

data$EX_so2c_t1[idx] <- scale(data$EX_so2_t1[idx], center = TRUE, scale = FALSE)
data$EX_so2c_t2[idx] <- scale(data$EX_so2_t2[idx], center = TRUE, scale = FALSE)
data$EX_so21c_t2[idx] <- data$EX_so2_t2[idx] - mean(data$EX_so2_t1[idx], na.rm = TRUE)

data$EX_so3c_t1[idx] <- scale(data$EX_so3_t1[idx], center = TRUE, scale = FALSE)
data$EX_so3c_t2[idx] <- scale(data$EX_so3_t2[idx], center = TRUE, scale = FALSE)
data$EX_so31c_t2[idx] <- data$EX_so3_t2[idx] - mean(data$EX_so3_t1[idx], na.rm = TRUE)

data$EX_so4c_t1[idx] <- scale(data$EX_so4_t1[idx], center = TRUE, scale = FALSE)
data$EX_so4c_t2[idx] <- scale(data$EX_so4_t2[idx], center = TRUE, scale = FALSE)
data$EX_so41c_t2[idx] <- data$EX_so4_t2[idx] - mean(data$EX_so4_t1[idx], na.rm = TRUE)

## Motive dispositions ####

data$M_ACH1c[idx] <- scale(data$M_ACH1[idx], center = TRUE, scale = FALSE)
data$M_ACH1c_t1[idx] <- scale(data$M_ACH1_t1[idx], center = TRUE, scale = FALSE)
data$M_ACH2c_t1[idx] <- scale(data$M_ACH2_t1[idx], center = TRUE, scale = FALSE)
data$M_ACH3c_t1[idx] <- scale(data$M_ACH3_t1[idx], center = TRUE, scale = FALSE)
data$M_ACH4c_t1[idx] <- scale(data$M_ACH4_t1[idx], center = TRUE, scale = FALSE)
data$M_ACH5c_t1[idx] <- scale(data$M_ACH5_t1[idx], center = TRUE, scale = FALSE)
data$M_ACH6c_t1[idx] <- scale(data$M_ACH6_t1[idx], center = TRUE, scale = FALSE)

data$M_INT1c[idx] <- scale(data$M_INT1[idx], center = TRUE, scale = FALSE)
data$M_INT1c_t1[idx] <- scale(data$M_INT1_t1[idx], center = TRUE, scale = FALSE)
data$M_INT2c_t1[idx] <- scale(data$M_INT2_t1[idx], center = TRUE, scale = FALSE)
data$M_INT3c_t1[idx] <- scale(data$M_INT3_t1[idx], center = TRUE, scale = FALSE)
data$M_INT4c_t1[idx] <- scale(data$M_INT4_t1[idx], center = TRUE, scale = FALSE)
data$M_INT5c_t1[idx] <- scale(data$M_INT5_t1[idx], center = TRUE, scale = FALSE)
data$M_INT6c_t1[idx] <- scale(data$M_INT6_t1[idx], center = TRUE, scale = FALSE)


data$M_AFF1c[idx] <- scale(data$M_AFF1[idx], center = TRUE, scale = FALSE)
data$M_AFF1c_t1[idx] <- scale(data$M_AFF1_t1[idx], center = TRUE, scale = FALSE)
data$M_AFF2c_t1[idx] <- scale(data$M_AFF2_t1[idx], center = TRUE, scale = FALSE)
data$M_AFF3c_t1[idx] <- scale(data$M_AFF3_t1[idx], center = TRUE, scale = FALSE)
data$M_AFF4c_t1[idx] <- scale(data$M_AFF4_t1[idx], center = TRUE, scale = FALSE)
data$M_AFF5c_t1[idx] <- scale(data$M_AFF5_t1[idx], center = TRUE, scale = FALSE)
data$M_AFF6c_t1[idx] <- scale(data$M_AFF6_t1[idx], center = TRUE, scale = FALSE)

data$M_FEAR1c[idx] <- scale(data$M_FEAR1[idx], center = TRUE, scale = FALSE)
data$M_FEAR1c_t1[idx] <- scale(data$M_FEAR1_t1[idx], center = TRUE, scale = FALSE)
data$M_FEAR2c_t1[idx] <- scale(data$M_FEAR2_t1[idx], center = TRUE, scale = FALSE)
data$M_FEAR3c_t1[idx] <- scale(data$M_FEAR3_t1[idx], center = TRUE, scale = FALSE)
data$M_FEAR4c_t1[idx] <- scale(data$M_FEAR4_t1[idx], center = TRUE, scale = FALSE)
data$M_FEAR5c_t1[idx] <- scale(data$M_FEAR5_t1[idx], center = TRUE, scale = FALSE)
data$M_FEAR6c_t1[idx] <- scale(data$M_FEAR6_t1[idx], center = TRUE, scale = FALSE)

data$M_PW1c[idx] <- scale(data$M_PW1[idx], center = TRUE, scale = FALSE)
data$M_PW1c_t1[idx] <- scale(data$M_PW1_t1[idx], center = TRUE, scale = FALSE)
data$M_PW2c_t1[idx] <- scale(data$M_PW2_t1[idx], center = TRUE, scale = FALSE)
data$M_PW3c_t1[idx] <- scale(data$M_PW3_t1[idx], center = TRUE, scale = FALSE)
data$M_PW4c_t1[idx] <- scale(data$M_PW4_t1[idx], center = TRUE, scale = FALSE)
data$M_PW5c_t1[idx] <- scale(data$M_PW5_t1[idx], center = TRUE, scale = FALSE)
data$M_PW6c_t1[idx] <- scale(data$M_PW6_t1[idx], center = TRUE, scale = FALSE)

## Prolific effect coded ####
data$prolific_e <- ifelse(data$prolific == 0, -0.5,
                          ifelse(data$prolific == 1, 0.5, NA))


## Save data ####
save(data, file="data/data.Rda")


# END ####
rm(list = ls())

