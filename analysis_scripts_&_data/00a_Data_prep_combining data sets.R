# Title: SKIPPER - Changes in social engagement and emotional resilience skills following interventions ####
# Script: Combining Prolific and Non-Prolific data, preparation for study
# Author of the script: Maria Jalynskij



# 0 Load packages and data at T1 ####
## Load packages
packages <- c("readr", "tidyverse", "purrr", "dplyr")
lapply(packages, library, character.only = TRUE)
rm(packages)

## Load data
load("data/df1.Rda")
load("data/df1_prolific.Rda") # created_t1, ended_t1, Germany, country, motive2
df1$country <- NA 
df1_prolific <- subset(df1_prolific, select = -c(created_t1, ended_t1, germany, motive2)) #-country
sum(is.na(df1$participated_t1))
sum(is.na(df1_prolific$participated_t1))

load("data/df_edu.Rda")
load("data/df_edu_prolific.Rda") #created_edu, ended_edu, r5_1, r5_2, r5_3, r5_4, r5_5, r6_1, r6_2, r6_3, r6_4, r6_5
df_prolific <- subset(df_prolific, select = -c(created_edu, ended_edu, r5_1, r5_2, r5_3, r5_4, r5_5, r6_1, r6_2, r6_3, r6_4, r6_5))

load("data/df_group.Rda") # activities_se7, review_se7 
df_group <- subset(df_group, select = -c(activities_se7, review_se7))
load("data/df_group_prolific.Rda")

load("data/df2.Rda") # created_t2, ended_t2
load("data/df2_prolific.Rda")
setdiff(names(df2), names(df2_prolific))
df2_prolific <- subset(df2_prolific, select = -c(created_t2, ended_t2))
sum(is.na(df2$participated_t2))
sum(is.na(df2_prolific$participated_t2))


# 1 Prepare data ####
## Non- vs. Prolific-Sample ####
df1$prolific <- 0
df1_prolific$prolific <- 1

df$prolific <- 0
df_prolific$prolific <- 1

df_group$prolific <- 0
df_group_prolific$prolific <- 1

df2$prolific <- 0
df2_prolific$prolific <- 1


sum(duplicated(df1$personid))
sum(duplicated(df1_prolific$personid))

sum(duplicated(df$personid))
sum(duplicated(df_prolific$personid))

sum(duplicated(df_group$personid))
sum(duplicated(df_group_prolific$personid))

sum(duplicated(df2$personid))
sum(duplicated(df2_prolific$personid))


## Combine data ####
df11 <- rbind(df1, df1_prolific)

df00 <- rbind(df, df_prolific)

df_group1 <- rbind(df_group, df_group_prolific)

df22 <- rbind(df2, df2_prolific)

table(!is.na(df11$prolific))
table(!is.na(df00$prolific))
table(!is.na(df_group1$prolific))
table(!is.na(df22$prolific))

sum(duplicated(df11$personid))
sum(duplicated(df22$personid))
sum(duplicated(df_group1$personid))
sum(duplicated(df00$personid))


dfs <- list(df11, df22, df_group1, df00)

data <- reduce(dfs, full_join, by = "personid") %>%
  mutate(prolific = coalesce(!!!select(., starts_with("prolific")))) %>%
  select(-starts_with("prolific."))


rm(df1, df1_prolific, df11, 
   df_group, df_group_prolific, df_group1,
   df, df_prolific, df00,
   df2, df2_prolific, df22, dfs)

sum(is.na(data$participated_t1))
sum(is.na(data$participated_t2))


## participation at T1 and T2 ####
data %>%
  count(participated_t1, participated_t2)


data$participated_t2 <- ifelse(data$participated_t1 == 1 & is.na(data$participated_t2), 0,
                               ifelse(data$participated_t1 == 1 & data$participated_t2 == 1, 1,
                                      ifelse(data$participated_t1 == 1 & data$participated_t2 == 0, 0,
                                             ifelse(data$participated_t1 == 0 & data$participated_t2 == 0, 0, NA))))

data %>%
  count(participated_t1, participated_t2)


# 2 Data for study analyses ####

data <- subset(data, select = c(created_demogr_t1:relation_status, relation_cohab, edu:study_discipline, country, 
                                created_bessi_t1:ended_bessi_t1,
                                SE_lead1_t1, ER_stre1_t1,	ER_opti1_t1, SE_pers1_t1, SE_expr1_t1, ER_angm1_t1,
                                SE_conv1_t1, ER_conf1_t1, ER_impu1_t1, SE_lead2_t1, ER_stre2_t1, ER_opti2_t1,
                                SE_pers2_t1, SE_expr2_t1,	ER_angm2_t1, SE_conv2_t1,	ER_conf2_t1, ER_impu2_t1,
                                SE_lead3_t1, ER_stre3_t1,	ER_opti3_t1, SE_pers3_t1,	SE_expr3_t1, ER_angm3_t1,
                                SE_conv3_t1, ER_conf3_t1,	ER_impu3_t1, SE_lead4_t1,	ER_stre4_t1, ER_opti4_t1,
                                SE_pers4_t1, SE_expr4_t1, ER_angm4_t1, SE_conv4_t1,	ER_conf4_t1, ER_impu4_t1,
                                SE_lead5_t1, ER_stre5_t1, ER_opti5_t1, SE_pers5_t1, SE_expr5_t1, ER_angm5_t1,
                                SE_conv5_t1, ER_conf5_t1, ER_impu5_t1, validity_check1, SE_lead6_t1, ER_stre6_t1,
                                ER_opti6_t1, SE_pers6_t1,	SE_expr6_t1, ER_angm6_t1, validity_check2, SE_conv6_t1,
                                ER_conf6_t1, ER_impu6_t1, 
                                ls_bessi_t1, 
                                created_ums_t1:M_ACH6_t1, M_AFF5_t1:M_PW6_t1, ls_ums_t1, 
                                created_bfi_t1:ended_bfi_t1, 
                                EX_so1_t1,	NE_anx1_t1_R,	EX_ass1_t1,	NE_depr1_t1_R,	EX_ener1_t1_R,	NE_emo1_t1,
                                EX_so2_t1_R,	NE_anx2_t1,	EX_ass2_t1,	NE_depr2_t1_R,	EX_ener2_t1_R,	NE_emo2_t1_R,
                                EX_so3_t1_R,	NE_anx3_t1,	EX_ass3_t1_R,	NE_depr3_t1,	EX_ener3_t1,	NE_emo3_t1_R,
                                EX_so4_t1,	NE_anx4_t1_R,	EX_ass4_t1_R,	NE_depr4_t1,	EX_ener4_t1,	NE_emo4_t1,
                                NE_anx1_t1,	NE_anx4_t1,	NE_depr1_t1,	NE_depr2_t1,	NE_emo2_t1,	NE_emo3_t1,	EST_anx1_t1,
                                EST_anx4_t1,	EST_depr1_t1,	EST_depr2_t1,	EST_emo2_t1,	EST_emo3_t1,	EST_anx2_t1,
                                EST_anx3_t1,	EST_depr3_t1,	EST_depr4_t1,	EST_emo1_t1,	EST_emo4_t1,	EX_ass3_t1,
                                EX_ass4_t1,	EX_so2_t1,	EX_so3_t1,	EX_ener1_t1,	EX_ener2_t1, ls_bfi_t1,
                                SM_TIME1:OPN1, M_ACH1:M_INT1,
                                LS1, SEST1,
                                created_bessi_t2:ended_bessi_t2, BESSI_check1, BESSI_check2,
                                SE_lead1_t2,	ER_stre1_t2,	ER_opti1_t2,	SE_pers1_t2,	SE_expr1_t2,
                                ER_angm1_t2,	SE_conv1_t2,	ER_conf1_t2,	ER_impu1_t2,	SE_lead2_t2,
                                ER_stre2_t2,	ER_opti2_t2,	SE_pers2_t2,	SE_expr2_t2,	ER_angm2_t2,	
                                SE_conv2_t2,	ER_conf2_t2,	ER_impu2_t2,	SE_lead3_t2,	ER_stre3_t2,
                                ER_opti3_t2,	SE_pers3_t2,	SE_expr3_t2,	ER_angm3_t2,	SE_conv3_t2,
                                ER_conf3_t2,	ER_impu3_t2,	SE_lead4_t2, ER_stre4_t2,	ER_opti4_t2,
                                SE_pers4_t2,	SE_expr4_t2,	ER_angm4_t2,	SE_conv4_t2,	ER_conf4_t2,
                                ER_impu4_t2,	SE_lead5_t2,	ER_stre5_t2,	ER_opti5_t2,	SE_pers5_t2,
                                SE_expr5_t2,	ER_angm5_t2,	SE_conv5_t2,	ER_conf5_t2,	ER_impu5_t2,
                                SE_lead6_t2,	ER_stre6_t2,	ER_opti6_t2,	SE_pers6_t2,	SE_expr6_t2, 
                                ER_angm6_t2,	SE_conv6_t2,	ER_conf6_t2,	validity1_t2,	ER_impu6_t2,
                                ls_bessi_t2, 
                                created_bfi_t2:ended_bfi_t2, EX_so1_t2,	NE_anx1_t2_R,	EX_ass1_t2,	
                                NE_depr1_t2_R,	EX_ener1_t2_R,	NE_emo1_t2,	EX_so2_t2_R,	NE_anx2_t2,
                                EX_ass2_t2,	NE_depr2_t2_R, EX_ener2_t2_R, NE_emo2_t2_R, EX_so3_t2_R,
                                NE_anx3_t2, EX_ass3_t2_R, NE_depr3_t2, EX_ener3_t2,	NE_emo3_t2_R,	
                                EX_so4_t2, NE_anx4_t2_R, EX_ass4_t2_R, NE_depr4_t2,	EX_ener4_t2, 
                                NE_emo4_t2, NE_anx1_t2,	NE_anx4_t2,	NE_depr1_t2, NE_depr2_t2,	NE_emo2_t2,
                                NE_emo3_t2,	EST_anx1_t2, EST_anx4_t2,	EST_depr1_t2,	EST_depr2_t2,	EST_emo2_t2,
                                EST_emo3_t2, EST_anx2_t2,	EST_anx3_t2, EST_depr3_t2, EST_depr4_t2, EST_emo1_t2,
                                EST_emo4_t2, EX_ass3_t2, EX_ass4_t2, EX_so2_t2,	EX_so3_t2, EX_ener1_t2, EX_ener2_t2,
                                ls_bfi_t2, ER_STRE2, ER_OPTI2, ER_ANGM2, ER_CONF2, ER_IMPU2,
                                SE_LEAD2, SE_PERS2, SE_EXPR2, SE_CONV2, ERD2, SED2,
                                EX_SO2, EX_ASS2, EX_ENER2, 
                                NE_ANX2, NE_EMO2, NE_DEPR2,
                                EST_ANX2, EST_EMO2, EST_DEPR2,
                                EX2, NE2, EST2,
                                participated_t1, participated_t2,
                                ER_motivation_t1, SE_motivation_t1,
                                group_selection, group, groupER, groupSE,
                                prolific))



data <- subset(data, select = c(-NC_ADM1_t1, -NC_ADM2_t1, -NC_ADM3_t1,
                                -NC_RIV1_t1, -NC_RIV2_t1, -NC_RIV3_t1))


# 3 Save data ####
save(data, file="data/data.Rda")


# END ####
rm(list = ls())
