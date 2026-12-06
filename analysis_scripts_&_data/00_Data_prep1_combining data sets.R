# Title: SKIPPER - Main study ####
# Script: Combining Prolific and Non-Prolific data
# Author: [removed]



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

data <- subset(data, select = c(created_demogr_t1:relation_cohab, country, created_bessi_t1:ls_bessi_t1, 
                                created_ums_t1:M_ACH6_t1, M_AFF5_t1:M_PW6_t1, ls_ums_t1, 
                                created_bfi_t1:AG_tru4_t1, CSN_org1_t1:OPN_curi4_t1, ls_bfi_t1,
                                SM_TIME1:OPN1, M_ACH1:M_INT1,
                                LS1, SEST1,
                                created_bessi_t2:ls_bessi_t2, 
                                created_bfi_t2:AG_tru4_t2, CSN_org1_t2:OPN_curi4_t2, ls_bfi_t2,
                                SM_TIME2:OPN2,
                                participated_t1, participated_t2,
                                ER_motivation_t1, SE_motivation_t1,
                                group_selection, group, groupER, groupSE,
                                prolific))

data <- subset(data, select = c(-NC_ADM1_t1, -NC_ADM2_t1, -NC_ADM3_t1,
                                -NC_RIV1_t1, -NC_RIV2_t1, -NC_RIV3_t1,
                                -SE1_t1_R, -SE2_t1, -SE3_t1,
                                -SE1_t2_R, -SE2_t2, -SE3_t2))


# 3 Save data ####
save(data, file="data/data.Rda")


# END ####
rm(list = ls())
