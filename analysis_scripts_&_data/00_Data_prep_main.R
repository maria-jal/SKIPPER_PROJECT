# Title: SKIPPER - Main study ####
# Script: Data preparation 
# Author: [removed]


## Install packages ####
#lapply(packages, install.packages, character.only = TRUE) # execute this line only ones

## Load packages ####
packages <- c("readr", "tidyverse", "purrr", "psych", "dplyr", "car", "careless")
lapply(packages, library, character.only = TRUE)
rm(packages)

## Load data ####
### Time1 ####

df1_demogr <- read_csv2("data/T10/T1_1_Demographics_MainStudy.csv")
df1_demogr <- df1_demogr[!duplicated(df1_demogr$personid, fromLast = TRUE), ]

df1_bessi <- read_csv2("data/T10/T1_2_BESSI_MainStudy.csv")
df1_bessi <- df1_bessi[!duplicated(df1_bessi$personid, fromLast= TRUE), ]

df1_ums_narq <- read_csv2("data/T10/T1_3_MotivesNARQ_MainStudy.csv")
df1_ums_narq <- df1_ums_narq[!duplicated(df1_ums_narq$personid, fromLast = TRUE), ]

df1_bfi <- read_csv2("data/T10/T1_4_BFI_MainStudy.csv")
df1_bfi <- df1_bfi[!duplicated(df1_bfi$personid, fromLast = TRUE), ]

df1_perf <- read_csv2("data/T10/T1_5_PERF_MainStudy.csv")
df1_perf <- df1_perf[!duplicated(df1_perf$personid, fromLast = TRUE), ]

df1_swb <- read_csv2("data/T10/T1_6_PANAS_MainStudy.csv")
df1_swb <- df1_swb[!duplicated(df1_swb$personid, fromLast = TRUE), ]

### Before six weeks ####

df_prior <- read_csv2("data/T11/T0_2_Prior_knowledge_MainStudy.csv")
df_prior <- df_prior[!duplicated(df_prior$personid, fromLast = TRUE),]

df_pers_edu <- read_csv2("data/T11/T0_3_Educ_personality_MainStudy.csv")
df_pers_edu <- df_pers_edu[!duplicated(df_pers_edu$personid, fromLast = TRUE), ]

df_skills_edu <- read_csv2("data/T11/T0_4_Educ_skills_MainStudy.csv")
df_skills_edu <- df_skills_edu[!duplicated(df_skills_edu$personid, fromLast = TRUE), ]

df_quiz <- read_csv2("data/T11/T0_5_Quiz_MainStudy.csv")
df_quiz <- df_quiz[!duplicated(df_quiz$personid, fromLast = TRUE), ]

df_group <- read_csv2("data/T11/T0_6_Randomization_MainStudy.csv")
df_group <- df_group[!duplicated(df_group$personid, fromLast = TRUE), ]

### Six weeks ####
#### Control group (CG) ####

cg1 <- read_csv2("data/T12_CG/CG1_MainStudy.csv")
cg1 <- cg1[!duplicated(cg1$personid, fromLast = TRUE),]

cg2 <- read_csv2("data/T12_CG/CG2_MainStudy.csv")
cg2 <- cg2[!duplicated(cg2$personid, fromLast = TRUE),]

cg3 <- read_csv2("data/T12_CG/CG3_MainStudy.csv")
cg3 <- cg3[!duplicated(cg3$personid, fromLast = TRUE),]

cg4 <- read_csv2("data/T12_CG/CG4_MainStudy.csv")
cg4 <- cg4[!duplicated(cg4$personid, fromLast = TRUE),]

cg5 <- read_csv2("data/T12_CG/CG5_MainStudy.csv")
cg5 <- cg5[!duplicated(cg5$personid, fromLast = TRUE),]

cg6 <- read_csv2("data/T12_CG/CG6_MainStudy.csv")
cg6 <- cg6[!duplicated(cg6$personid, fromLast = TRUE),]

cg7 <- read_csv2("data/T12_CG/CG7_MainStudy.csv")
cg7 <- cg7[!duplicated(cg7$personid, fromLast = TRUE),]

#### Emotional resilience group (ER) ####

er1 <- read_csv2("data/T12_ER/ER1_MainStudy.csv")
er1 <- er1[!duplicated(er1$personid, fromLast = TRUE),]

er2 <- read_csv2("data/T12_ER/ER2_MainStudy.csv")
er2 <- er2[!duplicated(er2$personid, fromLast = TRUE),]

er3 <- read_csv2("data/T12_ER/ER3_MainStudy.csv")
er3 <- er3[!duplicated(er3$personid, fromLast = TRUE),]

er4 <- read_csv2("data/T12_ER/ER4_MainStudy.csv")
er4 <- er4[!duplicated(er4$personid, fromLast = TRUE),]

er5 <- read_csv2("data/T12_ER/ER5_MainStudy.csv")
er5 <- er5[!duplicated(er5$personid, fromLast = TRUE),]

er6 <- read_csv2("data/T12_ER/ER6_MainStudy.csv")
er6 <- er6[!duplicated(er6$personid, fromLast = TRUE),]

er7 <- read_csv2("data/T12_ER/ER7_MainStudy.csv")
er7 <- er7[!duplicated(er7$personid, fromLast = TRUE),]

#### Social engagement group (SE) ####

se1 <- read_csv2("data/T12_SE/SE1_MainStudy.csv")
se1 <- se1[!duplicated(se1$personid, fromLast = TRUE),]

se2 <- read_csv2("data/T12_SE/SE2_MainStudy.csv")
se2 <- se2[!duplicated(se2$personid, fromLast = TRUE),]
names(se2)[names(se2) %in% 
                      c("rueckblick_6_SE", "rueckblick_5_SE")] <-
  c("rueckblick_5_SE", "rueckblick_6_SE")


se3 <- read_csv2("data/T12_SE/SE3_MainStudy.csv")
se3 <- se3[!duplicated(se3$personid, fromLast = TRUE),]
names(se3)[names(se3) %in% 
             c("rueckblick_6_SE", "rueckblick_5_SE")] <-
  c("rueckblick_5_SE", "rueckblick_6_SE")

se4 <- read_csv2("data/T12_SE/SE4_MainStudy.csv")
se4 <- se4[!duplicated(se4$personid, fromLast = TRUE),]
names(se4)[names(se4) %in% 
             c("rueckblick_6_SE", "rueckblick_5_SE")] <-
  c("rueckblick_5_SE", "rueckblick_6_SE")

se5 <- read_csv2("data/T12_SE/SE5_MainStudy.csv")
se5 <- se5[!duplicated(se5$personid, fromLast = TRUE),]
names(se5)[names(se5) %in% 
             c("rueckblick_6_SE", "rueckblick_5_SE")] <-
  c("rueckblick_5_SE", "rueckblick_6_SE")

se6 <- read_csv2("data/T12_SE/SE6_MainStudy.csv")
se6 <- se6[!duplicated(se6$personid, fromLast = TRUE),]
names(se6)[names(se6) %in% 
             c("rueckblick_6_SE", "rueckblick_5_SE")] <-
  c("rueckblick_5_SE", "rueckblick_6_SE")

se7 <- read_csv2("data/T12_SE/SE7_MainStudy.csv")
se7 <- se7[!duplicated(se7$personid, fromLast = TRUE),]


### Time2 ####

df2_bessi <- read_csv2("data/T20/T2_2_BESSI_MainStudy.csv")
df2_bessi <- df2_bessi[!duplicated(df2_bessi$personid, fromLast= TRUE), ]

df2_bfi <- read_csv2("data/T20/T2_3_BFI_MainStudy.csv")
df2_bfi <- df2_bfi[!duplicated(df2_bfi$personid, fromLast= TRUE), ]

df2_narq <- read_csv2("data/T20/T2_4_NARC_MainStudy.csv")
df2_narq <- df2_narq[!duplicated(df2_narq$personid, fromLast= TRUE), ]

df2_swb <- read_csv2("data/T20/T2_5_PANAS_MainStudy.csv")
df2_swb <- df2_swb[!duplicated(df2_swb$personid, fromLast= TRUE), ]

df_top_train <- read_csv2("data/T20/T2_61_TrainingTops_MainStudy.csv")
df_top_train <- df_top_train[!duplicated(df_top_train$personid, fromLast= TRUE), ]

df_train_int<- read_csv2("data/T20/T2_62_TrainingInterest_MainStudy.csv")
df_train_int <- df_train_int[!duplicated(df_train_int$personid, fromLast= TRUE), ]


### Time3 ####

#### BESSI T3
df3_bessi <- read_csv2("data/T30/T3_2_BESSI_MainStudy.csv")

df3_bessi_b <- df3_bessi[as.Date(df3_bessi$created) < as.Date("2025-04-14"), ]
df3_bessi_a <- df3_bessi[as.Date(df3_bessi$created) >= as.Date("2025-04-14"), ]


df3_bessi_b <- df3_bessi_b[!duplicated(df3_bessi_b$personid, fromLast= FALSE), ]
df3_bessi_a <- df3_bessi_a[!(df3_bessi_a$personid == "Q_lyBT2EM_m" & df3_bessi_a$iteration == 29), ] #Q_lyBT2EM_m
df3_bessi_a <- df3_bessi_a[!(df3_bessi_a$personid == "krad3GP1W_m"), ] #krad3GP1W_m; PLEASE CHECK

# due to technical error a second invitation was send but participants did participated already
df3_bessi_a <- df3_bessi_a[df3_bessi_a$personid != "ZqgLgY110_m", ] 
df3_bessi_a <- df3_bessi_a[df3_bessi_a$personid != "qxr589vJc_m", ]
#df3_bessi_a <- df3_bessi_a[df3_bessi_a$personid != "clearSeaS_m", ]

df3_bessi <- rbind(df3_bessi_b, df3_bessi_a)
rm(df3_bessi_b, df3_bessi_a)


#### BFI T3
df3_bfi <- read_csv2("data/T30/T3_3_BFI_MainStudy.csv")
df3_bfi_b <- df3_bfi[as.Date(df3_bfi$created) < as.Date("2025-05-29"),]
df3_bfi_a <- df3_bfi[as.Date(df3_bfi$created) >= as.Date("2025-05-29"),]

df3_bfi_b <- df3_bfi_b[df3_bfi_b$personid != "a6nIfP4rK_m",]

df3_bfi <- rbind(df3_bfi_b, df3_bfi_a)
df3_bfi <- df3_bfi[!duplicated(df3_bfi$personid, fromLast= TRUE), ]

rm(df3_bfi_a, df3_bfi_b)

#### NARQ T3
df3_narq <- read_csv2("data/T30/T3_4_NARC_MainStudy.csv")
df3_narq_b <- df3_narq[as.Date(df3_narq$created) < as.Date("2025-05-29"),]
df3_narq_a <- df3_narq[as.Date(df3_narq$created) >= as.Date("2025-05-29"),]

df3_narq_b <- df3_narq_b[df3_narq_b$personid != "a6nIfP4rK_m",]

df3_narq <- rbind(df3_narq_b, df3_narq_a)

df3_narq <- df3_narq[!duplicated(df3_narq$personid, fromLast= TRUE), ]

rm(df3_narq_a, df3_narq_b)


#### PANAS T3
df3_swb <- read_csv2("data/T30/T3_5_PANAS_MainStudy.csv")

df3_swb_b <- df3_swb[as.Date(df3_swb$created) < as.Date("2025-05-29"),]
df3_swb_a <- df3_swb[as.Date(df3_swb$created) >= as.Date("2025-05-29"),]

df3_swb_b <- df3_swb_b[df3_swb_b$personid != "a6nIfP4rK_m",]

df3_swb <- rbind(df3_swb_b, df3_swb_a)

df3_swb <- df3_swb[!duplicated(df3_swb$personid, fromLast= TRUE), ]

rm(df3_swb_a, df3_swb_b)

#ZqgLgY110_m, 1zzbtumbd_m a6nIfP4rK_m (deleted at 2025-06-11, also from T2), 


# Code to check which IDs are duplicates
#n_occur <- data.frame(table(df3_narq$personid))
#n_occur[n_occur$Freq > 1,]
#rm(n_occur)

# 1 Data preparation ####
## 1A Remove own participation (pre-testing) ####
### and data where errors occurred during the data collection ####
df1_demogr <- df1_demogr[!(df1_demogr$personid %in% 
                             c("_m", "darkSpade_m", "adventuro_m", "distinctS_m", "adorableA_m", "DxfTXM1lJ_m", "lightGoos_m", "clearSeaS_m", "baFReMEFR_m", "smilingDh_m", "XDMHNpCQ5_m", "happyGarX_m", "jXBPZVAn5_m")), ]  #y2t3HqjRw_m

df1_bessi <- df1_bessi[!(df1_bessi$personid %in%
                           c("_m", "darkSpade_m", "adventuro_m", "distinctS_m", "adorableA_m", "DxfTXM1lJ_m", "lightGoos_m", "clearSeaS_m", "baFReMEFR_m", "smilingDh_m", "XDMHNpCQ5_m", "jXBPZVAn5_m")), ]  #y2t3HqjRw_m


df1_ums_narq <- df1_ums_narq[!(df1_ums_narq$personid %in%
                                 c("_m", "darkSpade_m", "adventuro_m", "distinctS_m", "adorableA_m", "DxfTXM1lJ_m", "lightGoos_m", "clearSeaS_m", "baFReMEFR_m", "smilingDh_m", "XDMHNpCQ5_m", "jXBPZVAn5_m")), ]  #y2t3HqjRw_m

df1_bfi <- df1_bfi[!(df1_bfi$personid %in%
                       c("_m", "darkSpade_m", "adventuro_m", "distinctS_m", "adorableA_m", "DxfTXM1lJ_m", "lightGoos_m", "clearSeaS_m", "baFReMEFR_m", "smilingDh_m", "XDMHNpCQ5_m", "jXBPZVAn5_m")), ]  #y2t3HqjRw_m

df1_perf <- df1_perf[!(df1_perf$personid %in%
                         c("_m", "darkSpade_m", "adventuro_m", "distinctS_m", "adorableA_m", "DxfTXM1lJ_m", "lightGoos_m", "clearSeaS_m", "baFReMEFR_m", "smilingDh_m", "XDMHNpCQ5_m", "jXBPZVAn5_m")), ]  #y2t3HqjRw_m

df1_swb <- df1_swb[!(df1_swb$personid %in%
                       c("_m", "darkSpade_m", "adventuro_m", "distinctS_m", "adorableA_m", "DxfTXM1lJ_m", "lightGoos_m", "clearSeaS_m", "baFReMEFR_m", "smilingDh_m", "XDMHNpCQ5_m", "jXBPZVAn5_m")), ]  #y2t3HqjRw_m

### number of participants who finished T1

### Before six weeks ####

df_prior <- df_prior[!(df_prior$personid %in%
                         c("_m", "darkSpade_m", "adventuro_m", "distinctS_m", "adorableA_m", "DxfTXM1lJ_m", "lightGoos_m", "clearSeaS_m", "baFReMEFR_m", "smilingDh_m", "XDMHNpCQ5_m", "happyGarX_m", "jXBPZVAn5_m")), ] #y2t3HqjRw_m



df_pers_edu <- df_pers_edu[!(df_pers_edu$personid %in%
                               c("_m", "darkSpade_m", "adventuro_m", "distinctS_m", "adorableA_m", "DxfTXM1lJ_m", "lightGoos_m", "clearSeaS_m", "baFReMEFR_m", "smilingDh_m", "XDMHNpCQ5_m", "happyGarX_m", "jXBPZVAn5_m")), ] #, "y2t3HqjRw_m"

df_skills_edu <- df_skills_edu[!(df_skills_edu$personid %in%
                                   c("_m", "darkSpade_m", "adventuro_m", "distinctS_m", "adorableA_m", "DxfTXM1lJ_m", "lightGoos_m", "clearSeaS_m", "baFReMEFR_m", "smilingDh_m", "XDMHNpCQ5_m", "happyGarX_m", "jXBPZVAn5_m")), ] # , "y2t3HqjRw_m"

df_quiz <- df_quiz[!(df_quiz$personid %in%
                       c("_m", "darkSpade_m", "adventuro_m", "distinctS_m", "adorableA_m", "DxfTXM1lJ_m", "lightGoos_m", "clearSeaS_m", "baFReMEFR_m", "smilingDh_m", "XDMHNpCQ5_m", "happyGarX_m", "jXBPZVAn5_m")), ] #, "y2t3HqjRw_m"

df_group <- df_group[!(df_group$personid %in%
                         c("_m", "darkSpade_m", "adventuro_m", "distinctS_m", "adorableA_m", "DxfTXM1lJ_m", "lightGoos_m", "clearSeaS_m", "baFReMEFR_m", "smilingDh_m", "XDMHNpCQ5_m", "happyGarX_m", "jXBPZVAn5_m")), ] # , "y2t3HqjRw_m"


### Six weeks ####
#### CG ####

cg1 <- cg1[!(cg1$personid %in%
               c("_m", "darkSpade_m", "adventuro_m", "distinctS_m", "adorableA_m", "DxfTXM1lJ_m", "lightGoos_m", "clearSeaS_m", "baFReMEFR_m", "smilingDh_m", "XDMHNpCQ5_m", "y2t3HqjRw_m", "jXBPZVAn5_m")), ]

cg2 <- cg2[!(cg2$personid %in%
               c("_m", "darkSpade_m", "adventuro_m", "distinctS_m", "adorableA_m", "DxfTXM1lJ_m", "lightGoos_m", "clearSeaS_m", "baFReMEFR_m", "smilingDh_m", "XDMHNpCQ5_m", "y2t3HqjRw_m", "jXBPZVAn5_m")), ]

cg3 <- cg3[!(cg3$personid %in%
               c("_m", "darkSpade_m", "adventuro_m", "distinctS_m", "adorableA_m", "DxfTXM1lJ_m", "lightGoos_m", "clearSeaS_m", "baFReMEFR_m", "smilingDh_m", "XDMHNpCQ5_m", "y2t3HqjRw_m", "jXBPZVAn5_m")), ]

cg4 <- cg4[!(cg4$personid %in%
               c("_m", "darkSpade_m", "adventuro_m", "distinctS_m", "adorableA_m", "DxfTXM1lJ_m", "lightGoos_m", "clearSeaS_m", "baFReMEFR_m", "smilingDh_m", "XDMHNpCQ5_m", "y2t3HqjRw_m", "jXBPZVAn5_m")), ]

cg5 <- cg5[!(cg5$personid %in%
               c("_m", "darkSpade_m", "adventuro_m", "distinctS_m", "adorableA_m", "DxfTXM1lJ_m", "lightGoos_m", "clearSeaS_m", "baFReMEFR_m", "smilingDh_m", "XDMHNpCQ5_m", "y2t3HqjRw_m", "jXBPZVAn5_m")), ]

cg6 <- cg6[!(cg6$personid %in%
               c("_m", "darkSpade_m", "adventuro_m", "distinctS_m", "adorableA_m", "DxfTXM1lJ_m", "lightGoos_m", "clearSeaS_m", "baFReMEFR_m", "smilingDh_m", "XDMHNpCQ5_m", "y2t3HqjRw_m", "jXBPZVAn5_m")), ]

cg7 <- cg7[!(cg7$personid %in%
               c("_m", "darkSpade_m", "adventuro_m", "distinctS_m", "adorableA_m", "DxfTXM1lJ_m", "lightGoos_m", "clearSeaS_m", "baFReMEFR_m", "smilingDh_m", "XDMHNpCQ5_m", "y2t3HqjRw_m", "jXBPZVAn5_m")), ]


#### ER ####

er1 <- er1[!(er1$personid %in%
               c("_m", "darkSpade_m", "adventuro_m", "distinctS_m", "adorableA_m", "DxfTXM1lJ_m", "lightGoos_m", "clearSeaS_m", "baFReMEFR_m", "smilingDh_m", "XDMHNpCQ5_m", "y2t3HqjRw_m", "jXBPZVAn5_m")), ]

er2 <- er2[!(er2$personid %in%
               c("_m", "darkSpade_m", "adventuro_m", "distinctS_m", "adorableA_m", "DxfTXM1lJ_m", "lightGoos_m", "clearSeaS_m", "baFReMEFR_m", "smilingDh_m", "XDMHNpCQ5_m", "y2t3HqjRw_m", "jXBPZVAn5_m")), ]

er3 <- er3[!(er3$personid %in%
               c("_m", "darkSpade_m", "adventuro_m", "distinctS_m", "adorableA_m", "DxfTXM1lJ_m", "lightGoos_m", "clearSeaS_m", "baFReMEFR_m", "smilingDh_m", "XDMHNpCQ5_m", "y2t3HqjRw_m", "jXBPZVAn5_m")), ]

er4 <- er4[!(er4$personid %in%
               c("_m", "darkSpade_m", "adventuro_m", "distinctS_m", "adorableA_m", "DxfTXM1lJ_m", "lightGoos_m", "clearSeaS_m", "baFReMEFR_m", "smilingDh_m", "XDMHNpCQ5_m", "y2t3HqjRw_m", "jXBPZVAn5_m")), ]

er5 <- er5[!(er5$personid %in%
               c("_m", "darkSpade_m", "adventuro_m", "distinctS_m", "adorableA_m", "DxfTXM1lJ_m", "lightGoos_m", "clearSeaS_m", "baFReMEFR_m", "smilingDh_m", "XDMHNpCQ5_m", "y2t3HqjRw_m", "jXBPZVAn5_m")), ]

er6 <- er6[!(er6$personid %in%
               c("_m", "darkSpade_m", "adventuro_m", "distinctS_m", "adorableA_m", "DxfTXM1lJ_m", "lightGoos_m", "clearSeaS_m", "baFReMEFR_m", "smilingDh_m", "XDMHNpCQ5_m", "y2t3HqjRw_m", "jXBPZVAn5_m")), ]

er7 <- er7[!(er7$personid %in%
               c("_m", "darkSpade_m", "adventuro_m", "distinctS_m", "adorableA_m", "DxfTXM1lJ_m", "lightGoos_m", "clearSeaS_m", "baFReMEFR_m", "smilingDh_m", "XDMHNpCQ5_m", "y2t3HqjRw_m", "jXBPZVAn5_m")), ]

#### SE ####

se1 <- se1[!(se1$personid %in%
               c("_m", "darkSpade_m", "adventuro_m", "distinctS_m", "adorableA_m", "DxfTXM1lJ_m", "lightGoos_m", "clearSeaS_m", "baFReMEFR_m", "smilingDh_m", "XDMHNpCQ5_m", "y2t3HqjRw_m", "jXBPZVAn5_m")), ]

se2 <- se2[!(se2$personid %in%
               c("_m", "darkSpade_m", "adventuro_m", "distinctS_m", "adorableA_m", "DxfTXM1lJ_m", "lightGoos_m", "clearSeaS_m", "baFReMEFR_m", "smilingDh_m", "XDMHNpCQ5_m", "y2t3HqjRw_m", "jXBPZVAn5_m")), ]

se3 <- se3[!(se3$personid %in%
               c("_m", "darkSpade_m", "adventuro_m", "distinctS_m", "adorableA_m", "DxfTXM1lJ_m", "lightGoos_m", "clearSeaS_m", "baFReMEFR_m", "smilingDh_m", "XDMHNpCQ5_m", "y2t3HqjRw_m", "jXBPZVAn5_m")), ]

se4 <- se4[!(se4$personid %in%
               c("_m", "darkSpade_m", "adventuro_m", "distinctS_m", "adorableA_m", "DxfTXM1lJ_m", "lightGoos_m", "clearSeaS_m", "baFReMEFR_m", "smilingDh_m", "XDMHNpCQ5_m", "y2t3HqjRw_m", "jXBPZVAn5_m")), ]

se5 <- se5[!(se5$personid %in%
               c("_m", "darkSpade_m", "adventuro_m", "distinctS_m", "adorableA_m", "DxfTXM1lJ_m", "lightGoos_m", "clearSeaS_m", "baFReMEFR_m", "smilingDh_m", "XDMHNpCQ5_m", "y2t3HqjRw_m", "jXBPZVAn5_m")), ]

se6 <- se6[!(se6$personid %in%
               c("_m", "darkSpade_m", "adventuro_m", "distinctS_m", "adorableA_m", "DxfTXM1lJ_m", "lightGoos_m", "clearSeaS_m", "baFReMEFR_m", "smilingDh_m", "XDMHNpCQ5_m", "y2t3HqjRw_m", "jXBPZVAn5_m")), ]

se7 <- se7[!(se7$personid %in%
               c("_m", "darkSpade_m", "adventuro_m", "distinctS_m", "adorableA_m", "DxfTXM1lJ_m", "lightGoos_m", "clearSeaS_m", "baFReMEFR_m", "smilingDh_m", "XDMHNpCQ5_m", "y2t3HqjRw_m", "jXBPZVAn5_m")), ]

### Time2 ####

df2_bessi <- df2_bessi[!(df2_bessi$personid %in%
                           c("_m", "darkSpade_m", "adventuro_m", "distinctS_m", "adorableA_m", "DxfTXM1lJ_m", "lightGoos_m", "clearSeaS_m", "baFReMEFR_m", "smilingDh_m", "XDMHNpCQ5_m", "y2t3HqjRw_m", "jXBPZVAn5_m")), ]

df2_bfi <- df2_bfi[!(df2_bfi$personid %in%
                       c("_m", "darkSpade_m", "adventuro_m", "distinctS_m", "adorableA_m", "DxfTXM1lJ_m", "lightGoos_m", "clearSeaS_m", "baFReMEFR_m", "smilingDh_m", "XDMHNpCQ5_m", "y2t3HqjRw_m", "jXBPZVAn5_m")), ]


df2_narq <- df2_narq[!(df2_narq$personid %in%
                         c("_m", "darkSpade_m", "adventuro_m", "distinctS_m", "adorableA_m", "DxfTXM1lJ_m", "lightGoos_m", "clearSeaS_m", "baFReMEFR_m", "smilingDh_m", "XDMHNpCQ5_m", "y2t3HqjRw_m", "jXBPZVAn5_m")), ]

df2_swb <- df2_swb[!(df2_swb$personid %in%
                       c("_m", "darkSpade_m", "adventuro_m", "distinctS_m", "adorableA_m", "DxfTXM1lJ_m", "lightGoos_m", "clearSeaS_m", "baFReMEFR_m", "smilingDh_m", "XDMHNpCQ5_m", "y2t3HqjRw_m", "jXBPZVAn5_m")), ]

df_top_train <- df_top_train[!(df_top_train$personid %in%
                                 c("_m", "darkSpade_m", "adventuro_m", "distinctS_m", "adorableA_m", "DxfTXM1lJ_m", "lightGoos_m", "clearSeaS_m", "baFReMEFR_m", "smilingDh_m", "XDMHNpCQ5_m", "y2t3HqjRw_m", "happyGarX_m", "jXBPZVAn5_m")), ]

df_train_int <- df_train_int[!(df_train_int$personid %in%
                                 c("_m", "darkSpade_m", "adventuro_m", "distinctS_m", "adorableA_m", "DxfTXM1lJ_m", "lightGoos_m", "clearSeaS_m", "baFReMEFR_m", "smilingDh_m", "XDMHNpCQ5_m", "y2t3HqjRw_m", "jXBPZVAn5_m")), ]

### Time3 ####

df3_bessi <- df3_bessi[!(df3_bessi$personid %in%
                           c("_m", "darkSpade_m", "adventuro_m", "distinctS_m", "adorableA_m", "DxfTXM1lJ_m", "lightGoos_m", "clearSeaS_m", "baFReMEFR_m", "smilingDh_m", "XDMHNpCQ5_m", "y2t3HqjRw_m", "jXBPZVAn5_m")), ]

df3_bfi <- df3_bfi[!(df3_bfi$personid %in%
                       c("_m", "darkSpade_m", "adventuro_m", "distinctS_m", "adorableA_m", "DxfTXM1lJ_m", "lightGoos_m", "clearSeaS_m", "baFReMEFR_m", "smilingDh_m", "XDMHNpCQ5_m", "y2t3HqjRw_m", "jXBPZVAn5_m")), ]

df3_narq <- df3_narq[!(df3_narq$personid %in%
                         c("_m", "darkSpade_m", "adventuro_m", "distinctS_m", "adorableA_m", "DxfTXM1lJ_m", "lightGoos_m", "clearSeaS_m", "baFReMEFR_m", "smilingDh_m", "XDMHNpCQ5_m", "y2t3HqjRw_m", "jXBPZVAn5_m")), ]

df3_swb <- df3_swb[!(df3_swb$personid %in%
                       c("_m", "darkSpade_m", "adventuro_m", "distinctS_m", "adorableA_m", "DxfTXM1lJ_m", "lightGoos_m", "clearSeaS_m", "baFReMEFR_m", "smilingDh_m", "XDMHNpCQ5_m", "y2t3HqjRw_m", "jXBPZVAn5_m")), ]


## 1B Rename variables ####
### BESSI####
#### BESSI Time 1 ####
df1_bessi <- df1_bessi %>% rename(
  SE_lead1_t1 = bessi_1,
  CO_empa1_t1 = bessi_2,
  SM_time1_t1 = bessi_3,
  IN_curi1_t1 = bessi_4,
  ER_stre1_t1 = bessi_5,
  SM_orga1_t1 = bessi_6,
  SM_ener1_t1 = bessi_7,
  CO_tru1_t1 = bessi_8,
  SM_cons1_t1 = bessi_9,
  refl1_t1 = bessi_10,
  ER_opti1_t1 =  bessi_11,
  SM_tafo1_t1 =  bessi_12,
  SE_pers1_t1 =  bessi_13,
  CO_soha1_t1 =  bessi_14,
  SM_deta1_t1 =  bessi_15,
  IN_crea1_t1 =  bessi_16,
  SE_expr1_t1 =  bessi_17,
  SM_rule1_t1 =  bessi_18,
  adap1_t1 =  bessi_19,
  ER_angm1_t1 =  bessi_20,
  SM_resp1_t1 =  bessi_21,
  IN_info1_t1 =  bessi_22,
  CO_team1_t1 =  bessi_23,
  SM_goal1_t1 =  bessi_24,
  SE_conv1_t1 =  bessi_25,
  ER_conf1_t1 =  bessi_26,
  SM_deci1_t1 =  bessi_27,
  IN_art1_t1 =  bessi_28,
  CO_inte1_t1 =  bessi_29,
  ER_impu1_t1 =  bessi_30,
  SM_inde1_t1 =  bessi_31,
  IN_cult1_t1 =  bessi_32,
  
  SE_lead2_t1 = bessi_33,
  CO_empa2_t1 = bessi_34,
  SM_time2_t1 = bessi_35,
  IN_curi2_t1 = bessi_36,
  ER_stre2_t1 = bessi_37,
  SM_orga2_t1 = bessi_38,
  SM_ener2_t1 = bessi_39,
  CO_tru2_t1 = bessi_40,
  SM_cons2_t1 = bessi_41,
  refl2_t1 = bessi_42,
  ER_opti2_t1 = bessi_43,
  SM_tafo2_t1 = bessi_44,
  SE_pers2_t1 = bessi_45,
  CO_soha2_t1 = bessi_46,
  SM_deta2_t1 = bessi_47,
  IN_crea2_t1 = bessi_48,
  SE_expr2_t1 = bessi_49,
  SM_rule2_t1 = bessi_50,
  adap2_t1 = bessi_51,
  ER_angm2_t1 = bessi_52,
  SM_resp2_t1 = bessi_53,
  IN_info2_t1 = bessi_54,
  CO_team2_t1 = bessi_55,
  SM_goal2_t1 = bessi_56,
  SE_conv2_t1 = bessi_57,
  ER_conf2_t1 = bessi_58,
  SM_deci2_t1 = bessi_59,
  IN_art2_t1 = bessi_60,
  CO_inte2_t1 = bessi_61,
  ER_impu2_t1 = bessi_62,
  SM_inde2_t1 = bessi_63,
  IN_cult2_t1 = bessi_64,
  
  SE_lead3_t1 = bessi_65,
  CO_empa3_t1= bessi_66,
  SM_time3_t1 = bessi_67,
  IN_curi3_t1 = bessi_68,
  ER_stre3_t1 = bessi_69,
  SM_orga3_t1 = bessi_70,
  SM_ener3_t1 = bessi_71,
  CO_tru3_t1 = bessi_72,
  SM_cons3_t1 = bessi_73,
  refl3_t1 = bessi_74,
  ER_opti3_t1 = bessi_75,
  SM_tafo3_t1 = bessi_76,
  SE_pers3_t1 = bessi_77,
  CO_soha3_t1 = bessi_78,
  SM_deta3_t1 = bessi_79,
  IN_crea3_t1 = bessi_80,
  SE_expr3_t1 = bessi_81,
  SM_rule3_t1 = bessi_82,
  adap3_t1 = bessi_83,
  ER_angm3_t1 = bessi_84,
  SM_resp3_t1 = bessi_85,
  IN_info3_t1 = bessi_86,
  CO_team3_t1 = bessi_87,
  SM_goal3_t1 = bessi_88,
  SE_conv3_t1 = bessi_89,
  ER_conf3_t1 = bessi_90,
  SM_deci3_t1 = bessi_91,
  IN_art3_t1 = bessi_92,
  CO_inte3_t1 = bessi_93,
  ER_impu3_t1 = bessi_94,
  SM_inde3_t1 = bessi_95,
  IN_cult3_t1 = bessi_96,
  
  SE_lead4_t1 = bessi_97,
  CO_empa4_t1  = bessi_98,
  SM_time4_t1  = bessi_99,
  IN_curi4_t1 = bessi_100,
  ER_stre4_t1 = bessi_101,
  SM_orga4_t1 = bessi_102,
  SM_ener4_t1 = bessi_103,
  CO_tru4_t1 = bessi_104,
  SM_cons4_t1 = bessi_105,
  refl4_t1 = bessi_106,
  ER_opti4_t1 = bessi_107,
  SM_tafo4_t1 = bessi_108,
  SE_pers4_t1 = bessi_109,
  CO_soha4_t1 = bessi_110,
  SM_deta4_t1 = bessi_111,
  IN_crea4_t1 = bessi_112,
  SE_expr4_t1 = bessi_113,
  SM_rule4_t1 = bessi_114,
  adap4_t1 = bessi_115,
  ER_angm4_t1 = bessi_116,
  SM_resp4_t1 = bessi_117,
  IN_info4_t1  = bessi_118,
  CO_team4_t1 = bessi_119,
  SM_goal4_t1 = bessi_120,
  SE_conv4_t1 = bessi_121,
  ER_conf4_t1 = bessi_122,
  SM_deci4_t1 = bessi_123,
  IN_art4_t1 = bessi_124,
  CO_inte4_t1 = bessi_125,
  ER_impu4_t1  = bessi_126,
  SM_inde4_t1 = bessi_127,
  IN_cult4_t1 = bessi_128,
  
  SE_lead5_t1 = bessi_129,
  CO_empa5_t1 = bessi_130,
  SM_time5_t1 = bessi_131,
  IN_curi5_t1 = bessi_132,
  ER_stre5_t1 = bessi_133,
  SM_orga5_t1 = bessi_134,
  SM_ener5_t1 = bessi_135,
  CO_tru5_t1 = bessi_136,
  SM_cons5_t1 = bessi_137,
  refl5_t1 = bessi_138,
  ER_opti5_t1 = bessi_139,
  SM_tafo5_t1 = bessi_140,
  SE_pers5_t1 = bessi_141,
  CO_soha5_t1 = bessi_142,
  SM_deta5_t1 = bessi_143,
  IN_crea5_t1 = bessi_144,
  SE_expr5_t1 = bessi_145,
  SM_rule5_t1 = bessi_146,
  adap5_t1 = bessi_147,
  ER_angm5_t1 = bessi_148,
  SM_resp5_t1 = bessi_149,
  IN_info5_t1 = bessi_150,
  CO_team5_t1 = bessi_151,
  SM_goal5_t1 = bessi_152,
  SE_conv5_t1 = bessi_153,
  ER_conf5_t1 = bessi_154,
  SM_deci5_t1 = bessi_155,
  IN_art5_t1 = bessi_156,
  CO_inte5_t1 = bessi_157,
  ER_impu5_t1 = bessi_158,
  SM_inde5_t1 = bessi_159,
  IN_cult5_t1 = bessi_160,
  
  SE_lead6_t1 = bessi_161 ,
  CO_empa6_t1 = bessi_162,
  SM_time6_t1 = bessi_163,
  IN_curi6_t1 = bessi_164,
  ER_stre6_t1 = bessi_165,
  SM_orga6_t1 = bessi_166,
  SM_ener6_t1 = bessi_167,
  CO_tru6_t1 = bessi_168,
  SM_cons6_t1 = bessi_169,
  refl6_t1 = bessi_170,
  ER_opti6_t1 = bessi_171,
  SM_tafo6_t1 = bessi_172,
  SE_pers6_t1 = bessi_173,
  CO_soha6_t1 = bessi_174,
  SM_deta6_t1 = bessi_175,
  IN_crea6_t1 = bessi_176,
  SE_expr6_t1 = bessi_177,
  SM_rule6_t1 = bessi_178,
  adap6_t1 = bessi_179,
  ER_angm6_t1 = bessi_180,
  SM_resp6_t1 = bessi_181,
  IN_info6_t1 = bessi_182,
  CO_team6_t1 = bessi_183,
  SM_goal6_t1 = bessi_184,
  SE_conv6_t1 = bessi_185,
  ER_conf6_t1 = bessi_186,
  SM_deci6_t1 = bessi_187,
  IN_art6_t1 = bessi_188,
  CO_inte6_t1 = bessi_189,
  ER_impu6_t1 = bessi_190,
  SM_inde6_t1 = bessi_191,
  IN_cult6_t1 = bessi_192
)


#### BESSI Time 2 ####
df2_bessi <- df2_bessi %>% rename(
  SE_lead1_t2 = bessi_1_t2,
  CO_empa1_t2 = bessi_2_t2,
  SM_time1_t2 = bessi_3_t2,
  IN_curi1_t2 = bessi_4_t2,
  ER_stre1_t2 = bessi_5_t2,
  SM_orga1_t2 = bessi_6_t2,
  SM_ener1_t2 = bessi_7_t2,
  CO_tru1_t2 = bessi_8_t2,
  SM_cons1_t2 = bessi_9_t2,
  refl1_t2 = bessi_10_t2,
  ER_opti1_t2 =  bessi_11_t2,
  SM_tafo1_t2 =  bessi_12_t2,
  SE_pers1_t2 =  bessi_13_t2,
  CO_soha1_t2 =  bessi_14_t2,
  SM_deta1_t2 =  bessi_15_t2,
  IN_crea1_t2 =  bessi_16_t2,
  SE_expr1_t2 =  bessi_17_t2,
  SM_rule1_t2 =  bessi_18_t2,
  adap1_t2 =  bessi_19_t2,
  ER_angm1_t2 =  bessi_20_t2,
  SM_resp1_t2 =  bessi_21_t2,
  IN_info1_t2 =  bessi_22_t2,
  CO_team1_t2 =  bessi_23_t2,
  SM_goal1_t2 =  bessi_24_t2,
  SE_conv1_t2 =  bessi_25_t2,
  ER_conf1_t2 =  bessi_26_t2,
  SM_deci1_t2 =  bessi_27_t2,
  IN_art1_t2 =  bessi_28_t2,
  CO_inte1_t2 =  bessi_29_t2,
  ER_impu1_t2 =  bessi_30_t2,
  SM_inde1_t2 =  bessi_31_t2,
  IN_cult1_t2 =  bessi_32_t2,
  
  SE_lead2_t2 = bessi_33_t2,
  CO_empa2_t2 = bessi_34_t2,
  SM_time2_t2 = bessi_35_t2,
  IN_curi2_t2 = bessi_36_t2,
  ER_stre2_t2 = bessi_37_t2,
  SM_orga2_t2 = bessi_38_t2,
  SM_ener2_t2 = bessi_39_t2,
  CO_tru2_t2 = bessi_40_t2,
  SM_cons2_t2 = bessi_41_t2,
  refl2_t2 = bessi_42_t2,
  ER_opti2_t2 = bessi_43_t2,
  SM_tafo2_t2 = bessi_44_t2,
  SE_pers2_t2 = bessi_45_t2,
  CO_soha2_t2 = bessi_46_t2,
  SM_deta2_t2 = bessi_47_t2,
  IN_crea2_t2 = bessi_48_t2,
  SE_expr2_t2 = bessi_49_t2,
  SM_rule2_t2 = bessi_50_t2,
  adap2_t2 = bessi_51_t2,
  ER_angm2_t2 = bessi_52_t2,
  SM_resp2_t2 = bessi_53_t2,
  IN_info2_t2 = bessi_54_t2,
  CO_team2_t2 = bessi_55_t2,
  SM_goal2_t2 = bessi_56_t2,
  SE_conv2_t2 = bessi_57_t2,
  ER_conf2_t2 = bessi_58_t2,
  SM_deci2_t2 = bessi_59_t2,
  IN_art2_t2 = bessi_60_t2,
  CO_inte2_t2 = bessi_61_t2,
  ER_impu2_t2 = bessi_62_t2,
  SM_inde2_t2 = bessi_63_t2,
  IN_cult2_t2 = bessi_64_t2,
  
  SE_lead3_t2 = bessi_65_t2,
  CO_empa3_t2= bessi_66_t2,
  SM_time3_t2 = bessi_67_t2,
  IN_curi3_t2 = bessi_68_t2,
  ER_stre3_t2 = bessi_69_t2,
  SM_orga3_t2 = bessi_70_t2,
  SM_ener3_t2 = bessi_71_t2,
  CO_tru3_t2 = bessi_72_t2,
  SM_cons3_t2 = bessi_73_t2,
  refl3_t2 = bessi_74_t2,
  ER_opti3_t2 = bessi_75_t2,
  SM_tafo3_t2 = bessi_76_t2,
  SE_pers3_t2 = bessi_77_t2,
  CO_soha3_t2 = bessi_78_t2,
  SM_deta3_t2 = bessi_79_t2,
  IN_crea3_t2 = bessi_80_t2,
  SE_expr3_t2 = bessi_81_t2,
  SM_rule3_t2 = bessi_82_t2,
  adap3_t2 = bessi_83_t2,
  ER_angm3_t2 = bessi_84_t2,
  SM_resp3_t2 = bessi_85_t2,
  IN_info3_t2 = bessi_86_t2,
  CO_team3_t2 = bessi_87_t2,
  SM_goal3_t2 = bessi_88_t2,
  SE_conv3_t2 = bessi_89_t2,
  ER_conf3_t2 = bessi_90_t2,
  SM_deci3_t2 = bessi_91_t2,
  IN_art3_t2 = bessi_92_t2,
  CO_inte3_t2 = bessi_93_t2,
  ER_impu3_t2 = bessi_94_t2,
  SM_inde3_t2 = bessi_95_t2,
  IN_cult3_t2 = bessi_96_t2,
  
  SE_lead4_t2 = bessi_97_t2,
  CO_empa4_t2  = bessi_98_t2,
  SM_time4_t2  = bessi_99_t2,
  IN_curi4_t2 = bessi_100_t2,
  ER_stre4_t2 = bessi_101_t2,
  SM_orga4_t2 = bessi_102_t2,
  SM_ener4_t2 = bessi_103_t2,
  CO_tru4_t2 = bessi_104_t2,
  SM_cons4_t2 = bessi_105_t2,
  refl4_t2 = bessi_106_t2,
  ER_opti4_t2 = bessi_107_t2,
  SM_tafo4_t2 = bessi_108_t2,
  SE_pers4_t2 = bessi_109_t2,
  CO_soha4_t2 = bessi_110_t2,
  SM_deta4_t2 = bessi_111_t2,
  IN_crea4_t2 = bessi_112_t2,
  SE_expr4_t2 = bessi_113_t2,
  SM_rule4_t2 = bessi_114_t2,
  adap4_t2 = bessi_115_t2,
  ER_angm4_t2 = bessi_116_t2,
  SM_resp4_t2 = bessi_117_t2,
  IN_info4_t2  = bessi_118_t2,
  CO_team4_t2 = bessi_119_t2,
  SM_goal4_t2 = bessi_120_t2,
  SE_conv4_t2 = bessi_121_t2,
  ER_conf4_t2 = bessi_122_t2,
  SM_deci4_t2 = bessi_123_t2,
  IN_art4_t2 = bessi_124_t2,
  CO_inte4_t2 = bessi_125_t2,
  ER_impu4_t2  = bessi_126_t2,
  SM_inde4_t2 = bessi_127_t2,
  IN_cult4_t2 = bessi_128_t2,
  
  SE_lead5_t2 = bessi_129_t2,
  CO_empa5_t2 = bessi_130_t2,
  SM_time5_t2 = bessi_131_t2,
  IN_curi5_t2 = bessi_132_t2,
  ER_stre5_t2 = bessi_133_t2,
  SM_orga5_t2 = bessi_134_t2,
  SM_ener5_t2 = bessi_135_t2,
  CO_tru5_t2 = bessi_136_t2,
  SM_cons5_t2 = bessi_137_t2,
  refl5_t2 = bessi_138_t2,
  ER_opti5_t2 = bessi_139_t2,
  SM_tafo5_t2 = bessi_140_t2,
  SE_pers5_t2 = bessi_141_t2,
  CO_soha5_t2 = bessi_142_t2,
  SM_deta5_t2 = bessi_143_t2,
  IN_crea5_t2 = bessi_144_t2,
  SE_expr5_t2 = bessi_145_t2,
  SM_rule5_t2 = bessi_146_t2,
  adap5_t2 = bessi_147_t2,
  ER_angm5_t2 = bessi_148_t2,
  SM_resp5_t2 = bessi_149_t2,
  IN_info5_t2 = bessi_150_t2,
  CO_team5_t2 = bessi_151_t2,
  SM_goal5_t2 = bessi_152_t2,
  SE_conv5_t2 = bessi_153_t2,
  ER_conf5_t2 = bessi_154_t2,
  SM_deci5_t2 = bessi_155_t2,
  IN_art5_t2 = bessi_156_t2,
  CO_inte5_t2 = bessi_157_t2,
  ER_impu5_t2 = bessi_158_t2,
  SM_inde5_t2 = bessi_159_t2,
  IN_cult5_t2 = bessi_160_t2,
  
  SE_lead6_t2 = bessi_161_t2,
  CO_empa6_t2 = bessi_162_t2,
  SM_time6_t2 = bessi_163_t2,
  IN_curi6_t2 = bessi_164_t2,
  ER_stre6_t2 = bessi_165_t2,
  SM_orga6_t2 = bessi_166_t2,
  SM_ener6_t2 = bessi_167_t2,
  CO_tru6_t2 = bessi_168_t2,
  SM_cons6_t2 = bessi_169_t2,
  refl6_t2 = bessi_170_t2,
  ER_opti6_t2 = bessi_171_t2,
  SM_tafo6_t2 = bessi_172_t2,
  SE_pers6_t2 = bessi_173_t2,
  CO_soha6_t2 = bessi_174_t2,
  SM_deta6_t2 = bessi_175_t2,
  IN_crea6_t2 = bessi_176_t2,
  SE_expr6_t2 = bessi_177_t2,
  SM_rule6_t2 = bessi_178_t2,
  adap6_t2 = bessi_179_t2,
  ER_angm6_t2 = bessi_180_t2,
  SM_resp6_t2 = bessi_181_t2,
  IN_info6_t2 = bessi_182_t2,
  CO_team6_t2 = bessi_183_t2,
  SM_goal6_t2 = bessi_184_t2,
  SE_conv6_t2 = bessi_185_t2,
  ER_conf6_t2 = bessi_186_t2,
  SM_deci6_t2 = bessi_187_t2,
  IN_art6_t2 = bessi_188_t2,
  CO_inte6_t2 = bessi_189_t2,
  ER_impu6_t2 = bessi_190_t2,
  SM_inde6_t2 = bessi_191_t2,
  IN_cult6_t2 = bessi_192_t2
)



#### BESSI Time 3 ####
df3_bessi <- df3_bessi %>% rename(
  SE_lead1_t3 = bessi_1_t3,
  CO_empa1_t3 = bessi_2_t3,
  SM_time1_t3 = bessi_3_t3,
  IN_curi1_t3 = bessi_4_t3,
  ER_stre1_t3 = bessi_5_t3,
  SM_orga1_t3 = bessi_6_t3,
  SM_ener1_t3 = bessi_7_t3,
  CO_tru1_t3 = bessi_8_t3,
  SM_cons1_t3 = bessi_9_t3,
  refl1_t3 = bessi_10_t3,
  ER_opti1_t3 =  bessi_11_t3,
  SM_tafo1_t3 =  bessi_12_t3,
  SE_pers1_t3 =  bessi_13_t3,
  CO_soha1_t3 =  bessi_14_t3,
  SM_deta1_t3 =  bessi_15_t3,
  IN_crea1_t3 =  bessi_16_t3,
  SE_expr1_t3 =  bessi_17_t3,
  SM_rule1_t3 =  bessi_18_t3,
  adap1_t3 =  bessi_19_t3,
  ER_angm1_t3 =  bessi_20_t3,
  SM_resp1_t3 =  bessi_21_t3,
  IN_info1_t3 =  bessi_22_t3,
  CO_team1_t3 =  bessi_23_t3,
  SM_goal1_t3 =  bessi_24_t3,
  SE_conv1_t3 =  bessi_25_t3,
  ER_conf1_t3 =  bessi_26_t3,
  SM_deci1_t3 =  bessi_27_t3,
  IN_art1_t3 =  bessi_28_t3,
  CO_inte1_t3 =  bessi_29_t3,
  ER_impu1_t3 =  bessi_30_t3,
  SM_inde1_t3 =  bessi_31_t3,
  IN_cult1_t3 =  bessi_32_t3,
  
  SE_lead2_t3 = bessi_33_t3,
  CO_empa2_t3 = bessi_34_t3,
  SM_time2_t3 = bessi_35_t3,
  IN_curi2_t3 = bessi_36_t3,
  ER_stre2_t3 = bessi_37_t3,
  SM_orga2_t3 = bessi_38_t3,
  SM_ener2_t3 = bessi_39_t3,
  CO_tru2_t3 = bessi_40_t3,
  SM_cons2_t3 = bessi_41_t3,
  refl2_t3 = bessi_42_t3,
  ER_opti2_t3 = bessi_43_t3,
  SM_tafo2_t3 = bessi_44_t3,
  SE_pers2_t3 = bessi_45_t3,
  CO_soha2_t3 = bessi_46_t3,
  SM_deta2_t3 = bessi_47_t3,
  IN_crea2_t3 = bessi_48_t3,
  SE_expr2_t3 = bessi_49_t3,
  SM_rule2_t3 = bessi_50_t3,
  adap2_t3 = bessi_51_t3,
  ER_angm2_t3 = bessi_52_t3,
  SM_resp2_t3 = bessi_53_t3,
  IN_info2_t3 = bessi_54_t3,
  CO_team2_t3 = bessi_55_t3,
  SM_goal2_t3 = bessi_56_t3,
  SE_conv2_t3 = bessi_57_t3,
  ER_conf2_t3 = bessi_58_t3,
  SM_deci2_t3 = bessi_59_t3,
  IN_art2_t3 = bessi_60_t3,
  CO_inte2_t3 = bessi_61_t3,
  ER_impu2_t3 = bessi_62_t3,
  SM_inde2_t3 = bessi_63_t3,
  IN_cult2_t3 = bessi_64_t3,
  
  SE_lead3_t3 = bessi_65_t3,
  CO_empa3_t3= bessi_66_t3,
  SM_time3_t3 = bessi_67_t3,
  IN_curi3_t3 = bessi_68_t3,
  ER_stre3_t3 = bessi_69_t3,
  SM_orga3_t3 = bessi_70_t3,
  SM_ener3_t3 = bessi_71_t3,
  CO_tru3_t3 = bessi_72_t3,
  SM_cons3_t3 = bessi_73_t3,
  refl3_t3 = bessi_74_t3,
  ER_opti3_t3 = bessi_75_t3,
  SM_tafo3_t3 = bessi_76_t3,
  SE_pers3_t3 = bessi_77_t3,
  CO_soha3_t3 = bessi_78_t3,
  SM_deta3_t3 = bessi_79_t3,
  IN_crea3_t3 = bessi_80_t3,
  SE_expr3_t3 = bessi_81_t3,
  SM_rule3_t3 = bessi_82_t3,
  adap3_t3 = bessi_83_t3,
  ER_angm3_t3 = bessi_84_t3,
  SM_resp3_t3 = bessi_85_t3,
  IN_info3_t3 = bessi_86_t3,
  CO_team3_t3 = bessi_87_t3,
  SM_goal3_t3 = bessi_88_t3,
  SE_conv3_t3 = bessi_89_t3,
  ER_conf3_t3 = bessi_90_t3,
  SM_deci3_t3 = bessi_91_t3,
  IN_art3_t3 = bessi_92_t3,
  CO_inte3_t3 = bessi_93_t3,
  ER_impu3_t3 = bessi_94_t3,
  SM_inde3_t3 = bessi_95_t3,
  IN_cult3_t3 = bessi_96_t3,
  
  SE_lead4_t3 = bessi_97_t3,
  CO_empa4_t3  = bessi_98_t3,
  SM_time4_t3  = bessi_99_t3,
  IN_curi4_t3 = bessi_100_t3,
  ER_stre4_t3 = bessi_101_t3,
  SM_orga4_t3 = bessi_102_t3,
  SM_ener4_t3 = bessi_103_t3,
  CO_tru4_t3 = bessi_104_t3,
  SM_cons4_t3 = bessi_105_t3,
  refl4_t3 = bessi_106_t3,
  ER_opti4_t3 = bessi_107_t3,
  SM_tafo4_t3 = bessi_108_t3,
  SE_pers4_t3 = bessi_109_t3,
  CO_soha4_t3 = bessi_110_t3,
  SM_deta4_t3 = bessi_111_t3,
  IN_crea4_t3 = bessi_112_t3,
  SE_expr4_t3 = bessi_113_t3,
  SM_rule4_t3 = bessi_114_t3,
  adap4_t3 = bessi_115_t3,
  ER_angm4_t3 = bessi_116_t3,
  SM_resp4_t3 = bessi_117_t3,
  IN_info4_t3  = bessi_118_t3,
  CO_team4_t3 = bessi_119_t3,
  SM_goal4_t3 = bessi_120_t3,
  SE_conv4_t3 = bessi_121_t3,
  ER_conf4_t3 = bessi_122_t3,
  SM_deci4_t3 = bessi_123_t3,
  IN_art4_t3 = bessi_124_t3,
  CO_inte4_t3 = bessi_125_t3,
  ER_impu4_t3  = bessi_126_t3,
  SM_inde4_t3 = bessi_127_t3,
  IN_cult4_t3 = bessi_128_t3,
  
  SE_lead5_t3 = bessi_129_t3,
  CO_empa5_t3 = bessi_130_t3,
  SM_time5_t3 = bessi_131_t3,
  IN_curi5_t3 = bessi_132_t3,
  ER_stre5_t3 = bessi_133_t3,
  SM_orga5_t3 = bessi_134_t3,
  SM_ener5_t3 = bessi_135_t3,
  CO_tru5_t3 = bessi_136_t3,
  SM_cons5_t3 = bessi_137_t3,
  refl5_t3 = bessi_138_t3,
  ER_opti5_t3 = bessi_139_t3,
  SM_tafo5_t3 = bessi_140_t3,
  SE_pers5_t3 = bessi_141_t3,
  CO_soha5_t3 = bessi_142_t3,
  SM_deta5_t3 = bessi_143_t3,
  IN_crea5_t3 = bessi_144_t3,
  SE_expr5_t3 = bessi_145_t3,
  SM_rule5_t3 = bessi_146_t3,
  adap5_t3 = bessi_147_t3,
  ER_angm5_t3 = bessi_148_t3,
  SM_resp5_t3 = bessi_149_t3,
  IN_info5_t3 = bessi_150_t3,
  CO_team5_t3 = bessi_151_t3,
  SM_goal5_t3 = bessi_152_t3,
  SE_conv5_t3 = bessi_153_t3,
  ER_conf5_t3 = bessi_154_t3,
  SM_deci5_t3 = bessi_155_t3,
  IN_art5_t3 = bessi_156_t3,
  CO_inte5_t3 = bessi_157_t3,
  ER_impu5_t3 = bessi_158_t3,
  SM_inde5_t3 = bessi_159_t3,
  IN_cult5_t3 = bessi_160_t3,
  
  SE_lead6_t3 = bessi_161_t3,
  CO_empa6_t3 = bessi_162_t3,
  SM_time6_t3 = bessi_163_t3,
  IN_curi6_t3 = bessi_164_t3,
  ER_stre6_t3 = bessi_165_t3,
  SM_orga6_t3 = bessi_166_t3,
  SM_ener6_t3 = bessi_167_t3,
  CO_tru6_t3 = bessi_168_t3,
  SM_cons6_t3 = bessi_169_t3,
  refl6_t3 = bessi_170_t3,
  ER_opti6_t3 = bessi_171_t3,
  SM_tafo6_t3 = bessi_172_t3,
  SE_pers6_t3 = bessi_173_t3,
  CO_soha6_t3 = bessi_174_t3,
  SM_deta6_t3 = bessi_175_t3,
  IN_crea6_t3 = bessi_176_t3,
  SE_expr6_t3 = bessi_177_t3,
  SM_rule6_t3 = bessi_178_t3,
  adap6_t3 = bessi_179_t3,
  ER_angm6_t3 = bessi_180_t3,
  SM_resp6_t3 = bessi_181_t3,
  IN_info6_t3 = bessi_182_t3,
  CO_team6_t3 = bessi_183_t3,
  SM_goal6_t3 = bessi_184_t3,
  SE_conv6_t3 = bessi_185_t3,
  ER_conf6_t3 = bessi_186_t3,
  SM_deci6_t3 = bessi_187_t3,
  IN_art6_t3 = bessi_188_t3,
  CO_inte6_t3 = bessi_189_t3,
  ER_impu6_t3 = bessi_190_t3,
  SM_inde6_t3 = bessi_191_t3,
  IN_cult6_t3 = bessi_192_t3
)


### BFI-2 and self-esteem ####
#### BFI-2 Time 1 ####
df1_bfi <- df1_bfi %>% rename(
  EX_so1_t1 = BFI_1,
  AG_comp1_t1 = BFI_2,
  CSN_org1_t1_R = BFI_3_R, #
  NE_anx1_t1_R = BFI_4_R, #
  OPN_aest1_t1_R = BFI_5_R, #
  EX_ass1_t1 = BFI_6,
  AG_resp1_t1 = BFI_7,
  CSN_prod1_t1_R = BFI_8_R, #
  NE_depr1_t1_R = BFI_9_R, #
  OPN_curi1_t1 = BFI_10,
  EX_ener1_t1_R = BFI_11_R, #
  AG_tru1_t1_R = BFI_12_R, #
  CSN_resp1_t1 = BFI_13,
  NE_emo1_t1 = BFI_14,
  OPN_creat1_t1 = BFI_15,
  
  EX_so2_t1_R = BFI_16_R, #
  AG_comp2_t1_R = BFI_17_R, #
  CSN_org2_t1 = BFI_18,
  NE_anx2_t1 = BFI_19,
  OPN_aest2_t1 = BFI_20,
  EX_ass2_t1 = BFI_21,
  AG_resp2_t1_R = BFI_22_R, #
  CSN_prod2_t1_R = BFI_23_R, #
  NE_depr2_t1_R = BFI_24_R, #
  OPN_curi2_t1_R = BFI_25_R, #
  EX_ener2_t1_R = BFI_26_R, #
  AG_tru2_t1 = BFI_27,
  CSN_resp2_t1_R = BFI_28_R, #
  NE_emo2_t1_R = BFI_29_R, #
  OPN_creat2_t1_R = BFI_30_R, #
  
  EX_so3_t1_R = BFI_31_R, #
  AG_comp3_t1 = BFI_32 ,
  CSN_org3_t1 = BFI_33,
  NE_anx3_t1 = BFI_34,
  OPN_aest3_t1 = BFI_35,
  EX_ass3_t1_R = BFI_36_R, #
  AG_resp3_t1_R = BFI_37_R, #
  CSN_prod3_t1 = BFI_38,
  NE_depr3_t1 = BFI_39,
  OPN_curi3_t1 = BFI_40,
  EX_ener3_t1 = BFI_41,
  AG_tru3_t1_R = BFI_42_R, #
  CSN_resp3_t1 = BFI_43,
  NE_emo3_t1_R = BFI_44_R, #
  OPN_creat3_t1_R = BFI_45_R, #
  
  EX_so4_t1 = BFI_46,
  AG_comp4_t1_R = BFI_47_R, #
  CSN_org4_t1_R = BFI_48_R, #
  NE_anx4_t1_R = BFI_49_R, #
  OPN_aest4_t1_R = BFI_50_R, #
  EX_ass4_t1_R = BFI_51_R, #
  AG_resp4_t1 = BFI_52,
  CSN_prod4_t1 = BFI_53,
  NE_depr4_t1 = BFI_54,
  OPN_curi4_t1_R = BFI_55_R, #
  EX_ener4_t1 = BFI_56,
  AG_tru4_t1 = BFI_57,
  CSN_resp4_t1_R = BFI_58_R, #
  NE_emo4_t1 = BFI_59,
  OPN_creat4_t1 = BFI_60,
  
  SE1_t1_R = SE1_R, #
  SE2_t1 = SE2,
  SE3_t1 = SE3
)

#### BFI-2 Time 2 ####

df2_bfi <- df2_bfi %>% rename(
  EX_so1_t2 = BFI_1_t2,
  AG_comp1_t2 = BFI_2_t2,
  CSN_org1_t2_R = BFI_3_R_t2, #
  NE_anx1_t2_R = BFI_4_R_t2, #
  OPN_aest1_t2_R = BFI_5_R_t2, #
  EX_ass1_t2 = BFI_6_t2,
  AG_resp1_t2 = BFI_7_t2,
  CSN_prod1_t2_R = BFI_8_R_t2, #
  NE_depr1_t2_R = BFI_9_R_t2, #
  OPN_curi1_t2 = BFI_10_t2,
  EX_ener1_t2_R = BFI_11_R_t2, #
  AG_tru1_t2_R = BFI_12_R_t2, #
  CSN_resp1_t2 = BFI_13_t2,
  NE_emo1_t2 = BFI_14_t2,
  OPN_creat1_t2 = BFI_15_t2,
  
  EX_so2_t2_R = BFI_16_R_t2, #
  AG_comp2_t2_R = BFI_17_R_t2, #
  CSN_org2_t2 = BFI_18_t2,
  NE_anx2_t2 = BFI_19_t2,
  OPN_aest2_t2 = BFI_20_t2,
  EX_ass2_t2 = BFI_21_t2,
  AG_resp2_t2_R = BFI_22_R_t2, #
  CSN_prod2_t2_R = BFI_23_R_t2, #
  NE_depr2_t2_R = BFI_24_R_t2, #
  OPN_curi2_t2_R = BFI_25_R_t2, #
  EX_ener2_t2_R = BFI_26_R_t2, #
  AG_tru2_t2 = BFI_27_t2,
  CSN_resp2_t2_R = BFI_28_R_t2, #
  NE_emo2_t2_R = BFI_29_R_t2, #
  OPN_creat2_t2_R = BFI_30_R_t2, #
  
  EX_so3_t2_R = BFI_31_R_t2, #
  AG_comp3_t2 = BFI_32_t2,
  CSN_org3_t2 = BFI_33_t2,
  NE_anx3_t2 = BFI_34_t2,
  OPN_aest3_t2 = BFI_35_t2,
  EX_ass3_t2_R = BFI_36_R_t2, #
  AG_resp3_t2_R = BFI_37_R_t2, #
  CSN_prod3_t2 = BFI_38_t2,
  NE_depr3_t2 = BFI_39_t2,
  OPN_curi3_t2 = BFI_40_t2,
  EX_ener3_t2 = BFI_41_t2,
  AG_tru3_t2_R = BFI_42_R_t2, #
  CSN_resp3_t2 = BFI_43_t2,
  NE_emo3_t2_R = BFI_44_R_t2, #
  OPN_creat3_t2_R = BFI_45_R_t2, #
  
  EX_so4_t2 = BFI_46_t2,
  AG_comp4_t2_R = BFI_47_R_t2, #
  CSN_org4_t2_R = BFI_48_R_t2, #
  NE_anx4_t2_R = BFI_49_R_t2, #
  OPN_aest4_t2_R = BFI_50_R_t2, #
  EX_ass4_t2_R = BFI_51_R_t2, #
  AG_resp4_t2 = BFI_52_t2,
  CSN_prod4_t2 = BFI_53_t2,
  NE_depr4_t2 = BFI_54_t2,
  OPN_curi4_t2_R = BFI_55_R_t2, #
  EX_ener4_t2 = BFI_56_t2,
  AG_tru4_t2 = BFI_57_t2,
  CSN_resp4_t2_R = BFI_58_R_t2, #
  NE_emo4_t2 = BFI_59_t2,
  OPN_creat4_t2 = BFI_60_t2,
  
  SE1_t2_R = SE1_R_t2, #
  SE2_t2 = SE2_t2,
  SE3_t2 = SE3_t2
)


#### BFI-2 Time 3 ####
df3_bfi <- df3_bfi %>% rename(
  EX_so1_t3 = BFI_1_t3,
  AG_comp1_t3 = BFI_2_t3,
  CSN_org1_t3_R = BFI_3_R_t3, #
  NE_anx1_t3_R = BFI_4_R_t3, #
  OPN_aest1_t3_R = BFI_5_R_t3, #
  EX_ass1_t3 = BFI_6_t3,
  AG_resp1_t3 = BFI_7_t3,
  CSN_prod1_t3_R = BFI_8_R_t3, #
  NE_depr1_t3_R = BFI_9_R_t3, #
  OPN_curi1_t3 = BFI_10_t3,
  EX_ener1_t3_R = BFI_11_R_t3, #
  AG_tru1_t3_R = BFI_12_R_t3, #
  CSN_resp1_t3 = BFI_13_t3,
  NE_emo1_t3 = BFI_14_t3,
  OPN_creat1_t3 = BFI_15_t3,
  
  EX_so2_t3_R = BFI_16_R_t3, #
  AG_comp2_t3_R = BFI_17_R_t3, #
  CSN_org2_t3 = BFI_18_t3,
  NE_anx2_t3 = BFI_19_t3,
  OPN_aest2_t3 = BFI_20_t3,
  EX_ass2_t3 = BFI_21_t3,
  AG_resp2_t3_R = BFI_22_R_t3, #
  CSN_prod2_t3_R = BFI_23_R_t3, #
  NE_depr2_t3_R = BFI_24_R_t3, #
  OPN_curi2_t3_R = BFI_25_R_t3, #
  EX_ener2_t3_R = BFI_26_R_t3, #
  AG_tru2_t3 = BFI_27_t3,
  CSN_resp2_t3_R = BFI_28_R_t3, #
  NE_emo2_t3_R = BFI_29_R_t3, #
  OPN_creat2_t3_R = BFI_30_R_t3, #
  
  EX_so3_t3_R = BFI_31_R_t3, #
  AG_comp3_t3 = BFI_32_t3,
  CSN_org3_t3 = BFI_33_t3,
  NE_anx3_t3 = BFI_34_t3,
  OPN_aest3_t3 = BFI_35_t3,
  EX_ass3_t3_R = BFI_36_R_t3, #
  AG_resp3_t3_R = BFI_37_R_t3, #
  CSN_prod3_t3 = BFI_38_t3,
  NE_depr3_t3 = BFI_39_t3,
  OPN_curi3_t3 = BFI_40_t3,
  EX_ener3_t3 = BFI_41_t3,
  AG_tru3_t3_R = BFI_42_R_t3, #
  CSN_resp3_t3 = BFI_43_t3,
  NE_emo3_t3_R = BFI_44_R_t3, #
  OPN_creat3_t3_R = BFI_45_R_t3, #
  
  EX_so4_t3 = BFI_46_t3,
  AG_comp4_t3_R = BFI_47_R_t3, #
  CSN_org4_t3_R = BFI_48_R_t3, #
  NE_anx4_t3_R = BFI_49_R_t3, #
  OPN_aest4_t3_R = BFI_50_R_t3, #
  EX_ass4_t3_R = BFI_51_R_t3, #
  AG_resp4_t3 = BFI_52_t3,
  CSN_prod4_t3 = BFI_53_t3,
  NE_depr4_t3 = BFI_54_t3,
  OPN_curi4_t3_R = BFI_55_R_t3, #
  EX_ener4_t3 = BFI_56_t3,
  AG_tru4_t3 = BFI_57_t3,
  CSN_resp4_t3_R = BFI_58_R_t3, #
  NE_emo4_t3 = BFI_59_t3,
  OPN_creat4_t3 = BFI_60_t3,
  
  SE1_t3_R = SE1_R_t3, #
  SE2_t3 = SE2_t3,
  SE3_t3 = SE3_t3
)



### Perfectionism ####

df1_perf <- df1_perf %>% rename(P1_t1 = P1, P2_t1_R = P2_R, P3_t1_R = P3_R, P4_t1 = P4, P5_t1 = P5, P6_t1 = P6, P7_t1 = P7, P8_t1 = P8)

### UMS6 ####

df1_ums_narq <- df1_ums_narq %>% 
                rename(M_PW1_t1 = M_PW1, M_PW2_t1 = M_PW2, M_PW3_t1 = M_PW3, M_PW4_t1 = M_PW4, M_PW5_t1 = M_PW5, M_PW6_t1_r = M_PW6_r, 
                       M_AFF1_t1 = M_AFF1, M_AFF2_t1 = M_AFF2,  M_AFF3_t1 = M_AFF3, M_AFF4_t1 = M_AFF4, M_AFF5_t1_r = M_AFF5_r, M_AFF6_t1 = M_AFF6,
                       M_FEAR1_t1 = M_FEAR1, M_FEAR2_t1 = M_FEAR2, M_FEAR3_t1 = M_FEAR3, M_FEAR4_t1 = M_FEAR4,M_FEAR5_t1 = M_FEAR5, M_FEAR6_t1 = M_FEAR6,
                       M_INT1_t1 = M_INT1, M_INT2_t1 = M_INT2, M_INT3_t1 = M_INT3, M_INT4_t1 = M_INT4, M_INT5_t1 = M_INT5, M_INT6_t1 = M_INT6,
                       M_ACH1_t1 = M_ACH1, M_ACH2_t1 = M_ACH2, M_ACH3_t1 = M_ACH3, M_ACH4_t1 = M_ACH4, M_ACH5_t1 = M_ACH5, M_ACH6_t1 = M_ACH6)

# M_PW1: Über eine Gruppe oder Organisation Kontrolle ausüben können.
# M_PW2: Einfluss ausüben können.
# M_PW3: Ich habe gern das sagen.
# M_PW4: Ich strebe nach Positonen, in denen ich Autorität habe.
# M_PW5: In einer Führungsposition sein, wo andere für mich arbeiten und von mir Anweisungen erhalten.
# M_PW6_r: Ich habe nur wenig Interesse daran, andere zu führen

# M_AFF1: Ich versuche so oft wie möglich in der Gesellschaft von Freunden zu sein.
# M_AFF2: Viel mit anderen Menschen zusammen unternehmen.
# M_AFF3: Ich verbringe viel Zeit damit, Freunde zu besuchen.
# M_AFF4: Zusammentreffen mit anderen Menschen machen mich glücklich,
# M_AFF5_r: Oft wäre ich lieber alleine als mit einer Gruppe von Freunden zusammen.
# M_AFF6: Ich bemühe mich, andere Leute kennenzulernen.

# M_FEAR1: In etwas schwierigen Situationen, in denen viel von mir selbst abhängt, habe ich Angst zu versagen.
# M_FEAR2: Es beunruhigt mich, etwas zu tun, wenn ich nicht scher bin, dass ich es kann.
# M_FEAR3: Wenn ich jemanden neu kennenlerne, habe ich oft Angst, abgelehnt zu werden.
# M_FEAR4: Ich bekomme Angst, wenn sich Dinge meiner Kontrolle entziehen.
# M_FEAR5: Wenn ich Kontakt zu Fremden aufnehme und die zeigen mir die kalte Schulter, dann fühle ich mich unsicher.
# M_FEAR6: Wenn ich ein Problem nicht sofort verstehe, werde ich ängstlich.

# M_INT1: Eine tiefgehende Beziehung haben.
# M_INT2: Zuneigung und Liebe geben.
# M_INT3: In einer Partnerschaft wünsche ich mir vollständig im anderen aufzugehen.
# M_INT4: Sich nahezukommen ist das Einzige, was zählt im Leben.
# M_INT5: Nicht von anderen Menschen getrennt zu sein, die mir wirklich wichtig sind.
# M_INT6: In einer Partnerschaft wünsche ich mir, alle positiven und negativen Gefühle teilen zu können.

# M_ACH1: Meine Leistung stets auf hohem Niveau halten.
# M_ACH2: Arbeit von hoher Qualität leisten.
# M_ACH3: Projekte, die mich bis an die Grenze meiner Leistungsfähigkeit bringen.
# M_ACH4: Mich ständig verbessern.
# M_ACH5: Ständig neue, interessante und herausfordernde Ziele und Projekte.
# M_ACH6: Verantwortung für schwierigkeie und herausfordernde Aufgaben und Ziele übernehmen.

### NARQ ####
#### Time1 ####

df1_ums_narq <- df1_ums_narq %>% 
                rename(NC_ADM1_t1 = NC_ADM1, NC_ADM2_t1 = NC_ADM2, NC_ADM3_t1 = NC_ADM3,
                       NC_RIV1_t1 = NC_RIV1, NC_RIV2_t1 = NC_RIV2, NC_RIV3_t1 = NC_RIV3)

#### Time2 ####
df2_narq <- df2_narq %>% 
                rename(NC_ADM1_t2 = NC_ADM1, NC_ADM2_t2 = NC_ADM2, NC_ADM3_t2 = NC_ADM3,
                       NC_RIV1_t2 = NC_RIV1, NC_RIV2_t2 = NC_RIV2, NC_RIV3_t2 = NC_RIV3)

#### Time3 ####
#### the NARQ items at T3 have already appropriate names

### Current and optimal skill levels ####
df_group <- df_group %>%
  rename(
    ER_level_t1 = ER_level,
    ER_ideal_t1 = ER_opti_level,
    ER_motivation_t1 = ER_motivation,
    SE_level_t1 = SE_level,
    SE_ideal_t1 = SE_opti_level,
    SE_motivation_t1 = SE_motivation,
    CO_level_t1 = CO_level,
    CO_ideal_t1 = CO_opti_level,
    CO_motivation_t1 = CO_motivation,
    SM_level_t1 = SM_level,
    SM_ideal_t1 = SM_opti_level,
    SM_motivation_t1 = SM_motivation,
    IN_level_t1 = IN_level,
    IN_ideal_t1 = IN_opti_level,
    IN_motivation_t1 = IN_motivation
    )


### safe raw data ####
df_list_raw <- list(df1_demogr, df1_bessi, df1_ums_narq, df1_bfi, df1_perf, df1_swb,
                    df_prior, df_pers_edu, df_skills_edu, df_quiz, df_group,
                    cg1, cg2, cg3, cg4, cg5, cg6, cg7,
                    er1, er2, er3, er4, er5, er6, er7,
                    se1, se2, se3, se4, se5, se6, se7,
                    df2_bessi, df2_bfi, df2_narq, df2_swb, df_top_train, df_train_int,
                    df3_bessi, df3_bfi, df3_narq, df3_swb)

## 1C Remove some variables and add suffix ####
### Time1 ####

df1_demogr <- df1_demogr[, -c(1:3,5,7)]
colnames(df1_demogr)[c(1:2)] <- paste(colnames(df1_demogr)[c(1:2)], "demogr_t1", sep = "_")
df1_demogr <- subset(df1_demogr, subset = !is.na(ended_demogr_t1))

df1_bessi <- df1_bessi[, -c(1:3,5,7)]
colnames(df1_bessi)[c(1:2)] <- paste(colnames(df1_bessi)[c(1:2)], "bessi_t1", sep = "_")
df1_bessi <- subset(df1_bessi, subset = !is.na(SE_lead1_t1))

df1_ums_narq <- df1_ums_narq[, -c(1:3,5,7)]
colnames(df1_ums_narq)[c(1:2)] <- paste(colnames(df1_ums_narq)[c(1:2)], "ums_t1", sep = "_")
df1_ums_narq <- subset(df1_ums_narq, subset = !is.na(M_PW3_t1))

df1_bfi <- df1_bfi[, -c(1:3,5,7)]
colnames(df1_bfi)[c(1:2)] <- paste(colnames(df1_bfi)[c(1:2)], "bfi_t1", sep = "_")
df1_bfi <- subset(df1_bfi, subset = !is.na(EX_so1_t1))

df1_perf <- df1_perf[, -c(1:3,5,7)]
colnames(df1_perf)[c(1:2)] <- paste(colnames(df1_perf)[c(1:2)], "perf_t1", sep = "_")
df1_perf <- subset(df1_perf, subset = !is.na(P1_t1))

df1_swb <- df1_swb[, -c(1:3,5,7)]
colnames(df1_swb)[c(1:2)] <- paste(colnames(df1_swb)[c(1:2)], "swb_t1", sep = "_")
df1_swb <- subset(df1_swb, subset = !is.na(PA1_t1))


### Before six weeks ####
df_prior <- df_prior[, -c(1:3,5,7,12)]
colnames(df_prior)[c(1:2)] <- paste(colnames(df_prior)[c(1:2)], "prior", sep = "_")
df_prior <- subset(df_prior, subset = !is.na(quest_identical))

df_pers_edu <- df_pers_edu[, -c(1:3,5,7)]
colnames(df_pers_edu)[c(1:2)] <- paste(colnames(df_pers_edu)[c(1:2)], "pers_edu", sep = "_")
df_pers_edu <- subset(df_pers_edu, subset = !is.na(feed_personality))

df_skills_edu <- df_skills_edu[, -c(1:3,5,7)]
colnames(df_skills_edu)[c(1:2)] <- paste(colnames(df_skills_edu)[c(1:2)], "skills_edu", sep = "_")
df_skills_edu <- subset(df_skills_edu, subset = !is.na(feed_skills))

df_quiz <- df_quiz[, -c(1:3,5,7)]
colnames(df_quiz)[c(1:2)] <- paste(colnames(df_quiz)[c(1:2)], "quiz", sep = "_")
df_quiz <- subset(df_quiz, subset = !is.na(sum))

df_group <- df_group[, -c(1:3,5,7)]
colnames(df_group)[c(1:2)] <- paste(colnames(df_group)[c(1:2)], "group", sep = "_")
df_group <- subset(df_group, subset = !is.na(group_selection))

# combine psychoeducation
df_test <- full_join(df_prior, df_pers_edu, by = "personid")
sum(duplicated(df_test$personid))
df_test <- full_join(df_test, df_skills_edu, by = "personid")
sum(duplicated(df_test$personid))
df_test <- full_join(df_test, df_quiz, by = "personid")
sum(duplicated(df_test$personid))
df_test <- df_test[, !grepl("^(r5_|r6_)", names(df_test))]
df_test <- full_join(df_test, df_group, by = "personid")
sum(duplicated(df_test$personid))


df_list <- list(df_prior, df_pers_edu, df_skills_edu, df_quiz, df_group)
df <- reduce(df_list, full_join, by = "personid")
df <- df[, !grepl("^(r5_|r6_)", names(df))]
all.equal(df_test, df)
identical(df_test, df)

rm(df_prior, df_pers_edu, df_skills_edu, df_quiz, df_group, df_test)


#### Six weeks ####
##### CG preparation and combination ####

cg1 <- cg1[, -c(1:3,5,7)]
colnames(cg1)[c(1:2)] <- paste(colnames(cg1)[c(1:2)], "w1", sep = "_")
colnames(cg1)[c(4:5)] <- paste(colnames(cg1)[c(4:5)], "cg1", sep = "_")
colnames(cg1) <- gsub("week[0-9]+", "week", colnames(cg1))
cg1 <- subset(cg1, subset = !is.na(ended_w1))
cg1 <- subset(cg1, subset = !is.na(activities_cg1))

cg2 <- cg2[, -c(1:3,5,7)]
colnames(cg2)[c(1:2)] <- paste(colnames(cg2)[c(1:2)], "w2", sep = "_")
colnames(cg2)[c(4:5)] <- paste(colnames(cg2)[c(4:5)], "cg2", sep = "_")
colnames(cg2) <- gsub("week[0-9]+", "week", colnames(cg2))
names(cg2)[names(cg2) =="last_week_cg2"] <- "last_week2"

cg3 <- cg3[, -c(1:3,5,7)]
colnames(cg3)[c(1:2)] <- paste(colnames(cg3)[c(1:2)], "w3", sep = "_")
colnames(cg3)[c(4:5)] <- paste(colnames(cg3)[c(4:5)], "cg3", sep = "_")
colnames(cg3) <- gsub("week[0-9]+", "week", colnames(cg3))
names(cg3)[names(cg3) =="last_week_cg3"] <- "last_week3"

cg4 <- cg4[, -c(1:3,5,7)]
colnames(cg4)[c(1:2)] <- paste(colnames(cg4)[c(1:2)], "w4", sep = "_")
colnames(cg4)[c(4:5)] <- paste(colnames(cg4)[c(4:5)], "cg4", sep = "_")
colnames(cg4) <- gsub("week[0-9]+", "week", colnames(cg4))
names(cg4)[names(cg4) =="last_week_cg4"] <- "last_week4"

cg5 <- cg5[, -c(1:3,5,7)]
colnames(cg5)[c(1:2)] <- paste(colnames(cg5)[c(1:2)], "w5", sep = "_")
colnames(cg5)[c(4:5)] <- paste(colnames(cg5)[c(4:5)], "cg5", sep = "_")
colnames(cg5) <- gsub("week[0-9]+", "week", colnames(cg5))
names(cg5)[names(cg5) =="last_week_cg5"] <- "last_week5"

cg6 <- cg6[, -c(1:3,5,7)]
colnames(cg6)[c(1:2)] <- paste(colnames(cg6)[c(1:2)], "w6", sep = "_")
colnames(cg6)[c(4:5)] <- paste(colnames(cg6)[c(4:5)], "cg6", sep = "_")
colnames(cg6) <- gsub("week[0-9]+", "week", colnames(cg6))
names(cg6)[names(cg6) =="last_week_cg6"] <- "last_week6"

cg7 <- cg7[, -c(1:3,5,7)]
colnames(cg7)[c(1:2)] <- paste(colnames(cg7)[c(1:2)], "w7", sep = "_")
colnames(cg7)[c(4:6)] <- paste(colnames(cg7)[c(4:6)], "cg7", sep = "_")
colnames(cg7)[c(4:5)] <- gsub("week[0-9]+", "week", colnames(cg7)[c(4:5)])
names(cg7)[6] <- "review_cg"
names(cg7)[names(cg7) =="last_week_cg7"] <- "last_week7"

# participants with personid == "m3ahwxxH-_m" seems to be participant of the SE group
se7_part <- subset(cg7, subset = (personid == "m3ahwxxH-_m"))
cg7 <- subset(cg7, subset = !(personid == "m3ahwxxH-_m"))


df_cg_test <- full_join(cg1, cg2, by = "personid")
sum(duplicated(df_cg_test$personid))
df_cg_test <- full_join(df_cg_test, cg3, by = "personid")
sum(duplicated(df_cg_test$personid))
df_cg_test <- full_join(df_cg_test, cg4, by = "personid")
sum(duplicated(df_cg_test$personid))
df_cg_test <- full_join(df_cg_test, cg5, by = "personid")
sum(duplicated(df_cg_test$personid))
df_cg_test <- full_join(df_cg_test, cg6, by = "personid")
sum(duplicated(df_cg_test$personid))
df_cg_test <- full_join(df_cg_test, cg7, by = "personid")
sum(duplicated(df_cg_test$personid))


df_list_cg <- list(cg1, cg2, cg3, cg4, cg5, cg6, cg7)
df_cg <- reduce(df_list_cg, full_join, by = "personid")

all.equal(df_cg_test, df_cg)
identical(df_cg_test, df_cg)

rm(cg1, cg2, cg3, cg4, cg5, cg6, cg7, df_cg_test)

## Making some variables
###### W1 ####
table(!is.na(df_cg$activities_cg1)) # leisure activities
table(!is.na(df_cg$activities_week_cg1)) # attendance

###### W2 ####
table(!is.na(df_cg$last_week2))
table(!is.na(df_cg$activities_week_cg2)) # adherence

df_cg$quantity_2 <- ifelse(!is.na(df_cg$activities_week_cg2), 0, NA)
df_cg$intensity_2 <- ifelse(!is.na(df_cg$activities_week_cg2), 0, NA)

###### W3 ####
table(!is.na(df_cg$last_week3))
table(!is.na(df_cg$activities_week_cg3))

df_cg$quantity_3 <- ifelse(!is.na(df_cg$activities_week_cg3), 0, NA)
df_cg$intensity_3 <- ifelse(!is.na(df_cg$activities_week_cg3), 0, NA)

###### W4 ####
table(!is.na(df_cg$last_week4))
table(!is.na(df_cg$activities_week_cg4))

df_cg$quantity_4 <- ifelse(!is.na(df_cg$activities_week_cg4), 0, NA)
df_cg$intensity_4 <- ifelse(!is.na(df_cg$activities_week_cg4), 0, NA)

###### W5 ####
table(!is.na(df_cg$last_week5))
table(!is.na(df_cg$activities_week_cg5))

df_cg$quantity_5 <- ifelse(!is.na(df_cg$activities_week_cg5), 0, NA)
df_cg$intensity_5 <- ifelse(!is.na(df_cg$activities_week_cg5), 0, NA)

###### W6 ####
table(!is.na(df_cg$last_week6))
table(!is.na(df_cg$activities_week_cg6))

df_cg$quantity_6 <- ifelse(!is.na(df_cg$activities_week_cg6), 0, NA)
df_cg$intensity_6 <- ifelse(!is.na(df_cg$activities_week_cg6), 0, NA)

###### W7 ####
table(!is.na(df_cg$last_week7))
table(!is.na(df_cg$activities_week_cg7))

df_cg$quantity_7 <- ifelse(!is.na(df_cg$activities_week_cg7), 0, NA)
df_cg$intensity_7 <- ifelse(!is.na(df_cg$activities_week_cg7), 0, NA)

####df_cg$sum_challenges <- ifelse(!is.na(df_cg$activities_week_cg7), 0, NA)

## Adherence
df_cg$adherence <- rowSums(
  !is.na(subset(df_cg,
                select = c(activities_week_cg1, activities_week_cg2,
                           activities_week_cg3, activities_week_cg4,
                           activities_week_cg5, activities_week_cg6))),
  na.rm = T)


## Quantity of exercises
df_cg$quantity_exc <- rowMeans(
  subset(df_cg,
         select = c(quantity_2, quantity_3,
                    quantity_4, quantity_5,
                    quantity_6, quantity_7)),
  na.rm = T)

## Intensity of exercises
df_cg$intensity_exc <- rowMeans(
  subset(df_cg,
         select = c(intensity_2, intensity_3,
                    intensity_4, intensity_5,
                    intensity_6, intensity_7)),
  na.rm = T)

#df_cg <- subset(df_cg, select = -c(quantity_2, quantity_3, quantity_4,
#                                   quantity_5, quantity_6, quantity_7,
#                                   intensity_2, intensity_3, intensity_4,
#                                   intensity_5, intensity_6, intensity_7))

#sum(duplicated(df_cg$personid))


##### ER preparation and combination ####

er1 <- er1[, -c(1:3,5, 7)]
colnames(er1)[c(1:2)] <- paste(colnames(er1)[c(1:2)], "w1", sep = "_")
colnames(er1)[29] <- paste(colnames(er1)[29], "er1", sep = "_")
er1_quiz <- er1[,c(1:28)]
er1 <- er1[, c(1:3, 29)]
colnames(er1) <- gsub("(excercises[0-9]+a)", "excercises", colnames(er1))
er1 <- subset(er1, subset = !is.na(ended_w1))
er1_quiz <- subset(er1_quiz, subset = !is.na(ended_w1))

er2 <- er2[, -c(1:3,5,7, 15)]
colnames(er2)[c(1:2)] <- paste(colnames(er2)[c(1:2)], "w2", sep = "_")
colnames(er2)[c(4:10)] <- paste(colnames(er2)[c(4:10)], "er2", sep = "_")
colnames(er2) <- gsub("(excercises[0-9]+a)", "excercises", colnames(er2))
colnames(er2) <- gsub("ER_", "", colnames(er2))
names(er2)[names(er2) =="rueckblick_1_er2"] <- "last_week2"


er3 <- er3[, -c(1:3,5,7)]
colnames(er3)[c(1:2)] <- paste(colnames(er3)[c(1:2)], "w3", sep = "_")
colnames(er3)[c(4:10)] <- paste(colnames(er3)[c(4:10)], "er3", sep = "_")
colnames(er3) <- gsub("(excercises[0-9]+a)", "excercises", colnames(er3))
colnames(er3) <- gsub("ER_", "", colnames(er3))
names(er3)[names(er3) =="rueckblick_1_er3"] <- "last_week3"

er4 <- er4[, -c(1:3,5,7)]
colnames(er4)[c(1:2)] <- paste(colnames(er4)[c(1:2)], "w4", sep = "_")
colnames(er4)[c(4:10)] <- paste(colnames(er4)[c(4:10)], "er4", sep = "_")
colnames(er4) <- gsub("ER_", "", colnames(er4))
names(er4)[names(er4) =="rueckblick_1_er4"] <- "last_week4"

er5 <- er5[, -c(1:3,5,7)]
colnames(er5)[c(1:2)] <- paste(colnames(er5)[c(1:2)], "w5", sep = "_")
colnames(er5)[c(4:10)] <- paste(colnames(er5)[c(4:10)], "er5", sep = "_")
colnames(er5) <- gsub("ER_", "", colnames(er5))
names(er5)[names(er5) =="rueckblick_1_er5"] <- "last_week5"

er6 <- er6[, -c(1:3,5,7)]
colnames(er6)[c(1:2)] <- paste(colnames(er6)[c(1:2)], "w6", sep = "_")
colnames(er6)[c(4:10)] <- paste(colnames(er6)[c(4:10)], "er6", sep = "_")
colnames(er6) <- gsub("ER_", "", colnames(er6))
names(er6)[names(er6) =="rueckblick_1_er6"] <- "last_week6"

er7 <- er7[, -c(1:3,5,7)]
colnames(er7)[c(1:2)] <- paste(colnames(er7)[c(1:2)], "w7", sep = "_")
colnames(er7)[c(4:10)] <- paste(colnames(er7)[c(4:10)], "er7", sep = "_")
colnames(er7) <- gsub("ER_", "", colnames(er7))
colnames(er7) <- gsub("challenges_insgesamt", "sum_challenges", colnames(er7))
names(er7)[names(er7) =="rueckblick_1_er7"] <- "last_week7"

## Combine
df_er_test <- full_join(er1, er2, by = "personid")
sum(duplicated(df_er_test$personid))
df_er_test <- full_join(df_er_test, er3, by = "personid")
sum(duplicated(df_er_test$personid))
df_er_test <- full_join(df_er_test, er4, by = "personid")
sum(duplicated(df_er_test$personid))
df_er_test <- full_join(df_er_test, er5, by = "personid")
sum(duplicated(df_er_test$personid))
df_er_test <- full_join(df_er_test, er6, by = "personid")
sum(duplicated(df_er_test$personid))
df_er_test <- full_join(df_er_test, er7, by = "personid")
sum(duplicated(df_er_test$personid))

df_list_er <- list(er1, er2, er3, er4, er5, er6, er7)
df_er <- reduce(df_list_er, full_join, by = "personid")

all.equal(df_er_test, df_er)
identical(df_er_test, df_er)

rm(er1, er2, er3, er4, er5, er6, er7, df_er_test)

# remove data of participants who either not started their intervention, belong to another group or where technical errors occurred

df_er <- subset(df_er, !(personid %in% 
                           c("_L3wWZnQc_m", "p5peBfDfo_m", "CRYI5HvaO_m", 
                              "2zNQuNAjN_m", "8qQWpVlYE_m", "rVPJ7eRfY_m", 
                              "JFZerOEXz_m", "qjM0Y5PWZ_m", "eRq2r23cI_m", 
                              "KVa0hRCB5_m", "MYYSg4iq0_m",
                              "yTPEoDcc2_m", "AzWX_9D_M_m", "F5iAKYFnO_m")))


###### W1 ####
table(!is.na(df_er$select_excercises_er1)) # use as adherence (count if it is not missing)
df_er <- df_er[!is.na(df_er$select_excercises_er1), ]


###### W2 ####
table(!is.na(df_er$rueckblick_2_er2)) # adherence using the frequency across all weeks
table(df_er$rueckblick_2_er2) #Number of exercises -> quantity (average across all weeks)
table(!is.na(df_er$rueckblick_3_er2)) 
table(df_er$rueckblick_3_er2) #more than once? -> y vs. n
table(!is.na(df_er$rueckblick_4_er2)) 
table(df_er$rueckblick_4_er2) #overall? -> intensity (average across all weeks)
table(!is.na(df_er$rueckblick_5_er2)) 
table(df_er$rueckblick_5_er2) #days pre_planned? -> irrelevant
table(!is.na(df_er$rueckblick_6_er2)) 
table(df_er$rueckblick_6_er2) #subjective success? -> outcome


names(df_er)[names(df_er) =="rueckblick_2_er2"] <- "quantity_2"
names(df_er)[names(df_er) == "rueckblick_3_er2"] <- "repeat_2"
names(df_er)[names(df_er) =="rueckblick_4_er2"] <- "intensity_2"
names(df_er)[names(df_er) == "rueckblick_5_er2"] <- "planned_2"
names(df_er)[names(df_er) == "rueckblick_6_er2"] <- "success_2"

# use 0 as intensity if participants said they did not repeat their participation

df_er$intensity_2 <- ifelse((is.na(df_er$intensity_2) & !is.na(df_er$repeat_2)), 0, df_er$intensity_2)

###### W3 ####
table(!is.na(df_er$rueckblick_2_er3))
table(df_er$rueckblick_2_er3) #Number of exercises -> 1,2,3,4 exercises
table(!is.na(df_er$rueckblick_3_er3)) 
table(df_er$rueckblick_3_er3) #more than once? yes-no
table(!is.na(df_er$rueckblick_4_er3)) 
table(df_er$rueckblick_4_er3) #if "yes" in rueckblick_3_er3 -> showing the : overall? 0,1,2,3,4,5,>=6
table(!is.na(df_er$rueckblick_5_er3)) 
table(df_er$rueckblick_5_er3) #have you pre_planned on which days you would exercise? yes-no
table(!is.na(df_er$rueckblick_6_er3)) 
table(df_er$rueckblick_6_er3) #How is your subjective success? -> 1 = poor,2,3,4,5= excellent

names(df_er)[names(df_er) =="rueckblick_2_er3"] <- "quantity_3"
names(df_er)[names(df_er) == "rueckblick_3_er3"] <- "repeat_3"
names(df_er)[names(df_er) =="rueckblick_4_er3"] <- "intensity_3"
names(df_er)[names(df_er) == "rueckblick_5_er3"] <- "planned_3"
names(df_er)[names(df_er) == "rueckblick_6_er3"] <- "success_3"

df_er$intensity_3 <- ifelse((is.na(df_er$intensity_3) & !is.na(df_er$repeat_3)), 0, df_er$intensity_3)

###### W4 ####
table(!is.na(df_er$rueckblick_2_er4))
table(df_er$rueckblick_2_er4) #Number of exercises -> 1,2,3,4 exercises -> Quantity of exercises
table(!is.na(df_er$rueckblick_3_er4)) 
table(df_er$rueckblick_3_er4) #more than once? yes-no
table(!is.na(df_er$rueckblick_4_er4)) 
table(df_er$rueckblick_4_er4) #if "yes" in rueckblick_3_er3 -> showing the : overall? 0,1,2,3,4,5,>=6 -> intensity (also quantity of exercises)
table(!is.na(df_er$rueckblick_5_er4)) 
table(df_er$rueckblick_5_er4) #have you pre_planned on which days you would exercise? yes-no
table(!is.na(df_er$rueckblick_6_er4)) 
table(df_er$rueckblick_6_er4) #How is your subjective success? -> 1 = poor,2,3,4,5= excellent

names(df_er)[names(df_er) =="rueckblick_2_er4"] <- "quantity_4"
names(df_er)[names(df_er) == "rueckblick_3_er4"] <- "repeat_4"
names(df_er)[names(df_er) =="rueckblick_4_er4"] <- "intensity_4"
names(df_er)[names(df_er) == "rueckblick_5_er4"] <- "planned_4"
names(df_er)[names(df_er) == "rueckblick_6_er4"] <- "success_4"

df_er$intensity_4 <- ifelse((is.na(df_er$intensity_4) & !is.na(df_er$repeat_4)), 0, df_er$intensity_4)

###### W5 ####
table(!is.na(df_er$rueckblick_2_er5))
table(df_er$rueckblick_2_er5) #Number of exercises -> 1,2,3,4 exercises -> Quantity of exercises
table(!is.na(df_er$rueckblick_3_er5)) 
table(df_er$rueckblick_3_er5) #more than once? yes-no
table(!is.na(df_er$rueckblick_4_er5)) 
table(df_er$rueckblick_4_er5) #if "yes" in rueckblick_3_er3 -> showing the : overall? 0,1,2,3,4,5,>=6 -> intensity (also quantity of exercises)
table(!is.na(df_er$rueckblick_5_er5)) 
table(df_er$rueckblick_5_er5) #have you pre_planned on which days you would exercise? yes-no
table(!is.na(df_er$rueckblick_6_er5)) 
table(df_er$rueckblick_6_er5) #How is your subjective success? -> 1 = poor,2,3,4,5= excellent

names(df_er)[names(df_er) =="rueckblick_2_er5"] <- "quantity_5"
names(df_er)[names(df_er) == "rueckblick_3_er5"] <- "repeat_5"
names(df_er)[names(df_er) =="rueckblick_4_er5"] <- "intensity_5"
names(df_er)[names(df_er) == "rueckblick_5_er5"] <- "planned_5"
names(df_er)[names(df_er) == "rueckblick_6_er5"] <- "success_5"

df_er$intensity_5 <- ifelse((is.na(df_er$intensity_5) & !is.na(df_er$repeat_5)), 0, df_er$intensity_5)

###### W6 ####
table(!is.na(df_er$rueckblick_2_er6))
table(df_er$rueckblick_2_er6) #Number of exercises -> 1,2,3,4 exercises -> Quantity of exercises
table(!is.na(df_er$rueckblick_3_er6)) 
table(df_er$rueckblick_3_er6) #more than once? yes-no
table(!is.na(df_er$rueckblick_4_er6)) 
table(df_er$rueckblick_4_er6) #if "yes" in rueckblick_3_er3 -> showing the : overall? 0,1,2,3,4,5,>=6 -> intensity (also quantity of exercises)
table(!is.na(df_er$rueckblick_5_er6)) 
table(df_er$rueckblick_5_er6) #have you pre_planned on which days you would exercise? yes-no
table(!is.na(df_er$rueckblick_6_er6)) 
table(df_er$rueckblick_6_er6) #How is your subjective success? -> 1 = poor,2,3,4,5= excellent

names(df_er)[names(df_er) =="rueckblick_2_er6"] <- "quantity_6"
names(df_er)[names(df_er) == "rueckblick_3_er6"] <- "repeat_6"
names(df_er)[names(df_er) =="rueckblick_4_er6"] <- "intensity_6"
names(df_er)[names(df_er) == "rueckblick_5_er6"] <- "planned_6"
names(df_er)[names(df_er) == "rueckblick_6_er6"] <- "success_6"

df_er$intensity_6 <- ifelse((is.na(df_er$intensity_6) & !is.na(df_er$repeat_6)), 0, df_er$intensity_6)


###### W7 ####
table(!is.na(df_er$rueckblick_2_er7))
table(df_er$rueckblick_2_er7) #Number of exercises -> 1,2,3,4 exercises -> Quantity of exercises
table(!is.na(df_er$rueckblick_3_er7)) 
table(df_er$rueckblick_3_er7) #more than once? yes-no
table(!is.na(df_er$rueckblick_4_er7)) 
table(df_er$rueckblick_4_er7) #if "yes" in rueckblick_3_er3 -> showing the : overall? 0,1,2,3,4,5,>=6 -> intensity (also quantity of exercises)
table(!is.na(df_er$rueckblick_5_er7)) 
table(df_er$rueckblick_5_er7) #have you pre_planned on which days you would exercise? yes-no
table(!is.na(df_er$rueckblick_6_er7)) 
table(df_er$rueckblick_6_er7) #How is your subjective success? -> 1 = poor,2,3,4,5= excellent

names(df_er)[names(df_er) =="rueckblick_2_er7"] <- "quantity_7"
names(df_er)[names(df_er) == "rueckblick_3_er7"] <- "repeat_7"
names(df_er)[names(df_er) =="rueckblick_4_er7"] <- "intensity_7"
names(df_er)[names(df_er) == "rueckblick_5_er7"] <- "planned_7"
names(df_er)[names(df_er) == "rueckblick_6_er7"] <- "success_7"

df_er$intensity_7 <- ifelse((is.na(df_er$intensity_7) & !is.na(df_er$repeat_7)), 0, df_er$intensity_7)


df_er$sum_challenges_er <- rowSums(subset(df_er, select = c(quantity_2, quantity_3,
                                          quantity_4, quantity_5,
                                          quantity_6, quantity_7)), na.rm = T)



## Adherence
df_er$adherence <- rowSums(
  !is.na(subset(df_er,
                select = c(select_excercises_er1, select_excercises_er2,
                           select_excercises_er3, select_excercises_er4,
                           select_excercises_er5, select_excercises_er6))),
  na.rm = T)

## Average quantity of exercises
df_er$quantity_exc <- rowMeans(
  subset(df_er,
         select = c(quantity_2, quantity_3,
                    quantity_4, quantity_5,
                    quantity_6, quantity_7)),
  na.rm = T)

## Average intensity of exercises
df_er$intensity_exc <- rowMeans(
  subset(df_er,
         select = c(intensity_2, intensity_3,
                    intensity_4, intensity_5,
                    intensity_6, intensity_7)),
  na.rm = T)

## Average success
df_er$success <- rowMeans(
  subset(df_er,
         select = c(success_2, success_3, 
                    success_4, success_5,
                    success_6, success_7)),
  na.rm = T)

##### SE preparation and combination ####

se1 <- se1[, -c(1:3,5,7)]
colnames(se1)[c(1:2)] <- paste(colnames(se1)[c(1:2)], "w1", sep = "_")
colnames(se1)[c(25:26)] <- paste(colnames(se1)[c(25:26)], "se1", sep = "_")
se1_quiz <- se1[,c(1:24)]
se1 <- se1[, c(1:3, 25:26)]
colnames(se1) <- gsub("(a_)", "_", colnames(se1))
se1 <- subset(se1, subset = !is.na(select_excercises00_se1))
se1_quiz <- subset(se1_quiz, subset = !is.na(ended_w1))

se2 <- se2[, -c(1:3,5,7, 15)]
colnames(se2)[c(1:2)] <- paste(colnames(se2)[c(1:2)], "w2", sep = "_")
colnames(se2)[c(4:10)] <- paste(colnames(se2)[c(4:10)], "se2", sep = "_")
colnames(se2) <- gsub("(excercises[0-9]+a)", "excercises", colnames(se2))
colnames(se2) <- gsub("SE_", "", colnames(se2))
names(se2)[names(se2) =="rueckblick_1_se2"] <- "last_week2"

se3 <- se3[, -c(1:3,5,7, 16)]
colnames(se3)[c(1:2)] <- paste(colnames(se3)[c(1:2)], "w3", sep = "_")
colnames(se3)[c(4:11)] <- paste(colnames(se3)[c(4:11)], "se3", sep = "_")
colnames(se3) <- gsub("(a_)", "_", colnames(se3))
colnames(se3) <- gsub("SE_", "", colnames(se3))
names(se3)[names(se3) =="rueckblick_1_se3"] <- "last_week3"

se4 <- se4[, -c(1:3,5,7,15)]
colnames(se4)[c(1:2)] <- paste(colnames(se4)[c(1:2)], "w4", sep = "_")
colnames(se4)[c(4:10)] <- paste(colnames(se4)[c(4:10)], "se4", sep = "_")
colnames(se4) <- gsub("(excercises[0-9]+a)", "excercises", colnames(se4))
colnames(se4) <- gsub("SE_", "", colnames(se4))
names(se4)[names(se4) =="rueckblick_1_se4"] <- "last_week4"

se5 <- se5[, -c(1:3,5,7,15)]
colnames(se5)[c(1:2)] <- paste(colnames(se5)[c(1:2)], "w5", sep = "_")
colnames(se5)[c(4:10)] <- paste(colnames(se5)[c(4:10)], "se5", sep = "_")
colnames(se5) <- gsub("(excercises[0-9]+a)", "excercises", colnames(se5))
colnames(se5) <- gsub("SE_", "", colnames(se5))
names(se5)[names(se5) =="rueckblick_1_se5"] <- "last_week5"

se6 <- se6[, -c(1:3,5,7)]
colnames(se6)[c(1:2)] <- paste(colnames(se6)[c(1:2)], "w6", sep = "_")
colnames(se6)[c(4:10)] <- paste(colnames(se6)[c(4:10)], "se6", sep = "_")
colnames(se6) <- gsub("(excercises[0-9]+a)", "excercises", colnames(se6))
colnames(se6) <- gsub("SE_", "", colnames(se6))
names(se6)[names(se6) =="rueckblick_1_se6"] <- "last_week6"

se7 <- se7[, -c(1:3,5,7)]
colnames(se7)[c(1:2)] <- paste(colnames(se7)[c(1:2)], "w7", sep = "_")
colnames(se7)[c(4:10)] <- paste(colnames(se7)[c(4:10)], "se7", sep = "_")
colnames(se7) <- gsub("SE_", "", colnames(se7))
colnames(se7) <- gsub("challenges_insgesamt", "sum_challenges", colnames(se7))
colnames(se7_part)[c(4:6)] <- c("last_week_se7", "activities_se7", "review_se7")
names(se7)[names(se7) =="rueckblick_1_se7"] <- "last_week7"

### one participant who completed the assessment for the control group in the week 7
se7 <- full_join(se7, se7_part, by = "personid")
se7[se7$personid == "m3ahwxxH-_m", c("created_w7.x", "ended_w7.x", "last_week7")] <-
  se7[se7$personid == "m3ahwxxH-_m", c("created_w7.y", "ended_w7.y", "last_week_se7")]
se7 <- subset(se7, select = -c(created_w7.y, ended_w7.y))
se7$rueckblick_2_se7[se7$personid == "m3ahwxxH-_m"] <- 4 # 4 exercise were conducted (see last_week_se7 in se7_part)

se7 <- se7[, -11]
names(se7)[names(se7) =="created_w7.x"] <- "created_w7"
names(se7)[names(se7) =="ended_w7.x"] <- "ended_w7"


df_se_test <- full_join(se1, se2, by = "personid")
sum(duplicated(df_se_test$personid))
df_se_test <- full_join(df_se_test, se3, by = "personid")
sum(duplicated(df_se_test$personid))
df_se_test <- full_join(df_se_test, se4, by = "personid")
sum(duplicated(df_se_test$personid))
df_se_test <- full_join(df_se_test, se5, by = "personid")
sum(duplicated(df_se_test$personid))
df_se_test <- full_join(df_se_test, se6, by = "personid")
sum(duplicated(df_se_test$personid))
df_se_test <- full_join(df_se_test, se7, by = "personid")
sum(duplicated(df_se_test$personid))

df_list_se <- list(se1, se2, se3, se4, se5, se6, se7)
df_se <- reduce(df_list_se, full_join, by = "personid")

all.equal(df_se_test, df_se)
identical(df_se_test, df_se)

df_se[df_se$personid == "m3ahwxxH-_m", "sum_challenges_se7"] <- 
  sum(df_se[df_se$personid == "m3ahwxxH-_m",
            c("rueckblick_2_se2", "rueckblick_2_se3", "rueckblick_2_se4",
              "rueckblick_2_se5", "rueckblick_2_se6", "rueckblick_2_se7")],
      na.rm = TRUE)

rm(se1, se2, se3, se4, se5, se6, se7, df_se_test)



## remove participant who did not want to participate anymore and with a technical error
df_se <- subset(df_se, !(personid %in% 
                           c("F5iAKYFnO_m")))

###### W1 ####
table(!is.na(df_se$select_excercises00_se1))
table(!is.na(df_se$select_excercises01_se1)) # adherence

###### W2 ####
table(!is.na(df_se$rueckblick_2_se2)) # adherence: using the frequency of "not missing" across all weeks
table(df_se$rueckblick_2_se2) #Number of exercises -> quantity (average across all weeks)
table(!is.na(df_se$rueckblick_3_se2)) 
table(df_se$rueckblick_3_se2) #more than once? y vs. n
table(!is.na(df_se$rueckblick_4_se2)) 
table(df_se$rueckblick_4_se2) #overall repetition? - intensity
table(!is.na(df_se$rueckblick_5_se2)) 
table(df_se$rueckblick_5_se2) #days pre_planned?
table(!is.na(df_se$rueckblick_6_se2)) 
table(df_se$rueckblick_6_se2) #subjective success?


names(df_se)[names(df_se) =="rueckblick_2_se2"] <- "quantity_2"
names(df_se)[names(df_se) == "rueckblick_3_se2"] <- "repeat_2"
names(df_se)[names(df_se) =="rueckblick_4_se2"] <- "intensity_2"
names(df_se)[names(df_se) == "rueckblick_5_se2"] <- "planned_2"
names(df_se)[names(df_se) == "rueckblick_6_se2"] <- "success_2"

# use 0 as intensity if participants said they did not repeat their participation

df_se$intensity_2 <- ifelse((is.na(df_se$intensity_2) & !is.na(df_se$repeat_2)), 0, df_se$intensity_2)


###### W3 ####
table(!is.na(df_se$rueckblick_2_se3))
table(df_se$rueckblick_2_se3) #Number of exercises -> 1,2,3,4 exercises
table(!is.na(df_se$rueckblick_3_se3)) 
table(df_se$rueckblick_3_se3) #more than once? yes-no
table(!is.na(df_se$rueckblick_4_se3)) 
table(df_se$rueckblick_4_se3) #if "yes" in rueckblick_3_se3 -> showing the : overall? 0,1,2,3,4,5,>=6
table(!is.na(df_se$rueckblick_5_se3)) 
table(df_se$rueckblick_5_se3) #have you pre_planned on which days you would exercise? yes-no
table(!is.na(df_se$rueckblick_6_se3)) 
table(df_se$rueckblick_6_se3) #How is your subjective success? -> 1 = poor,2,3,4,5= excellent

names(df_se)[names(df_se) =="rueckblick_2_se3"] <- "quantity_3"
names(df_se)[names(df_se) == "rueckblick_3_se3"] <- "repeat_3"
names(df_se)[names(df_se) =="rueckblick_4_se3"] <- "intensity_3"
names(df_se)[names(df_se) == "rueckblick_5_se3"] <- "planned_3"
names(df_se)[names(df_se) == "rueckblick_6_se3"] <- "success_3"

df_se$intensity_3 <- ifelse((is.na(df_se$intensity_3) & !is.na(df_se$repeat_3)), 0, df_se$intensity_3)

###### W4 ####
table(!is.na(df_se$rueckblick_2_se4))
table(df_se$rueckblick_2_se4) #Number of exercises -> 1,2,3,4 exercises -> Quantity of exercises
table(!is.na(df_se$rueckblick_3_se4)) 
table(df_se$rueckblick_3_se4) #more than once? yes-no
table(!is.na(df_se$rueckblick_4_se4)) 
table(df_se$rueckblick_4_se4) #if "yes" in rueckblick_3_se3 -> showing the : overall? 0,1,2,3,4,5,>=6 -> intensity (also quantity of exercises)
table(!is.na(df_se$rueckblick_5_se4)) 
table(df_se$rueckblick_5_se4) #have you pre_planned on which days you would exercise? yes-no
table(!is.na(df_se$rueckblick_6_se4)) 
table(df_se$rueckblick_6_se4) #How is your subjective success? -> 1 = poor,2,3,4,5= excellent

names(df_se)[names(df_se) =="rueckblick_2_se4"] <- "quantity_4"
names(df_se)[names(df_se) == "rueckblick_3_se4"] <- "repeat_4"
names(df_se)[names(df_se) =="rueckblick_4_se4"] <- "intensity_4"
names(df_se)[names(df_se) == "rueckblick_5_se4"] <- "planned_4"
names(df_se)[names(df_se) == "rueckblick_6_se4"] <- "success_4"

df_se$intensity_4 <- ifelse((is.na(df_se$intensity_4) & !is.na(df_se$repeat_4)), 0, df_se$intensity_4)

###### W5 ####
table(!is.na(df_se$rueckblick_2_se5))
table(df_se$rueckblick_2_se5) #Number of exercises -> 1,2,3,4 exercises -> Quantity of exercises
table(!is.na(df_se$rueckblick_3_se5)) 
table(df_se$rueckblick_3_se5) #more than once? yes-no
table(!is.na(df_se$rueckblick_4_se5)) 
table(df_se$rueckblick_4_se5) #if "yes" in rueckblick_3_se3 -> showing the : overall? 0,1,2,3,4,5,>=6 -> intensity (also quantity of exercises)
table(!is.na(df_se$rueckblick_5_se5)) 
table(df_se$rueckblick_5_se5) #have you pre_planned on which days you would exercise? yes-no
table(!is.na(df_se$rueckblick_6_se5)) 
table(df_se$rueckblick_6_se5) #How is your subjective success? -> 1 = poor,2,3,4,5= excellent

names(df_se)[names(df_se) =="rueckblick_2_se5"] <- "quantity_5"
names(df_se)[names(df_se) == "rueckblick_3_se5"] <- "repeat_5"
names(df_se)[names(df_se) =="rueckblick_4_se5"] <- "intensity_5"
names(df_se)[names(df_se) == "rueckblick_5_se5"] <- "planned_5"
names(df_se)[names(df_se) == "rueckblick_6_se5"] <- "success_5"

df_se$intensity_5 <- ifelse((is.na(df_se$intensity_5) & !is.na(df_se$repeat_5)), 0, df_se$intensity_5)

###### W6 ####
table(!is.na(df_se$rueckblick_2_se6))
table(df_se$rueckblick_2_se6) #Number of exercises -> 1,2,3,4 exercises -> Quantity of exercises
table(!is.na(df_se$rueckblick_3_se6)) 
table(df_se$rueckblick_3_se6) #more than once? yes-no
table(!is.na(df_se$rueckblick_4_se6)) 
table(df_se$rueckblick_4_se6) #if "yes" in rueckblick_3_se3 -> showing the : overall? 0,1,2,3,4,5,>=6 -> intensity (also quantity of exercises)
table(!is.na(df_se$rueckblick_5_se6)) 
table(df_se$rueckblick_5_se6) #have you pre_planned on which days you would exercise? yes-no
table(!is.na(df_se$rueckblick_6_se6)) 
table(df_se$rueckblick_6_se6) #How is your subjective success? -> 1 = poor,2,3,4,5= excellent

names(df_se)[names(df_se) =="rueckblick_2_se6"] <- "quantity_6"
names(df_se)[names(df_se) == "rueckblick_3_se6"] <- "repeat_6"
names(df_se)[names(df_se) =="rueckblick_4_se6"] <- "intensity_6"
names(df_se)[names(df_se) == "rueckblick_5_se6"] <- "planned_6"
names(df_se)[names(df_se) == "rueckblick_6_se6"] <- "success_6"

df_se$intensity_6 <- ifelse((is.na(df_se$intensity_6) & !is.na(df_se$repeat_6)), 0, df_se$intensity_6)

###### W7 ####
table(!is.na(df_se$rueckblick_2_se7))
table(df_se$rueckblick_2_se7) #Number of exercises -> 1,2,3,4 exercises -> Quantity of exercises
table(!is.na(df_se$rueckblick_3_se7)) 
table(df_se$rueckblick_3_se7) #more than once? yes-no
table(!is.na(df_se$rueckblick_4_se7)) 
table(df_se$rueckblick_4_se7) #if "yes" in rueckblick_3_se3 -> showing the : overall? 0,1,2,3,4,5,>=6 -> intensity (also quantity of exercises)
table(!is.na(df_se$rueckblick_5_se7)) 
table(df_se$rueckblick_5_se7) #have you pre_planned on which days you would exercise? yes-no
table(!is.na(df_se$rueckblick_6_se7)) 
table(df_se$rueckblick_6_se7) #How is your subjective success? -> 1 = poor,2,3,4,5= excellent

names(df_se)[names(df_se) =="rueckblick_2_se7"] <- "quantity_7"
names(df_se)[names(df_se) == "rueckblick_3_se7"] <- "repeat_7"
names(df_se)[names(df_se) =="rueckblick_4_se7"] <- "intensity_7"
names(df_se)[names(df_se) == "rueckblick_5_se7"] <- "planned_7"
names(df_se)[names(df_se) == "rueckblick_6_se7"] <- "success_7"

df_se$intensity_7 <- ifelse((is.na(df_se$intensity_7) & !is.na(df_se$repeat_7)), 0, df_se$intensity_7)

df_se$sum_challenges_se <- rowSums(subset(df_se, select = c(quantity_2, quantity_3,
                                                            quantity_4, quantity_5,
                                                            quantity_6, quantity_7)), na.rm = T)


## Adherence
df_se$adherence <- rowSums(
  !is.na(subset(df_se,
                select = c(select_excercises00_se1, select_excercises_se2,
                           select_excercises01_se3, select_excercises_se4,
                           select_excercises_se5, select_excercises_se6))),
  na.rm = T)


## Average quantity of exercises
df_se$quantity_exc <- rowMeans(
  subset(df_se,
         select = c(quantity_2, quantity_3,
                    quantity_4, quantity_5,
                    quantity_6, quantity_7)),
  na.rm = T)

## Average intensity of exercises
df_se$intensity_exc <- rowMeans(
  subset(df_se,
         select = c(intensity_2, intensity_3,
                    intensity_4, intensity_5,
                    intensity_6, intensity_7)),
  na.rm = T)

## Average success
df_se$success <- rowMeans(
  subset(df_se,
         select = c(success_2, success_3, 
                    success_4, success_5,
                    success_6, success_7)),
  na.rm = T)


### Time2 ####

df2_bessi <- df2_bessi[, -c(1:3,5,7)]
colnames(df2_bessi)[c(1:2)] <- paste(colnames(df2_bessi)[c(1:2)], "bessi_t2", sep = "_")
df2_bessi <- subset(df2_bessi, subset = !is.na(SE_lead1_t2))

df2_bfi <- df2_bfi[, -c(1:3,5,7)]
colnames(df2_bfi)[c(1:2)] <- paste(colnames(df2_bfi)[c(1:2)], "bfi_t2", sep = "_")
df2_bfi <- subset(df2_bfi, subset = !is.na(EX_so1_t2))

df2_narq <- df2_narq[, -c(1:3,5,7)]
colnames(df2_narq)[c(1:2)] <- paste(colnames(df2_narq)[c(1:2)], "narq_t2", sep = "_")

df2_swb <- df2_swb[, -c(1:3,5,7)]
colnames(df2_swb)[c(1:2)] <- paste(colnames(df2_swb)[c(1:2)], "swb_t2", sep = "_")

df_train_int <- df_train_int[, -c(1:3,5,7)]
colnames(df_train_int)[c(1:2)] <- paste(colnames(df_train_int)[c(1:2)], "cg_t2", sep = "_")

df_train_int <- df_train_int %>%
  rename(
    ER_level_t2 = ER_skill_level_ER7,
    SE_level_t2 = SE_skill_level_SE7)

df_top_train <- df_top_train[, -c(1:3,5,7)]
colnames(df_top_train)[c(1:2)] <- paste(colnames(df_top_train)[c(1:2)], "ig_t2", sep = "_")
df_top_train <- (subset(df_top_train, subset = !is.na(personid)))


df_top_train <- df_top_train %>%
  rename(
    ER_level_t2 = ER_skill_level_ER7,
    SE_level_t2 = SE_skill_level_SE7,
    tops1_er = ER7_tops,
    tops2_er = ER701_tops,
    flops_er = ER7_flops,
    continue_er = ER_continue,
    tops_se7 = SE7_tops,
    flops_se = SE7_flops,
    continue_se = SE_contiune)


### Time3 ####

df3_bessi <- df3_bessi[, -c(1:4,6,8)]
colnames(df3_bessi)[c(1:2)] <- paste(colnames(df3_bessi)[c(1:2)], "bessi_t3", sep = "_")
df3_bessi <- subset(df3_bessi, !is.na(SE_lead1_t3))

df3_bfi <- df3_bfi[, -c(1:4,6,8)]
colnames(df3_bfi)[c(1:2)] <- paste(colnames(df3_bfi)[c(1:2)], "bfi_t3", sep = "_")

df3_narq <- df3_narq[, -c(1:4,6,8)]
colnames(df3_narq)[c(1:2)] <- paste(colnames(df3_narq)[c(1:2)], "narq_t3", sep = "_")

df3_swb <- df3_swb[, -c(1:4,6,8)]
colnames(df3_swb)[c(1:2)] <- paste(colnames(df3_swb)[c(1:2)], "swb_t3", sep = "_")

## 1D Making group variable ####

df$group <- with(df, ifelse(group_selection == 1 & !is.na(randomizationER) & randomizationER == 1, 1,
                                    ifelse(group_selection == 2 & !is.na(randomizationSE) & randomizationSE == 2, 2,
                                           ifelse(group_selection == 1 & !is.na(randomizationER) & randomizationER == 0, 0,
                                                  ifelse(group_selection == 2 & !is.na(randomizationSE) & randomizationSE == 0, 0,
                                                         ifelse(group_selection == 0, 0, NA))))))


## dummy variable ##
df$groupER <- ifelse(df$group == 1, 1, 0)
df$groupSE <- ifelse(df$group == 2, 1, 0)
table(df$group)
table(df$groupER)
table(df$groupSE)

table(df$group_selection)


## 1E Data quality check ####
### did participant completed T1 questionnaires, began T2 and T3 surveys?
df1_swb$participated_t1 <- ifelse(!is.na(df1_swb$LS_t1), 1, 0)
df2_bessi$participated_t2 <- ifelse(!is.na(df2_bessi$SE_lead1_t2), 1, 0)
df3_bessi$participated_t3 <- ifelse(!is.na(df3_bessi$SE_lead1_t3), 1, 0)


### we excluded data if the response time was extremely fast 
### or the longstring indicator were greater than a predefined cutoff value

### Time 1 ####
#### Extremely fast response times ####


# 60 sec = 1 min
# 1 sec = 0.0167
# 42 sec = 0.7014 min

options(scipen = 999)
with(subset(df1_bessi, personid == "happyGarX_m"), ended_bessi_t1 - created_bessi_t1) #3.483333 mins
table(df1_bessi$ended_bessi_t1-df1_bessi$created_bessi_t1 > 3.483333) # 4
(20*3.483333)/100 # 0.6966666 -> 3.48333-0.6966666=2.786663
table(df1_bessi$ended_bessi_t1-df1_bessi$created_bessi_t1 > 2.786663) # 1
sum(is.na(df1_bessi$ended_bessi_t1))

with(subset(df1_bfi, personid == "happyGarX_m"), ended_bfi_t1 - created_bfi_t1) #1.083333 mins
table(df1_bfi$ended_bfi_t1-df1_bfi$created_bfi_t1 > 1.083333) # 0
(20*1.083333)/100
sum(is.na(df1_bfi$ended_bfi_t1))

with(subset(df1_ums_narq, personid == "happyGarX_m"), ended_ums_t1 - created_ums_t1) #53 secs = 0.8833333
table(df1_ums_narq$ended_ums_t1-df1_ums_narq$created_ums_t1 > 0.8833333) # 0
(20*0.8833333)/100
sum(is.na(df1_ums_narq$ended_ums_t1))

with(subset(df1_perf, personid == "happyGarX_m"), ended_perf_t1 - created_perf_t1) #13 secs = 0.2166667
table(df1_perf$ended_perf_t1-df1_perf$created_perf_t1 > 0.2166667) # 0
#(20*0.2166667)/100
sum(is.na(df1_perf$ended_perf_t1))

with(subset(df1_swb, personid == "happyGarX_m"), ended_swb_t1 - created_swb_t1) #19 secs = 0.3166667
table(df1_swb$ended_swb_t1-df1_swb$created_swb_t1 > 0.3166667) # 0
(20*0.3166667)/100
sum(is.na(df1_swb$ended_swb_t1))


## delete own participation with simulated extremely fast responses
df1_demogr <- subset(df1_demogr, !(personid == "happyGarX_m"))
df1_bessi <- subset(df1_bessi, !(personid == "happyGarX_m"))
df1_bfi <- subset(df1_bfi, !(personid == "happyGarX_m"))
df1_ums_narq <- subset(df1_ums_narq, !(personid == "happyGarX_m"))
df1_perf <- subset(df1_perf, !(personid == "happyGarX_m"))
df1_swb <- subset(df1_swb, !(personid == "happyGarX_m"))



## remove participants with extremely fast responses
diff <- df1_bessi$ended_bessi_t1 - df1_bessi$created_bessi_t1
idx <- !is.na(diff) & diff < 2.786663
df1_bessi[idx, c(1:2, 4:199)] <- NA

diff <- df1_bfi$ended_bfi_t1 - df1_bfi$created_bfi_t1
idx <- !is.na(diff) & diff < 1.083333
#df1_bfi[idx, c(1:2, 4:69)] <- NA

diff <- df1_ums_narq$ended_ums_t1 - df1_ums_narq$created_ums_t1
idx <- !is.na(diff) & diff < 0.8833333
#df1_ums_narq[idx, c(1:2, 4:39)] <- NA

diff <- df1_perf$ended_perf_t1 - df1_perf$created_perf_t1
idx <- !is.na(diff) & diff < 0.2166667
#df1_perf[idx, c(1:2, 4:11)] <- NA

diff <- df1_swb$ended_swb_t1 - df1_swb$created_swb_t1
idx <- !is.na(diff) & diff < 0.3166667
#df1_bessi[idx, c(1:2, 4:19)] <- NA


#### Longstring indicator for BESSI, BFI2 and UMS6 ####
## BESSI
df1_bessi$ls_bessi_t1 <- longstring(select(df1_bessi, SE_lead1_t1:IN_cult6_t1, -validity_check1, -validity_check2))
rows <- which(df1_bessi$ls_bessi_t1 >= 90)
df1_bessi[rows, c(1:2, 4:199)] <- NA

## BFI2
df1_bfi$ls_bfi_t1 <- longstring(select(df1_bfi, EX_so1_t1:AG_tru4_t1))
rows <- which(df1_bfi$ls_bfi_t1 >= 10)
df1_bfi[rows, c(1:2, 4:69)] <- NA

## UMS6
df1_ums_narq$ls_ums_t1 <- longstring(select(df1_ums_narq, M_PW3_t1:M_ACH6_t1)) 
rows <- which(df1_ums_narq$ls_ums_t1 >= 10)
df1_ums_narq[rows, c(1:2, 4:39)] <- NA

### Time 2 ####

#### Extremely fast response times ####

with(subset(df2_bessi, personid == "happyGarX_m"), ended_bessi_t2 - created_bessi_t2) #3.283333  mins
table(df2_bessi$ended_bessi_t2-df2_bessi$created_bessi_t2 > 3.283333) #0
(20*3.283333)/100 #3.283333-0.6566666 = 2.626666
table(df2_bessi$ended_bessi_t2-df2_bessi$created_bessi_t2 > 2.626666) #
sum(is.na(df2_bessi$ended_bessi_t2))

with(subset(df2_bfi, personid == "happyGarX_m"), ended_bfi_t2 - created_bfi_t2) #1.116667  mins
table(df2_bfi$ended_bfi_t2-df2_bfi$created_bfi_t2 > 1.116667) #1
(20*1.116667)/100 #1.116667 - 0.2233334 = 0.8933336
table(df2_bfi$ended_bfi_t2-df2_bfi$created_bfi_t2 > 0.8933336) #0
sum(is.na(df2_bfi$ended_bfi_t2))

with(subset(df2_narq, personid == "happyGarX_m"), ended_narq_t2 - created_narq_t2) #9 secs
table(df2_narq$ended_narq_t2-df2_narq$created_narq_t2 > 0.15) #0
(20*0.15)/100
sum(is.na(df2_narq$ended_narq_t2))

with(subset(df2_swb, personid == "happyGarX_m"), ended_swb_t2 - created_swb_t2) #19 secs
table(df2_swb$ended_swb_t2-df2_swb$created_swb_t2 > 0.3166667) #0
(20*0.3166667)/100
sum(is.na(df2_swb$ended_swb_t2))


## delete own participation with simulated extremely fast responses
df2_bessi <- subset(df2_bessi, !(personid == "happyGarX_m"))
df2_bfi <- subset(df2_bfi, !(personid == "happyGarX_m"))
df2_narq <- subset(df2_narq, !(personid == "happyGarX_m"))
df2_swb <- subset(df2_swb, !(personid == "happyGarX_m"))


## remove participants with extremly fast responses
diff <- df2_bessi$ended_bessi_t2 - df2_bessi$created_bessi_t2
idx <- !is.na(diff) & diff < 2.626666
df2_bessi[idx, c(1:2, 4:199)] <- NA

diff <- df2_bfi$ended_bfi_t2 - df2_bfi$created_bfi_t2
idx <- !is.na(diff) & diff < 0.8933336
df2_bfi[idx, c(1:2, 4:66)] <- NA

diff <- df2_narq$ended_narq_t2 - df2_narq$created_narq_t2
idx <- !is.na(diff) & diff < 0.15
df2_narq[idx, c(1:2, 4:9)] <- NA

diff <- df2_swb$ended_swb_t2 - df2_swb$created_swb_t2
idx <- !is.na(diff) & diff < 0.3166667
df2_swb[idx, c(1:2, 4:19)] <- NA


#### Longstring indicator for the BESSI and BFI-2 ####
#### BESSI
df2_bessi$ls_bessi_t2 <- longstring(select(df2_bessi, SE_lead1_t2:IN_cult6_t2, -validity1_t2))
rows <- which(df2_bessi$ls_bessi_t2 >= 90)
df2_bessi[rows, c(1:2, 4:199)] <- NA

#### BFI-2
df2_bfi$ls_bfi_t2 <- longstring(select(df2_bfi, EX_so1_t2:AG_tru4_t2))
rows <- which(df2_bfi$ls_bfi_t2 >= 10)
df2_bfi[rows, c(1:2, 4:66)] <- NA


### Time 3 ####

#### Extremely fast response times ####

### time estimates from T2 were used

table(df3_bessi$ended_bessi_t3-df3_bessi$created_bessi_t3 > 2.626666) #0
sum(is.na(df3_bessi$ended_bessi_t3))
table(df3_bfi$ended_bfi_t3-df3_bfi$created_bfi_t3 > 0.8933336) #0
sum(is.na(df3_bfi$ended_bfi_t3))
table(df3_narq$ended_narq_t3-df3_narq$created_narq_t3 > 0.15)
sum(is.na(df3_narq$ended_narq_t3))
table(df3_swb$ended_swb_t3-df3_swb$created_swb_t3 > 0.3166667)
sum(is.na(df3_swb$ended_swb_t3))


## remove participants with extremly fast responses
diff <- df3_bessi$ended_bessi_t3 - df3_bessi$created_bessi_t3
idx <- !is.na(diff) & diff < 2.626666
df3_bessi[idx, c(1:2, 4:198)] <- NA

diff <- df3_bfi$ended_bfi_t3 - df3_bfi$created_bfi_t3
idx <- !is.na(diff) & diff < 0.8933336
df3_bfi[idx, c(1:2, 4:66)] <- NA

diff <- df3_narq$ended_narq_t3 - df3_narq$created_narq_t3
idx <- !is.na(diff) & diff < 0.15
df3_narq[idx, c(1:2, 4:9)] <- NA

diff <- df3_swb$ended_swb_t3 - df3_swb$created_swb_t3
idx <- !is.na(diff) & diff < 0.3166667
df3_swb[idx, c(1:2, 4:19)] <- NA


#### Longstring indicator for BESSI and BFI2 ####
#### BESSI
df3_bessi$ls_bessi_t3 <- longstring(select(df3_bessi, SE_lead1_t3:IN_cult6_t3, -validity1_t3))
rows <- which(df3_bessi$ls_bessi_t3 >= 90)
df3_bessi[rows, c(1:2, 4:198)] <- NA

#### BFI
df3_bfi$ls_bfi_t3 <- longstring(select(df3_bfi, EX_so1_t3:AG_tru4_t3))
rows <- which(df3_bfi$ls_bfi_t3 >= 10)
df3_bfi[rows, c(1:2, 4:66)] <- NA

rm(rows, idx, diff)

## 1F Recode negatively-keyed variables ####

### BFI2  + self-esteem ####
#### Time 1

#Conscienciousness
df1_bfi$CSN_org1_t1 <- recode(df1_bfi$CSN_org1_t1_R,'1=5;2=4;3=3;4=2;5=1') #1
df1_bfi$CSN_org4_t1 <- recode(df1_bfi$CSN_org4_t1_R,'1=5;2=4;3=3;4=2;5=1')
df1_bfi$CSN_prod1_t1 <- recode(df1_bfi$CSN_prod1_t1_R,'1=5;2=4;3=3;4=2;5=1')
df1_bfi$CSN_prod2_t1 <- recode(df1_bfi$CSN_prod2_t1_R,'1=5;2=4;3=3;4=2;5=1')
df1_bfi$CSN_resp2_t1 <- recode(df1_bfi$CSN_resp2_t1_R,'1=5;2=4;3=3;4=2;5=1')
df1_bfi$CSN_resp4_t1 <- recode(df1_bfi$CSN_resp4_t1_R,'1=5;2=4;3=3;4=2;5=1') #6


#Neuroticism
df1_bfi$NE_anx1_t1 <- recode(df1_bfi$NE_anx1_t1_R, '1=5;2=4;3=3;4=2;5=1') 
df1_bfi$NE_anx4_t1 <- recode(df1_bfi$NE_anx4_t1_R, '1=5;2=4;3=3;4=2;5=1')
df1_bfi$NE_depr1_t1<- recode(df1_bfi$NE_depr1_t1_R, '1=5;2=4;3=3;4=2;5=1')
df1_bfi$NE_depr2_t1<- recode(df1_bfi$NE_depr2_t1_R, '1=5;2=4;3=3;4=2;5=1')
df1_bfi$NE_emo2_t1 <- recode(df1_bfi$NE_emo2_t1_R, '1=5;2=4;3=3;4=2;5=1')
df1_bfi$NE_emo3_t1 <- recode(df1_bfi$NE_emo3_t1_R, '1=5;2=4;3=3;4=2;5=1') #12

#Emotional stability
df1_bfi$EST_anx1_t1 <- df1_bfi$NE_anx1_t1_R
df1_bfi$EST_anx4_t1 <- df1_bfi$NE_anx4_t1_R
df1_bfi$EST_depr1_t1 <- df1_bfi$NE_depr1_t1_R
df1_bfi$EST_depr2_t1 <- df1_bfi$NE_depr2_t1_R
df1_bfi$EST_emo2_t1 <- df1_bfi$NE_emo2_t1_R
df1_bfi$EST_emo3_t1 <- df1_bfi$NE_emo3_t1_R #18

df1_bfi$EST_anx2_t1 <- recode(df1_bfi$NE_anx2_t1,'1=5;2=4;3=3;4=2;5=1')
df1_bfi$EST_anx3_t1 <- recode(df1_bfi$NE_anx3_t1,'1=5;2=4;3=3;4=2;5=1')
df1_bfi$EST_depr3_t1 <- recode(df1_bfi$NE_depr3_t1, '1=5;2=4;3=3;4=2;5=1')
df1_bfi$EST_depr4_t1 <- recode(df1_bfi$NE_depr4_t1, '1=5;2=4;3=3;4=2;5=1')
df1_bfi$EST_emo1_t1 <- recode(df1_bfi$NE_emo1_t1, '1=5;2=4;3=3;4=2;5=1')
df1_bfi$EST_emo4_t1 <- recode(df1_bfi$NE_emo4_t1, '1=5;2=4;3=3;4=2;5=1') #24

#Extraversion
df1_bfi$EX_ass3_t1 <- recode(df1_bfi$EX_ass3_t1_R, '1=5;2=4;3=3;4=2;5=1')
df1_bfi$EX_ass4_t1 <- recode(df1_bfi$EX_ass4_t1_R, '1=5;2=4;3=3;4=2;5=1')
df1_bfi$EX_so2_t1 <- recode(df1_bfi$EX_so2_t1_R, '1=5;2=4;3=3;4=2;5=1')
df1_bfi$EX_so3_t1 <- recode(df1_bfi$EX_so3_t1_R, '1=5;2=4;3=3;4=2;5=1')
df1_bfi$EX_ener1_t1 <- recode(df1_bfi$EX_ener1_t1_R, '1=5;2=4;3=3;4=2;5=1')
df1_bfi$EX_ener2_t1 <- recode(df1_bfi$EX_ener2_t1_R, '1=5;2=4;3=3;4=2;5=1') # 30

#Agreeableness
df1_bfi$AG_comp2_t1 <- recode(df1_bfi$AG_comp2_t1_R, '1=5;2=4;3=3;4=2;5=1')
df1_bfi$AG_comp4_t1<- recode(df1_bfi$AG_comp4_t1_R, '1=5;2=4;3=3;4=2;5=1')
df1_bfi$AG_tru1_t1 <- recode(df1_bfi$AG_tru1_t1_R, '1=5;2=4;3=3;4=2;5=1')
df1_bfi$AG_tru3_t1 <- recode(df1_bfi$AG_tru3_t1_R, '1=5;2=4;3=3;4=2;5=1')
df1_bfi$AG_resp2_t1 <- recode(df1_bfi$AG_resp2_t1_R, '1=5;2=4;3=3;4=2;5=1')
df1_bfi$AG_resp3_t1 <- recode(df1_bfi$AG_resp3_t1_R, '1=5;2=4;3=3;4=2;5=1') # 36

#Openness
df1_bfi$OPN_aest1_t1 <- recode(df1_bfi$OPN_aest1_t1_R, '1=5;2=4;3=3;4=2;5=1')
df1_bfi$OPN_aest4_t1 <- recode(df1_bfi$OPN_aest4_t1_R, '1=5;2=4;3=3;4=2;5=1')
df1_bfi$OPN_creat2_t1 <- recode(df1_bfi$OPN_creat2_t1_R, '1=5;2=4;3=3;4=2;5=1')
df1_bfi$OPN_creat3_t1 <- recode(df1_bfi$OPN_creat3_t1_R, '1=5;2=4;3=3;4=2;5=1')
df1_bfi$OPN_curi2_t1 <- recode(df1_bfi$OPN_curi2_t1_R, '1=5;2=4;3=3;4=2;5=1')
df1_bfi$OPN_curi4_t1 <- recode(df1_bfi$OPN_curi4_t1_R, '1=5;2=4;3=3;4=2;5=1') #42


#Self esteem
df1_bfi$SE1_t1 <- recode(df1_bfi$SE1_t1_R, '1=5;2=4;3=3;4=2;5=1') #43

#### Time 2
#Conscienciousness
df2_bfi$CSN_org1_t2 <- recode(df2_bfi$CSN_org1_t2_R,'1=5;2=4;3=3;4=2;5=1') #1
df2_bfi$CSN_org4_t2 <- recode(df2_bfi$CSN_org4_t2_R,'1=5;2=4;3=3;4=2;5=1')
df2_bfi$CSN_prod1_t2 <- recode(df2_bfi$CSN_prod1_t2_R,'1=5;2=4;3=3;4=2;5=1')
df2_bfi$CSN_prod2_t2 <- recode(df2_bfi$CSN_prod2_t2_R,'1=5;2=4;3=3;4=2;5=1')
df2_bfi$CSN_resp2_t2 <- recode(df2_bfi$CSN_resp2_t2_R,'1=5;2=4;3=3;4=2;5=1')
df2_bfi$CSN_resp4_t2 <- recode(df2_bfi$CSN_resp4_t2_R,'1=5;2=4;3=3;4=2;5=1') #6


#Neuroticism
df2_bfi$NE_anx1_t2 <- recode(df2_bfi$NE_anx1_t2_R, '1=5;2=4;3=3;4=2;5=1') 
df2_bfi$NE_anx4_t2 <- recode(df2_bfi$NE_anx4_t2_R, '1=5;2=4;3=3;4=2;5=1')
df2_bfi$NE_depr1_t2<- recode(df2_bfi$NE_depr1_t2_R, '1=5;2=4;3=3;4=2;5=1')
df2_bfi$NE_depr2_t2<- recode(df2_bfi$NE_depr2_t2_R, '1=5;2=4;3=3;4=2;5=1')
df2_bfi$NE_emo2_t2 <- recode(df2_bfi$NE_emo2_t2_R, '1=5;2=4;3=3;4=2;5=1')
df2_bfi$NE_emo3_t2 <- recode(df2_bfi$NE_emo3_t2_R, '1=5;2=4;3=3;4=2;5=1') #12

#Emotional stability
df2_bfi$EST_anx1_t2 <- df2_bfi$NE_anx1_t2_R
df2_bfi$EST_anx4_t2 <- df2_bfi$NE_anx4_t2_R
df2_bfi$EST_depr1_t2 <- df2_bfi$NE_depr1_t2_R
df2_bfi$EST_depr2_t2 <- df2_bfi$NE_depr2_t2_R
df2_bfi$EST_emo2_t2 <- df2_bfi$NE_emo2_t2_R
df2_bfi$EST_emo3_t2 <- df2_bfi$NE_emo3_t2_R #18

df2_bfi$EST_anx2_t2 <- recode(df2_bfi$NE_anx2_t2,'1=5;2=4;3=3;4=2;5=1')
df2_bfi$EST_anx3_t2 <- recode(df2_bfi$NE_anx3_t2,'1=5;2=4;3=3;4=2;5=1')
df2_bfi$EST_depr3_t2 <- recode(df2_bfi$NE_depr3_t2, '1=5;2=4;3=3;4=2;5=1')
df2_bfi$EST_depr4_t2 <- recode(df2_bfi$NE_depr4_t2, '1=5;2=4;3=3;4=2;5=1')
df2_bfi$EST_emo1_t2 <- recode(df2_bfi$NE_emo1_t2, '1=5;2=4;3=3;4=2;5=1')
df2_bfi$EST_emo4_t2 <- recode(df2_bfi$NE_emo4_t2, '1=5;2=4;3=3;4=2;5=1') #24

#Extraversion
df2_bfi$EX_ass3_t2 <- recode(df2_bfi$EX_ass3_t2_R, '1=5;2=4;3=3;4=2;5=1')
df2_bfi$EX_ass4_t2 <- recode(df2_bfi$EX_ass4_t2_R, '1=5;2=4;3=3;4=2;5=1')
df2_bfi$EX_so2_t2 <- recode(df2_bfi$EX_so2_t2_R, '1=5;2=4;3=3;4=2;5=1')
df2_bfi$EX_so3_t2 <- recode(df2_bfi$EX_so3_t2_R, '1=5;2=4;3=3;4=2;5=1')
df2_bfi$EX_ener1_t2 <- recode(df2_bfi$EX_ener1_t2_R, '1=5;2=4;3=3;4=2;5=1')
df2_bfi$EX_ener2_t2 <- recode(df2_bfi$EX_ener2_t2_R, '1=5;2=4;3=3;4=2;5=1') # 30

#Agreeableness
df2_bfi$AG_comp2_t2 <- recode(df2_bfi$AG_comp2_t2_R, '1=5;2=4;3=3;4=2;5=1')
df2_bfi$AG_comp4_t2<- recode(df2_bfi$AG_comp4_t2_R, '1=5;2=4;3=3;4=2;5=1')
df2_bfi$AG_tru1_t2 <- recode(df2_bfi$AG_tru1_t2_R, '1=5;2=4;3=3;4=2;5=1')
df2_bfi$AG_tru3_t2 <- recode(df2_bfi$AG_tru3_t2_R, '1=5;2=4;3=3;4=2;5=1')
df2_bfi$AG_resp2_t2 <- recode(df2_bfi$AG_resp2_t2_R, '1=5;2=4;3=3;4=2;5=1')
df2_bfi$AG_resp3_t2 <- recode(df2_bfi$AG_resp3_t2_R, '1=5;2=4;3=3;4=2;5=1') # 36

#Openness
df2_bfi$OPN_aest1_t2 <- recode(df2_bfi$OPN_aest1_t2_R, '1=5;2=4;3=3;4=2;5=1')
df2_bfi$OPN_aest4_t2 <- recode(df2_bfi$OPN_aest4_t2_R, '1=5;2=4;3=3;4=2;5=1')
df2_bfi$OPN_creat2_t2 <- recode(df2_bfi$OPN_creat2_t2_R, '1=5;2=4;3=3;4=2;5=1')
df2_bfi$OPN_creat3_t2 <- recode(df2_bfi$OPN_creat3_t2_R, '1=5;2=4;3=3;4=2;5=1')
df2_bfi$OPN_curi2_t2 <- recode(df2_bfi$OPN_curi2_t2_R, '1=5;2=4;3=3;4=2;5=1')
df2_bfi$OPN_curi4_t2 <- recode(df2_bfi$OPN_curi4_t2_R, '1=5;2=4;3=3;4=2;5=1') #42


#Self esteem
df2_bfi$SE1_t2 <- recode(df2_bfi$SE1_t2_R, '1=5;2=4;3=3;4=2;5=1') #43

#### Time 3
#Conscienciousness
df3_bfi$CSN_org1_t3 <- recode(df3_bfi$CSN_org1_t3_R,'1=5;2=4;3=3;4=2;5=1') #1
df3_bfi$CSN_org4_t3 <- recode(df3_bfi$CSN_org4_t3_R,'1=5;2=4;3=3;4=2;5=1')
df3_bfi$CSN_prod1_t3 <- recode(df3_bfi$CSN_prod1_t3_R,'1=5;2=4;3=3;4=2;5=1')
df3_bfi$CSN_prod2_t3 <- recode(df3_bfi$CSN_prod2_t3_R,'1=5;2=4;3=3;4=2;5=1')
df3_bfi$CSN_resp2_t3 <- recode(df3_bfi$CSN_resp2_t3_R,'1=5;2=4;3=3;4=2;5=1')
df3_bfi$CSN_resp4_t3 <- recode(df3_bfi$CSN_resp4_t3_R,'1=5;2=4;3=3;4=2;5=1') #6


#Neuroticism
df3_bfi$NE_anx1_t3 <- recode(df3_bfi$NE_anx1_t3_R, '1=5;2=4;3=3;4=2;5=1') 
df3_bfi$NE_anx4_t3 <- recode(df3_bfi$NE_anx4_t3_R, '1=5;2=4;3=3;4=2;5=1')
df3_bfi$NE_depr1_t3<- recode(df3_bfi$NE_depr1_t3_R, '1=5;2=4;3=3;4=2;5=1')
df3_bfi$NE_depr2_t3<- recode(df3_bfi$NE_depr2_t3_R, '1=5;2=4;3=3;4=2;5=1')
df3_bfi$NE_emo2_t3 <- recode(df3_bfi$NE_emo2_t3_R, '1=5;2=4;3=3;4=2;5=1')
df3_bfi$NE_emo3_t3 <- recode(df3_bfi$NE_emo3_t3_R, '1=5;2=4;3=3;4=2;5=1') #12

#Emotional stability
df3_bfi$EST_anx1_t3 <- df3_bfi$NE_anx1_t3_R
df3_bfi$EST_anx4_t3 <- df3_bfi$NE_anx4_t3_R
df3_bfi$EST_depr1_t3 <- df3_bfi$NE_depr1_t3_R
df3_bfi$EST_depr2_t3 <- df3_bfi$NE_depr2_t3_R
df3_bfi$EST_emo2_t3 <- df3_bfi$NE_emo2_t3_R
df3_bfi$EST_emo3_t3 <- df3_bfi$NE_emo3_t3_R #18

df3_bfi$EST_anx2_t3 <- recode(df3_bfi$NE_anx2_t3,'1=5;2=4;3=3;4=2;5=1')
df3_bfi$EST_anx3_t3 <- recode(df3_bfi$NE_anx3_t3,'1=5;2=4;3=3;4=2;5=1')
df3_bfi$EST_depr3_t3 <- recode(df3_bfi$NE_depr3_t3, '1=5;2=4;3=3;4=2;5=1')
df3_bfi$EST_depr4_t3 <- recode(df3_bfi$NE_depr4_t3, '1=5;2=4;3=3;4=2;5=1')
df3_bfi$EST_emo1_t3 <- recode(df3_bfi$NE_emo1_t3, '1=5;2=4;3=3;4=2;5=1')
df3_bfi$EST_emo4_t3 <- recode(df3_bfi$NE_emo4_t3, '1=5;2=4;3=3;4=2;5=1') #24

#Extraversion
df3_bfi$EX_ass3_t3 <- recode(df3_bfi$EX_ass3_t3_R, '1=5;2=4;3=3;4=2;5=1')
df3_bfi$EX_ass4_t3 <- recode(df3_bfi$EX_ass4_t3_R, '1=5;2=4;3=3;4=2;5=1')
df3_bfi$EX_so2_t3 <- recode(df3_bfi$EX_so2_t3_R, '1=5;2=4;3=3;4=2;5=1')
df3_bfi$EX_so3_t3 <- recode(df3_bfi$EX_so3_t3_R, '1=5;2=4;3=3;4=2;5=1')
df3_bfi$EX_ener1_t3 <- recode(df3_bfi$EX_ener1_t3_R, '1=5;2=4;3=3;4=2;5=1')
df3_bfi$EX_ener2_t3 <- recode(df3_bfi$EX_ener2_t3_R, '1=5;2=4;3=3;4=2;5=1') # 30

#Agreeableness
df3_bfi$AG_comp2_t3 <- recode(df3_bfi$AG_comp2_t3_R, '1=5;2=4;3=3;4=2;5=1')
df3_bfi$AG_comp4_t3<- recode(df3_bfi$AG_comp4_t3_R, '1=5;2=4;3=3;4=2;5=1')
df3_bfi$AG_tru1_t3 <- recode(df3_bfi$AG_tru1_t3_R, '1=5;2=4;3=3;4=2;5=1')
df3_bfi$AG_tru3_t3 <- recode(df3_bfi$AG_tru3_t3_R, '1=5;2=4;3=3;4=2;5=1')
df3_bfi$AG_resp2_t3 <- recode(df3_bfi$AG_resp2_t3_R, '1=5;2=4;3=3;4=2;5=1')
df3_bfi$AG_resp3_t3 <- recode(df3_bfi$AG_resp3_t3_R, '1=5;2=4;3=3;4=2;5=1') # 36

#Openness
df3_bfi$OPN_aest1_t3 <- recode(df3_bfi$OPN_aest1_t3_R, '1=5;2=4;3=3;4=2;5=1')
df3_bfi$OPN_aest4_t3 <- recode(df3_bfi$OPN_aest4_t3_R, '1=5;2=4;3=3;4=2;5=1')
df3_bfi$OPN_creat2_t3 <- recode(df3_bfi$OPN_creat2_t3_R, '1=5;2=4;3=3;4=2;5=1')
df3_bfi$OPN_creat3_t3 <- recode(df3_bfi$OPN_creat3_t3_R, '1=5;2=4;3=3;4=2;5=1')
df3_bfi$OPN_curi2_t3 <- recode(df3_bfi$OPN_curi2_t3_R, '1=5;2=4;3=3;4=2;5=1')
df3_bfi$OPN_curi4_t3 <- recode(df3_bfi$OPN_curi4_t3_R, '1=5;2=4;3=3;4=2;5=1') #42


#Self esteem
df3_bfi$SE1_t3 <- recode(df3_bfi$SE1_t3_R, '1=5;2=4;3=3;4=2;5=1') #43

### UMS6 ####
df1_ums_narq$M_AFF5_t1 <- recode(df1_ums_narq$M_AFF5_t1_r, '0=5;1=4;2=3;3=2;4=1;5=0')
df1_ums_narq$M_PW6_t1 <- recode(df1_ums_narq$M_PW6_t1_r, '0=5;1=4;2=3;3=2;4=1; 5=0')

head(df1_ums_narq$M_AFF5_t1)
head(df1_ums_narq$M_AFF5_t1_r)
head(df1_ums_narq$M_PW6_t1)
head(df1_ums_narq$M_PW6_t1_r)


### Self-ascribed perfectionism ####
df1_perf$P2_t1 <- recode(df1_perf$P2_t1_R, '1=6;2=5;3=4;4=3;5=2; 6=1')
df1_perf$P3_t1 <- recode(df1_perf$P3_t1_R, '1=6;2=5;3=4;4=3;5=2; 6=1')


## 1G Combine data  ####
### combine t1 ####
df1_test <- full_join(df1_demogr, df1_bessi, by = "personid")
sum(duplicated(df1_test$personid))
#df1_test <- subset(df1_test, subset = (personid != "6m0iIN5Kz_m"))
df1_test <- full_join(df1_test, df1_ums_narq, by = "personid")
sum(duplicated(df1_test$personid))
df1_test <- full_join(df1_test, df1_bfi, by = "personid")
sum(duplicated(df1_test$personid))
df1_test <- full_join(df1_test, df1_perf, by = "personid")
sum(duplicated(df1_test$personid))
df1_test <- full_join(df1_test, df1_swb, by = "personid")
sum(duplicated(df1_test$personid))
#df1_test <- subset(df1_test, subset = !is.na(SE_lead1_t1))
sum(duplicated(df1_test$personid))

df_list_t1 <- list(df1_demogr, df1_bessi, df1_ums_narq, df1_bfi, df1_perf, df1_swb)
df1 <- reduce(df_list_t1, full_join, by = "personid")
#df1 <- subset(df1, subset = (personid != "6m0iIN5Kz_m"))
#df1 <- subset(df1, subset = !is.na(SE_lead1_t1))
all.equal(df1_test, df1)
identical(df1_test, df1)

rm(df1_demogr, df1_bessi, df1_ums_narq, df1_bfi, df1_perf, df1_swb, df1_test)

sum(is.na(df1$participated_t1))
table(df1$participated_t1)
df1$participated_t1 <- ifelse(is.na(df1$participated_t1), 0, df1$participated_t1)
table(df1$participated_t1)

### combine six week data ####
intersect(names(df_cg), names(df_er))
df_group <- bind_rows(df_cg, df_er) 
sum(duplicated(df_group$personid))
intersect(names(df_group), names(df_se))
df_group <- bind_rows(df_group, df_se)
sum(duplicated(df_group$personid))

### combine t2 ####
df2_test <- full_join(df2_bessi, df2_bfi, by = "personid")
sum(duplicated(df2_test$personid))
df2_test <- full_join(df2_test, df2_narq, by = "personid")
sum(duplicated(df2_test$personid))
df2_test <- full_join(df2_test, df2_swb, by = "personid")
sum(duplicated(df2_test$personid))


df_list_t2 <- list(df2_bessi, df2_bfi, df2_narq, df2_swb) #df_train_int, df_top_train
df2 <- reduce(df_list_t2, full_join, by = "personid")

all.equal(df2_test, df2)
identical(df2_test, df2)

rm(df2_bessi, df2_bfi, df2_narq, df2_swb, df2_test) 

sum(is.na(df2$participated_t2))
table(df2$participated_t2)
#df2$participated_t2 <- ifelse(!is.na(df2$SE_lead1_t2), 1, 0)


### combine t3 ####
df3_test <- full_join(df3_bessi, df3_bfi, by = "personid")
sum(duplicated(df3_test$personid))
df3_test <- full_join(df3_test, df3_narq, by = "personid")
sum(duplicated(df3_test$personid))
df3_test <- full_join(df3_test, df3_swb, by = "personid")
sum(duplicated(df3_test$personid))

df_list_t3 <- list(df3_bessi, df3_bfi, df3_narq, df3_swb)
df3 <- reduce(df_list_t3, full_join, by = "personid")

all.equal(df3_test, df3)
identical(df3_test, df3)

rm(df3_bessi, df3_bfi, df3_narq, df3_swb,df3_test)

df3$participated_t3 <- ifelse(!is.na(df3$SE_lead1_t3), 1, 0)

## 1H Instructed items: Attention check ####
### We excluded data within a time point if the attention check was failed (instructed item)
### Time 2 ####

round(prop.table(table(df2$BESSI_check1_t2))*100, 2) # 2 is correct
round(prop.table(table(df2$BESSI_check2_t2))*100, 2) # 1 is correct
sum(is.na(df2$BESSI_check2_t2))

## Please note that the item "BESSI_check1_t2" may have confused participants, because if they answered it correctly, the item "BESSI_check2_t2" appeared.
## For this reason, we ignore "BESSI_check1_t2" and instead use the item "validity1_t2" as an attention check.
## Also note that "BESSI_check1_t2" was removed on 2025-04-10 and replaced by "BESSI_check0_t2", similar to T1. 
## Consequently, there are missing data for "BESSI_check1_t2".

round(prop.table(table(df2$BESSI_check0_t2))*100, 2)

round(prop.table(table(df2$validity1_t2))*100, 2) # answer category 5 is correct 

df2 <- df2 %>%
  mutate(
    across(
      -c(personid, participated_t2),
      ~ replace(.x, validity1_t2 %in% c(1, 2, 3, 4), NA)
    )
  )

sum(is.na(df2$validity1_t2))

## Note that some participants did not complete the BESSI and subsequent questionnaires at T2. 
## We decided to retain these data even though it is unclear whether the attention check would have been answered correctly.

### Time 3 ####

round(prop.table(table(df3$BESSI_check1_t3))*100, 2) # 2 is correct
round(prop.table(table(df3$BESSI_check2_t3))*100, 2) # 1 is correct
sum(is.na(df3$BESSI_check2_t3))

## Please note that the item "BESSI_check1_t3" could have confused the participants, because if they answered correctly, the item "BESSI_check2_t3" appeared.
## Please note that "BESSI_check1_t3" was replaced by an item with same name as well as the BESSI_check2_t3 (identical to the items at T1); i.e., the missings are by design

round(prop.table(table(df3$validity1_t3))*100, 2) # answer category 5 is correct 
df3 <- df3 %>%
  mutate(
    across(
      -c(personid, participated_t3),
      ~ replace(.x, validity1_t3 %in% c(1, 2, 3, 4), NA)
    )
  )

sum(is.na(df3$validity1_t3))

### Time 1 #### 

round(prop.table(table(df1$BESSI_check1))*100, 2) # 2 is correct

round(prop.table(table(df1$validity_check1))*100, 2) # answer category 5 is correct 
sum(is.na(df1$validity_check1))

round(prop.table(table(df1$validity_check2))*100, 2) # answer category 3 is correct 
sum(is.na(df1$validity_check2))

df1 <- df1 %>%
  mutate(
    across(
      -c(personid, sex, age, state, marital, relation_status, relation_cohab, edu, status, study_discipline, participated_t1),
      ~ replace(.x, validity_check1 %in% c(1, 2, 3, 4), NA)
    )
  )

df1 <- df1 %>%
  mutate(
    across(
      -c(personid, sex, age,  state, marital, relation_status, relation_cohab, edu, status, study_discipline, participated_t1),
      ~ replace(.x, validity_check2 %in% c(1, 2, 4, 5), NA)
    )
  )

sum(is.na(df1$participated_t1))
table(df1$participated_t1)
sum(is.na(df1$LS_t1))

## 1I Last problematic data ####

df <- subset(df, subset = (personid != c("RAhNSR4HS_m"))) # , "n1tNe8paY_m"

#df_group <- subset(df_group, !(personid %in% c(""))) 
#df1 <- subset(df1, subset = (personid != c("")))
#df2 <- subset(df2, subset = (personid != c("")))
#df3 <- subset(df3, !(personid %in% c("")))
#df <- subset(df, !(personid %in% c("")))


### data for students ####
#sum(is.na(df$group_selection))

#df_prep <- full_join(df1, df, by = "personid")
#sum(duplicated(df_prep$personid))
#df_prep <- full_join(df_prep, df_top_train, by = "personid")

#df_kazemi <- df_prep %>% select(c(1:12,
#                                  created_bfi_t1, ended_bfi_t1,
#                              EX_so1_t1, EX_so2_t1, EX_so3_t1, EX_so4_t1,
#                              EX_ass1_t1, EX_ass2_t1, EX_ass3_t1, EX_ass4_t1,
#                              EX_ener1_t1, EX_ener2_t1, EX_ener3_t1, EX_ener4_t1,
#                              SEF1_t1, SEF2_t1, SEF3_t1, created_group, ended_group,
#                              group_selection, other_skill, ER_level_t1, SE_level_t1,
#                              ER_motivation_t1, SE_motivation_t1, 
#                              created_ig_t2, ended_ig_t2, ER_level_t2, SE_level_t2))


#sum(!is.na(df_kazemi$SEF3_t1)) #358
#sum(!is.na(df_kazemi$group_selection)) #493
#sum(!is.na(df_kazemi$ER_motivation_t1)) #228
#sum(!is.na(df_kazemi$SE_motivation_t1)) #246
#sum(!is.na(df_kazemi$ER_level_t2)) #104
#sum(!is.na(df_kazemi$SE_level_t2)) #79

#save(df_kazemi, file="data/data_kazemi.Rda")



#df_prep <- full_join(df_prep, df2, by = "personid")

#df_ochs <- df_prep %>% select(c(1:12,
#                                created_bfi_t1, ended_bfi_t1,
#                                EX_so1_t1, EX_so2_t1, EX_so3_t1, EX_so4_t1,
#                                EX_ass1_t1, EX_ass2_t1, EX_ass3_t1, EX_ass4_t1,
#                                EX_ener1_t1, EX_ener2_t1, EX_ener3_t1, EX_ener4_t1,
#                                created_swb_t1, ended_swb_t1,
#                                PA1_t1, PA2_t1, PA3_t1, PA4_t1, PA5_t1, PA6_t1,
#                                NA1_t1, NA2_t1, NA3_t1, NA4_t1, NA5_t1, NA6_t1,
#                                REL1_t1, REL2_t1, REL3_t1, LS_t1,
#                                created_swb_t2, ended_swb_t2,
#                                PA1_t2, PA2_t2, PA3_t2, PA4_t2, PA5_t2, PA6_t2,
#                                NA1_t2, NA2_t2, NA3_t2, NA4_t2, NA5_t2, NA6_t2,
#                                REL1_t2, REL2_t2, REL3_t2, LS_t2,
#                                created_group, ended_group, group_selection, group))
  
#sum(!is.na(df_ochs$LS_t1)) #525
#sum(!is.na(df_ochs$LS_t2)) #255

#save(df_ochs, file="data/data_ochs.Rda")

#rm(df_kazemi, df_prep, df_ochs)


df2_test <- full_join(df2, df_top_train, by = "personid")
sum(duplicated(df2_test$personid))
df2_test <- full_join(df2_test, df_train_int, by = "personid")
sum(duplicated(df2_test$personid))

df2_test$ER_level_t2 <- ifelse(is.na(df2_test$ER_level_t2.x), df2_test$ER_level_t2.y, df2_test$ER_level_t2.x)
df2_test$SE_level_t2 <- ifelse(is.na(df2_test$SE_level_t2.x), df2_test$SE_level_t2.y, df2_test$SE_level_t2.x)

df_list_t2 <- list(df2, df_top_train, df_train_int) 
df2 <- reduce(df_list_t2, full_join, by = "personid")
df2$ER_level_t2 <- ifelse(is.na(df2$ER_level_t2.x), df2$ER_level_t2.y, df2$ER_level_t2.x)
df2$SE_level_t2 <- ifelse(is.na(df2$SE_level_t2.x), df2$SE_level_t2.y, df2$SE_level_t2.x)

all.equal(df2_test, df2)
identical(df2_test, df2)

df2 <- subset(df2, select = -c(ER_level_t2.x, ER_level_t2.y, SE_level_t2.x, SE_level_t2.y))


df2 <- df2 %>%
  relocate(c(participated_t2), .after = SE_level_t2)
rm(df2_test)

# 2 Internal consistency + mean scores ####
## T1 BESSI ####
### Self-Management skill facets ####
df1$SM_TIME1 <- rowMeans(subset(df1, select = c(SM_time1_t1, SM_time2_t1, SM_time3_t1, SM_time4_t1, SM_time5_t1, SM_time6_t1)), na.rm = T)
df1$SM_CONS1 <- rowMeans(subset(df1, select = c(SM_cons1_t1, SM_cons2_t1, SM_cons3_t1, SM_cons4_t1, SM_cons5_t1, SM_cons6_t1)), na.rm = T)
df1$SM_ENER1 <- rowMeans(subset(df1, select = c(SM_ener1_t1, SM_ener2_t1, SM_ener3_t1, SM_ener4_t1, SM_ener5_t1, SM_ener6_t1)), na.rm = T)
df1$SM_ORGA1 <- rowMeans(subset(df1, select = c(SM_orga1_t1, SM_orga2_t1, SM_orga3_t1, SM_orga4_t1, SM_orga5_t1, SM_orga6_t1)), na.rm = T)
df1$SM_TAFO1 <- rowMeans(subset(df1, select = c(SM_tafo1_t1, SM_tafo2_t1, SM_tafo3_t1, SM_tafo4_t1, SM_tafo5_t1, SM_tafo6_t1)), na.rm = T)
df1$SM_DETA1 <- rowMeans(subset(df1, select = c(SM_deta1_t1, SM_deta2_t1, SM_deta3_t1, SM_deta4_t1, SM_deta5_t1, SM_deta6_t1)), na.rm = T)
df1$SM_RULE1 <- rowMeans(subset(df1, select = c(SM_rule1_t1, SM_rule2_t1, SM_rule3_t1, SM_rule4_t1, SM_rule5_t1, SM_rule6_t1)), na.rm = T)
df1$SM_RESP1 <- rowMeans(subset(df1, select = c(SM_resp1_t1, SM_resp2_t1, SM_resp3_t1, SM_resp4_t1, SM_resp5_t1, SM_resp6_t1)), na.rm = T)
df1$SM_GOAL1 <- rowMeans(subset(df1, select = c(SM_goal1_t1, SM_goal2_t1, SM_goal3_t1, SM_goal4_t1, SM_goal5_t1, SM_goal6_t1)), na.rm = T)
df1$SM_DECI1 <- rowMeans(subset(df1, select = c(SM_deci1_t1, SM_deci2_t1, SM_deci3_t1, SM_deci4_t1, SM_deci5_t1, SM_deci6_t1)), na.rm = T)
df1$SM_INDE1 <- rowMeans(subset(df1, select = c(SM_inde1_t1, SM_inde2_t1, SM_inde3_t1, SM_inde4_t1, SM_inde5_t1, SM_inde6_t1)), na.rm = T)

psych::alpha(subset(df1, select = c(SM_TIME1, SM_CONS1, SM_ENER1, SM_ORGA1, SM_TAFO1, SM_DETA1, SM_RULE1, SM_RESP1, SM_GOAL1, SM_DECI1, SM_INDE1)), check.keys = T)
psych::alpha(subset(df1, select = c(SM_time1_t1, SM_time2_t1, SM_time3_t1, SM_time4_t1, SM_time5_t1, SM_time6_t1)), check.keys = T)
psych::alpha(subset(df1, select = c(SM_cons1_t1, SM_cons2_t1, SM_cons3_t1, SM_cons4_t1, SM_cons5_t1, SM_cons6_t1)), check.keys = T)
psych::alpha(subset(df1, select = c(SM_ener1_t1, SM_ener2_t1, SM_ener3_t1, SM_ener4_t1, SM_ener5_t1, SM_ener6_t1)), check.keys = T)
psych::alpha(subset(df1, select = c(SM_orga1_t1, SM_orga2_t1, SM_orga3_t1, SM_orga4_t1, SM_orga5_t1, SM_orga6_t1)), check.keys = T)
psych::alpha(subset(df1, select = c(SM_tafo1_t1, SM_tafo2_t1, SM_tafo3_t1, SM_tafo4_t1, SM_tafo5_t1, SM_tafo6_t1)), check.keys = T)
psych::alpha(subset(df1, select = c(SM_deta1_t1, SM_deta2_t1, SM_deta3_t1, SM_deta4_t1, SM_deta5_t1, SM_deta6_t1)), check.keys = T)
psych::alpha(subset(df1, select = c(SM_rule1_t1, SM_rule2_t1, SM_rule3_t1, SM_rule4_t1, SM_rule5_t1, SM_rule6_t1)), check.keys = T)
psych::alpha(subset(df1, select = c(SM_resp1_t1, SM_resp2_t1, SM_resp3_t1, SM_resp4_t1, SM_resp5_t1, SM_resp6_t1)), check.keys = T)
psych::alpha(subset(df1, select = c(SM_goal1_t1, SM_goal2_t1, SM_goal3_t1, SM_goal4_t1, SM_goal5_t1, SM_goal6_t1)), check.keys = T)
psych::alpha(subset(df1, select = c(SM_deci1_t1, SM_deci2_t1, SM_deci3_t1, SM_deci4_t1, SM_deci5_t1, SM_deci6_t1)), check.keys = T)
psych::alpha(subset(df1, select = c(SM_inde1_t1, SM_inde2_t1, SM_inde3_t1, SM_inde4_t1, SM_inde5_t1, SM_inde6_t1)), check.keys = T)


### Social Engagement skill facets ####
df1$SE_CONV1 <- rowMeans(subset(df1, select = c(SE_conv1_t1, SE_conv2_t1, SE_conv3_t1, SE_conv4_t1, SE_conv5_t1, SE_conv6_t1)), na.rm = T)
df1$SE_LEAD1 <- rowMeans(subset(df1, select = c(SE_lead1_t1, SE_lead2_t1, SE_lead3_t1, SE_lead4_t1, SE_lead5_t1, SE_lead6_t1)), na.rm = T)
df1$SE_PERS1 <- rowMeans(subset(df1, select = c(SE_pers1_t1, SE_pers2_t1, SE_pers3_t1, SE_pers4_t1, SE_pers5_t1, SE_pers6_t1)), na.rm = T)
df1$SE_EXPR1 <- rowMeans(subset(df1, select = c(SE_expr1_t1, SE_expr2_t1, SE_expr3_t1, SE_expr4_t1, SE_expr5_t1, SE_expr6_t1)), na.rm = T)

psych::alpha(subset(df1, select = c(SE_CONV1, SE_LEAD1, SE_PERS1, SE_EXPR1)), check.keys = T)
psych::alpha(subset(df1, select = c(SE_conv1_t1, SE_conv2_t1, SE_conv3_t1, SE_conv4_t1, SE_conv5_t1, SE_conv6_t1)), check.keys = T)
psych::alpha(subset(df1, select = c(SE_lead1_t1, SE_lead2_t1, SE_lead3_t1, SE_lead4_t1, SE_lead5_t1, SE_lead6_t1)), check.keys = T)
psych::alpha(subset(df1, select = c(SE_pers1_t1, SE_pers2_t1, SE_pers3_t1, SE_pers4_t1, SE_pers5_t1, SE_pers6_t1)), check.keys = T)
psych::alpha(subset(df1, select = c(SE_expr1_t1, SE_expr2_t1, SE_expr3_t1, SE_expr4_t1, SE_expr5_t1, SE_expr6_t1)), check.keys = T)



### Cooperation skill facets ####
df1$CO_EMPA1 <- rowMeans(subset(df1, select = c(CO_empa1_t1, CO_empa2_t1, CO_empa3_t1, CO_empa4_t1, CO_empa5_t1, CO_empa6_t1)), na.rm = T)
df1$CO_TRU1 <- rowMeans(subset(df1, select = c(CO_tru1_t1, CO_tru2_t1, CO_tru3_t1, CO_tru4_t1, CO_tru5_t1, CO_tru6_t1)), na.rm = T)
df1$CO_SOHA1 <- rowMeans(subset(df1, select = c(CO_soha1_t1, CO_soha2_t1, CO_soha3_t1, CO_soha4_t1, CO_soha5_t1, CO_soha6_t1)), na.rm = T)
df1$CO_INTE1 <- rowMeans(subset(df1, select = c(CO_inte1_t1, CO_inte2_t1, CO_inte3_t1, CO_inte4_t1, CO_inte5_t1, CO_inte6_t1)), na.rm = T)
df1$CO_TEAM1 <- rowMeans(subset(df1, select = c(CO_team1_t1, CO_team2_t1, CO_team3_t1, CO_team4_t1, CO_team5_t1, CO_team6_t1)), na.rm = T)

psych::alpha(subset(df1, select = c(CO_EMPA1, CO_TRU1, CO_SOHA1, CO_INTE1, CO_TEAM1)), check.keys = T)
psych::alpha(subset(df1, select = c(CO_empa1_t1, CO_empa2_t1, CO_empa3_t1, CO_empa4_t1, CO_empa5_t1, CO_empa6_t1)), check.keys = T)
psych::alpha(subset(df1, select = c(CO_tru1_t1, CO_tru2_t1, CO_tru3_t1, CO_tru4_t1, CO_tru5_t1, CO_tru6_t1)), check.keys = T)
psych::alpha(subset(df1, select = c(CO_soha1_t1, CO_soha2_t1, CO_soha3_t1, CO_soha4_t1, CO_soha5_t1, CO_soha6_t1)), check.keys = T)
psych::alpha(subset(df1, select = c(CO_inte1_t1, CO_inte2_t1, CO_inte3_t1, CO_inte4_t1, CO_inte5_t1, CO_inte6_t1)), check.keys = T)
psych::alpha(subset(df1, select = c(CO_team1_t1, CO_team2_t1, CO_team3_t1, CO_team4_t1, CO_team5_t1, CO_team6_t1)), check.keys = T)


### Emotional resilience skill facets ####
df1$ER_STRE1 <- rowMeans(subset(df1, select = c(ER_stre1_t1, ER_stre2_t1, ER_stre3_t1, ER_stre4_t1, ER_stre5_t1, ER_stre6_t1)), na.rm = T)
df1$ER_OPTI1 <- rowMeans(subset(df1, select = c(ER_opti1_t1, ER_opti2_t1, ER_opti3_t1, ER_opti4_t1, ER_opti5_t1, ER_opti6_t1)), na.rm = T)
df1$ER_ANGM1 <- rowMeans(subset(df1, select = c(ER_angm1_t1, ER_angm2_t1, ER_angm3_t1, ER_angm4_t1, ER_angm5_t1, ER_angm6_t1)), na.rm = T)
df1$ER_CONF1 <- rowMeans(subset(df1, select = c(ER_conf1_t1, ER_conf2_t1, ER_conf3_t1, ER_conf4_t1, ER_conf5_t1, ER_conf6_t1)), na.rm = T)
df1$ER_IMPU1 <- rowMeans(subset(df1, select = c(ER_impu1_t1, ER_impu2_t1, ER_impu3_t1, ER_impu4_t1, ER_impu5_t1, ER_impu6_t1)), na.rm = T)

psych::alpha(subset(df1, select = c(ER_STRE1, ER_OPTI1, ER_ANGM1, ER_CONF1, ER_IMPU1)), check.keys = T)
psych::alpha(subset(df1, select = c(ER_stre1_t1, ER_stre2_t1, ER_stre3_t1, ER_stre4_t1, ER_stre5_t1, ER_stre6_t1)), check.keys = T)
psych::alpha(subset(df1, select = c(ER_opti1_t1, ER_opti2_t1, ER_opti3_t1, ER_opti4_t1, ER_opti5_t1, ER_opti6_t1)), check.keys = T)
psych::alpha(subset(df1, select = c(ER_angm1_t1, ER_angm2_t1, ER_angm3_t1, ER_angm4_t1, ER_angm5_t1, ER_angm6_t1)), check.keys = T)
psych::alpha(subset(df1, select = c(ER_conf1_t1, ER_conf2_t1, ER_conf3_t1, ER_conf4_t1, ER_conf5_t1, ER_conf6_t1)), check.keys = T)
psych::alpha(subset(df1, select = c(ER_impu1_t1, ER_impu2_t1, ER_impu3_t1, ER_impu4_t1, ER_impu5_t1, ER_impu6_t1)), check.keys = T)


### Innovation skill facets ####
df1$IN_CURI1 <- rowMeans(subset(df1, select = c(IN_curi1_t1, IN_curi2_t1, IN_curi3_t1, IN_curi4_t1, IN_curi5_t1, IN_curi6_t1)), na.rm = T)
df1$IN_CREA1 <- rowMeans(subset(df1, select = c(IN_crea1_t1, IN_crea2_t1, IN_crea3_t1, IN_crea4_t1, IN_crea5_t1, IN_crea6_t1)), na.rm = T)
df1$IN_INFO1 <- rowMeans(subset(df1, select = c(IN_info1_t1, IN_info2_t1, IN_info3_t1, IN_info4_t1, IN_info5_t1, IN_info6_t1)), na.rm = T)
df1$IN_CULT1 <- rowMeans(subset(df1, select = c(IN_cult1_t1, IN_cult2_t1, IN_cult3_t1, IN_cult4_t1, IN_cult5_t1, IN_cult6_t1)), na.rm = T)
df1$IN_ART1 <- rowMeans(subset(df1, select = c(IN_art1_t1, IN_art2_t1, IN_art3_t1, IN_art4_t1, IN_art5_t1, IN_art6_t1)), na.rm = T)

psych::alpha(subset(df1, select = c(IN_CURI1, IN_CREA1, IN_INFO1, IN_CULT1, IN_ART1)), check.keys = T)
psych::alpha(subset(df1, select = c(IN_curi1_t1, IN_curi2_t1, IN_curi3_t1, IN_curi4_t1, IN_curi5_t1, IN_curi6_t1)), check.keys = T)
psych::alpha(subset(df1, select = c(IN_crea1_t1, IN_crea2_t1, IN_crea3_t1, IN_crea4_t1, IN_crea5_t1, IN_crea6_t1)), check.keys = T)
psych::alpha(subset(df1, select = c(IN_info1_t1, IN_info2_t1, IN_info3_t1, IN_info4_t1, IN_info5_t1, IN_info6_t1)), check.keys = T)
psych::alpha(subset(df1, select = c(IN_cult1_t1, IN_cult2_t1, IN_cult3_t1, IN_cult4_t1, IN_cult5_t1, IN_cult6_t1)), check.keys = T)
psych::alpha(subset(df1, select = c(IN_art1_t1, IN_art2_t1, IN_art3_t1, IN_art4_t1, IN_art5_t1, IN_art6_t1)), check.keys = T)

### Compound skills ####
psych::alpha(subset(df1, select = c(refl1_t1, refl2_t1, refl3_t1, refl4_t1, refl5_t1, refl6_t1)), check.keys = T)
psych::alpha(subset(df1, select = c(adap1_t1, adap2_t1, adap3_t1, adap4_t1, adap5_t1, adap6_t1)), check.keys = T)

df1$REFL1 <- rowMeans(subset(df1, select = c(refl1_t1, refl2_t1, refl3_t1, refl4_t1, refl5_t1, refl6_t1)), na.rm = T)
df1$ADAP1 <- rowMeans(subset(df1, select = c(adap1_t1, adap2_t1, adap3_t1, adap4_t1, adap5_t1, adap6_t1)), na.rm = T)

### Domains ####
df1$SMD1 <- rowMeans(subset(df1, select = c(SM_TIME1, SM_CONS1, SM_ENER1, SM_ORGA1, SM_TAFO1, SM_DETA1, SM_RULE1, SM_RESP1, SM_GOAL1, SM_DECI1, SM_INDE1)), na.rm = T)
df1$SED1 <- rowMeans(subset(df1, select = c(SE_CONV1, SE_LEAD1, SE_PERS1, SE_EXPR1)), na.rm = T)
df1$COD1 <- rowMeans(subset(df1, select = c(CO_EMPA1, CO_TRU1, CO_SOHA1, CO_INTE1, CO_TEAM1)), na.rm = T)
df1$ERD1 <- rowMeans(subset(df1, select = c(ER_STRE1, ER_OPTI1, ER_ANGM1, ER_CONF1, ER_IMPU1)), na.rm = T)
df1$IND1 <- rowMeans(subset(df1, select = c(IN_CURI1, IN_CREA1, IN_INFO1, IN_CULT1, IN_ART1)), na.rm = T)

## T2 BESSI ####
### Self-Management skill facets ####
df2$SM_TIME2 <- rowMeans(subset(df2, select = c(SM_time1_t2, SM_time2_t2, SM_time3_t2, SM_time4_t2, SM_time5_t2, SM_time6_t2)), na.rm = T)
df2$SM_CONS2 <- rowMeans(subset(df2, select = c(SM_cons1_t2, SM_cons2_t2, SM_cons3_t2, SM_cons4_t2, SM_cons5_t2, SM_cons6_t2)), na.rm = T)
df2$SM_ENER2 <- rowMeans(subset(df2, select = c(SM_ener1_t2, SM_ener2_t2, SM_ener3_t2, SM_ener4_t2, SM_ener5_t2, SM_ener6_t2)), na.rm = T)
df2$SM_ORGA2 <- rowMeans(subset(df2, select = c(SM_orga1_t2, SM_orga2_t2, SM_orga3_t2, SM_orga4_t2, SM_orga5_t2, SM_orga6_t2)), na.rm = T)
df2$SM_TAFO2 <- rowMeans(subset(df2, select = c(SM_tafo1_t2, SM_tafo2_t2, SM_tafo3_t2, SM_tafo4_t2, SM_tafo5_t2, SM_tafo6_t2)), na.rm = T)
df2$SM_DETA2 <- rowMeans(subset(df2, select = c(SM_deta1_t2, SM_deta2_t2, SM_deta3_t2, SM_deta4_t2, SM_deta5_t2, SM_deta6_t2)), na.rm = T)
df2$SM_RULE2 <- rowMeans(subset(df2, select = c(SM_rule1_t2, SM_rule2_t2, SM_rule3_t2, SM_rule4_t2, SM_rule5_t2, SM_rule6_t2)), na.rm = T)
df2$SM_RESP2 <- rowMeans(subset(df2, select = c(SM_resp1_t2, SM_resp2_t2, SM_resp3_t2, SM_resp4_t2, SM_resp5_t2, SM_resp6_t2)), na.rm = T)
df2$SM_GOAL2 <- rowMeans(subset(df2, select = c(SM_goal1_t2, SM_goal2_t2, SM_goal3_t2, SM_goal4_t2, SM_goal5_t2, SM_goal6_t2)), na.rm = T)
df2$SM_DECI2 <- rowMeans(subset(df2, select = c(SM_deci1_t2, SM_deci2_t2, SM_deci3_t2, SM_deci4_t2, SM_deci5_t2, SM_deci6_t2)), na.rm = T)
df2$SM_INDE2 <- rowMeans(subset(df2, select = c(SM_inde1_t2, SM_inde2_t2, SM_inde3_t2, SM_inde4_t2, SM_inde5_t2, SM_inde6_t2)), na.rm = T)

psych::alpha(subset(df2, select = c(SM_TIME2, SM_CONS2, SM_ENER2, SM_ORGA2, SM_TAFO2, SM_DETA2, SM_RULE2, SM_RESP2, SM_GOAL2, SM_DECI2, SM_INDE2)), check.keys = T)
psych::alpha(subset(df2, select = c(SM_time1_t2, SM_time2_t2, SM_time3_t2, SM_time4_t2, SM_time5_t2, SM_time6_t2)), check.keys = T)
psych::alpha(subset(df2, select = c(SM_cons1_t2, SM_cons2_t2, SM_cons3_t2, SM_cons4_t2, SM_cons5_t2, SM_cons6_t2)), check.keys = T)
psych::alpha(subset(df2, select = c(SM_ener1_t2, SM_ener2_t2, SM_ener3_t2, SM_ener4_t2, SM_ener5_t2, SM_ener6_t2)), check.keys = T)
psych::alpha(subset(df2, select = c(SM_orga1_t2, SM_orga2_t2, SM_orga3_t2, SM_orga4_t2, SM_orga5_t2, SM_orga6_t2)), check.keys = T)
psych::alpha(subset(df2, select = c(SM_tafo1_t2, SM_tafo2_t2, SM_tafo3_t2, SM_tafo4_t2, SM_tafo5_t2, SM_tafo6_t2)), check.keys = T)
psych::alpha(subset(df2, select = c(SM_deta1_t2, SM_deta2_t2, SM_deta3_t2, SM_deta4_t2, SM_deta5_t2, SM_deta6_t2)), check.keys = T)
psych::alpha(subset(df2, select = c(SM_rule1_t2, SM_rule2_t2, SM_rule3_t2, SM_rule4_t2, SM_rule5_t2, SM_rule6_t2)), check.keys = T)
psych::alpha(subset(df2, select = c(SM_resp1_t2, SM_resp2_t2, SM_resp3_t2, SM_resp4_t2, SM_resp5_t2, SM_resp6_t2)), check.keys = T)
psych::alpha(subset(df2, select = c(SM_goal1_t2, SM_goal2_t2, SM_goal3_t2, SM_goal4_t2, SM_goal5_t2, SM_goal6_t2)), check.keys = T)
psych::alpha(subset(df2, select = c(SM_deci1_t2, SM_deci2_t2, SM_deci3_t2, SM_deci4_t2, SM_deci5_t2, SM_deci6_t2)), check.keys = T)
psych::alpha(subset(df2, select = c(SM_inde1_t2, SM_inde2_t2, SM_inde3_t2, SM_inde4_t2, SM_inde5_t2, SM_inde6_t2)), check.keys = T)


### Social Engagement skill facets ####
df2$SE_CONV2 <- rowMeans(subset(df2, select = c(SE_conv1_t2, SE_conv2_t2, SE_conv3_t2, SE_conv4_t2, SE_conv5_t2, SE_conv6_t2)), na.rm = T)
df2$SE_LEAD2 <- rowMeans(subset(df2, select = c(SE_lead1_t2, SE_lead2_t2, SE_lead3_t2, SE_lead4_t2, SE_lead5_t2, SE_lead6_t2)), na.rm = T)
df2$SE_PERS2 <- rowMeans(subset(df2, select = c(SE_pers1_t2, SE_pers2_t2, SE_pers3_t2, SE_pers4_t2, SE_pers5_t2, SE_pers6_t2)), na.rm = T)
df2$SE_EXPR2 <- rowMeans(subset(df2, select = c(SE_expr1_t2, SE_expr2_t2, SE_expr3_t2, SE_expr4_t2, SE_expr5_t2, SE_expr6_t2)), na.rm = T)

psych::alpha(subset(df2, select = c(SE_CONV2, SE_LEAD2, SE_PERS2, SE_EXPR2)), check.keys = T)
psych::alpha(subset(df2, select = c(SE_conv1_t2, SE_conv2_t2, SE_conv3_t2, SE_conv4_t2, SE_conv5_t2, SE_conv6_t2)), check.keys = T)
psych::alpha(subset(df2, select = c(SE_lead1_t2, SE_lead2_t2, SE_lead3_t2, SE_lead4_t2, SE_lead5_t2, SE_lead6_t2)), check.keys = T)
psych::alpha(subset(df2, select = c(SE_pers1_t2, SE_pers2_t2, SE_pers3_t2, SE_pers4_t2, SE_pers5_t2, SE_pers6_t2)), check.keys = T)
psych::alpha(subset(df2, select = c(SE_expr1_t2, SE_expr2_t2, SE_expr3_t2, SE_expr4_t2, SE_expr5_t2, SE_expr6_t2)), check.keys = T)


### Cooperation skill facets ####
df2$CO_EMPA2 <- rowMeans(subset(df2, select = c(CO_empa1_t2, CO_empa2_t2, CO_empa3_t2, CO_empa4_t2, CO_empa5_t2, CO_empa6_t2)), na.rm = T)
df2$CO_TRU2 <- rowMeans(subset(df2, select = c(CO_tru1_t2, CO_tru2_t2, CO_tru3_t2, CO_tru4_t2, CO_tru5_t2, CO_tru6_t2)), na.rm = T)
df2$CO_SOHA2 <- rowMeans(subset(df2, select = c(CO_soha1_t2, CO_soha2_t2, CO_soha3_t2, CO_soha4_t2, CO_soha5_t2, CO_soha6_t2)), na.rm = T)
df2$CO_INTE2 <- rowMeans(subset(df2, select = c(CO_inte1_t2, CO_inte2_t2, CO_inte3_t2, CO_inte4_t2, CO_inte5_t2, CO_inte6_t2)), na.rm = T)
df2$CO_TEAM2 <- rowMeans(subset(df2, select = c(CO_team1_t2, CO_team2_t2, CO_team3_t2, CO_team4_t2, CO_team5_t2, CO_team6_t2)), na.rm = T)

psych::alpha(subset(df2, select = c(CO_EMPA2, CO_TRU2, CO_SOHA2, CO_INTE2, CO_TEAM2)), check.keys = T)
psych::alpha(subset(df2, select = c(CO_empa1_t2, CO_empa2_t2, CO_empa3_t2, CO_empa4_t2, CO_empa5_t2, CO_empa6_t2)), check.keys = T)
psych::alpha(subset(df2, select = c(CO_tru1_t2, CO_tru2_t2, CO_tru3_t2, CO_tru4_t2, CO_tru5_t2, CO_tru6_t2)), check.keys = T)
psych::alpha(subset(df2, select = c(CO_soha1_t2, CO_soha2_t2, CO_soha3_t2, CO_soha4_t2, CO_soha5_t2, CO_soha6_t2)), check.keys = T)
psych::alpha(subset(df2, select = c(CO_inte1_t2, CO_inte2_t2, CO_inte3_t2, CO_inte4_t2, CO_inte5_t2, CO_inte6_t2)), check.keys = T)
psych::alpha(subset(df2, select = c(CO_team1_t2, CO_team2_t2, CO_team3_t2, CO_team4_t2, CO_team5_t2, CO_team6_t2)), check.keys = T)


### Emotional resilience skill facets ####
df2$ER_STRE2 <- rowMeans(subset(df2, select = c(ER_stre1_t2, ER_stre2_t2, ER_stre3_t2, ER_stre4_t2, ER_stre5_t2, ER_stre6_t2)), na.rm = T)
df2$ER_OPTI2 <- rowMeans(subset(df2, select = c(ER_opti1_t2, ER_opti2_t2, ER_opti3_t2, ER_opti4_t2, ER_opti5_t2, ER_opti6_t2)), na.rm = T)
df2$ER_ANGM2 <- rowMeans(subset(df2, select = c(ER_angm1_t2, ER_angm2_t2, ER_angm3_t2, ER_angm4_t2, ER_angm5_t2, ER_angm6_t2)), na.rm = T)
df2$ER_CONF2 <- rowMeans(subset(df2, select = c(ER_conf1_t2, ER_conf2_t2, ER_conf3_t2, ER_conf4_t2, ER_conf5_t2, ER_conf6_t2)), na.rm = T)
df2$ER_IMPU2 <- rowMeans(subset(df2, select = c(ER_impu1_t2, ER_impu2_t2, ER_impu3_t2, ER_impu4_t2, ER_impu5_t2, ER_impu6_t2)), na.rm = T)

psych::alpha(subset(df2, select = c(ER_STRE2, ER_OPTI2, ER_ANGM2, ER_CONF2, ER_IMPU2)), check.keys = T)
psych::alpha(subset(df2, select = c(ER_stre1_t2, ER_stre2_t2, ER_stre3_t2, ER_stre4_t2, ER_stre5_t2, ER_stre6_t2)), check.keys = T)
psych::alpha(subset(df2, select = c(ER_opti1_t2, ER_opti2_t2, ER_opti3_t2, ER_opti4_t2, ER_opti5_t2, ER_opti6_t2)), check.keys = T)
psych::alpha(subset(df2, select = c(ER_angm1_t2, ER_angm2_t2, ER_angm3_t2, ER_angm4_t2, ER_angm5_t2, ER_angm6_t2)), check.keys = T)
psych::alpha(subset(df2, select = c(ER_conf1_t2, ER_conf2_t2, ER_conf3_t2, ER_conf4_t2, ER_conf5_t2, ER_conf6_t2)), check.keys = T)
psych::alpha(subset(df2, select = c(ER_impu1_t2, ER_impu2_t2, ER_impu3_t2, ER_impu4_t2, ER_impu5_t2, ER_impu6_t2)), check.keys = T)


### Innovation skill facets ####
df2$IN_CURI2 <- rowMeans(subset(df2, select = c(IN_curi1_t2, IN_curi2_t2, IN_curi3_t2, IN_curi4_t2, IN_curi5_t2, IN_curi6_t2)), na.rm = T)
df2$IN_CREA2 <- rowMeans(subset(df2, select = c(IN_crea1_t2, IN_crea2_t2, IN_crea3_t2, IN_crea4_t2, IN_crea5_t2, IN_crea6_t2)), na.rm = T)
df2$IN_INFO2 <- rowMeans(subset(df2, select = c(IN_info1_t2, IN_info2_t2, IN_info3_t2, IN_info4_t2, IN_info5_t2, IN_info6_t2)), na.rm = T)
df2$IN_CULT2 <- rowMeans(subset(df2, select = c(IN_cult2_t2, IN_cult2_t2, IN_cult3_t2, IN_cult4_t2, IN_cult5_t2, IN_cult6_t2)), na.rm = T)
df2$IN_ART2 <- rowMeans(subset(df2, select = c(IN_art1_t2, IN_art2_t2, IN_art3_t2, IN_art4_t2, IN_art5_t2, IN_art6_t2)), na.rm = T)

psych::alpha(subset(df2, select = c(IN_CURI2, IN_CREA2, IN_INFO2, IN_CULT2, IN_ART2)), check.keys = T)
psych::alpha(subset(df2, select = c(IN_curi1_t2, IN_curi2_t2, IN_curi3_t2, IN_curi4_t2, IN_curi5_t2, IN_curi6_t2)), check.keys = T)
psych::alpha(subset(df2, select = c(IN_crea1_t2, IN_crea2_t2, IN_crea3_t2, IN_crea4_t2, IN_crea5_t2, IN_crea6_t2)), check.keys = T)
psych::alpha(subset(df2, select = c(IN_info1_t2, IN_info2_t2, IN_info3_t2, IN_info4_t2, IN_info5_t2, IN_info6_t2)), check.keys = T)
psych::alpha(subset(df2, select = c(IN_cult1_t2, IN_cult2_t2, IN_cult3_t2, IN_cult4_t2, IN_cult5_t2, IN_cult6_t2)), check.keys = T)
psych::alpha(subset(df2, select = c(IN_art1_t2, IN_art2_t2, IN_art3_t2, IN_art4_t2, IN_art5_t2, IN_art6_t2)), check.keys = T)


### Compound skills ####
psych::alpha(subset(df2, select = c(refl1_t2, refl2_t2, refl3_t2, refl4_t2, refl5_t2, refl6_t2)), check.keys = T)
psych::alpha(subset(df2, select = c(adap1_t2, adap2_t2, adap3_t2, adap4_t2, adap5_t2, adap6_t2)), check.keys = T)

df2$REFL2 <- rowMeans(subset(df2, select = c(refl1_t2, refl2_t2, refl3_t2, refl4_t2, refl5_t2, refl6_t2)), na.rm = T)
df2$ADAP2 <- rowMeans(subset(df2, select = c(adap1_t2, adap2_t2, adap3_t2, adap4_t2, adap5_t2, adap6_t2)), na.rm = T)

### Domains ####
df2$SMD2 <- rowMeans(subset(df2, select = c(SM_TIME2, SM_CONS2, SM_ENER2, SM_ORGA2, SM_TAFO2, SM_DETA2, SM_RULE2, SM_RESP2, SM_GOAL2, SM_DECI2, SM_INDE2)), na.rm = T)
df2$SED2 <- rowMeans(subset(df2, select = c(SE_CONV2, SE_LEAD2, SE_PERS2, SE_EXPR2)), na.rm = T)
df2$COD2 <- rowMeans(subset(df2, select = c(CO_EMPA2, CO_TRU2, CO_SOHA2, CO_INTE2, CO_TEAM2)), na.rm = T)
df2$ERD2 <- rowMeans(subset(df2, select = c(ER_STRE2, ER_OPTI2, ER_ANGM2, ER_CONF2, ER_IMPU2)), na.rm = T)
df2$IND2 <- rowMeans(subset(df2, select = c(IN_CURI2, IN_CREA2, IN_INFO2, IN_CULT2, IN_ART2)), na.rm = T)

## T3 BESSI ####
### Self-Management skill facets ####

df3$SM_TIME3 <- rowMeans(subset(df3, select = c(SM_time1_t3, SM_time2_t3, SM_time3_t3, SM_time4_t3, SM_time5_t3, SM_time6_t3)), na.rm = T)
df3$SM_CONS3 <- rowMeans(subset(df3, select = c(SM_cons1_t3, SM_cons2_t3, SM_cons3_t3, SM_cons4_t3, SM_cons5_t3, SM_cons6_t3)), na.rm = T)
df3$SM_ENER3 <- rowMeans(subset(df3, select = c(SM_ener1_t3, SM_ener2_t3, SM_ener3_t3, SM_ener4_t3, SM_ener5_t3, SM_ener6_t3)), na.rm = T)
df3$SM_ORGA3 <- rowMeans(subset(df3, select = c(SM_orga1_t3, SM_orga2_t3, SM_orga3_t3, SM_orga4_t3, SM_orga5_t3, SM_orga6_t3)), na.rm = T)
df3$SM_TAFO3 <- rowMeans(subset(df3, select = c(SM_tafo1_t3, SM_tafo2_t3, SM_tafo3_t3, SM_tafo4_t3, SM_tafo5_t3, SM_tafo6_t3)), na.rm = T)
df3$SM_DETA3 <- rowMeans(subset(df3, select = c(SM_deta1_t3, SM_deta2_t3, SM_deta3_t3, SM_deta4_t3, SM_deta5_t3, SM_deta6_t3)), na.rm = T)
df3$SM_RULE3 <- rowMeans(subset(df3, select = c(SM_rule1_t3, SM_rule2_t3, SM_rule3_t3, SM_rule4_t3, SM_rule5_t3, SM_rule6_t3)), na.rm = T)
df3$SM_RESP3 <- rowMeans(subset(df3, select = c(SM_resp1_t3, SM_resp2_t3, SM_resp3_t3, SM_resp4_t3, SM_resp5_t3, SM_resp6_t3)), na.rm = T)
df3$SM_GOAL3 <- rowMeans(subset(df3, select = c(SM_goal1_t3, SM_goal2_t3, SM_goal3_t3, SM_goal4_t3, SM_goal5_t3, SM_goal6_t3)), na.rm = T)
df3$SM_DECI3 <- rowMeans(subset(df3, select = c(SM_deci1_t3, SM_deci2_t3, SM_deci3_t3, SM_deci4_t3, SM_deci5_t3, SM_deci6_t3)), na.rm = T)
df3$SM_INDE3 <- rowMeans(subset(df3, select = c(SM_inde1_t3, SM_inde2_t3, SM_inde3_t3, SM_inde4_t3, SM_inde5_t3, SM_inde6_t3)), na.rm = T)

psych::alpha(subset(df3, select = c(SM_TIME3, SM_CONS3, SM_ENER3, SM_ORGA3, SM_TAFO3, SM_DETA3, SM_RULE3, SM_RESP3, SM_GOAL3, SM_DECI3, SM_INDE3)), check.keys = T)
psych::alpha(subset(df3, select = c(SM_time1_t3, SM_time2_t3, SM_time3_t3, SM_time4_t3, SM_time5_t3, SM_time6_t3)), check.keys = T)
psych::alpha(subset(df3, select = c(SM_cons1_t3, SM_cons2_t3, SM_cons3_t3, SM_cons4_t3, SM_cons5_t3, SM_cons6_t3)), check.keys = T)
psych::alpha(subset(df3, select = c(SM_ener1_t3, SM_ener2_t3, SM_ener3_t3, SM_ener4_t3, SM_ener5_t3, SM_ener6_t3)), check.keys = T)
psych::alpha(subset(df3, select = c(SM_orga1_t3, SM_orga2_t3, SM_orga3_t3, SM_orga4_t3, SM_orga5_t3, SM_orga6_t3)), check.keys = T)
psych::alpha(subset(df3, select = c(SM_tafo1_t3, SM_tafo2_t3, SM_tafo3_t3, SM_tafo4_t3, SM_tafo5_t3, SM_tafo6_t3)), check.keys = T)
psych::alpha(subset(df3, select = c(SM_deta1_t3, SM_deta2_t3, SM_deta3_t3, SM_deta4_t3, SM_deta5_t3, SM_deta6_t3)), check.keys = T)
psych::alpha(subset(df3, select = c(SM_rule1_t3, SM_rule2_t3, SM_rule3_t3, SM_rule4_t3, SM_rule5_t3, SM_rule6_t3)), check.keys = T)
psych::alpha(subset(df3, select = c(SM_resp1_t3, SM_resp2_t3, SM_resp3_t3, SM_resp4_t3, SM_resp5_t3, SM_resp6_t3)), check.keys = T)
psych::alpha(subset(df3, select = c(SM_goal1_t3, SM_goal2_t3, SM_goal3_t3, SM_goal4_t3, SM_goal5_t3, SM_goal6_t3)), check.keys = T)
psych::alpha(subset(df3, select = c(SM_deci1_t3, SM_deci2_t3, SM_deci3_t3, SM_deci4_t3, SM_deci5_t3, SM_deci6_t3)), check.keys = T)
psych::alpha(subset(df3, select = c(SM_inde1_t3, SM_inde2_t3, SM_inde3_t3, SM_inde4_t3, SM_inde5_t3, SM_inde6_t3)), check.keys = T)


### Social Engagement skill facets ####
df3$SE_CONV3 <- rowMeans(subset(df3, select = c(SE_conv1_t3, SE_conv2_t3, SE_conv3_t3, SE_conv4_t3, SE_conv5_t3, SE_conv6_t3)), na.rm = T)
df3$SE_LEAD3 <- rowMeans(subset(df3, select = c(SE_lead1_t3, SE_lead2_t3, SE_lead3_t3, SE_lead4_t3, SE_lead5_t3, SE_lead6_t3)), na.rm = T)
df3$SE_PERS3 <- rowMeans(subset(df3, select = c(SE_pers1_t3, SE_pers2_t3, SE_pers3_t3, SE_pers4_t3, SE_pers5_t3, SE_pers6_t3)), na.rm = T)
df3$SE_EXPR3 <- rowMeans(subset(df3, select = c(SE_expr1_t3, SE_expr2_t3, SE_expr3_t3, SE_expr4_t3, SE_expr5_t3, SE_expr6_t3)), na.rm = T)

psych::alpha(subset(df3, select = c(SE_CONV3, SE_LEAD3, SE_PERS3, SE_EXPR3)), check.keys = T)
psych::alpha(subset(df3, select = c(SE_conv1_t3, SE_conv2_t3, SE_conv3_t3, SE_conv4_t3, SE_conv5_t3, SE_conv6_t3)), check.keys = T)
psych::alpha(subset(df3, select = c(SE_lead1_t3, SE_lead2_t3, SE_lead3_t3, SE_lead4_t3, SE_lead5_t3, SE_lead6_t3)), check.keys = T)
psych::alpha(subset(df3, select = c(SE_pers1_t3, SE_pers2_t3, SE_pers3_t3, SE_pers4_t3, SE_pers5_t3, SE_pers6_t3)), check.keys = T)
psych::alpha(subset(df3, select = c(SE_expr1_t3, SE_expr2_t3, SE_expr3_t3, SE_expr4_t3, SE_expr5_t3, SE_expr6_t3)), check.keys = T)


### Cooperation skill facets ####
df3$CO_EMPA3 <- rowMeans(subset(df3, select = c(CO_empa1_t3, CO_empa2_t3, CO_empa3_t3, CO_empa4_t3, CO_empa5_t3, CO_empa6_t3)), na.rm = T)
df3$CO_TRU3 <- rowMeans(subset(df3, select = c(CO_tru1_t3, CO_tru2_t3, CO_tru3_t3, CO_tru4_t3, CO_tru5_t3, CO_tru6_t3)), na.rm = T)
df3$CO_SOHA3 <- rowMeans(subset(df3, select = c(CO_soha1_t3, CO_soha2_t3, CO_soha3_t3, CO_soha4_t3, CO_soha5_t3, CO_soha6_t3)), na.rm = T)
df3$CO_INTE3 <- rowMeans(subset(df3, select = c(CO_inte1_t3, CO_inte2_t3, CO_inte3_t3, CO_inte4_t3, CO_inte5_t3, CO_inte6_t3)), na.rm = T)
df3$CO_TEAM3 <- rowMeans(subset(df3, select = c(CO_team1_t3, CO_team2_t3, CO_team3_t3, CO_team4_t3, CO_team5_t3, CO_team6_t3)), na.rm = T)

psych::alpha(subset(df3, select = c(CO_EMPA3, CO_TRU3, CO_SOHA3, CO_INTE3, CO_TEAM3)), check.keys = T)
psych::alpha(subset(df3, select = c(CO_empa1_t3, CO_empa2_t3, CO_empa3_t3, CO_empa4_t3, CO_empa5_t3, CO_empa6_t3)), check.keys = T)
psych::alpha(subset(df3, select = c(CO_tru1_t3, CO_tru2_t3, CO_tru3_t3, CO_tru4_t3, CO_tru5_t3, CO_tru6_t3)), check.keys = T)
psych::alpha(subset(df3, select = c(CO_soha1_t3, CO_soha2_t3, CO_soha3_t3, CO_soha4_t3, CO_soha5_t3, CO_soha6_t3)), check.keys = T)
psych::alpha(subset(df3, select = c(CO_inte1_t3, CO_inte2_t3, CO_inte3_t3, CO_inte4_t3, CO_inte5_t3, CO_inte6_t3)), check.keys = T)
psych::alpha(subset(df3, select = c(CO_team1_t3, CO_team2_t3, CO_team3_t3, CO_team4_t3, CO_team5_t3, CO_team6_t3)), check.keys = T)


### Emotional resilience skill facets ####
df3$ER_STRE3 <- rowMeans(subset(df3, select = c(ER_stre1_t3, ER_stre2_t3, ER_stre3_t3, ER_stre4_t3, ER_stre5_t3, ER_stre6_t3)), na.rm = T)
df3$ER_OPTI3 <- rowMeans(subset(df3, select = c(ER_opti1_t3, ER_opti2_t3, ER_opti3_t3, ER_opti4_t3, ER_opti5_t3, ER_opti6_t3)), na.rm = T)
df3$ER_ANGM3 <- rowMeans(subset(df3, select = c(ER_angm1_t3, ER_angm2_t3, ER_angm3_t3, ER_angm4_t3, ER_angm5_t3, ER_angm6_t3)), na.rm = T)
df3$ER_CONF3 <- rowMeans(subset(df3, select = c(ER_conf1_t3, ER_conf2_t3, ER_conf3_t3, ER_conf4_t3, ER_conf5_t3, ER_conf6_t3)), na.rm = T)
df3$ER_IMPU3 <- rowMeans(subset(df3, select = c(ER_impu1_t3, ER_impu2_t3, ER_impu3_t3, ER_impu4_t3, ER_impu5_t3, ER_impu6_t3)), na.rm = T)

psych::alpha(subset(df3, select = c(ER_STRE3, ER_OPTI3, ER_ANGM3, ER_CONF3, ER_IMPU3)), check.keys = T)
psych::alpha(subset(df3, select = c(ER_stre1_t3, ER_stre2_t3, ER_stre3_t3, ER_stre4_t3, ER_stre5_t3, ER_stre6_t3)), check.keys = T)
psych::alpha(subset(df3, select = c(ER_opti1_t3, ER_opti2_t3, ER_opti3_t3, ER_opti4_t3, ER_opti5_t3, ER_opti6_t3)), check.keys = T)
psych::alpha(subset(df3, select = c(ER_angm1_t3, ER_angm2_t3, ER_angm3_t3, ER_angm4_t3, ER_angm5_t3, ER_angm6_t3)), check.keys = T)
psych::alpha(subset(df3, select = c(ER_conf1_t3, ER_conf2_t3, ER_conf3_t3, ER_conf4_t3, ER_conf5_t3, ER_conf6_t3)), check.keys = T)
psych::alpha(subset(df3, select = c(ER_impu1_t3, ER_impu2_t3, ER_impu3_t3, ER_impu4_t3, ER_impu5_t3, ER_impu6_t3)), check.keys = T)


### Innovation skill facets ####
df3$IN_CURI3 <- rowMeans(subset(df3, select = c(IN_curi1_t3, IN_curi2_t3, IN_curi3_t3, IN_curi4_t3, IN_curi5_t3, IN_curi6_t3)), na.rm = T)
df3$IN_CREA3 <- rowMeans(subset(df3, select = c(IN_crea1_t3, IN_crea2_t3, IN_crea3_t3, IN_crea4_t3, IN_crea5_t3, IN_crea6_t3)), na.rm = T)
df3$IN_INFO3 <- rowMeans(subset(df3, select = c(IN_info1_t3, IN_info2_t3, IN_info3_t3, IN_info4_t3, IN_info5_t3, IN_info6_t3)), na.rm = T)
df3$IN_CULT3 <- rowMeans(subset(df3, select = c(IN_cult3_t3, IN_cult3_t3, IN_cult3_t3, IN_cult4_t3, IN_cult5_t3, IN_cult6_t3)), na.rm = T)
df3$IN_ART3 <- rowMeans(subset(df3, select = c(IN_art1_t3, IN_art2_t3, IN_art3_t3, IN_art4_t3, IN_art5_t3, IN_art6_t3)), na.rm = T)

psych::alpha(subset(df3, select = c(IN_CURI3, IN_CREA3, IN_INFO3, IN_CULT3, IN_ART3)), check.keys = T)
psych::alpha(subset(df3, select = c(IN_curi1_t3, IN_curi2_t3, IN_curi3_t3, IN_curi4_t3, IN_curi5_t3, IN_curi6_t3)), check.keys = T)
psych::alpha(subset(df3, select = c(IN_crea1_t3, IN_crea2_t3, IN_crea3_t3, IN_crea4_t3, IN_crea5_t3, IN_crea6_t3)), check.keys = T)
psych::alpha(subset(df3, select = c(IN_info1_t3, IN_info2_t3, IN_info3_t3, IN_info4_t3, IN_info5_t3, IN_info6_t3)), check.keys = T)
psych::alpha(subset(df3, select = c(IN_cult1_t3, IN_cult2_t3, IN_cult3_t3, IN_cult4_t3, IN_cult5_t3, IN_cult6_t3)), check.keys = T)
psych::alpha(subset(df3, select = c(IN_art1_t3, IN_art2_t3, IN_art3_t3, IN_art4_t3, IN_art5_t3, IN_art6_t3)), check.keys = T)


### Compound skills ####
psych::alpha(subset(df3, select = c(refl1_t3, refl2_t3, refl3_t3, refl4_t3, refl5_t3, refl6_t3)), check.keys = T)
psych::alpha(subset(df3, select = c(adap1_t3, adap2_t3, adap3_t3, adap4_t3, adap5_t3, adap6_t3)), check.keys = T)

df3$REFL3 <- rowMeans(subset(df3, select = c(refl1_t3, refl2_t3, refl3_t3, refl4_t3, refl5_t3, refl6_t3)), na.rm = T)
df3$ADAP3 <- rowMeans(subset(df3, select = c(adap1_t3, adap2_t3, adap3_t3, adap4_t3, adap5_t3, adap6_t3)), na.rm = T)

### Domains ####
df3$SMD3 <- rowMeans(subset(df3, select = c(SM_TIME3, SM_CONS3, SM_ENER3, SM_ORGA3, SM_TAFO3, SM_DETA3, SM_RULE3, SM_RESP3, SM_GOAL3, SM_DECI3, SM_INDE3)), na.rm = T)
df3$SED3 <- rowMeans(subset(df3, select = c(SE_CONV3, SE_LEAD3, SE_PERS3, SE_EXPR3)), na.rm = T)
df3$COD3 <- rowMeans(subset(df3, select = c(CO_EMPA3, CO_TRU3, CO_SOHA3, CO_INTE3, CO_TEAM3)), na.rm = T)
df3$ERD3 <- rowMeans(subset(df3, select = c(ER_STRE3, ER_OPTI3, ER_ANGM3, ER_CONF3, ER_IMPU3)), na.rm = T)
df3$IND3 <- rowMeans(subset(df3, select = c(IN_CURI3, IN_CREA3, IN_INFO3, IN_CULT3, IN_ART3)), na.rm = T)

## T1 BFI ####

### Conscientiousness facets ####
df1$CSN_PROD1 <- rowMeans(subset(df1, select = c(CSN_prod1_t1, CSN_prod2_t1, CSN_prod3_t1, CSN_prod4_t1)), na.rm = T)
df1$CSN_ORG1 <- rowMeans(subset(df1, select = c(CSN_org1_t1, CSN_org2_t1, CSN_org3_t1, CSN_org4_t1)), na.rm = T)
df1$CSN_RESP1 <- rowMeans(subset(df1, select = c(CSN_resp1_t1, CSN_resp2_t1, CSN_resp3_t1, CSN_resp4_t1)), na.rm = T)

psych::alpha(subset(df1, select = c(CSN_PROD1, CSN_ORG1, CSN_RESP1)), check.keys = T)
psych::alpha(subset(df1, select = c(CSN_prod1_t1, CSN_prod2_t1, CSN_prod3_t1, CSN_prod4_t1)), check.keys = T)
psych::alpha(subset(df1, select = c(CSN_org1_t1, CSN_org2_t1, CSN_org3_t1, CSN_org4_t1)))
psych::alpha(subset(df1, select = c(CSN_resp1_t1, CSN_resp2_t1, CSN_resp3_t1, CSN_resp4_t1))) 


### Extraversion facets ####
df1$EX_ENER1 <- rowMeans(subset(df1, select = c(EX_ener1_t1, EX_ener2_t1, EX_ener3_t1, EX_ener4_t1)), na.rm = TRUE)
df1$EX_ASS1 <- rowMeans(subset(df1, select = c(EX_ass1_t1, EX_ass2_t1, EX_ass3_t1, EX_ass4_t1)), na.rm = TRUE)
df1$EX_SO1 <- rowMeans(subset(df1, select = c(EX_so1_t1, EX_so2_t1, EX_so3_t1, EX_so4_t1)), na.rm = TRUE)

psych::alpha(subset(df1, select = c(EX_ENER1, EX_ASS1, EX_SO1)), check.keys = T)
psych::alpha(subset(df1, select = c(EX_ener1_t1, EX_ener2_t1, EX_ener3_t1, EX_ener4_t1)), check.keys = T)
psych::alpha(subset(df1, select = c(EX_ass1_t1, EX_ass2_t1, EX_ass3_t1, EX_ass4_t1)), check.keys = T)
psych::alpha(subset(df1, select = c(EX_so1_t1, EX_so2_t1, EX_so3_t1, EX_so4_t1)), check.keys = T)



### Agreeablness facets ####
df1$AG_RESP1 <- rowMeans(subset(df1, select = c(AG_resp1_t1, AG_resp2_t1, AG_resp3_t1, AG_resp4_t1)), na.rm = TRUE)
df1$AG_COMP1 <- rowMeans(subset(df1, select = c(AG_comp1_t1, AG_comp2_t1, AG_comp3_t1, AG_comp4_t1)), na.rm = TRUE)
df1$AG_TRU1 <- rowMeans(subset(df1, select = c(AG_tru1_t1, AG_tru2_t1, AG_tru3_t1, AG_tru4_t1)), na.rm = TRUE)

psych::alpha(subset(df1, select = c(AG_RESP1, AG_COMP1, AG_TRU1)), check.keys = T)
psych::alpha(subset(df1, select = c(AG_resp1_t1, AG_resp2_t1, AG_resp3_t1, AG_resp4_t1)), check.keys = T)
psych::alpha(subset(df1, select = c(AG_comp1_t1, AG_comp2_t1, AG_comp3_t1, AG_comp4_t1)), check.keys = T)
psych::alpha(subset(df1, select = c(AG_tru1_t1, AG_tru2_t1, AG_tru3_t1, AG_tru4_t1)), check.keys = T)



### Emotional stability ####
df1$EST_ANX1 <- rowMeans(subset(df1, select = c(EST_anx1_t1, EST_anx2_t1, EST_anx3_t1, EST_anx4_t1)), na.rm = TRUE)
df1$EST_DEPR1 <- rowMeans(subset(df1, select = c(EST_depr1_t1, EST_depr2_t1, EST_depr3_t1, EST_depr4_t1)), na.rm = TRUE)
df1$EST_EMO1 <- rowMeans(subset(df1, select = c(EST_emo1_t1, EST_emo2_t1, EST_emo3_t1, EST_emo4_t1)), na.rm = TRUE)

psych::alpha(subset(df1, select = c(EST_ANX1, EST_DEPR1, EST_EMO1)), check.keys = T)
psych::alpha(subset(df1, select = c(EST_anx1_t1, EST_anx2_t1, EST_anx3_t1, EST_anx4_t1)), check.keys = T)
psych::alpha(subset(df1, select = c(EST_depr1_t1, EST_depr2_t1, EST_depr3_t1, EST_depr4_t1)), check.keys = T)
psych::alpha(subset(df1, select = c(EST_emo1_t1, EST_emo2_t1, EST_emo3_t1, EST_emo4_t1)), check.keys = T)

df1$NE_ANX1 <- rowMeans(subset(df1, select = c(NE_anx1_t1, NE_anx2_t1, NE_anx3_t1, NE_anx4_t1)), na.rm = TRUE)
df1$NE_DEPR1 <- rowMeans(subset(df1, select = c(NE_depr1_t1, NE_depr2_t1, NE_depr3_t1, NE_depr4_t1)), na.rm = TRUE)
df1$NE_EMO1 <- rowMeans(subset(df1, select = c(NE_emo1_t1, NE_emo2_t1, NE_emo3_t1, NE_emo4_t1)), na.rm = TRUE)

psych::alpha(subset(df1, select = c(NE_ANX1, NE_DEPR1, NE_EMO1)), check.keys = T)
psych::alpha(subset(df1, select = c(NE_anx1_t1, NE_anx2_t1, NE_anx3_t1, NE_anx4_t1)), check.keys = T)
psych::alpha(subset(df1, select = c(NE_depr1_t1, NE_depr2_t1, NE_depr3_t1, NE_depr4_t1)), check.keys = T)
psych::alpha(subset(df1, select = c(NE_emo1_t1, NE_emo2_t1, NE_emo3_t1, NE_emo4_t1)), check.keys = T)

### Openess facets ####
df1$OPN_AEST1 <- rowMeans(subset(df1, select = c(OPN_aest1_t1, OPN_aest2_t1, OPN_aest3_t1, OPN_aest4_t1)), na.rm = TRUE)
df1$OPN_CURI1 <- rowMeans(subset(df1, select = c(OPN_curi1_t1, OPN_curi2_t1, OPN_curi3_t1, OPN_curi4_t1)), na.rm = TRUE)
df1$OPN_CREAT1 <- rowMeans(subset(df1, select = c(OPN_creat1_t1, OPN_creat2_t1, OPN_creat3_t1, OPN_creat4_t1)), na.rm = TRUE)

psych::alpha(subset(df1, select = c(OPN_AEST1, OPN_CURI1, OPN_CREAT1)), check.keys = T)
psych::alpha(subset(df1, select = c(OPN_aest1_t1, OPN_aest2_t1, OPN_aest3_t1, OPN_aest4_t1)), check.keys = T)
psych::alpha(subset(df1, select = c(OPN_curi1_t1, OPN_curi2_t1, OPN_curi3_t1, OPN_curi4_t1)), check.keys = T)
psych::alpha(subset(df1, select = c(OPN_creat1_t1, OPN_creat2_t1, OPN_creat3_t1, OPN_creat4_t1)), check.keys = T)

###  Big Five Domains ####

df1$CSN1 <- rowMeans(subset(df1, select = c(CSN_PROD1, CSN_ORG1, CSN_RESP1)), na.rm = T)
df1$EX1 <- rowMeans(subset(df1, select = c(EX_SO1, EX_ASS1, EX_ENER1)), na.rm = T)
df1$AG1 <- rowMeans(subset(df1, select = c(AG_RESP1, AG_COMP1, AG_TRU1)), na.rm = TRUE)
df1$EST1 <- rowMeans(subset(df1, select = c(EST_ANX1, EST_DEPR1, EST_EMO1)), na.rm = T)
df1$NE1 <- rowMeans(subset(df1, select = c(NE_ANX1, NE_DEPR1, NE_EMO1)), na.rm = T)
df1$OPN1 <- rowMeans(subset(df1, select = c(OPN_CREAT1, OPN_CURI1, OPN_AEST1)), na.rm = T)

## T2 BFI ####
### Conscientiousness facets ####
df2$CSN_PROD2 <- rowMeans(subset(df2, select = c(CSN_prod1_t2, CSN_prod2_t2, CSN_prod3_t2, CSN_prod4_t2)), na.rm = T)
df2$CSN_ORG2 <- rowMeans(subset(df2, select = c(CSN_org1_t2, CSN_org2_t2, CSN_org3_t2, CSN_org4_t2)), na.rm = T)
df2$CSN_RESP2 <- rowMeans(subset(df2, select = c(CSN_resp1_t2, CSN_resp2_t2, CSN_resp3_t2, CSN_resp4_t2)), na.rm = T)

psych::alpha(subset(df2, select = c(CSN_PROD2, CSN_ORG2, CSN_RESP2)), check.keys = T)
psych::alpha(subset(df2, select = c(CSN_prod1_t2, CSN_prod2_t2, CSN_prod3_t2, CSN_prod4_t2)), check.keys = T)
psych::alpha(subset(df2, select = c(CSN_org1_t2, CSN_org2_t2, CSN_org3_t2, CSN_org4_t2)), check.keys = T)
psych::alpha(subset(df2, select = c(CSN_resp1_t2, CSN_resp2_t2, CSN_resp3_t2, CSN_resp4_t2)), check.keys = T) 

### Extraversion facets ####
df2$EX_ENER2 <- rowMeans(subset(df2, select = c(EX_ener1_t2, EX_ener2_t2, EX_ener3_t2, EX_ener4_t2)), na.rm = TRUE)
df2$EX_ASS2 <- rowMeans(subset(df2, select = c(EX_ass1_t2, EX_ass2_t2, EX_ass3_t2, EX_ass4_t2)), na.rm = TRUE)
df2$EX_SO2 <- rowMeans(subset(df2, select = c(EX_so1_t2, EX_so2_t2, EX_so3_t2, EX_so4_t2)), na.rm = TRUE)

psych::alpha(subset(df2, select = c(EX_ENER2, EX_ASS2, EX_SO2)), check.keys = T)
psych::alpha(subset(df2, select = c(EX_ener1_t2, EX_ener2_t2, EX_ener3_t2, EX_ener4_t2)), check.keys = T)
psych::alpha(subset(df2, select = c(EX_ass1_t2, EX_ass2_t2, EX_ass3_t2, EX_ass4_t2)), check.keys = T)
psych::alpha(subset(df2, select = c(EX_so1_t2, EX_so2_t2, EX_so3_t2, EX_so4_t2)), check.keys = T)

### Agreeablness facets ####
df2$AG_RESP2 <- rowMeans(subset(df2, select = c(AG_resp1_t2, AG_resp2_t2, AG_resp3_t2, AG_resp4_t2)), na.rm = TRUE)
df2$AG_COMP2 <- rowMeans(subset(df2, select = c(AG_comp1_t2, AG_comp2_t2, AG_comp3_t2, AG_comp4_t2)), na.rm = TRUE)
df2$AG_TRU2 <- rowMeans(subset(df2, select = c(AG_tru1_t2, AG_tru2_t2, AG_tru3_t2, AG_tru4_t2)), na.rm = TRUE)

psych::alpha(subset(df2, select = c(AG_RESP2, AG_COMP2, AG_TRU2)), check.keys = T)
psych::alpha(subset(df2, select = c(AG_resp1_t2, AG_resp2_t2, AG_resp3_t2, AG_resp4_t2)), check.keys = T)
psych::alpha(subset(df2, select = c(AG_comp1_t2, AG_comp2_t2, AG_comp3_t2, AG_comp4_t2)), check.keys = T)
psych::alpha(subset(df2, select = c(AG_tru1_t2, AG_tru2_t2, AG_tru3_t2, AG_tru4_t2)), check.keys = T)


### Emotional stability ####

df2$EST_ANX2 <- rowMeans(subset(df2, select = c(EST_anx1_t2, EST_anx2_t2, EST_anx3_t2, EST_anx4_t2)), na.rm = TRUE)
df2$EST_DEPR2 <- rowMeans(subset(df2, select = c(EST_depr1_t2, EST_depr2_t2, EST_depr3_t2, EST_depr4_t2)), na.rm = TRUE)
df2$EST_EMO2 <- rowMeans(subset(df2, select = c(EST_emo1_t2, EST_emo2_t2, EST_emo3_t2, EST_emo4_t2)), na.rm = TRUE)

psych::alpha(subset(df2, select = c(EST_ANX2, EST_DEPR2, EST_EMO2)), check.keys = T)
psych::alpha(subset(df2, select = c(EST_anx1_t2, EST_anx2_t2, EST_anx3_t2, EST_anx4_t2)), check.keys = T)
psych::alpha(subset(df2, select = c(EST_depr1_t2, EST_depr2_t2, EST_depr3_t2, EST_depr4_t2)), check.keys = T)
psych::alpha(subset(df2, select = c(EST_emo1_t2, EST_emo2_t2, EST_emo3_t2, EST_emo4_t2)), check.keys = T)

df2$NE_ANX2 <- rowMeans(subset(df2, select = c(NE_anx1_t2, NE_anx2_t2, NE_anx3_t2, NE_anx4_t2)), na.rm = TRUE)
df2$NE_DEPR2 <- rowMeans(subset(df2, select = c(NE_depr1_t2, NE_depr2_t2, NE_depr3_t2, NE_depr4_t2)), na.rm = TRUE)
df2$NE_EMO2 <- rowMeans(subset(df2, select = c(NE_emo1_t2, NE_emo2_t2, NE_emo3_t2, NE_emo4_t2)), na.rm = TRUE)

psych::alpha(subset(df2, select = c(NE_ANX2, NE_DEPR2, NE_EMO2)), check.keys = T)
psych::alpha(subset(df2, select = c(NE_anx1_t2, NE_anx2_t2, NE_anx3_t2, NE_anx4_t2)), check.keys = T)
psych::alpha(subset(df2, select = c(NE_depr1_t2, NE_depr2_t2, NE_depr3_t2, NE_depr4_t2)), check.keys = T)
psych::alpha(subset(df2, select = c(NE_emo1_t2, NE_emo2_t2, NE_emo3_t2, NE_emo4_t2)), check.keys = T)

### Openess facets ####
df2$OPN_AEST2 <- rowMeans(subset(df2, select = c(OPN_aest1_t2, OPN_aest2_t2, OPN_aest3_t2, OPN_aest4_t2)), na.rm = TRUE)
df2$OPN_CURI2 <- rowMeans(subset(df2, select = c(OPN_curi1_t2, OPN_curi2_t2, OPN_curi3_t2, OPN_curi4_t2)), na.rm = TRUE)
df2$OPN_CREAT2 <- rowMeans(subset(df2, select = c(OPN_creat1_t2, OPN_creat2_t2, OPN_creat3_t2, OPN_creat4_t2)), na.rm = TRUE)

psych::alpha(subset(df2, select = c(OPN_AEST2, OPN_CURI2, OPN_CREAT2)), check.keys = T)
psych::alpha(subset(df2, select = c(OPN_aest1_t2, OPN_aest2_t2, OPN_aest3_t2, OPN_aest4_t2)), check.keys = T)
psych::alpha(subset(df2, select = c(OPN_curi1_t2, OPN_curi2_t2, OPN_curi3_t2, OPN_curi4_t2)), check.keys = T)
psych::alpha(subset(df2, select = c(OPN_creat1_t2, OPN_creat2_t2, OPN_creat3_t2, OPN_creat4_t2)), check.keys = T)


###  Big Five Domains ####

df2$CSN2 <- rowMeans(subset(df2, select = c(CSN_PROD2, CSN_ORG2, CSN_RESP2)), na.rm = T)
df2$EX2 <- rowMeans(subset(df2, select = c(EX_SO2, EX_ASS2, EX_ENER2)), na.rm = T)
df2$AG2 <- rowMeans(subset(df2, select = c(AG_RESP2, AG_COMP2, AG_TRU2)), na.rm = TRUE)
df2$EST2 <- rowMeans(subset(df2, select = c(EST_ANX2, EST_DEPR2, EST_EMO2)), na.rm = T)
df2$NE2 <- rowMeans(subset(df2, select = c(NE_ANX2, NE_DEPR2, NE_EMO2)), na.rm = T)
df2$OPN2 <- rowMeans(subset(df2, select = c(OPN_CREAT2, OPN_CURI2, OPN_AEST2)), na.rm = T)

## T3 BFI ####
### Conscientiousness facets ####
df3$CSN_PROD3 <- rowMeans(subset(df3, select = c(CSN_prod1_t3, CSN_prod2_t3, CSN_prod3_t3, CSN_prod4_t3)), na.rm = T)
df3$CSN_ORG3 <- rowMeans(subset(df3, select = c(CSN_org1_t3, CSN_org2_t3, CSN_org3_t3, CSN_org4_t3)), na.rm = T)
df3$CSN_RESP3 <- rowMeans(subset(df3, select = c(CSN_resp1_t3, CSN_resp2_t3, CSN_resp3_t3, CSN_resp4_t3)), na.rm = T)

psych::alpha(subset(df3, select = c(CSN_PROD3, CSN_ORG3, CSN_RESP3)), check.keys = T)
psych::alpha(subset(df3, select = c(CSN_prod1_t3, CSN_prod2_t3, CSN_prod3_t3, CSN_prod4_t3)), check.keys = T)
psych::alpha(subset(df3, select = c(CSN_org1_t3, CSN_org2_t3, CSN_org3_t3, CSN_org4_t3)), check.keys = T)
psych::alpha(subset(df3, select = c(CSN_resp1_t3, CSN_resp2_t3, CSN_resp3_t3, CSN_resp4_t3)), check.keys = T) 


### Extraversion facets ####
df3$EX_ENER3 <- rowMeans(subset(df3, select = c(EX_ener1_t3, EX_ener2_t3, EX_ener3_t3, EX_ener4_t3)), na.rm = TRUE)
df3$EX_ASS3 <- rowMeans(subset(df3, select = c(EX_ass1_t3, EX_ass2_t3, EX_ass3_t3, EX_ass4_t3)), na.rm = TRUE)
df3$EX_SO3 <- rowMeans(subset(df3, select = c(EX_so1_t3, EX_so2_t3, EX_so3_t3, EX_so4_t3)), na.rm = TRUE)

psych::alpha(subset(df3, select = c(EX_ENER3, EX_ASS3, EX_SO3)), check.keys = T)
psych::alpha(subset(df3, select = c(EX_ener1_t3, EX_ener2_t3, EX_ener3_t3, EX_ener4_t3)), check.keys = T)
psych::alpha(subset(df3, select = c(EX_ass1_t3, EX_ass2_t3, EX_ass3_t3, EX_ass4_t3)), check.keys = T)
psych::alpha(subset(df3, select = c(EX_so1_t3, EX_so2_t3, EX_so3_t3, EX_so4_t3)), check.keys = T)


### Agreeablness facets ####
df3$AG_RESP3 <- rowMeans(subset(df3, select = c(AG_resp1_t3, AG_resp2_t3, AG_resp3_t3, AG_resp4_t3)), na.rm = TRUE)
df3$AG_COMP3 <- rowMeans(subset(df3, select = c(AG_comp1_t3, AG_comp2_t3, AG_comp3_t3, AG_comp4_t3)), na.rm = TRUE)
df3$AG_TRU3 <- rowMeans(subset(df3, select = c(AG_tru1_t3, AG_tru2_t3, AG_tru3_t3, AG_tru4_t3)), na.rm = TRUE)

psych::alpha(subset(df3, select = c(AG_RESP3, AG_COMP3, AG_TRU3)), check.keys = T)
psych::alpha(subset(df3, select = c(AG_resp1_t3, AG_resp2_t3, AG_resp3_t3, AG_resp4_t3)), check.keys = T)
psych::alpha(subset(df3, select = c(AG_comp1_t3, AG_comp2_t3, AG_comp3_t3, AG_comp4_t3)), check.keys = T)
psych::alpha(subset(df3, select = c(AG_tru1_t3, AG_tru2_t3, AG_tru3_t3, AG_tru4_t3)), check.keys = T)


### Emotional stability facets ####
df3$EST_ANX3 <- rowMeans(subset(df3, select = c(EST_anx1_t3, EST_anx2_t3, EST_anx3_t3, EST_anx4_t3)), na.rm = TRUE)
df3$EST_DEPR3 <- rowMeans(subset(df3, select = c(EST_depr1_t3, EST_depr2_t3, EST_depr3_t3, EST_depr4_t3)), na.rm = TRUE)
df3$EST_EMO3 <- rowMeans(subset(df3, select = c(EST_emo1_t3, EST_emo2_t3, EST_emo3_t3, EST_emo4_t3)), na.rm = TRUE)

psych::alpha(subset(df3, select = c(EST_ANX3, EST_DEPR3, EST_EMO3)), check.keys = T)
psych::alpha(subset(df3, select = c(EST_anx1_t3, EST_anx2_t3, EST_anx3_t3, EST_anx4_t3)), check.keys = T)
psych::alpha(subset(df3, select = c(EST_depr1_t3, EST_depr2_t3, EST_depr3_t3, EST_depr4_t3)), check.keys = T)
psych::alpha(subset(df3, select = c(EST_emo1_t3, EST_emo2_t3, EST_emo3_t3, EST_emo4_t3)), check.keys = T)

df3$NE_ANX3 <- rowMeans(subset(df3, select = c(NE_anx1_t3, NE_anx2_t3, NE_anx3_t3, NE_anx4_t3)), na.rm = TRUE)
df3$NE_DEPR3 <- rowMeans(subset(df3, select = c(NE_depr1_t3, NE_depr2_t3, NE_depr3_t3, NE_depr4_t3)), na.rm = TRUE)
df3$NE_EMO3 <- rowMeans(subset(df3, select = c(NE_emo1_t3, NE_emo2_t3, NE_emo3_t3, NE_emo4_t3)), na.rm = TRUE)

psych::alpha(subset(df3, select = c(NE_ANX3, NE_DEPR3, NE_EMO3)), check.keys = T)
psych::alpha(subset(df3, select = c(NE_anx1_t3, NE_anx2_t3, NE_anx3_t3, NE_anx4_t3)), check.keys = T)
psych::alpha(subset(df3, select = c(NE_depr1_t3, NE_depr2_t3, NE_depr3_t3, NE_depr4_t3)), check.keys = T)
psych::alpha(subset(df3, select = c(NE_emo1_t3, NE_emo2_t3, NE_emo3_t3, NE_emo4_t3)), check.keys = T)


### Openess facets ####
df3$OPN_AEST3 <- rowMeans(subset(df3, select = c(OPN_aest1_t3, OPN_aest2_t3, OPN_aest3_t3, OPN_aest4_t3)), na.rm = TRUE)
df3$OPN_CURI3 <- rowMeans(subset(df3, select = c(OPN_curi1_t3, OPN_curi2_t3, OPN_curi3_t3, OPN_curi4_t3)), na.rm = TRUE)
df3$OPN_CREAT3 <- rowMeans(subset(df3, select = c(OPN_creat1_t3, OPN_creat2_t3, OPN_creat3_t3, OPN_creat4_t3)), na.rm = TRUE)

psych::alpha(subset(df3, select = c(OPN_AEST3, OPN_CURI3, OPN_CREAT3)), check.keys = T)
psych::alpha(subset(df3, select = c(OPN_aest1_t3, OPN_aest2_t3, OPN_aest3_t3, OPN_aest4_t3)), check.keys = T)
psych::alpha(subset(df3, select = c(OPN_curi1_t3, OPN_curi2_t3, OPN_curi3_t3, OPN_curi4_t3)), check.keys = T)
psych::alpha(subset(df3, select = c(OPN_creat1_t3, OPN_creat2_t3, OPN_creat3_t3, OPN_creat4_t3)), check.keys = T)


###  Big Five Domains ####

df3$CSN3 <- rowMeans(subset(df3, select = c(CSN_PROD3, CSN_ORG3, CSN_RESP3)), na.rm = T)
df3$EX3 <- rowMeans(subset(df3, select = c(EX_SO3, EX_ASS3, EX_ENER3)), na.rm = T)
df3$AG3 <- rowMeans(subset(df3, select = c(AG_RESP3, AG_COMP3, AG_TRU3)), na.rm = TRUE)
df3$EST3 <- rowMeans(subset(df3, select = c(EST_ANX3, EST_DEPR3, EST_EMO3)), na.rm = T)
df3$NE3 <- rowMeans(subset(df3, select = c(NE_ANX3, NE_DEPR3, NE_EMO3)), na.rm = T)
df3$OPN3 <- rowMeans(subset(df3, select = c(OPN_CREAT3, OPN_CURI3, OPN_AEST3)), na.rm = T)

## T1 Self-esteem ####
df1$SEST1 <- rowMeans(subset(df1, select = c(SE1_t1, SE2_t1, SE3_t1)), na.rm = T)

psych::alpha(subset(df1, select = c(SE1_t1, SE2_t1, SE3_t1)))

## T2 Self-esteem ####
df2$SEST2 <- rowMeans(subset(df2, select = c(SE1_t2, SE2_t2, SE3_t2)), na.rm = T)

psych::alpha(subset(df2, select = c(SE1_t2, SE2_t2, SE3_t2)))

## T3 Self-esteem ####
df3$SEST3 <- rowMeans(subset(df3, select = c(SE1_t3, SE2_t3, SE3_t3)), na.rm = T)

psych::alpha(subset(df3, select = c(SE1_t3, SE2_t3, SE3_t3)))

## T1 Self-efficacy ####
df1$SEF1 <- rowMeans(subset(df1, select = c(SEF1_t1, SEF2_t1, SEF3_t1)), na.rm = T)

## Motives T1 ####
df1$M_ACH1 <- rowMeans(subset(df1, select = c(M_ACH1_t1, M_ACH2_t1, M_ACH3_t1, M_ACH4_t1, M_ACH5_t1, M_ACH6_t1)), na.rm = T)
df1$M_AFF1 <- rowMeans(subset(df1, select = c(M_AFF1_t1, M_AFF2_t1, M_AFF3_t1, M_AFF4_t1, M_AFF5_t1, M_AFF6_t1)), na.rm = T)
df1$M_FEAR1 <- rowMeans(subset(df1, select = c(M_FEAR1_t1, M_FEAR2_t1, M_FEAR3_t1, M_FEAR4_t1, M_FEAR5_t1, M_FEAR6_t1)), na.rm = T)
df1$M_PW1 <- rowMeans(subset(df1, select = c(M_PW1_t1, M_PW2_t1, M_PW3_t1, M_PW4_t1, M_PW5_t1, M_PW6_t1)), na.rm = T)
df1$M_INT1 <- rowMeans(subset(df1, select = c(M_INT1_t1, M_INT2_t1, M_INT3_t1, M_INT4_t1, M_INT5_t1, M_INT6_t1)), na.rm = T)

psych::alpha(subset(df1, select = c(M_ACH1_t1, M_ACH2_t1, M_ACH3_t1, M_ACH4_t1, M_ACH5_t1, M_ACH6_t1)), check.keys = T, na.rm = T)
psych::alpha(subset(df1, select = c(M_AFF1_t1, M_AFF2_t1, M_AFF3_t1, M_AFF4_t1, M_AFF5_t1, M_AFF6_t1)), check.keys = T, na.rm = T)
psych::alpha(subset(df1, select = c(M_FEAR1_t1, M_FEAR2_t1, M_FEAR3_t1, M_FEAR4_t1, M_FEAR5_t1, M_FEAR6_t1)), check.keys = T, na.rm = T)
psych::alpha(subset(df1, select = c(M_PW1_t1, M_PW2_t1, M_PW3_t1, M_PW4_t1, M_PW5_t1, M_PW6_t1)), check.keys = T, na.rm = T)
psych::alpha(subset(df1, select = c(M_INT1_t1, M_INT2_t1, M_INT3_t1, M_INT4_t1, M_INT5_t1, M_INT6_t1)), check.keys = T, na.rm = T)


## NARQ T1 ####
df1$NC_ADM_t1 <- rowMeans(subset(df1, select = c(NC_ADM1_t1, NC_ADM2_t1, NC_ADM3_t1)), na.rm = T)
df1$NC_RIV_t1 <- rowMeans(subset(df1, select = c(NC_RIV1_t1, NC_RIV2_t1, NC_RIV3_t1)), na.rm = T)
df1$NC_t1 <- rowMeans(subset(df1, select = c(NC_ADM1_t1, NC_ADM2_t1, NC_ADM3_t1,
                                             NC_RIV1_t1, NC_RIV2_t1, NC_RIV3_t1)), na.rm = T)


psych::alpha(subset(df1, select = c(NC_ADM1_t1, NC_ADM2_t1, NC_ADM3_t1)), check.keys = T, na.rm = T)
psych::alpha(subset(df1, select = c(NC_RIV1_t1, NC_RIV2_t1, NC_RIV3_t1)), check.keys = T, na.rm = T)
psych::alpha(subset(df1, select = c(NC_ADM1_t1, NC_ADM2_t1, NC_ADM3_t1,
                                    NC_RIV1_t1, NC_RIV2_t1, NC_RIV3_t1)), check.keys = T, na.rm = T)

## NARQ T2 ####
df2$NC_ADM_t2 <- rowMeans(subset(df2, select = c(NC_ADM1_t2, NC_ADM2_t2, NC_ADM3_t2)), na.rm = T)
df2$NC_RIV_t2 <- rowMeans(subset(df2, select = c(NC_RIV1_t2, NC_RIV2_t2, NC_RIV3_t2)), na.rm = T)
df2$NC_t2 <- rowMeans(subset(df2, select = c(NC_ADM1_t2, NC_ADM2_t2, NC_ADM3_t2,
                                             NC_RIV1_t2, NC_RIV2_t2, NC_RIV3_t2)), na.rm = T)

psych::alpha(subset(df2, select = c(NC_ADM1_t2, NC_ADM2_t2, NC_ADM3_t2)), check.keys = T, na.rm = T)
psych::alpha(subset(df2, select = c(NC_RIV1_t2, NC_RIV2_t2, NC_RIV3_t2)), check.keys = T, na.rm = T)
psych::alpha(subset(df2, select = c(NC_ADM1_t2, NC_ADM2_t2, NC_ADM3_t2,
                                    NC_RIV1_t2, NC_RIV2_t2, NC_RIV3_t2)), check.keys = T, na.rm = T)

## NARQ T3 ####
df3$NC_ADM_t3 <- rowMeans(subset(df3, select = c(NC_ADM1_t3, NC_ADM2_t3, NC_ADM3_t3)), na.rm = T)
df3$NC_RIV_t3 <- rowMeans(subset(df3, select = c(NC_RIV1_t3, NC_RIV2_t3, NC_RIV3_t3)), na.rm = T)
df3$NC_t3 <- rowMeans(subset(df3, select = c(NC_ADM1_t3, NC_ADM2_t3, NC_ADM3_t3,
                                             NC_RIV1_t3, NC_RIV2_t3, NC_RIV3_t3)), na.rm = T)

psych::alpha(subset(df3, select = c(NC_ADM1_t3, NC_ADM2_t3, NC_ADM3_t3)), check.keys = T, na.rm = T)
psych::alpha(subset(df3, select = c(NC_RIV1_t3, NC_RIV2_t3, NC_RIV3_t3)), check.keys = T, na.rm = T)
psych::alpha(subset(df3, select = c(NC_ADM1_t3, NC_ADM2_t3, NC_ADM3_t3,
                                    NC_RIV1_t3, NC_RIV2_t3, NC_RIV3_t3)), check.keys = T, na.rm = T)

## Perfectionism T1 ####
df1$PERF_t1 <- rowMeans(subset(df1, select = c(P1_t1, P2_t1, P3_t1, P4_t1, P5_t1, P6_t1, P7_t1, P8_t1)), na.rm = T)

psych::alpha(subset(df1, select = c(P1_t1, P2_t1, P3_t1, P4_t1, P5_t1, P6_t1, P7_t1, P8_t1)), check.keys = T, na.rm = T)

## PANAS T1 ####
df1$PA_t1 <- rowMeans(subset(df1, select = c(PA1_t1, PA2_t1, PA3_t1, PA4_t1, PA5_t1, PA6_t1)), na.rm = T)
df1$REL_t1 <- rowMeans(subset(df1, select = c(REL1_t1, REL2_t1, REL3_t1)), na.rm = T)
df1$NA_t1 <- rowMeans(subset(df1, select = c(NA1_t1, NA2_t1, NA3_t1, NA4_t1, NA5_t1, NA6_t1)), na.rm = T)

psych::alpha(subset(df1, select = c(PA1_t1, PA2_t1, PA3_t1, PA4_t1, PA5_t1, PA6_t1)), check.keys = T, na.rm = T)
psych::alpha(subset(df1, select = c(REL1_t1, REL2_t1, REL3_t1)), check.keys = T, na.rm = T)
psych::alpha(subset(df1, select = c(NA1_t1, NA2_t1, NA3_t1, NA4_t1, NA5_t1, NA6_t1)), check.keys = T, na.rm = T)

## PANAS T2 ####
df2$PA_t2 <- rowMeans(subset(df2, select = c(PA1_t2, PA2_t2, PA3_t2, PA4_t2, PA5_t2, PA6_t2)), na.rm = T)
df2$REL_t2 <- rowMeans(subset(df2, select = c(REL1_t2, REL2_t2, REL3_t2)), na.rm = T)
df2$NA_t2 <- rowMeans(subset(df2, select = c(NA1_t2, NA2_t2, NA3_t2, NA4_t2, NA5_t2, NA6_t2)), na.rm = T)

psych::alpha(subset(df2, select = c(PA1_t2, PA2_t2, PA3_t2, PA4_t2, PA5_t2, PA6_t2)), check.keys = T, na.rm = T)
psych::alpha(subset(df2, select = c(REL1_t2, REL2_t2, REL3_t2)), check.keys = T, na.rm = T)
psych::alpha(subset(df2, select = c(NA1_t2, NA2_t2, NA3_t2, NA4_t2, NA5_t2, NA6_t2)), check.keys = T, na.rm = T)

## PANAS T3 ####
df3$PA_t3 <- rowMeans(subset(df3, select = c(PA1_t3, PA2_t3, PA3_t3, PA4_t3, PA5_t3, PA6_t3)), na.rm = T)
df3$REL_t3 <- rowMeans(subset(df3, select = c(REL1_t3, REL2_t3, REL3_t3)), na.rm = T)
df3$NA_t3 <- rowMeans(subset(df3, select = c(NA1_t3, NA2_t3, NA3_t3, NA4_t3, NA5_t3, NA6_t3)), na.rm = T)

psych::alpha(subset(df3, select = c(PA1_t3, PA2_t3, PA3_t3, PA4_t3, PA5_t3, PA6_t3)), check.keys = T, na.rm = T)
psych::alpha(subset(df3, select = c(REL1_t3, REL2_t3, REL3_t3)), check.keys = T, na.rm = T)
psych::alpha(subset(df3, select = c(NA1_t3, NA2_t3, NA3_t3, NA4_t3, NA5_t3, NA6_t3)), check.keys = T, na.rm = T)

## life satisfaction - rename ####
names(df1)[names(df1) == "LS_t1"] <- "LS1"
names(df2)[names(df2) == "LS_t2"] <- "LS2"
names(df3)[names(df3) == "LS_t3"] <- "LS3"


## 4 Save prepared data

save(df1, file="data/df1.Rda")
save(df, file="data/df_edu.Rda")
save(df_group, file="data/df_group.Rda")
save(df2, file="data/df2.Rda")
save(df3, file="data/df3.Rda")

save(er1_quiz, file = "data/df_er1_quiz.Rda")
save(se1_quiz, file = "data/df_se1_quiz.Rda")
save(df_top_train, file = "data/df_top_train.Rda")
save(df_train_int, file = "data/df_train_int.Rda")

sum(duplicated(df1$personid))
sum(duplicated(df2$personid))
sum(duplicated(df3$personid))
sum(duplicated(df$personid))
sum(duplicated(df_group$personid))

# END ####

rm(list = ls())

