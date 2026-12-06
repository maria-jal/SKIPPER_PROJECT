# Title: SKIPPER - Main study - Prolific data ####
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

df1_prolific <- read_csv2("data/T10/PROLIFIC_T1_02_MainStudy.csv")
df1_prolific_x <- read_csv2("data/T10/PROLIFIC_T1_02_MainStudy_x.csv")
df1_prolific <- bind_rows(df1_prolific, df1_prolific_x) %>% distinct()
rm(df1_prolific_x)

#sum(duplicated(df1_prolific$personid))

### Before six weeks ####

df_prolific1 <- read_csv2("data/T11/PROLIFIC_T0_00_MainStudy_20260126.csv")
df_prolific1 <- df_prolific1[!duplicated(df_prolific1$personid, fromLast = TRUE),]
df_prolific1 <- subset(df_prolific1, subset = !personid == "F7tmqQD-2_m" )

df_prolific2 <- read_csv2("data/T11/PROLIFIC_T0_00_MainStudy_20260409.csv")
df_prolific2_x <- read_csv2("data/T11/PROLIFIC_T0_00_MainStudy_20260807.csv")
identical(df_prolific2, df_prolific2_x)
df_prolific2 <- bind_rows(df_prolific2, df_prolific2_x) %>% distinct()
df_prolific2 <- df_prolific2[!duplicated(df_prolific2$personid, fromLast = TRUE),]
rm(df_prolific2_x)


### delete some data of participants in df_prolific2 - (technical error) - original data is in df_prolific1
delete_ids <- c("RawaQnkxv_m", "wy8dfQtXS_m", "E7pPAkDuA_m",   #3
            "XpKLtuqQf_m", "7NnsdSdkA_m", "xL3APhxKZ_m",  #6
            "dMWkFC2cP_m", "tvUVoSJ55_m", "_pgoPgJ6G_m",  #9
            "llkcmLkKd_m", "vh4aKS0u-_m", "IJBLf3Zx2_m",  #12
            "CBuapbCgl_m", "nFfeUHtTB_m", "TTPLXr7x0_m",  #15
            "gENwP3Xsp_m", "K8E4Gs7RK_m", "1VkL1_6UJ_m",  #18
            "EOl7rsWdL_m", "GkzxYSDna_m", "pWf6rRfF-_m",  #21
            "-5UcV3wOi_m", "kOdX9wxwF_m", "DXu6vOxh8_m",  #24
            "kZuZPdWGG_m", "TyZS4Pk5F_m", "Dhqpgw6O6_m",  #27
            "BpUn-Ja55_m", "0OBKuWlJ0_m", "77weaWWvx_m",  #30
            "WJjPya6a6_m", "HbtIsaDfI_m", "kvesxK2oo_m",  #33
            "Cibw9G-xs_m", "UgEEeUXbq_m", "EirnXipTk_m",  #36
            "G0CbpYTon_m", "8DNv7LPXj_m", "hGhKJ0lcX_m",  #39
            "NHOv8BeCC_m", "XtPkaMRaL_m", "EIRNWRbmN_m",  #42
            "Jg_sRZAos_m", "SUOCOdzGv_m", "HY19D9ZNl_m",  #45
            "S5BMxz5b7_m", "B5aGeB3jC_m", "Jhdl-idhz_m",  #48
            "TaWSBql5c_m", "dxpSTtP42_m", "-Z9Br7OcG_m",  #51
            "PiFsh-TWl_m", "KFvSgR0G-_m", "TD0V9INHP_m",  #54
            "cAo6m_khs_m", "vXRZgi1Po_m", "Z1WsYrr94_m",  #57
            "ItwUlQGko_m", "wvyDeMkN0_m", "M6C76WX6y_m",  #60
            "2V3u0XKOr_m", "35fH4uKdm_m", "di0rfTjJ5_m",  #63
            "xTiktd3rI_m", "1PkA7ehrd_m", "mSCyfJ05a_m",  #66
            "QSgEXciF7_m", "U_odf5Imx_m")                 #68

df_prolific2 <- subset(df_prolific2, 
                       subset = !(personid %in% delete_ids))              

# 2026-02-09
df_prolific2[df_prolific2$personid %in% c("H_SRh9LO3_m", "ztOvduEe5_m",
                                          "p-J-U0evM_m", "-7mXQjDS6_m",
                                          "2QdYcNWt5_m", "F7tmqQD-2_m",
                                          "AHjvlHumR_m", "h3JfUQReA_m"), 
             c(13:15, 19, 22, 25:53, 56:65, 67, 69, 71:83)] <- NA

# group belonging
df_prolific2[df_prolific2$personid %in% c("ztOvduEe5_m", "h3JfUQReA_m"), "group_selection"] <- 1
df_prolific2[df_prolific2$personid %in% c("ztOvduEe5_m"), "randomizationER"] <- 0
df_prolific2[df_prolific2$personid %in% c("-7mXQjDS6_m", "2QdYcNWt5_m", "F7tmqQD-2_m"), "group_selection"] <- 2
df_prolific2[df_prolific2$personid %in% c("-7mXQjDS6_m", "2QdYcNWt5_m", "F7tmqQD-2_m"), "randomizationSE"] <- 0
df_prolific2 <- df_prolific2 %>% select(-randomizationER1, -randomizationSE1)

df_prolific <- bind_rows(df_prolific1, df_prolific2)
rm(df_prolific1, df_prolific2, delete_ids)

### Six weeks ####
#### Control group (CG) ####

cg1_prolific <- read_csv2("data/T12_CG/PROLIFIC_CG1.csv")
cg1_prolific <- cg1_prolific[!duplicated(cg1_prolific$personid, fromLast = TRUE),]

cg2_prolific <- read_csv2("data/T12_CG/PROLIFIC_CG2.csv")
cg2_prolific <- cg2_prolific[!duplicated(cg2_prolific$personid, fromLast = TRUE),]

cg3_prolific <- read_csv2("data/T12_CG/PROLIFIC_CG3.csv")
cg3_prolific <- cg3_prolific[!duplicated(cg3_prolific$personid, fromLast = TRUE),]

cg4_prolific <- read_csv2("data/T12_CG/PROLIFIC_CG4.csv")
cg4_prolific <- cg4_prolific[!duplicated(cg4_prolific$personid, fromLast = TRUE),]

cg5_prolific <- read_csv2("data/T12_CG/PROLIFIC_CG5.csv")
cg5_prolific <- cg5_prolific[!duplicated(cg5_prolific$personid, fromLast = TRUE),]

cg6_prolific <- read_csv2("data/T12_CG/PROLIFIC_CG6.csv")
cg6_prolific <- cg6_prolific[!duplicated(cg6_prolific$personid, fromLast = TRUE),]


#### Emotional resilience group (ER) ####

er1_prolific <- read_csv2("data/T12_ER/PROLIFIC_ER1.csv")
er1_prolific <- er1_prolific[!duplicated(er1_prolific$personid, fromLast = TRUE),]

er2_prolific <- read_csv2("data/T12_ER/PROLIFIC_ER2.csv")
er2_prolific <- er2_prolific[!duplicated(er2_prolific$personid, fromLast = TRUE),]

# technical error for participant with prolific id: 63654ad26d8486ac6e2c938c
## rueckblick_1 = !is.na(), rueckblick_2 = 2, rueckblick_3 = 1, rueckblick_4 = 2, rueckblick_5 = 1, rueckblick_6 = 4
se2_prolific1 <- subset(er2_prolific, subset = (prolific1 == "63654ad26d8486ac6e2c938c"))

names(se2_prolific1)[names(se2_prolific1) %in% 
                       c("rueckblick_1_ER", "rueckblick_2_ER", "rueckblick_3_ER", 
                         "rueckblick_4_ER", "rueckblick_5_ER", "rueckblick_6_ER" )] <-
                       c("rueckblick_1_SE", "rueckblick_2_SE", "rueckblick_3_SE", 
                         "rueckblick_4_SE", "rueckblick_5_SE", "rueckblick_6_SE")

se2_prolific1$select_excercises01 <- NA
se2_prolific1$select_excercises01a <- NA


er3_prolific <- read_csv2("data/T12_ER/PROLIFIC_ER3.csv")
er3_prolific <- er3_prolific[!duplicated(er3_prolific$personid, fromLast = TRUE),]

er4_prolific <- read_csv2("data/T12_ER/PROLIFIC_ER4.csv")
er4_prolific <- er4_prolific[!duplicated(er4_prolific$personid, fromLast = TRUE),]

er5_prolific <- read_csv2("data/T12_ER/PROLIFIC_ER5.csv")
er5_prolific <- er5_prolific[!duplicated(er5_prolific$personid, fromLast = TRUE),]

er6_prolific <- read_csv2("data/T12_ER/PROLIFIC_ER6.csv")
er6_prolific <- er6_prolific[!duplicated(er6_prolific$personid, fromLast = TRUE),]


#### Social engagement group (SE) ####

se1_prolific <- read_csv2("data/T12_SE/PROLIFIC_SE1.csv")
se1_prolific_x <- read_csv2("data/T12_SE/PROLIFIC_SE1_x.csv")
se1_prolific <- bind_rows(se1_prolific, se1_prolific_x) %>% distinct()
rm(se1_prolific_x)

se1_prolific <- se1_prolific[!duplicated(se1_prolific$personid, fromLast = TRUE),]

se2_prolific <- read_csv2("data/T12_SE/PROLIFIC_SE2.csv")
se2_prolific_x <- read_csv2("data/T12_SE/PROLIFIC_SE2_x.csv")
se2_prolific <- bind_rows(se2_prolific, se2_prolific_x) %>% distinct()
rm(se2_prolific_x)

names(se2_prolific)[names(se2_prolific) %in% 
                      c("rueckblick_6_SE", "rueckblick_5_SE")] <-
  c("rueckblick_5_SE", "rueckblick_6_SE")

se2_prolific1 <- se2_prolific1 %>%
  relocate(c(prolific_quest,prolific1,prolific ), .after = personid)

se2_prolific2 <- rbind(se2_prolific, se2_prolific1)
se2_prolific <- se2_prolific2
se2_prolific <- se2_prolific[!duplicated(se2_prolific$personid, fromLast = TRUE),]
rm(se2_prolific1, se2_prolific2)

se3_prolific <- read_csv2("data/T12_SE/PROLIFIC_SE3.csv")
se3_prolific_x <- read_csv2("data/T12_SE/PROLIFIC_SE3_x.csv")
se3_prolific <- bind_rows(se3_prolific, se3_prolific_x) %>% distinct()
rm(se3_prolific_x)
se3_prolific <- se3_prolific[!duplicated(se3_prolific$personid, fromLast = TRUE),]
names(se3_prolific)[names(se3_prolific) %in% 
                      c("rueckblick_6_SE", "rueckblick_5_SE")] <-
  c("rueckblick_5_SE", "rueckblick_6_SE")

se4_prolific <- read_csv2("data/T12_SE/PROLIFIC_SE4.csv")
se4_prolific_x <- read_csv2("data/T12_SE/PROLIFIC_SE4_x.csv")
se4_prolific <- bind_rows(se4_prolific, se4_prolific_x) %>% distinct()
rm(se4_prolific_x)
se4_prolific <- se4_prolific[!duplicated(se4_prolific$personid, fromLast = TRUE),]
names(se4_prolific)[names(se4_prolific) %in% 
                      c("rueckblick_6_SE", "rueckblick_5_SE")] <-
  c("rueckblick_5_SE", "rueckblick_6_SE")

se5_prolific <- read_csv2("data/T12_SE/PROLIFIC_SE5.csv")
se5_prolific_x <- read_csv2("data/T12_SE/PROLIFIC_SE5_x.csv")
se5_prolific <- bind_rows(se5_prolific, se5_prolific_x) %>% distinct()
rm(se5_prolific_x)
se5_prolific <- se5_prolific[!duplicated(se5_prolific$personid, fromLast = TRUE),]
names(se5_prolific)[names(se5_prolific) %in% 
                      c("rueckblick_6_SE", "rueckblick_5_SE")] <-
  c("rueckblick_5_SE", "rueckblick_6_SE")


se6_prolific <- read_csv2("data/T12_SE/PROLIFIC_SE6.csv")
se6_prolific_x <- read_csv2("data/T12_SE/PROLIFIC_SE6_x.csv")
se6_prolific <- bind_rows(se2_prolific, se6_prolific_x) %>% distinct()
rm(se6_prolific_x)
se6_prolific <- se6_prolific[!duplicated(se6_prolific$personid, fromLast = TRUE),]
names(se6_prolific)[names(se2_prolific) %in% 
                      c("rueckblick_6_SE", "rueckblick_5_SE")] <-
  c("rueckblick_5_SE", "rueckblick_6_SE")

### Time2 ####

df2_prolific <- read_csv2("data/T20/PROLIFIC_T2_01_MainStudy.csv")
df2_prolific_x <- read_csv2("data/T20/PROLIFIC_T2_01_MainStudy_x.csv")
df2_prolific <- bind_rows(df2_prolific, df2_prolific_x) %>% distinct()
rm(df2_prolific_x)

cg7_prolific <- df2_prolific[, names(df2_prolific) %in% c("created_cg7", "ended_cg7", "personid", "prolific", "last_week01", "activities_week6", "activities_week60", "ok")]
cg7_prolific <- cg7_prolific[!duplicated(cg7_prolific$personid, fromLast = TRUE),]

er7_prolific <- df2_prolific[, names(df2_prolific) %in% c("created_er7", "ended_er7", "personid", "prolific", "rueckblick_1_ER", "rueckblick_2_ER", "rueckblick_3_ER", "rueckblick_4_ER", "rueckblick_5_ER", "rueckblick_6_ER", "challenges_insgesamt_ER", "ok")]
er7_prolific <- er7_prolific[!duplicated(er7_prolific$personid, fromLast = TRUE),]

se7_prolific <- df2_prolific[, names(df2_prolific) %in% c("created_se7", "ended_se7", "personid", "prolific", "rueckblick_1_SE", "rueckblick_2_SE", "rueckblick_3_SE", "rueckblick_4_SE", "rueckblick_5_SE", "rueckblick_6_SE", "challenges_insgesamt_SE", "ok")]
se7_prolific <- se7_prolific[!duplicated(se7_prolific$personid, fromLast = TRUE),]


### Time3 ####

#### BESSI T3
df3_bessi <- read_csv2("data/T30/PROLIFIC_T3_2_BESSI_MainStudy.csv")
df3_bessi$participated_t3 <- ifelse(!is.na(df3_bessi$bessi_1_t3), 1, 0)

#### BFI T3
df3_bfi <- read_csv2("data/T30/PROLIFIC_T3_3_BFI_MainStudy.csv")

#### NARQ T3
df3_narq <- read.csv2("data/T30/PROLIFIC_T3_4_NARC_MainStudy.csv")

#### PANAS T3
df3_swb <- read_csv2("data/T30/PROLIFIC_T3_5_PANAS_MainStudy.csv")


# Code to check which IDs are duplicates
#n_occur <- data.frame(table(df3_narq$personid))
#n_occur[n_occur$Freq > 1,]
#rm(n_occur)

# 1 Data preparation ####
## 1A Remove own participation (pre-testing): personid: "_m" ####
### and data where problems occurred during the data collection process ###
df1_prolific <- df1_prolific[!(df1_prolific$personid %in% 
                             c("_m", "GEK-iM8vc_m")), ]

df1_prolific <- df1_prolific[!is.na(df1_prolific$prolific), ]

# keep participation with greater iteration: 652fd7a6033e9f0fa4a1cf79; 664267721ac950de34c0a730, 6914cf2ef55a627179db9e49, 69357677dfdffc105714571a
df1_prolific <- df1_prolific[!duplicated(df1_prolific$prolific, fromLast = TRUE),]


#n_occur <- data.frame(table(df1_prolific$prolific))
#n_occur[n_occur$Freq > 1,]
#rm(n_occur)


### Before six weeks ####

df_prolific <- df_prolific[!(df_prolific$personid %in%
                         c("_m", "")), ]

df_prolific <- df_prolific[!is.na(df_prolific$prolific), ]

df_prolific <- subset(df_prolific, !(personid == "colorfulL_m"))


### Six weeks ####
#### CG ####

cg1_prolific <- cg1_prolific[!(cg1_prolific$personid %in%
               c("_m", "")), ]

cg2_prolific <- cg2_prolific[!(cg2_prolific$personid %in%
                                 c("_m", "")), ]

cg3_prolific <- cg3_prolific[!(cg3_prolific$personid %in%
                                 c("_m", "")), ]

cg4_prolific <- cg4_prolific[!(cg4_prolific$personid %in%
                                 c("_m", "")), ]

cg5_prolific <- cg5_prolific[!(cg5_prolific$personid %in%
                                 c("_m", "")), ]

cg6_prolific <- cg6_prolific[!(cg6_prolific$personid %in%
                                 c("_m", "")), ]

cg7_prolific <- cg7_prolific[!(cg7_prolific$personid %in%
                                 c("_m", "")), ]
cg7_prolific <- cg7_prolific[!is.na(cg7_prolific$created_cg7), ]


#### ER ####

er1_prolific <- er1_prolific[!(er1_prolific$personid %in%
                                 c("_m", "")), ]

er2_prolific <- er2_prolific[!(er2_prolific$personid %in%
                                 c("_m", "")), ]

er3_prolific <- er3_prolific[!(er3_prolific$personid %in%
                                 c("_m", "")), ]

er4_prolific <- er4_prolific[!(er4_prolific$personid %in%
                                 c("_m", "")), ]

er5_prolific <- er5_prolific[!(er5_prolific$personid %in%
                                 c("_m", "")), ]

er6_prolific <- er6_prolific[!(er6_prolific$personid %in%
                                 c("_m", "")), ]

er7_prolific <- er7_prolific[!(er7_prolific$personid %in%
                                 c("_m", "")), ]
er7_prolific <- er7_prolific[!is.na(er7_prolific$created_er7), ]


#### SE ####

se1_prolific <- se1_prolific[!(se1_prolific$personid %in%
                                 c("_m", "")), ]

se2_prolific <- se2_prolific[!(se2_prolific$personid %in%
                                 c("_m", "")), ]

se3_prolific <- se3_prolific[!(se3_prolific$personid %in%
                                 c("_m", "")), ]

se4_prolific <- se4_prolific[!(se4_prolific$personid %in%
                                 c("_m", "")), ]

se5_prolific <- se5_prolific[!(se5_prolific$personid %in%
                                 c("_m", "")), ]

se6_prolific <- se6_prolific[!(se6_prolific$personid %in%
                                 c("_m", "")), ]

se7_prolific <- se7_prolific[!(se7_prolific$personid %in%
                                 c("_m", "")), ]
se7_prolific <- se7_prolific[!is.na(se7_prolific$created_se7), ]

### Time2 ####
df2_prolific <- df2_prolific[!is.na(df2_prolific$prolific), ]


### keep second participation: prolific =  60f2c01eda767e48b6c2830a, 650ee297398c1bbc2fc5af4e, 65b13e1b25246bdba4ae9fc1, 65d0ee64fe7a391178ae4e73, 6651a430f62ba82f71f6af36, 672de740634811556caf93f8
df2_prolific <- df2_prolific[!duplicated(df2_prolific$personid, fromLast = TRUE),]

### remove variables of week7 of each intervention group
df2_prolific <- 
  df2_prolific[, !(names(df2_prolific)) %in% 
                 c("created_cg7", "ended_cg7", "last_week01", "activities_week6", "activities_week60",
                 
                   "created_er7", "ended_er7", "rueckblick_1_ER", "rueckblick_2_ER", "rueckblick_3_ER",
                   "rueckblick_4_ER", "rueckblick_5_ER", "rueckblick_6_ER", "challenges_insgesamt_ER", 
                   
                   "created_se7", "ended_se7", "rueckblick_1_SE", "rueckblick_2_SE", "rueckblick_3_SE",
                   "rueckblick_4_SE", "rueckblick_5_SE", "rueckblick_6_SE", "challenges_insgesamt_SE")]

### Time3 ####
###not important yet

## 1B Rename variables ####
### BESSI####
#### BESSI Time 1 ####
df1_prolific <- df1_prolific %>% rename(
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
df2_prolific <- df2_prolific %>% rename(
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
#df3_prolific <- df3_prolific %>% rename(
#  SE_lead1_t3 = bessi_1_t3,
#  CO_empa1_t3 = bessi_2_t3,
#  SM_time1_t3 = bessi_3_t3,
#  IN_curi1_t3 = bessi_4_t3,
#  ER_stre1_t3 = bessi_5_t3,
#  SM_orga1_t3 = bessi_6_t3,
#  SM_ener1_t3 = bessi_7_t3,
#  CO_tru1_t3 = bessi_8_t3,
#  SM_cons1_t3 = bessi_9_t3,
#  refl1_t3 = bessi_10_t3,
#  ER_opti1_t3 =  bessi_11_t3,
#  SM_tafo1_t3 =  bessi_12_t3,
#  SE_pers1_t3 =  bessi_13_t3,
#  CO_soha1_t3 =  bessi_14_t3,
#  SM_deta1_t3 =  bessi_15_t3,
#  IN_crea1_t3 =  bessi_16_t3,
#  SE_expr1_t3 =  bessi_17_t3,
#  SM_rule1_t3 =  bessi_18_t3,
#  adap1_t3 =  bessi_19_t3,
#  ER_angm1_t3 =  bessi_20_t3,
#  SM_resp1_t3 =  bessi_21_t3,
#  IN_info1_t3 =  bessi_22_t3,
#  CO_team1_t3 =  bessi_23_t3,
#  SM_goal1_t3 =  bessi_24_t3,
#  SE_conv1_t3 =  bessi_25_t3,
#  ER_conf1_t3 =  bessi_26_t3,
#  SM_deci1_t3 =  bessi_27_t3,
#  IN_art1_t3 =  bessi_28_t3,
#  CO_inte1_t3 =  bessi_29_t3,
#  ER_impu1_t3 =  bessi_30_t3,
#  SM_inde1_t3 =  bessi_31_t3,
#  IN_cult1_t3 =  bessi_32_t3,
  
#  SE_lead2_t3 = bessi_33_t3,
#  CO_empa2_t3 = bessi_34_t3,
#  SM_time2_t3 = bessi_35_t3,
#  IN_curi2_t3 = bessi_36_t3,
#  ER_stre2_t3 = bessi_37_t3,
#  SM_orga2_t3 = bessi_38_t3,
#  SM_ener2_t3 = bessi_39_t3,
#  CO_tru2_t3 = bessi_40_t3,
#  SM_cons2_t3 = bessi_41_t3,
#  refl2_t3 = bessi_42_t3,
#  ER_opti2_t3 = bessi_43_t3,
#  SM_tafo2_t3 = bessi_44_t3,
#  SE_pers2_t3 = bessi_45_t3,
#  CO_soha2_t3 = bessi_46_t3,
#  SM_deta2_t3 = bessi_47_t3,
#  IN_crea2_t3 = bessi_48_t3,
#  SE_expr2_t3 = bessi_49_t3,
#  SM_rule2_t3 = bessi_50_t3,
#  adap2_t3 = bessi_51_t3,
#  ER_angm2_t3 = bessi_52_t3,
#  SM_resp2_t3 = bessi_53_t3,
#  IN_info2_t3 = bessi_54_t3,
#  CO_team2_t3 = bessi_55_t3,
#  SM_goal2_t3 = bessi_56_t3,
#  SE_conv2_t3 = bessi_57_t3,
#  ER_conf2_t3 = bessi_58_t3,
#  SM_deci2_t3 = bessi_59_t3,
#  IN_art2_t3 = bessi_60_t3,
#  CO_inte2_t3 = bessi_61_t3,
#  ER_impu2_t3 = bessi_62_t3,
#  SM_inde2_t3 = bessi_63_t3,
#  IN_cult2_t3 = bessi_64_t3,
  
#  SE_lead3_t3 = bessi_65_t3,
#  CO_empa3_t3= bessi_66_t3,
#  SM_time3_t3 = bessi_67_t3,
#  IN_curi3_t3 = bessi_68_t3,
#  ER_stre3_t3 = bessi_69_t3,
#  SM_orga3_t3 = bessi_70_t3,
#  SM_ener3_t3 = bessi_71_t3,
#  CO_tru3_t3 = bessi_72_t3,
#  SM_cons3_t3 = bessi_73_t3,
#  refl3_t3 = bessi_74_t3,
#  ER_opti3_t3 = bessi_75_t3,
#  SM_tafo3_t3 = bessi_76_t3,
#  SE_pers3_t3 = bessi_77_t3,
#  CO_soha3_t3 = bessi_78_t3,
#  SM_deta3_t3 = bessi_79_t3,
#  IN_crea3_t3 = bessi_80_t3,
#  SE_expr3_t3 = bessi_81_t3,
#  SM_rule3_t3 = bessi_82_t3,
#  adap3_t3 = bessi_83_t3,
#  ER_angm3_t3 = bessi_84_t3,
#  SM_resp3_t3 = bessi_85_t3,
#  IN_info3_t3 = bessi_86_t3,
#  CO_team3_t3 = bessi_87_t3,
#  SM_goal3_t3 = bessi_88_t3,
#  SE_conv3_t3 = bessi_89_t3,
#  ER_conf3_t3 = bessi_90_t3,
#  SM_deci3_t3 = bessi_91_t3,
#  IN_art3_t3 = bessi_92_t3,
#  CO_inte3_t3 = bessi_93_t3,
#  ER_impu3_t3 = bessi_94_t3,
#  SM_inde3_t3 = bessi_95_t3,
#  IN_cult3_t3 = bessi_96_t3,
  
#  SE_lead4_t3 = bessi_97_t3,
#  CO_empa4_t3  = bessi_98_t3,
#  SM_time4_t3  = bessi_99_t3,
#  IN_curi4_t3 = bessi_100_t3,
#  ER_stre4_t3 = bessi_101_t3,
#  SM_orga4_t3 = bessi_102_t3,
#  SM_ener4_t3 = bessi_103_t3,
#  CO_tru4_t3 = bessi_104_t3,
#  SM_cons4_t3 = bessi_105_t3,
#  refl4_t3 = bessi_106_t3,
#  ER_opti4_t3 = bessi_107_t3,
#  SM_tafo4_t3 = bessi_108_t3,
#  SE_pers4_t3 = bessi_109_t3,
#  CO_soha4_t3 = bessi_110_t3,
#  SM_deta4_t3 = bessi_111_t3,
#  IN_crea4_t3 = bessi_112_t3,
#  SE_expr4_t3 = bessi_113_t3,
#  SM_rule4_t3 = bessi_114_t3,
#  adap4_t3 = bessi_115_t3,
#  ER_angm4_t3 = bessi_116_t3,
#  SM_resp4_t3 = bessi_117_t3,
#  IN_info4_t3  = bessi_118_t3,
#  CO_team4_t3 = bessi_119_t3,
#  SM_goal4_t3 = bessi_120_t3,
#  SE_conv4_t3 = bessi_121_t3,
#  ER_conf4_t3 = bessi_122_t3,
#  SM_deci4_t3 = bessi_123_t3,
#  IN_art4_t3 = bessi_124_t3,
#  CO_inte4_t3 = bessi_125_t3,
#  ER_impu4_t3  = bessi_126_t3,
#  SM_inde4_t3 = bessi_127_t3,
#  IN_cult4_t3 = bessi_128_t3,
#  
#  SE_lead5_t3 = bessi_129_t3,
#  CO_empa5_t3 = bessi_130_t3,
#  SM_time5_t3 = bessi_131_t3,
#  IN_curi5_t3 = bessi_132_t3,
#  ER_stre5_t3 = bessi_133_t3,
#  SM_orga5_t3 = bessi_134_t3,
#  SM_ener5_t3 = bessi_135_t3,
#  CO_tru5_t3 = bessi_136_t3,
#  SM_cons5_t3 = bessi_137_t3,
#  refl5_t3 = bessi_138_t3,
#  ER_opti5_t3 = bessi_139_t3,
#  SM_tafo5_t3 = bessi_140_t3,
#  SE_pers5_t3 = bessi_141_t3,
#  CO_soha5_t3 = bessi_142_t3,
#  SM_deta5_t3 = bessi_143_t3,
#  IN_crea5_t3 = bessi_144_t3,
#  SE_expr5_t3 = bessi_145_t3,
#  SM_rule5_t3 = bessi_146_t3,
#  adap5_t3 = bessi_147_t3,
#  ER_angm5_t3 = bessi_148_t3,
#  SM_resp5_t3 = bessi_149_t3,
#  IN_info5_t3 = bessi_150_t3,
#  CO_team5_t3 = bessi_151_t3,
#  SM_goal5_t3 = bessi_152_t3,
#  SE_conv5_t3 = bessi_153_t3,
#  ER_conf5_t3 = bessi_154_t3,
#  SM_deci5_t3 = bessi_155_t3,
#  IN_art5_t3 = bessi_156_t3,
#  CO_inte5_t3 = bessi_157_t3,
#  ER_impu5_t3 = bessi_158_t3,
#  SM_inde5_t3 = bessi_159_t3,
#  IN_cult5_t3 = bessi_160_t3,
#  
#  SE_lead6_t3 = bessi_161_t3,
#  CO_empa6_t3 = bessi_162_t3,
#  SM_time6_t3 = bessi_163_t3,
#  IN_curi6_t3 = bessi_164_t3,
#  ER_stre6_t3 = bessi_165_t3,
#  SM_orga6_t3 = bessi_166_t3,
#  SM_ener6_t3 = bessi_167_t3,
#  CO_tru6_t3 = bessi_168_t3,
#  SM_cons6_t3 = bessi_169_t3,
#  refl6_t3 = bessi_170_t3,
#  ER_opti6_t3 = bessi_171_t3,
#  SM_tafo6_t3 = bessi_172_t3,
#  SE_pers6_t3 = bessi_173_t3,
#  CO_soha6_t3 = bessi_174_t3,
#  SM_deta6_t3 = bessi_175_t3,
#  IN_crea6_t3 = bessi_176_t3,
#  SE_expr6_t3 = bessi_177_t3,
#  SM_rule6_t3 = bessi_178_t3,
#  adap6_t3 = bessi_179_t3,
#  ER_angm6_t3 = bessi_180_t3,
#  SM_resp6_t3 = bessi_181_t3,
#  IN_info6_t3 = bessi_182_t3,
#  CO_team6_t3 = bessi_183_t3,
#  SM_goal6_t3 = bessi_184_t3,
#  SE_conv6_t3 = bessi_185_t3,
#  ER_conf6_t3 = bessi_186_t3,
#  SM_deci6_t3 = bessi_187_t3,
#  IN_art6_t3 = bessi_188_t3,
#  CO_inte6_t3 = bessi_189_t3,
#  ER_impu6_t3 = bessi_190_t3,
#  SM_inde6_t3 = bessi_191_t3,
#  IN_cult6_t3 = bessi_192_t3
#)

### BFI-2 and self-esteem ####
#### BFI-2 Time 1 ####
df1_prolific <- df1_prolific %>% rename(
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

df2_prolific <- df2_prolific %>% rename(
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
#df3_prolific <- df3_prolific %>% rename(
#  EX_so1_t3 = BFI_1_t3,
#  AG_comp1_t3 = BFI_2_t3,
#  CSN_org1_t3_R = BFI_3_R_t3, #
#  NE_anx1_t3_R = BFI_4_R_t3, #
#  OPN_aest1_t3_R = BFI_5_R_t3, #
#  EX_ass1_t3 = BFI_6_t3,
#  AG_resp1_t3 = BFI_7_t3,
#  CSN_prod1_t3_R = BFI_8_R_t3, #
#  NE_depr1_t3_R = BFI_9_R_t3, #
#  OPN_curi1_t3 = BFI_10_t3,
#  EX_ener1_t3_R = BFI_11_R_t3, #
#  AG_tru1_t3_R = BFI_12_R_t3, #
#  CSN_resp1_t3 = BFI_13_t3,
#  NE_emo1_t3 = BFI_14_t3,
#  OPN_creat1_t3 = BFI_15_t3,
#  
#  EX_so2_t3_R = BFI_16_R_t3, #
#  AG_comp2_t3_R = BFI_17_R_t3, #
#  CSN_org2_t3 = BFI_18_t3,
#  NE_anx2_t3 = BFI_19_t3,
#  OPN_aest2_t3 = BFI_20_t3,
#  EX_ass2_t3 = BFI_21_t3,
#  AG_resp2_t3_R = BFI_22_R_t3, #
#  CSN_prod2_t3_R = BFI_23_R_t3, #
#  NE_depr2_t3_R = BFI_24_R_t3, #
#  OPN_curi2_t3_R = BFI_25_R_t3, #
#  EX_ener2_t3_R = BFI_26_R_t3, #
#  AG_tru2_t3 = BFI_27_t3,
#  CSN_resp2_t3_R = BFI_28_R_t3, #
#  NE_emo2_t3_R = BFI_29_R_t3, #
#  OPN_creat2_t3_R = BFI_30_R_t3, #
#  
#  EX_so3_t3_R = BFI_31_R_t3, #
#  AG_comp3_t3 = BFI_32_t3,
#  CSN_org3_t3 = BFI_33_t3,
#  NE_anx3_t3 = BFI_34_t3,
#  OPN_aest3_t3 = BFI_35_t3,
#  EX_ass3_t3_R = BFI_36_R_t3, #
#  AG_resp3_t3_R = BFI_37_R_t3, #
#  CSN_prod3_t3 = BFI_38_t3,
#  NE_depr3_t3 = BFI_39_t3,
#  OPN_curi3_t3 = BFI_40_t3,
#  EX_ener3_t3 = BFI_41_t3,
#  AG_tru3_t3_R = BFI_42_R_t3, #
#  CSN_resp3_t3 = BFI_43_t3,
#  NE_emo3_t3_R = BFI_44_R_t3, #
#  OPN_creat3_t3_R = BFI_45_R_t3, #
#  
#  EX_so4_t3 = BFI_46_t3,
#  AG_comp4_t3_R = BFI_47_R_t3, #
#  CSN_org4_t3_R = BFI_48_R_t3, #
#  NE_anx4_t3_R = BFI_49_R_t3, #
#  OPN_aest4_t3_R = BFI_50_R_t3, #
#  EX_ass4_t3_R = BFI_51_R_t3, #
#  AG_resp4_t3 = BFI_52_t3,
#  CSN_prod4_t3 = BFI_53_t3,
#  NE_depr4_t3 = BFI_54_t3,
#  OPN_curi4_t3_R = BFI_55_R_t3, #
#  EX_ener4_t3 = BFI_56_t3,
#  AG_tru4_t3 = BFI_57_t3,
#  CSN_resp4_t3_R = BFI_58_R_t3, #
#  NE_emo4_t3 = BFI_59_t3,
#  OPN_creat4_t3 = BFI_60_t3,
#  
#  SE1_t3_R = SE1_R_t3, #
#  SE2_t3 = SE2_t3,
#  SE3_t3 = SE3_t3
#)


### Perfectionism ####

df1_prolific <- df1_prolific %>% rename(P1_t1 = P1, P2_t1_R = P2_R, P3_t1_R = P3_R, P4_t1 = P4, P5_t1 = P5, P6_t1 = P6, P7_t1 = P7, P8_t1 = P8)

### UMS6 ####

df1_prolific <- df1_prolific %>% 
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
df1_prolific <- df1_prolific %>% 
                rename(NC_ADM1_t1 = NC_ADM1, NC_ADM2_t1 = NC_ADM2, NC_ADM3_t1 = NC_ADM3, 
                       NC_RIV1_t1 = NC_RIV1, NC_RIV2_t1 = NC_RIV2, NC_RIV3_t1 = NC_RIV3)

#### Time2 ####
df2_prolific <- df2_prolific %>% 
                rename(NC_ADM1_t2 = NC_ADM1, NC_ADM2_t2 = NC_ADM2, NC_ADM3_t2 = NC_ADM3,
                       NC_RIV1_t2 = NC_RIV1, NC_RIV2_t2 = NC_RIV2, NC_RIV3_t2 = NC_RIV3)

#### Time3 ####
#### the NARQ items at T3 have already appropriate names

### Current and optimal skill levels ####
df_prolific <- df_prolific %>%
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
df_list_raw <- list(df1_prolific, 
                    df_prolific,
                    cg1_prolific, cg2_prolific, cg3_prolific, cg4_prolific, cg5_prolific, cg6_prolific,
                    er1_prolific, er2_prolific, er3_prolific, er4_prolific, er5_prolific, er6_prolific,
                    se1_prolific, se2_prolific, se3_prolific, se4_prolific, se5_prolific, se6_prolific,
                    df2_prolific)


## 1C Remove some variables, add suffix and change order ####
### Time1 ####

df1_prolific <- df1_prolific[, -c(1:4,6,8)]
colnames(df1_prolific)[c(1:2)] <- paste(colnames(df1_prolific)[c(1:2)], "t1", sep = "_")
df1_prolific <- subset(df1_prolific, subset = !is.na(SE_lead1_t1))

#
df1_prolific <- df1_prolific %>%
  relocate(c(created_demogr_t1,ended_demogr_t1 ), .before = personid) %>%
  relocate(c(created_bessi_t1, ended_bessi_t1 ), .before = BESSI_check1) %>% 
  relocate(c(created_ums_t1, ended_ums_t1 ), .before = M_PW3_t1) %>% 
  relocate(c(created_bfi_t1, ended_bfi_t1 ), .before = EX_so1_t1) %>%
  relocate(c(created_perf_t1, ended_perf_t1 ), .before = P1_t1) %>%
  relocate(c(created_swb_t1, ended_swb_t1 ), .before = PA1_t1)
  
df1_prolific <- df1_prolific[ , !(names(df1_prolific) %in% c("mail1", "return_code", "ok")) ]


### Before six weeks ####
df_prolific <- df_prolific[, -c(1:4,6,8)]
colnames(df_prolific)[c(1:2)] <- paste(colnames(df_prolific)[c(1:2)], "edu", sep = "_")

df_prolific <- df_prolific %>%
  relocate(c(created_prior,ended_prior ), .before = personid) %>%
  relocate(c(created_pers_edu, ended_pers_edu ), .before = feed_personality) %>% 
  relocate(c(created_skills_edu, ended_skills_edu), .before = feed_skills) %>% 
  relocate(c(created_quiz, ended_quiz ), .after = feed_skills) %>%
  relocate(c(created_group, ended_group), .before = group_selection)

df_prolific <- df_prolific[ , !(names(df_prolific) %in% c("mail1", "return_code", "ok")) ]
df_prolific <- subset(df_prolific, subset = !is.na(ended_prior))
#sum(duplicated(df_prolific$personid))

#### Six weeks ####
##### CG preparation and combination ####
## Week 1
cg1_prolific <- cg1_prolific[, -c(1:4,6,8)]
colnames(cg1_prolific)[c(1:2)] <- paste(colnames(cg1_prolific)[c(1:2)], "w1", sep = "_")
#cg1_prolific$prolific <- ifelse(cg1_prolific$prolific_quest == 2, cg1_prolific$prolific1, cg1_prolific$prolific)
cg1_prolific <- cg1_prolific[ , !(names(cg1_prolific) %in% c("prolific", "ok", "prolific1", "prolific_quest")) ]
colnames(cg1_prolific)[c(4:5)] <- paste(colnames(cg1_prolific)[c(4:5)], "cg1", sep = "_")
colnames(cg1_prolific) <- gsub("week[0-9]+", "week", colnames(cg1_prolific))
cg1_prolific <- subset(cg1_prolific, subset = !is.na(ended_w1))
cg1_prolific <- subset(cg1_prolific, subset = !is.na(activities_cg1))
sum(duplicated(cg1_prolific))

## Week 2
cg2_prolific <- cg2_prolific[, -c(1:4,6,8)]
colnames(cg2_prolific)[c(1:2)] <- paste(colnames(cg2_prolific)[c(1:2)], "w2", sep = "_")
#cg2_prolific$prolific <- ifelse(cg2_prolific$prolific_quest == 2, cg2_prolific$prolific1, cg2_prolific$prolific)
cg2_prolific <- cg2_prolific[ , !(names(cg2_prolific) %in% c("prolific", "ok", "prolific1", "prolific_quest")) ]
colnames(cg2_prolific)[c(4:5)] <- paste(colnames(cg2_prolific)[c(4:5)], "cg2", sep = "_")
colnames(cg2_prolific) <- gsub("week[0-9]+", "week", colnames(cg2_prolific))
names(cg2_prolific)[names(cg2_prolific) =="last_week_cg2"] <- "last_week2"
sum(duplicated(cg2_prolific))

## Week 3
cg3_prolific <- cg3_prolific[, -c(1:4,6,8)]
colnames(cg3_prolific)[c(1:2)] <- paste(colnames(cg3_prolific)[c(1:2)], "w3", sep = "_")
#cg3_prolific$prolific <- ifelse(cg3_prolific$prolific_quest == 2, cg3_prolific$prolific1, cg3_prolific$prolific)
cg3_prolific <- cg3_prolific[ , !(names(cg3_prolific) %in% c("prolific", "ok", "prolific1", "prolific_quest")) ]
colnames(cg3_prolific)[c(4:5)] <- paste(colnames(cg3_prolific)[c(4:5)], "cg3", sep = "_")
colnames(cg3_prolific) <- gsub("week[0-9]+", "week", colnames(cg3_prolific))
names(cg3_prolific)[names(cg3_prolific) =="last_week_cg3"] <- "last_week3"
sum(duplicated(cg3_prolific))

## Week 4
cg4_prolific <- cg4_prolific[, -c(1:4,6,8)]
colnames(cg4_prolific)[c(1:2)] <- paste(colnames(cg4_prolific)[c(1:2)], "w4", sep = "_")
#cg4_prolific$prolific <- ifelse(cg4_prolific$prolific_quest == 2, cg4_prolific$prolific1, cg4_prolific$prolific)
cg4_prolific <- cg4_prolific[ , !(names(cg4_prolific) %in% c("prolific", "ok", "prolific1", "prolific_quest")) ]
colnames(cg4_prolific)[c(4:5)] <- paste(colnames(cg4_prolific)[c(4:5)], "cg4", sep = "_")
colnames(cg4_prolific) <- gsub("week[0-9]+", "week", colnames(cg4_prolific))
names(cg4_prolific)[names(cg4_prolific) =="last_week_cg4"] <- "last_week4"
sum(duplicated(cg4_prolific))

## Week 5
cg5_prolific <- cg5_prolific[, -c(1:4,6,8)]
colnames(cg5_prolific)[c(1:2)] <- paste(colnames(cg5_prolific)[c(1:2)], "w5", sep = "_")
#cg5_prolific$prolific <- ifelse(cg5_prolific$prolific_quest == 2, cg5_prolific$prolific1, cg5_prolific$prolific)
cg5_prolific <- cg5_prolific[ , !(names(cg5_prolific) %in% c("prolific", "ok", "prolific1", "prolific_quest")) ]
colnames(cg5_prolific)[c(4:5)] <- paste(colnames(cg5_prolific)[c(4:5)], "cg5", sep = "_")
colnames(cg5_prolific) <- gsub("week[0-9]+", "week", colnames(cg5_prolific))
names(cg5_prolific)[names(cg5_prolific) =="last_week_cg5"] <- "last_week5"
sum(duplicated(cg5_prolific))

## Week 6
cg6_prolific <- cg6_prolific[, -c(1:4,6,8)]
colnames(cg6_prolific)[c(1:2)] <- paste(colnames(cg6_prolific)[c(1:2)], "w6", sep = "_")
#cg6_prolific$prolific <- ifelse(cg6_prolific$prolific_quest == 2, cg6_prolific$prolific1, cg6_prolific$prolific)
cg6_prolific <- cg6_prolific[ , !(names(cg6_prolific) %in% c("prolific", "ok", "prolific1", "prolific_quest")) ]
colnames(cg6_prolific)[c(4:5)] <- paste(colnames(cg6_prolific)[c(4:5)], "cg6", sep = "_")
colnames(cg6_prolific) <- gsub("week[0-9]+", "week", colnames(cg6_prolific))
names(cg6_prolific)[names(cg6_prolific) =="last_week_cg6"] <- "last_week6"
sum(duplicated(cg6_prolific))

## Week 7
cg7_prolific <- cg7_prolific %>% 
  relocate(c(created_cg7, ended_cg7, personid, last_week01, activities_week6, activities_week60), .before = prolific)
colnames(cg7_prolific)[c(1:2)] <- c("created_w7", "ended_w7")
cg7_prolific <- cg7_prolific[ , !(names(cg7_prolific) %in% c("prolific", "ok")) ]
colnames(cg7_prolific)[c(4:6)] <- paste(colnames(cg7_prolific)[c(4:6)], "cg7", sep = "_")
colnames(cg7_prolific)[c(4:5)] <- gsub("week[0-9]+", "week", colnames(cg7_prolific)[c(4:5)])
names(cg7_prolific)[6] <- "review_cg"
names(cg7_prolific)[names(cg7_prolific) =="last_week_cg7"] <- "last_week7"
sum(duplicated(cg7_prolific))

## Combine 
df_cg_test <- full_join(cg1_prolific, cg2_prolific, by = "personid")
sum(duplicated(df_cg_test$personid))
df_cg_test <- full_join(df_cg_test, cg3_prolific, by = "personid")
sum(duplicated(df_cg_test$personid))
df_cg_test <- full_join(df_cg_test, cg4_prolific, by = "personid")
sum(duplicated(df_cg_test$personid))
df_cg_test <- full_join(df_cg_test, cg5_prolific, by = "personid")
sum(duplicated(df_cg_test$personid))
df_cg_test <- full_join(df_cg_test, cg6_prolific, by = "personid")
sum(duplicated(df_cg_test$personid))
df_cg_test <- full_join(df_cg_test, cg7_prolific, by = "personid")
sum(duplicated(df_cg_test$personid))

df_list_cg <- list(cg1_prolific, cg2_prolific, cg3_prolific, cg4_prolific, cg5_prolific, cg6_prolific, cg7_prolific)
df_cg_prolific <- reduce(df_list_cg, full_join, by = "personid")

all.equal(df_cg_test, df_cg_prolific)
identical(df_cg_test, df_cg_prolific)

rm(cg1_prolific, cg2_prolific, cg3_prolific, cg4_prolific,
   cg5_prolific, cg6_prolific, cg7_prolific, df_cg_test)

sum(duplicated(df_cg_prolific$personid))

## Making some variables
###### W1 ####
table(!is.na(df_cg_prolific$activities_cg1)) # leisure activities
table(!is.na(df_cg_prolific$activities_week_cg1)) # attendance

###### W2 ####
table(!is.na(df_cg_prolific$last_week2)) 
table(!is.na(df_cg_prolific$activities_week_cg2)) # adherence

df_cg_prolific$quantity_2 <- ifelse(!is.na(df_cg_prolific$activities_week_cg2), 0, NA)
df_cg_prolific$intensity_2 <- ifelse(!is.na(df_cg_prolific$activities_week_cg2), 0, NA)

###### W3 ####
table(!is.na(df_cg_prolific$last_week3))
table(!is.na(df_cg_prolific$activities_week_cg3))

df_cg_prolific$quantity_3 <- ifelse(!is.na(df_cg_prolific$activities_week_cg3), 0, NA)
df_cg_prolific$intensity_3 <- ifelse(!is.na(df_cg_prolific$activities_week_cg3), 0, NA)

###### W4 ####
table(!is.na(df_cg_prolific$last_week4))
table(!is.na(df_cg_prolific$activities_week_cg4))

df_cg_prolific$quantity_4 <- ifelse(!is.na(df_cg_prolific$activities_week_cg4), 0, NA)
df_cg_prolific$intensity_4 <- ifelse(!is.na(df_cg_prolific$activities_week_cg4), 0, NA)

###### W5 ####
table(!is.na(df_cg_prolific$last_week5))
table(!is.na(df_cg_prolific$activities_week_cg5))

df_cg_prolific$quantity_5 <- ifelse(!is.na(df_cg_prolific$activities_week_cg5), 0, NA)
df_cg_prolific$intensity_5 <- ifelse(!is.na(df_cg_prolific$activities_week_cg5), 0, NA)

###### W6 ####
table(!is.na(df_cg_prolific$last_week6))
table(!is.na(df_cg_prolific$activities_week_cg6))

df_cg_prolific$quantity_6 <- ifelse(!is.na(df_cg_prolific$activities_week_cg6), 0, NA)
df_cg_prolific$intensity_6 <- ifelse(!is.na(df_cg_prolific$activities_week_cg6), 0, NA)

###### W7 ####
table(!is.na(df_cg_prolific$last_week7))
table(!is.na(df_cg_prolific$activities_week_cg7))

df_cg_prolific$quantity_7 <- ifelse(!is.na(df_cg_prolific$activities_week_cg7), 0, NA)
df_cg_prolific$intensity_7 <- ifelse(!is.na(df_cg_prolific$activities_week_cg7), 0, NA)

####df_cg_prolific$sum_challenges <- ifelse(!is.na(df_cg_prolific$activities_week_cg7), 0, NA)

## Adherence
df_cg_prolific$adherence <- rowSums(
  !is.na(subset(df_cg_prolific,
                select = c(activities_week_cg1, activities_week_cg2,
                           activities_week_cg3, activities_week_cg4,
                           activities_week_cg5, activities_week_cg6))),
  na.rm = T)


## Quantity of exercises
df_cg_prolific$quantity_exc <- rowMeans(
  subset(df_cg_prolific,
         select = c(quantity_2, quantity_3,
                    quantity_4, quantity_5,
                    quantity_6, quantity_7)),
  na.rm = T)

## Intensity of exercises
df_cg_prolific$intensity_exc <- rowMeans(
  subset(df_cg_prolific,
         select = c(intensity_2, intensity_3,
                    intensity_4, intensity_5,
                    intensity_6, intensity_7)),
  na.rm = T)

#df_cg_prolific <- subset(df_cg, select = -c(quantity_2, quantity_3, quantity_4,
#                                   quantity_5, quantity_6, quantity_7,
#                                   intensity_2, intensity_3, intensity_4,
#                                   intensity_5, intensity_6, intensity_7))


#sum(duplicated(df_cg_prolific$personid))

##### ER preparation and combination ####

## Week 1
er1_prolific <- er1_prolific[, -c(1:4,6, 8)]
colnames(er1_prolific)[c(1:2)] <- paste(colnames(er1_prolific)[c(1:2)], "w1", sep = "_")
#er1_prolific$prolific <- ifelse(er1_prolific$prolific_quest == 2, er1_prolific$prolific1, er1_prolific$prolific)
er1_prolific <- er1_prolific[ , !(names(er1_prolific) %in% c("prolific", "ok", "prolific1", "prolific_quest")) ]

colnames(er1_prolific)[29] <- paste(colnames(er1_prolific)[29], "er1", sep = "_")
er1_quiz_prolific <- er1_prolific[,c(1:28)]
er1_prolific <- er1_prolific[, c(1:3, 29)]
colnames(er1_prolific) <- gsub("(excercises[0-9]+a)", "excercises", colnames(er1_prolific))
er1_prolific <- subset(er1_prolific, subset = !is.na(ended_w1))
er1_quiz_prolific <- subset(er1_quiz_prolific, subset = !is.na(ended_w1))
sum(duplicated(er1_prolific$personid))

## Week 2
er2_prolific <- er2_prolific[, -c(1:4,6,8, 16)]
colnames(er2_prolific)[c(1:2)] <- paste(colnames(er2_prolific)[c(1:2)], "w2", sep = "_")
#er2_prolific$prolific <- ifelse(er2_prolific$prolific_quest == 2, er2_prolific$prolific1, er2_prolific$prolific)
er2_prolific <- er2_prolific[ , !(names(er2_prolific) %in% c("prolific", "ok", "prolific1", "prolific_quest")) ]
colnames(er2_prolific)[c(4:10)] <- paste(colnames(er2_prolific)[c(4:10)], "er2", sep = "_")
colnames(er2_prolific) <- gsub("(excercises[0-9]+a)", "excercises", colnames(er2_prolific))
colnames(er2_prolific) <- gsub("ER_", "", colnames(er2_prolific))
names(er2_prolific)[names(er2_prolific) =="rueckblick_1_er2"] <- "last_week2"
sum(duplicated(er2_prolific$personid))

## Week 3
er3_prolific <- er3_prolific[, -c(1:4,6,8)]
colnames(er3_prolific)[c(1:2)] <- paste(colnames(er3_prolific)[c(1:2)], "w3", sep = "_")
#er3_prolific$prolific <- ifelse(er3_prolific$prolific_quest == 2, er3_prolific$prolific1, er3_prolific$prolific)
er3_prolific <- er3_prolific[ , !(names(er3_prolific) %in% c("prolific", "ok", "prolific1", "prolific_quest")) ]
colnames(er3_prolific)[c(4:10)] <- paste(colnames(er3_prolific)[c(4:10)], "er3", sep = "_")
colnames(er3_prolific) <- gsub("(excercises[0-9]+a)", "excercises", colnames(er3_prolific))
colnames(er3_prolific) <- gsub("ER_", "", colnames(er3_prolific))
names(er3_prolific)[names(er3_prolific) =="rueckblick_1_er3"] <- "last_week3"
sum(duplicated(er3_prolific$personid))

## Week 4
er4_prolific <- er4_prolific[, -c(1:4,6,8)]
colnames(er4_prolific)[c(1:2)] <- paste(colnames(er4_prolific)[c(1:2)], "w4", sep = "_")
#er4_prolific$prolific <- ifelse(er4_prolific$prolific_quest == 2, er4_prolific$prolific1, er4_prolific$prolific)
er4_prolific <- er4_prolific[ , !(names(er4_prolific) %in% c("prolific", "ok", "prolific1", "prolific_quest")) ]
colnames(er4_prolific)[c(4:10)] <- paste(colnames(er4_prolific)[c(4:10)], "er4", sep = "_")
colnames(er4_prolific) <- gsub("ER_", "", colnames(er4_prolific))
names(er4_prolific)[names(er4_prolific) =="rueckblick_1_er4"] <- "last_week4"
sum(duplicated(er4_prolific$personid))

## Week 5
er5_prolific <- er5_prolific[, -c(1:4,6,8)]
colnames(er5_prolific)[c(1:2)] <- paste(colnames(er5_prolific)[c(1:2)], "w5", sep = "_")
#er5_prolific$prolific <- ifelse(er5_prolific$prolific_quest == 2, er5_prolific$prolific1, er5_prolific$prolific)
er5_prolific <- er5_prolific[ , !(names(er5_prolific) %in% c("prolific", "ok", "prolific1", "prolific_quest")) ]
colnames(er5_prolific)[c(4:10)] <- paste(colnames(er5_prolific)[c(4:10)], "er5", sep = "_")
colnames(er5_prolific) <- gsub("ER_", "", colnames(er5_prolific))
names(er5_prolific)[names(er5_prolific) =="rueckblick_1_er5"] <- "last_week5"
sum(duplicated(er5_prolific$personid))

## Week 6
er6_prolific <- er6_prolific[, -c(1:4,6,8)]
colnames(er6_prolific)[c(1:2)] <- paste(colnames(er6_prolific)[c(1:2)], "w6", sep = "_")
#er6_prolific$prolific <- ifelse(er6_prolific$prolific_quest == 2, er6_prolific$prolific1, er6_prolific$prolific)
er6_prolific <- er6_prolific[ , !(names(er6_prolific) %in% c("prolific", "ok", "prolific1", "prolific_quest")) ]
colnames(er6_prolific)[c(4:10)] <- paste(colnames(er6_prolific)[c(4:10)], "er6", sep = "_")
colnames(er6_prolific) <- gsub("ER_", "", colnames(er6_prolific))
names(er6_prolific)[names(er6_prolific) =="rueckblick_1_er6"] <- "last_week6"
sum(duplicated(er6_prolific$personid))

## Week 7
er7_prolific <- er7_prolific %>% 
  relocate(c(created_er7, ended_er7, personid, rueckblick_1_ER, rueckblick_2_ER, rueckblick_3_ER,
             rueckblick_4_ER, rueckblick_5_ER, rueckblick_6_ER, challenges_insgesamt_ER), .before = prolific)

colnames(er7_prolific)[c(1:2)] <- c("created_w7", "ended_w7")
er7_prolific <- er7_prolific[ , !(names(er7_prolific) %in% c("prolific", "ok")) ]

colnames(er7_prolific)[c(4:10)] <- paste(colnames(er7_prolific)[c(4:10)], "er7", sep = "_")
colnames(er7_prolific) <- gsub("ER_", "", colnames(er7_prolific))
colnames(er7_prolific) <- gsub("challenges_insgesamt", "sum_challenges", colnames(er7_prolific))
names(er7_prolific)[names(er7_prolific) =="rueckblick_1_er7"] <- "last_week7"
er7_prolific <- subset(er7_prolific, subset = (personid != "colorfulL_m"))
sum(duplicated(er7_prolific$personid))

## Combine
df_er_test <- full_join(er1_prolific, er2_prolific, by = "personid")
sum(duplicated(df_er_test$personid))
df_er_test <- full_join(df_er_test, er3_prolific, by = "personid")
sum(duplicated(df_er_test$personid))
df_er_test <- full_join(df_er_test, er4_prolific, by = "personid")
sum(duplicated(df_er_test$personid))
df_er_test <- full_join(df_er_test, er5_prolific, by = "personid")
sum(duplicated(df_er_test$personid))
df_er_test <- full_join(df_er_test, er6_prolific, by = "personid")
sum(duplicated(df_er_test$personid))
df_er_test <- full_join(df_er_test, er7_prolific, by = "personid")
sum(duplicated(df_er_test$personid))

df_list_er <- list(er1_prolific, er2_prolific, er3_prolific, er4_prolific, er5_prolific, er6_prolific, er7_prolific)
df_er_prolific <- reduce(df_list_er, full_join, by = "personid")

all.equal(df_er_test, df_er_prolific)
identical(df_er_test, df_er_prolific)

rm(er1_prolific, er2_prolific, er3_prolific, er4_prolific, 
   er5_prolific, er6_prolific, er7_prolific, df_er_test)

# remove data of participants who either not started their intervention, belong to another group or where technical errors occurred

###### W1 ####
table(!is.na(df_er_prolific$select_excercises_er1)) # use as adherence (count if it is not missing)
df_er_prolific <- df_er_prolific[!is.na(df_er_prolific$personid), ]


###### W2 ####
table(!is.na(df_er_prolific$rueckblick_2_er2)) # adherence using the frequency across all weeks
table(df_er_prolific$rueckblick_2_er2) #Number of exercises -> quantity (average across all weeks)
table(!is.na(df_er_prolific$rueckblick_3_er2)) 
table(df_er_prolific$rueckblick_3_er2) #more than once? -> y vs. n
table(!is.na(df_er_prolific$rueckblick_4_er2)) 
table(df_er_prolific$rueckblick_4_er2) #overall? -> intensity (average across all weeks)
table(!is.na(df_er_prolific$rueckblick_5_er2)) 
table(df_er_prolific$rueckblick_5_er2) #days pre_planned? -> irrelevant
table(!is.na(df_er_prolific$rueckblick_6_er2)) 
table(df_er_prolific$rueckblick_6_er2) #subjective success? -> outcome


names(df_er_prolific)[names(df_er_prolific) =="rueckblick_2_er2"] <- "quantity_2"
names(df_er_prolific)[names(df_er_prolific) == "rueckblick_3_er2"] <- "repeat_2"
names(df_er_prolific)[names(df_er_prolific) =="rueckblick_4_er2"] <- "intensity_2"
names(df_er_prolific)[names(df_er_prolific) == "rueckblick_5_er2"] <- "planned_2"
names(df_er_prolific)[names(df_er_prolific) == "rueckblick_6_er2"] <- "success_2"

# use 0 as intensity if participants said they did not repeat their participation

df_er_prolific$intensity_2 <- ifelse((is.na(df_er_prolific$intensity_2) & !is.na(df_er_prolific$repeat_2)), 0, df_er_prolific$intensity_2)

###### W3 ####
table(!is.na(df_er_prolific$rueckblick_2_er3))
table(df_er_prolific$rueckblick_2_er3) #Number of exercises -> 1,2,3,4 exercises
table(!is.na(df_er_prolific$rueckblick_3_er3)) 
table(df_er_prolific$rueckblick_3_er3) #more than once? yes-no
table(!is.na(df_er_prolific$rueckblick_4_er3)) 
table(df_er_prolific$rueckblick_4_er3) #if "yes" in rueckblick_3_er3 -> showing the : overall? 0,1,2,3,4,5,>=6
table(!is.na(df_er_prolific$rueckblick_5_er3)) 
table(df_er_prolific$rueckblick_5_er3) #have you pre_planned on which days you would exercise? yes-no
table(!is.na(df_er_prolific$rueckblick_6_er3)) 
table(df_er_prolific$rueckblick_6_er3) #How is your subjective success? -> 1 = poor,2,3,4,5= excellent

names(df_er_prolific)[names(df_er_prolific) =="rueckblick_2_er3"] <- "quantity_3"
names(df_er_prolific)[names(df_er_prolific) == "rueckblick_3_er3"] <- "repeat_3"
names(df_er_prolific)[names(df_er_prolific) =="rueckblick_4_er3"] <- "intensity_3"
names(df_er_prolific)[names(df_er_prolific) == "rueckblick_5_er3"] <- "planned_3"
names(df_er_prolific)[names(df_er_prolific) == "rueckblick_6_er3"] <- "success_3"

df_er_prolific$intensity_3 <- ifelse((is.na(df_er_prolific$intensity_3) & !is.na(df_er_prolific$repeat_3)), 0, df_er_prolific$intensity_3)

###### W4 ####
table(!is.na(df_er_prolific$rueckblick_2_er4))
table(df_er_prolific$rueckblick_2_er4) #Number of exercises -> 1,2,3,4 exercises -> Quantity of exercises
table(!is.na(df_er_prolific$rueckblick_3_er4)) 
table(df_er_prolific$rueckblick_3_er4) #more than once? yes-no
table(!is.na(df_er_prolific$rueckblick_4_er4)) 
table(df_er_prolific$rueckblick_4_er4) #if "yes" in rueckblick_3_er3 -> showing the : overall? 0,1,2,3,4,5,>=6 -> intensity (also quantity of exercises)
table(!is.na(df_er_prolific$rueckblick_5_er4)) 
table(df_er_prolific$rueckblick_5_er4) #have you pre_planned on which days you would exercise? yes-no
table(!is.na(df_er_prolific$rueckblick_6_er4)) 
table(df_er_prolific$rueckblick_6_er4) #How is your subjective success? -> 1 = poor,2,3,4,5= excellent

names(df_er_prolific)[names(df_er_prolific) =="rueckblick_2_er4"] <- "quantity_4"
names(df_er_prolific)[names(df_er_prolific) == "rueckblick_3_er4"] <- "repeat_4"
names(df_er_prolific)[names(df_er_prolific) =="rueckblick_4_er4"] <- "intensity_4"
names(df_er_prolific)[names(df_er_prolific) == "rueckblick_5_er4"] <- "planned_4"
names(df_er_prolific)[names(df_er_prolific) == "rueckblick_6_er4"] <- "success_4"

df_er_prolific$intensity_4 <- ifelse((is.na(df_er_prolific$intensity_4) & !is.na(df_er_prolific$repeat_4)), 0, df_er_prolific$intensity_4)


###### W5 ####
table(!is.na(df_er_prolific$rueckblick_2_er5))
table(df_er_prolific$rueckblick_2_er5) #Number of exercises -> 1,2,3,4 exercises -> Quantity of exercises
table(!is.na(df_er_prolific$rueckblick_3_er5)) 
table(df_er_prolific$rueckblick_3_er5) #more than once? yes-no
table(!is.na(df_er_prolific$rueckblick_4_er5)) 
table(df_er_prolific$rueckblick_4_er5) #if "yes" in rueckblick_3_er3 -> showing the : overall? 0,1,2,3,4,5,>=6 -> intensity (also quantity of exercises)
table(!is.na(df_er_prolific$rueckblick_5_er5)) 
table(df_er_prolific$rueckblick_5_er5) #have you pre_planned on which days you would exercise? yes-no
table(!is.na(df_er_prolific$rueckblick_6_er5)) 
table(df_er_prolific$rueckblick_6_er5) #How is your subjective success? -> 1 = poor,2,3,4,5= excellent

names(df_er_prolific)[names(df_er_prolific) =="rueckblick_2_er5"] <- "quantity_5"
names(df_er_prolific)[names(df_er_prolific) == "rueckblick_3_er5"] <- "repeat_5"
names(df_er_prolific)[names(df_er_prolific) =="rueckblick_4_er5"] <- "intensity_5"
names(df_er_prolific)[names(df_er_prolific) == "rueckblick_5_er5"] <- "planned_5"
names(df_er_prolific)[names(df_er_prolific) == "rueckblick_6_er5"] <- "success_5"

df_er_prolific$intensity_5 <- ifelse((is.na(df_er_prolific$intensity_5) & !is.na(df_er_prolific$repeat_5)), 0, df_er_prolific$intensity_5)

###### W6 ####
table(!is.na(df_er_prolific$rueckblick_2_er6))
table(df_er_prolific$rueckblick_2_er6) #Number of exercises -> 1,2,3,4 exercises -> Quantity of exercises
table(!is.na(df_er_prolific$rueckblick_3_er6)) 
table(df_er_prolific$rueckblick_3_er6) #more than once? yes-no
table(!is.na(df_er_prolific$rueckblick_4_er6)) 
table(df_er_prolific$rueckblick_4_er6) #if "yes" in rueckblick_3_er3 -> showing the : overall? 0,1,2,3,4,5,>=6 -> intensity (also quantity of exercises)
table(!is.na(df_er_prolific$rueckblick_5_er6)) 
table(df_er_prolific$rueckblick_5_er6) #have you pre_planned on which days you would exercise? yes-no
table(!is.na(df_er_prolific$rueckblick_6_er6)) 
table(df_er_prolific$rueckblick_6_er6) #How is your subjective success? -> 1 = poor,2,3,4,5= excellent

names(df_er_prolific)[names(df_er_prolific) =="rueckblick_2_er6"] <- "quantity_6"
names(df_er_prolific)[names(df_er_prolific) == "rueckblick_3_er6"] <- "repeat_6"
names(df_er_prolific)[names(df_er_prolific) =="rueckblick_4_er6"] <- "intensity_6"
names(df_er_prolific)[names(df_er_prolific) == "rueckblick_5_er6"] <- "planned_6"
names(df_er_prolific)[names(df_er_prolific) == "rueckblick_6_er6"] <- "success_6"

df_er_prolific$intensity_6 <- ifelse((is.na(df_er_prolific$intensity_6) & !is.na(df_er_prolific$repeat_6)), 0, df_er_prolific$intensity_6)


###### W7 ####
table(!is.na(df_er_prolific$rueckblick_2_er7))
table(df_er_prolific$rueckblick_2_er7) #Number of exercises -> 1,2,3,4 exercises -> Quantity of exercises
table(!is.na(df_er_prolific$rueckblick_3_er7)) 
table(df_er_prolific$rueckblick_3_er7) #more than once? yes-no
table(!is.na(df_er_prolific$rueckblick_4_er7)) 
table(df_er_prolific$rueckblick_4_er7) #if "yes" in rueckblick_3_er3 -> showing the : overall? 0,1,2,3,4,5,>=6 -> intensity (also quantity of exercises)
table(!is.na(df_er_prolific$rueckblick_5_er7)) 
table(df_er_prolific$rueckblick_5_er7) #have you pre_planned on which days you would exercise? yes-no
table(!is.na(df_er_prolific$rueckblick_6_er7)) 
table(df_er_prolific$rueckblick_6_er7) #How is your subjective success? -> 1 = poor,2,3,4,5= excellent

names(df_er_prolific)[names(df_er_prolific) =="rueckblick_2_er7"] <- "quantity_7"
names(df_er_prolific)[names(df_er_prolific) == "rueckblick_3_er7"] <- "repeat_7"
names(df_er_prolific)[names(df_er_prolific) =="rueckblick_4_er7"] <- "intensity_7"
names(df_er_prolific)[names(df_er_prolific) == "rueckblick_5_er7"] <- "planned_7"
names(df_er_prolific)[names(df_er_prolific) == "rueckblick_6_er7"] <- "success_7"

df_er_prolific$intensity_7 <- ifelse((is.na(df_er_prolific$intensity_7) & !is.na(df_er_prolific$repeat_7)), 0, df_er_prolific$intensity_7)


df_er_prolific$sum_challenges_er <- rowSums(subset(df_er_prolific, select = c(quantity_2, quantity_3,
                                                           quantity_4, quantity_5,
                                                           quantity_6, quantity_7)), na.rm = T)


## Adherence
df_er_prolific$adherence <- rowSums(
  !is.na(subset(df_er_prolific,
                select = c(select_excercises_er1, select_excercises_er2,
                           select_excercises_er3, select_excercises_er4,
                           select_excercises_er5, select_excercises_er6))),
  na.rm = T)

## Average quantity of exercises
df_er_prolific$quantity_exc <- rowMeans(
  subset(df_er_prolific,
         select = c(quantity_2, quantity_3,
                    quantity_4, quantity_5,
                    quantity_6, quantity_7)),
  na.rm = T)

## Average intensity of exercises
df_er_prolific$intensity_exc <- rowMeans(
  subset(df_er_prolific,
         select = c(intensity_2, intensity_3,
                    intensity_4, intensity_5,
                    intensity_6, intensity_7)),
  na.rm = T)

## Average success
df_er_prolific$success <- rowMeans(
  subset(df_er_prolific,
         select = c(success_2, success_3, 
                    success_4, success_5,
                    success_6, success_7)),
  na.rm = T)


sum(duplicated(df_er_prolific$personid))

##### SE preparation and combination ####
## Week 1
se1_prolific <- se1_prolific[, -c(1:4,6,8)]
colnames(se1_prolific)[c(1:2)] <- paste(colnames(se1_prolific)[c(1:2)], "w1", sep = "_")
#se1_prolific$prolific <- ifelse(se1_prolific$prolific_quest == 2, se1_prolific$prolific1, se1_prolific$prolific)
se1_prolific <- se1_prolific[ , !(names(se1_prolific) %in% c("prolific", "ok", "prolific1", "prolific_quest")) ]
colnames(se1_prolific)[c(25:26)] <- paste(colnames(se1_prolific)[c(25:26)], "se1", sep = "_")
se1_quiz_prolific <- se1_prolific[,c(1:24)]
se1_prolific <- se1_prolific[, c(1:3, 25:26)]
colnames(se1_prolific) <- gsub("(a_)", "_", colnames(se1_prolific))
se1_prolific <- subset(se1_prolific, subset = !is.na(select_excercises00_se1))
se1_quiz_prolific <- subset(se1_quiz_prolific, subset = !is.na(ended_w1))


## Week 2
se2_prolific <- se2_prolific[, -c(1:4,6,8, 19)]
colnames(se2_prolific)[c(1:2)] <- paste(colnames(se2_prolific)[c(1:2)], "w2", sep = "_")
#se2_prolific$prolific <- ifelse(se2_prolific$prolific_quest == 2, se2_prolific$prolific1, se2_prolific$prolific)
se2_prolific <- se2_prolific[ , !(names(se2_prolific) %in% c("prolific", "ok", "prolific1", "prolific_quest")) ]
colnames(se2_prolific)[c(4:10)] <- paste(colnames(se2_prolific)[c(4:10)], "se2", sep = "_")
colnames(se2_prolific) <- gsub("(excercises[0-9]+a)", "excercises", colnames(se2_prolific))
colnames(se2_prolific) <- gsub("SE_", "", colnames(se2_prolific))
names(se2_prolific)[names(se2_prolific) =="rueckblick_1_se2"] <- "last_week2"


## Week 3
se3_prolific <- se3_prolific[, -c(1:4,6,8, 20)]
colnames(se3_prolific)[c(1:2)] <- paste(colnames(se3_prolific)[c(1:2)], "w3", sep = "_")
#se3_prolific$prolific <- ifelse(se3_prolific$prolific_quest == 2, se3_prolific$prolific1, se3_prolific$prolific)
se3_prolific <- se3_prolific[ , !(names(se3_prolific) %in% c("prolific", "ok", "prolific1", "prolific_quest")) ]
colnames(se3_prolific)[c(4:11)] <- paste(colnames(se3_prolific)[c(4:11)], "se3", sep = "_")
colnames(se3_prolific) <- gsub("(a_)", "_", colnames(se3_prolific))
colnames(se3_prolific) <- gsub("SE_", "", colnames(se3_prolific))
names(se3_prolific)[names(se3_prolific) =="rueckblick_1_se3"] <- "last_week3"


## Week 4
se4_prolific <- se4_prolific[, -c(1:4,6,8,19)]
colnames(se4_prolific)[c(1:2)] <- paste(colnames(se4_prolific)[c(1:2)], "w4", sep = "_")
#se4_prolific$prolific <- ifelse(se4_prolific$prolific_quest == 2, se4_prolific$prolific1, se4_prolific$prolific)
se4_prolific <- se4_prolific[ , !(names(se4_prolific) %in% c("prolific", "ok", "prolific1", "prolific_quest")) ]
colnames(se4_prolific)[c(4:10)] <- paste(colnames(se4_prolific)[c(4:10)], "se4", sep = "_")
colnames(se4_prolific) <- gsub("(excercises[0-9]+a)", "excercises", colnames(se4_prolific))
colnames(se4_prolific) <- gsub("SE_", "", colnames(se4_prolific))
names(se4_prolific)[names(se4_prolific) =="rueckblick_1_se4"] <- "last_week4"


## Week 5
se5_prolific <- se5_prolific[, -c(1:4,6,8,19)]
colnames(se5_prolific)[c(1:2)] <- paste(colnames(se5_prolific)[c(1:2)], "w5", sep = "_")
#se5_prolific$prolific <- ifelse(se5_prolific$prolific_quest == 2, se5_prolific$prolific1, se5_prolific$prolific)
se5_prolific <- se5_prolific[ , !(names(se5_prolific) %in% c("prolific", "ok", "prolific1", "prolific_quest")) ]
colnames(se5_prolific)[c(4:10)] <- paste(colnames(se5_prolific)[c(4:10)], "se5", sep = "_")
colnames(se5_prolific) <- gsub("(excercises[0-9]+a)", "excercises", colnames(se5_prolific))
colnames(se5_prolific) <- gsub("SE_", "", colnames(se5_prolific))
names(se5_prolific)[names(se5_prolific) =="rueckblick_1_se5"] <- "last_week5"


## Week 6
se6_prolific <- se6_prolific[, -c(1:4,6,8, 19)]
colnames(se6_prolific)[c(1:2)] <- paste(colnames(se6_prolific)[c(1:2)], "w6", sep = "_")
#se6_prolific$prolific <- ifelse(se6_prolific$prolific_quest == 2, se6_prolific$prolific1, se6_prolific$prolific)
se6_prolific <- se6_prolific[ , !(names(se6_prolific) %in% c("prolific", "ok", "prolific1", "prolific_quest")) ]
colnames(se6_prolific)[c(4:10)] <- paste(colnames(se6_prolific)[c(4:10)], "se6", sep = "_")
colnames(se6_prolific) <- gsub("(excercises[0-9]+a)", "excercises", colnames(se6_prolific))
colnames(se6_prolific) <- gsub("SE_", "", colnames(se6_prolific))
names(se6_prolific)[names(se6_prolific) =="rueckblick_1_se6"] <- "last_week6"


## Week 7
se7_prolific <- se7_prolific %>% 
  relocate(c(created_se7, ended_se7, personid, rueckblick_1_SE, rueckblick_2_SE, rueckblick_3_SE,
             rueckblick_4_SE, rueckblick_5_SE, rueckblick_6_SE, challenges_insgesamt_SE), .before = prolific)

colnames(se7_prolific)[c(1:2)] <- c("created_w7", "ended_w7")
se7_prolific <- se7_prolific[ , !(names(se7_prolific) %in% c("prolific", "ok")) ]

colnames(se7_prolific)[c(4:10)] <- paste(colnames(se7_prolific)[c(4:10)], "se7", sep = "_")
colnames(se7_prolific) <- gsub("SE_", "", colnames(se7_prolific))
colnames(se7_prolific) <- gsub("challenges_insgesamt", "sum_challenges", colnames(se7_prolific))
names(se7_prolific)[names(se7_prolific) =="rueckblick_1_se7"] <- "last_week7"

sum(duplicated(se1_prolific$personid))
sum(duplicated(se2_prolific$personid))
se2_prolific <- se2_prolific[!duplicated(se2_prolific$personid, fromLast = TRUE),]
sum(duplicated(se2_prolific$personid))
sum(duplicated(se3_prolific$personid))
sum(duplicated(se4_prolific$personid))
sum(duplicated(se5_prolific$personid))
sum(duplicated(se6_prolific$personid))
sum(duplicated(se7_prolific$personid))

## Combine
df_se_test <- full_join(se1_prolific, se2_prolific, by = "personid")
sum(duplicated(df_se_test$personid))
df_se_test <- full_join(df_se_test, se3_prolific, by = "personid")
sum(duplicated(df_se_test$personid))
df_se_test <- full_join(df_se_test, se4_prolific, by = "personid")
sum(duplicated(df_se_test$personid))
df_se_test <- full_join(df_se_test, se5_prolific, by = "personid")
sum(duplicated(df_se_test$personid))
df_se_test <- full_join(df_se_test, se6_prolific, by = "personid")
sum(duplicated(df_se_test$personid))
df_se_test <- full_join(df_se_test, se7_prolific, by = "personid")
sum(duplicated(df_se_test$personid))

df_list_se <- list(se1_prolific, se2_prolific, se3_prolific, se4_prolific, se5_prolific, se6_prolific, se7_prolific)
df_se_prolific <- reduce(df_list_se, full_join, by = "personid")

all.equal(df_se_test, df_se_prolific)
identical(df_se_test, df_se_prolific)

rm(se1_prolific, se2_prolific, se3_prolific, se4_prolific, 
   se5_prolific, se6_prolific, se7_prolific, df_se_test)

sum(duplicated(df_se_prolific$personid))

###### W1 ####
table(!is.na(df_se_prolific$select_excercises00_se1))
table(!is.na(df_se_prolific$select_excercises01_se1)) # adherence

###### W2 ####
table(!is.na(df_se_prolific$rueckblick_2_se2)) # adherence: using the frequency of "not missing" across all weeks
table(df_se_prolific$rueckblick_2_se2) #Number of exercises -> quantity (average across all weeks)
table(!is.na(df_se_prolific$rueckblick_3_se2)) 
table(df_se_prolific$rueckblick_3_se2) #more than once?
table(!is.na(df_se_prolific$rueckblick_4_se2)) 
table(df_se_prolific$rueckblick_4_se2) #if "yes" in rueckblick_3_se3 -> showing the : overall? 0,1,2,3,4,5,>=6
table(!is.na(df_se_prolific$rueckblick_5_se2)) 
table(df_se_prolific$rueckblick_5_se2) #have you pre_planned on which days you would exercise? yes-no
table(!is.na(df_se_prolific$rueckblick_6_se2)) 
table(df_se_prolific$rueckblick_6_se2) #How is your subjective success? -> 1 = poor,2,3,4,5= excellent


names(df_se_prolific)[names(df_se_prolific) =="rueckblick_2_se2"] <- "quantity_2"
names(df_se_prolific)[names(df_se_prolific) == "rueckblick_3_se2"] <- "repeat_2"
names(df_se_prolific)[names(df_se_prolific) =="rueckblick_4_se2"] <- "intensity_2"
names(df_se_prolific)[names(df_se_prolific) == "rueckblick_5_se2"] <- "planned_2"
names(df_se_prolific)[names(df_se_prolific) == "rueckblick_6_se2"] <- "success_2"

# use 0 as intensity if participants said they did not repeat their participation

df_se_prolific$intensity_2 <- ifelse((is.na(df_se_prolific$intensity_2) & !is.na(df_se_prolific$repeat_2)), 0, df_se_prolific$intensity_2)


###### W3 ####
table(!is.na(df_se_prolific$rueckblick_2_se3))
table(df_se_prolific$rueckblick_2_se3) #Number of exercises -> 1,2,3,4 exercises
table(!is.na(df_se_prolific$rueckblick_3_se3)) 
table(df_se_prolific$rueckblick_3_se3) #more than once? yes-no
table(!is.na(df_se_prolific$rueckblick_4_se3)) 
table(df_se_prolific$rueckblick_4_se3) #if "yes" in rueckblick_3_se3 -> showing the : overall? 0,1,2,3,4,5,>=6
table(!is.na(df_se_prolific$rueckblick_5_se3)) 
table(df_se_prolific$rueckblick_5_se3) #have you pre_planned on which days you would exercise? yes-no
table(!is.na(df_se_prolific$rueckblick_6_se3)) 
table(df_se_prolific$rueckblick_6_se3) #How is your subjective success? -> 1 = poor,2,3,4,5= excellent

names(df_se_prolific)[names(df_se_prolific) =="rueckblick_2_se3"] <- "quantity_3"
names(df_se_prolific)[names(df_se_prolific) == "rueckblick_3_se3"] <- "repeat_3"
names(df_se_prolific)[names(df_se_prolific) =="rueckblick_4_se3"] <- "intensity_3"
names(df_se_prolific)[names(df_se_prolific) == "rueckblick_5_se3"] <- "planned_3"
names(df_se_prolific)[names(df_se_prolific) == "rueckblick_6_se3"] <- "success_3"

df_se_prolific$intensity_3 <- ifelse((is.na(df_se_prolific$intensity_3) & !is.na(df_se_prolific$repeat_3)), 0, df_se_prolific$intensity_3)

###### W4 ####
table(!is.na(df_se_prolific$rueckblick_2_se4))
table(df_se_prolific$rueckblick_2_se4) #Number of exercises -> 1,2,3,4 exercises -> Quantity of exercises
table(!is.na(df_se_prolific$rueckblick_3_se4)) 
table(df_se_prolific$rueckblick_3_se4) #more than once? yes-no
table(!is.na(df_se_prolific$rueckblick_4_se4)) 
table(df_se_prolific$rueckblick_4_se4) #if "yes" in rueckblick_3_se3 -> showing the : overall? 0,1,2,3,4,5,>=6 -> intensity (also quantity of exercises)
table(!is.na(df_se_prolific$rueckblick_5_se4)) 
table(df_se_prolific$rueckblick_5_se4) #have you pre_planned on which days you would exercise? yes-no
table(!is.na(df_se_prolific$rueckblick_6_se4)) 
table(df_se_prolific$rueckblick_6_se4) #How is your subjective success? -> 1 = poor,2,3,4,5= excellent

names(df_se_prolific)[names(df_se_prolific) =="rueckblick_2_se4"] <- "quantity_4"
names(df_se_prolific)[names(df_se_prolific) == "rueckblick_3_se4"] <- "repeat_4"
names(df_se_prolific)[names(df_se_prolific) =="rueckblick_4_se4"] <- "intensity_4"
names(df_se_prolific)[names(df_se_prolific) == "rueckblick_5_se4"] <- "planned_4"
names(df_se_prolific)[names(df_se_prolific) == "rueckblick_6_se4"] <- "success_4"

df_se_prolific$intensity_4 <- ifelse((is.na(df_se_prolific$intensity_4) & !is.na(df_se_prolific$repeat_4)), 0, df_se_prolific$intensity_4)

###### W5 ####
table(!is.na(df_se_prolific$rueckblick_2_se5))
table(df_se_prolific$rueckblick_2_se5) #Number of exercises -> 1,2,3,4 exercises -> Quantity of exercises
table(!is.na(df_se_prolific$rueckblick_3_se5)) 
table(df_se_prolific$rueckblick_3_se5) #more than once? yes-no
table(!is.na(df_se_prolific$rueckblick_4_se5)) 
table(df_se_prolific$rueckblick_4_se5) #if "yes" in rueckblick_3_se3 -> showing the : overall? 0,1,2,3,4,5,>=6 -> intensity (also quantity of exercises)
table(!is.na(df_se_prolific$rueckblick_5_se5)) 
table(df_se_prolific$rueckblick_5_se5) #have you pre_planned on which days you would exercise? yes-no
table(!is.na(df_se_prolific$rueckblick_6_se5)) 
table(df_se_prolific$rueckblick_6_se5) #How is your subjective success? -> 1 = poor,2,3,4,5= excellent

names(df_se_prolific)[names(df_se_prolific) =="rueckblick_2_se5"] <- "quantity_5"
names(df_se_prolific)[names(df_se_prolific) == "rueckblick_3_se5"] <- "repeat_5"
names(df_se_prolific)[names(df_se_prolific) =="rueckblick_4_se5"] <- "intensity_5"
names(df_se_prolific)[names(df_se_prolific) == "rueckblick_5_se5"] <- "planned_5"
names(df_se_prolific)[names(df_se_prolific) == "rueckblick_6_se5"] <- "success_5"

df_se_prolific$intensity_5 <- ifelse((is.na(df_se_prolific$intensity_5) & !is.na(df_se_prolific$repeat_5)), 0, df_se_prolific$intensity_5)

###### W6 ####
table(!is.na(df_se_prolific$rueckblick_2_se6))
table(df_se_prolific$rueckblick_2_se6) #Number of exercises -> 1,2,3,4 exercises -> Quantity of exercises
table(!is.na(df_se_prolific$rueckblick_3_se6)) 
table(df_se_prolific$rueckblick_3_se6) #more than once? yes-no
table(!is.na(df_se_prolific$rueckblick_4_se6)) 
table(df_se_prolific$rueckblick_4_se6) #if "yes" in rueckblick_3_se3 -> showing the : overall? 0,1,2,3,4,5,>=6 -> intensity (also quantity of exercises)
table(!is.na(df_se_prolific$rueckblick_5_se6)) 
table(df_se_prolific$rueckblick_5_se6) #have you pre_planned on which days you would exercise? yes-no
table(!is.na(df_se_prolific$rueckblick_6_se6)) 
table(df_se_prolific$rueckblick_6_se6) #How is your subjective success? -> 1 = poor,2,3,4,5= excellent

names(df_se_prolific)[names(df_se_prolific) =="rueckblick_2_se6"] <- "quantity_6"
names(df_se_prolific)[names(df_se_prolific) == "rueckblick_3_se6"] <- "repeat_6"
names(df_se_prolific)[names(df_se_prolific) =="rueckblick_4_se6"] <- "intensity_6"
names(df_se_prolific)[names(df_se_prolific) == "rueckblick_5_se6"] <- "planned_6"
names(df_se_prolific)[names(df_se_prolific) == "rueckblick_6_se6"] <- "success_6"

df_se_prolific$intensity_6 <- ifelse((is.na(df_se_prolific$intensity_6) & !is.na(df_se_prolific$repeat_6)), 0, df_se_prolific$intensity_6)

###### W7 ####
table(!is.na(df_se_prolific$rueckblick_2_se7))
table(df_se_prolific$rueckblick_2_se7) #Number of exercises -> 1,2,3,4 exercises -> Quantity of exercises
table(!is.na(df_se_prolific$rueckblick_3_se7)) 
table(df_se_prolific$rueckblick_3_se7) #more than once? yes-no
table(!is.na(df_se_prolific$rueckblick_4_se7)) 
table(df_se_prolific$rueckblick_4_se7) #if "yes" in rueckblick_3_se3 -> showing the : overall? 0,1,2,3,4,5,>=6 -> intensity (also quantity of exercises)
table(!is.na(df_se_prolific$rueckblick_5_se7)) 
table(df_se_prolific$rueckblick_5_se7) #have you pre_planned on which days you would exercise? yes-no
table(!is.na(df_se_prolific$rueckblick_6_se7)) 
table(df_se_prolific$rueckblick_6_se7) #How is your subjective success? -> 1 = poor,2,3,4,5= excellent

names(df_se_prolific)[names(df_se_prolific) =="rueckblick_2_se7"] <- "quantity_7"
names(df_se_prolific)[names(df_se_prolific) == "rueckblick_3_se7"] <- "repeat_7"
names(df_se_prolific)[names(df_se_prolific) =="rueckblick_4_se7"] <- "intensity_7"
names(df_se_prolific)[names(df_se_prolific) == "rueckblick_5_se7"] <- "planned_7"
names(df_se_prolific)[names(df_se_prolific) == "rueckblick_6_se7"] <- "success_7"

df_se_prolific$intensity_7 <- ifelse((is.na(df_se_prolific$intensity_7) & !is.na(df_se_prolific$repeat_7)), 0, df_se_prolific$intensity_7)


df_se_prolific$sum_challenges_se <- rowSums(subset(df_se_prolific, select = c(quantity_2, quantity_3,
                                                                              quantity_4, quantity_5,
                                                                              quantity_6, quantity_7)), na.rm = T)


## Adherence
df_se_prolific$adherence <- rowSums(
  !is.na(subset(df_se_prolific,
                select = c(select_excercises00_se1, select_excercises_se2,
                           select_excercises01_se3, select_excercises_se4,
                           select_excercises_se5, select_excercises_se6))),
  na.rm = T)


## Average quantity of exercises
df_se_prolific$quantity_exc <- rowMeans(
  subset(df_se_prolific,
         select = c(quantity_2, quantity_3,
                    quantity_4, quantity_5,
                    quantity_6, quantity_7)),
  na.rm = T)

## Average intensity of exercises
df_se_prolific$intensity_exc <- rowMeans(
  subset(df_se_prolific,
         select = c(intensity_2, intensity_3,
                    intensity_4, intensity_5,
                    intensity_6, intensity_7)),
  na.rm = T)


## Average success
df_se_prolific$success <- rowMeans(
  subset(df_se_prolific,
         select = c(success_2, success_3, 
                    success_4, success_5,
                    success_6, success_7)),
  na.rm = T)


sum(duplicated(df_se_prolific$personid))

### Time 2 ####

df2_prolific <- df2_prolific[, -c(1:4,6,8)]
colnames(df2_prolific)[c(1:2)] <- paste(colnames(df2_prolific)[c(1:2)], "t2", sep = "_")


df2_prolific <- df2_prolific %>%
  rename(
    created_ig_t2 = created_training_tops,
    ended_ig_t2 = ended_training_tops,
    created_cg_t2 = created_train,
    ended_cg_t2 = ended_train)




# 
df2_prolific <- df2_prolific %>%
  relocate(c(created_bessi_t2, ended_bessi_t2), .before = BESSI_check0_t2) %>%
  relocate(c(created_bfi_t2, ended_bfi_t2), .before = EX_so1_t2) %>%
  relocate(c(created_narq_t2, ended_narq_t2), .before = NC_RIV1_t2) %>%
  relocate(c(created_swb_t2, ended_swb_t2), .before = PA1_t2) %>%
  relocate(c(created_ig_t2, ended_ig_t2), .before = ER_skill_level_ER7) %>%
  relocate(c(created_cg_t2, ended_cg_t2), .before = train_question)

df2_prolific$ER_skill_level_ER7 <- ifelse(is.na(df2_prolific$ER_skill_level_ER7) & !is.na(df2_prolific$ER_skill_level_ER7_cg),
                                                    df2_prolific$ER_skill_level_ER7_cg, df2_prolific$ER_skill_level_ER7)

df2_prolific$SE_skill_level_SE7 <- ifelse(is.na(df2_prolific$SE_skill_level_SE7) & !is.na(df2_prolific$SE_skill_level_SE7_cg), 
                                                    df2_prolific$SE_skill_level_SE7_cg, df2_prolific$SE_skill_level_SE7)

df2_prolific <- df2_prolific[ , !(names(df2_prolific) %in% c("mail1", "return_code", "ok",
                                                             "ER_skill_level_ER7_cg", "SE_skill_level_SE7_cg")) ] 

df2_prolific <- subset(df2_prolific, subset = !is.na(SE_lead1_t2))

df2_prolific <- df2_prolific %>%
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

sum(duplicated(df2_prolific$personid))

### Time3 ####

#df3_prolific <- df3_prolific[, -c(1:4,6,8)]
#colnames(df3_bessi)[c(1:2)] <- paste(colnames(df3_bessi)[c(1:2)], "t3", sep = "_")

#df3_prolific <- df3_prolific %>%
#  relocate(c(created_bessi_t3, ended_bessi_t3), .before = BESSI_check0_t3) %>% 
#  relocate(c(created_bfi_t3, ended_bfi_t3), .before = EX_so1_t3) %>%
#  relocate(c(created_narq_t3, ended_narq_t3), .before = NC_RIV3_t3) %>%
#  relocate(c(created_swb_t3, ended_swb_t3), .before = PA1_t3)

#df3_prolific <- df3_prolific[ , !(names(df3_prolific) %in% c("mail1", "return_code", "ok")) ]



## 1D Making group variable ####

df_prolific$group <- with(df_prolific, ifelse(group_selection == 1 & !is.na(randomizationER) & randomizationER == 1, 1,
                                    ifelse(group_selection == 2 & !is.na(randomizationSE) & randomizationSE == 2, 2,
                                           ifelse(group_selection == 1 & !is.na(randomizationER) & randomizationER == 0, 0,
                                                  ifelse(group_selection == 2 & !is.na(randomizationSE) & randomizationSE == 0, 0,
                                                         ifelse(group_selection == 0, 0, NA))))))


## dummy variable ##
df_prolific$groupER <- ifelse(df_prolific$group == 1, 1, 0)
df_prolific$groupSE <- ifelse(df_prolific$group == 2, 1, 0)
table(df_prolific$group)
table(df_prolific$groupER)
table(df_prolific$groupSE)


## 1E Data quality check ####
df1_prolific$participated_t1 <- ifelse(!is.na(df1_prolific$LS_t1), 1, 0)
df2_prolific$participated_t2 <- ifelse(!is.na(df2_prolific$SE_lead1_t2), 1, 0)
#df3_bessi$participated_t3 <- ifelse(!is.na(df3_bessi$SE_lead1_t3), 1, 0)

table(df1_prolific$participated_t1)
table(df2_prolific$participated_t2)

### we excluded data if the response time was extremely fast 
### or the longstring indicator were greater than a predefined cutoff value

### Time 1 ####
#### Extremly fast response times ####
### minimum response time when just choosing answers without reading anything (notebook)
### BESSI: 2.55 - 4.08333 minutes
### BFI: 52 secs - 1.416667 minutes
### UMS6 + NARQ: 23 to 37 secs
### PERF: 10 to 15 seconds
### SWB: 22 to 26 secs

# 60 sec = 1 min
# 1 sec = 0.0167
# 42 sec = 0.7014 min

options(scipen = 999)

with(subset(df1_prolific, personid == "colorfulL_m"), ended_bessi_t1 - created_bessi_t1) #4.083333 
with(subset(df1_prolific, personid == "gorgeousM_m"), ended_bessi_t1 - created_bessi_t1) #2.55 -> (4.083333+2.55)/2=3.316666
table(df1_prolific$ended_bessi_t1-df1_prolific$created_bessi_t1 >= 4.083333) # 2
table(df1_prolific$ended_bessi_t1-df1_prolific$created_bessi_t1 >= 2.55) # 0
table(df1_prolific$ended_bessi_t1-df1_prolific$created_bessi_t1 >= 3.316666) # 1
(20*3.316666)/100 #3.316666-0.6633332 = 2.6533
table(df1_prolific$ended_bessi_t1-df1_prolific$created_bessi_t1 >= 2.6533) #1
sum(is.na(df1_prolific$ended_bessi_t1))

with(subset(df1_prolific, personid == "colorfulL_m"), ended_bfi_t1 - created_bfi_t1) #1.416667 
with(subset(df1_prolific, personid == "gorgeousM_m"), ended_bfi_t1 - created_bfi_t1) #52 secs (0.8666667) ~ (1.416667+0.8666667)/2 = 1.141667
table(df1_prolific$ended_bfi_t1-df1_prolific$created_bfi_t1 >= 1.416667) # 0
table(df1_prolific$ended_bfi_t1-df1_prolific$created_bfi_t1 >= 0.866666)# 0
table(df1_prolific$ended_bfi_t1-df1_prolific$created_bfi_t1 >= 1.141667)# 0
sum(is.na(df1_prolific$ended_bfi_t1))

with(subset(df1_prolific, personid == "colorfulL_m"), ended_ums_t1 - created_ums_t1) #37 secs (0.6166667)
with(subset(df1_prolific, personid == "gorgeousM_m"), ended_ums_t1 - created_ums_t1) #23 secs (0.6216216)
table(df1_prolific$ended_ums_t1-df1_prolific$created_ums_t1 > 0.6166667) # 0
table(df1_prolific$ended_ums_t1-df1_prolific$created_ums_t1 > 0.6216216) # 0
sum(is.na(df1_prolific$ended_ums_t1))

with(subset(df1_prolific, personid == "colorfulL_m"), ended_perf_t1 - created_perf_t1) # 15 secs ~ .25
with(subset(df1_prolific, personid == "gorgeousM_m"), ended_perf_t1 - created_perf_t1) # 10 secs ~ 0.1666667
table(df1_prolific$ended_perf_t1-df1_prolific$created_perf_t1 > 0.25) # 0
table(df1_prolific$ended_perf_t1-df1_prolific$created_perf_t1 > 0.1666667) # 0
sum(is.na(df1_prolific$ended_perf_t1))

with(subset(df1_prolific, personid == "colorfulL_m"), ended_swb_t1 - created_swb_t1) #22 secs ~ 0.3666667
with(subset(df1_prolific, personid == "gorgeousM_m"), ended_swb_t1 - created_swb_t1) #16 secs ~ 0.2666667
table(df1_prolific$ended_swb_t1-df1_prolific$created_swb_t1 > 0.3666667) # 0
table(df1_prolific$ended_swb_t1-df1_prolific$created_swb_t1 > 0.2666667) # 0
sum(is.na(df1_prolific$ended_swb_t1))

## delete own participation with extremely fast responses
df1_prolific <- subset(df1_prolific, !(personid == "colorfulL_m"))
df1_prolific <- subset(df1_prolific, !(personid == "gorgeousM_m"))


##remove participants with expremly quick responses
diff <- df1_prolific$ended_bessi_t1 - df1_prolific$created_bessi_t1
idx <- !is.na(diff) & diff < 3.316666
df1_prolific[idx, c(19:216)] <- NA

diff <- df1_prolific$ended_bfi_t1 - df1_prolific$created_bfi_t1
idx <- !is.na(diff) & diff < 1.141667
df1_prolific[idx, c(255:322)] <- NA

diff <- df1_prolific$ended_ums_t1-df1_prolific$created_ums_t1
idx <- !is.na(diff) & diff < 0.6216216
df1_prolific[idx, c(217:254)] <- NA

diff <- df1_prolific$ended_perf_t1 - df1_prolific$created_perf_t1
idx <- !is.na(diff) & diff < 0.1666667
df1_prolific[idx, c(323:332)] <- NA

diff <- df1_prolific$ended_swb_t1 - df1_prolific$created_swb_t1
idx <- !is.na(diff) & diff < 0.2666667
df1_prolific[idx, c( 333:350)] <- NA


#### Longstring indicator for BESSI, BFI2 and UMS6 ####
## BESSI
df1_prolific$ls_bessi_t1 <- longstring(select(df1_prolific, SE_lead1_t1:IN_cult6_t1, -validity_check1, -validity_check2))
rows <- which(df1_prolific$ls_bessi_t1 >= 90)
#df1_prolific[rows, c(19:216)] <- NA

## BFI2
df1_prolific$ls_bfi_t1 <- longstring(select(df1_prolific, EX_so1_t1:AG_tru4_t1))
rows <- which(df1_prolific$ls_bfi_t1 >= 10)
df1_prolific[rows, c(255:322)] <- NA


## UMS6
df1_prolific$ls_ums_t1 <- longstring(select(df1_prolific, M_PW3_t1:M_ACH6_t1)) 
rows <- which(df1_prolific$ls_ums_t1 >=10)
df1_prolific[rows, 217:254] <- NA


### Time 2 ####

#### Extremely fast response times ####

### minimum response time when just choosing answers without reading anything (notebook)
### same cutoffs as for T1 were used


with(subset(df2_prolific, personid == "colorfulL_m"), ended_bessi_t2 - created_bessi_t2) #4.133333
20*4.133333/100 #0.8266666 -> 4.133333-0.8266666=-3.306666
table(df2_prolific$ended_bessi_t2-df2_prolific$created_bessi_t2 > 3.306666) #1
sum(is.na(df2_prolific$ended_bessi_t2))

with(subset(df2_prolific, personid == "colorfulL_m"), ended_bfi_t2 - created_bfi_t2) #1.083333
table(df2_prolific$ended_bfi_t2-df2_prolific$created_bfi_t2 > 1.083333) #0
sum(is.na(df2_prolific$ended_bfi_t2))

with(subset(df2_prolific, personid == "colorfulL_m"), ended_narq_t2 - created_narq_t2) # 4 sec ->  0.06666667
table(df2_prolific$ended_narq_t2-df2_prolific$created_narq_t2 > 0.06666667) #0
sum(is.na(df2_prolific$ended_narq_t2))

with(subset(df2_prolific, personid == "colorfulL_m"), ended_swb_t2 - created_swb_t2) 
table(df2_prolific$ended_swb_t2-df2_prolific$created_swb_t2 > 0.5666667) #0
sum(is.na(df2_prolific$ended_swb_t2))

## delete own participation with simulated extremely fast responses
df2_prolific <- subset(df2_prolific, !(personid == "colorfulL_m"))

diff <- df2_prolific$ended_bessi_t2 - df2_prolific$created_bessi_t2
idx <- !is.na(diff) & diff < 3.306666
df2_prolific[idx, c(5:202)] <- NA

diff <- df2_prolific$ended_bfi_t2 - df2_prolific$created_bfi_t2 
idx <- !is.na(diff) & diff < 1.083333
df2_prolific[idx, c(203:267)] <- NA

diff <- df2_prolific$ended_narq_t2 - df2_prolific$created_narq_t2 
idx <- !is.na(diff) & diff < 0.06666667
df2_prolific[idx, c(268:275)] <- NA

diff <- df2_prolific$ended_swb_t2 - df2_prolific$created_swb_t2 
idx <- !is.na(diff) & diff < 0.566666
df2_prolific[idx, c(276:293)] <- NA


#### Longstring indicator for the BESSI and BFI-2 ####
#### BESSI
df2_prolific$ls_bessi_t2 <- longstring(select(df2_prolific, SE_lead1_t2:IN_cult6_t2, -validity1_t2))
rows <- which(df2_prolific$ls_bessi_t2 >= 90)
#df2_prolific[rows, c(5:202)] <- NA

#### BFI-2
df2_prolific$ls_bfi_t2 <- longstring(select(df2_prolific, EX_so1_t2:AG_tru4_t2))
rows <- which(df2_prolific$ls_bfi_t2 >= 10)
df2_prolific[rows, 203:267] <- NA


### Time 3 ####

#### Extremely fast response times ####

### minimum response time when just choosing answers without reading anything (notebook)

rm(rows, idx, diff)


## 1F Recode negatively-keyed variables ####


### BFI2  + self-esteem ####
#### Time 1

#Conscienciousness

df1_prolific$CSN_org1_t1 <- recode(df1_prolific$CSN_org1_t1_R, '1=5;2=4;3=3;4=2;5=1') #1
df1_prolific$CSN_org4_t1 <- recode(df1_prolific$CSN_org4_t1_R,'1=5;2=4;3=3;4=2;5=1')
df1_prolific$CSN_prod1_t1 <- recode(df1_prolific$CSN_prod1_t1_R, '1=5;2=4;3=3;4=2;5=1')
df1_prolific$CSN_prod2_t1 <- recode(df1_prolific$CSN_prod2_t1_R,'1=5;2=4;3=3;4=2;5=1')
df1_prolific$CSN_resp2_t1 <- recode(df1_prolific$CSN_resp2_t1_R,'1=5;2=4;3=3;4=2;5=1')
df1_prolific$CSN_resp4_t1 <- recode(df1_prolific$CSN_resp4_t1_R, '1=5;2=4;3=3;4=2;5=1') #6


#Neuroticism

df1_prolific$NE_anx1_t1 <- recode(df1_prolific$NE_anx1_t1_R, '1=5;2=4;3=3;4=2;5=1') 
df1_prolific$NE_anx4_t1 <- recode(df1_prolific$NE_anx4_t1_R, '1=5;2=4;3=3;4=2;5=1')
df1_prolific$NE_depr1_t1<- recode(df1_prolific$NE_depr1_t1_R, '1=5;2=4;3=3;4=2;5=1')
df1_prolific$NE_depr2_t1<- recode(df1_prolific$NE_depr2_t1_R,'1=5;2=4;3=3;4=2;5=1')
df1_prolific$NE_emo2_t1 <- recode(df1_prolific$NE_emo2_t1_R,'1=5;2=4;3=3;4=2;5=1')
df1_prolific$NE_emo3_t1 <- recode(df1_prolific$NE_emo3_t1_R,'1=5;2=4;3=3;4=2;5=1') #12

#Emotional stability

df1_prolific$EST_anx1_t1 <- df1_prolific$NE_anx1_t1_R
df1_prolific$EST_anx4_t1 <- df1_prolific$NE_anx4_t1_R
df1_prolific$EST_depr1_t1 <- df1_prolific$NE_depr1_t1_R
df1_prolific$EST_depr2_t1 <- df1_prolific$NE_depr2_t1_R
df1_prolific$EST_emo2_t1 <- df1_prolific$NE_emo2_t1_R
df1_prolific$EST_emo3_t1 <- df1_prolific$NE_emo3_t1_R #18

df1_prolific$EST_anx2_t1 <- recode(df1_prolific$NE_anx2_t1,'1=5;2=4;3=3;4=2;5=1')
df1_prolific$EST_anx3_t1 <- recode(df1_prolific$NE_anx3_t1,'1=5;2=4;3=3;4=2;5=1')
df1_prolific$EST_depr3_t1 <- recode(df1_prolific$NE_depr3_t1, '1=5;2=4;3=3;4=2;5=1')
df1_prolific$EST_depr4_t1 <- recode(df1_prolific$NE_depr4_t1, '1=5;2=4;3=3;4=2;5=1')
df1_prolific$EST_emo1_t1 <- recode(df1_prolific$NE_emo1_t1, '1=5;2=4;3=3;4=2;5=1')
df1_prolific$EST_emo4_t1 <- recode(df1_prolific$NE_emo4_t1, '1=5;2=4;3=3;4=2;5=1') #24

#Extraversion

df1_prolific$EX_ass3_t1 <- recode(df1_prolific$EX_ass3_t1_R, '1=5;2=4;3=3;4=2;5=1')
df1_prolific$EX_ass4_t1 <- recode(df1_prolific$EX_ass4_t1_R, '1=5;2=4;3=3;4=2;5=1')
df1_prolific$EX_so2_t1 <- recode(df1_prolific$EX_so2_t1_R, '1=5;2=4;3=3;4=2;5=1')
df1_prolific$EX_so3_t1 <- recode(df1_prolific$EX_so3_t1_R, '1=5;2=4;3=3;4=2;5=1')
df1_prolific$EX_ener1_t1 <- recode(df1_prolific$EX_ener1_t1_R, '1=5;2=4;3=3;4=2;5=1')
df1_prolific$EX_ener2_t1 <- recode(df1_prolific$EX_ener2_t1_R, '1=5;2=4;3=3;4=2;5=1') # 30

#Agreeableness

df1_prolific$AG_comp2_t1 <- recode(df1_prolific$AG_comp2_t1_R, '1=5;2=4;3=3;4=2;5=1')
df1_prolific$AG_comp4_t1<- recode(df1_prolific$AG_comp4_t1_R, '1=5;2=4;3=3;4=2;5=1')
df1_prolific$AG_tru1_t1 <- recode(df1_prolific$AG_tru1_t1_R, '1=5;2=4;3=3;4=2;5=1')
df1_prolific$AG_tru3_t1 <- recode(df1_prolific$AG_tru3_t1_R, '1=5;2=4;3=3;4=2;5=1')
df1_prolific$AG_resp2_t1 <- recode(df1_prolific$AG_resp2_t1_R, '1=5;2=4;3=3;4=2;5=1')
df1_prolific$AG_resp3_t1 <- recode(df1_prolific$AG_resp3_t1_R, '1=5;2=4;3=3;4=2;5=1') # 36

#Openness
df1_prolific$OPN_aest1_t1 <- recode(df1_prolific$OPN_aest1_t1_R, '1=5;2=4;3=3;4=2;5=1')
df1_prolific$OPN_aest4_t1 <- recode(df1_prolific$OPN_aest4_t1_R, '1=5;2=4;3=3;4=2;5=1')
df1_prolific$OPN_creat2_t1 <- recode(df1_prolific$OPN_creat2_t1_R, '1=5;2=4;3=3;4=2;5=1')
df1_prolific$OPN_creat3_t1 <- recode(df1_prolific$OPN_creat3_t1_R, '1=5;2=4;3=3;4=2;5=1')
df1_prolific$OPN_curi2_t1 <- recode(df1_prolific$OPN_curi2_t1_R, '1=5;2=4;3=3;4=2;5=1')
df1_prolific$OPN_curi4_t1 <- recode(df1_prolific$OPN_curi4_t1_R, '1=5;2=4;3=3;4=2;5=1') #42


#Self esteem

df1_prolific$SE1_t1 <- recode(df1_prolific$SE1_t1_R, '1=5;2=4;3=3;4=2;5=1') #43

#### Time 2

#Conscienciousness

df2_prolific$CSN_org1_t2 <- recode(df2_prolific$CSN_org1_t2_R, '1=5;2=4;3=3;4=2;5=1') #1
df2_prolific$CSN_org4_t2 <- recode(df2_prolific$CSN_org4_t2_R,'1=5;2=4;3=3;4=2;5=1')
df2_prolific$CSN_prod1_t2 <- recode(df2_prolific$CSN_prod1_t2_R, '1=5;2=4;3=3;4=2;5=1')
df2_prolific$CSN_prod2_t2 <- recode(df2_prolific$CSN_prod2_t2_R,'1=5;2=4;3=3;4=2;5=1')
df2_prolific$CSN_resp2_t2 <- recode(df2_prolific$CSN_resp2_t2_R,'1=5;2=4;3=3;4=2;5=1')
df2_prolific$CSN_resp4_t2 <- recode(df2_prolific$CSN_resp4_t2_R, '1=5;2=4;3=3;4=2;5=1') #6


#Neuroticism

df2_prolific$NE_anx1_t2 <- recode(df2_prolific$NE_anx1_t2_R, '1=5;2=4;3=3;4=2;5=1') 
df2_prolific$NE_anx4_t2 <- recode(df2_prolific$NE_anx4_t2_R, '1=5;2=4;3=3;4=2;5=1')
df2_prolific$NE_depr1_t2<- recode(df2_prolific$NE_depr1_t2_R, '1=5;2=4;3=3;4=2;5=1')
df2_prolific$NE_depr2_t2<- recode(df2_prolific$NE_depr2_t2_R,'1=5;2=4;3=3;4=2;5=1')
df2_prolific$NE_emo2_t2 <- recode(df2_prolific$NE_emo2_t2_R,'1=5;2=4;3=3;4=2;5=1')
df2_prolific$NE_emo3_t2 <- recode(df2_prolific$NE_emo3_t2_R,'1=5;2=4;3=3;4=2;5=1') #12

#Emotional stability

df2_prolific$EST_anx1_t2 <- df2_prolific$NE_anx1_t2_R
df2_prolific$EST_anx4_t2 <- df2_prolific$NE_anx4_t2_R
df2_prolific$EST_depr1_t2 <- df2_prolific$NE_depr1_t2_R
df2_prolific$EST_depr2_t2 <- df2_prolific$NE_depr2_t2_R
df2_prolific$EST_emo2_t2 <- df2_prolific$NE_emo2_t2_R
df2_prolific$EST_emo3_t2 <- df2_prolific$NE_emo3_t2_R #18

df2_prolific$EST_anx2_t2 <- recode(df2_prolific$NE_anx2_t2,'1=5;2=4;3=3;4=2;5=1')
df2_prolific$EST_anx3_t2 <- recode(df2_prolific$NE_anx3_t2,'1=5;2=4;3=3;4=2;5=1')
df2_prolific$EST_depr3_t2 <- recode(df2_prolific$NE_depr3_t2, '1=5;2=4;3=3;4=2;5=1')
df2_prolific$EST_depr4_t2 <- recode(df2_prolific$NE_depr4_t2, '1=5;2=4;3=3;4=2;5=1')
df2_prolific$EST_emo1_t2 <- recode(df2_prolific$NE_emo1_t2, '1=5;2=4;3=3;4=2;5=1')
df2_prolific$EST_emo4_t2 <- recode(df2_prolific$NE_emo4_t2, '1=5;2=4;3=3;4=2;5=1') #24

#Extraversion

df2_prolific$EX_ass3_t2 <- recode(df2_prolific$EX_ass3_t2_R, '1=5;2=4;3=3;4=2;5=1')
df2_prolific$EX_ass4_t2 <- recode(df2_prolific$EX_ass4_t2_R, '1=5;2=4;3=3;4=2;5=1')
df2_prolific$EX_so2_t2 <- recode(df2_prolific$EX_so2_t2_R, '1=5;2=4;3=3;4=2;5=1')
df2_prolific$EX_so3_t2 <- recode(df2_prolific$EX_so3_t2_R, '1=5;2=4;3=3;4=2;5=1')
df2_prolific$EX_ener1_t2 <- recode(df2_prolific$EX_ener1_t2_R, '1=5;2=4;3=3;4=2;5=1')
df2_prolific$EX_ener2_t2 <- recode(df2_prolific$EX_ener2_t2_R, '1=5;2=4;3=3;4=2;5=1') # 30

#Agreeableness

df2_prolific$AG_comp2_t2 <- recode(df2_prolific$AG_comp2_t2_R, '1=5;2=4;3=3;4=2;5=1')
df2_prolific$AG_comp4_t2<- recode(df2_prolific$AG_comp4_t2_R, '1=5;2=4;3=3;4=2;5=1')
df2_prolific$AG_tru1_t2 <- recode(df2_prolific$AG_tru1_t2_R, '1=5;2=4;3=3;4=2;5=1')
df2_prolific$AG_tru3_t2 <- recode(df2_prolific$AG_tru3_t2_R, '1=5;2=4;3=3;4=2;5=1')
df2_prolific$AG_resp2_t2 <- recode(df2_prolific$AG_resp2_t2_R, '1=5;2=4;3=3;4=2;5=1')
df2_prolific$AG_resp3_t2 <- recode(df2_prolific$AG_resp3_t2_R, '1=5;2=4;3=3;4=2;5=1') # 36

#Openness
df2_prolific$OPN_aest1_t2 <- recode(df2_prolific$OPN_aest1_t2_R, '1=5;2=4;3=3;4=2;5=1')
df2_prolific$OPN_aest4_t2 <- recode(df2_prolific$OPN_aest4_t2_R, '1=5;2=4;3=3;4=2;5=1')
df2_prolific$OPN_creat2_t2 <- recode(df2_prolific$OPN_creat2_t2_R, '1=5;2=4;3=3;4=2;5=1')
df2_prolific$OPN_creat3_t2 <- recode(df2_prolific$OPN_creat3_t2_R, '1=5;2=4;3=3;4=2;5=1')
df2_prolific$OPN_curi2_t2 <- recode(df2_prolific$OPN_curi2_t2_R, '1=5;2=4;3=3;4=2;5=1')
df2_prolific$OPN_curi4_t2 <- recode(df2_prolific$OPN_curi4_t2_R, '1=5;2=4;3=3;4=2;5=1') #42


#Self esteem

df2_prolific$SE1_t2 <- recode(df2_prolific$SE1_t2_R, '1=5;2=4;3=3;4=2;5=1') #43

#### Time 3

#Conscienciousness
#df3_prolific$CSN_org1_t3 <- recode(df3_prolific$CSN_org1_t3_R, '1=5;2=4;3=3;4=2;5=1') #1
#df3_prolific$CSN_org4_t3 <- recode(df3_prolific$CSN_org4_t3_R,'1=5;2=4;3=3;4=2;5=1')
#df3_prolific$CSN_prod1_t3 <- recode(df3_prolific$CSN_prod1_t3_R, '1=5;2=4;3=3;4=2;5=1')
#df3_prolific$CSN_prod2_t3 <- recode(df3_prolific$CSN_prod2_t3_R,'1=5;2=4;3=3;4=2;5=1')
#df3_prolific$CSN_resp2_t3 <- recode(df3_prolific$CSN_resp2_t3_R,'1=5;2=4;3=3;4=2;5=1')
#df3_prolific$CSN_resp4_t3 <- recode(df3_prolific$CSN_resp4_t3_R, '1=5;2=4;3=3;4=2;5=1') #6

#Neuroticism
#df3_prolific$NE_anx1_t3 <- recode(df3_prolific$NE_anx1_t3_R, '1=5;2=4;3=3;4=2;5=1') 
#df3_prolific$NE_anx4_t3 <- recode(df3_prolific$NE_anx4_t3_R, '1=5;2=4;3=3;4=2;5=1')
#df3_prolific$NE_depr1_t3<- recode(df3_prolific$NE_depr1_t3_R, '1=5;2=4;3=3;4=2;5=1')
#df3_prolific$NE_depr2_t3<- recode(df3_prolific$NE_depr2_t3_R,'1=5;2=4;3=3;4=2;5=1')
#df3_prolific$NE_emo2_t3 <- recode(df3_prolific$NE_emo2_t3_R,'1=5;2=4;3=3;4=2;5=1')
#df3_prolific$NE_emo3_t3 <- recode(df3_prolific$NE_emo3_t3_R,'1=5;2=4;3=3;4=2;5=1') #12

#Emotional stability
#df3_prolific$EST_anx1_t3 <- df3_prolific$NE_anx1_t3_R
#df3_prolific$EST_anx4_t3 <- df3_prolific$NE_anx4_t3_R
#df3_prolific$EST_depr1_t3 <- df3_prolific$NE_depr1_t3_R
#df3_prolific$EST_depr2_t3 <- df3_prolific$NE_depr2_t3_R
#df3_prolific$EST_emo2_t3 <- df3_prolific$NE_emo2_t3_R
#df3_prolific$EST_emo3_t3 <- df3_prolific$NE_emo3_t3_R #18

#df3_prolific$EST_anx2_t3 <- recode(df3_prolific$NE_anx2_t3,'1=5;2=4;3=3;4=2;5=1')
#df3_prolific$EST_anx3_t3 <- recode(df3_prolific$NE_anx3_t3,'1=5;2=4;3=3;4=2;5=1')
#df3_prolific$EST_depr3_t3 <- recode(df3_prolific$NE_depr3_t3, '1=5;2=4;3=3;4=2;5=1')
#df3_prolific$EST_depr4_t3 <- recode(df3_prolific$NE_depr4_t3, '1=5;2=4;3=3;4=2;5=1')
#df3_prolific$EST_emo1_t3 <- recode(df3_prolific$NE_emo1_t3, '1=5;2=4;3=3;4=2;5=1')
#df3_prolific$EST_emo4_t3 <- recode(df3_prolific$NE_emo4_t3, '1=5;2=4;3=3;4=2;5=1') #24

#Extraversion
#df3_prolific$EX_ass3_t3 <- recode(df3_prolific$EX_ass3_t3_R, '1=5;2=4;3=3;4=2;5=1')
#df3_prolific$EX_ass4_t3 <- recode(df3_prolific$EX_ass4_t3_R, '1=5;2=4;3=3;4=2;5=1')
#df3_prolific$EX_so2_t3 <- recode(df3_prolific$EX_so2_t3_R, '1=5;2=4;3=3;4=2;5=1')
#df3_prolific$EX_so3_t3 <- recode(df3_prolific$EX_so3_t3_R, '1=5;2=4;3=3;4=2;5=1')
#df3_prolific$EX_ener1_t3 <- recode(df3_prolific$EX_ener1_t3_R, '1=5;2=4;3=3;4=2;5=1')
#df3_prolific$EX_ener2_t3 <- recode(df3_prolific$EX_ener2_t3_R, '1=5;2=4;3=3;4=2;5=1') # 30

#Agreeableness
#df3_prolific$AG_comp2_t3 <- recode(df3_prolific$AG_comp2_t3_R, '1=5;2=4;3=3;4=2;5=1')
#df3_prolific$AG_comp4_t3<- recode(df3_prolific$AG_comp4_t3_R, '1=5;2=4;3=3;4=2;5=1')
#df3_prolific$AG_tru1_t3 <- recode(df3_prolific$AG_tru1_t3_R, '1=5;2=4;3=3;4=2;5=1')
#df3_prolific$AG_tru3_t3 <- recode(df3_prolific$AG_tru3_t3_R, '1=5;2=4;3=3;4=2;5=1')
#df3_prolific$AG_resp2_t3 <- recode(df3_prolific$AG_resp2_t3_R, '1=5;2=4;3=3;4=2;5=1')
#df3_prolific$AG_resp3_t3 <- recode(df3_prolific$AG_resp3_t3_R, '1=5;2=4;3=3;4=2;5=1') # 36

#Openness
#df3_prolific$OPN_aest1_t3 <- recode(df3_prolific$OPN_aest1_t3_R, '1=5;2=4;3=3;4=2;5=1')
#df3_prolific$OPN_aest4_t3 <- recode(df3_prolific$OPN_aest4_t3_R, '1=5;2=4;3=3;4=2;5=1')
#df3_prolific$OPN_creat2_t3 <- recode(df3_prolific$OPN_creat2_t3_R, '1=5;2=4;3=3;4=2;5=1')
#df3_prolific$OPN_creat3_t3 <- recode(df3_prolific$OPN_creat3_t3_R, '1=5;2=4;3=3;4=2;5=1')
#df3_prolific$OPN_curi2_t3 <- recode(df3_prolific$OPN_curi2_t3_R, '1=5;2=4;3=3;4=2;5=1')
#df3_prolific$OPN_curi4_t3 <- recode(df3_prolific$OPN_curi4_t3_R, '1=5;2=4;3=3;4=2;5=1') #42

#Self esteem
#df3_prolific$SE1_t3 <- recode(df3_prolific$SE1_t3_R, '1=5;2=4;3=3;4=2;5=1') #43


### UMS6 ####
df1_prolific$M_AFF5_t1 <- recode(df1_prolific$M_AFF5_t1_r, '0=5;1=4;2=3;3=2;4=1;5=0')
df1_prolific$M_PW6_t1 <- recode(df1_prolific$M_PW6_t1_r, '0=5;1=4;2=3;3=2;4=1; 5=0')

head(df1_prolific$M_AFF5_t1)
head(df1_prolific$M_AFF5_t1_r)
head(df1_prolific$M_PW6_t1)
head(df1_prolific$M_PW6_t1_r)


### Self-ascribed perfectionism ####
df1_prolific$P2_t1 <- recode(df1_prolific$P2_t1_R, '1=6; 2=5; 3=4; 4=3; 5=2; 6=1')
df1_prolific$P3_t1 <- recode(df1_prolific$P3_t1_R, '1=6; 2=5; 3=4; 4=3; 5=2; 6=1')

head(df1_prolific$P2_t1)
head(df1_prolific$P2_t1_R)
head(df1_prolific$P3_t1)
head(df1_prolific$P3_t1_R)



df1_prolific <- df1_prolific %>%
  relocate(c(ls_bessi_t1), .after = IN_cult6_t1) %>% 
  relocate(c(ls_ums_t1, M_AFF5_t1, M_PW6_t1), .after = M_ACH6_t1) %>% 
  relocate(c(ls_bfi_t1, 
             CSN_org1_t1, CSN_org4_t1, CSN_prod1_t1, CSN_prod2_t1, CSN_resp2_t1, CSN_resp4_t1,
             NE_anx1_t1, NE_anx4_t1, NE_depr1_t1, NE_depr2_t1, NE_emo2_t1, NE_emo3_t1,
             EST_anx1_t1, EST_anx4_t1, EST_depr1_t1, EST_depr2_t1, EST_emo2_t1, EST_emo3_t1,
             EST_anx2_t1, EST_anx3_t1, EST_depr3_t1, EST_depr4_t1, EST_emo1_t1, EST_emo4_t1,
             EX_ass3_t1, EX_ass4_t1, EX_so2_t1, EX_so3_t1, EX_ener1_t1, EX_ener2_t1,
             AG_comp2_t1, AG_comp4_t1, AG_tru1_t1, AG_tru3_t1, AG_resp2_t1, AG_resp3_t1,
             OPN_aest1_t1, OPN_aest4_t1, OPN_creat2_t1, OPN_creat3_t1, OPN_curi2_t1, OPN_curi4_t1, 
             SE1_t1), .after = SEF3_t1) %>%
  relocate(c(P2_t1, P3_t1), .after = P8_t1)


df2_prolific <- df2_prolific %>%
  relocate(c(ls_bessi_t2), .after = IN_cult6_t2) %>% 
  relocate(c(ls_bfi_t2, 
             CSN_org1_t2, CSN_org4_t2, CSN_prod1_t2, CSN_prod2_t2, CSN_resp2_t2, CSN_resp4_t2,
             NE_anx1_t2, NE_anx4_t2, NE_depr1_t2, NE_depr2_t2, NE_emo2_t2, NE_emo3_t2,
             EST_anx1_t2, EST_anx4_t2, EST_depr1_t2, EST_depr2_t2, EST_emo2_t2, EST_emo3_t2,
             EST_anx2_t2, EST_anx3_t2, EST_depr3_t2, EST_depr4_t2, EST_emo1_t2, EST_emo4_t2,
             EX_ass3_t2, EX_ass4_t2, EX_so2_t2, EX_so3_t2, EX_ener1_t2, EX_ener2_t2,
             AG_comp2_t2, AG_comp4_t2, AG_tru1_t2, AG_tru3_t2, AG_resp2_t2, AG_resp3_t2,
             OPN_aest1_t2, OPN_aest4_t2, OPN_creat2_t2, OPN_creat3_t2, OPN_curi2_t2, OPN_curi4_t2, 
             SE1_t2), .after = AG_tru4_t2)



## 1G Combine data ####
sum(is.na(df1_prolific$participated_t1))
table(df1_prolific$participated_t1)



### combine six week data
df_er_prolific <- subset(df_er_prolific, subset = (personid != "llkcmLkKd_m")) #participation in false intervention in week 2 due to a technical error
df_er_prolific <- subset(df_er_prolific, subset = (personid != "p1-1SFfNR_m")) #the same for week 1, started intervention (social engagement) 
df_er_prolific <- subset(df_er_prolific, subset = (personid != "XpKLtuqQf_m")) #the same

intersect(names(df_cg_prolific), names(df_er_prolific))
df_group_prolific <- bind_rows(df_cg_prolific, df_er_prolific) 
sum(duplicated(df_group_prolific$personid))
intersect(names(df_group_prolific), names(df_se_prolific))
df_group_prolific <- bind_rows(df_group_prolific, df_se_prolific) 
sum(duplicated(df_group_prolific$personid))
#df_group_prolific$personid[duplicated(df_group_prolific$personid)]

## t2
sum(is.na(df2_prolific$participated_t2))
table(df2_prolific$participated_t2)

### combine t3 ##
#

## 1H Instructed items: Attention check ####
### We excluded data within a time point if the attention check was failed (instructed item)
### Time 1 #### 

round(prop.table(table(df1_prolific$BESSI_check1))*100, 2) # 2 is correct

round(prop.table(table(df1_prolific$validity_check1))*100, 2) # answer category 5 is correct 
sum(is.na(df1_prolific$validity_check1))

round(prop.table(table(df1_prolific$validity_check2))*100, 2) # answer category 3 is correct 
sum(is.na(df1_prolific$validity_check2))

table(df1_prolific$validity_check1 == 5 & df1_prolific$validity_check2 == 3 & !is.na(df1_prolific$ended_t1))


df1_prolific <- df1_prolific %>%
  mutate(
    across(
      -c(prolific, personid, sex, age, germany, country, state, marital, relation_status, relation_cohab, edu, status, study_discipline, participated_t1),
      ~ replace(.x, validity_check1 %in% c(1, 2, 3, 4), NA)
    )
  )


df1_prolific <- df1_prolific %>%
  mutate(
    across(
      -c(prolific, personid, sex, age, germany, country, state, marital, relation_status, relation_cohab, edu, status, study_discipline, participated_t1),
      ~ replace(.x, validity_check2 %in% c(1, 2, 4, 5), NA)
    )
  )

#df1_prolific <- subset(df1_prolific, subset = !is.na(validity_check1))
#df1_prolific <- subset(df1_prolific, subset = !is.na(validity_check2))

sum(is.na(df1_prolific$ended_t1))


### Time 2 ####

round(prop.table(table(df2_prolific$BESSI_check0_t2))*100, 2) # 2 is correct
#round(prop.table(table(df2_prolific$BESSI_check2_t2))*100, 2) # this item was not asked

round(prop.table(table(df2_prolific$validity1_t2))*100, 2) # answer category 5 is correct 

#df2_prolific <- subset(df2_prolific, !validity1_t2 %in% c(1,2,3,4))
df2_prolific <- df2_prolific %>%
  mutate(
    across(
      -c(prolific, personid, participated_t2),
      ~ replace(.x, validity1_t2 %in% c(1, 2, 3, 4), NA)
    )
  )


#sum(is.na(df2_prolific$validity1_t2))
#df2_prolific <- subset(df2_prolific, !is.na(validity1_t2)) 

## Note that some participants did not complete the BESSI and subsequent questionnaires at T2. 
## We decided to retain these data even though it is unclear whether the attention check would have been answered correctly.

### Time 3 ####

#round(prop.table(table(df3_prolific$BESSI_check1_t3))*100, 2) # 2 is correct
#round(prop.table(table(df3_prolific$BESSI_check2_t3))*100, 2) # 1 is correct
#sum(is.na(df3_prolific$BESSI_check2_t3))

## Please note that the item "BESSI_check1_t3" could have confused the participants, because if they answered correctly, the item "BESSI_check2_t3" appeared.
## Please note that "BESSI_check1_t3" was replaced by an item with same name as well as the BESSI_check2_t3 (identical to the items at T1); i.e., the missings are by design

#round(prop.table(table(df3_prolific$validity1_t3))*100, 2) # answer category 5 is correct 
#df3_prolific <- subset(df3_prolific, validity1_t3 == 5)


## 1I Last problematic person data ####


### data for students ####
#sum(is.na(df_prolific$group_selection))

#df_prep <- full_join(df1_prolific, df_prolific, by = "personid")
#df_prep <- full_join(df_prep, subset(df2_prolific, select = c(3, 277:305)), by = "personid")

#df_kazemi_prolific <- df_prep %>% select(c(4:6, 8:9, 12:18,
#                                  created_bfi_t1, ended_bfi_t1,
#                              EX_so1_t1, EX_so2_t1, EX_so3_t1, EX_so4_t1,
#                              EX_ass1_t1, EX_ass2_t1, EX_ass3_t1, EX_ass4_t1,
#                              EX_ener1_t1, EX_ener2_t1, EX_ener3_t1, EX_ener4_t1,
#                              SEF1_t1, SEF2_t1, SEF3_t1, created_group, ended_group,
#                              ER_motivation_t1, SE_motivation_t1,
#                              group_selection, other_skill, ER_level_t1, SE_level_t1,
#                              
#                              created_ig_t2, ended_ig_t2, ER_level_t2, SE_level_t2))

#sum(!is.na(df_kazemi_prolific$SEF3_t1)) #245
#sum(!is.na(df_kazemi_prolific$group_selection)) #214
#sum(!is.na(df_kazemi_prolific$ER_level_t2)) #72
#sum(!is.na(df_kazemi_prolific$SE_level_t2)) #80

#save(df_kazemi_prolific, file="data/data_kazemi_prolific.Rda")


#df_ochs_prolific <- df_prep %>% select(c(4:6, 8:9, 12:18,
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
  
#sum(!is.na(df_ochs_prolific$LS_t1)) #245
#sum(!is.na(df_ochs_prolific$LS_t2)) #123

#save(df_ochs_prolific, file="data/data_ochs_prolific.Rda")

#rm(df_kazemi_prolific, df_prep, df_ochs_prolific)

sum(is.na(df1_prolific$participated_t1))
sum(is.na(df2_prolific$participated_t2))

df2_prolific <- df2_prolific %>%
  relocate(c(ER_level_t2, SE_level_t2), .after = train_question)


# 2 Internal consistency + mean scores ####
## T1 BESSI ####
### Self-Management skill facets ####
df1_prolific$SM_TIME1 <- rowMeans(subset(df1_prolific, select = c(SM_time1_t1, SM_time2_t1, SM_time3_t1, SM_time4_t1, SM_time5_t1, SM_time6_t1)), na.rm = T)
df1_prolific$SM_CONS1 <- rowMeans(subset(df1_prolific, select = c(SM_cons1_t1, SM_cons2_t1, SM_cons3_t1, SM_cons4_t1, SM_cons5_t1, SM_cons6_t1)), na.rm = T)
df1_prolific$SM_ENER1 <- rowMeans(subset(df1_prolific, select = c(SM_ener1_t1, SM_ener2_t1, SM_ener3_t1, SM_ener4_t1, SM_ener5_t1, SM_ener6_t1)), na.rm = T)
df1_prolific$SM_ORGA1 <- rowMeans(subset(df1_prolific, select = c(SM_orga1_t1, SM_orga2_t1, SM_orga3_t1, SM_orga4_t1, SM_orga5_t1, SM_orga6_t1)), na.rm = T)
df1_prolific$SM_TAFO1 <- rowMeans(subset(df1_prolific, select = c(SM_tafo1_t1, SM_tafo2_t1, SM_tafo3_t1, SM_tafo4_t1, SM_tafo5_t1, SM_tafo6_t1)), na.rm = T)
df1_prolific$SM_DETA1 <- rowMeans(subset(df1_prolific, select = c(SM_deta1_t1, SM_deta2_t1, SM_deta3_t1, SM_deta4_t1, SM_deta5_t1, SM_deta6_t1)), na.rm = T)
df1_prolific$SM_RULE1 <- rowMeans(subset(df1_prolific, select = c(SM_rule1_t1, SM_rule2_t1, SM_rule3_t1, SM_rule4_t1, SM_rule5_t1, SM_rule6_t1)), na.rm = T)
df1_prolific$SM_RESP1 <- rowMeans(subset(df1_prolific, select = c(SM_resp1_t1, SM_resp2_t1, SM_resp3_t1, SM_resp4_t1, SM_resp5_t1, SM_resp6_t1)), na.rm = T)
df1_prolific$SM_GOAL1 <- rowMeans(subset(df1_prolific, select = c(SM_goal1_t1, SM_goal2_t1, SM_goal3_t1, SM_goal4_t1, SM_goal5_t1, SM_goal6_t1)), na.rm = T)
df1_prolific$SM_DECI1 <- rowMeans(subset(df1_prolific, select = c(SM_deci1_t1, SM_deci2_t1, SM_deci3_t1, SM_deci4_t1, SM_deci5_t1, SM_deci6_t1)), na.rm = T)
df1_prolific$SM_INDE1 <- rowMeans(subset(df1_prolific, select = c(SM_inde1_t1, SM_inde2_t1, SM_inde3_t1, SM_inde4_t1, SM_inde5_t1, SM_inde6_t1)), na.rm = T)

psych::alpha(subset(df1_prolific, select = c(SM_TIME1, SM_CONS1, SM_ENER1, SM_ORGA1, SM_TAFO1, SM_DETA1, SM_RULE1, SM_RESP1, SM_GOAL1, SM_DECI1, SM_INDE1)), check.keys = T)
psych::alpha(subset(df1_prolific, select = c(SM_time1_t1, SM_time2_t1, SM_time3_t1, SM_time4_t1, SM_time5_t1, SM_time6_t1)), check.keys = T)
psych::alpha(subset(df1_prolific, select = c(SM_cons1_t1, SM_cons2_t1, SM_cons3_t1, SM_cons4_t1, SM_cons5_t1, SM_cons6_t1)), check.keys = T)
psych::alpha(subset(df1_prolific, select = c(SM_ener1_t1, SM_ener2_t1, SM_ener3_t1, SM_ener4_t1, SM_ener5_t1, SM_ener6_t1)), check.keys = T)
psych::alpha(subset(df1_prolific, select = c(SM_orga1_t1, SM_orga2_t1, SM_orga3_t1, SM_orga4_t1, SM_orga5_t1, SM_orga6_t1)), check.keys = T)
psych::alpha(subset(df1_prolific, select = c(SM_tafo1_t1, SM_tafo2_t1, SM_tafo3_t1, SM_tafo4_t1, SM_tafo5_t1, SM_tafo6_t1)), check.keys = T)
psych::alpha(subset(df1_prolific, select = c(SM_deta1_t1, SM_deta2_t1, SM_deta3_t1, SM_deta4_t1, SM_deta5_t1, SM_deta6_t1)), check.keys = T)
psych::alpha(subset(df1_prolific, select = c(SM_rule1_t1, SM_rule2_t1, SM_rule3_t1, SM_rule4_t1, SM_rule5_t1, SM_rule6_t1)), check.keys = T)
psych::alpha(subset(df1_prolific, select = c(SM_resp1_t1, SM_resp2_t1, SM_resp3_t1, SM_resp4_t1, SM_resp5_t1, SM_resp6_t1)), check.keys = T)
psych::alpha(subset(df1_prolific, select = c(SM_goal1_t1, SM_goal2_t1, SM_goal3_t1, SM_goal4_t1, SM_goal5_t1, SM_goal6_t1)), check.keys = T)
psych::alpha(subset(df1_prolific, select = c(SM_deci1_t1, SM_deci2_t1, SM_deci3_t1, SM_deci4_t1, SM_deci5_t1, SM_deci6_t1)), check.keys = T)
psych::alpha(subset(df1_prolific, select = c(SM_inde1_t1, SM_inde2_t1, SM_inde3_t1, SM_inde4_t1, SM_inde5_t1, SM_inde6_t1)), check.keys = T)

### Social Engagement skill facets ####
df1_prolific$SE_CONV1 <- rowMeans(subset(df1_prolific, select = c(SE_conv1_t1, SE_conv2_t1, SE_conv3_t1, SE_conv4_t1, SE_conv5_t1, SE_conv6_t1)), na.rm = T)
df1_prolific$SE_LEAD1 <- rowMeans(subset(df1_prolific, select = c(SE_lead1_t1, SE_lead2_t1, SE_lead3_t1, SE_lead4_t1, SE_lead5_t1, SE_lead6_t1)), na.rm = T)
df1_prolific$SE_PERS1 <- rowMeans(subset(df1_prolific, select = c(SE_pers1_t1, SE_pers2_t1, SE_pers3_t1, SE_pers4_t1, SE_pers5_t1, SE_pers6_t1)), na.rm = T)
df1_prolific$SE_EXPR1 <- rowMeans(subset(df1_prolific, select = c(SE_expr1_t1, SE_expr2_t1, SE_expr3_t1, SE_expr4_t1, SE_expr5_t1, SE_expr6_t1)), na.rm = T)

psych::alpha(subset(df1_prolific, select = c(SE_CONV1, SE_LEAD1, SE_PERS1, SE_EXPR1)), check.keys = T)
psych::alpha(subset(df1_prolific, select = c(SE_conv1_t1, SE_conv2_t1, SE_conv3_t1, SE_conv4_t1, SE_conv5_t1, SE_conv6_t1)), check.keys = T)
psych::alpha(subset(df1_prolific, select = c(SE_lead1_t1, SE_lead2_t1, SE_lead3_t1, SE_lead4_t1, SE_lead5_t1, SE_lead6_t1)), check.keys = T)
psych::alpha(subset(df1_prolific, select = c(SE_pers1_t1, SE_pers2_t1, SE_pers3_t1, SE_pers4_t1, SE_pers5_t1, SE_pers6_t1)), check.keys = T)
psych::alpha(subset(df1_prolific, select = c(SE_expr1_t1, SE_expr2_t1, SE_expr3_t1, SE_expr4_t1, SE_expr5_t1, SE_expr6_t1)), check.keys = T)

### Cooperation skill facets ####
df1_prolific$CO_EMPA1 <- rowMeans(subset(df1_prolific, select = c(CO_empa1_t1, CO_empa2_t1, CO_empa3_t1, CO_empa4_t1, CO_empa5_t1, CO_empa6_t1)), na.rm = T)
df1_prolific$CO_TRU1 <- rowMeans(subset(df1_prolific, select = c(CO_tru1_t1, CO_tru2_t1, CO_tru3_t1, CO_tru4_t1, CO_tru5_t1, CO_tru6_t1)), na.rm = T)
df1_prolific$CO_SOHA1 <- rowMeans(subset(df1_prolific, select = c(CO_soha1_t1, CO_soha2_t1, CO_soha3_t1, CO_soha4_t1, CO_soha5_t1, CO_soha6_t1)), na.rm = T)
df1_prolific$CO_INTE1 <- rowMeans(subset(df1_prolific, select = c(CO_inte1_t1, CO_inte2_t1, CO_inte3_t1, CO_inte4_t1, CO_inte5_t1, CO_inte6_t1)), na.rm = T)
df1_prolific$CO_TEAM1 <- rowMeans(subset(df1_prolific, select = c(CO_team1_t1, CO_team2_t1, CO_team3_t1, CO_team4_t1, CO_team5_t1, CO_team6_t1)), na.rm = T)

psych::alpha(subset(df1_prolific, select = c(CO_EMPA1, CO_TRU1, CO_SOHA1, CO_INTE1, CO_TEAM1)), check.keys = T)
psych::alpha(subset(df1_prolific, select = c(CO_empa1_t1, CO_empa2_t1, CO_empa3_t1, CO_empa4_t1, CO_empa5_t1, CO_empa6_t1)), check.keys = T)
psych::alpha(subset(df1_prolific, select = c(CO_tru1_t1, CO_tru2_t1, CO_tru3_t1, CO_tru4_t1, CO_tru5_t1, CO_tru6_t1)), check.keys = T)
psych::alpha(subset(df1_prolific, select = c(CO_soha1_t1, CO_soha2_t1, CO_soha3_t1, CO_soha4_t1, CO_soha5_t1, CO_soha6_t1)), check.keys = T)
psych::alpha(subset(df1_prolific, select = c(CO_inte1_t1, CO_inte2_t1, CO_inte3_t1, CO_inte4_t1, CO_inte5_t1, CO_inte6_t1)), check.keys = T)
psych::alpha(subset(df1_prolific, select = c(CO_team1_t1, CO_team2_t1, CO_team3_t1, CO_team4_t1, CO_team5_t1, CO_team6_t1)), check.keys = T)


### Emotional resilience skill facets ####
df1_prolific$ER_STRE1 <- rowMeans(subset(df1_prolific, select = c(ER_stre1_t1, ER_stre2_t1, ER_stre3_t1, ER_stre4_t1, ER_stre5_t1, ER_stre6_t1)), na.rm = T)
df1_prolific$ER_OPTI1 <- rowMeans(subset(df1_prolific, select = c(ER_opti1_t1, ER_opti2_t1, ER_opti3_t1, ER_opti4_t1, ER_opti5_t1, ER_opti6_t1)), na.rm = T)
df1_prolific$ER_ANGM1 <- rowMeans(subset(df1_prolific, select = c(ER_angm1_t1, ER_angm2_t1, ER_angm3_t1, ER_angm4_t1, ER_angm5_t1, ER_angm6_t1)), na.rm = T)
df1_prolific$ER_CONF1 <- rowMeans(subset(df1_prolific, select = c(ER_conf1_t1, ER_conf2_t1, ER_conf3_t1, ER_conf4_t1, ER_conf5_t1, ER_conf6_t1)), na.rm = T)
df1_prolific$ER_IMPU1 <- rowMeans(subset(df1_prolific, select = c(ER_impu1_t1, ER_impu2_t1, ER_impu3_t1, ER_impu4_t1, ER_impu5_t1, ER_impu6_t1)), na.rm = T)

psych::alpha(subset(df1_prolific, select = c(ER_STRE1, ER_OPTI1, ER_ANGM1, ER_CONF1, ER_IMPU1)), check.keys = T)
psych::alpha(subset(df1_prolific, select = c(ER_stre1_t1, ER_stre2_t1, ER_stre3_t1, ER_stre4_t1, ER_stre5_t1, ER_stre6_t1)), check.keys = T)
psych::alpha(subset(df1_prolific, select = c(ER_opti1_t1, ER_opti2_t1, ER_opti3_t1, ER_opti4_t1, ER_opti5_t1, ER_opti6_t1)), check.keys = T)
psych::alpha(subset(df1_prolific, select = c(ER_angm1_t1, ER_angm2_t1, ER_angm3_t1, ER_angm4_t1, ER_angm5_t1, ER_angm6_t1)), check.keys = T)
psych::alpha(subset(df1_prolific, select = c(ER_conf1_t1, ER_conf2_t1, ER_conf3_t1, ER_conf4_t1, ER_conf5_t1, ER_conf6_t1)), check.keys = T)
psych::alpha(subset(df1_prolific, select = c(ER_impu1_t1, ER_impu2_t1, ER_impu3_t1, ER_impu4_t1, ER_impu5_t1, ER_impu6_t1)), check.keys = T)


### Innovation skill facets ####
df1_prolific$IN_CURI1 <- rowMeans(subset(df1_prolific, select = c(IN_curi1_t1, IN_curi2_t1, IN_curi3_t1, IN_curi4_t1, IN_curi5_t1, IN_curi6_t1)), na.rm = T)
df1_prolific$IN_CREA1 <- rowMeans(subset(df1_prolific, select = c(IN_crea1_t1, IN_crea2_t1, IN_crea3_t1, IN_crea4_t1, IN_crea5_t1, IN_crea6_t1)), na.rm = T)
df1_prolific$IN_INFO1 <- rowMeans(subset(df1_prolific, select = c(IN_info1_t1, IN_info2_t1, IN_info3_t1, IN_info4_t1, IN_info5_t1, IN_info6_t1)), na.rm = T)
df1_prolific$IN_CULT1 <- rowMeans(subset(df1_prolific, select = c(IN_cult1_t1, IN_cult2_t1, IN_cult3_t1, IN_cult4_t1, IN_cult5_t1, IN_cult6_t1)), na.rm = T)
df1_prolific$IN_ART1 <- rowMeans(subset(df1_prolific, select = c(IN_art1_t1, IN_art2_t1, IN_art3_t1, IN_art4_t1, IN_art5_t1, IN_art6_t1)), na.rm = T)

psych::alpha(subset(df1_prolific, select = c(IN_CURI1, IN_CREA1, IN_INFO1, IN_CULT1, IN_ART1)), check.keys = T)
psych::alpha(subset(df1_prolific, select = c(IN_curi1_t1, IN_curi2_t1, IN_curi3_t1, IN_curi4_t1, IN_curi5_t1, IN_curi6_t1)), check.keys = T)
psych::alpha(subset(df1_prolific, select = c(IN_crea1_t1, IN_crea2_t1, IN_crea3_t1, IN_crea4_t1, IN_crea5_t1, IN_crea6_t1)), check.keys = T)
psych::alpha(subset(df1_prolific, select = c(IN_info1_t1, IN_info2_t1, IN_info3_t1, IN_info4_t1, IN_info5_t1, IN_info6_t1)), check.keys = T)
psych::alpha(subset(df1_prolific, select = c(IN_cult1_t1, IN_cult2_t1, IN_cult3_t1, IN_cult4_t1, IN_cult5_t1, IN_cult6_t1)), check.keys = T)
psych::alpha(subset(df1_prolific, select = c(IN_art1_t1, IN_art2_t1, IN_art3_t1, IN_art4_t1, IN_art5_t1, IN_art6_t1)), check.keys = T)

### Compound skills ####
psych::alpha(subset(df1_prolific, select = c(refl1_t1, refl2_t1, refl3_t1, refl4_t1, refl5_t1, refl6_t1)), check.keys = T)
psych::alpha(subset(df1_prolific, select = c(adap1_t1, adap2_t1, adap3_t1, adap4_t1, adap5_t1, adap6_t1)), check.keys = T)

df1_prolific$REFL1 <- rowMeans(subset(df1_prolific, select = c(refl1_t1, refl2_t1, refl3_t1, refl4_t1, refl5_t1, refl6_t1)), na.rm = T)
df1_prolific$ADAP1 <- rowMeans(subset(df1_prolific, select = c(adap1_t1, adap2_t1, adap3_t1, adap4_t1, adap5_t1, adap6_t1)), na.rm = T)

### Domains ####
df1_prolific$SMD1 <- rowMeans(subset(df1_prolific, select = c(SM_TIME1, SM_CONS1, SM_ENER1, SM_ORGA1, SM_TAFO1, SM_DETA1, SM_RULE1, SM_RESP1, SM_GOAL1, SM_DECI1, SM_INDE1)), na.rm = T)
df1_prolific$SED1 <- rowMeans(subset(df1_prolific, select = c(SE_CONV1, SE_LEAD1, SE_PERS1, SE_EXPR1)), na.rm = T)
df1_prolific$COD1 <- rowMeans(subset(df1_prolific, select = c(CO_EMPA1, CO_TRU1, CO_SOHA1, CO_INTE1, CO_TEAM1)), na.rm = T)
df1_prolific$ERD1 <- rowMeans(subset(df1_prolific, select = c(ER_STRE1, ER_OPTI1, ER_ANGM1, ER_CONF1, ER_IMPU1)), na.rm = T)
df1_prolific$IND1 <- rowMeans(subset(df1_prolific, select = c(IN_CURI1, IN_CREA1, IN_INFO1, IN_CULT1, IN_ART1)), na.rm = T)

## T2 BESSI ####
### Self-Management skill facets ####
df2_prolific$SM_TIME2 <- rowMeans(subset(df2_prolific, select = c(SM_time1_t2, SM_time2_t2, SM_time3_t2, SM_time4_t2, SM_time5_t2, SM_time6_t2)), na.rm = T)
df2_prolific$SM_CONS2 <- rowMeans(subset(df2_prolific, select = c(SM_cons1_t2, SM_cons2_t2, SM_cons3_t2, SM_cons4_t2, SM_cons5_t2, SM_cons6_t2)), na.rm = T)
df2_prolific$SM_ENER2 <- rowMeans(subset(df2_prolific, select = c(SM_ener1_t2, SM_ener2_t2, SM_ener3_t2, SM_ener4_t2, SM_ener5_t2, SM_ener6_t2)), na.rm = T)
df2_prolific$SM_ORGA2 <- rowMeans(subset(df2_prolific, select = c(SM_orga1_t2, SM_orga2_t2, SM_orga3_t2, SM_orga4_t2, SM_orga5_t2, SM_orga6_t2)), na.rm = T)
df2_prolific$SM_TAFO2 <- rowMeans(subset(df2_prolific, select = c(SM_tafo1_t2, SM_tafo2_t2, SM_tafo3_t2, SM_tafo4_t2, SM_tafo5_t2, SM_tafo6_t2)), na.rm = T)
df2_prolific$SM_DETA2 <- rowMeans(subset(df2_prolific, select = c(SM_deta1_t2, SM_deta2_t2, SM_deta3_t2, SM_deta4_t2, SM_deta5_t2, SM_deta6_t2)), na.rm = T)
df2_prolific$SM_RULE2 <- rowMeans(subset(df2_prolific, select = c(SM_rule1_t2, SM_rule2_t2, SM_rule3_t2, SM_rule4_t2, SM_rule5_t2, SM_rule6_t2)), na.rm = T)
df2_prolific$SM_RESP2 <- rowMeans(subset(df2_prolific, select = c(SM_resp1_t2, SM_resp2_t2, SM_resp3_t2, SM_resp4_t2, SM_resp5_t2, SM_resp6_t2)), na.rm = T)
df2_prolific$SM_GOAL2 <- rowMeans(subset(df2_prolific, select = c(SM_goal1_t2, SM_goal2_t2, SM_goal3_t2, SM_goal4_t2, SM_goal5_t2, SM_goal6_t2)), na.rm = T)
df2_prolific$SM_DECI2 <- rowMeans(subset(df2_prolific, select = c(SM_deci1_t2, SM_deci2_t2, SM_deci3_t2, SM_deci4_t2, SM_deci5_t2, SM_deci6_t2)), na.rm = T)
df2_prolific$SM_INDE2 <- rowMeans(subset(df2_prolific, select = c(SM_inde1_t2, SM_inde2_t2, SM_inde3_t2, SM_inde4_t2, SM_inde5_t2, SM_inde6_t2)), na.rm = T)

psych::alpha(subset(df2_prolific, select = c(SM_TIME2, SM_CONS2, SM_ENER2, SM_ORGA2, SM_TAFO2, SM_DETA2, SM_RULE2, SM_RESP2, SM_GOAL2, SM_DECI2, SM_INDE2)), check.keys = T)
psych::alpha(subset(df2_prolific, select = c(SM_time1_t2, SM_time2_t2, SM_time3_t2, SM_time4_t2, SM_time5_t2, SM_time6_t2)), check.keys = T)
psych::alpha(subset(df2_prolific, select = c(SM_cons1_t2, SM_cons2_t2, SM_cons3_t2, SM_cons4_t2, SM_cons5_t2, SM_cons6_t2)), check.keys = T)
psych::alpha(subset(df2_prolific, select = c(SM_ener1_t2, SM_ener2_t2, SM_ener3_t2, SM_ener4_t2, SM_ener5_t2, SM_ener6_t2)), check.keys = T)
psych::alpha(subset(df2_prolific, select = c(SM_orga1_t2, SM_orga2_t2, SM_orga3_t2, SM_orga4_t2, SM_orga5_t2, SM_orga6_t2)), check.keys = T)
psych::alpha(subset(df2_prolific, select = c(SM_tafo1_t2, SM_tafo2_t2, SM_tafo3_t2, SM_tafo4_t2, SM_tafo5_t2, SM_tafo6_t2)), check.keys = T)
psych::alpha(subset(df2_prolific, select = c(SM_deta1_t2, SM_deta2_t2, SM_deta3_t2, SM_deta4_t2, SM_deta5_t2, SM_deta6_t2)), check.keys = T)
psych::alpha(subset(df2_prolific, select = c(SM_rule1_t2, SM_rule2_t2, SM_rule3_t2, SM_rule4_t2, SM_rule5_t2, SM_rule6_t2)), check.keys = T)
psych::alpha(subset(df2_prolific, select = c(SM_resp1_t2, SM_resp2_t2, SM_resp3_t2, SM_resp4_t2, SM_resp5_t2, SM_resp6_t2)), check.keys = T)
psych::alpha(subset(df2_prolific, select = c(SM_goal1_t2, SM_goal2_t2, SM_goal3_t2, SM_goal4_t2, SM_goal5_t2, SM_goal6_t2)), check.keys = T)
psych::alpha(subset(df2_prolific, select = c(SM_deci1_t2, SM_deci2_t2, SM_deci3_t2, SM_deci4_t2, SM_deci5_t2, SM_deci6_t2)), check.keys = T)
psych::alpha(subset(df2_prolific, select = c(SM_inde1_t2, SM_inde2_t2, SM_inde3_t2, SM_inde4_t2, SM_inde5_t2, SM_inde6_t2)), check.keys = T)


### Social Engagement skill facets ####
df2_prolific$SE_CONV2 <- rowMeans(subset(df2_prolific, select = c(SE_conv1_t2, SE_conv2_t2, SE_conv3_t2, SE_conv4_t2, SE_conv5_t2, SE_conv6_t2)), na.rm = T)
df2_prolific$SE_LEAD2 <- rowMeans(subset(df2_prolific, select = c(SE_lead1_t2, SE_lead2_t2, SE_lead3_t2, SE_lead4_t2, SE_lead5_t2, SE_lead6_t2)), na.rm = T)
df2_prolific$SE_PERS2 <- rowMeans(subset(df2_prolific, select = c(SE_pers1_t2, SE_pers2_t2, SE_pers3_t2, SE_pers4_t2, SE_pers5_t2, SE_pers6_t2)), na.rm = T)
df2_prolific$SE_EXPR2 <- rowMeans(subset(df2_prolific, select = c(SE_expr1_t2, SE_expr2_t2, SE_expr3_t2, SE_expr4_t2, SE_expr5_t2, SE_expr6_t2)), na.rm = T)

psych::alpha(subset(df2_prolific, select = c(SE_CONV2, SE_LEAD2, SE_PERS2, SE_EXPR2)), check.keys = T)
psych::alpha(subset(df2_prolific, select = c(SE_conv1_t2, SE_conv2_t2, SE_conv3_t2, SE_conv4_t2, SE_conv5_t2, SE_conv6_t2)), check.keys = T)
psych::alpha(subset(df2_prolific, select = c(SE_lead1_t2, SE_lead2_t2, SE_lead3_t2, SE_lead4_t2, SE_lead5_t2, SE_lead6_t2)), check.keys = T)
psych::alpha(subset(df2_prolific, select = c(SE_pers1_t2, SE_pers2_t2, SE_pers3_t2, SE_pers4_t2, SE_pers5_t2, SE_pers6_t2)), check.keys = T)
psych::alpha(subset(df2_prolific, select = c(SE_expr1_t2, SE_expr2_t2, SE_expr3_t2, SE_expr4_t2, SE_expr5_t2, SE_expr6_t2)), check.keys = T)


### Cooperation skill facets ####
df2_prolific$CO_EMPA2 <- rowMeans(subset(df2_prolific, select = c(CO_empa1_t2, CO_empa2_t2, CO_empa3_t2, CO_empa4_t2, CO_empa5_t2, CO_empa6_t2)), na.rm = T)
df2_prolific$CO_TRU2 <- rowMeans(subset(df2_prolific, select = c(CO_tru1_t2, CO_tru2_t2, CO_tru3_t2, CO_tru4_t2, CO_tru5_t2, CO_tru6_t2)), na.rm = T)
df2_prolific$CO_SOHA2 <- rowMeans(subset(df2_prolific, select = c(CO_soha1_t2, CO_soha2_t2, CO_soha3_t2, CO_soha4_t2, CO_soha5_t2, CO_soha6_t2)), na.rm = T)
df2_prolific$CO_INTE2 <- rowMeans(subset(df2_prolific, select = c(CO_inte1_t2, CO_inte2_t2, CO_inte3_t2, CO_inte4_t2, CO_inte5_t2, CO_inte6_t2)), na.rm = T)
df2_prolific$CO_TEAM2 <- rowMeans(subset(df2_prolific, select = c(CO_team1_t2, CO_team2_t2, CO_team3_t2, CO_team4_t2, CO_team5_t2, CO_team6_t2)), na.rm = T)

psych::alpha(subset(df2_prolific, select = c(CO_EMPA2, CO_TRU2, CO_SOHA2, CO_INTE2, CO_TEAM2)), check.keys = T)
psych::alpha(subset(df2_prolific, select = c(CO_empa1_t2, CO_empa2_t2, CO_empa3_t2, CO_empa4_t2, CO_empa5_t2, CO_empa6_t2)), check.keys = T)
psych::alpha(subset(df2_prolific, select = c(CO_tru1_t2, CO_tru2_t2, CO_tru3_t2, CO_tru4_t2, CO_tru5_t2, CO_tru6_t2)), check.keys = T)
psych::alpha(subset(df2_prolific, select = c(CO_soha1_t2, CO_soha2_t2, CO_soha3_t2, CO_soha4_t2, CO_soha5_t2, CO_soha6_t2)), check.keys = T)
psych::alpha(subset(df2_prolific, select = c(CO_inte1_t2, CO_inte2_t2, CO_inte3_t2, CO_inte4_t2, CO_inte5_t2, CO_inte6_t2)), check.keys = T)
psych::alpha(subset(df2_prolific, select = c(CO_team1_t2, CO_team2_t2, CO_team3_t2, CO_team4_t2, CO_team5_t2, CO_team6_t2)), check.keys = T)


### Emotional resilience skill facets ####
df2_prolific$ER_STRE2 <- rowMeans(subset(df2_prolific, select = c(ER_stre1_t2, ER_stre2_t2, ER_stre3_t2, ER_stre4_t2, ER_stre5_t2, ER_stre6_t2)), na.rm = T)
df2_prolific$ER_OPTI2 <- rowMeans(subset(df2_prolific, select = c(ER_opti1_t2, ER_opti2_t2, ER_opti3_t2, ER_opti4_t2, ER_opti5_t2, ER_opti6_t2)), na.rm = T)
df2_prolific$ER_ANGM2 <- rowMeans(subset(df2_prolific, select = c(ER_angm1_t2, ER_angm2_t2, ER_angm3_t2, ER_angm4_t2, ER_angm5_t2, ER_angm6_t2)), na.rm = T)
df2_prolific$ER_CONF2 <- rowMeans(subset(df2_prolific, select = c(ER_conf1_t2, ER_conf2_t2, ER_conf3_t2, ER_conf4_t2, ER_conf5_t2, ER_conf6_t2)), na.rm = T)
df2_prolific$ER_IMPU2 <- rowMeans(subset(df2_prolific, select = c(ER_impu1_t2, ER_impu2_t2, ER_impu3_t2, ER_impu4_t2, ER_impu5_t2, ER_impu6_t2)), na.rm = T)

psych::alpha(subset(df2_prolific, select = c(ER_STRE2, ER_OPTI2, ER_ANGM2, ER_CONF2, ER_IMPU2)), check.keys = T)
psych::alpha(subset(df2_prolific, select = c(ER_stre1_t2, ER_stre2_t2, ER_stre3_t2, ER_stre4_t2, ER_stre5_t2, ER_stre6_t2)), check.keys = T)
psych::alpha(subset(df2_prolific, select = c(ER_opti1_t2, ER_opti2_t2, ER_opti3_t2, ER_opti4_t2, ER_opti5_t2, ER_opti6_t2)), check.keys = T)
psych::alpha(subset(df2_prolific, select = c(ER_angm1_t2, ER_angm2_t2, ER_angm3_t2, ER_angm4_t2, ER_angm5_t2, ER_angm6_t2)), check.keys = T)
psych::alpha(subset(df2_prolific, select = c(ER_conf1_t2, ER_conf2_t2, ER_conf3_t2, ER_conf4_t2, ER_conf5_t2, ER_conf6_t2)), check.keys = T)
psych::alpha(subset(df2_prolific, select = c(ER_impu1_t2, ER_impu2_t2, ER_impu3_t2, ER_impu4_t2, ER_impu5_t2, ER_impu6_t2)), check.keys = T)


### Innovation skill facets ####
df2_prolific$IN_CURI2 <- rowMeans(subset(df2_prolific, select = c(IN_curi1_t2, IN_curi2_t2, IN_curi3_t2, IN_curi4_t2, IN_curi5_t2, IN_curi6_t2)), na.rm = T)
df2_prolific$IN_CREA2 <- rowMeans(subset(df2_prolific, select = c(IN_crea1_t2, IN_crea2_t2, IN_crea3_t2, IN_crea4_t2, IN_crea5_t2, IN_crea6_t2)), na.rm = T)
df2_prolific$IN_INFO2 <- rowMeans(subset(df2_prolific, select = c(IN_info1_t2, IN_info2_t2, IN_info3_t2, IN_info4_t2, IN_info5_t2, IN_info6_t2)), na.rm = T)
df2_prolific$IN_CULT2 <- rowMeans(subset(df2_prolific, select = c(IN_cult2_t2, IN_cult2_t2, IN_cult3_t2, IN_cult4_t2, IN_cult5_t2, IN_cult6_t2)), na.rm = T)
df2_prolific$IN_ART2 <- rowMeans(subset(df2_prolific, select = c(IN_art1_t2, IN_art2_t2, IN_art3_t2, IN_art4_t2, IN_art5_t2, IN_art6_t2)), na.rm = T)

psych::alpha(subset(df2_prolific, select = c(IN_CURI2, IN_CREA2, IN_INFO2, IN_CULT2, IN_ART2)), check.keys = T)
psych::alpha(subset(df2_prolific, select = c(IN_curi1_t2, IN_curi2_t2, IN_curi3_t2, IN_curi4_t2, IN_curi5_t2, IN_curi6_t2)), check.keys = T)
psych::alpha(subset(df2_prolific, select = c(IN_crea1_t2, IN_crea2_t2, IN_crea3_t2, IN_crea4_t2, IN_crea5_t2, IN_crea6_t2)), check.keys = T)
psych::alpha(subset(df2_prolific, select = c(IN_info1_t2, IN_info2_t2, IN_info3_t2, IN_info4_t2, IN_info5_t2, IN_info6_t2)), check.keys = T)
psych::alpha(subset(df2_prolific, select = c(IN_cult1_t2, IN_cult2_t2, IN_cult3_t2, IN_cult4_t2, IN_cult5_t2, IN_cult6_t2)), check.keys = T)
psych::alpha(subset(df2_prolific, select = c(IN_art1_t2, IN_art2_t2, IN_art3_t2, IN_art4_t2, IN_art5_t2, IN_art6_t2)), check.keys = T)


### Compound skills ####
psych::alpha(subset(df2_prolific, select = c(refl1_t2, refl2_t2, refl3_t2, refl4_t2, refl5_t2, refl6_t2)), check.keys = T)
psych::alpha(subset(df2_prolific, select = c(adap1_t2, adap2_t2, adap3_t2, adap4_t2, adap5_t2, adap6_t2)), check.keys = T)

df2_prolific$REFL2 <- rowMeans(subset(df2_prolific, select = c(refl1_t2, refl2_t2, refl3_t2, refl4_t2, refl5_t2, refl6_t2)), na.rm = T)
df2_prolific$ADAP2 <- rowMeans(subset(df2_prolific, select = c(adap1_t2, adap2_t2, adap3_t2, adap4_t2, adap5_t2, adap6_t2)), na.rm = T)

### Domains ####
df2_prolific$SMD2 <- rowMeans(subset(df2_prolific, select = c(SM_TIME2, SM_CONS2, SM_ENER2, SM_ORGA2, SM_TAFO2, SM_DETA2, SM_RULE2, SM_RESP2, SM_GOAL2, SM_DECI2, SM_INDE2)), na.rm = T)
df2_prolific$SED2 <- rowMeans(subset(df2_prolific, select = c(SE_CONV2, SE_LEAD2, SE_PERS2, SE_EXPR2)), na.rm = T)
df2_prolific$COD2 <- rowMeans(subset(df2_prolific, select = c(CO_EMPA2, CO_TRU2, CO_SOHA2, CO_INTE2, CO_TEAM2)), na.rm = T)
df2_prolific$ERD2 <- rowMeans(subset(df2_prolific, select = c(ER_STRE2, ER_OPTI2, ER_ANGM2, ER_CONF2, ER_IMPU2)), na.rm = T)
df2_prolific$IND2 <- rowMeans(subset(df2_prolific, select = c(IN_CURI2, IN_CREA2, IN_INFO2, IN_CULT2, IN_ART2)), na.rm = T)

## T3 BESSI ####
### Self-Management skill facets ####
#psych::alpha(subset(df3_prolific, select = c(SM_time1_t3, SM_time2_t3, SM_time3_t3, SM_time4_t3, SM_time5_t3, SM_time6_t3)), check.keys = T)
#psych::alpha(subset(df3_prolific, select = c(SM_cons1_t3, SM_cons2_t3, SM_cons3_t3, SM_cons4_t3, SM_cons5_t3, SM_cons6_t3)), check.keys = T)
#psych::alpha(subset(df3_prolific, select = c(SM_ener1_t3, SM_ener2_t3, SM_ener3_t3, SM_ener4_t3, SM_ener5_t3, SM_ener6_t3)), check.keys = T)
#psych::alpha(subset(df3_prolific, select = c(SM_orga1_t3, SM_orga2_t3, SM_orga3_t3, SM_orga4_t3, SM_orga5_t3, SM_orga6_t3)), check.keys = T)
#psych::alpha(subset(df3_prolific, select = c(SM_tafo1_t3, SM_tafo2_t3, SM_tafo3_t3, SM_tafo4_t3, SM_tafo5_t3, SM_tafo6_t3)), check.keys = T)
#psych::alpha(subset(df3_prolific, select = c(SM_deta1_t3, SM_deta2_t3, SM_deta3_t3, SM_deta4_t3, SM_deta5_t3, SM_deta6_t3)), check.keys = T)
#psych::alpha(subset(df3_prolific, select = c(SM_rule1_t3, SM_rule2_t3, SM_rule3_t3, SM_rule4_t3, SM_rule5_t3, SM_rule6_t3)), check.keys = T)
#psych::alpha(subset(df3_prolific, select = c(SM_resp1_t3, SM_resp2_t3, SM_resp3_t3, SM_resp4_t3, SM_resp5_t3, SM_resp6_t3)), check.keys = T)
#psych::alpha(subset(df3_prolific, select = c(SM_goal1_t3, SM_goal2_t3, SM_goal3_t3, SM_goal4_t3, SM_goal5_t3, SM_goal6_t3)), check.keys = T)
#psych::alpha(subset(df3_prolific, select = c(SM_deci1_t3, SM_deci2_t3, SM_deci3_t3, SM_deci4_t3, SM_deci5_t3, SM_deci6_t3)), check.keys = T)
#psych::alpha(subset(df3_prolific, select = c(SM_inde1_t3, SM_inde2_t3, SM_inde3_t3, SM_inde4_t3, SM_inde5_t3, SM_inde6_t3)), check.keys = T)


#df3_prolific$SM_TIME3 <- rowMeans(subset(df3_prolific, select = c(SM_time1_t3, SM_time2_t3, SM_time3_t3, SM_time4_t3, SM_time5_t3, SM_time6_t3)), na.rm = T)
#df3_prolific$SM_CONS3 <- rowMeans(subset(df3_prolific, select = c(SM_cons1_t3, SM_cons2_t3, SM_cons3_t3, SM_cons4_t3, SM_cons5_t3, SM_cons6_t3)), na.rm = T)
#df3_prolific$SM_ENER3 <- rowMeans(subset(df3_prolific, select = c(SM_ener1_t3, SM_ener2_t3, SM_ener3_t3, SM_ener4_t3, SM_ener5_t3, SM_ener6_t3)), na.rm = T)
#df3_prolific$SM_ORGA3 <- rowMeans(subset(df3_prolific, select = c(SM_orga1_t3, SM_orga2_t3, SM_orga3_t3, SM_orga4_t3, SM_orga5_t3, SM_orga6_t3)), na.rm = T)
#df3_prolific$SM_TAFO3 <- rowMeans(subset(df3_prolific, select = c(SM_tafo1_t3, SM_tafo2_t3, SM_tafo3_t3, SM_tafo4_t3, SM_tafo5_t3, SM_tafo6_t3)), na.rm = T)
#df3_prolific$SM_DETA3 <- rowMeans(subset(df3_prolific, select = c(SM_deta1_t3, SM_deta2_t3, SM_deta3_t3, SM_deta4_t3, SM_deta5_t3, SM_deta6_t3)), na.rm = T)
#df3_prolific$SM_RULE3 <- rowMeans(subset(df3_prolific, select = c(SM_rule1_t3, SM_rule2_t3, SM_rule3_t3, SM_rule4_t3, SM_rule5_t3, SM_rule6_t3)), na.rm = T)
#df3_prolific$SM_RESP3 <- rowMeans(subset(df3_prolific, select = c(SM_resp1_t3, SM_resp2_t3, SM_resp3_t3, SM_resp4_t3, SM_resp5_t3, SM_resp6_t3)), na.rm = T)
#df3_prolific$SM_GOAL3 <- rowMeans(subset(df3_prolific, select = c(SM_goal1_t3, SM_goal2_t3, SM_goal3_t3, SM_goal4_t3, SM_goal5_t3, SM_goal6_t3)), na.rm = T)
#df3_prolific$SM_DECI3 <- rowMeans(subset(df3_prolific, select = c(SM_deci1_t3, SM_deci2_t3, SM_deci3_t3, SM_deci4_t3, SM_deci5_t3, SM_deci6_t3)), na.rm = T)
#df3_prolific$SM_INDE3 <- rowMeans(subset(df3_prolific, select = c(SM_inde1_t3, SM_inde2_t3, SM_inde3_t3, SM_inde4_t3, SM_inde5_t3, SM_inde6_t3)), na.rm = T)

### Social Engagement skill facets ####
#psych::alpha(subset(df3_prolific, select = c(SE_conv1_t3, SE_conv2_t3, SE_conv3_t3, SE_conv4_t3, SE_conv5_t3, SE_conv6_t3)), check.keys = T)
#psych::alpha(subset(df3_prolific, select = c(SE_lead1_t3, SE_lead2_t3, SE_lead3_t3, SE_lead4_t3, SE_lead5_t3, SE_lead6_t3)), check.keys = T)
#psych::alpha(subset(df3_prolific, select = c(SE_pers1_t3, SE_pers2_t3, SE_pers3_t3, SE_pers4_t3, SE_pers5_t3, SE_pers6_t3)), check.keys = T)
#psych::alpha(subset(df3_prolific, select = c(SE_expr1_t3, SE_expr2_t3, SE_expr3_t3, SE_expr4_t3, SE_expr5_t3, SE_expr6_t3)), check.keys = T)

#df3_prolific$SE_CONV3 <- rowMeans(subset(df3_prolific, select = c(SE_conv1_t3, SE_conv2_t3, SE_conv3_t3, SE_conv4_t3, SE_conv5_t3, SE_conv6_t3)), na.rm = T)
#df3_prolific$SE_LEAD3 <- rowMeans(subset(df3_prolific, select = c(SE_lead1_t3, SE_lead2_t3, SE_lead3_t3, SE_lead4_t3, SE_lead5_t3, SE_lead6_t3)), na.rm = T)
#df3_prolific$SE_PERS3 <- rowMeans(subset(df3_prolific, select = c(SE_pers1_t3, SE_pers2_t3, SE_pers3_t3, SE_pers4_t3, SE_pers5_t3, SE_pers6_t3)), na.rm = T)
#df3_prolific$SE_EXPR3 <- rowMeans(subset(df3_prolific, select = c(SE_expr1_t3, SE_expr2_t3, SE_expr3_t3, SE_expr4_t3, SE_expr5_t3, SE_expr6_t3)), na.rm = T)

### Cooperation skill facets ####
#psych::alpha(subset(df3_prolific, select = c(CO_empa1_t3, CO_empa2_t3, CO_empa3_t3, CO_empa4_t3, CO_empa5_t3, CO_empa6_t3)), check.keys = T)
#psych::alpha(subset(df3_prolific, select = c(CO_tru1_t3, CO_tru2_t3, CO_tru3_t3, CO_tru4_t3, CO_tru5_t3, CO_tru6_t3)), check.keys = T)
#psych::alpha(subset(df3_prolific, select = c(CO_soha1_t3, CO_soha2_t3, CO_soha3_t3, CO_soha4_t3, CO_soha5_t3, CO_soha6_t3)), check.keys = T)
#psych::alpha(subset(df3_prolific, select = c(CO_inte1_t3, CO_inte2_t3, CO_inte3_t3, CO_inte4_t3, CO_inte5_t3, CO_inte6_t3)), check.keys = T)
#psych::alpha(subset(df3_prolific, select = c(CO_team1_t3, CO_team2_t3, CO_team3_t3, CO_team4_t3, CO_team5_t3, CO_team6_t3)), check.keys = T)

#df3_prolific$CO_EMPA3 <- rowMeans(subset(df3_prolific, select = c(CO_empa1_t3, CO_empa2_t3, CO_empa3_t3, CO_empa4_t3, CO_empa5_t3, CO_empa6_t3)), na.rm = T)
#df3_prolific$CO_TRU3 <- rowMeans(subset(df3_prolific, select = c(CO_tru1_t3, CO_tru2_t3, CO_tru3_t3, CO_tru4_t3, CO_tru5_t3, CO_tru6_t3)), na.rm = T)
#df3_prolific$CO_SOHA3 <- rowMeans(subset(df3_prolific, select = c(CO_soha1_t3, CO_soha2_t3, CO_soha3_t3, CO_soha4_t3, CO_soha5_t3, CO_soha6_t3)), na.rm = T)
#df3_prolific$CO_INTE3 <- rowMeans(subset(df3_prolific, select = c(CO_inte1_t3, CO_inte2_t3, CO_inte3_t3, CO_inte4_t3, CO_inte5_t3, CO_inte6_t3)), na.rm = T)
#df3_prolific$CO_TEAM3 <- rowMeans(subset(df3_prolific, select = c(CO_team1_t3, CO_team2_t3, CO_team3_t3, CO_team4_t3, CO_team5_t3, CO_team6_t3)), na.rm = T)

### Emotional resilience skill facets ####
#psych::alpha(subset(df3_prolific, select = c(ER_stre1_t3, ER_stre2_t3, ER_stre3_t3, ER_stre4_t3, ER_stre5_t3, ER_stre6_t3)), check.keys = T)
#psych::alpha(subset(df3_prolific, select = c(ER_opti1_t3, ER_opti2_t3, ER_opti3_t3, ER_opti4_t3, ER_opti5_t3, ER_opti6_t3)), check.keys = T)
#psych::alpha(subset(df3_prolific, select = c(ER_angm1_t3, ER_angm2_t3, ER_angm3_t3, ER_angm4_t3, ER_angm5_t3, ER_angm6_t3)), check.keys = T)
#psych::alpha(subset(df3_prolific, select = c(ER_conf1_t3, ER_conf2_t3, ER_conf3_t3, ER_conf4_t3, ER_conf5_t3, ER_conf6_t3)), check.keys = T)
#psych::alpha(subset(df3_prolific, select = c(ER_impu1_t3, ER_impu2_t3, ER_impu3_t3, ER_impu4_t3, ER_impu5_t3, ER_impu6_t3)), check.keys = T)

#df3_prolific$ER_STRE3 <- rowMeans(subset(df3_prolific, select = c(ER_stre1_t3, ER_stre2_t3, ER_stre3_t3, ER_stre4_t3, ER_stre5_t3, ER_stre6_t3)), na.rm = T)
#df3_prolific$ER_OPTI3 <- rowMeans(subset(df3_prolific, select = c(ER_opti1_t3, ER_opti2_t3, ER_opti3_t3, ER_opti4_t3, ER_opti5_t3, ER_opti6_t3)), na.rm = T)
#df3_prolific$ER_ANGM3 <- rowMeans(subset(df3_prolific, select = c(ER_angm1_t3, ER_angm2_t3, ER_angm3_t3, ER_angm4_t3, ER_angm5_t3, ER_angm6_t3)), na.rm = T)
#df3_prolific$ER_CONF3 <- rowMeans(subset(df3_prolific, select = c(ER_conf1_t3, ER_conf2_t3, ER_conf3_t3, ER_conf4_t3, ER_conf5_t3, ER_conf6_t3)), na.rm = T)
#df3_prolific$ER_IMPU3 <- rowMeans(subset(df3_prolific, select = c(ER_impu1_t3, ER_impu2_t3, ER_impu3_t3, ER_impu4_t3, ER_impu5_t3, ER_impu6_t3)), na.rm = T)

### Innovation skill facets ####
#psych::alpha(subset(df3_prolific, select = c(IN_curi1_t3, IN_curi2_t3, IN_curi3_t3, IN_curi4_t3, IN_curi5_t3, IN_curi6_t3)), check.keys = T)
#psych::alpha(subset(df3_prolific, select = c(IN_crea1_t3, IN_crea2_t3, IN_crea3_t3, IN_crea4_t3, IN_crea5_t3, IN_crea6_t3)), check.keys = T)
#psych::alpha(subset(df3_prolific, select = c(IN_info1_t3, IN_info2_t3, IN_info3_t3, IN_info4_t3, IN_info5_t3, IN_info6_t3)), check.keys = T)
#psych::alpha(subset(df3_prolific, select = c(IN_cult1_t3, IN_cult2_t3, IN_cult3_t3, IN_cult4_t3, IN_cult5_t3, IN_cult6_t3)), check.keys = T)
#psych::alpha(subset(df3_prolific, select = c(IN_art1_t3, IN_art2_t3, IN_art3_t3, IN_art4_t3, IN_art5_t3, IN_art6_t3)), check.keys = T)

#df3_prolific$IN_CURI3 <- rowMeans(subset(df3_prolific, select = c(IN_curi1_t3, IN_curi2_t3, IN_curi3_t3, IN_curi4_t3, IN_curi5_t3, IN_curi6_t3)), na.rm = T)
#df3_prolific$IN_CREA3 <- rowMeans(subset(df3_prolific, select = c(IN_crea1_t3, IN_crea2_t3, IN_crea3_t3, IN_crea4_t3, IN_crea5_t3, IN_crea6_t3)), na.rm = T)
#df3_prolific$IN_INFO3 <- rowMeans(subset(df3_prolific, select = c(IN_info1_t3, IN_info2_t3, IN_info3_t3, IN_info4_t3, IN_info5_t3, IN_info6_t3)), na.rm = T)
#df3_prolific$IN_CULt3 <- rowMeans(subset(df3_prolific, select = c(IN_cult3_t3, IN_cult3_t3, IN_cult3_t3, IN_cult4_t3, IN_cult5_t3, IN_cult6_t3)), na.rm = T)
#df3_prolific$IN_ART3 <- rowMeans(subset(df3_prolific, select = c(IN_art1_t3, IN_art2_t3, IN_art3_t3, IN_art4_t3, IN_art5_t3, IN_art6_t3)), na.rm = T)

### Compound skills ####
#psych::alpha(subset(df3_prolific, select = c(refl1_t3, refl2_t3, refl3_t3, refl4_t3, refl5_t3, refl6_t3)), check.keys = T)
#psych::alpha(subset(df3_prolific, select = c(adap1_t3, adap2_t3, adap3_t3, adap4_t3, adap5_t3, adap6_t3)), check.keys = T)

#df3_prolific$REFL3 <- rowMeans(subset(df3_prolific, select = c(refl1_t3, refl2_t3, refl3_t3, refl4_t3, refl5_t3, refl6_t3)), na.rm = T)
#df3_prolific$ADAP3 <- rowMeans(subset(df3_prolific, select = c(adap1_t3, adap2_t3, adap3_t3, adap4_t3, adap5_t3, adap6_t3)), na.rm = T)

### Domains ####
#df3_prolific$SMD3 <- rowMeans(subset(df3_prolific, select = c(SM_TIME3, SM_CONS3, SM_ENER3, SM_ORGA3, SM_TAFO3, SM_DETA3, SM_RULE3, SM_RESP3, SM_GOAL3, SM_DECI3, SM_INDE3)), na.rm = T)
#df3_prolific$SED3 <- rowMeans(subset(df3_prolific, select = c(SE_CONV3, SE_LEAD3, SE_PERS3, SE_EXPR3)), na.rm = T)
#df3_prolific$COD3 <- rowMeans(subset(df3_prolific, select = c(CO_EMPA3, CO_TRU3, CO_SOHA3, CO_INTE3, CO_TEAM3)), na.rm = T)
#df3_prolific$ERD3 <- rowMeans(subset(df3_prolific, select = c(ER_STRE3, ER_OPTI3, ER_ANGM3, ER_CONF3, ER_IMPU3)), na.rm = T)
#df3_prolific$IND3 <- rowMeans(subset(df3_prolific, select = c(IN_CURI3, IN_CREA3, IN_INFO3, IN_CULt3, IN_ART3)), na.rm = T)

## T1 BFI ####

### Conscientiousness facets ####
df1_prolific$CSN_PROD1 <- rowMeans(subset(df1_prolific, select = c(CSN_prod1_t1, CSN_prod2_t1, CSN_prod3_t1, CSN_prod4_t1)), na.rm = T)
df1_prolific$CSN_ORG1 <- rowMeans(subset(df1_prolific, select = c(CSN_org1_t1, CSN_org2_t1, CSN_org3_t1, CSN_org4_t1)), na.rm = T)
df1_prolific$CSN_RESP1 <- rowMeans(subset(df1_prolific, select = c(CSN_resp1_t1, CSN_resp2_t1, CSN_resp3_t1, CSN_resp4_t1)), na.rm = T)

psych::alpha(subset(df1_prolific, select = c(CSN_PROD1, CSN_ORG1, CSN_RESP1)), check.keys = T)
psych::alpha(subset(df1_prolific, select = c(CSN_prod1_t1, CSN_prod2_t1, CSN_prod3_t1, CSN_prod4_t1)), check.keys = T)
psych::alpha(subset(df1_prolific, select = c(CSN_org1_t1, CSN_org2_t1, CSN_org3_t1, CSN_org4_t1)))
psych::alpha(subset(df1_prolific, select = c(CSN_resp1_t1, CSN_resp2_t1, CSN_resp3_t1, CSN_resp4_t1))) 


### Extraversion facets ####
df1_prolific$EX_ENER1 <- rowMeans(subset(df1_prolific, select = c(EX_ener1_t1, EX_ener2_t1, EX_ener3_t1, EX_ener4_t1)), na.rm = TRUE)
df1_prolific$EX_ASS1 <- rowMeans(subset(df1_prolific, select = c(EX_ass1_t1, EX_ass2_t1, EX_ass3_t1, EX_ass4_t1)), na.rm = TRUE)
df1_prolific$EX_SO1 <- rowMeans(subset(df1_prolific, select = c(EX_so1_t1, EX_so2_t1, EX_so3_t1, EX_so4_t1)), na.rm = TRUE)

psych::alpha(subset(df1_prolific, select = c(EX_ENER1, EX_ASS1, EX_SO1)), check.keys = T)
psych::alpha(subset(df1_prolific, select = c(EX_ener1_t1, EX_ener2_t1, EX_ener3_t1, EX_ener4_t1)), check.keys = T)
psych::alpha(subset(df1_prolific, select = c(EX_ass1_t1, EX_ass2_t1, EX_ass3_t1, EX_ass4_t1)), check.keys = T)
psych::alpha(subset(df1_prolific, select = c(EX_so1_t1, EX_so2_t1, EX_so3_t1, EX_so4_t1)), check.keys = T)


### Agreeablness facets ####
df1_prolific$AG_RESP1 <- rowMeans(subset(df1_prolific, select = c(AG_resp1_t1, AG_resp2_t1, AG_resp3_t1, AG_resp4_t1)), na.rm = TRUE)
df1_prolific$AG_COMP1 <- rowMeans(subset(df1_prolific, select = c(AG_comp1_t1, AG_comp2_t1, AG_comp3_t1, AG_comp4_t1)), na.rm = TRUE)
df1_prolific$AG_TRU1 <- rowMeans(subset(df1_prolific, select = c(AG_tru1_t1, AG_tru2_t1, AG_tru3_t1, AG_tru4_t1)), na.rm = TRUE)

psych::alpha(subset(df1_prolific, select = c(AG_RESP1, AG_COMP1, AG_TRU1)), check.keys = T)
psych::alpha(subset(df1_prolific, select = c(AG_resp1_t1, AG_resp2_t1, AG_resp3_t1, AG_resp4_t1)), check.keys = T)
psych::alpha(subset(df1_prolific, select = c(AG_comp1_t1, AG_comp2_t1, AG_comp3_t1, AG_comp4_t1)), check.keys = T)
psych::alpha(subset(df1_prolific, select = c(AG_tru1_t1, AG_tru2_t1, AG_tru3_t1, AG_tru4_t1)), check.keys = T)


### Emotional stability ####
df1_prolific$EST_ANX1 <- rowMeans(subset(df1_prolific, select = c(EST_anx1_t1, EST_anx2_t1, EST_anx3_t1, EST_anx4_t1)), na.rm = TRUE)
df1_prolific$EST_DEPR1 <- rowMeans(subset(df1_prolific, select = c(EST_depr1_t1, EST_depr2_t1, EST_depr3_t1, EST_depr4_t1)), na.rm = TRUE)
df1_prolific$EST_EMO1 <- rowMeans(subset(df1_prolific, select = c(EST_emo1_t1, EST_emo2_t1, EST_emo3_t1, EST_emo4_t1)), na.rm = TRUE)

psych::alpha(subset(df1_prolific, select = c(EST_ANX1, EST_DEPR1, EST_EMO1)), check.keys = T)
psych::alpha(subset(df1_prolific, select = c(EST_anx1_t1, EST_anx2_t1, EST_anx3_t1, EST_anx4_t1)), check.keys = T)
psych::alpha(subset(df1_prolific, select = c(EST_depr1_t1, EST_depr2_t1, EST_depr3_t1, EST_depr4_t1)), check.keys = T)
psych::alpha(subset(df1_prolific, select = c(EST_emo1_t1, EST_emo2_t1, EST_emo3_t1, EST_emo4_t1)), check.keys = T)

df1_prolific$NE_ANX1 <- rowMeans(subset(df1_prolific, select = c(NE_anx1_t1, NE_anx2_t1, NE_anx3_t1, NE_anx4_t1)), na.rm = TRUE)
df1_prolific$NE_DEPR1 <- rowMeans(subset(df1_prolific, select = c(NE_depr1_t1, NE_depr2_t1, NE_depr3_t1, NE_depr4_t1)), na.rm = TRUE)
df1_prolific$NE_EMO1 <- rowMeans(subset(df1_prolific, select = c(NE_emo1_t1, NE_emo2_t1, NE_emo3_t1, NE_emo4_t1)), na.rm = TRUE)

psych::alpha(subset(df1_prolific, select = c(NE_ANX1, NE_DEPR1, NE_EMO1)), check.keys = T)
psych::alpha(subset(df1_prolific, select = c(NE_anx1_t1, NE_anx2_t1, NE_anx3_t1, NE_anx4_t1)), check.keys = T)
psych::alpha(subset(df1_prolific, select = c(NE_depr1_t1, NE_depr2_t1, NE_depr3_t1, NE_depr4_t1)), check.keys = T)
psych::alpha(subset(df1_prolific, select = c(NE_emo1_t1, NE_emo2_t1, NE_emo3_t1, NE_emo4_t1)), check.keys = T)

### Openess facets ####
df1_prolific$OPN_AEST1 <- rowMeans(subset(df1_prolific, select = c(OPN_aest1_t1, OPN_aest2_t1, OPN_aest3_t1, OPN_aest4_t1)), na.rm = TRUE)
df1_prolific$OPN_CURI1 <- rowMeans(subset(df1_prolific, select = c(OPN_curi1_t1, OPN_curi2_t1, OPN_curi3_t1, OPN_curi4_t1)), na.rm = TRUE)
df1_prolific$OPN_CREAT1 <- rowMeans(subset(df1_prolific, select = c(OPN_creat1_t1, OPN_creat2_t1, OPN_creat3_t1, OPN_creat4_t1)), na.rm = TRUE)

psych::alpha(subset(df1_prolific, select = c(OPN_AEST1, OPN_CURI1, OPN_CREAT1)), check.keys = T)
psych::alpha(subset(df1_prolific, select = c(OPN_aest1_t1, OPN_aest2_t1, OPN_aest3_t1, OPN_aest4_t1)), check.keys = T)
psych::alpha(subset(df1_prolific, select = c(OPN_curi1_t1, OPN_curi2_t1, OPN_curi3_t1, OPN_curi4_t1)), check.keys = T)
psych::alpha(subset(df1_prolific, select = c(OPN_creat1_t1, OPN_creat2_t1, OPN_creat3_t1, OPN_creat4_t1)), check.keys = T)

###  Big Five Domains ####

df1_prolific$CSN1 <- rowMeans(subset(df1_prolific, select = c(CSN_PROD1, CSN_ORG1, CSN_RESP1)), na.rm = T)
df1_prolific$EX1 <- rowMeans(subset(df1_prolific, select = c(EX_SO1, EX_ASS1, EX_ENER1)), na.rm = T)
df1_prolific$AG1 <- rowMeans(subset(df1_prolific, select = c(AG_RESP1, AG_COMP1, AG_TRU1)), na.rm = TRUE)
df1_prolific$EST1 <- rowMeans(subset(df1_prolific, select = c(EST_ANX1, EST_DEPR1, EST_EMO1)), na.rm = T)
df1_prolific$NE1 <- rowMeans(subset(df1_prolific, select = c(NE_ANX1, NE_DEPR1, NE_EMO1)), na.rm = T)
df1_prolific$OPN1 <- rowMeans(subset(df1_prolific, select = c(OPN_CREAT1, OPN_CURI1, OPN_AEST1)), na.rm = T)

## T2 BFI ####
### Conscientiousness facets ####
df2_prolific$CSN_PROD2 <- rowMeans(subset(df2_prolific, select = c(CSN_prod1_t2, CSN_prod2_t2, CSN_prod3_t2, CSN_prod4_t2)), na.rm = T)
df2_prolific$CSN_ORG2 <- rowMeans(subset(df2_prolific, select = c(CSN_org1_t2, CSN_org2_t2, CSN_org3_t2, CSN_org4_t2)), na.rm = T)
df2_prolific$CSN_RESP2 <- rowMeans(subset(df2_prolific, select = c(CSN_resp1_t2, CSN_resp2_t2, CSN_resp3_t2, CSN_resp4_t2)), na.rm = T)

psych::alpha(subset(df2_prolific, select = c(CSN_PROD2, CSN_ORG2, CSN_RESP2)), check.keys = T)
psych::alpha(subset(df2_prolific, select = c(CSN_prod1_t2, CSN_prod2_t2, CSN_prod3_t2, CSN_prod4_t2)), check.keys = T)
psych::alpha(subset(df2_prolific, select = c(CSN_org1_t2, CSN_org2_t2, CSN_org3_t2, CSN_org4_t2)), check.keys = T)
psych::alpha(subset(df2_prolific, select = c(CSN_resp1_t2, CSN_resp2_t2, CSN_resp3_t2, CSN_resp4_t2)), check.keys = T) 

### Extraversion facets ####
df2_prolific$EX_ENER2 <- rowMeans(subset(df2_prolific, select = c(EX_ener1_t2, EX_ener2_t2, EX_ener3_t2, EX_ener4_t2)), na.rm = TRUE)
df2_prolific$EX_ASS2 <- rowMeans(subset(df2_prolific, select = c(EX_ass1_t2, EX_ass2_t2, EX_ass3_t2, EX_ass4_t2)), na.rm = TRUE)
df2_prolific$EX_SO2 <- rowMeans(subset(df2_prolific, select = c(EX_so1_t2, EX_so2_t2, EX_so3_t2, EX_so4_t2)), na.rm = TRUE)

psych::alpha(subset(df2_prolific, select = c(EX_ENER2, EX_ASS2, EX_SO2)), check.keys = T)
psych::alpha(subset(df2_prolific, select = c(EX_ener1_t2, EX_ener2_t2, EX_ener3_t2, EX_ener4_t2)), check.keys = T)
psych::alpha(subset(df2_prolific, select = c(EX_ass1_t2, EX_ass2_t2, EX_ass3_t2, EX_ass4_t2)), check.keys = T)
psych::alpha(subset(df2_prolific, select = c(EX_so1_t2, EX_so2_t2, EX_so3_t2, EX_so4_t2)), check.keys = T)

### Agreeablness facets ####
df2_prolific$AG_RESP2 <- rowMeans(subset(df2_prolific, select = c(AG_resp1_t2, AG_resp2_t2, AG_resp3_t2, AG_resp4_t2)), na.rm = TRUE)
df2_prolific$AG_COMP2 <- rowMeans(subset(df2_prolific, select = c(AG_comp1_t2, AG_comp2_t2, AG_comp3_t2, AG_comp4_t2)), na.rm = TRUE)
df2_prolific$AG_TRU2 <- rowMeans(subset(df2_prolific, select = c(AG_tru1_t2, AG_tru2_t2, AG_tru3_t2, AG_tru4_t2)), na.rm = TRUE)

psych::alpha(subset(df2_prolific, select = c(AG_RESP2, AG_COMP2, AG_TRU2)), check.keys = T)
psych::alpha(subset(df2_prolific, select = c(AG_resp1_t2, AG_resp2_t2, AG_resp3_t2, AG_resp4_t2)), check.keys = T)
psych::alpha(subset(df2_prolific, select = c(AG_comp1_t2, AG_comp2_t2, AG_comp3_t2, AG_comp4_t2)), check.keys = T)
psych::alpha(subset(df2_prolific, select = c(AG_tru1_t2, AG_tru2_t2, AG_tru3_t2, AG_tru4_t2)), check.keys = T)


### Emotional stability ####

df2_prolific$EST_ANX2 <- rowMeans(subset(df2_prolific, select = c(EST_anx1_t2, EST_anx2_t2, EST_anx3_t2, EST_anx4_t2)), na.rm = TRUE)
df2_prolific$EST_DEPR2 <- rowMeans(subset(df2_prolific, select = c(EST_depr1_t2, EST_depr2_t2, EST_depr3_t2, EST_depr4_t2)), na.rm = TRUE)
df2_prolific$EST_EMO2 <- rowMeans(subset(df2_prolific, select = c(EST_emo1_t2, EST_emo2_t2, EST_emo3_t2, EST_emo4_t2)), na.rm = TRUE)

psych::alpha(subset(df2_prolific, select = c(EST_ANX2, EST_DEPR2, EST_EMO2)), check.keys = T)
psych::alpha(subset(df2_prolific, select = c(EST_anx1_t2, EST_anx2_t2, EST_anx3_t2, EST_anx4_t2)), check.keys = T)
psych::alpha(subset(df2_prolific, select = c(EST_depr1_t2, EST_depr2_t2, EST_depr3_t2, EST_depr4_t2)), check.keys = T)
psych::alpha(subset(df2_prolific, select = c(EST_emo1_t2, EST_emo2_t2, EST_emo3_t2, EST_emo4_t2)), check.keys = T)

df2_prolific$NE_ANX2 <- rowMeans(subset(df2_prolific, select = c(NE_anx1_t2, NE_anx2_t2, NE_anx3_t2, NE_anx4_t2)), na.rm = TRUE)
df2_prolific$NE_DEPR2 <- rowMeans(subset(df2_prolific, select = c(NE_depr1_t2, NE_depr2_t2, NE_depr3_t2, NE_depr4_t2)), na.rm = TRUE)
df2_prolific$NE_EMO2 <- rowMeans(subset(df2_prolific, select = c(NE_emo1_t2, NE_emo2_t2, NE_emo3_t2, NE_emo4_t2)), na.rm = TRUE)

psych::alpha(subset(df2_prolific, select = c(NE_ANX2, NE_DEPR2, NE_EMO2)), check.keys = T)
psych::alpha(subset(df2_prolific, select = c(NE_anx1_t2, NE_anx2_t2, NE_anx3_t2, NE_anx4_t2)), check.keys = T)
psych::alpha(subset(df2_prolific, select = c(NE_depr1_t2, NE_depr2_t2, NE_depr3_t2, NE_depr4_t2)), check.keys = T)
psych::alpha(subset(df2_prolific, select = c(NE_emo1_t2, NE_emo2_t2, NE_emo3_t2, NE_emo4_t2)), check.keys = T)

### Openess facets ####
df2_prolific$OPN_AEST2 <- rowMeans(subset(df2_prolific, select = c(OPN_aest1_t2, OPN_aest2_t2, OPN_aest3_t2, OPN_aest4_t2)), na.rm = TRUE)
df2_prolific$OPN_CURI2 <- rowMeans(subset(df2_prolific, select = c(OPN_curi1_t2, OPN_curi2_t2, OPN_curi3_t2, OPN_curi4_t2)), na.rm = TRUE)
df2_prolific$OPN_CREAT2 <- rowMeans(subset(df2_prolific, select = c(OPN_creat1_t2, OPN_creat2_t2, OPN_creat3_t2, OPN_creat4_t2)), na.rm = TRUE)

psych::alpha(subset(df2_prolific, select = c(OPN_AEST2, OPN_CURI2, OPN_CREAT2)), check.keys = T)
psych::alpha(subset(df2_prolific, select = c(OPN_aest1_t2, OPN_aest2_t2, OPN_aest3_t2, OPN_aest4_t2)), check.keys = T)
psych::alpha(subset(df2_prolific, select = c(OPN_curi1_t2, OPN_curi2_t2, OPN_curi3_t2, OPN_curi4_t2)), check.keys = T)
psych::alpha(subset(df2_prolific, select = c(OPN_creat1_t2, OPN_creat2_t2, OPN_creat3_t2, OPN_creat4_t2)), check.keys = T)


###  Big Five Domains ####

df2_prolific$CSN2 <- rowMeans(subset(df2_prolific, select = c(CSN_PROD2, CSN_ORG2, CSN_RESP2)), na.rm = T)
df2_prolific$EX2 <- rowMeans(subset(df2_prolific, select = c(EX_SO2, EX_ASS2, EX_ENER2)), na.rm = T)
df2_prolific$AG2 <- rowMeans(subset(df2_prolific, select = c(AG_RESP2, AG_COMP2, AG_TRU2)), na.rm = TRUE)
df2_prolific$EST2 <- rowMeans(subset(df2_prolific, select = c(EST_ANX2, EST_DEPR2, EST_EMO2)), na.rm = T)
df2_prolific$NE2 <- rowMeans(subset(df2_prolific, select = c(NE_ANX2, NE_DEPR2, NE_EMO2)), na.rm = T)
df2_prolific$OPN2 <- rowMeans(subset(df2_prolific, select = c(OPN_CREAT2, OPN_CURI2, OPN_AEST2)), na.rm = T)


## T3 BFI ####
### Conscientiousness facets ####
#psych::alpha(subset(df3_prolific, select = c(CSN_prod1_t3, CSN_prod2_t3, CSN_prod3_t3, CSN_prod4_t3)), check.keys = T)
#psych::alpha(subset(df3_prolific, select = c(CSN_org1_t3, CSN_org2_t3, CSN_org3_t3, CSN_org4_t3)), check.keys = T)
#psych::alpha(subset(df3_prolific, select = c(CSN_resp1_t3, CSN_resp2_t3, CSN_resp3_t3, CSN_resp4_t3)), check.keys = T) 

#df3_prolific$CSN_PROD3 <- rowMeans(subset(df3_prolific, select = c(CSN_prod1_t3, CSN_prod2_t3, CSN_prod3_t3, CSN_prod4_t3)), na.rm = T)
#df3_prolific$CSN_ORG3 <- rowMeans(subset(df3_prolific, select = c(CSN_org1_t3, CSN_org2_t3, CSN_org3_t3, CSN_org4_t3)), na.rm = T)
#df3_prolific$CSN_RESP3 <- rowMeans(subset(df3_prolific, select = c(CSN_resp1_t3, CSN_resp2_t3, CSN_resp3_t3, CSN_resp4_t3)), na.rm = T)


### Extraversion facets ####
#psych::alpha(subset(df3_prolific, select = c(EX_ener1_t3, EX_ener2_t3, EX_ener3_t3, EX_ener4_t3)), check.keys = T)
#psych::alpha(subset(df3_prolific, select = c(EX_ass1_t3, EX_ass2_t3, EX_ass3_t3, EX_ass4_t3)), check.keys = T)
#psych::alpha(subset(df3_prolific, select = c(EX_so1_t3, EX_so2_t3, EX_so3_t3, EX_so4_t3)), check.keys = T)

#df3_prolific$EX_ENER3 <- rowMeans(subset(df3_prolific, select = c(EX_ener1_t3, EX_ener2_t3, EX_ener3_t3, EX_ener4_t3)), na.rm = TRUE)
#df3_prolific$EX_ASS3 <- rowMeans(subset(df3_prolific, select = c(EX_ass1_t3, EX_ass2_t3, EX_ass3_t3, EX_ass4_t3)), na.rm = TRUE)
#df3_prolific$EX_SO3 <- rowMeans(subset(df3_prolific, select = c(EX_so1_t3, EX_so2_t3, EX_so3_t3, EX_so4_t3)), na.rm = TRUE)

### Agreeablness facets ####
#psych::alpha(subset(df3_prolific, select = c(AG_resp1_t3, AG_resp2_t3, AG_resp3_t3, AG_resp4_t3)), check.keys = T)
#psych::alpha(subset(df3_prolific, select = c(AG_comp1_t3, AG_comp2_t3, AG_comp3_t3, AG_comp4_t3)), check.keys = T)
#psych::alpha(subset(df3_prolific, select = c(AG_tru1_t3, AG_tru2_t3, AG_tru3_t3, AG_tru4_t3)), check.keys = T)

#df3_prolific$AG_RESP3 <- rowMeans(subset(df3_prolific, select = c(AG_resp1_t3, AG_resp2_t3, AG_resp3_t3, AG_resp4_t3)), na.rm = TRUE)
#df3_prolific$AG_COMP3 <- rowMeans(subset(df3_prolific, select = c(AG_comp1_t3, AG_comp2_t3, AG_comp3_t3, AG_comp4_t3)), na.rm = TRUE)
#df3_prolific$AG_TRU3 <- rowMeans(subset(df3_prolific, select = c(AG_tru1_t3, AG_tru2_t3, AG_tru3_t3, AG_tru4_t3)), na.rm = TRUE)

### Emotional stability facets ####

#psych::alpha(subset(df3_prolific, select = c(EST_anx1_t3, EST_anx2_t3, EST_anx3_t3, EST_anx4_t3)))
#psych::alpha(subset(df3_prolific, select = c(EST_depr1_t3, EST_depr2_t3, EST_depr3_t3, EST_depr4_t3)))
#psych::alpha(subset(df3_prolific, select = c(EST_emo1_t3, EST_emo2_t3, EST_emo3_t3, EST_emo4_t3)))

#df3_prolific$EST_ANX3 <- rowMeans(subset(df3_prolific, select = c(EST_anx1_t3, EST_anx2_t3, EST_anx3_t3, EST_anx4_t3)), na.rm = TRUE)
#df3_prolific$EST_DEPR3 <- rowMeans(subset(df3_prolific, select = c(EST_depr1_t3, EST_depr2_t3, EST_depr3_t3, EST_depr4_t3)), na.rm = TRUE)
#df3_prolific$EST_EMO3 <- rowMeans(subset(df3_prolific, select = c(EST_emo1_t3, EST_emo2_t3, EST_emo3_t3, EST_emo4_t3)), na.rm = TRUE)

#psych::alpha(subset(df3_prolific, select = c(NE_anx1_t3, NE_anx2_t3, NE_anx3_t3, NE_anx4_t3)), check.keys = T)
#psych::alpha(subset(df3_prolific, select = c(NE_depr1_t3, NE_depr2_t3, NE_depr3_t3, NE_depr4_t3)), check.keys = T)
#psych::alpha(subset(df3_prolific, select = c(NE_emo1_t3, NE_emo2_t3, NE_emo3_t3, NE_emo4_t3)), check.keys = T)

#df3_prolific$NE_ANX3 <- rowMeans(subset(df3_prolific, select = c(NE_anx1_t3, NE_anx2_t3, NE_anx3_t3, NE_anx4_t3)), na.rm = TRUE)
#df3_prolific$NE_DEPR3 <- rowMeans(subset(df3_prolific, select = c(NE_depr1_t3, NE_depr2_t3, NE_depr3_t3, NE_depr4_t3)), na.rm = TRUE)
#df3_prolific$NE_EMO3 <- rowMeans(subset(df3_prolific, select = c(NE_emo1_t3, NE_emo2_t3, NE_emo3_t3, NE_emo4_t3)), na.rm = TRUE)

### Openess facets ####
#psych::alpha(subset(df3_prolific, select = c(OPN_aest1_t3, OPN_aest2_t3, OPN_aest3_t3, OPN_aest4_t3)), check.keys = T)
#psych::alpha(subset(df3_prolific, select = c(OPN_curi1_t3, OPN_curi2_t3, OPN_curi3_t3, OPN_curi4_t3)), check.keys = T)
#psych::alpha(subset(df3_prolific, select = c(OPN_creat1_t3, OPN_creat2_t3, OPN_creat3_t3, OPN_creat4_t3)), check.keys = T)

#df3_prolific$OPN_AEST3 <- rowMeans(subset(df3_prolific, select = c(OPN_aest1_t3, OPN_aest2_t3, OPN_aest3_t3, OPN_aest4_t3)), na.rm = TRUE)
#df3_prolific$OPN_CURI3 <- rowMeans(subset(df3_prolific, select = c(OPN_curi1_t3, OPN_curi2_t3, OPN_curi3_t3, OPN_curi4_t3)), na.rm = TRUE)
#df3_prolific$OPN_CREAT3 <- rowMeans(subset(df3_prolific, select = c(OPN_creat1_t3, OPN_creat2_t3, OPN_creat3_t3, OPN_creat4_t3)), na.rm = TRUE)

###  Big Five Domains ####

#df3_prolific$CSN3 <- rowMeans(subset(df3_prolific, select = c(CSN_PROD3, CSN_ORG3, CSN_RESP3)), na.rm = T)
#df3_prolific$EX3 <- rowMeans(subset(df3_prolific, select = c(EX_SO3, EX_ASS3, EX_ENER3)), na.rm = T)
#df3_prolific$AG3 <- rowMeans(subset(df3_prolific, select = c(AG_RESP3, AG_COMP3, AG_TRU3)), na.rm = TRUE)
#df3_prolific$EST3 <- rowMeans(subset(df3_prolific, select = c(EST_ANX3, EST_DEPR3, EST_EMO3)), na.rm = T)
#df3_prolific$NE3 <- rowMeans(subset(df3_prolific, select = c(NE_ANX3, NE_DEPR3, NE_EMO3)), na.rm = T)
#df3_prolific$OPN3 <- rowMeans(subset(df3_prolific, select = c(OPN_CREAT3, OPN_CURI3, OPN_AEST3)), na.rm = T)

## T1 Self-esteem ####
df1_prolific$SEST1 <- rowMeans(subset(df1_prolific, select = c(SE1_t1, SE2_t1, SE3_t1)), na.rm = T)
psych::alpha(subset(df1_prolific, select = c(SE1_t1, SE2_t1, SE3_t1)))

## T2 Self-esteem ####
df2_prolific$SEST2 <- rowMeans(subset(df2_prolific, select = c(SE1_t2, SE2_t2, SE3_t2)), na.rm = T)
psych::alpha(subset(df2_prolific, select = c(SE1_t2, SE2_t2, SE3_t2)))

## T3 Self-esteem ####
#psych::alpha(subset(df3_prolific, select = c(SE1_t3, SE2_t3, SE3_t3)))

#df3_prolific$SEST3 <- rowMeans(subset(df3_prolific, select = c(SE1_t3, SE2_t3, SE3_t3)), na.rm = T)

## T1 Self-efficacy ####
df1_prolific$SEF1 <- rowMeans(subset(df1_prolific, select = c(SEF1_t1, SEF2_t1, SEF3_t1)), na.rm = T)



## Motives T1 ####
df1_prolific$M_ACH1 <- rowMeans(subset(df1_prolific, select = c(M_ACH1_t1, M_ACH2_t1, M_ACH3_t1, M_ACH4_t1, M_ACH5_t1, M_ACH6_t1)), na.rm = T)
df1_prolific$M_AFF1 <- rowMeans(subset(df1_prolific, select = c(M_AFF1_t1, M_AFF2_t1, M_AFF3_t1, M_AFF4_t1, M_AFF5_t1, M_AFF6_t1)), na.rm = T)
df1_prolific$M_FEAR1 <- rowMeans(subset(df1_prolific, select = c(M_FEAR1_t1, M_FEAR2_t1, M_FEAR3_t1, M_FEAR4_t1, M_FEAR5_t1, M_FEAR6_t1)), na.rm = T)
df1_prolific$M_PW1 <- rowMeans(subset(df1_prolific, select = c(M_PW1_t1, M_PW2_t1, M_PW3_t1, M_PW4_t1, M_PW5_t1, M_PW6_t1)), na.rm = T)
df1_prolific$M_INT1 <- rowMeans(subset(df1_prolific, select = c(M_INT1_t1, M_INT2_t1, M_INT3_t1, M_INT4_t1, M_INT5_t1, M_INT6_t1)), na.rm = T)

psych::alpha(subset(df1_prolific, select = c(M_ACH1_t1, M_ACH2_t1, M_ACH3_t1, M_ACH4_t1, M_ACH5_t1, M_ACH6_t1)), check.keys = T, na.rm = T)
psych::alpha(subset(df1_prolific, select = c(M_AFF1_t1, M_AFF2_t1, M_AFF3_t1, M_AFF4_t1, M_AFF5_t1, M_AFF6_t1)), check.keys = T, na.rm = T)
psych::alpha(subset(df1_prolific, select = c(M_FEAR1_t1, M_FEAR2_t1, M_FEAR3_t1, M_FEAR4_t1, M_FEAR5_t1, M_FEAR6_t1)), check.keys = T, na.rm = T)
psych::alpha(subset(df1_prolific, select = c(M_PW1_t1, M_PW2_t1, M_PW3_t1, M_PW4_t1, M_PW5_t1, M_PW6_t1)), check.keys = T, na.rm = T)
psych::alpha(subset(df1_prolific, select = c(M_INT1_t1, M_INT2_t1, M_INT3_t1, M_INT4_t1, M_INT5_t1, M_INT6_t1)), check.keys = T, na.rm = T)


## NARQ T1 ####
psych::alpha(subset(df1_prolific, select = c(NC_ADM1_t1, NC_ADM2_t1, NC_ADM3_t1)), check.keys = T, na.rm = T)
psych::alpha(subset(df1_prolific, select = c(NC_RIV1_t1, NC_RIV2_t1, NC_RIV3_t1)), check.keys = T, na.rm = T)
psych::alpha(subset(df1_prolific, select = c(NC_ADM1_t1, NC_ADM2_t1, NC_ADM3_t1,
                                    NC_RIV1_t1, NC_RIV2_t1, NC_RIV3_t1)), check.keys = T, na.rm = T)

df1_prolific$NC_ADM_t1 <- rowMeans(subset(df1_prolific, select = c(NC_ADM1_t1, NC_ADM2_t1, NC_ADM3_t1)), na.rm = T)
df1_prolific$NC_RIV_t1 <- rowMeans(subset(df1_prolific, select = c(NC_RIV1_t1, NC_RIV2_t1, NC_RIV3_t1)), na.rm = T)
df1_prolific$NC_t1 <- rowMeans(subset(df1_prolific, select = c(NC_ADM1_t1, NC_ADM2_t1, NC_ADM3_t1,
                                             NC_RIV1_t1, NC_RIV2_t1, NC_RIV3_t1)), na.rm = T)


## NARQ T2 ####
psych::alpha(subset(df2_prolific, select = c(NC_ADM1_t2, NC_ADM2_t2, NC_ADM3_t2)), check.keys = T, na.rm = T)
psych::alpha(subset(df2_prolific, select = c(NC_RIV1_t2, NC_RIV2_t2, NC_RIV3_t2)), check.keys = T, na.rm = T)
psych::alpha(subset(df2_prolific, select = c(NC_ADM1_t2, NC_ADM2_t2, NC_ADM3_t2,
                                             NC_RIV1_t2, NC_RIV2_t2, NC_RIV3_t2)), check.keys = T, na.rm = T)

df2_prolific$NC_ADM_t2 <- rowMeans(subset(df2_prolific, select = c(NC_ADM1_t2, NC_ADM2_t2, NC_ADM3_t2)), na.rm = T)
df2_prolific$NC_RIV_t2 <- rowMeans(subset(df2_prolific, select = c(NC_RIV1_t2, NC_RIV2_t2, NC_RIV3_t2)), na.rm = T)
df2_prolific$NC_t2 <- rowMeans(subset(df2_prolific, select = c(NC_ADM1_t2, NC_ADM2_t2, NC_ADM3_t2,
                                                               NC_RIV1_t2, NC_RIV2_t2, NC_RIV3_t2)), na.rm = T)

## NARQ T3 ####
#psych::alpha(subset(df3_prolific, select = c(NC_ADM1_t3, NC_ADM2_t3, NC_ADM3_t3)), check.keys = T, na.rm = T)
#psych::alpha(subset(df3_prolific, select = c(NC_RIV1_t3, NC_RIV2_t3, NC_RIV3_t3)), check.keys = T, na.rm = T)

#df3_prolific$NC_ADM_t3 <- rowMeans(subset(df3_prolific, select = c(NC_ADM1_t3, NC_ADM2_t3, NC_ADM3_t3)), na.rm = T)
#df3_prolific$NC_RIV_t3 <- rowMeans(subset(df3_prolific, select = c(NC_RIV1_t3, NC_RIV2_t3, NC_RIV3_t3)), na.rm = T)

## Perfectionism T1 ####
psych::alpha(subset(df1_prolific, select = c(P1_t1, P2_t1, P3_t1, P4_t1, P5_t1, P6_t1, P7_t1, P8_t1)), check.keys = T, na.rm = T)

df1_prolific$PERF_t1 <- rowMeans(subset(df1_prolific, select = c(P1_t1, P2_t1, P3_t1, P4_t1, P5_t1, P6_t1, P7_t1, P8_t1)), na.rm = T)

## PANAS T1 ####
psych::alpha(subset(df1_prolific, select = c(PA1_t1, PA2_t1, PA3_t1, PA4_t1, PA5_t1, PA6_t1)), check.keys = T, na.rm = T)
psych::alpha(subset(df1_prolific, select = c(REL1_t1, REL2_t1, REL3_t1)), check.keys = T, na.rm = T)
psych::alpha(subset(df1_prolific, select = c(NA1_t1, NA2_t1, NA3_t1, NA4_t1, NA5_t1, NA6_t1)), check.keys = T, na.rm = T)

df1_prolific$PA_t1 <- rowMeans(subset(df1_prolific, select = c(PA1_t1, PA2_t1, PA3_t1, PA4_t1, PA5_t1, PA6_t1)), na.rm = T)
df1_prolific$REL_t1 <- rowMeans(subset(df1_prolific, select = c(REL1_t1, REL2_t1, REL3_t1)), na.rm = T)
df1_prolific$NA_t1 <- rowMeans(subset(df1_prolific, select = c(NA1_t1, NA2_t1, NA3_t1, NA4_t1, NA5_t1, NA6_t1)), na.rm = T)

## PANAS T2 ####
psych::alpha(subset(df2_prolific, select = c(PA1_t2, PA2_t2, PA3_t2, PA4_t2, PA5_t2, PA6_t2)), check.keys = T, na.rm = T)
psych::alpha(subset(df2_prolific, select = c(REL1_t2, REL2_t2, REL3_t2)), check.keys = T, na.rm = T)
psych::alpha(subset(df2_prolific, select = c(NA1_t2, NA2_t2, NA3_t2, NA4_t2, NA5_t2, NA6_t2)), check.keys = T, na.rm = T)

df2_prolific$PA_t2 <- rowMeans(subset(df2_prolific, select = c(PA1_t2, PA2_t2, PA3_t2, PA4_t2, PA5_t2, PA6_t2)), na.rm = T)
df2_prolific$REL_t2 <- rowMeans(subset(df2_prolific, select = c(REL1_t2, REL2_t2, REL3_t2)), na.rm = T)
df2_prolific$NA_t2 <- rowMeans(subset(df2_prolific, select = c(NA1_t2, NA2_t2, NA3_t2, NA4_t2, NA5_t2, NA6_t2)), na.rm = T)

## PANAS T3 ####
#psych::alpha(subset(df3_prolific, select = c(PA1_t3, PA2_t3, PA3_t3, PA4_t3, PA5_t3, PA6_t3)), check.keys = T, na.rm = T)
#psych::alpha(subset(df3_prolific, select = c(REL1_t3, REL2_t3, REL3_t3)), check.keys = T, na.rm = T)
#psych::alpha(subset(df3_prolific, select = c(NA1_t3, NA2_t3, NA3_t3, NA4_t3, NA5_t3, NA6_t3)), check.keys = T, na.rm = T)

#df3_prolific$PA_t3 <- rowMeans(subset(df3_prolific, select = c(PA1_t3, PA2_t3, PA3_t3, PA4_t3, PA5_t3, PA6_t3)), na.rm = T)
#df3_prolific$REL_t3 <- rowMeans(subset(df3_prolific, select = c(REL1_t3, REL2_t3, REL3_t3)), na.rm = T)
#df3_prolific$NA_t3 <- rowMeans(subset(df3_prolific, select = c(NA1_t3, NA2_t3, NA3_t3, NA4_t3, NA5_t3, NA6_t3)), na.rm = T)

## life satisfaction - rename ####
names(df1_prolific)[names(df1_prolific) == "LS_t1"] <- "LS1"
names(df2_prolific)[names(df2_prolific) == "LS_t2"] <- "LS2"
#names(df3_prolific)[names(df3_prolific) == "LS_t3"] <- "LS3"


df1_prolific <- subset(df1_prolific, select = -(prolific))
df2_prolific <- subset(df2_prolific, select = -prolific)
df_prolific <- subset(df_prolific, select = -prolific)
#df_group_prolific <- subset(df_group_prolific, select = -prolific)


## 4 Save prepared data

save(df1_prolific, file="data/df1_prolific.Rda")
save(df_prolific, file="data/df_edu_prolific.Rda")
save(df_group_prolific, file="data/df_group_prolific.Rda")
save(df2_prolific, file="data/df2_prolific.Rda")
#save(df3_prolific, file="data/df3_prolific.Rda")

save(er1_quiz_prolific, file = "data/df_er1_quiz_prolific.Rda")
save(se1_quiz_prolific, file = "data/df_se1_quiz_prolific.Rda")

sum(duplicated(df1_prolific$personid))
sum(duplicated(df2_prolific$personid))
sum(duplicated(df_prolific$personid))
sum(duplicated(df_group_prolific$personid))

# END ####

rm(list = ls())

