# Title: SKIPPER - Changes in social engagement and emotional resilience skills following interventions ####
# Script: Attrition analyses, differences between recruitment sources and groups
# Author of the script: Maria Jalynskij


## 0 Load packages and data ####
library(tidyverse)
library(psych)
library(effectsize)

load("data/data.Rda")


## 1 Add variables: dropout (yes = 1, no = 0)

data %>%
  count(participated_t1, participated_t2)

data$dropped <- ifelse(data$participated_t2 == 0, 1, 0)

table(data$dropped)

#data[!is.na(data$group_selection) & is.na(data$group), c("personid", "prolific")]


## 2 Prepare attrition dataset                        
df_attrition <- data %>%
  filter(participated_t1 == 1) %>%
  select(personid, dropped, group,
         sex, age, edu, #3
         SMD1, SM_CONS1, SM_DECI1, SM_DETA1, SM_GOAL1, SM_ORGA1, SM_RULE1, SM_RESP1, SM_TAFO1, SM_TIME1, SM_ENER1, SM_INDE1,
         SED1, SE_LEAD1, SE_CONV1, SE_EXPR1, SE_PERS1,
         COD1, CO_TRU1, CO_EMPA1, CO_SOHA1, CO_TEAM1, CO_INTE1,
         ERD1, ER_STRE1, ER_OPTI1, ER_ANGM1, ER_CONF1, ER_IMPU1,
         IND1, IN_CREA1, IN_CURI1,  IN_INFO1, IN_CULT1, IN_ART1, 
         REFL1, ADAP1,
         
         CSN1, CSN_ORG1, CSN_PROD1, CSN_RESP1,
         EX1,  EX_ASS1, EX_SO1, EX_ENER1,
         AG1, AG_COMP1, AG_RESP1, AG_TRU1,
         EST1, EST_ANX1, EST_DEPR1, EST_EMO1,
         OPN1, OPN_AEST1, OPN_CREAT1, OPN_CURI1,
         
         M_ACH1, M_AFF1, M_PW1, M_INT1, M_FEAR1,
         LS1, SEST1, prolific,
         ER_motivation_t1, SE_motivation_t1)

#table(df_attrition$dropped, useNA = "ifany")
#df_attrition$group <- factor(df_attrition$group)
#df_attrition$sex <- factor(df_attrition$sex)


## 3 Attrition analyses ####
options(scipen = 999)

### 3A t-tests (linear regressions) ####
attrition_analysis <- colnames(subset(df_attrition, select = -c(group, sex, prolific, edu))) %>%
  setdiff(c("personid", "dropped")) %>%
  rlang::syms() %>%
  map(~rlang::expr(lm(!!.x ~ dropped,
                      data = df_attrition))) %>%
  map(eval.parent) %>%
  map(broom::tidy) %>%
  bind_rows() %>%
  filter(term != "(Intercept)") %>%
  mutate(outcome = colnames(subset(df_attrition, select = -c(group, sex, prolific, edu))) %>% setdiff(c("personid", "dropped")))


attrition_analysis %>% filter(p.value < .05) %>% arrange(p.value)

attrition_analysis %>% print(n=70)
attrition_analysis <- subset(attrition_analysis, select = c(outcome, estimate, std.error, statistic, p.value))
attrition_analysis[, c(2:5)] <- round(attrition_analysis[, c(2:5)], 3)


#write.table(
#  attrition_analysis,
#  file = "tables/Table_S5a.csv",
#  sep = ";",
#  dec = ".",
#  row.names = FALSE,
#  fileEncoding = "UTF-8"
#)


effectsize::cohens_d(age ~ factor(dropped, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(SMD1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(SM_CONS1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(SM_DECI1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(SM_DETA1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(SM_GOAL1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(SM_ORGA1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(SM_RULE1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(SM_RESP1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(SM_TAFO1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(SM_TIME1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(SM_ENER1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(SM_INDE1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 

effectsize::cohens_d(SED1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(SE_LEAD1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(SE_CONV1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(SE_EXPR1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(SE_PERS1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 

effectsize::cohens_d(COD1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(CO_TRU1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(CO_EMPA1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(CO_SOHA1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(CO_TEAM1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(CO_INTE1 ~ factor(dropped, levels = c(1,0)), data = df_attrition)

effectsize::cohens_d(ERD1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(ER_STRE1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(ER_OPTI1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(ER_ANGM1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(ER_CONF1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(ER_IMPU1 ~ factor(dropped, levels = c(1,0)), data = df_attrition)

effectsize::cohens_d(IND1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(IN_CREA1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(IN_CURI1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(IN_INFO1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(IN_CULT1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(IN_ART1 ~ factor(dropped, levels = c(1,0)), data = df_attrition)

effectsize::cohens_d(REFL1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(ADAP1 ~ factor(dropped, levels = c(1,0)), data = df_attrition)


effectsize::cohens_d(CSN1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(CSN_ORG1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(CSN_PROD1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(CSN_RESP1 ~ factor(dropped, levels = c(1,0)), data = df_attrition)

effectsize::cohens_d(EX1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(EX_ASS1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(EX_SO1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(EX_ENER1 ~ factor(dropped, levels = c(1,0)), data = df_attrition)

effectsize::cohens_d(AG1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(AG_COMP1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(AG_RESP1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(AG_TRU1 ~ factor(dropped, levels = c(1,0)), data = df_attrition)

effectsize::cohens_d(EST1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(EST_ANX1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(EST_DEPR1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(EST_EMO1 ~ factor(dropped, levels = c(1,0)), data = df_attrition)

effectsize::cohens_d(OPN1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(OPN_AEST1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(OPN_CREAT1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(OPN_CURI1 ~ factor(dropped, levels = c(1,0)), data = df_attrition)

effectsize::cohens_d(M_ACH1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(M_AFF1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(M_PW1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(M_INT1 ~ factor(dropped, levels = c(1,0)), data = df_attrition)
effectsize::cohens_d(M_FEAR1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 

effectsize::cohens_d(LS1 ~ factor(dropped, levels = c(1,0)), data = df_attrition)
effectsize::cohens_d(SEST1 ~ factor(dropped, levels = c(1,0)), data = df_attrition) 

effectsize::cohens_d(ER_motivation_t1 ~ factor(dropped, levels = c(1,0)), data = df_attrition)
effectsize::cohens_d(SE_motivation_t1 ~ factor(dropped, levels = c(1,0)), data = df_attrition)

### 3B CHi2-tests ####
alpha <- 0.05
qnorm(alpha/2)

#### Sex: All three categories - female, male, diverse ####
df_attrition$sex <- factor(df_attrition$sex)
crosstab_sex <- xtabs(~df_attrition$sex + df_attrition$dropped)
crosstab_sex
#chisq.test(df_attrition$sex, df_attrition$dropped)
#chisq.test(df_attrition$sex, df_attrition$dropped)$expected

fisher.test(crosstab_sex)


#### Sex: Two categories - female, male ####
df_attrition$sex1 <- ifelse(df_attrition$sex == 1, 0,
                            ifelse(df_attrition$sex == 2, 1, NA))
crosstab_sex1 <- xtabs(~df_attrition$sex1 + df_attrition$dropped)
crosstab_sex1

chisq.test(df_attrition$sex1, df_attrition$dropped)
chisq.test(df_attrition$sex1, df_attrition$dropped)$expected


#### Group belonging: control group, ER intervention, SE, intervention ####
df_attrition$group <- factor(df_attrition$group)
crostab_group <- xtabs(~df_attrition$group + df_attrition$dropped)
crostab_group
chisq.test(df_attrition$group, df_attrition$dropped)
chisq.test(df_attrition$group, df_attrition$dropped)$expected

chisq.test(crostab_group)$stdres
alpha <- 0.05
alpha_adj <- alpha/6
qnorm(alpha_adj/2)
pnorm(-3.494215) # p <.001
1-pnorm(4.966697) # p <.001



#### recruitment source: non-Prolific, Prolific ####
df_attrition$prolific <- factor(df_attrition$prolific)
crostab_prolific <- xtabs(~df_attrition$prolific + df_attrition$dropped)
crostab_prolific
chisq.test(df_attrition$prolific, df_attrition$dropped)
chisq.test(df_attrition$prolific, df_attrition$dropped)$expected


### Highest educational level ###
#table(df_attrition$edu)

## 4 Prolific vs. Non-Prolific recruitment ####
### 4A t-tests (linear regressions) ####

prolific_analysis <- colnames(subset(df_attrition, select = -c(sex, edu, group, dropped, sex1))) %>%
  setdiff(c("personid", "prolific")) %>%
  rlang::syms() %>%
  map(~rlang::expr(lm(!!.x ~ prolific,
                      data = df_attrition))) %>%
  map(eval.parent) %>%
  map(broom::tidy) %>%
  bind_rows() %>%
  filter(term != "(Intercept)") %>%
  mutate(outcome = colnames(subset(df_attrition, select = -c(sex, edu,  group, dropped, sex1))) %>% setdiff(c("personid", "prolific")))


prolific_analysis %>% filter(p.value < .05) %>% arrange(p.value) %>% print(n=40)
#attrition_analysis %>% arrange(p.value)

prolific_analysis %>% print(n=70)

prolific_analysis %>%
  mutate(p.value = format(p.value, scientific = FALSE)) %>%
  print(n = 70)

prolific_analyses <- prolific_analysis %>%
  mutate(p.value = format(p.value, scientific = FALSE)) %>%
  print(n = 70)

prolific_analyses <- subset(prolific_analyses, select = c(outcome, estimate, std.error, statistic, p.value))
prolific_analyses$p.value <- as.numeric(prolific_analyses$p.value)
prolific_analyses[, c(2:5)] <- round(prolific_analyses[, c(2:5)], 3)


#write.table(
#  prolific_analyses,
#  file = "tables/Table_S6a.csv",
#  sep = ";",
#  dec = ".",
#  row.names = FALSE,
#  fileEncoding = "UTF-8"
#)


effectsize::cohens_d(age ~ factor(prolific, levels = c(1,0)), data = df_attrition) 

effectsize::cohens_d(SMD1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(SM_CONS1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(SM_DECI1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(SM_DETA1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(SM_GOAL1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(SM_ORGA1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(SM_RULE1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(SM_RESP1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(SM_TAFO1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(SM_TIME1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(SM_ENER1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(SM_INDE1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 

effectsize::cohens_d(SED1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(SE_LEAD1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(SE_CONV1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(SE_EXPR1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(SE_PERS1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 

effectsize::cohens_d(COD1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(CO_TRU1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(CO_EMPA1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(CO_SOHA1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(CO_TEAM1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(CO_INTE1 ~ factor(prolific, levels = c(1,0)), data = df_attrition)

effectsize::cohens_d(ERD1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(ER_STRE1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(ER_OPTI1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(ER_ANGM1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(ER_CONF1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(ER_IMPU1 ~ factor(prolific, levels = c(1,0)), data = df_attrition)

effectsize::cohens_d(IND1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(IN_CREA1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(IN_CURI1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(IN_INFO1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(IN_CULT1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(IN_ART1 ~ factor(prolific, levels = c(1,0)), data = df_attrition)

effectsize::cohens_d(REFL1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(ADAP1 ~ factor(prolific, levels = c(1,0)), data = df_attrition)


effectsize::cohens_d(CSN1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(CSN_ORG1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(CSN_PROD1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(CSN_RESP1 ~ factor(prolific, levels = c(1,0)), data = df_attrition)

effectsize::cohens_d(EX1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(EX_ASS1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(EX_SO1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(EX_ENER1 ~ factor(prolific, levels = c(1,0)), data = df_attrition)

effectsize::cohens_d(AG1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(AG_COMP1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(AG_RESP1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(AG_TRU1 ~ factor(prolific, levels = c(1,0)), data = df_attrition)

effectsize::cohens_d(EST1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(EST_ANX1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(EST_DEPR1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(EST_EMO1 ~ factor(prolific, levels = c(1,0)), data = df_attrition)

effectsize::cohens_d(OPN1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(OPN_AEST1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(OPN_CREAT1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(OPN_CURI1 ~ factor(prolific, levels = c(1,0)), data = df_attrition)

effectsize::cohens_d(M_ACH1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(M_AFF1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(M_PW1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 
effectsize::cohens_d(M_INT1 ~ factor(prolific, levels = c(1,0)), data = df_attrition)
effectsize::cohens_d(M_FEAR1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 

effectsize::cohens_d(LS1 ~ factor(prolific, levels = c(1,0)), data = df_attrition)
effectsize::cohens_d(SEST1 ~ factor(prolific, levels = c(1,0)), data = df_attrition) 

effectsize::cohens_d(ER_motivation_t1 ~ factor(prolific, levels = c(1,0)), data = df_attrition)
effectsize::cohens_d(SE_motivation_t1 ~ factor(prolific, levels = c(1,0)), data = df_attrition)

### 4B CHi2-tests ####
#### Sex: All three categories - female, male, diverse ####
crosstab_sex <- xtabs(~df_attrition$sex + df_attrition$prolific)
crosstab_sex
#chisq.test(df_attrition$sex, df_attrition$prolific)
#chisq.test(df_attrition$sex, df_attrition$prolific)$expected
#n <- sum(crosstab_sex)
#expected <- outer(rowSums(crosstab_sex), colSums(crosstab_sex))/n

fisher.test(crosstab_sex)


#### Sex: Two categories - female, male ####
df_attrition$sex1 <- ifelse(df_attrition$sex == 1, 0,
                            ifelse(df_attrition$sex == 2, 1, NA))
crosstab_sex1 <- xtabs(~df_attrition$sex1 + df_attrition$prolific)
crosstab_sex1
chisq.test(df_attrition$sex1, df_attrition$prolific)
chisq.test(df_attrition$sex1, df_attrition$prolific)$expected

chisq.test(crosstab_sex1)$stdres
alpha_adj <- alpha/4 #0.0125
qnorm(alpha_adj/2) #-2.498
pnorm(-12.80076) #<.001
1-pnorm(12.80076) #<.001


#### Group belonging: control group, ER intervention, SE, intervention ####
df_attrition$group <- factor(df_attrition$group)
crostab_group <- xtabs(~df_attrition$group + df_attrition$prolific)
crostab_group
chisq.test(df_attrition$group, df_attrition$prolific)
chisq.test(df_attrition$group, df_attrition$prolific)$expected

## 5 Differences between individuals of the different experimental groups ####
### 5A t-tests (linear regressions) ####

df_groupdiff <- data %>%
  filter(participated_t1 == 1 & !is.na(group)) %>%
  select(personid, dropped, group_selection, group,
         sex, age, edu,
         SMD1, SM_CONS1, SM_DECI1, SM_DETA1, SM_GOAL1, SM_ORGA1, SM_RULE1, SM_RESP1, SM_TAFO1, SM_TIME1, SM_ENER1, SM_INDE1,
         SED1, SE_LEAD1, SE_CONV1, SE_EXPR1, SE_PERS1,
         COD1, CO_EMPA1, CO_TRU1, CO_TEAM1, CO_SOHA1, CO_INTE1,
         ERD1, ER_STRE1, ER_OPTI1, ER_ANGM1, ER_CONF1, ER_IMPU1,
         IND1, IN_CREA1, IN_CURI1,  IN_INFO1, IN_CULT1, IN_ART1, 
         REFL1, ADAP1,
         
         CSN1, CSN_ORG1, CSN_PROD1, CSN_RESP1,
         EX1,  EX_ASS1, EX_SO1, EX_ENER1,
         AG1, AG_COMP1, AG_RESP1, AG_TRU1,
         EST1, EST_ANX1, EST_DEPR1, EST_EMO1,
         OPN1, OPN_AEST1, OPN_CREAT1, OPN_CURI1,
         
         M_ACH1, M_AFF1, M_PW1, M_INT1, M_FEAR1,
         LS1, SEST1, prolific,
         ER_motivation_t1, SE_motivation_t1)


df_groupdiff$group <- factor(
  df_groupdiff$group,
  levels = c(0, 1, 2),
  labels = c("KG", "ER", "SE")
)

### Group difference: IGs vs. CG ####
model_age <- lm(age ~ factor(group), data = df_groupdiff)
summary(model_age)
effectsize::cohens_d(age ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(age ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 

##### Self management skills ####
model_SMD <- lm(SMD1 ~ factor(group), data = df_groupdiff)
summary(model_SMD)
effectsize::cohens_d(SMD1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(SMD1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 

model_CONS <- lm(SM_CONS1 ~ factor(group), data = df_groupdiff)
summary(model_CONS)
effectsize::cohens_d(SM_CONS1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(SM_CONS1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 

model_DECI <- lm(SM_DECI1 ~ factor(group), data = df_groupdiff)
summary(model_DECI)
effectsize::cohens_d(SM_DECI1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(SM_DECI1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 

model_DETA <- lm(SM_DETA1 ~ factor(group), data = df_groupdiff)
summary(model_DETA)
effectsize::cohens_d(SM_DETA1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(SM_DETA1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 

model_GOAL <- lm(SM_GOAL1 ~ factor(group), data = df_groupdiff)
summary(model_GOAL)
effectsize::cohens_d(SM_GOAL1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(SM_GOAL1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 

model_ORGA <- lm(SM_ORGA1 ~ factor(group), data = df_groupdiff)
summary(model_ORGA)
effectsize::cohens_d(SM_ORGA1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(SM_ORGA1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 

model_RULE <- lm(SM_RULE1 ~ factor(group), data = df_groupdiff)
summary(model_RULE)
effectsize::cohens_d(SM_RULE1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(SM_RULE1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 

model_RESP <- lm(SM_RESP1 ~ factor(group), data = df_groupdiff)
summary(model_RESP)
effectsize::cohens_d(SM_RESP1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(SM_RESP1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 

model_TAFO <- lm(SM_TAFO1 ~ factor(group), data = df_groupdiff)
summary(model_TAFO)
effectsize::cohens_d(SM_TAFO1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(SM_TAFO1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 

model_TIME <- lm(SM_TIME1 ~ factor(group), data = df_groupdiff)
summary(model_TIME)
effectsize::cohens_d(SM_TIME1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(SM_TIME1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 

model_ENER <- lm(SM_ENER1 ~ factor(group), data = df_groupdiff)
summary(model_ENER)
effectsize::cohens_d(SM_ENER1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(SM_ENER1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 

model_INDE <- lm(SM_INDE1 ~ factor(group), data = df_groupdiff)
summary(model_INDE)
effectsize::cohens_d(SM_INDE1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(SM_INDE1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 

##### Social engagement skills ####
model_SED <- lm(SED1 ~ factor(group), data = df_groupdiff)
summary(model_SED)
model_LEAD <- lm(SE_LEAD1 ~ factor(group), data = df_groupdiff)
summary(model_LEAD)
model_CONV <- lm(SE_CONV1 ~ factor(group), data = df_groupdiff)
summary(model_CONV)
model_EXPR <- lm(SE_EXPR1 ~ factor(group), data = df_groupdiff)
summary(model_EXPR)
model_PERS <- lm(SE_PERS1 ~ factor(group), data = df_groupdiff)
summary(model_PERS)

effectsize::cohens_d(SED1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(SE_LEAD1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(SE_CONV1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(SE_EXPR1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(SE_PERS1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 

effectsize::cohens_d(SED1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(SE_LEAD1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(SE_CONV1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(SE_EXPR1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(SE_PERS1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 


##### Cooperation skills ####
model_COD <- lm(COD1 ~ factor(group), data = df_groupdiff)
summary(model_COD)
model_TRUS <- lm(CO_TRU1 ~ factor(group), data = df_groupdiff)
summary(model_TRUS)
model_EMPA <- lm(CO_EMPA1 ~ factor(group), data = df_groupdiff)
summary(model_EMPA)
model_SOHA<- lm(CO_SOHA1 ~ factor(group), data = df_groupdiff)
summary(model_SOHA)
model_TEAM <- lm(CO_TEAM1 ~ factor(group), data = df_groupdiff)
summary(model_TEAM)
model_INTE <- lm(CO_INTE1 ~ factor(group), data = df_groupdiff)
summary(model_INTE)

effectsize::cohens_d(COD1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(CO_TRU1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(CO_EMPA1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(CO_SOHA1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(CO_TEAM1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(CO_INTE1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff)

effectsize::cohens_d(COD1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(CO_TRU1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(CO_EMPA1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(CO_SOHA1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(CO_TEAM1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(CO_INTE1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff)

##### Emotional resilience skills ####
model_ERD <- lm(ERD1 ~ factor(group), data = df_groupdiff)
summary(model_ERD)
model_STRE <- lm(ER_STRE1 ~ factor(group), data = df_groupdiff)
summary(model_STRE)
model_OPTI <- lm(ER_OPTI1 ~ factor(group), data = df_groupdiff)
summary(model_OPTI)
model_ANGM <- lm(ER_ANGM1 ~ factor(group), data = df_groupdiff)
summary(model_ANGM)
model_CONF <- lm(ER_CONF1 ~ factor(group), data = df_groupdiff)
summary(model_CONF)
model_IMPU <- lm(ER_IMPU1 ~ factor(group), data = df_groupdiff)
summary(model_IMPU)

effectsize::cohens_d(ERD1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(ER_STRE1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(ER_OPTI1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(ER_ANGM1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(ER_CONF1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(ER_IMPU1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff)

effectsize::cohens_d(ERD1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(ER_STRE1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(ER_OPTI1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(ER_ANGM1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(ER_CONF1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(ER_IMPU1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff)


##### Innovation skills ####
model_IND <- lm(IND1 ~ factor(group), data = df_groupdiff)
summary(model_IND)
model_CREA <- lm(IN_CREA1 ~ factor(group), data = df_groupdiff)
summary(model_CREA)
model_ABSTR <- lm(IN_CURI1 ~ factor(group), data = df_groupdiff)
summary(model_ABSTR)
model_INFO <- lm(IN_INFO1 ~ factor(group), data = df_groupdiff)
summary(model_INFO)
model_CULT <- lm(IN_CULT1 ~ factor(group), data = df_groupdiff)
summary(model_CULT)
model_ART <- lm(IN_ART1 ~ factor(group), data = df_groupdiff)
summary(model_ART)

effectsize::cohens_d(IND1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(IN_CREA1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(IN_CURI1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(IN_INFO1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(IN_CULT1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(IN_ART1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff)

effectsize::cohens_d(IND1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(IN_CREA1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(IN_CURI1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(IN_INFO1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(IN_CULT1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(IN_ART1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff)


#####Compund skills ####
model_REFL <- lm(REFL1 ~ factor(group), data = df_groupdiff)
summary(model_REFL)
model_ADAP <- lm(ADAP1 ~ factor(group), data = df_groupdiff)
summary(model_ADAP)

effectsize::cohens_d(REFL1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(ADAP1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff)
effectsize::cohens_d(REFL1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(ADAP1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff)


##### Conscientiousness ####
model_CSN <- lm(CSN1 ~ factor(group), data = df_groupdiff)
summary(model_CSN)
model_CSN_ORG <- lm(CSN_ORG1 ~ factor(group), data = df_groupdiff)
summary(model_CSN_ORG)
model_CSN_PROD <- lm(CSN_PROD1 ~ factor(group), data = df_groupdiff)
summary(model_CSN_PROD)
model_CSN_RESP <- lm(CSN_RESP1 ~ factor(group), data = df_groupdiff)
summary(model_CSN_RESP)

effectsize::cohens_d(CSN1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(CSN_ORG1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(CSN_PROD1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff)
effectsize::cohens_d(CSN_RESP1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff)

effectsize::cohens_d(CSN1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(CSN_ORG1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(CSN_PROD1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(CSN_RESP1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff)


##### Extraversion ####
model_EX <- lm(EX1 ~ factor(group), data = df_groupdiff)
summary(model_EX)
model_EX_ASS <- lm(EX_ASS1 ~ factor(group), data = df_groupdiff)
summary(model_EX_ASS)
model_EX_SO <- lm(EX_SO1 ~ factor(group), data = df_groupdiff)
summary(model_EX_SO)
model_EX_ENER <- lm(EX_ENER1 ~ factor(group), data = df_groupdiff)
summary(model_EX_ENER)

effectsize::cohens_d(EX1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(EX_ASS1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(EX_SO1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(EX_ENER1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff)

effectsize::cohens_d(EX1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(EX_ASS1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(EX_SO1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(EX_ENER1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff)


##### Agreeableness ####
model_AG <- lm(AG1 ~ factor(group), data = df_groupdiff)
summary(model_AG)
model_AG_COMP <- lm(AG_COMP1 ~ factor(group), data = df_groupdiff)
summary(model_AG_COMP)
model_AG_RESP <- lm(AG_RESP1 ~ factor(group), data = df_groupdiff)
summary(model_AG_RESP)
model_AG_TRU <- lm(AG_TRU1 ~ factor(group), data = df_groupdiff)
summary(model_AG_TRU)

effectsize::cohens_d(AG1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(AG_COMP1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(AG_RESP1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(AG_TRU1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff)

effectsize::cohens_d(AG1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(AG_COMP1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(AG_RESP1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(AG_TRU1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff)

##### Emotional stability ####
model_EST <- lm(EST1 ~ factor(group), data = df_groupdiff)
summary(model_EST)
model_ANX <- lm(EST_ANX1 ~ factor(group), data = df_groupdiff)
summary(model_ANX)
model_DEPR <- lm(EST_DEPR1 ~ factor(group), data = df_groupdiff)
summary(model_DEPR)
model_EMO <- lm(EST_EMO1 ~ factor(group), data = df_groupdiff)
summary(model_EMO)

effectsize::cohens_d(EST1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(EST_ANX1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(EST_DEPR1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(EST_EMO1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff)

effectsize::cohens_d(EST1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(EST_ANX1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(EST_DEPR1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(EST_EMO1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff)


##### Openness ####
model_OPN <- lm(OPN1 ~ factor(group), data = df_groupdiff)
summary(model_OPN)
model_OPN_AEST <- lm(OPN_AEST1 ~ factor(group), data = df_groupdiff)
summary(model_OPN_AEST)
model_OPN_CREAT <- lm(OPN_CREAT1 ~ factor(group), data = df_groupdiff)
summary(model_OPN_CREAT)
model_OPN_CURI <- lm(OPN_CURI1 ~ factor(group), data = df_groupdiff)
summary(model_OPN_CURI)

effectsize::cohens_d(OPN1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(OPN_AEST1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(OPN_CREAT1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(OPN_CURI1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff)

effectsize::cohens_d(OPN1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(OPN_AEST1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(OPN_CREAT1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(OPN_CURI1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff)


##### Motive dispositions ####
model_M_ACH <- lm(M_ACH1 ~ factor(group), data = df_groupdiff)
summary(model_M_ACH)
model_M_AFF <- lm(M_AFF1 ~ factor(group), data = df_groupdiff)
summary(model_M_AFF)
model_M_PW <- lm(M_PW1 ~ factor(group), data = df_groupdiff)
summary(model_M_PW)
model_M_INT <- lm(M_INT1 ~ factor(group), data = df_groupdiff)
summary(model_M_INT)
model_M_FEAR <- lm(M_FEAR1 ~ factor(group), data = df_groupdiff)
summary(model_M_FEAR)

effectsize::cohens_d(M_ACH1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(M_AFF1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(M_PW1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(M_INT1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff)
effectsize::cohens_d(M_FEAR1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 

effectsize::cohens_d(M_ACH1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(M_AFF1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(M_PW1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(M_INT1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff)
effectsize::cohens_d(M_FEAR1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 


##### Well-being ####
model_LS <- lm(LS1 ~ factor(group), data = df_groupdiff)
summary(model_LS)
model_SEST <- lm(SEST1 ~ factor(group), data = df_groupdiff)
summary(model_SEST)

model_ER_motivation <- lm(ER_motivation_t1 ~ factor(group), data = df_groupdiff)
summary(model_ER_motivation)
model_SE_motivation <- lm(SE_motivation_t1 ~ factor(group), data = df_groupdiff)
summary(model_SE_motivation)

effectsize::cohens_d(LS1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff)
effectsize::cohens_d(SEST1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 

effectsize::cohens_d(ER_motivation_t1 ~ factor(group, levels = c("ER","KG")), data = df_groupdiff) 

effectsize::cohens_d(LS1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff)
effectsize::cohens_d(SEST1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff)

effectsize::cohens_d(SE_motivation_t1 ~ factor(group, levels = c("SE","KG")), data = df_groupdiff) 


#### Comparisons of IGs with CG participants with the same preference ####
df_groupdiff$groupER <- ifelse(df_groupdiff$group_selection == 1 & df_groupdiff$group == "KG", "KG",
                               ifelse(df_groupdiff$group == "ER", "ER", NA))

df_groupdiff$groupSE <- ifelse(df_groupdiff$group_selection == 2 & df_groupdiff$group == "KG", "KG",
                               ifelse(df_groupdiff$group == "SE", "SE", NA))

#table(df_groupdiff$groupER)
#table(df_groupdiff$groupSE)
#table(df_groupdiff$group)


##### ER vs. CG with ER prefernce ####
df_groupdiff$groupER <- relevel(factor(df_groupdiff$groupER), ref = "KG")

model_age <- lm(age ~ factor(groupER), data = df_groupdiff)
summary(model_age)

model_SMD <- lm(SMD1 ~ factor(groupER), data = df_groupdiff)
summary(model_SMD)
model_CONS <- lm(SM_CONS1 ~ factor(groupER), data = df_groupdiff)
summary(model_CONS)
model_DECI <- lm(SM_DECI1 ~ factor(groupER), data = df_groupdiff)
summary(model_DECI)
model_DETA <- lm(SM_DETA1 ~ factor(groupER), data = df_groupdiff)
summary(model_DETA)
model_GOAL <- lm(SM_GOAL1 ~ factor(groupER), data = df_groupdiff)
summary(model_GOAL)
model_ORGA <- lm(SM_ORGA1 ~ factor(groupER), data = df_groupdiff)
summary(model_ORGA)
model_RULE <- lm(SM_RULE1 ~ factor(groupER), data = df_groupdiff)
summary(model_RULE)
model_RESP <- lm(SM_RESP1 ~ factor(groupER), data = df_groupdiff)
summary(model_RESP)
model_TAFO <- lm(SM_TAFO1 ~ factor(groupER), data = df_groupdiff)
summary(model_TAFO)
model_TIME <- lm(SM_TIME1 ~ factor(groupER), data = df_groupdiff)
summary(model_TIME)
model_ENER <- lm(SM_ENER1 ~ factor(groupER), data = df_groupdiff)
summary(model_ENER)
model_INDE <- lm(SM_INDE1 ~ factor(groupER), data = df_groupdiff)
summary(model_INDE)

model_SED <- lm(SED1 ~ factor(groupER), data = df_groupdiff)
summary(model_SED)
model_LEAD <- lm(SE_LEAD1 ~ factor(groupER), data = df_groupdiff)
summary(model_LEAD)
model_CONV <- lm(SE_CONV1 ~ factor(groupER), data = df_groupdiff)
summary(model_CONV)
model_EXPR <- lm(SE_EXPR1 ~ factor(groupER), data = df_groupdiff)
summary(model_EXPR)
model_PERS <- lm(SE_PERS1 ~ factor(groupER), data = df_groupdiff)
summary(model_PERS)

model_COD <- lm(COD1 ~ factor(groupER), data = df_groupdiff)
summary(model_COD)
model_TRUS <- lm(CO_TRU1 ~ factor(groupER), data = df_groupdiff)
summary(model_TRUS)
model_EMPA <- lm(CO_EMPA1 ~ factor(groupER), data = df_groupdiff)
summary(model_EMPA)
model_SOHA<- lm(CO_SOHA1 ~ factor(groupER), data = df_groupdiff)
summary(model_SOHA)
model_TEAM <- lm(CO_TEAM1 ~ factor(groupER), data = df_groupdiff)
summary(model_TEAM)
model_INTE <- lm(CO_INTE1 ~ factor(groupER), data = df_groupdiff)
summary(model_INTE)

model_ERD <- lm(ERD1 ~ factor(groupER), data = df_groupdiff)
summary(model_ERD)
model_STRE <- lm(ER_STRE1 ~ factor(groupER), data = df_groupdiff)
summary(model_STRE)
model_OPTI <- lm(ER_OPTI1 ~ factor(groupER), data = df_groupdiff)
summary(model_OPTI)
model_ANGM <- lm(ER_ANGM1 ~ factor(groupER), data = df_groupdiff)
summary(model_ANGM)
model_CONF <- lm(ER_CONF1 ~ factor(groupER), data = df_groupdiff)
summary(model_CONF)
model_IMPU <- lm(ER_IMPU1 ~ factor(groupER), data = df_groupdiff)
summary(model_IMPU)

model_IND <- lm(IND1 ~ factor(groupER), data = df_groupdiff)
summary(model_IND)
model_CREA <- lm(IN_CREA1 ~ factor(groupER), data = df_groupdiff)
summary(model_CREA)
model_ABSTR <- lm(IN_CURI1 ~ factor(groupER), data = df_groupdiff)
summary(model_ABSTR)
model_INFO <- lm(IN_INFO1 ~ factor(groupER), data = df_groupdiff)
summary(model_INFO)
model_CULT <- lm(IN_CULT1 ~ factor(groupER), data = df_groupdiff)
summary(model_CULT)
model_ART <- lm(IN_ART1 ~ factor(groupER), data = df_groupdiff)
summary(model_ART)

model_REFL <- lm(REFL1 ~ factor(groupER), data = df_groupdiff)
summary(model_REFL)
model_ADAP <- lm(ADAP1 ~ factor(groupER), data = df_groupdiff)
summary(model_ADAP)

model_CSN <- lm(CSN1 ~ factor(groupER), data = df_groupdiff)
summary(model_CSN)
model_CSN_ORG <- lm(CSN_ORG1 ~ factor(groupER), data = df_groupdiff)
summary(model_CSN_ORG)
model_CSN_PROD <- lm(CSN_PROD1 ~ factor(groupER), data = df_groupdiff)
summary(model_CSN_PROD)
model_CSN_RESP <- lm(CSN_RESP1 ~ factor(groupER), data = df_groupdiff)
summary(model_CSN_RESP)

model_EX <- lm(EX1 ~ factor(groupER), data = df_groupdiff)
summary(model_EX)
model_EX_ASS <- lm(EX_ASS1 ~ factor(groupER), data = df_groupdiff)
summary(model_EX_ASS)
model_EX_SO <- lm(EX_SO1 ~ factor(groupER), data = df_groupdiff)
summary(model_EX_SO)
model_EX_ENER <- lm(EX_ENER1 ~ factor(groupER), data = df_groupdiff)
summary(model_EX_ENER)

model_AG <- lm(AG1 ~ factor(groupER), data = df_groupdiff)
summary(model_AG)
model_AG_COMP <- lm(AG_COMP1 ~ factor(groupER), data = df_groupdiff)
summary(model_AG_COMP)
model_AG_RESP <- lm(AG_RESP1 ~ factor(groupER), data = df_groupdiff)
summary(model_AG_RESP)
model_AG_TRU <- lm(AG_TRU1 ~ factor(groupER), data = df_groupdiff)
summary(model_AG_TRU)


model_EST <- lm(EST1 ~ factor(groupER), data = df_groupdiff)
summary(model_EST)
model_ANX <- lm(EST_ANX1 ~ factor(groupER), data = df_groupdiff)
summary(model_ANX)
model_DEPR <- lm(EST_DEPR1 ~ factor(groupER), data = df_groupdiff)
summary(model_DEPR)
model_EMO <- lm(EST_EMO1 ~ factor(groupER), data = df_groupdiff)
summary(model_EMO)

model_OPN <- lm(OPN1 ~ factor(groupER), data = df_groupdiff)
summary(model_OPN)
model_OPN_AEST <- lm(OPN_AEST1 ~ factor(groupER), data = df_groupdiff)
summary(model_OPN_AEST)
model_OPN_CREAT <- lm(OPN_CREAT1 ~ factor(groupER), data = df_groupdiff)
summary(model_OPN_CREAT)
model_OPN_CURI <- lm(OPN_CURI1 ~ factor(groupER), data = df_groupdiff)
summary(model_OPN_CURI)

model_M_ACH <- lm(M_ACH1 ~ factor(groupER), data = df_groupdiff)
summary(model_M_ACH)
model_M_AFF <- lm(M_AFF1 ~ factor(groupER), data = df_groupdiff)
summary(model_M_AFF)
model_M_PW <- lm(M_PW1 ~ factor(groupER), data = df_groupdiff)
summary(model_M_PW)
model_M_INT <- lm(M_INT1 ~ factor(groupER), data = df_groupdiff)
summary(model_M_INT)
model_M_FEAR <- lm(M_FEAR1 ~ factor(groupER), data = df_groupdiff)
summary(model_M_FEAR)


model_LS <- lm(LS1 ~ factor(groupER), data = df_groupdiff)
summary(model_LS)
model_SEST <- lm(SEST1 ~ factor(groupER), data = df_groupdiff)
summary(model_SEST)

model_ER_motivation <- lm(ER_motivation_t1 ~ factor(groupER), data = df_groupdiff)
summary(model_ER_motivation)


effectsize::cohens_d(age ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 

effectsize::cohens_d(SMD1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(SM_CONS1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(SM_DECI1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(SM_DETA1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(SM_GOAL1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(SM_ORGA1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(SM_RULE1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(SM_RESP1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(SM_TAFO1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(SM_TIME1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(SM_ENER1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(SM_INDE1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 

effectsize::cohens_d(SED1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(SE_LEAD1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(SE_CONV1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(SE_EXPR1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(SE_PERS1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 

effectsize::cohens_d(COD1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(CO_TRU1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(CO_EMPA1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(CO_SOHA1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(CO_TEAM1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(CO_INTE1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff)

effectsize::cohens_d(ERD1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(ER_STRE1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(ER_OPTI1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(ER_ANGM1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(ER_CONF1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(ER_IMPU1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff)

effectsize::cohens_d(IND1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(IN_CREA1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(IN_CURI1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(IN_INFO1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(IN_CULT1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(IN_ART1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff)

effectsize::cohens_d(REFL1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(ADAP1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff)


effectsize::cohens_d(CSN1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(CSN_ORG1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(CSN_PROD1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(CSN_RESP1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff)

effectsize::cohens_d(EX1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(EX_ASS1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(EX_SO1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(EX_ENER1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff)

effectsize::cohens_d(AG1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(AG_COMP1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(AG_RESP1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(AG_TRU1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff)

effectsize::cohens_d(EST1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(EST_ANX1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(EST_DEPR1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(EST_EMO1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff)

effectsize::cohens_d(OPN1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(OPN_AEST1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(OPN_CREAT1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(OPN_CURI1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff)

effectsize::cohens_d(M_ACH1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(M_AFF1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(M_PW1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 
effectsize::cohens_d(M_INT1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff)
effectsize::cohens_d(M_FEAR1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 

effectsize::cohens_d(LS1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff)
effectsize::cohens_d(SEST1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 

effectsize::cohens_d(ER_motivation_t1 ~ factor(groupER, levels = c("ER","KG")), data = df_groupdiff) 


##### SE vs. CG with SE preference ####
df_groupdiff$groupSE <- relevel(factor(df_groupdiff$groupSE), ref = "KG")

model_age <- lm(age ~ factor(groupSE), data = df_groupdiff)
summary(model_age)

model_SMD <- lm(SMD1 ~ factor(groupSE), data = df_groupdiff)
summary(model_SMD)
model_CONS <- lm(SM_CONS1 ~ factor(groupSE), data = df_groupdiff)
summary(model_CONS)
model_DECI <- lm(SM_DECI1 ~ factor(groupSE), data = df_groupdiff)
summary(model_DECI)
model_DETA <- lm(SM_DETA1 ~ factor(groupSE), data = df_groupdiff)
summary(model_DETA)
model_GOAL <- lm(SM_GOAL1 ~ factor(groupSE), data = df_groupdiff)
summary(model_GOAL)
model_ORGA <- lm(SM_ORGA1 ~ factor(groupSE), data = df_groupdiff)
summary(model_ORGA)
model_RULE <- lm(SM_RULE1 ~ factor(groupSE), data = df_groupdiff)
summary(model_RULE)
model_RESP <- lm(SM_RESP1 ~ factor(groupSE), data = df_groupdiff)
summary(model_RESP)
model_TAFO <- lm(SM_TAFO1 ~ factor(groupSE), data = df_groupdiff)
summary(model_TAFO)
model_TIME <- lm(SM_TIME1 ~ factor(groupSE), data = df_groupdiff)
summary(model_TIME)
model_ENER <- lm(SM_ENER1 ~ factor(groupSE), data = df_groupdiff)
summary(model_ENER)
model_INDE <- lm(SM_INDE1 ~ factor(groupSE), data = df_groupdiff)
summary(model_INDE)

model_SED <- lm(SED1 ~ factor(groupSE), data = df_groupdiff)
summary(model_SED)
model_LEAD <- lm(SE_LEAD1 ~ factor(groupSE), data = df_groupdiff)
summary(model_LEAD)
model_CONV <- lm(SE_CONV1 ~ factor(groupSE), data = df_groupdiff)
summary(model_CONV)
model_EXPR <- lm(SE_EXPR1 ~ factor(groupSE), data = df_groupdiff)
summary(model_EXPR)
model_PERS <- lm(SE_PERS1 ~ factor(groupSE), data = df_groupdiff)
summary(model_PERS)

model_COD <- lm(COD1 ~ factor(groupSE), data = df_groupdiff)
summary(model_COD)
model_TRUS <- lm(CO_TRU1 ~ factor(groupSE), data = df_groupdiff)
summary(model_TRUS)
model_EMPA <- lm(CO_EMPA1 ~ factor(groupSE), data = df_groupdiff)
summary(model_EMPA)
model_SOHA<- lm(CO_SOHA1 ~ factor(groupSE), data = df_groupdiff)
summary(model_SOHA)
model_TEAM <- lm(CO_TEAM1 ~ factor(groupSE), data = df_groupdiff)
summary(model_TEAM)
model_INTE <- lm(CO_INTE1 ~ factor(groupSE), data = df_groupdiff)
summary(model_INTE)

model_ERD <- lm(ERD1 ~ factor(groupSE), data = df_groupdiff)
summary(model_ERD)
model_STRE <- lm(ER_STRE1 ~ factor(groupSE), data = df_groupdiff)
summary(model_STRE)
model_OPTI <- lm(ER_OPTI1 ~ factor(groupSE), data = df_groupdiff)
summary(model_OPTI)
model_ANGM <- lm(ER_ANGM1 ~ factor(groupSE), data = df_groupdiff)
summary(model_ANGM)
model_CONF <- lm(ER_CONF1 ~ factor(groupSE), data = df_groupdiff)
summary(model_CONF)
model_IMPU <- lm(ER_IMPU1 ~ factor(groupSE), data = df_groupdiff)
summary(model_IMPU)

model_IND <- lm(IND1 ~ factor(groupSE), data = df_groupdiff)
summary(model_IND)
model_CREA <- lm(IN_CREA1 ~ factor(groupSE), data = df_groupdiff)
summary(model_CREA)
model_ABSTR <- lm(IN_CURI1 ~ factor(groupSE), data = df_groupdiff)
summary(model_ABSTR)
model_INFO <- lm(IN_INFO1 ~ factor(groupSE), data = df_groupdiff)
summary(model_INFO)
model_CULT <- lm(IN_CULT1 ~ factor(groupSE), data = df_groupdiff)
summary(model_CULT)
model_ART <- lm(IN_ART1 ~ factor(groupSE), data = df_groupdiff)
summary(model_ART)

model_REFL <- lm(REFL1 ~ factor(groupSE), data = df_groupdiff)
summary(model_REFL)
model_ADAP <- lm(ADAP1 ~ factor(groupSE), data = df_groupdiff)
summary(model_ADAP)

model_CSN <- lm(CSN1 ~ factor(groupSE), data = df_groupdiff)
summary(model_CSN)
model_CSN_ORG <- lm(CSN_ORG1 ~ factor(groupSE), data = df_groupdiff)
summary(model_CSN_ORG)
model_CSN_PROD <- lm(CSN_PROD1 ~ factor(groupSE), data = df_groupdiff)
summary(model_CSN_PROD)
model_CSN_RESP <- lm(CSN_RESP1 ~ factor(groupSE), data = df_groupdiff)
summary(model_CSN_RESP)

model_EX <- lm(EX1 ~ factor(groupSE), data = df_groupdiff)
summary(model_EX)
model_EX_ASS <- lm(EX_ASS1 ~ factor(groupSE), data = df_groupdiff)
summary(model_EX_ASS)
model_EX_SO <- lm(EX_SO1 ~ factor(groupSE), data = df_groupdiff)
summary(model_EX_SO)
model_EX_ENER <- lm(EX_ENER1 ~ factor(groupSE), data = df_groupdiff)
summary(model_EX_ENER)

model_AG <- lm(AG1 ~ factor(groupSE), data = df_groupdiff)
summary(model_AG)
model_AG_COMP <- lm(AG_COMP1 ~ factor(groupSE), data = df_groupdiff)
summary(model_AG_COMP)
model_AG_RESP <- lm(AG_RESP1 ~ factor(groupSE), data = df_groupdiff)
summary(model_AG_RESP)
model_AG_TRU <- lm(AG_TRU1 ~ factor(groupSE), data = df_groupdiff)
summary(model_AG_TRU)


model_EST <- lm(EST1 ~ factor(groupSE), data = df_groupdiff)
summary(model_EST)
model_ANX <- lm(EST_ANX1 ~ factor(groupSE), data = df_groupdiff)
summary(model_ANX)
model_DEPR <- lm(EST_DEPR1 ~ factor(groupSE), data = df_groupdiff)
summary(model_DEPR)
model_EMO <- lm(EST_EMO1 ~ factor(groupSE), data = df_groupdiff)
summary(model_EMO)

model_OPN <- lm(OPN1 ~ factor(groupSE), data = df_groupdiff)
summary(model_OPN)
model_OPN_AEST <- lm(OPN_AEST1 ~ factor(groupSE), data = df_groupdiff)
summary(model_OPN_AEST)
model_OPN_CREAT <- lm(OPN_CREAT1 ~ factor(groupSE), data = df_groupdiff)
summary(model_OPN_CREAT)
model_OPN_CURI <- lm(OPN_CURI1 ~ factor(groupSE), data = df_groupdiff)
summary(model_OPN_CURI)

model_M_ACH <- lm(M_ACH1 ~ factor(groupSE), data = df_groupdiff)
summary(model_M_ACH)
model_M_AFF <- lm(M_AFF1 ~ factor(groupSE), data = df_groupdiff)
summary(model_M_AFF)
model_M_PW <- lm(M_PW1 ~ factor(groupSE), data = df_groupdiff)
summary(model_M_PW)
model_M_INT <- lm(M_INT1 ~ factor(groupSE), data = df_groupdiff)
summary(model_M_INT)
model_M_FEAR <- lm(M_FEAR1 ~ factor(groupSE), data = df_groupdiff)
summary(model_M_FEAR)


model_LS <- lm(LS1 ~ factor(groupSE), data = df_groupdiff)
summary(model_LS)
model_SEST <- lm(SEST1 ~ factor(groupSE), data = df_groupdiff)
summary(model_SEST)

model_SE_motivation <- lm(SE_motivation_t1 ~ factor(groupSE), data = df_groupdiff)
summary(model_SE_motivation)


effectsize::cohens_d(age ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 

effectsize::cohens_d(SMD1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(SM_CONS1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(SM_DECI1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(SM_DETA1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(SM_GOAL1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(SM_ORGA1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(SM_RULE1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(SM_RESP1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(SM_TAFO1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(SM_TIME1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(SM_ENER1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(SM_INDE1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 

effectsize::cohens_d(SED1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(SE_LEAD1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(SE_CONV1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(SE_EXPR1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(SE_PERS1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 

effectsize::cohens_d(COD1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(CO_TRU1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(CO_EMPA1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(CO_SOHA1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(CO_TEAM1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(CO_INTE1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff)

effectsize::cohens_d(ERD1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(ER_STRE1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(ER_OPTI1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(ER_ANGM1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(ER_CONF1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(ER_IMPU1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff)

effectsize::cohens_d(IND1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(IN_CREA1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(IN_CURI1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(IN_INFO1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(IN_CULT1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(IN_ART1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff)

effectsize::cohens_d(REFL1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(ADAP1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff)


effectsize::cohens_d(CSN1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(CSN_ORG1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(CSN_PROD1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(CSN_RESP1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff)

effectsize::cohens_d(EX1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(EX_ASS1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(EX_SO1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(EX_ENER1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff)

effectsize::cohens_d(AG1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(AG_COMP1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(AG_RESP1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(AG_TRU1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff)

effectsize::cohens_d(EST1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(EST_ANX1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(EST_DEPR1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(EST_EMO1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff)

effectsize::cohens_d(OPN1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(OPN_AEST1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(OPN_CREAT1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(OPN_CURI1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff)

effectsize::cohens_d(M_ACH1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(M_AFF1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(M_PW1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 
effectsize::cohens_d(M_INT1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff)
effectsize::cohens_d(M_FEAR1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 

effectsize::cohens_d(LS1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff)
effectsize::cohens_d(SEST1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff)

effectsize::cohens_d(SE_motivation_t1 ~ factor(groupSE, levels = c("SE","KG")), data = df_groupdiff) 


##### ER preference vs. SE preference ####
df_groupdiff$group_selection1 <- ifelse(df_groupdiff$group_selection == 1, 1,
                                        ifelse(df_groupdiff$group_selection == 2, 2, NA))
df_groupdiff$group_selection1 <- relevel(factor(df_groupdiff$group_selection1), ref = "2")


model_age <- lm(age ~ factor(group_selection1), data = df_groupdiff)
summary(model_age)

model_SMD <- lm(SMD1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_SMD)
model_CONS <- lm(SM_CONS1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_CONS)
model_DECI <- lm(SM_DECI1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_DECI)
model_DETA <- lm(SM_DETA1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_DETA)
model_GOAL <- lm(SM_GOAL1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_GOAL)
model_ORGA <- lm(SM_ORGA1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_ORGA)
model_RULE <- lm(SM_RULE1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_RULE)
model_RESP <- lm(SM_RESP1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_RESP)
model_TAFO <- lm(SM_TAFO1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_TAFO)
model_TIME <- lm(SM_TIME1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_TIME)
model_ENER <- lm(SM_ENER1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_ENER)
model_INDE <- lm(SM_INDE1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_INDE)

model_SED <- lm(SED1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_SED)
model_LEAD <- lm(SE_LEAD1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_LEAD)
model_CONV <- lm(SE_CONV1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_CONV)
model_EXPR <- lm(SE_EXPR1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_EXPR)
model_PERS <- lm(SE_PERS1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_PERS)

model_COD <- lm(COD1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_COD)
model_TRUS <- lm(CO_TRU1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_TRUS)
model_EMPA <- lm(CO_EMPA1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_EMPA)
model_SOHA<- lm(CO_SOHA1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_SOHA)
model_TEAM <- lm(CO_TEAM1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_TEAM)
model_INTE <- lm(CO_INTE1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_INTE)

model_ERD <- lm(ERD1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_ERD)
model_STRE <- lm(ER_STRE1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_STRE)
model_OPTI <- lm(ER_OPTI1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_OPTI)
model_ANGM <- lm(ER_ANGM1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_ANGM)
model_CONF <- lm(ER_CONF1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_CONF)
model_IMPU <- lm(ER_IMPU1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_IMPU)

model_IND <- lm(IND1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_IND)
model_CREA <- lm(IN_CREA1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_CREA)
model_ABSTR <- lm(IN_CURI1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_ABSTR)
model_INFO <- lm(IN_INFO1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_INFO)
model_CULT <- lm(IN_CULT1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_CULT)
model_ART <- lm(IN_ART1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_ART)

model_REFL <- lm(REFL1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_REFL)
model_ADAP <- lm(ADAP1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_ADAP)

model_CSN <- lm(CSN1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_CSN)
model_CSN_ORG <- lm(CSN_ORG1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_CSN_ORG)
model_CSN_PROD <- lm(CSN_PROD1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_CSN_PROD)
model_CSN_RESP <- lm(CSN_RESP1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_CSN_RESP)

model_EX <- lm(EX1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_EX)
model_EX_ASS <- lm(EX_ASS1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_EX_ASS)
model_EX_SO <- lm(EX_SO1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_EX_SO)
model_EX_ENER <- lm(EX_ENER1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_EX_ENER)

model_AG <- lm(AG1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_AG)
model_AG_COMP <- lm(AG_COMP1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_AG_COMP)
model_AG_RESP <- lm(AG_RESP1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_AG_RESP)
model_AG_TRU <- lm(AG_TRU1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_AG_TRU)


model_EST <- lm(EST1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_EST)
model_ANX <- lm(EST_ANX1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_ANX)
model_DEPR <- lm(EST_DEPR1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_DEPR)
model_EMO <- lm(EST_EMO1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_EMO)

model_OPN <- lm(OPN1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_OPN)
model_OPN_AEST <- lm(OPN_AEST1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_OPN_AEST)
model_OPN_CREAT <- lm(OPN_CREAT1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_OPN_CREAT)
model_OPN_CURI <- lm(OPN_CURI1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_OPN_CURI)

model_M_ACH <- lm(M_ACH1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_M_ACH)
model_M_AFF <- lm(M_AFF1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_M_AFF)
model_M_PW <- lm(M_PW1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_M_PW)
model_M_INT <- lm(M_INT1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_M_INT)
model_M_FEAR <- lm(M_FEAR1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_M_FEAR)


model_LS <- lm(LS1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_LS)
model_SEST <- lm(SEST1 ~ factor(group_selection1), data = df_groupdiff)
summary(model_SEST)


effectsize::cohens_d(age ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 

effectsize::cohens_d(SMD1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 
effectsize::cohens_d(SM_CONS1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 
effectsize::cohens_d(SM_DECI1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 
effectsize::cohens_d(SM_DETA1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 
effectsize::cohens_d(SM_GOAL1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 
effectsize::cohens_d(SM_ORGA1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 
effectsize::cohens_d(SM_RULE1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 
effectsize::cohens_d(SM_RESP1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 
effectsize::cohens_d(SM_TAFO1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 
effectsize::cohens_d(SM_TIME1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 
effectsize::cohens_d(SM_ENER1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 
effectsize::cohens_d(SM_INDE1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 

effectsize::cohens_d(SED1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 
effectsize::cohens_d(SE_LEAD1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 
effectsize::cohens_d(SE_CONV1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 
effectsize::cohens_d(SE_EXPR1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 
effectsize::cohens_d(SE_PERS1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 

effectsize::cohens_d(COD1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 
effectsize::cohens_d(CO_TRU1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 
effectsize::cohens_d(CO_EMPA1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 
effectsize::cohens_d(CO_SOHA1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 
effectsize::cohens_d(CO_TEAM1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 
effectsize::cohens_d(CO_INTE1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff)

effectsize::cohens_d(ERD1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 
effectsize::cohens_d(ER_STRE1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 
effectsize::cohens_d(ER_OPTI1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 
effectsize::cohens_d(ER_ANGM1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 
effectsize::cohens_d(ER_CONF1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 
effectsize::cohens_d(ER_IMPU1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff)

effectsize::cohens_d(IND1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 
effectsize::cohens_d(IN_CREA1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 
effectsize::cohens_d(IN_CURI1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 
effectsize::cohens_d(IN_INFO1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 
effectsize::cohens_d(IN_CULT1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 
effectsize::cohens_d(IN_ART1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff)

effectsize::cohens_d(REFL1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 
effectsize::cohens_d(ADAP1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff)


effectsize::cohens_d(CSN1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 
effectsize::cohens_d(CSN_ORG1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 
effectsize::cohens_d(CSN_PROD1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 
effectsize::cohens_d(CSN_RESP1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff)

effectsize::cohens_d(EX1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 
effectsize::cohens_d(EX_ASS1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 
effectsize::cohens_d(EX_SO1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 
effectsize::cohens_d(EX_ENER1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff)

effectsize::cohens_d(AG1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 
effectsize::cohens_d(AG_COMP1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 
effectsize::cohens_d(AG_RESP1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 
effectsize::cohens_d(AG_TRU1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff)

effectsize::cohens_d(EST1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 
effectsize::cohens_d(EST_ANX1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 
effectsize::cohens_d(EST_DEPR1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 
effectsize::cohens_d(EST_EMO1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff)

effectsize::cohens_d(OPN1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 
effectsize::cohens_d(OPN_AEST1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 
effectsize::cohens_d(OPN_CREAT1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 
effectsize::cohens_d(OPN_CURI1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff)

effectsize::cohens_d(M_ACH1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 
effectsize::cohens_d(M_AFF1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 
effectsize::cohens_d(M_PW1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 
effectsize::cohens_d(M_INT1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff)
effectsize::cohens_d(M_FEAR1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff) 

effectsize::cohens_d(LS1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff)
effectsize::cohens_d(SEST1 ~ factor(group_selection1, levels = c(1,2)), data = df_groupdiff)


#### IGs: ER vs. SE ####
df_groupdiff$group <- relevel(factor(df_groupdiff$group), ref = "SE")

model_age <- lm(age ~ factor(group), data = df_groupdiff)
summary(model_age)

model_SMD <- lm(SMD1 ~ factor(group), data = df_groupdiff)
summary(model_SMD)
model_CONS <- lm(SM_CONS1 ~ factor(group), data = df_groupdiff)
summary(model_CONS)
model_DECI <- lm(SM_DECI1 ~ factor(group), data = df_groupdiff)
summary(model_DECI)
model_DETA <- lm(SM_DETA1 ~ factor(group), data = df_groupdiff)
summary(model_DETA)
model_GOAL <- lm(SM_GOAL1 ~ factor(group), data = df_groupdiff)
summary(model_GOAL)
model_ORGA <- lm(SM_ORGA1 ~ factor(group), data = df_groupdiff)
summary(model_ORGA)
model_RULE <- lm(SM_RULE1 ~ factor(group), data = df_groupdiff)
summary(model_RULE)
model_RESP <- lm(SM_RESP1 ~ factor(group), data = df_groupdiff)
summary(model_RESP)
model_TAFO <- lm(SM_TAFO1 ~ factor(group), data = df_groupdiff)
summary(model_TAFO)
model_TIME <- lm(SM_TIME1 ~ factor(group), data = df_groupdiff)
summary(model_TIME)
model_ENER <- lm(SM_ENER1 ~ factor(group), data = df_groupdiff)
summary(model_ENER)
model_INDE <- lm(SM_INDE1 ~ factor(group), data = df_groupdiff)
summary(model_INDE)

model_SED <- lm(SED1 ~ factor(group), data = df_groupdiff)
summary(model_SED)
model_LEAD <- lm(SE_LEAD1 ~ factor(group), data = df_groupdiff)
summary(model_LEAD)
model_CONV <- lm(SE_CONV1 ~ factor(group), data = df_groupdiff)
summary(model_CONV)
model_EXPR <- lm(SE_EXPR1 ~ factor(group), data = df_groupdiff)
summary(model_EXPR)
model_PERS <- lm(SE_PERS1 ~ factor(group), data = df_groupdiff)
summary(model_PERS)

model_COD <- lm(COD1 ~ factor(group), data = df_groupdiff)
summary(model_COD)
model_TRUS <- lm(CO_TRU1 ~ factor(group), data = df_groupdiff)
summary(model_TRUS)
model_EMPA <- lm(CO_EMPA1 ~ factor(group), data = df_groupdiff)
summary(model_EMPA)
model_SOHA<- lm(CO_SOHA1 ~ factor(group), data = df_groupdiff)
summary(model_SOHA)
model_TEAM <- lm(CO_TEAM1 ~ factor(group), data = df_groupdiff)
summary(model_TEAM)
model_INTE <- lm(CO_INTE1 ~ factor(group), data = df_groupdiff)
summary(model_INTE)

model_ERD <- lm(ERD1 ~ factor(group), data = df_groupdiff)
summary(model_ERD)
model_STRE <- lm(ER_STRE1 ~ factor(group), data = df_groupdiff)
summary(model_STRE)
model_OPTI <- lm(ER_OPTI1 ~ factor(group), data = df_groupdiff)
summary(model_OPTI)
model_ANGM <- lm(ER_ANGM1 ~ factor(group), data = df_groupdiff)
summary(model_ANGM)
model_CONF <- lm(ER_CONF1 ~ factor(group), data = df_groupdiff)
summary(model_CONF)
model_IMPU <- lm(ER_IMPU1 ~ factor(group), data = df_groupdiff)
summary(model_IMPU)

model_IND <- lm(IND1 ~ factor(group), data = df_groupdiff)
summary(model_IND)
model_CREA <- lm(IN_CREA1 ~ factor(group), data = df_groupdiff)
summary(model_CREA)
model_ABSTR <- lm(IN_CURI1 ~ factor(group), data = df_groupdiff)
summary(model_ABSTR)
model_INFO <- lm(IN_INFO1 ~ factor(group), data = df_groupdiff)
summary(model_INFO)
model_CULT <- lm(IN_CULT1 ~ factor(group), data = df_groupdiff)
summary(model_CULT)
model_ART <- lm(IN_ART1 ~ factor(group), data = df_groupdiff)
summary(model_ART)

model_REFL <- lm(REFL1 ~ factor(group), data = df_groupdiff)
summary(model_REFL)
model_ADAP <- lm(ADAP1 ~ factor(group), data = df_groupdiff)
summary(model_ADAP)

model_CSN <- lm(CSN1 ~ factor(group), data = df_groupdiff)
summary(model_CSN)
model_CSN_ORG <- lm(CSN_ORG1 ~ factor(group), data = df_groupdiff)
summary(model_CSN_ORG)
model_CSN_PROD <- lm(CSN_PROD1 ~ factor(group), data = df_groupdiff)
summary(model_CSN_PROD)
model_CSN_RESP <- lm(CSN_RESP1 ~ factor(group), data = df_groupdiff)
summary(model_CSN_RESP)

model_EX <- lm(EX1 ~ factor(group), data = df_groupdiff)
summary(model_EX)
model_EX_ASS <- lm(EX_ASS1 ~ factor(group), data = df_groupdiff)
summary(model_EX_ASS)
model_EX_SO <- lm(EX_SO1 ~ factor(group), data = df_groupdiff)
summary(model_EX_SO)
model_EX_ENER <- lm(EX_ENER1 ~ factor(group), data = df_groupdiff)
summary(model_EX_ENER)

model_AG <- lm(AG1 ~ factor(group), data = df_groupdiff)
summary(model_AG)
model_AG_COMP <- lm(AG_COMP1 ~ factor(group), data = df_groupdiff)
summary(model_AG_COMP)
model_AG_RESP <- lm(AG_RESP1 ~ factor(group), data = df_groupdiff)
summary(model_AG_RESP)
model_AG_TRU <- lm(AG_TRU1 ~ factor(group), data = df_groupdiff)
summary(model_AG_TRU)


model_EST <- lm(EST1 ~ factor(group), data = df_groupdiff)
summary(model_EST)
model_ANX <- lm(EST_ANX1 ~ factor(group), data = df_groupdiff)
summary(model_ANX)
model_DEPR <- lm(EST_DEPR1 ~ factor(group), data = df_groupdiff)
summary(model_DEPR)
model_EMO <- lm(EST_EMO1 ~ factor(group), data = df_groupdiff)
summary(model_EMO)

model_OPN <- lm(OPN1 ~ factor(group), data = df_groupdiff)
summary(model_OPN)
model_OPN_AEST <- lm(OPN_AEST1 ~ factor(group), data = df_groupdiff)
summary(model_OPN_AEST)
model_OPN_CREAT <- lm(OPN_CREAT1 ~ factor(group), data = df_groupdiff)
summary(model_OPN_CREAT)
model_OPN_CURI <- lm(OPN_CURI1 ~ factor(group), data = df_groupdiff)
summary(model_OPN_CURI)

model_M_ACH <- lm(M_ACH1 ~ factor(group), data = df_groupdiff)
summary(model_M_ACH)
model_M_AFF <- lm(M_AFF1 ~ factor(group), data = df_groupdiff)
summary(model_M_AFF)
model_M_PW <- lm(M_PW1 ~ factor(group), data = df_groupdiff)
summary(model_M_PW)
model_M_INT <- lm(M_INT1 ~ factor(group), data = df_groupdiff)
summary(model_M_INT)
model_M_FEAR <- lm(M_FEAR1 ~ factor(group), data = df_groupdiff)
summary(model_M_FEAR)


model_LS <- lm(LS1 ~ factor(group), data = df_groupdiff)
summary(model_LS)
model_SEST <- lm(SEST1 ~ factor(group), data = df_groupdiff)
summary(model_SEST)

model_ER_motivation <- lm(ER_motivation_t1 ~ factor(group), data = df_groupdiff)
summary(model_ER_motivation)
model_SE_motivation <- lm(SE_motivation_t1 ~ factor(group), data = df_groupdiff)
summary(model_SE_motivation)


effectsize::cohens_d(age ~ factor(group, levels = c(1,2)), data = df_attrition) 

effectsize::cohens_d(SMD1 ~ factor(group, levels = c(1,2)), data = df_attrition) 
effectsize::cohens_d(SM_CONS1 ~ factor(group, levels = c(1,2)), data = df_attrition) 
effectsize::cohens_d(SM_DECI1 ~ factor(group, levels = c(1,2)), data = df_attrition) 
effectsize::cohens_d(SM_DETA1 ~ factor(group, levels = c(1,2)), data = df_attrition) 
effectsize::cohens_d(SM_GOAL1 ~ factor(group, levels = c(1,2)), data = df_attrition) 
effectsize::cohens_d(SM_ORGA1 ~ factor(group, levels = c(1,2)), data = df_attrition) 
effectsize::cohens_d(SM_RULE1 ~ factor(group, levels = c(1,2)), data = df_attrition) 
effectsize::cohens_d(SM_RESP1 ~ factor(group, levels = c(1,2)), data = df_attrition) 
effectsize::cohens_d(SM_TAFO1 ~ factor(group, levels = c(1,2)), data = df_attrition) 
effectsize::cohens_d(SM_TIME1 ~ factor(group, levels = c(1,2)), data = df_attrition) 
effectsize::cohens_d(SM_ENER1 ~ factor(group, levels = c(1,2)), data = df_attrition) 
effectsize::cohens_d(SM_INDE1 ~ factor(group, levels = c(1,2)), data = df_attrition) 

effectsize::cohens_d(SED1 ~ factor(group, levels = c(1,2)), data = df_attrition) 
effectsize::cohens_d(SE_LEAD1 ~ factor(group, levels = c(1,2)), data = df_attrition) 
effectsize::cohens_d(SE_CONV1 ~ factor(group, levels = c(1,2)), data = df_attrition) 
effectsize::cohens_d(SE_EXPR1 ~ factor(group, levels = c(1,2)), data = df_attrition) 
effectsize::cohens_d(SE_PERS1 ~ factor(group, levels = c(1,2)), data = df_attrition) 

effectsize::cohens_d(COD1 ~ factor(group, levels = c(1,2)), data = df_attrition) 
effectsize::cohens_d(CO_TRU1 ~ factor(group, levels = c(1,2)), data = df_attrition) 
effectsize::cohens_d(CO_EMPA1 ~ factor(group, levels = c(1,2)), data = df_attrition) 
effectsize::cohens_d(CO_SOHA1 ~ factor(group, levels = c(1,2)), data = df_attrition) 
effectsize::cohens_d(CO_TEAM1 ~ factor(group, levels = c(1,2)), data = df_attrition) 
effectsize::cohens_d(CO_INTE1 ~ factor(group, levels = c(1,2)), data = df_attrition)

effectsize::cohens_d(ERD1 ~ factor(group, levels = c(1,2)), data = df_attrition) 
effectsize::cohens_d(ER_STRE1 ~ factor(group, levels = c(1,2)), data = df_attrition) 
effectsize::cohens_d(ER_OPTI1 ~ factor(group, levels = c(1,2)), data = df_attrition) 
effectsize::cohens_d(ER_ANGM1 ~ factor(group, levels = c(1,2)), data = df_attrition) 
effectsize::cohens_d(ER_CONF1 ~ factor(group, levels = c(1,2)), data = df_attrition) 
effectsize::cohens_d(ER_IMPU1 ~ factor(group, levels = c(1,2)), data = df_attrition)

effectsize::cohens_d(IND1 ~ factor(group, levels = c(1,2)), data = df_attrition) 
effectsize::cohens_d(IN_CREA1 ~ factor(group, levels = c(1,2)), data = df_attrition) 
effectsize::cohens_d(IN_CURI1 ~ factor(group, levels = c(1,2)), data = df_attrition) 
effectsize::cohens_d(IN_INFO1 ~ factor(group, levels = c(1,2)), data = df_attrition) 
effectsize::cohens_d(IN_CULT1 ~ factor(group, levels = c(1,2)), data = df_attrition) 
effectsize::cohens_d(IN_ART1 ~ factor(group, levels = c(1,2)), data = df_attrition)

effectsize::cohens_d(REFL1 ~ factor(group, levels = c(1,2)), data = df_attrition) 
effectsize::cohens_d(ADAP1 ~ factor(group, levels = c(1,2)), data = df_attrition)


effectsize::cohens_d(CSN1 ~ factor(group, levels = c(1,2)), data = df_attrition) 
effectsize::cohens_d(CSN_ORG1 ~ factor(group, levels = c(1,2)), data = df_attrition) 
effectsize::cohens_d(CSN_PROD1 ~ factor(group, levels = c(1,2)), data = df_attrition) 
effectsize::cohens_d(CSN_RESP1 ~ factor(group, levels = c(1,2)), data = df_attrition)

effectsize::cohens_d(EX1 ~ factor(group, levels = c(1,2)), data = df_attrition) 
effectsize::cohens_d(EX_ASS1 ~ factor(group, levels = c(1,2)), data = df_attrition) 
effectsize::cohens_d(EX_SO1 ~ factor(group, levels = c(1,2)), data = df_attrition) 
effectsize::cohens_d(EX_ENER1 ~ factor(group, levels = c(1,2)), data = df_attrition)

effectsize::cohens_d(AG1 ~ factor(group, levels = c(1,2)), data = df_attrition) 
effectsize::cohens_d(AG_COMP1 ~ factor(group, levels = c(1,2)), data = df_attrition) 
effectsize::cohens_d(AG_RESP1 ~ factor(group, levels = c(1,2)), data = df_attrition) 
effectsize::cohens_d(AG_TRU1 ~ factor(group, levels = c(1,2)), data = df_attrition)

effectsize::cohens_d(EST1 ~ factor(group, levels = c(1,2)), data = df_attrition) 
effectsize::cohens_d(EST_ANX1 ~ factor(group, levels = c(1,2)), data = df_attrition) 
effectsize::cohens_d(EST_DEPR1 ~ factor(group, levels = c(1,2)), data = df_attrition) 
effectsize::cohens_d(EST_EMO1 ~ factor(group, levels = c(1,2)), data = df_attrition)

effectsize::cohens_d(OPN1 ~ factor(group, levels = c(1,2)), data = df_attrition) 
effectsize::cohens_d(OPN_AEST1 ~ factor(group, levels = c(1,2)), data = df_attrition) 
effectsize::cohens_d(OPN_CREAT1 ~ factor(group, levels = c(1,2)), data = df_attrition) 
effectsize::cohens_d(OPN_CURI1 ~ factor(group, levels = c(1,2)), data = df_attrition)

effectsize::cohens_d(M_ACH1 ~ factor(group, levels = c(1,2)), data = df_attrition) 
effectsize::cohens_d(M_AFF1 ~ factor(group, levels = c(1,2)), data = df_attrition) 
effectsize::cohens_d(M_PW1 ~ factor(group, levels = c(1,2)), data = df_attrition) 
effectsize::cohens_d(M_INT1 ~ factor(group, levels = c(1,2)), data = df_attrition)
effectsize::cohens_d(M_FEAR1 ~ factor(group, levels = c(1,2)), data = df_attrition) 

effectsize::cohens_d(LS1 ~ factor(group, levels = c(1,2)), data = df_attrition)
effectsize::cohens_d(SEST1 ~ factor(group, levels = c(1,2)), data = df_attrition)


### 5B CHi2-tests ####

#### Sex: All three categories - female, male, diverse ####
crosstab_sex <- xtabs(~df_groupdiff$sex + df_groupdiff$group)
crosstab_sex

fisher.test(crosstab_sex, workspace = 2e7)


#### Sex: Two categories - female, male ####
df_groupdiff$sex1 <- ifelse(df_groupdiff$sex == 1, 0,
                            ifelse(df_groupdiff$sex == 2, 1, NA))
crosstab_sex1 <- xtabs(~df_groupdiff$sex1 + df_groupdiff$group)
crosstab_sex1
chisq.test(df_groupdiff$sex1, df_groupdiff$group)
chisq.test(df_groupdiff$sex1, df_groupdiff$group)$expected

# END ####
rm(list = ls())


