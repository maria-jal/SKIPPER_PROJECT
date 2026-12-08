# Title: SKIPPER - Changes in social engagement and emotional resilience skills following interventions ####
# Script: Model results from mplus outputs
# Author of the script: Maria Jalynskij


# 0 Load packages and outputs ####

# Load packages
#install.packages("BiocManager")
#BiocManager::install("rhdf5")
library(MplusAutomation)
library(dplyr)


# Load outputs
## Emotional resilience skills
### ACHIEVEMENT MOTIVE ####
ER_ACH_T1 <- readModels("Mplus/EmotionalResilience/MainEffects/lc_er_skills_ach_t1.out")
ER_ACH_T1_INT <- readModels("Mplus/EmotionalResilience/lc_er_skills_ach_int_t1.out")

ER_OPTI_ACH_T1 <- readModels("Mplus/EmotionalResilience/MainEffects/lc_er_opti_ach_t1.out")
ER_OPTI_ACH_T1_INT <- readModels("Mplus/EmotionalResilience/lc_er_opti_ach_int_t1.out")

ER_STRE_ACH_T1 <- readModels("Mplus/EmotionalResilience/MainEffects/lc_er_stress_ach_t1.out")
ER_STRE_ACH_T1_INT <- readModels("Mplus/EmotionalResilience/lc_er_stress_ach_int_t1.out")

ER_ANGM_ACH_T1 <- readModels("Mplus/EmotionalResilience/MainEffects/lc_er_angm_ach_t1.out")
ER_ANGM_ACH_T1_INT <- readModels("Mplus/EmotionalResilience/lc_er_angm_ach_int_t1.out")

ER_IMPU_ACH_T1 <- readModels("Mplus/EmotionalResilience/MainEffects/lc_er_impu_ach_t1.out")
ER_IMPU_ACH_T1_INT <- readModels("Mplus/EmotionalResilience/lc_er_impu_ach_int_t1.out")

ER_CONF_ACH_T1 <- readModels("Mplus/EmotionalResilience/MainEffects/lc_er_conf_ach_t1.out")
ER_CONF_ACH_T1_INT <- readModels("Mplus/EmotionalResilience/lc_er_conf_ach_int_t1.out")


### AVOIDANCE MOTIVE #### 
ER_FEAR_T1 <- readModels("Mplus/EmotionalResilience/MainEffects/lc_er_skills_FEAR_t1.out")
ER_FEAR_T1_INT <- readModels("Mplus/EmotionalResilience/lc_er_skills_FEAR_int_t1.out")

ER_OPTI_FEAR_T1 <- readModels("Mplus/EmotionalResilience/MainEffects/lc_er_opti_FEAR_t1.out")
ER_OPTI_FEAR_T1_INT <- readModels("Mplus/EmotionalResilience/lc_er_opti_FEAR_int_t1.out")

ER_STRE_FEAR_T1 <- readModels("Mplus/EmotionalResilience/MainEffects/lc_er_stress_FEAR_t1.out")
ER_STRE_FEAR_T1_INT <- readModels("Mplus/EmotionalResilience/lc_er_stress_FEAR_int_t1.out")

ER_ANGM_FEAR_T1 <- readModels("Mplus/EmotionalResilience/MainEffects/lc_er_angm_FEAR_t1.out")
ER_ANGM_FEAR_T1_INT <- readModels("Mplus/EmotionalResilience/lc_er_angm_FEAR_int_t1.out")

ER_IMPU_FEAR_T1 <- readModels("Mplus/EmotionalResilience/MainEffects/lc_er_impu_FEAR_t1.out")
ER_IMPU_FEAR_T1_INT <- readModels("Mplus/EmotionalResilience/lc_er_impu_FEAR_int_t1.out")

ER_CONF_FEAR_T1 <- readModels("Mplus/EmotionalResilience/MainEffects/lc_er_conf_FEAR_t1.out")
ER_CONF_FEAR_T1_INT <- readModels("Mplus/EmotionalResilience/lc_er_conf_FEAR_int_t1.out")


## Social engagement skills
### AFFILIATION MOTIVE ####
SE_AFF_T1 <- readModels("Mplus/SocialEngagement/MainEffects/lc_se_skills_aff_t1.out")
SE_AFF_T1_INT <- readModels("Mplus/SocialEngagement/lc_se_skills_aff_int_t1.out")

SE_LEAD_AFF_T1 <- readModels("Mplus/SocialEngagement/MainEffects/lc_se_lead_aff_t1.out")
SE_LEAD_AFF_T1_INT <- readModels("Mplus/SocialEngagement/lc_se_lead_aff_int_t1.out")

SE_CONV_AFF_T1 <- readModels("Mplus/SocialEngagement/MainEffects/lc_se_conv_aff_t1.out")
SE_CONV_AFF_T1_INT <- readModels("Mplus/SocialEngagement/lc_se_conv_aff_int_t1.out")

SE_EXPR_AFF_T1 <- readModels("Mplus/SocialEngagement/MainEffects/lc_se_expr_aff_t1.out")
SE_EXPR_AFF_T1_INT <- readModels("Mplus/SocialEngagement/lc_se_expr_aff_int_t1.out")

SE_PERS_AFF_T1 <- readModels("Mplus/SocialEngagement/MainEffects/lc_se_pers_aff_t1.out")
SE_PERS_AFF_T1_INT <- readModels("Mplus/SocialEngagement/lc_se_pers_aff_int_t1.out")


### POWER MOTIVE ####
SE_PW_T1 <- readModels("Mplus/SocialEngagement/MainEffects/lc_se_skills_pw_t1.out")
SE_PW_T1_INT <- readModels("Mplus/SocialEngagement/lc_se_skills_pw_int_t1.out")

SE_LEAD_PW_T1 <- readModels("Mplus/SocialEngagement/MainEffects/lc_se_lead_pw_t1.out")
SE_LEAD_PW_T1_INT <- readModels("Mplus/SocialEngagement/lc_se_lead_pw_int_t1.out")

SE_CONV_PW_T1 <- readModels("Mplus/SocialEngagement/MainEffects/lc_se_conv_pw_t1.out")
SE_CONV_PW_T1_INT <- readModels("Mplus/SocialEngagement/lc_se_conv_pw_int_t1.out")

SE_EXPR_PW_T1 <- readModels("Mplus/SocialEngagement/MainEffects/lc_se_expr_pw_t1.out")
SE_EXPR_PW_T1_INT <- readModels("Mplus/SocialEngagement/lc_se_expr_pw_int_t1.out")

SE_PERS_PW_T1 <- readModels("Mplus/SocialEngagement/MainEffects/lc_se_pers_pw_t1.out")
SE_PERS_PW_T1_INT <- readModels("Mplus/SocialEngagement/lc_se_pers_pw_int_t1.out")


### AVOIDANCE MOTIVE ####
SE_FEAR_T1 <- readModels("Mplus/SocialEngagement/MainEffects/lc_se_skills_fear_t1.out")
SE_FEAR_T1_INT <- readModels("Mplus/SocialEngagement/lc_se_skills_fear_int_t1.out")

SE_LEAD_FEAR_T1 <- readModels("Mplus/SocialEngagement/MainEffects/lc_se_lead_fear_t1.out")
SE_LEAD_FEAR_T1_INT <- readModels("Mplus/SocialEngagement/lc_se_lead_fear_int_t1.out")

SE_CONV_FEAR_T1 <- readModels("Mplus/SocialEngagement/MainEffects/lc_se_conv_fear_t1.out")
SE_CONV_FEAR_T1_INT <- readModels("Mplus/SocialEngagement/lc_se_conv_fear_int_t1.out")

SE_EXPR_FEAR_T1 <- readModels("Mplus/SocialEngagement/MainEffects/lc_se_expr_fear_t1.out")
SE_EXPR_FEAR_T1_INT <- readModels("Mplus/SocialEngagement/lc_se_expr_fear_int_t1.out")

SE_PERS_FEAR_T1 <- readModels("Mplus/SocialEngagement/MainEffects/lc_se_pers_fear_t1.out")
SE_PERS_FEAR_T1_INT <- readModels("Mplus/SocialEngagement/lc_se_pers_fear_int_t1.out")


# 1 Model comparisons: Models with vs. without interaction effects ####
## LRT Function ####
lrt <- function(m0, m1) {
  s0 <- m0$summaries
  s1 <- m1$summaries
  
  D <- -2 * (s0$LL - s1$LL)
  df <- s1$Parameters - s0$Parameters
  p <- pchisq(D, df, lower.tail = FALSE)
  
  list(D = D, df = df, p = p)
}

## 1A Emotional resilience skills ####
### Achievement motive ####
#### Domain ###
ER_ACH_T1$summaries
ER_ACH_T1_INT$summaries

lrt(ER_ACH_T1, ER_ACH_T1_INT)

#### Capacity for optimism ###
ER_OPTI_ACH_T1$summaries
ER_OPTI_ACH_T1_INT$summaries
lrt(ER_OPTI_ACH_T1, ER_OPTI_ACH_T1_INT)

#### Stress regulation skill ###
ER_STRE_ACH_T1$summaries
ER_STRE_ACH_T1_INT$summaries
lrt(ER_STRE_ACH_T1, ER_STRE_ACH_T1_INT)

#### Anger management ###
ER_ANGM_ACH_T1$summaries
ER_ANGM_ACH_T1_INT$summaries
lrt(ER_ANGM_ACH_T1, ER_ANGM_ACH_T1_INT)

#### Impulse regulation ###
ER_IMPU_ACH_T1$summaries
ER_IMPU_ACH_T1_INT$summaries
lrt(ER_IMPU_ACH_T1, ER_IMPU_ACH_T1_INT)

#### Impulse regulation ###
ER_CONF_ACH_T1$summaries
ER_CONF_ACH_T1_INT$summaries
lrt(ER_CONF_ACH_T1, ER_CONF_ACH_T1_INT)

### Avoidance motive (fear facet) ####
#### Domain ###
ER_FEAR_T1$summaries
ER_FEAR_T1_INT$summaries
lrt(ER_FEAR_T1, ER_FEAR_T1_INT)

#### Capacity for optimism ###
ER_OPTI_FEAR_T1$summaries
ER_OPTI_FEAR_T1_INT$summaries
lrt(ER_OPTI_FEAR_T1, ER_OPTI_FEAR_T1_INT)

#### Stress regulation skill ###
ER_STRE_FEAR_T1$summaries
ER_STRE_FEAR_T1_INT$summaries
lrt(ER_STRE_FEAR_T1, ER_STRE_FEAR_T1_INT)

#### Anger management ###
ER_ANGM_FEAR_T1$summaries
ER_ANGM_FEAR_T1_INT$summaries
lrt(ER_ANGM_FEAR_T1, ER_ANGM_FEAR_T1_INT)

#### Impulse regulation ###
ER_IMPU_FEAR_T1$summaries
ER_IMPU_FEAR_T1_INT$summaries
lrt(ER_IMPU_FEAR_T1, ER_IMPU_FEAR_T1_INT)

#### Impulse regulation ###
ER_CONF_FEAR_T1$summaries
ER_CONF_FEAR_T1_INT$summaries
lrt(ER_CONF_FEAR_T1, ER_CONF_FEAR_T1_INT)


## 1B Social engagement skills ####
### Affiliation motive ####
#### Domain ###
SE_AFF_T1$summaries
SE_AFF_T1_INT$summaries
lrt(SE_AFF_T1, SE_AFF_T1_INT)

### Leadership skill ###
SE_LEAD_AFF_T1$summaries
SE_LEAD_AFF_T1_INT$summaries
lrt(SE_LEAD_AFF_T1, SE_LEAD_AFF_T1_INT)

### Conversational skill ###
SE_CONV_AFF_T1$summaries
SE_CONV_AFF_T1_INT$summaries
lrt(SE_CONV_AFF_T1, SE_CONV_AFF_T1_INT)

### Expressive skill ###
SE_EXPR_AFF_T1$summaries
SE_EXPR_AFF_T1_INT$summaries
lrt(SE_EXPR_AFF_T1, SE_EXPR_AFF_T1_INT)

### Persuasion skill ###
SE_PERS_AFF_T1$summaries
SE_PERS_AFF_T1_INT$summaries
lrt(SE_PERS_AFF_T1, SE_PERS_AFF_T1_INT)

### Power motive ####
#### Domain ###
SE_PW_T1$summaries
SE_PW_T1_INT$summaries
lrt(SE_PW_T1, SE_PW_T1_INT)

#### Leadership skill ###
SE_LEAD_PW_T1$summaries
SE_LEAD_PW_T1_INT$summaries
lrt(SE_LEAD_PW_T1, SE_LEAD_PW_T1_INT)

#### Conversational skill ###
SE_CONV_PW_T1$summaries
SE_CONV_PW_T1_INT$summaries
lrt(SE_CONV_PW_T1, SE_CONV_PW_T1_INT)

#### Expressive skill ###
SE_EXPR_PW_T1$summaries
SE_EXPR_PW_T1_INT$summaries
lrt(SE_EXPR_PW_T1, SE_EXPR_PW_T1_INT)

#### Persuasion skill ###
SE_PERS_PW_T1$summaries
SE_PERS_PW_T1_INT$summaries
lrt(SE_PERS_PW_T1, SE_PERS_PW_T1_INT)


### Avoidance motive (fear facet) ####
#### Domain ###
SE_FEAR_T1$summaries
SE_FEAR_T1_INT$summaries
lrt(SE_FEAR_T1, SE_FEAR_T1_INT)

#### Leadership skill ###
SE_LEAD_FEAR_T1$summaries
SE_LEAD_FEAR_T1_INT$summaries
lrt(SE_LEAD_FEAR_T1, SE_LEAD_FEAR_T1_INT)

#### Conversational skill ###
SE_CONV_FEAR_T1$summaries
SE_CONV_FEAR_T1_INT$summaries
lrt(SE_CONV_FEAR_T1, SE_CONV_FEAR_T1_INT)

#### Expressive skill ###
SE_EXPR_FEAR_T1$summaries
SE_EXPR_FEAR_T1_INT$summaries
lrt(SE_EXPR_FEAR_T1, SE_EXPR_FEAR_T1_INT)

#### Persuasion skill ###
SE_PERS_FEAR_T1$summaries
SE_PERS_FEAR_T1_INT$summaries
lrt(SE_PERS_FEAR_T1, SE_PERS_FEAR_T1_INT)


# END ####
rm(list = ls())
