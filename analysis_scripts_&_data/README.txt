Study title: 
Changes in social engagement and emotional resilience skills following interventions


Description:
This document provides a descriptive overview of the analysis files used in this study. A cleaned dataset is available in the subfolder 'data' (data.RDS). The first three analysis scripts refer to data preparation for the first two measurement points of the Skills and Personality (SKIPPER) project. Although the corresponding raw data are not included in this repository, the scripts are provided for transparency.



Contents:  
- Analyses.Rproj: R‑project containing all analysis scripts  
  Recommendation: Download the folders “Mplus” and “data” before running the scripts
- 00_Data_prep_main.R: Data preparation and cleaning for data from participants not recruited via Prolific [for the whole Skills and Personality project]
- 00_Data_prep_prolific.R: Data preparation and cleaning for data from participants recruited via Prolific [for the whole Skills and Personality project]
- 00a_Data_prep_combining datasets.R: Combining data from both recruitment sources for all subsequent analyses
- 01a_Descriptives.R: Sample characteristics, descriptive statistics and correlations
- 01b_Descriptives.R: Attrition analyses, baseline differences in participants from different recruitment sources, baseline differences between study groups (emotional resilience skills intervention, social engagement skills intervention and control group)
- 02_MG_measurement&invariance_motives.R: Single-factor measurement models and multigroup measurement invariance tests of motive dispositions
- 03a_LS_longitudinal_measurement_invariance.R: Latent state models (LSM) to test longitudinal measurement invariance of skills and Big Five (single-factor models per construct)
- 03b_MG_LS_longitudinal_measurement_invariance_across_groups.R: Multigroup latent state models (MG-LSM) to pretest longitudinal measurement invariance across groups (single factor models per construct)
- 04_LCM_main_analyses.R: Latent change models (LCMs) for each construct
- 05a_Data preparation for mplus.R:  Data preparation for estimating latent moderated structural equation models in Mplus
- 05b_Interaction_model_fits (Mplus_outputs): Model comparisons of latent change models with main effects of motives and group-by-motive interactions
- 06_LCM_robustness_checks.R: Robustness checks for group differences in latent changes (LCMs)



Mplus folder
To run the input files, please copy the prepared Mplus dataset into the folders 'EmotionalResilience' and 'SocialEngagement' and their respective 'MainEffects' subfolders. Otherwise, the output files are provided.
- EmotionalResilience: Input and output files of latent change models examining the main effects of motives on changes in emotional resilience skills (MainEffects) and with group-by-motive interactions.
- SocialEngagement: Input and output files of latent change models examining the main effects of motives on  changes in social engagement skills (MainEffects) and with group-by-motive interactions
