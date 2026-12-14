packages <- c("tidyr", "dplyr", "purrr", "stringr", "magrittr", "lubridate", "readxl", "tibble",
              "MASS", "mice", "rms", "MuMIn", "boot", "AICcmodavg", "caret", "gam", "rstatix", "metafor",
              "survival", "ggsurvfit", "tidycmprsk",
              "ggplot2", "ggpubr", "ggvenn", "cowplot", "pheatmap", "circlize", "scales", "forplo", "patchwork",
              "gtsummary", "tableone", "table1", "Gmisc", "glue", "knitr",
              "leaps", "writexl")

missing <- packages[!sapply(packages, requireNamespace, quietly = TRUE)]
if (length(missing) > 0) install.packages(missing)


# Load packages for data manipulation
library(tidyr)       # Data tidying
library(dplyr)       # Data manipulation
library(purrr)       # Functional programming
library(stringr)     # String manipulation
library(magrittr)    # Pipes (%>%)
library(lubridate)   # Date and time manipulation
library(readxl)      # Read Excel files
library(tibble)      # Enhanced data frames

# Load packages for statistical analysis
library(MASS)        # Statistical functions
library(mice)        # Multiple imputations
library(rms)         # Regression modeling
library(MuMIn)       # Model selection
library(boot)        # Bootstrap functions
library(AICcmodavg)  # AIC model comparison
library(caret)       # Machine learning
library(gam)         # Generalized additive models
library(rstatix)     # Statistical tests
library(metafor)

# Load packages for survival analysis
library(survival)        # Survival analysis
#library(survivalAnalysis) # Advanced survival plots
library(ggsurvfit)       # ggplot2 extensions for survival plots
library(tidycmprsk)      # Competing risks analysis

# Load packages for visualization
library(ggplot2)         # Data visualization
library(ggpubr)          # Publication-ready plots
library(ggvenn)          # Venn diagrams
library(cowplot)         # Plot grid layouts
library(pheatmap)        # Heatmaps
#library(ComplexHeatmap)  # Advanced heatmaps
library(circlize)        # Circular plots
library(scales)          # Scaling functions
library(forplo)
library(patchwork)

# Load packages for reporting and tables
library(gtsummary)       # Summary tables
library(tableone)        # Create Table 1
library(table1)          # Advanced Table 1
library(Gmisc, quietly = TRUE)  # Table summaries
library(glue)            # String interpolation
library(knitr)           # Dynamic reports

# Load packages for model selection
#library(glmulti)         # Multi-model inference
library(leaps)           # Subset regression

# Other utilities
#library(rJava)           # Java integration
library(writexl)         # Write to Excel
library(readr)
#======================================================================================================================================
# Define Calculator_OSI function
FEV1_intercept <- 1.726723
FEV1_beta1 <- -0.009392698
FEV1_beta2 <- 2.439627e-05
FEV1_beta3 <- -3.141919e-08
Tif_intercept <- 2.149472
Tif_beta1 <- -0.01628198
Tif_beta2 <- 5.707598e-05
Tif_beta3 <- -9.203903e-08
Calculator_OSI <- function(FEV1_PCT, Tif_PCT) {
  OSI <- 
    ((FEV1_intercept + 
        FEV1_beta1 * FEV1_PCT + 
        FEV1_beta2 * FEV1_PCT^2 + 
        FEV1_beta3 * FEV1_PCT^3) - 1) +
    ((Tif_intercept + 
        Tif_beta1 * Tif_PCT + 
        Tif_beta2 * Tif_PCT^2 + 
        Tif_beta3 * Tif_PCT^3) - 1) +
    1
  
  OSI <- round(OSI, 3)
  return(OSI)
}
#======================================================================================================================================
#======================================================================================================================================
#======================================================================================================================================
#PRELIMINARY PART
#Import the DATA from the file 

## Importing the original data (will be used to create table 1)
col_types <- c("guess", "guess", "text", "text", "numeric", "text", "numeric", "numeric", "numeric", "text", "numeric", "text", "numeric", "numeric", "numeric", "text", "text", "text", "text", "text", "text", "text", "numeric", "text", "numeric", "text", "numeric", "numeric", "numeric", "text", "numeric", "text", "numeric", "numeric", "text", "text", "text", "text", "numeric", "numeric", "text", "numeric", "numeric", "text", "text", "text", "text", "text", "text", "text", "text", "text", "text", "numeric", "text", "numeric", "text", "numeric", "numeric", "text", "numeric", "text", "text", "text", "text", "text", "text", "text", "text", "text", "text", "text", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "text", "numeric", "numeric", "numeric", "numeric")
data_original_imported <- suppressWarnings(read_excel("data_ORACLE_original_20240429.xlsx", col_types = col_types))
data_original <-data_original_imported
## Importing the imputated data without the systematically missing data (d)= Only imputation of of all missing data
col_types <-c("guess", "text" ,"text","text", "text", "text", "numeric", "numeric", "numeric", "text", "text", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "text", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "text", "numeric", "text", "numeric", "numeric", "text", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric","numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "text" )
Data_imputated_all_imported <- suppressWarnings(read_excel("data_ORACLE_imp_20250102_joined.xlsx", col_types = col_types))
data_imputated<-Data_imputated_all_imported 
## Importing the imputated data with the systematically missing data not replaced (NR) = Only imputation of non-systematically missing
col_types <-c("guess","text","text","text","text","text","numeric","text","numeric","text","text","text","text","numeric","numeric","text","text","numeric","text","text","text","text","text","text","text","text","numeric","numeric","numeric","text","numeric","text","text","text","text","numeric","text","text","text","numeric","numeric","numeric","numeric","numeric","numeric","numeric","numeric","numeric","numeric","numeric","numeric","numeric","numeric","numeric","numeric","numeric","numeric","numeric","numeric","numeric","numeric","text","numeric","text","numeric","numeric","text","numeric","numeric","text","text","text","text","text","text","numeric","numeric","numeric","numeric","numeric","numeric","numeric","numeric","numeric","numeric","numeric","numeric","numeric","numeric","numeric","text")
Data_imputated_without_systematically_missing_imported<-suppressWarnings(read_excel("data_ORACLE_imp_sysREMOVED_20250102_joined.xlsx", col_types = col_types))
data_imputated_without_systematically_missing<- Data_imputated_without_systematically_missing_imported

#currentpath<-"~/Med - PhD/ORACLE2 - Rstuff"
#======================================================================================================================================
#TRANSFORMATION of Values

#Putting NA for the missing value
data_original[data_original == "NA"] <- NA
data_imputated[data_imputated== "NA"] <- NA
data_imputated_without_systematically_missing[data_imputated_without_systematically_missing == "NA"] <- NA

#Transform values to put them in the the good units (#please verify if these lines are still necessary)
#Modify the values of the stratos trials to put the reversibility in % for all the studies instead of decimal
data_original<- data_original %>% 
  mutate(FEV1_reversibility_percent_postBD_real = case_when(
    Enrolled_Trial_name=="STRATOS_1" ~ FEV1_PCT_reversibility_postBD*100,
    Enrolled_Trial_name=="STRATOS_2" ~ FEV1_PCT_reversibility_postBD*100,
    TRUE ~ FEV1_PCT_reversibility_postBD))
#Modify the values of the Captain study to put adherence in trial in percentage everywhere
data_original<- data_original %>% 
  mutate(Adherence_InTrial_quantity_real = case_when(
    Enrolled_Trial_name=="CAPTAIN" ~ Adherence_InTrial_quantity*100,
    TRUE ~ Adherence_InTrial_quantity))
#======================================================================================================================================

#Creation of a unique dataframe which contain original value, imputated and imputated_only_not_systematically_missing
data_original_main<-data_original[,c("Sequential_number","Enrolled_Trial_name","Treatment_arm","Age","Gender_0Female_1Male","BMI","Ethnicity","Country","Region","Treatment_step","Any_severe_attack_previous_12m_0no_1yes","Any_attack_or_hospitalization_previous_12_months","Number_severe_attack_previous_12m","Number_hospitalisations_for_asthma_previous_12_months","Number_hospitalizations_previous_12m_1Yes_0No","Previous_ICU_0no_1yes_9999notknown","Previous_Intubation_0no_1yes_9999notknown","Previous_ICU_or_intubation_0no_1yes","Smoking_0never_1ex_2current","Pack_years","Psychiatric_disease_0no_1yes_9999notknown","Atopy_history_0no_1yes_9999notknown","Eczema_0no_1yes_9999notknown","AllergicRhinitis__0no_1yes_9999notknown","Airborne_allergen_sensitisation_on_testing_0no_1yes_9999notknown","Chronic_Rhinosinusitis_0no_1yes_9999notknown","Nasal_polyposis_0no_1yes_9999notknown","Previous_nasal_polypectomy_0no_1yes_9999notknown","ICS_DOSE_CLASS","LABA_prescribed_0no_1yes","LAMA_prescribed__0no_1yes","maintenance_OCS_prescribed__0no_1yes","Theophylline_prescribed__0no_1yes","Intranasal_seroid_prescribed__0no_1yes","FEV1_predicted_L","FVC_predicted_L","FEV1_preBD_L_Baseline","FEV1_preBD_PCT_Baseline","FVC_preBD_L_Baseline","FEV1_postBD_L_Baseline","FEV1_postBD_PCT_Baseline","FVC_postBD_L_Baseline","FVC_postBD_PCT_Baseline","FEV1_PCT_reversibility_postBD","FEV1_FVC_ratio","ACQ_baseline_score_mean","ACT_baseline_score","Blood_Eos_baseline_x10_9_cells_per_L_zeroreplaced","FeNO_baseline_ppb","Total_IgE","Follow_up_duration_days_nozero","Number_severe_asthma_attacks_during_followup","Time_to_First_attack","Time_to_2n_attack","Time_to_3n_attack","Time_to_4n_attack","Time_to_5n_attack","End_FollowUp_Reason","FEV1PREBD_L_52W","FEV1PREBD_PCT_52W","FEV1POSTBD_L_52W","FEV1POSTBD_PCT_52W","FEV1_reversibility_percent_postBD_real")]
data_imputated_all<-data_imputated[,c("Sequential_number",".imp","Age","Gender_0Female_1Male","BMI","Any_severe_attack_previous_12m_0no_1yes","Number_severe_attack_previous_12m_con","Number_hospitalisations_for_asthma_previous_12_months_con","Previous_ICU_or_intubation_0no_1yes","Smoking_0never_1ex_2current","Pack_years","Atopy_history_0no_1yes_9999notknown","Eczema_0no_1yes_9999notknown","AllergicRhinitis__0no_1yes_9999notknown","Airborne_allergen_sensitisation_on_testing_0no_1yes_9999notknown","Airborne_allergen_sensitisation_on_testing_0no_1yes_9999notknown","Chronic_Rhinosinusitis_0no_1yes_9999notknown","Nasal_polyposis_0no_1yes_9999notknown","Previous_nasal_polypectomy_0no_1yes_9999notknown","FEV1_preBD_L_Baseline","FEV1_preBD_PCT_Baseline","FVC_preBD_L_Baseline","FEV1_postBD_L_Baseline","FEV1_postBD_PCT_Baseline","FVC_postBD_L_Baseline","FEV1_PCT_reversibility_postBD","FEV1_FVC_ratio","ACQ_baseline_score_mean","Blood_Eos_baseline_x10_9_cells_per_L_zeroreplaced","FeNO_baseline_ppb","Total_IgE")]
colnames(data_imputated_all)[-c(1:2)] <- paste0(colnames(data_imputated_all)[-c(1:2)], "_imputated")
colnames(data_imputated_all) <- make.unique(colnames(data_imputated_all))

data_imputated_no_systematically_missing<-data_imputated_without_systematically_missing[,c("Sequential_number",".imp","Age","Gender_0Female_1Male","BMI","Any_severe_attack_previous_12m_0no_1yes","Number_severe_attack_previous_12m_con","Number_hospitalisations_for_asthma_previous_12_months_con","Previous_ICU_or_intubation_0no_1yes","Smoking_0never_1ex_2current","Pack_years","Atopy_history_0no_1yes_9999notknown","Eczema_0no_1yes_9999notknown","AllergicRhinitis__0no_1yes_9999notknown","Airborne_allergen_sensitisation_on_testing_0no_1yes_9999notknown","Chronic_Rhinosinusitis_0no_1yes_9999notknown","Nasal_polyposis_0no_1yes_9999notknown","Previous_nasal_polypectomy_0no_1yes_9999notknown","FEV1_preBD_L_Baseline","FEV1_preBD_PCT_Baseline","FVC_preBD_L_Baseline","FEV1_postBD_L_Baseline","FEV1_postBD_PCT_Baseline","FVC_postBD_L_Baseline","FEV1_PCT_reversibility_postBD","FEV1_FVC_ratio","ACQ_baseline_score_mean","Blood_Eos_baseline_x10_9_cells_per_L_zeroreplaced","FeNO_baseline_ppb","Total_IgE")]
colnames(data_imputated_no_systematically_missing)[-c(1:2)] <- paste0(colnames(data_imputated_no_systematically_missing)[-c(1:2)], "_imputated_no_systematically_missing")

#combining the datasets
merged_data_imputated <- merge(data_imputated_all, data_imputated_no_systematically_missing, 
                               by = c("Sequential_number", ".imp"), 
                               all = TRUE)

All_data <- merge(data_original, merged_data_imputated, 
                  by = c("Sequential_number"), 
                  all = TRUE)
#======================================================================================================================================
#======================================================================================================================================
#======================================================================================================================================
#======================================================================================================================================
#PART A : CREATION of TABLE 1  

##Selecting the data_original which contain the value without any imputation
data_original_table<-All_data

###Labeling the differents variable with a clear name for table 1 and their respective units
####Age
label(data_original_table$Age) <- "Age"
####Sex
data_original_table$Gender_0Female_1Male <- factor(data_original_table$Gender_0Female_1Male, levels=c(0,1), labels=c("Female", "Male"))
label(data_original_table$Gender_0Female_1Male) <- "Sex, n(%)"
####Ethnicity
data_original_table$Ethnicity <- factor(data_original_table$Ethnicity, levels=c("American_Indian_or_Alaska_Native","Asian","Black_or_African_American","Maori","Multiple","Native_Hawaiian_or_other_Pacific_Islander","Other","White"))
label(data_original_table$Ethnicity) <- "Ethnicity, n(%)"
####Region
data_original_table$Region<-factor(data_original$Region,levels=c("Asia","Europe","North_America","Oceania","South_Africa","South_America"))
data_original_table$Region <- factor(data_original_table$Region, levels=c("Asia","Europe","North_America","Oceania","South_Africa","South_America"), labels=c("Asia","Europe","North_America","Oceania","South_Africa","South_America"))
label(data_original_table$Region) <- "Region, n(%)"
####BMI
label(data_original_table$BMI) <- "Body Mass Index"
units(data_original_table$BMI) <- "kg/m2"
####Treatment step
label(data_original_table$Treatment_step) <- "Treatment step, n(%)"
####Blood eosinophils (BEC)
label(data_original_table$Blood_Eos_baseline_x10_9_cells_per_L_zeroreplaced) <- "Blood eosinophils"
units(data_original_table$Blood_Eos_baseline_x10_9_cells_per_L_zeroreplaced) <- "x10^9 cells/L"
####FENO
label(data_original_table$FeNO_baseline_ppb) <- "FeNO"
units(data_original_table$FeNO_baseline_ppb) <- "ppb"
####IgE
label(data_original_table$Total_IgE) <- "Total IgE"
units(data_original_table$Total_IgE) <- "ng/mL"
####FEV1
label(data_original_table$FEV1_preBD_PCT_Baseline) <- "FEV1"
units(data_original_table$FEV1_preBD_PCT_Baseline) <- "% of predicted"
####FEV1/FVC
label(data_original_table$FEV1_FVC_ratio) <- "FEV1/FVC"
####Previous ICU or intubation
data_original_table$Previous_ICU_or_intubation_0no_1yes <- factor(data_original_table$Previous_ICU_or_intubation_0no_1yes, levels=c(1,0), labels=c("Yes", "No"))
label(data_original_table$Previous_ICU_or_intubation_0no_1yes) <- "Previous ICU or intubation, n(%)"
####Previous ICU
data_original_table$Previous_ICU_0no_1yes_9999notknown <- factor(data_original_table$Previous_ICU_0no_1yes_9999notknown, levels=c(1,0), labels=c("Yes", "No"))
label(data_original_table$Previous_ICU_0no_1yes_9999notknown) <- "Previous ICU, n(%)"
####Previous intubation
data_original_table$Previous_Intubation_0no_1yes_9999notknown <- factor(data_original_table$Previous_Intubation_0no_1yes_9999notknown, levels=c(1,0), labels=c("Yes", "No"))
label(data_original_table$Previous_Intubation_0no_1yes_9999notknown) <- "Previous intubation, n(%)"
####Atopy history
data_original_table$Atopy_history_0no_1yes_9999notknown <- factor(data_original_table$Atopy_history_0no_1yes_9999notknown, levels=c(1,0), labels=c("Yes", "No"))
label(data_original_table$Atopy_history_0no_1yes_9999notknown) <- "Atopy history, n(%)"
####Allergy testing positive
data_original_table$Airborne_allergen_sensitisation_on_testing_0no_1yes_9999notknown <- factor(data_original_table$Airborne_allergen_sensitisation_on_testing_0no_1yes_9999notknown, levels=c(1,0), labels=c("Yes", "No"))
label(data_original_table$Airborne_allergen_sensitisation_on_testing_0no_1yes_9999notknown) <- "Allergy testing positive, n(%)"
####Eczema
data_original_table$Eczema_0no_1yes_9999notknown <- factor(data_original_table$Eczema_0no_1yes_9999notknown, levels=c(1,0), labels=c("Yes", "No"))
label(data_original_table$Eczema_0no_1yes_9999notknown) <- "Eczema, n(%)"
####Allergic rhinitis
data_original_table$AllergicRhinitis__0no_1yes_9999notknown <- factor(data_original_table$AllergicRhinitis__0no_1yes_9999notknown, levels=c(1,0), labels=c("Yes", "No"))
label(data_original_table$AllergicRhinitis__0no_1yes_9999notknown) <- "Allergic rhinitis, n(%)"
####Chronic rhinosinusitis
data_original_table$Chronic_Rhinosinusitis_0no_1yes_9999notknown <- factor(data_original_table$Chronic_Rhinosinusitis_0no_1yes_9999notknown, levels=c(1,0), labels=c("Yes", "No"))
label(data_original_table$Chronic_Rhinosinusitis_0no_1yes_9999notknown) <- "Chronic rhinosinusitis, n(%)"
####Nasal polyposis
data_original_table$Nasal_polyposis_0no_1yes_9999notknown <- factor(data_original_table$Nasal_polyposis_0no_1yes_9999notknown, levels=c(1,0), labels=c("Yes", "No"))
label(data_original_table$Nasal_polyposis_0no_1yes_9999notknown) <- "Nasal polyposis, n(%)"
####Previous nasal polypectomy
data_original_table$Previous_nasal_polypectomy_0no_1yes_9999notknown <- factor(data_original_table$Previous_nasal_polypectomy_0no_1yes_9999notknown, levels=c(1,0), labels=c("Yes", "No"))
label(data_original_table$Previous_nasal_polypectomy_0no_1yes_9999notknown) <- "Previous nasal polypectomy, n(%)"
####ACQ-5
label(data_original_table$ACQ_baseline_score_mean) <- "ACQ-5"
####Psychiatric disease
data_original_table$Psychiatric_disease_0no_1yes_9999notknown <- factor(data_original_table$Psychiatric_disease_0no_1yes_9999notknown, levels=c(1,0), labels=c("Yes", "No"))
label(data_original_table$Psychiatric_disease_0no_1yes_9999notknown) <- "Psychiatric disease, n(%)"
####Smoking history
data_original_table$Smoking_0never_1ex_2current <- factor(data_original_table$Smoking_0never_1ex_2current, levels=c(0,1,2), labels=c("Never smoked","Ex-smoker", "Current smoker"))
label(data_original_table$Smoking_0never_1ex_2current) <- "Smoking history, n(%)"
####On ICS
data_original_table$Any_ICS_prescribed_0no_1yes <- factor(data_original$Any_ICS_prescribed_0no_1yes, levels=c(1,0), labels=c("Yes", "No"))
label(data_original_table$Any_ICS_prescribed_0no_1yes) <- "On ICS, n(%)"
####ICS Dose
data_original_table$ICS_DOSE_CLASS <- factor(data_original_table$ICS_DOSE_CLASS, levels=c("0","Low","Medium","High"))
label(data_original_table$ICS_DOSE_CLASS) <- "ICS Dose, n(%)"
####On SABA
data_original_table$SABA_prescribed__0no_1yes <- factor(data_original_table$SABA_prescribed__0no_1yes, levels=c(1,0), labels=c("Yes", "No"))
label(data_original_table$SABA_prescribed__0no_1yes) <- "On SABA, n(%)"
####On SABA actuation
label(data_original_table$SABA_actuations_per_day_average_PreTrial) <- "SABA actuations per day pre trial"
label(data_original_table$SABA_actuations_per_day_average_InTrial) <- "SABA actuations per day in trial"
####On mOCS
data_original_table$maintenance_OCS_prescribed__0no_1yes <- factor(data_original_table$maintenance_OCS_prescribed__0no_1yes, levels=c(1,0), labels=c("Yes", "No"))
label(data_original_table$maintenance_OCS_prescribed__0no_1yes) <- "On mOCS, n(%)"
####On intranasal ICS
data_original_table$Intranasal_seroid_prescribed__0no_1yes <- factor(data_original_table$Intranasal_seroid_prescribed__0no_1yes, levels=c(1,0), labels=c("Yes", "No"))
label(data_original_table$Intranasal_seroid_prescribed__0no_1yes) <- "On intranasal ICS, n(%)"
####On LABA
data_original_table$LABA_prescribed_0no_1yes <- factor(data_original_table$LABA_prescribed_0no_1yes, levels=c(1,0), labels=c("Yes", "No"))
label(data_original_table$LABA_prescribed_0no_1yes) <- "On LABA, n(%)"
####On Montelukast
data_original_table$Montelukast_prescribed__0no_1yes <- factor(data_original_table$Montelukast_prescribed__0no_1yes, levels=c(1,0), labels=c("Yes", "No"))
label(data_original_table$Montelukast_prescribed__0no_1yes) <- "On Montelukast, n(%)"
####On LAMA
data_original_table$LAMA_prescribed__0no_1yes <- factor(data_original_table$LAMA_prescribed__0no_1yes, levels=c(1,0), labels=c("Yes", "No"))
label(data_original_table$LAMA_prescribed__0no_1yes) <- "On LAMA, n(%)"
####Adherence
label(data_original_table$Adherence_PreTrial_quantity) <- "Adherence pre-trial"
label(data_original_table$Adherence_InTrial_quantity) <- "Adherence in trial"
####Attack history: severe exacerbation or hospitalisation in past 12 months
data_original_table$Any_attack_or_hospitalization_previous_12_months <- factor(data_original_table$Any_attack_or_hospitalization_previous_12_months, levels=c(1,0), labels=c("Yes", "No"))
label(data_original_table$Any_attack_or_hospitalization_previous_12_months) <- "Attack history: severe exacerbation or hospitalisation in past 12 months, n(%)"
####Attack history: Number of severe exacerbations in past 12 months
label(data_original_table$Number_severe_attack_previous_12m) <- "Attack history: Number of severe exacerbations in past 12 months, n(%)"
####Attack history: Number of hospitalisation in past 12 months
label(data_original_table$Number_hospitalisations_for_asthma_previous_12_months) <- "Attack history: Number of hospitalisation in past 12 months"
####Follow-up duration (days)
label(data_original_table$Follow_up_duration_days_nozero) <- "Follow-up duration (days)"

##Identify the data which the only available data is in categories (for age and BMI)
data_original_table<- data_original_table %>% 
  mutate(Age_format = case_when(
    Age_cat=="NA" ~ NA,
    !is.na(Age) ~ "Continuous",
    TRUE ~ "In categories"))
data_original_table$Age_format <- factor(data_original_table$Age_format, levels=c("Continuous","In categories"))

data_original_table<- data_original_table %>% 
  mutate(BMI_format = case_when(
    BMI_cat=="NA" ~ NA,
    !is.na(BMI) ~ "Continuous",
    TRUE ~ "In categories"))
data_original_table$BMI_format <- factor(data_original_table$BMI_format, levels=c("Continuous","In categories"))

##Create the groups for the data analyzed by group (FEV1, ACQ-5, In trial severe exacerbations)
###Group of FEV1
data_original_table$FEV1_PCT_reversibility_postBD_by_group<-cut(data_original_table$FEV1_reversibility_percent_postBD_real,breaks = c(-1000,12,1000),labels=c("<12%","⩾12%"))
label(data_original_table$FEV1_PCT_reversibility_postBD_by_group) <- "FEV1 reversibility (by group)"
###Group of ACQ-5
data_original_table$ACQ_baseline_score_mean_by_group<-cut(data_original_table$ACQ_baseline_score_mean,breaks = c(-1000,1.5,1000),labels=c("<1.5","⩾1.5%"))
label(data_original_table$ACQ_baseline_score_mean_by_group) <- "ACQ-5 (by group)"

###Group of In trial severe exacerbations
data_original_table$Exacerbations_during_follow_up_by_group<-cut(data_original_table$Number_severe_asthma_attacks_during_followup,breaks = c(-1000,0.9,1000),labels=c("0","⩾1"))
label(data_original_table$Exacerbations_during_follow_up_by_group) <- "In trial severe exacerbations, n(%)"

#CREATING of CRSwNP
data_original_table<- data_original_table %>% 
  mutate(CRSwNP=case_when(
    #Identifying as "Yes" for patients with NP
    Nasal_polyposis_0no_1yes_9999notknown=="Yes"~ "Yes",
    #Identifying as "Yes" for patients with polypectomy history
    Previous_nasal_polypectomy_0no_1yes_9999notknown =="Yes"~ "Yes",
    #Identifying as "No" for patients without NP
    Nasal_polyposis_0no_1yes_9999notknown=="No" ~ "No",
    #Identifying as NA for patients that NP was not assessed
    is.na(Nasal_polyposis_0no_1yes_9999notknown) ~ NA,
    TRUE ~ NA
  ))
data_original_table$CRSwNP <- factor(data_original_table$CRSwNP, levels=c("Yes","No"), labels=c("Yes","No"))

##CRSsNP (No CRSwNP + No history of nasal polypectomy + CRS=="Yes")
data_original_table<- data_original_table %>% 
  mutate(CRSsNP=case_when(
    #Identifying as NA for patients that nasal polyposis was not assessed
    is.na(CRSwNP)~ NA,
    #Identifying as NA for patients that Chronic_Rhinosinusitis was not assessed
    is.na(Chronic_Rhinosinusitis_0no_1yes_9999notknown) ~ NA,
    #Identifying as "Yes" for patients with CRSwNP
    CRSwNP=="Yes"~ "No",
    #Identifying as "No" for patients without Chronic rhinosinusitis
    Chronic_Rhinosinusitis_0no_1yes_9999notknown=="No" ~ "No",
    #Identifying as "Yes" for patients with Chronic rhinosinusitis
    Chronic_Rhinosinusitis_0no_1yes_9999notknown=="Yes" ~ "Yes",
    TRUE ~ NA
  ))
data_original_table$CRSsNP <- factor(data_original_table$CRSsNP, levels=c("Yes","No"), labels=c("Yes","No"))


# Create function for continuous and categorical variables
my.render.cont <- function(x) {
  with(stats.apply.rounding(stats.default(x, ), digits = 3), c("", "Mean (SD)"=sprintf("%s (&plusmn; %s)", MEAN, SD), "Median (IQR)"=sprintf(paste("%s (%s - %s)"), MEDIAN, Q1, Q3),"Geo. mean (GSD)"=sprintf("%s (&plusmn; %s)", GMEAN, GSD),"Geo. mean (IQR)"=sprintf(paste("%s (%s - %s)"), GMEAN, Q1, Q3), "Range"=sprintf("%s - %s", MIN, MAX)))}

my.render.cat <- function(x) {
  c("", sapply(stats.default(x), function(y) with(y, sprintf("%d (%0.0f%%)", FREQ, PCT))))}
colnames(data_original_table)
# Create the tables 1 by trial
Table1_by_trial <- table1(~ Age+ Age_format + Gender_0Female_1Male +BMI+BMI_imputated+BMI_imputated_no_systematically_missing+BMI_format +Smoking_0never_1ex_2current+ Ethnicity +Region +Atopy_history_0no_1yes_9999notknown+Airborne_allergen_sensitisation_on_testing_0no_1yes_9999notknown+Eczema_0no_1yes_9999notknown+AllergicRhinitis__0no_1yes_9999notknown+Chronic_Rhinosinusitis_0no_1yes_9999notknown+Nasal_polyposis_0no_1yes_9999notknown+Previous_nasal_polypectomy_0no_1yes_9999notknown+CRSsNP+CRSwNP+Psychiatric_disease_0no_1yes_9999notknown+Any_ICS_prescribed_0no_1yes+ICS_DOSE_CLASS+SABA_prescribed__0no_1yes+SABA_actuations_per_day_average_PreTrial+SABA_actuations_per_day_average_InTrial+maintenance_OCS_prescribed__0no_1yes+Intranasal_seroid_prescribed__0no_1yes+LABA_prescribed_0no_1yes+LAMA_prescribed__0no_1yes+Montelukast_prescribed__0no_1yes+Adherence_PreTrial_quantity+Adherence_InTrial_quantity_real+ Treatment_step+ACQ_baseline_score_mean+ACQ_baseline_score_mean_by_group+Any_attack_or_hospitalization_previous_12_months+Number_severe_attack_previous_12m+Number_hospitalisations_for_asthma_previous_12_months+Previous_ICU_or_intubation_0no_1yes+Previous_ICU_0no_1yes_9999notknown+Previous_Intubation_0no_1yes_9999notknown+FEV1_preBD_PCT_Baseline+FEV1_FVC_ratio+FEV1_reversibility_percent_postBD_real+FEV1_PCT_reversibility_postBD_by_group+Blood_Eos_baseline_x10_9_cells_per_L_zeroreplaced+FeNO_baseline_ppb+Total_IgE+Total_IgE_imputated+Total_IgE_imputated_no_systematically_missing+Follow_up_duration_days_nozero+Exacerbations_during_follow_up_by_group  # add the variables you want
                          | Enrolled_Trial_name, # the | means  "by"
                          overall=c(left="Total"), # add overall= if you want the total number to be included
                          data=subset(data_original_table,.imp==1),
                          render.continuous=my.render.cont, 
                          render.categorical=my.render.cat)

# Other information for required Table 1:follow up duration and number asthma attack total and by study, 
## Total follow-up and number of severe asthma attack
table_total <- data.frame(c(sum(data_original_table$Follow_up_duration_years_nozero, na.rm=TRUE),sum(data_original_table$Number_severe_asthma_attacks_during_followup, na.rm=TRUE)))
rownames(table_total)<-c("Follow up duration (year)","Nb of asthma attack during follow-up")
colnames(table_total)<-"Total"

##Follow-up duration in year
sum(data_original$Follow_up_duration_years_nozero, na.rm=TRUE)
table_sum_follow_up<- aggregate(data_original_table$Follow_up_duration_years_nozero, by=list(Category=data_original_table$Enrolled_Trial_name), FUN=sum)
table_sum_follow_up<- t(table_sum_follow_up)
colnames(table_sum_follow_up)<-table_sum_follow_up[1,]
table_sum_follow_up<-table_sum_follow_up[2,]

##Number of severe asthma attack
table_sum_asthma_attack<- aggregate(data_original_table$Number_severe_asthma_attacks_during_followup, by=list(Category=data_original_table$Enrolled_Trial_name), FUN=sum)
table_sum_asthma_attack<- t(table_sum_asthma_attack)
colnames(table_sum_asthma_attack)<-table_sum_asthma_attack[1,]
table_sum_asthma_attack<-table_sum_asthma_attack[2,]
##Table with the total information
table_sum_follow_up_and_asthma_attack <- rbind(table_sum_follow_up,table_sum_asthma_attack)
rownames(table_sum_follow_up_and_asthma_attack)<- c("Follow up duration (year)","Nb of asthma attack during follow-up")
table_sum_follow_up_and_asthma_attack <- cbind(table_total,table_sum_follow_up_and_asthma_attack)
table_sum_follow_up_and_asthma_attack
#Export the table for follow-up duration and asthma attack sum
write_xlsx(table_sum_follow_up_and_asthma_attack,"table_sum_follow_up_and_attack.xlsx")
#======================================================================================================================================
#======================================================================================================================================
#======================================================================================================================================
#======================================================================================================================================
#PART C = PREPARING THE IMPUTATED DATASET (identification of variable, calculation of variables and creation of category)
## Identify the categorical data
Data_Oracle<-All_data %>% 
  #Gender
  mutate(Gender_0Female_1Male= case_when(Gender_0Female_1Male ==0 ~ "Female", Gender_0Female_1Male ==1 ~ "Male",TRUE ~ NA)) %>% 
  mutate(Gender_0Female_1Male_imputated= case_when(Gender_0Female_1Male_imputated ==0 ~ "Female", Gender_0Female_1Male_imputated ==1 ~ "Male",TRUE ~ NA)) %>% 
  mutate(Gender_0Female_1Male_imputated_no_systematically_missing= case_when(Gender_0Female_1Male_imputated_no_systematically_missing ==0 ~ "Female", Gender_0Female_1Male_imputated_no_systematically_missing ==1 ~ "Male",TRUE ~ NA)) %>% 
  #Smoking
  mutate(Smoking_0never_1ex_2current= case_when(Smoking_0never_1ex_2current ==0 ~ "Never", Smoking_0never_1ex_2current ==1 ~ "Yes (current or ex)",Smoking_0never_1ex_2current ==2 ~ "Yes (current or ex)",TRUE ~ NA)) %>% 
  mutate(Smoking_0never_1ex_2current_imputated= case_when(Smoking_0never_1ex_2current_imputated ==0 ~ "Never", Smoking_0never_1ex_2current_imputated ==1 ~ "Yes (current or ex)",Smoking_0never_1ex_2current_imputated ==2 ~ "Yes (current or ex)",TRUE ~ NA)) %>% 
  mutate(Smoking_0never_1ex_2current_imputated_no_systematically_missing= case_when(Smoking_0never_1ex_2current_imputated_no_systematically_missing ==0 ~ "Never", Smoking_0never_1ex_2current_imputated_no_systematically_missing ==1 ~ "Yes (current or ex)",Smoking_0never_1ex_2current_imputated_no_systematically_missing ==2 ~ "Yes (current or ex)",TRUE ~ NA)) %>% 
  #Atopy
  mutate(Atopy_history_0no_1yes_9999notknown= case_when(Atopy_history_0no_1yes_9999notknown ==0 ~ "No", Atopy_history_0no_1yes_9999notknown ==1 ~ "Yes",TRUE ~ NA)) %>%
  mutate(Atopy_history_0no_1yes_9999notknown_imputated= case_when(Atopy_history_0no_1yes_9999notknown_imputated ==0 ~ "No", Atopy_history_0no_1yes_9999notknown_imputated ==1 ~ "Yes",TRUE ~ NA)) %>%
  mutate(Atopy_history_0no_1yes_9999notknown_imputated_no_systematically_missing= case_when(Atopy_history_0no_1yes_9999notknown_imputated_no_systematically_missing ==0 ~ "No", Atopy_history_0no_1yes_9999notknown_imputated_no_systematically_missing ==1 ~ "Yes",TRUE ~ NA)) %>%
  #Airborne_allergen_sensitisation
  mutate(Airborne_allergen_sensitisation_on_testing_0no_1yes_9999notknown= case_when(Airborne_allergen_sensitisation_on_testing_0no_1yes_9999notknown ==0 ~ "No", Airborne_allergen_sensitisation_on_testing_0no_1yes_9999notknown ==1 ~ "Yes",TRUE ~ NA)) %>% 
  mutate(Airborne_allergen_sensitisation_on_testing_0no_1yes_9999notknown_imputated= case_when(Airborne_allergen_sensitisation_on_testing_0no_1yes_9999notknown_imputated ==0 ~ "No", Airborne_allergen_sensitisation_on_testing_0no_1yes_9999notknown_imputated ==1 ~ "Yes",TRUE ~ NA)) %>% 
  mutate(Airborne_allergen_sensitisation_on_testing_0no_1yes_9999notknown_imputated_no_systematically_missing= case_when(Airborne_allergen_sensitisation_on_testing_0no_1yes_9999notknown_imputated_no_systematically_missing ==0 ~ "No", Airborne_allergen_sensitisation_on_testing_0no_1yes_9999notknown_imputated_no_systematically_missing ==1 ~ "Yes",TRUE ~ NA)) %>% 
  #Eczema
  mutate(Eczema_0no_1yes_9999notknown= case_when(Eczema_0no_1yes_9999notknown ==0 ~ "No", Eczema_0no_1yes_9999notknown ==1 ~ "Yes",TRUE ~ NA)) %>%
  mutate(Eczema_0no_1yes_9999notknown_imputated= case_when(Eczema_0no_1yes_9999notknown_imputated ==0 ~ "No", Eczema_0no_1yes_9999notknown_imputated ==1 ~ "Yes",TRUE ~ NA)) %>%
  mutate(Eczema_0no_1yes_9999notknown_imputated_no_systematically_missing= case_when(Eczema_0no_1yes_9999notknown_imputated_no_systematically_missing ==0 ~ "No", Eczema_0no_1yes_9999notknown_imputated_no_systematically_missing ==1 ~ "Yes",TRUE ~ NA)) %>%
  #Allergic rhinitis
  mutate(AllergicRhinitis__0no_1yes_9999notknown= case_when(AllergicRhinitis__0no_1yes_9999notknown ==0 ~ "No", AllergicRhinitis__0no_1yes_9999notknown ==1 ~ "Yes",TRUE ~ NA)) %>% 
  mutate(AllergicRhinitis__0no_1yes_9999notknown_imputated= case_when(AllergicRhinitis__0no_1yes_9999notknown_imputated ==0 ~ "No", AllergicRhinitis__0no_1yes_9999notknown_imputated ==1 ~ "Yes",TRUE ~ NA)) %>% 
  mutate(AllergicRhinitis__0no_1yes_9999notknown_imputated_no_systematically_missing= case_when(AllergicRhinitis__0no_1yes_9999notknown_imputated_no_systematically_missing ==0 ~ "No", AllergicRhinitis__0no_1yes_9999notknown_imputated_no_systematically_missing ==1 ~ "Yes",TRUE ~ NA)) %>% 
  #Chronic rhinosinusitis
  mutate(Chronic_Rhinosinusitis_0no_1yes_9999notknown= case_when(Chronic_Rhinosinusitis_0no_1yes_9999notknown ==0 ~ "No", Chronic_Rhinosinusitis_0no_1yes_9999notknown ==1 ~ "Yes",TRUE ~ NA)) %>% 
  mutate(Chronic_Rhinosinusitis_0no_1yes_9999notknown_imputated= case_when(Chronic_Rhinosinusitis_0no_1yes_9999notknown_imputated ==0 ~ "No", Chronic_Rhinosinusitis_0no_1yes_9999notknown_imputated ==1 ~ "Yes",TRUE ~ NA)) %>% 
  mutate(Chronic_Rhinosinusitis_0no_1yes_9999notknown_imputated_no_systematically_missing= case_when(Chronic_Rhinosinusitis_0no_1yes_9999notknown_imputated_no_systematically_missing ==0 ~ "No", Chronic_Rhinosinusitis_0no_1yes_9999notknown_imputated_no_systematically_missing ==1 ~ "Yes",TRUE ~ NA)) %>% 
  #Nasal polyposis
  mutate(Nasal_polyposis_0no_1yes_9999notknown= case_when(Nasal_polyposis_0no_1yes_9999notknown ==0 ~ "No", Nasal_polyposis_0no_1yes_9999notknown ==1 ~ "Yes",TRUE ~ NA)) %>% 
  mutate(Nasal_polyposis_0no_1yes_9999notknown_imputated= case_when(Nasal_polyposis_0no_1yes_9999notknown_imputated ==0 ~ "No", Nasal_polyposis_0no_1yes_9999notknown_imputated ==1 ~ "Yes",TRUE ~ NA)) %>% 
  mutate(Nasal_polyposis_0no_1yes_9999notknown_imputated_no_systematically_missing= case_when(Nasal_polyposis_0no_1yes_9999notknown_imputated_no_systematically_missing ==0 ~ "No", Nasal_polyposis_0no_1yes_9999notknown_imputated_no_systematically_missing ==1 ~ "Yes",TRUE ~ NA)) 


colnames(Data_Oracle)[which( colnames(Data_Oracle)=="Gender_0Female_1Male" )]<- "Gender"
Data_Oracle$Gender<-as.factor(Data_Oracle$Gender)
colnames(Data_Oracle)[which( colnames(Data_Oracle)=="Gender_0Female_1Male_imputated" )]<- "Gender_imputated"
Data_Oracle$Gender_imputated<-as.factor(Data_Oracle$Gender_imputated)
colnames(Data_Oracle)[which( colnames(Data_Oracle)=="Gender_0Female_1Male_imputated_no_systematically_missing" )]<- "Gender_imputated_no_systematically_missing"
Data_Oracle$Gender_imputated_no_systematically_missing<-as.factor(Data_Oracle$Gender_imputated_no_systematically_missing)

colnames(Data_Oracle)[which( colnames(Data_Oracle)=="Smoking_0never_1ex_2current" )]<- "Smoking_Statut"
Data_Oracle$Smoking_Statut<-as.factor(Data_Oracle$Smoking_Statut)
colnames(Data_Oracle)[which( colnames(Data_Oracle)=="Smoking_0never_1ex_2current_imputated" )]<- "Smoking_Statut_imputated"
Data_Oracle$Smoking_Statut_imputated<-as.factor(Data_Oracle$Smoking_Statut_imputated)
colnames(Data_Oracle)[which( colnames(Data_Oracle)=="Smoking_0never_1ex_2current_imputated_no_systematically_missing" )]<- "Smoking_Statut_imputated_no_systematically_missing"
Data_Oracle$Smoking_Statut_imputated_no_systematically_missing<-as.factor(Data_Oracle$Smoking_Statut_imputated_no_systematically_missing)

colnames(Data_Oracle)[which( colnames(Data_Oracle)=="Atopy_history_0no_1yes_9999notknown" )]<- "Atopy_history"
Data_Oracle$Atopy_history<-as.factor(Data_Oracle$Atopy_history)
colnames(Data_Oracle)[which( colnames(Data_Oracle)=="Atopy_history_0no_1yes_9999notknown_imputated" )]<- "Atopy_history_imputated"
Data_Oracle$Atopy_history_imputated<-as.factor(Data_Oracle$Atopy_history_imputated)
colnames(Data_Oracle)[which( colnames(Data_Oracle)=="Atopy_history_0no_1yes_9999notknown_imputated_no_systematically_missing" )]<- "Atopy_history_imputated_no_systematically_missing"
Data_Oracle$Atopy_history_imputated_no_systematically_missing<-as.factor(Data_Oracle$Atopy_history_imputated_no_systematically_missing)

colnames(Data_Oracle)[which( colnames(Data_Oracle)=="Airborne_allergen_sensitisation_on_testing_0no_1yes_9999notknown" )]<- "Airborne_allergen_sensibilisation"
Data_Oracle$Airborne_allergen_sensibilisation<-as.factor(Data_Oracle$Airborne_allergen_sensibilisation)
colnames(Data_Oracle)[which( colnames(Data_Oracle)=="Airborne_allergen_sensitisation_on_testing_0no_1yes_9999notknown_imputated" )]<- "Airborne_allergen_sensibilisation_imputated"
Data_Oracle$Airborne_allergen_sensibilisation_imputated<-as.factor(Data_Oracle$Airborne_allergen_sensibilisation_imputated)
colnames(Data_Oracle)[which( colnames(Data_Oracle)=="Airborne_allergen_sensitisation_on_testing_0no_1yes_9999notknown_imputated_no_systematically_missing" )]<- "Airborne_allergen_sensibilisation_imputated_no_systematically_missing"
Data_Oracle$Airborne_allergen_sensibilisation_imputated_no_systematically_missing<-as.factor(Data_Oracle$Airborne_allergen_sensibilisation_imputated_no_systematically_missing)

colnames(Data_Oracle)[which( colnames(Data_Oracle)=="Eczema_0no_1yes_9999notknown" )]<- "Eczema"
Data_Oracle$Eczema<-as.factor(Data_Oracle$Eczema)
colnames(Data_Oracle)[which( colnames(Data_Oracle)=="Eczema_0no_1yes_9999notknown_imputated" )]<- "Eczema_imputated"
Data_Oracle$Eczema_imputated<-as.factor(Data_Oracle$Eczema_imputated)
colnames(Data_Oracle)[which( colnames(Data_Oracle)=="Eczema_0no_1yes_9999notknown_imputated_no_systematically_missing" )]<- "Eczema_imputated_no_systematically_missing"
Data_Oracle$Eczema_imputated_no_systematically_missing<-as.factor(Data_Oracle$Eczema_imputated_no_systematically_missing)

colnames(Data_Oracle)[which(colnames(Data_Oracle)=="AllergicRhinitis__0no_1yes_9999notknown" )]<- "Allergic_rhinitis"
Data_Oracle$Allergic_rhinitis<-as.factor(Data_Oracle$Allergic_rhinitis)
colnames(Data_Oracle)[which( colnames(Data_Oracle)=="AllergicRhinitis__0no_1yes_9999notknown_imputated" )]<- "Allergic_rhinitis_imputated"
Data_Oracle$Allergic_rhinitis_imputated<-as.factor(Data_Oracle$Allergic_rhinitis_imputated)
colnames(Data_Oracle)[which( colnames(Data_Oracle)=="AllergicRhinitis__0no_1yes_9999notknown_imputated_no_systematically_missing" )]<- "Allergic_rhinitis_imputated_no_systematically_missing"
Data_Oracle$Allergic_rhinitis_imputated_no_systematically_missing<-as.factor(Data_Oracle$Allergic_rhinitis_imputated_no_systematically_missing)

colnames(Data_Oracle)[which( colnames(Data_Oracle)=="Chronic_Rhinosinusitis_0no_1yes_9999notknown" )]<- "Chronic_rhinosinusitis"
Data_Oracle$Chronic_rhinosinusitis<-as.factor(Data_Oracle$Chronic_rhinosinusitis)
colnames(Data_Oracle)[which( colnames(Data_Oracle)=="Chronic_Rhinosinusitis_0no_1yes_9999notknown_imputated" )]<- "Chronic_rhinosinusitis_imputated"
Data_Oracle$Chronic_rhinosinusitis_imputated<-as.factor(Data_Oracle$Chronic_rhinosinusitis_imputated)
colnames(Data_Oracle)[which( colnames(Data_Oracle)=="Chronic_Rhinosinusitis_0no_1yes_9999notknown_imputated_no_systematically_missing" )]<- "Chronic_rhinosinusitis_imputated_no_systematically_missing"
Data_Oracle$Chronic_rhinosinusitis_imputated_no_systematically_missing<-as.factor(Data_Oracle$Chronic_rhinosinusitis_imputated_no_systematically_missing)

colnames(Data_Oracle)[which( colnames(Data_Oracle)=="Nasal_polyposis_0no_1yes_9999notknown" )]<- "Nasal_polyposis"
Data_Oracle$Nasal_polyposis<-as.factor(Data_Oracle$Nasal_polyposis)
colnames(Data_Oracle)[which( colnames(Data_Oracle)=="Nasal_polyposis_0no_1yes_9999notknown_imputated" )]<- "Nasal_polyposis_imputated"
Data_Oracle$Nasal_polyposis_imputated<-as.factor(Data_Oracle$Nasal_polyposis_imputated)
colnames(Data_Oracle)[which( colnames(Data_Oracle)=="Nasal_polyposis_0no_1yes_9999notknown_imputated_no_systematically_missing" )]<- "Nasal_polyposis_imputated_no_systematically_missing"
Data_Oracle$Nasal_polyposis_imputated_no_systematically_missing<-as.factor(Data_Oracle$Nasal_polyposis_imputated_no_systematically_missing)

## Modify the name of columns for clear names
Data_Oracle<-Data_Oracle %>% 
  mutate(Eosinophils_Log=log10(Blood_Eos_baseline_x10_9_cells_per_L_zeroreplaced))
colnames(Data_Oracle)[which( colnames(Data_Oracle)=="Blood_Eos_baseline_x10_9_cells_per_L_zeroreplaced_imputated" )]<- "Eosinophils_Log_imputated"
colnames(Data_Oracle)[which( colnames(Data_Oracle)=="Blood_Eos_baseline_x10_9_cells_per_L_zeroreplaced_imputated_no_systematically_missing" )]<- "Eosinophils_Log_imputated_no_systematically_missing"

Data_Oracle<-Data_Oracle %>% 
  mutate(FeNO_Log=log10(FeNO_baseline_ppb))
colnames(Data_Oracle)[which( colnames(Data_Oracle)=="FeNO_baseline_ppb_imputated" )]<- "FeNO_Log_imputated"
colnames(Data_Oracle)[which( colnames(Data_Oracle)=="FeNO_baseline_ppb_imputated_no_systematically_missing" )]<- "FeNO_Log_imputated_no_systematically_missing"

Data_Oracle<-Data_Oracle %>% 
  mutate(IgE_Log=log10(Total_IgE))
colnames(Data_Oracle)[which( colnames(Data_Oracle)=="Total_IgE_imputated")]<- "IgE_Log_imputated"
colnames(Data_Oracle)[which( colnames(Data_Oracle)=="Total_IgE_imputated_no_systematically_missing")]<- "IgE_Log_imputated_no_systematically_missing"

colnames(Data_Oracle)[which( colnames(Data_Oracle)=="Number_severe_attack_previous_12m_con"  )]<- "Attack_12mo_Nb"
colnames(Data_Oracle)[which( colnames(Data_Oracle)=="Number_severe_attack_previous_12m_con_imputated"  )]<- "Attack_12mo_Nb_imputated"
colnames(Data_Oracle)[which( colnames(Data_Oracle)=="Number_severe_attack_previous_12m_con_imputated_no_systematically_missing"  )]<- "Attack_12mo_Nb_imputated_no_systematically_missing"

colnames(Data_Oracle)[which( colnames(Data_Oracle)=="Number_hospitalisations_for_asthma_previous_12_months_con"  )]<- "Hospitalisations_12mo_Nb"
colnames(Data_Oracle)[which( colnames(Data_Oracle)=="Number_hospitalisations_for_asthma_previous_12_months_con_imputated"  )]<- "Hospitalisations_12mo_Nb_imputated"
colnames(Data_Oracle)[which( colnames(Data_Oracle)=="Number_hospitalisations_for_asthma_previous_12_months_con_imputated_no_systematically_missing"  )]<- "Hospitalisations_12mo_Nb_imputated_no_systematically_missing"
#======================================================================================================================================
#Calculation of the continuous variable 
##Calculation of predicted spirometric parameters according to %FEV1 or %FVC when the FEV1_predicted_L was not given
Data_Oracle<-Data_Oracle%>% 
  mutate(FEV1_predicted_L= case_when(
    is.na(FEV1_predicted_L) & !is.na(FEV1_preBD_L_Baseline) & !is.na(FEV1_preBD_PCT_Baseline) ~ (100*FEV1_preBD_L_Baseline)/FEV1_preBD_PCT_Baseline,
    is.na(FEV1_predicted_L) & !is.na(FEV1_postBD_L_Baseline) & !is.na(FEV1_postBD_PCT_Baseline) ~ (100*FEV1_postBD_L_Baseline)/FEV1_postBD_PCT_Baseline,
    TRUE ~ FEV1_predicted_L
  )) %>% 
  mutate(FVC_predicted_L= case_when(
    is.na(FVC_predicted_L) & !is.na(FVC_preBD_L_Baseline) & !is.na(FVC_preBD_PCT_Baseline) ~ (100*FVC_preBD_L_Baseline)/FVC_preBD_PCT_Baseline,
    is.na(FVC_predicted_L) & !is.na(FVC_postBD_L_Baseline) & !is.na(FVC_preBD_PCT_Baseline) ~ (100*FVC_postBD_L_Baseline)/FVC_preBD_PCT_Baseline,
    TRUE ~ FVC_predicted_L
  )) 

## Calculation FEV1/FVC
Data_Oracle<-Data_Oracle%>% 
  mutate(Tiffeneau=FEV1_preBD_L_Baseline/FVC_preBD_L_Baseline)%>% 
  mutate(Tiffeneau_imputated=FEV1_preBD_L_Baseline_imputated/FVC_preBD_L_Baseline_imputated)%>% 
  mutate(Tiffeneau_imputated_no_systematically_missing=FEV1_preBD_L_Baseline_imputated_no_systematically_missing/FVC_preBD_L_Baseline_imputated_no_systematically_missing)

## Calculate the value in absolute for eosinophils, FeNO and IgE
Data_Oracle<-Data_Oracle %>% 
  mutate(Blood_Eos_baseline_x10_9_cells_per_L_imputated=10^Eosinophils_Log_imputated) %>% 
  mutate(Blood_Eos_baseline_x10_9_cells_per_L_imputated_no_systematically_missing=10^Eosinophils_Log_imputated_no_systematically_missing) %>% 
  
  mutate(FeNO_baseline_ppb_imputated=10^FeNO_Log_imputated)%>% 
  mutate(FeNO_baseline_ppb_imputated_no_systematically_missing=10^FeNO_Log_imputated_no_systematically_missing)%>% 
  
  mutate(Total_IgE_imputated=10^IgE_Log_imputated) %>% 
  mutate(Total_IgE_imputated_no_systematically_missing=10^IgE_Log_imputated_no_systematically_missing)

##Put the Follow up duration in days
Data_Oracle<-Data_Oracle %>% 
  mutate(Follow_up_duration_days=Data_Oracle$Follow_up_duration_days_nozero)
#======================================================================================================================================
## Calculation of the parameters by a definite change
Data_Oracle<-Data_Oracle%>% 
  #Age per 10 year increase
  mutate(Age_per_10=Age/10) %>%
  mutate(Age_per_10_imputated=Age_imputated/10) %>%
  mutate(Age_per_10_imputated_no_systematically_missing=Age_imputated_no_systematically_missing/10) %>%
  #BMI per 5 increase
  mutate(BMI_per_5=BMI/5) %>% 
  mutate(BMI_per_5_imputated=BMI_imputated/5) %>% 
  mutate(BMI_per_5_imputated_no_systematically_missing=BMI_imputated_no_systematically_missing/5) %>% 
  #FEV1 per 10% decrease
  mutate(FEV1_preBD_per10_Baseline=-FEV1_preBD_PCT_Baseline/10) %>%
  mutate(FEV1_preBD_per10_Baseline_imputated=-FEV1_preBD_PCT_Baseline_imputated/10) %>%
  mutate(FEV1_preBD_per10_Baseline_imputated_no_systematically_missing=-FEV1_preBD_PCT_Baseline_imputated_no_systematically_missing/10) %>%
  #Reversibility per 10%
  mutate(FEV1_per10_reversibilityBD= FEV1_PCT_reversibility_postBD/10) %>% 
  mutate(FEV1_per10_reversibilityBD_imputated= FEV1_PCT_reversibility_postBD_imputated/10) %>% 
  mutate(FEV1_per10_reversibilityBD_imputated_no_systematically_missing= FEV1_PCT_reversibility_postBD_imputated_no_systematically_missing/10)

### Calculate the value standardize by percentile 25 and 75 
FeNO_delta_75_25<- quantile(Data_Oracle$FeNO_Log_imputated)[4]-quantile(Data_Oracle$FeNO_Log_imputated)[2]   # Display quantiles for FeNO in the first dataset
BEC_delta_75_25<- quantile(Data_Oracle$Eosinophils_Log_imputated)[4]-quantile(Data_Oracle$Eosinophils_Log_imputated)[2]   # Display quantiles for FeNO in the first dataset

### Scaling FeNO based on the 25th and 75th percentiles (method by Prof. Frank Harrell)
Data_Oracle <- Data_Oracle %>%
  mutate(FeNO_p_imputated = FeNO_Log_imputated / FeNO_delta_75_25)  # Scale log FeNO by dividing by 0.47 (between the 25th and 75th percentiles)
Data_Oracle <- Data_Oracle %>%
  mutate(BEC_p_imputated = Eosinophils_Log_imputated / BEC_delta_75_25)  # Scale log FeNO by dividing by 0.47 (between the 25th and 75th percentiles)
#======================================================================================================================================
#Creation of new categoricals data
##Create the CRsNP factor (CRS without NP)

#CREATING of CRSwNP
Data_Oracle <- Data_Oracle  %>% 
  mutate(CRSwNP=case_when(
    #Identifying as "Yes" for patients with NP
    Nasal_polyposis=="Yes"~ "Yes",
    #Identifying as "Yes" for patients with polypectomy history
    Previous_nasal_polypectomy_0no_1yes_9999notknown =="Yes"~ "Yes",
    #Identifying as "No" for patients without NP
    Nasal_polyposis=="No" ~ "No",
    #Identifying as NA for patients that NP was not assessed
    is.na(Nasal_polyposis) ~ NA,
    TRUE ~ NA
  )) %>% 
  mutate(CRSwNP_imputated=case_when(
    #Identifying as "Yes" for patients with NP
    Nasal_polyposis_imputated=="Yes"~ "Yes",
    #Identifying as "Yes" for patients with polypectomy history
    Previous_nasal_polypectomy_0no_1yes_9999notknown_imputated =="Yes"~ "Yes",
    #Identifying as "No" for patients without NP
    Nasal_polyposis_imputated=="No" ~ "No",
    #Identifying as NA for patients that NP was not assessed
    is.na(Nasal_polyposis_imputated) ~ NA,
    TRUE ~ NA
  )) %>% 
  mutate(CRSwNP_imputated_no_systematically_missing=case_when(
    #Identifying as "Yes" for patients with NP
    Nasal_polyposis_imputated_no_systematically_missing=="Yes"~ "Yes",
    #Identifying as "Yes" for patients with polypectomy history
    Previous_nasal_polypectomy_0no_1yes_9999notknown_imputated_no_systematically_missing =="Yes"~ "Yes",
    #Identifying as "No" for patients without NP
    Nasal_polyposis_imputated_no_systematically_missing=="No" ~ "No",
    #Identifying as NA for patients that NP was not assessed
    is.na(Nasal_polyposis_imputated_no_systematically_missing) ~ NA,
    TRUE ~ NA
  ))

Data_Oracle$CRSwNP <- factor(Data_Oracle$CRSwNP, levels=c("No","Yes"), labels=c("No","Yes"))
Data_Oracle$CRSwNP_imputated <- factor(Data_Oracle$CRSwNP_imputated, levels=c("No","Yes"), labels=c("No","Yes"))
Data_Oracle$CRSwNP_imputated_no_systematically_missing <- factor(Data_Oracle$CRSwNP_imputated_no_systematically_missing, levels=c("No","Yes"), labels=c("No","Yes"))

##CRSsNP (No CRSwNP + No history of nasal polypectomy + CRS=="Yes")
Data_Oracle<- Data_Oracle %>% 
  mutate(CRSsNP=case_when(
    #Identifying as NA for patients that nasal polyposis was not assessed
    is.na(CRSwNP)~ NA,
    #Identifying as NA for patients that Chronic_Rhinosinusitis was not assessed
    is.na(Chronic_rhinosinusitis) ~ NA,
    #Identifying as "Yes" for patients with CRSwNP
    CRSwNP=="Yes"~ "No",
    #Identifying as "No" for patients without Chronic rhinosinusitis
    Chronic_rhinosinusitis=="No" ~ "No",
    #Identifying as "Yes" for patients with Chronic rhinosinusitis
    Chronic_rhinosinusitis=="Yes" ~ "Yes",
    TRUE ~ NA
  ))%>% 
  mutate(CRSsNP_imputated=case_when(
    #Identifying as NA for patients that nasal polyposis was not assessed
    is.na(CRSwNP_imputated)~ NA,
    #Identifying as NA for patients that Chronic_Rhinosinusitis was not assessed
    is.na(Chronic_rhinosinusitis_imputated) ~ NA,
    #Identifying as "Yes" for patients with CRSwNP
    CRSwNP_imputated=="Yes"~ "No",
    #Identifying as "No" for patients without Chronic rhinosinusitis
    Chronic_rhinosinusitis_imputated=="No" ~ "No",
    #Identifying as "Yes" for patients with Chronic rhinosinusitis
    Chronic_rhinosinusitis_imputated=="Yes" ~ "Yes",
    TRUE ~ NA
  ))%>% 
  mutate(CRSsNP_imputated_no_systematically_missing=case_when(
    #Identifying as NA for patients that nasal polyposis was not assessed
    is.na(CRSwNP_imputated_no_systematically_missing)~ NA,
    #Identifying as NA for patients that Chronic_Rhinosinusitis was not assessed
    is.na(Chronic_rhinosinusitis_imputated_no_systematically_missing) ~ NA,
    #Identifying as "Yes" for patients with CRSwNP
    CRSwNP_imputated_no_systematically_missing=="Yes"~ "No",
    #Identifying as "No" for patients without Chronic rhinosinusitis
    Chronic_rhinosinusitis_imputated_no_systematically_missing=="No" ~ "No",
    #Identifying as "Yes" for patients with Chronic rhinosinusitis
    Chronic_rhinosinusitis_imputated_no_systematically_missing=="Yes" ~ "Yes",
    TRUE ~ NA
  ))
Data_Oracle$CRSsNP <- factor(Data_Oracle$CRSsNP, levels=c("No","Yes"), labels=c("No","Yes"))
Data_Oracle$CRSsNP_imputated <- factor(Data_Oracle$CRSsNP_imputated, levels=c("No","Yes"), labels=c("No","Yes"))
Data_Oracle$CRSsNP_imputated_no_systematically_missing <- factor(Data_Oracle$CRSsNP_imputated_no_systematically_missing, levels=c("No","Yes"), labels=c("No","Yes"))

#================================================================================================================================================================================================================================================================================================================================================================================================
Table1_test_by_trial <- table1(~ Chronic_rhinosinusitis+Chronic_rhinosinusitis_imputated_no_systematically_missing+Nasal_polyposis+Nasal_polyposis_imputated_no_systematically_missing+CRSsNP+CRSsNP_imputated_no_systematically_missing+CRSwNP+CRSwNP_imputated_no_systematically_missing
                               | Enrolled_Trial_name, # the | means  "by"
                               overall=c(left="Total"), # add overall= if you want the total number to be included
                               data=subset(Data_Oracle,.imp==1),
                               render.continuous=my.render.cont, 
                               render.categorical=my.render.cat)

##Category by inflammatory marker
Data_Oracle$Eosinophils_by_group <- cut(
  Data_Oracle$Blood_Eos_baseline_x10_9_cells_per_L,
  breaks = c(0, 0.15, 0.3, Inf), # Use Inf for the last group to include all larger values
  labels = c('<0.15', '0.15-0.3', '>=0.3'),
  right = FALSE # Make intervals left-closed and right-open
)
Data_Oracle$Eosinophils_by_group_imputated <- cut(
  Data_Oracle$Blood_Eos_baseline_x10_9_cells_per_L_imputated,
  breaks = c(0, 0.15, 0.3, Inf), # Use Inf for the last group to include all larger values
  labels = c('<0.15', '0.15-0.3', '>=0.3'),
  right = FALSE # Make intervals left-closed and right-open
)

Data_Oracle$Eosinophils_by_group_imputated_no_systematically_missing <- cut(
  Data_Oracle$Blood_Eos_baseline_x10_9_cells_per_L_imputated_no_systematically_missing,
  breaks = c(0, 0.15, 0.3, Inf), # Use Inf for the last group to include all larger values
  labels = c('<0.15', '0.15-0.3', '>=0.3'),
  right = FALSE # Make intervals left-closed and right-open
)

Data_Oracle$FeNO_baseline_by_group <- cut(
  Data_Oracle$FeNO_baseline_ppb,
  breaks = c(0, 25, 50, Inf), # Replace 100000 with Inf to ensure >=50 includes 50 and beyond
  labels = c('<25', '25-<50', '>=50'),
  right = TRUE # Ensure intervals are right-closed
)
Data_Oracle$FeNO_baseline_by_group_imputated <- cut(
  Data_Oracle$FeNO_baseline_ppb_imputated,
  breaks = c(0, 25, 50, Inf), # Replace 100000 with Inf to ensure >=50 includes 50 and beyond
  labels = c('<25', '25-<50', '>=50'),
  right = TRUE # Ensure intervals are right-closed
)

Data_Oracle$FeNO_baseline_by_group_imputated_no_systematically_missing <- cut(
  Data_Oracle$FeNO_baseline_ppb_imputated_no_systematically_missing,
  breaks = c(0, 25, 50, Inf), # Replace 100000 with Inf to ensure >=50 includes 50 and beyond
  labels = c('<25', '25-<50', '>=50'),
  right = TRUE # Ensure intervals are right-closed
)


Data_Oracle$IgE_by_group<-cut(Data_Oracle$Total_IgE,breaks = c(0,150, 600,100000),labels=c('<150', '150-600', '>600'))
Data_Oracle$IgE_by_group_imputated<-cut(Data_Oracle$Total_IgE_imputated,breaks = c(0,150, 600,100000),labels=c('<150', '150-600', '>600'))
Data_Oracle$IgE_by_group_imputated_no_systematically_missing<-cut(Data_Oracle$Total_IgE_imputated_no_systematically_missing,breaks = c(0,150, 600,100000),labels=c('<150', '150-600', '>600'))


##Category by lung function
Data_Oracle$FEV1_preBD_Baseline_by_group<-cut(Data_Oracle$FEV1_preBD_PCT_Baseline,breaks = c(0,50,60,70,100000),right = FALSE,labels=c('<50%',"50-<60%",'60-<70%',">=70%"))

Data_Oracle$FEV1_preBD_Baseline_by_group_imputated<-cut(Data_Oracle$FEV1_preBD_PCT_Baseline_imputated,breaks = c(0,50,60,70,100000),labels=c('<50%',"50-<60%",'60-<70%',">=70%"))
Data_Oracle$FEV1_preBD_Baseline_by_group_imputated_no_systematically_missing<-cut(Data_Oracle$FEV1_preBD_PCT_Baseline_imputated_no_systematically_missing,breaks = c(0,50,60,70,100000),labels=c('<50%',"50-<60%",'60-<70%',">=70%"))

Data_Oracle$FEV1_preBD_Baseline_by_group <- factor(Data_Oracle$FEV1_preBD_Baseline_by_group, levels = c(">=70%","60-<70%","50-<60%","<50%"))
Data_Oracle$FEV1_preBD_Baseline_by_group_imputated <- factor(Data_Oracle$FEV1_preBD_Baseline_by_group_imputated, levels = c(">=70%","60-<70%","50-<60%","<50%"))
Data_Oracle$FEV1_preBD_Baseline_by_group_imputated_no_systematically_missing <- factor(Data_Oracle$FEV1_preBD_Baseline_by_group_imputated_no_systematically_missing, levels = c(">=70%","60-<70%","50-<60%","<50%"))

##Category by GINA_treatment_step
Data_Oracle<-Data_Oracle %>% 
  mutate(Treatment_step= case_when(Treatment_step=="1"~"Step 1",Treatment_step=="2"~"Step 2",Treatment_step=="3"~"Step 3",Treatment_step=="4"~"Step 4",Treatment_step=="5"~"Step 5",TRUE~Treatment_step))

Data_Oracle<-Data_Oracle %>% 
  mutate(Treatment_step_1and2= case_when(Treatment_step=="Step 1"~"Step 1-2",Treatment_step=="Step 2"~"Step 1-2",TRUE~Treatment_step))
Data_Oracle$Treatment_step_1and2<-as.factor(Data_Oracle$Treatment_step_1and2)

Data_Oracle$Treatment_step <- factor(Data_Oracle$Treatment_step, levels = c("Step 3","Step 1","Step 2","Step 4","Step 5"))
Data_Oracle$Treatment_step_1and2 <- factor(Data_Oracle$Treatment_step_1and2, levels = c("Step 4","Step 1-2","Step 3","Step 5"))

##Create a treatment step_1-2_vs_3-4-5
Data_Oracle <- Data_Oracle %>%
  mutate(Treatment_step_1_2vs3_5 = factor(case_when(
    Treatment_step %in% c("Step 1", "Step 2") ~ "Step 1-2",
    Treatment_step %in% c("Step 3", "Step 4", "Step 5") ~ "Step 3-5",
    TRUE ~ Treatment_step  # Keep other values as they are
  )))


##Category by ACQ-5
Data_Oracle$ACQ5_by_group<-cut(Data_Oracle$ACQ_baseline_score_mean,breaks = c(-10,1.5,3,100000),labels=c("<1.5","1.5-3",">3"))
Data_Oracle$ACQ5_by_group_imputated<-cut(Data_Oracle$ACQ_baseline_score_mean_imputated,breaks = c(-10,1.5,3,100000),labels=c("<1.5","1.5-3",">3"))
Data_Oracle$ACQ5_by_group_imputated_no_systematically_missing<-cut(Data_Oracle$ACQ_baseline_score_mean_imputated_no_systematically_missing,breaks = c(-10,1.5,3,100000),labels=c("<1.5","1.5-3",">3"))

##Category by BMI
Data_Oracle$BMI_by_group<-cut(Data_Oracle$BMI,breaks = c(-10,25,30,35,100000),labels=c("<25","25-30","30-35",">35"))
Data_Oracle$BMI_by_group_imputated<-cut(Data_Oracle$BMI_imputated,breaks = c(-10,25,30,35,100000),labels=c("<25","25-30","30-35",">35"))
Data_Oracle$BMI_by_group_imputated_no_systematically_missing<-cut(Data_Oracle$BMI_imputated_no_systematically_missing,breaks = c(-10,25,30,35,100000),labels=c("<25","25-30","30-35",">35"))


##Category by Age group
Data_Oracle$Age_by_group_imputated<-cut(Data_Oracle$Age_imputated,breaks = c(-10,40,50,60,100000),labels=c("<40","40-50","50-60",">60"))

#Category of ICS DOSE_CLASS
Data_Oracle$ICS_DOSE_CLASS <- factor(Data_Oracle$ICS_DOSE_CLASS, 
                                     levels = c("0", "Low", "Medium", "High"))
Data_Oracle$ICS_DOSE_CLASS <- relevel(Data_Oracle$ICS_DOSE_CLASS, ref = "High")
Data_Oracle$ICS_DOSE_NUMERIC <- as.numeric(factor(Data_Oracle$ICS_DOSE_CLASS, 
                                                  levels = c("0", "Low", "Medium", "High"))) - 1

Data_Oracle$ICS_DOSE_CLASS_0_or_Low_combine <- factor(ifelse(Data_Oracle$ICS_DOSE_CLASS %in% c("0", "Low"), 
                                                             "0 or Low", 
                                                             as.character(Data_Oracle$ICS_DOSE_CLASS)),
                                                      levels = c("0 or Low", "Medium", "High"))
#===============================================================================================

# Load required packages
library(MASS)     # for glm.nb()
library(mice)     # for pool()
library(ggplot2)  # for forest plot
library(broom)


#===============================================================================================
# COMPLETE-CASE INDIGENOUS ANALYSIS (ORACLE2 + INFORM)
# Fixed-effects models, no trial adjustment (justified by prior diagnostic comparison —
# random-intercept trial models were singular or numerically unstable across all outcomes).
# All outputs saved as separate files in the working directory.
#===============================================================================================

# ---- Output setup ----
output_date <- format(Sys.Date(), "%Y%m%d")
output_dir  <- "."
save_ggplot <- function(plot, filename, width = 10, height = 5) {
  path <- file.path(output_dir, sprintf("%s_%s.png", filename, output_date))
  ggsave(path, plot, width = width, height = height, dpi = 300)
  cat("Saved:", path, "\n")
}
save_table_xlsx <- function(df, filename) {
  path <- file.path(output_dir, sprintf("%s_%s.xlsx", filename, output_date))
  write_xlsx(df, path)
  cat("Saved:", path, "\n")
}

# ========================================
# 1) ORACLE2: BUILD COMPLETE-CASE SUBSET
# ========================================

Data_Oracle_cc <- Data_Oracle %>%
  filter(.imp == 1) %>%
  filter(Ethnicity %in% c("Native_Hawaiian_or_other_Pacific_Islander",
                          "Maori",
                          "American_Indian_or_Alaska_Native")) %>%
  transmute(
    Subject_ID                                   = as.character(Sequential_number),
    Enrolled_Trial_name                          = Enrolled_Trial_name,
    Ethnicity                                    = as.character(Ethnicity),
    Blood_Eos_baseline_x10_9_cells_per_L         = Blood_Eos_baseline_x10_9_cells_per_L_zeroreplaced,
    FeNO_baseline_ppb                            = FeNO_baseline_ppb,
    Any_severe_attack_previous_12m_0no_1yes      = as.numeric(Any_severe_attack_previous_12m_0no_1yes),
    Number_severe_asthma_attacks_during_followup = Number_severe_asthma_attacks_during_followup,
    Follow_up_duration_years                     = Follow_up_duration_days_nozero / 365.25
  ) %>%
  mutate(Source = "ORACLE2")

cat("ORACLE2 complete-case rows:", nrow(Data_Oracle_cc), "\n\n")

# ========================================
# 2) INFORM: LOAD AND HARMONIZE
# ========================================

INFORM_raw <- read.csv("INFORM indigenous data for ORACLE2 12MAY2026.csv",
                       stringsAsFactors = FALSE)

INFORM_raw$Ethnicity_harmonized <- dplyr::case_when(
  grepl("maori", INFORM_raw$Ethnicity, ignore.case = TRUE)  ~ "Maori",
  grepl("pacif", INFORM_raw$Ethnicity, ignore.case = TRUE)  ~ "Native_Hawaiian_or_other_Pacific_Islander",
  TRUE ~ NA_character_
)

ethnicity_map_check <- INFORM_raw %>% count(Ethnicity, Ethnicity_harmonized)
save_table_xlsx(ethnicity_map_check, "INFORM_ethnicity_mapping_check")

INFORM_sub <- subset(INFORM_raw, !is.na(Ethnicity_harmonized))
cat("INFORM rows retained after ethnicity mapping:", nrow(INFORM_sub), "\n\n")

Data_Inform_cc <- INFORM_sub %>%
  transmute(
    Subject_ID                                   = as.character(Subject_ID),
    Enrolled_Trial_name                          = Enrolled_Trial_name,
    Ethnicity                                    = Ethnicity_harmonized,
    Blood_Eos_baseline_x10_9_cells_per_L         = Blood_Eos_baseline,
    FeNO_baseline_ppb                            = FeNO_baseline_ppb,
    Any_severe_attack_previous_12m_0no_1yes      = as.numeric(Any_severe_attack_previous_12m),
    Number_severe_asthma_attacks_during_followup = Number_severe_asthma_attacks,
    Follow_up_duration_years                     = Follow_up_duration_days / 365.25
  ) %>%
  mutate(Source = "INFORM")

inform_missing_check <- data.frame(
  variable = c("Blood_Eos_baseline_x10_9_cells_per_L","FeNO_baseline_ppb",
               "Any_severe_attack_previous_12m_0no_1yes",
               "Number_severe_asthma_attacks_during_followup",
               "Follow_up_duration_years"),
  n_missing = sapply(Data_Inform_cc[c("Blood_Eos_baseline_x10_9_cells_per_L","FeNO_baseline_ppb",
                                      "Any_severe_attack_previous_12m_0no_1yes",
                                      "Number_severe_asthma_attacks_during_followup",
                                      "Follow_up_duration_years")], function(x) sum(is.na(x)))
)
save_table_xlsx(inform_missing_check, "INFORM_missingness_check")

# ========================================
# 3) COMBINE ORACLE2 + INFORM
# ========================================

Data_Indigenous_cc <- bind_rows(Data_Oracle_cc, Data_Inform_cc) %>%
  mutate(
    log10_BEC  = log10(Blood_Eos_baseline_x10_9_cells_per_L),
    log10_FeNO = log10(FeNO_baseline_ppb),
    Ethnicity  = factor(Ethnicity),
    Enrolled_Trial_name = factor(Enrolled_Trial_name),
    Follow_up_duration_days = round(Follow_up_duration_years * 365.25)  # for Table 1 display only
  )

cat("Combined complete-case sample:", nrow(Data_Indigenous_cc), "rows\n\n")
save_table_xlsx(Data_Indigenous_cc, "Data_Indigenous_complete_case_combined")

cat("Checking Any_severe_attack_previous_12m distribution before modeling:\n")
print(table(Data_Indigenous_cc$Any_severe_attack_previous_12m_0no_1yes, useNA = "always"))
cat("\n")

cat("Sample size and attack count by trial:\n")
trial_summary <- Data_Indigenous_cc %>%
  group_by(Enrolled_Trial_name) %>%
  summarise(n = n(),
            total_attacks = sum(Number_severe_asthma_attacks_during_followup, na.rm = TRUE),
            n_with_attack = sum(Number_severe_asthma_attacks_during_followup > 0, na.rm = TRUE),
            .groups = "drop")
print(trial_summary)
save_table_xlsx(trial_summary, "Trial_level_sample_summary")

# ========================================
# 4) TABLE 1 — MEDIAN [IQR] ONLY, PER-VARIABLE DECIMAL PRECISION
# ========================================
# Blood eos: 2 decimals | FeNO: 0 decimals | Follow-up: days, 0 decimals
# Missing n(%) still shown automatically by table1 for any variable with NAs.
# NOTE: Any_severe_attack_previous_12m_0no_1yes stays NUMERIC (0/1) for the models below.
# A SEPARATE factor column is created here purely for Table 1 display, so re-running
# blocks out of order never changes what the models see.

render_median_iqr_by_var <- function(x) {
  var_label <- as.character(label(x))
  if (length(var_label) != 1 || is.na(var_label)) var_label <- ""
  
  digits <- switch(var_label,
                   "Blood eosinophils"                 = 2,
                   "FeNO"                              = 0,
                   "Follow-up duration"                = 0,
                   "Severe attacks during follow-up"   = 0,
                   2  # fallback default if a variable isn't matched above
  )
  s <- stats.default(x)
  fmt <- paste0("%.", digits, "f")
  c("", "Median [IQR]" = sprintf(paste0(fmt, " [", fmt, " - ", fmt, "]"),
                                 s$MEDIAN, s$Q1, s$Q3))
}

label(Data_Indigenous_cc$Blood_Eos_baseline_x10_9_cells_per_L) <- "Blood eosinophils"
units(Data_Indigenous_cc$Blood_Eos_baseline_x10_9_cells_per_L) <- "x10^9 cells/L"
label(Data_Indigenous_cc$FeNO_baseline_ppb) <- "FeNO"
units(Data_Indigenous_cc$FeNO_baseline_ppb) <- "ppb"

# Separate factor column for display only — numeric original is untouched
Data_Indigenous_cc$Any_severe_attack_previous_12m_factor <- factor(
  Data_Indigenous_cc$Any_severe_attack_previous_12m_0no_1yes,
  levels = c(0,1), labels = c("No","Yes"))
label(Data_Indigenous_cc$Any_severe_attack_previous_12m_factor) <- "Any severe attack, prior 12mo"

label(Data_Indigenous_cc$Number_severe_asthma_attacks_during_followup) <- "Severe attacks during follow-up"
label(Data_Indigenous_cc$Follow_up_duration_days) <- "Follow-up duration"
units(Data_Indigenous_cc$Follow_up_duration_days) <- "days"

Table1_Indigenous_cc <- table1(
  ~ Ethnicity + Blood_Eos_baseline_x10_9_cells_per_L + FeNO_baseline_ppb +
    Any_severe_attack_previous_12m_factor + Number_severe_asthma_attacks_during_followup +
    Follow_up_duration_days
  | Enrolled_Trial_name,
  overall = c(left = "Total"),
  data = Data_Indigenous_cc,
  render.continuous = render_median_iqr_by_var,
  render.categorical = my.render.cat
)

table1_path <- file.path(output_dir, sprintf("Table1_Indigenous_complete_case_%s.html", output_date))
knitr::kable(Table1_Indigenous_cc, format = "html") %>% writeLines(table1_path)
cat("Saved:", table1_path, "\n\n")

# ========================================
# 5) MODELS — FIXED EFFECTS, NO TRIAL ADJUSTMENT
# ========================================
# Justification: trial-level adjustment (fixed or random intercept) was tested
# and found unstable given sparse per-trial cells (e.g. LUTE n=1, DREAM n=1,
# LAVOLTA_1 n=2) — see Model_selection_diagnostic_summary from prior run.
# Uses Any_severe_attack_previous_12m_0no_1yes (numeric 0/1), NOT the Table 1
# factor version, so model behavior is unaffected by whether Table 1 ran first.

extract_irr <- function(model, term_pattern) {
  est <- exp(coef(model))
  ci  <- exp(confint(model))
  out <- data.frame(term = names(est), estimate = est, ci_lower = ci[,1], ci_upper = ci[,2])
  out[grep(term_pattern, out$term), ]
}

m_bec <- glm.nb(Number_severe_asthma_attacks_during_followup ~
                  log10_BEC + offset(log(Follow_up_duration_years)),
                data = Data_Indigenous_cc)
bec_result <- extract_irr(m_bec, "log10_BEC")

m_feno <- glm.nb(Number_severe_asthma_attacks_during_followup ~
                   log10_FeNO + offset(log(Follow_up_duration_years)),
                 data = Data_Indigenous_cc)
feno_result <- extract_irr(m_feno, "log10_FeNO")

m_prev <- glm.nb(Number_severe_asthma_attacks_during_followup ~
                   Any_severe_attack_previous_12m_0no_1yes + offset(log(Follow_up_duration_years)),
                 data = Data_Indigenous_cc)
prev_result <- extract_irr(m_prev, "Any_severe_attack_previous_12m_0no_1yes")

save_table_xlsx(broom::tidy(m_bec, conf.int = TRUE, exponentiate = TRUE), "Model1_BEC_full_summary")
save_table_xlsx(broom::tidy(m_feno, conf.int = TRUE, exponentiate = TRUE), "Model2_FeNO_full_summary")
save_table_xlsx(broom::tidy(m_prev, conf.int = TRUE, exponentiate = TRUE), "Model3_PreviousAttack_full_summary")

# ========================================
# UNIVARIABLE SUMMARY TABLE + FOREST PLOT
# ========================================

results_table <- data.frame(
  Predictor = c("Blood eos count (per 10-fold increase)",
                "FeNO (per 10-fold increase)",
                "Any severe attack in past yr"),
  IRR   = sprintf("%.2f", c(bec_result$estimate[1], feno_result$estimate[1], prev_result$estimate[1])),
  CI_95 = sprintf("%.2f-%.2f",
                  c(bec_result$ci_lower[1], feno_result$ci_lower[1], prev_result$ci_lower[1]),
                  c(bec_result$ci_upper[1], feno_result$ci_upper[1], prev_result$ci_upper[1]))
)
colnames(results_table) <- c("Predictor", "IRR", "95% CI")
save_table_xlsx(results_table, "Univariable_summary_table")

forest_data <- data.frame(
  Predictor = factor(results_table$Predictor, levels = rev(results_table$Predictor)),
  IRR       = c(bec_result$estimate[1], feno_result$estimate[1], prev_result$estimate[1]),
  CI_lower  = c(bec_result$ci_lower[1], feno_result$ci_lower[1], prev_result$ci_lower[1]),
  CI_upper  = c(bec_result$ci_upper[1], feno_result$ci_upper[1], prev_result$ci_upper[1])
)

forest_plot <- ggplot(forest_data, aes(x = IRR, y = Predictor)) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "gray50", linewidth = 0.5) +
  geom_errorbarh(aes(xmin = CI_lower, xmax = CI_upper), height = 0.2, linewidth = 0.8) +
  geom_point(size = 4, shape = 18) +
  scale_x_log10(breaks = c(0.1, 0.25, 0.5, 1, 2, 5, 10, 20),
                labels = c("0.1","0.25","0.5","1","2","5","10","20")) +
  labs(x = "Incidence Rate Ratio (95% CI)", y = "",
       title = "Risk Factors for Severe Asthma Attacks",
       subtitle = "Indigenous populations (ORACLE2 + INFORM) — complete-case, no trial adjustment") +
  theme_classic(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 14),
        plot.subtitle = element_text(size = 10, color = "gray30"),
        axis.text.y = element_text(size = 11),
        panel.grid.major.x = element_line(color = "gray90", linewidth = 0.3))
save_ggplot(forest_plot, "Forest_plot_univariable", width = 10, height = 4)

# ========================================
# 6) MULTIVARIABLE MODEL — FIXED, NO TRIAL
# ========================================

m_multi <- glm.nb(Number_severe_asthma_attacks_during_followup ~
                    log10_BEC + log10_FeNO + Any_severe_attack_previous_12m_0no_1yes +
                    offset(log(Follow_up_duration_years)),
                  data = Data_Indigenous_cc)

save_table_xlsx(broom::tidy(m_multi, conf.int = TRUE, exponentiate = TRUE), "Model_multivariable_full_summary")

multi_bec_result  <- extract_irr(m_multi, "log10_BEC")
multi_feno_result <- extract_irr(m_multi, "log10_FeNO")
multi_prev_result <- extract_irr(m_multi, "Any_severe_attack_previous_12m_0no_1yes")

results_table_multi <- data.frame(
  Predictor = c("Blood eos count (per 10-fold increase)",
                "FeNO (per 10-fold increase)",
                "Any severe attack in past yr"),
  IRR   = sprintf("%.2f", c(multi_bec_result$estimate[1], multi_feno_result$estimate[1], multi_prev_result$estimate[1])),
  CI_95 = sprintf("%.2f-%.2f",
                  c(multi_bec_result$ci_lower[1], multi_feno_result$ci_lower[1], multi_prev_result$ci_lower[1]),
                  c(multi_bec_result$ci_upper[1], multi_feno_result$ci_upper[1], multi_prev_result$ci_upper[1]))
)
colnames(results_table_multi) <- c("Predictor", "IRR", "95% CI")
save_table_xlsx(results_table_multi, "Multivariable_summary_table")

forest_data_multi <- data.frame(
  Predictor = factor(results_table_multi$Predictor, levels = rev(results_table_multi$Predictor)),
  IRR       = c(multi_bec_result$estimate[1], multi_feno_result$estimate[1], multi_prev_result$estimate[1]),
  CI_lower  = c(multi_bec_result$ci_lower[1], multi_feno_result$ci_lower[1], multi_prev_result$ci_lower[1]),
  CI_upper  = c(multi_bec_result$ci_upper[1], multi_feno_result$ci_upper[1], multi_prev_result$ci_upper[1])
)

forest_plot_multi <- ggplot(forest_data_multi, aes(x = IRR, y = Predictor)) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "gray50", linewidth = 0.5) +
  geom_errorbarh(aes(xmin = CI_lower, xmax = CI_upper), height = 0.2, linewidth = 0.8) +
  geom_point(size = 4, shape = 18) +
  scale_x_log10(breaks = c(0.1, 0.25, 0.5, 1, 2, 5, 10, 20),
                labels = c("0.1","0.25","0.5","1","2","5","10","20")) +
  labs(x = "Incidence Rate Ratio (95% CI)", y = "",
       title = "Risk Factors for Severe Asthma Attacks — Multivariable",
       subtitle = "Indigenous populations (ORACLE2 + INFORM) — complete-case, mutually adjusted, no trial adjustment") +
  theme_classic(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 14),
        plot.subtitle = element_text(size = 10, color = "gray30"),
        axis.text.y = element_text(size = 11),
        panel.grid.major.x = element_line(color = "gray90", linewidth = 0.3))
save_ggplot(forest_plot_multi, "Forest_plot_multivariable", width = 10, height = 4)

# ========================================
# 7) SENSITIVITY ANALYSIS — EXCLUDING AMERICAN INDIAN/ALASKA NATIVE
# ========================================

Data_Indigenous_cc_sens <- subset(Data_Indigenous_cc,
                                  Ethnicity %in% c("Native_Hawaiian_or_other_Pacific_Islander", "Maori"))

m_multi_sens <- glm.nb(Number_severe_asthma_attacks_during_followup ~
                         log10_BEC + log10_FeNO + Any_severe_attack_previous_12m_0no_1yes +
                         offset(log(Follow_up_duration_years)),
                       data = Data_Indigenous_cc_sens)

save_table_xlsx(broom::tidy(m_multi_sens, conf.int = TRUE, exponentiate = TRUE), "Model_sensitivity_full_summary")

multi_bec_sens  <- extract_irr(m_multi_sens, "log10_BEC")
multi_feno_sens <- extract_irr(m_multi_sens, "log10_FeNO")
multi_prev_sens <- extract_irr(m_multi_sens, "Any_severe_attack_previous_12m_0no_1yes")

# ========================================
# COMPARISON: PRIMARY vs SENSITIVITY
# ========================================

comparison_table <- data.frame(
  Analysis = c("Primary (All 3 indigenous groups)",
               "Sensitivity (Hawaiian/Pacific Islander + Maori only)"),
  N = c(nobs(m_multi), nobs(m_multi_sens)),
  BEC_IRR = sprintf("%.2f (%.2f-%.2f)",
                    c(multi_bec_result$estimate[1], multi_bec_sens$estimate[1]),
                    c(multi_bec_result$ci_lower[1], multi_bec_sens$ci_lower[1]),
                    c(multi_bec_result$ci_upper[1], multi_bec_sens$ci_upper[1])),
  FeNO_IRR = sprintf("%.2f (%.2f-%.2f)",
                     c(multi_feno_result$estimate[1], multi_feno_sens$estimate[1]),
                     c(multi_feno_result$ci_lower[1], multi_feno_sens$ci_lower[1]),
                     c(multi_feno_result$ci_upper[1], multi_feno_sens$ci_upper[1])),
  Previous_Attack_IRR = sprintf("%.2f (%.2f-%.2f)",
                                c(multi_prev_result$estimate[1], multi_prev_sens$estimate[1]),
                                c(multi_prev_result$ci_lower[1], multi_prev_sens$ci_lower[1]),
                                c(multi_prev_result$ci_upper[1], multi_prev_sens$ci_upper[1]))
)
colnames(comparison_table) <- c("Analysis", "N", "Blood Eos IRR (95% CI)", "FeNO IRR (95% CI)", "Previous Attack IRR (95% CI)")
save_table_xlsx(comparison_table, "Comparison_primary_vs_sensitivity")

forest_data_comparison <- rbind(
  data.frame(Predictor = results_table_multi$Predictor, Analysis = "Primary (All 3 groups)",
             IRR = forest_data_multi$IRR, CI_lower = forest_data_multi$CI_lower, CI_upper = forest_data_multi$CI_upper),
  data.frame(Predictor = results_table_multi$Predictor, Analysis = "Sensitivity (Hawaiian/Maori only)",
             IRR = c(multi_bec_sens$estimate[1], multi_feno_sens$estimate[1], multi_prev_sens$estimate[1]),
             CI_lower = c(multi_bec_sens$ci_lower[1], multi_feno_sens$ci_lower[1], multi_prev_sens$ci_lower[1]),
             CI_upper = c(multi_bec_sens$ci_upper[1], multi_feno_sens$ci_upper[1], multi_prev_sens$ci_upper[1]))
)
forest_data_comparison$Predictor <- factor(forest_data_comparison$Predictor,
                                           levels = rev(unique(forest_data_comparison$Predictor)))

forest_plot_comparison <- ggplot(forest_data_comparison,
                                 aes(x = IRR, y = Predictor, color = Analysis, shape = Analysis)) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "gray50", linewidth = 0.5) +
  geom_errorbarh(aes(xmin = CI_lower, xmax = CI_upper), height = 0,
                 linewidth = 0.8, position = position_dodge(width = 0.5)) +
  geom_point(size = 4, position = position_dodge(width = 0.5)) +
  scale_x_log10(breaks = c(0.1, 0.25, 0.5, 1, 2, 5, 10, 20),
                labels = c("0.1","0.25","0.5","1","2","5","10","20")) +
  scale_color_manual(values = c("Primary (All 3 groups)" = "#0072B2",
                                "Sensitivity (Hawaiian/Maori only)" = "#D55E00")) +
  scale_shape_manual(values = c("Primary (All 3 groups)" = 16,
                                "Sensitivity (Hawaiian/Maori only)" = 18)) +
  labs(x = "Incidence Rate Ratio (95% CI)", y = "",
       title = "Risk Factors for Severe Asthma Attacks",
       subtitle = "Comparison: All indigenous groups vs Hawaiian/Pacific Islander and Maori only (complete-case)",
       color = "", shape = "") +
  theme_classic(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 14),
        plot.subtitle = element_text(size = 10, color = "gray30"),
        axis.text.y = element_text(size = 11),
        panel.grid.major.x = element_line(color = "gray90", linewidth = 0.3),
        legend.position = "bottom")
save_ggplot(forest_plot_comparison, "Forest_plot_comparison_sensitivity", width = 10, height = 5)

cat("\n========================================\n")
cat("ALL OUTPUTS SAVED TO:", normalizePath(output_dir), "\n")
cat("========================================\n")


#===============================================================================================
# 8) IQR-SCALED BIOMARKER MODELS (method: Prof. Frank Harrell)
# Same complete-case indigenous dataset (ORACLE2 + INFORM), fixed effects, no trial adjustment.
# Biomarkers are rescaled so that a 1-unit increase in the scaled variable = one IQR (Q3-Q1)
# increase on the RAW (non-log) scale. IRRs from these models are interpreted as
# "per IQR increase in BEC / FeNO", which is generally more clinically interpretable than
# a per-10-fold-increase (log10) IRR.
# ========================================

# ---- 8a) Recover raw (non-log) BEC and FeNO and compute their IQR width in THIS sample ----
# NOTE: unlike the original ORACLE2 imputed-data code (which reused fixed divisors of 28 ppb
# and 0.28 x10^9/L derived from the full multiply-imputed cohort), here we compute the IQR
# directly from the indigenous complete-case sample, since this is a different population.

Data_Indigenous_cc <- Data_Indigenous_cc %>%
  mutate(
    BEC  = Blood_Eos_baseline_x10_9_cells_per_L,   # already raw (non-log) scale
    FeNO = FeNO_baseline_ppb                        # already raw (non-log) scale
  )

BEC_quantiles  <- quantile(Data_Indigenous_cc$BEC,  probs = c(0.25, 0.5, 0.75), na.rm = TRUE)
FeNO_quantiles <- quantile(Data_Indigenous_cc$FeNO, probs = c(0.25, 0.5, 0.75), na.rm = TRUE)

BEC_IQR_width  <- unname(BEC_quantiles["75%"]  - BEC_quantiles["25%"])
FeNO_IQR_width <- unname(FeNO_quantiles["75%"] - FeNO_quantiles["25%"])

cat("BEC quantiles (x10^9 cells/L):\n");  print(BEC_quantiles)
cat("BEC IQR width used for scaling:", round(BEC_IQR_width, 3), "\n\n")

cat("FeNO quantiles (ppb):\n"); print(FeNO_quantiles)
cat("FeNO IQR width used for scaling:", round(FeNO_IQR_width, 3), "\n\n")

iqr_scaling_check <- data.frame(
  Biomarker = c("Blood eosinophils (x10^9/L)", "FeNO (ppb)"),
  Q1        = c(BEC_quantiles["25%"], FeNO_quantiles["25%"]),
  Median    = c(BEC_quantiles["50%"], FeNO_quantiles["50%"]),
  Q3        = c(BEC_quantiles["75%"], FeNO_quantiles["75%"]),
  IQR_width = c(BEC_IQR_width, FeNO_IQR_width)
)
save_table_xlsx(iqr_scaling_check, "IQR_scaling_reference_values")

# ---- 8b) Create IQR-scaled biomarker variables ----
# A 1-unit change in BEC_p / FeNO_p corresponds to a Q3-Q1 change in the raw biomarker.

Data_Indigenous_cc <- Data_Indigenous_cc %>%
  mutate(
    BEC_p  = BEC  / BEC_IQR_width,
    FeNO_p = FeNO / FeNO_IQR_width
  )

# Apply the same scaling (using the SAME sample-derived IQR widths, for internal consistency)
# to the sensitivity subset, so primary and sensitivity models are on comparable scales.
Data_Indigenous_cc_sens <- subset(Data_Indigenous_cc,
                                  Ethnicity %in% c("Native_Hawaiian_or_other_Pacific_Islander", "Maori"))

# ========================================
# 8c) UNIVARIABLE IQR-SCALED MODELS
# ========================================

m_bec_p <- glm.nb(Number_severe_asthma_attacks_during_followup ~
                    BEC_p + offset(log(Follow_up_duration_years)),
                  data = Data_Indigenous_cc)
bec_p_result <- extract_irr(m_bec_p, "BEC_p")

m_feno_p <- glm.nb(Number_severe_asthma_attacks_during_followup ~
                     FeNO_p + offset(log(Follow_up_duration_years)),
                   data = Data_Indigenous_cc)
feno_p_result <- extract_irr(m_feno_p, "FeNO_p")

# Previous-attack model is unchanged (already a binary predictor, no scaling needed) —
# included here again for a complete side-by-side univariable summary table.
prev_p_result <- prev_result

save_table_xlsx(broom::tidy(m_bec_p,  conf.int = TRUE, exponentiate = TRUE), "Model1_BEC_IQRscaled_full_summary")
save_table_xlsx(broom::tidy(m_feno_p, conf.int = TRUE, exponentiate = TRUE), "Model2_FeNO_IQRscaled_full_summary")

results_table_iqr <- data.frame(
  Predictor = c(sprintf("Blood eos count (per IQR = %.2f x10^9/L)", BEC_IQR_width),
                sprintf("FeNO (per IQR = %.0f ppb)", FeNO_IQR_width),
                "Any severe attack in past yr"),
  IRR   = sprintf("%.2f", c(bec_p_result$estimate[1], feno_p_result$estimate[1], prev_p_result$estimate[1])),
  CI_95 = sprintf("%.2f-%.2f",
                  c(bec_p_result$ci_lower[1], feno_p_result$ci_lower[1], prev_p_result$ci_lower[1]),
                  c(bec_p_result$ci_upper[1], feno_p_result$ci_upper[1], prev_p_result$ci_upper[1]))
)
colnames(results_table_iqr) <- c("Predictor", "IRR", "95% CI")
save_table_xlsx(results_table_iqr, "Univariable_summary_table_IQRscaled")

forest_data_iqr <- data.frame(
  Predictor = factor(results_table_iqr$Predictor, levels = rev(results_table_iqr$Predictor)),
  IRR       = c(bec_p_result$estimate[1], feno_p_result$estimate[1], prev_p_result$estimate[1]),
  CI_lower  = c(bec_p_result$ci_lower[1], feno_p_result$ci_lower[1], prev_p_result$ci_lower[1]),
  CI_upper  = c(bec_p_result$ci_upper[1], feno_p_result$ci_upper[1], prev_p_result$ci_upper[1])
)

forest_plot_iqr <- ggplot(forest_data_iqr, aes(x = IRR, y = Predictor)) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "gray50", linewidth = 0.5) +
  geom_errorbarh(aes(xmin = CI_lower, xmax = CI_upper), height = 0.2, linewidth = 0.8) +
  geom_point(size = 4, shape = 18) +
  scale_x_log10(breaks = c(0.1, 0.25, 0.5, 1, 2, 5, 10, 20),
                labels = c("0.1","0.25","0.5","1","2","5","10","20")) +
  labs(x = "\nIncidence Rate Ratio (95% CI)", y = "",
       title = "Risk Factors for Severe Asthma Attacks — IQR-Scaled Biomarkers",
       subtitle = "Indigenous populations (ORACLE2 + INFORM) — complete-case, univariable, no trial adjustment") +
  theme_classic(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 14),
        plot.subtitle = element_text(size = 10, color = "gray30"),
        axis.text.y = element_text(size = 11),
        panel.grid.major.x = element_line(color = "gray90", linewidth = 0.3))
save_ggplot(forest_plot_iqr, "Forest_plot_univariable_IQRscaled", width = 10, height = 4)

# ========================================
# 8d) MULTIVARIABLE IQR-SCALED MODEL
# ========================================

m_multi_p <- glm.nb(Number_severe_asthma_attacks_during_followup ~
                      BEC_p + FeNO_p + Any_severe_attack_previous_12m_0no_1yes +
                      offset(log(Follow_up_duration_years)),
                    data = Data_Indigenous_cc)

save_table_xlsx(broom::tidy(m_multi_p, conf.int = TRUE, exponentiate = TRUE), "Model_multivariable_IQRscaled_full_summary")

multi_bec_p_result  <- extract_irr(m_multi_p, "BEC_p")
multi_feno_p_result <- extract_irr(m_multi_p, "FeNO_p")
multi_prev_p_result <- extract_irr(m_multi_p, "Any_severe_attack_previous_12m_0no_1yes")

results_table_multi_iqr <- data.frame(
  Predictor = c(sprintf("Blood eos count (per IQR = %.2f x10^9/L)", BEC_IQR_width),
                sprintf("FeNO (per IQR = %.0f ppb)", FeNO_IQR_width),
                "Any severe attack in past yr"),
  IRR   = sprintf("%.2f", c(multi_bec_p_result$estimate[1], multi_feno_p_result$estimate[1], multi_prev_p_result$estimate[1])),
  CI_95 = sprintf("%.2f-%.2f",
                  c(multi_bec_p_result$ci_lower[1], multi_feno_p_result$ci_lower[1], multi_prev_p_result$ci_lower[1]),
                  c(multi_bec_p_result$ci_upper[1], multi_feno_p_result$ci_upper[1], multi_prev_p_result$ci_upper[1]))
)
colnames(results_table_multi_iqr) <- c("Predictor", "IRR", "95% CI")
save_table_xlsx(results_table_multi_iqr, "Multivariable_summary_table_IQRscaled")

forest_data_multi_iqr <- data.frame(
  Predictor = factor(results_table_multi_iqr$Predictor, levels = rev(results_table_multi_iqr$Predictor)),
  IRR       = c(multi_bec_p_result$estimate[1], multi_feno_p_result$estimate[1], multi_prev_p_result$estimate[1]),
  CI_lower  = c(multi_bec_p_result$ci_lower[1], multi_feno_p_result$ci_lower[1], multi_prev_p_result$ci_lower[1]),
  CI_upper  = c(multi_bec_p_result$ci_upper[1], multi_feno_p_result$ci_upper[1], multi_prev_p_result$ci_upper[1])
)

forest_plot_multi_iqr <- ggplot(forest_data_multi_iqr, aes(x = IRR, y = Predictor)) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "gray50", linewidth = 0.5) +
  geom_errorbarh(aes(xmin = CI_lower, xmax = CI_upper), height = 0.2, linewidth = 0.8) +
  geom_point(size = 4, shape = 18) +
  scale_x_log10(breaks = c(0.1, 0.25, 0.5, 1, 2, 5, 10, 20),
                labels = c("0.1","0.25","0.5","1","2","5","10","20")) +
  labs(x = "\nIncidence Rate Ratio (95% CI)", y = "",
       title = "Risk Factors for Severe Asthma Attacks — Multivariable, IQR-Scaled Biomarkers",
       subtitle = "Indigenous populations (ORACLE2 + INFORM) — complete-case, mutually adjusted, no trial adjustment") +
  theme_classic(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 14),
        plot.subtitle = element_text(size = 10, color = "gray30"),
        axis.text.y = element_text(size = 11),
        panel.grid.major.x = element_line(color = "gray90", linewidth = 0.3))
save_ggplot(forest_plot_multi_iqr, "Forest_plot_multivariable_IQRscaled", width = 11, height = 4)

# ========================================
# 8e) SENSITIVITY ANALYSIS (IQR-scaled) — EXCLUDING AMERICAN INDIAN/ALASKA NATIVE
# ========================================

m_multi_p_sens <- glm.nb(Number_severe_asthma_attacks_during_followup ~
                           BEC_p + FeNO_p + Any_severe_attack_previous_12m_0no_1yes +
                           offset(log(Follow_up_duration_years)),
                         data = Data_Indigenous_cc_sens)

save_table_xlsx(broom::tidy(m_multi_p_sens, conf.int = TRUE, exponentiate = TRUE), "Model_sensitivity_IQRscaled_full_summary")

multi_bec_p_sens  <- extract_irr(m_multi_p_sens, "BEC_p")
multi_feno_p_sens <- extract_irr(m_multi_p_sens, "FeNO_p")
multi_prev_p_sens <- extract_irr(m_multi_p_sens, "Any_severe_attack_previous_12m_0no_1yes")

# ========================================
# 8f) COMPARISON: PRIMARY vs SENSITIVITY (IQR-scaled)
# ========================================

comparison_table_iqr <- data.frame(
  Analysis = c("Primary (All 3 indigenous groups)",
               "Sensitivity (Hawaiian/Pacific Islander + Maori only)"),
  N = c(nobs(m_multi_p), nobs(m_multi_p_sens)),
  BEC_IRR = sprintf("%.2f (%.2f-%.2f)",
                    c(multi_bec_p_result$estimate[1], multi_bec_p_sens$estimate[1]),
                    c(multi_bec_p_result$ci_lower[1], multi_bec_p_sens$ci_lower[1]),
                    c(multi_bec_p_result$ci_upper[1], multi_bec_p_sens$ci_upper[1])),
  FeNO_IRR = sprintf("%.2f (%.2f-%.2f)",
                     c(multi_feno_p_result$estimate[1], multi_feno_p_sens$estimate[1]),
                     c(multi_feno_p_result$ci_lower[1], multi_feno_p_sens$ci_lower[1]),
                     c(multi_feno_p_result$ci_upper[1], multi_feno_p_sens$ci_upper[1])),
  Previous_Attack_IRR = sprintf("%.2f (%.2f-%.2f)",
                                c(multi_prev_p_result$estimate[1], multi_prev_p_sens$estimate[1]),
                                c(multi_prev_p_result$ci_lower[1], multi_prev_p_sens$ci_lower[1]),
                                c(multi_prev_p_result$ci_upper[1], multi_prev_p_sens$ci_upper[1]))
)
colnames(comparison_table_iqr) <- c("Analysis", "N", "Blood Eos IRR (95% CI)", "FeNO IRR (95% CI)", "Previous Attack IRR (95% CI)")
save_table_xlsx(comparison_table_iqr, "Comparison_primary_vs_sensitivity_IQRscaled")

forest_data_comparison_iqr <- rbind(
  data.frame(Predictor = results_table_multi_iqr$Predictor, Analysis = "Primary (All 3 groups)",
             IRR = forest_data_multi_iqr$IRR, CI_lower = forest_data_multi_iqr$CI_lower, CI_upper = forest_data_multi_iqr$CI_upper),
  data.frame(Predictor = results_table_multi_iqr$Predictor, Analysis = "Sensitivity (Hawaiian/Maori only)",
             IRR = c(multi_bec_p_sens$estimate[1], multi_feno_p_sens$estimate[1], multi_prev_p_sens$estimate[1]),
             CI_lower = c(multi_bec_p_sens$ci_lower[1], multi_feno_p_sens$ci_lower[1], multi_prev_p_sens$ci_lower[1]),
             CI_upper = c(multi_bec_p_sens$ci_upper[1], multi_feno_p_sens$ci_upper[1], multi_prev_p_sens$ci_upper[1]))
)
forest_data_comparison_iqr$Predictor <- factor(forest_data_comparison_iqr$Predictor,
                                               levels = rev(unique(forest_data_comparison_iqr$Predictor)))

forest_plot_comparison_iqr <- ggplot(forest_data_comparison_iqr,
                                     aes(x = IRR, y = Predictor, color = Analysis, shape = Analysis)) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "gray50", linewidth = 0.5) +
  geom_errorbarh(aes(xmin = CI_lower, xmax = CI_upper), height = 0,
                 linewidth = 0.8, position = position_dodge(width = 0.5)) +
  geom_point(size = 4, position = position_dodge(width = 0.5)) +
  scale_x_log10(breaks = c(0.1, 0.25, 0.5, 1, 2, 5, 10, 20),
                labels = c("0.1","0.25","0.5","1","2","5","10","20")) +
  scale_color_manual(values = c("Primary (All 3 groups)" = "#0072B2",
                                "Sensitivity (Hawaiian/Maori only)" = "#D55E00")) +
  scale_shape_manual(values = c("Primary (All 3 groups)" = 16,
                                "Sensitivity (Hawaiian/Maori only)" = 18)) +
  labs(x = "\nIncidence Rate Ratio (95% CI)", y = "",
       title = "Risk Factors for Severe Asthma Attacks — IQR-Scaled Biomarkers",
       subtitle = "Comparison: All indigenous groups vs Hawaiian/Pacific Islander and Maori only (complete-case)",
       color = "", shape = "") +
  theme_classic(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 14),
        plot.subtitle = element_text(size = 10, color = "gray30"),
        axis.text.y = element_text(size = 11),
        panel.grid.major.x = element_line(color = "gray90", linewidth = 0.3),
        legend.position = "bottom")
save_ggplot(forest_plot_comparison_iqr, "Forest_plot_comparison_sensitivity_IQRscaled", width = 10, height = 5)

cat("\n========================================\n")
cat("IQR-SCALED MODEL OUTPUTS SAVED TO:", normalizePath(output_dir), "\n")
cat("========================================\n")


library(patchwork)

# ========================================
# 8c-1) UNIVARIABLE SENSITIVITY ANALYSIS
# ========================================

m_bec_p_sens <- glm.nb(
  Number_severe_asthma_attacks_during_followup ~
    BEC_p + offset(log(Follow_up_duration_years)),
  data = Data_Indigenous_cc_sens
)

m_feno_p_sens <- glm.nb(
  Number_severe_asthma_attacks_during_followup ~
    FeNO_p + offset(log(Follow_up_duration_years)),
  data = Data_Indigenous_cc_sens
)

m_prev_p_sens <- glm.nb(
  Number_severe_asthma_attacks_during_followup ~
    Any_severe_attack_previous_12m_0no_1yes +
    offset(log(Follow_up_duration_years)),
  data = Data_Indigenous_cc_sens
)

# Extract IRRs
bec_p_sens_result  <- extract_irr(m_bec_p_sens, "BEC_p")
feno_p_sens_result <- extract_irr(m_feno_p_sens, "FeNO_p")
prev_p_sens_result <- extract_irr(
  m_prev_p_sens,
  "Any_severe_attack_previous_12m_0no_1yes"
)

# ========================================
# 8c-2) FOREST PLOT — UNIVARIABLE COMPARISON
# ========================================

forest_data_univariable_comparison_iqr <- rbind(
  
  data.frame(
    Predictor = results_table_iqr$Predictor,
    Analysis = "Primary (All 3 groups)",
    IRR = c(
      bec_p_result$estimate[1],
      feno_p_result$estimate[1],
      prev_p_result$estimate[1]
    ),
    CI_lower = c(
      bec_p_result$ci_lower[1],
      feno_p_result$ci_lower[1],
      prev_p_result$ci_lower[1]
    ),
    CI_upper = c(
      bec_p_result$ci_upper[1],
      feno_p_result$ci_upper[1],
      prev_p_result$ci_upper[1]
    )
  ),
  
  data.frame(
    Predictor = results_table_iqr$Predictor,
    Analysis = "Sensitivity (Hawaiian/Maori only)",
    IRR = c(
      bec_p_sens_result$estimate[1],
      feno_p_sens_result$estimate[1],
      prev_p_sens_result$estimate[1]
    ),
    CI_lower = c(
      bec_p_sens_result$ci_lower[1],
      feno_p_sens_result$ci_lower[1],
      prev_p_sens_result$ci_lower[1]
    ),
    CI_upper = c(
      bec_p_sens_result$ci_upper[1],
      feno_p_sens_result$ci_upper[1],
      prev_p_sens_result$ci_upper[1]
    )
  )
)

forest_data_univariable_comparison_iqr$Predictor <-
  factor(
    forest_data_univariable_comparison_iqr$Predictor,
    levels = rev(unique(forest_data_univariable_comparison_iqr$Predictor))
  )

forest_plot_iqr <- ggplot(
  forest_data_univariable_comparison_iqr,
  aes(x = IRR, y = Predictor, color = Analysis, shape = Analysis)
) +
  geom_vline(
    xintercept = 1,
    linetype = "dashed",
    color = "gray50",
    linewidth = 0.5
  ) +
  geom_errorbarh(
    aes(xmin = CI_lower, xmax = CI_upper),
    height = 0,
    linewidth = 0.8,
    position = position_dodge(width = 0.5)
  ) +
  geom_point(
    size = 4,
    position = position_dodge(width = 0.5)
  ) +
  scale_x_log10(
    breaks = c(0.1, 0.25, 0.5, 1, 2, 5, 10, 20),
    labels = c("0.1", "0.25", "0.5", "1", "2", "5", "10", "20")
  ) +
  scale_color_manual(
    values = c(
      "Primary (All 3 groups)" = "#0072B2",
      "Sensitivity (Hawaiian/Maori only)" = "#D55E00"
    )
  ) +
  scale_shape_manual(
    values = c(
      "Primary (All 3 groups)" = 16,
      "Sensitivity (Hawaiian/Maori only)" = 18
    )
  ) +
  labs(
    x = "\nIncidence Rate Ratio (95% CI)",
    y = "",
    color = "",
    shape = ""
  ) +
  theme_classic(base_size = 12) +
  theme(
    axis.text.y = element_text(size = 11),
    panel.grid.major.x = element_line(
      color = "gray90",
      linewidth = 0.3
    ),
    legend.position = "bottom"
  )


# Common x-axis scale
common_x_scale <- scale_x_log10(
  breaks = c(0.5, 1, 2, 5, 10, 20),
  labels = c("0.5", "1", "2", "5", "10", "20"),
  limits = c(0.5, 50)
)

forest_plot_final <-
  (forest_plot_iqr +
     labs(title = NULL, subtitle = NULL) +
     common_x_scale) +
  (forest_plot_comparison_iqr +
     labs(title = NULL, subtitle = NULL) +
     common_x_scale +
     theme(
       axis.text.y = element_blank(),
       axis.ticks.y = element_blank()
     )) +
  plot_layout(
    ncol = 2,
    widths = c(1, 1),
    guides = "collect"
  ) +
  plot_annotation(tag_levels = "A") &
  theme(
    plot.tag = element_text(face = "bold", size = 16),
    plot.tag.position = c(0, 1),
    legend.position = "bottom"
  )

forest_plot_final

save_ggplot(forest_plot_final, "Forest_plot_Final", width = 15, height = 5)

