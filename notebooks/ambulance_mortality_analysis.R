rm(list = ls())
Sys.setenv(LANG = "en")

# Evaluating the Effect of Ambulance Arrival on Mortality in Patients with First Hour Quintet Emergencies:
# A retrospective study using MIMIC-IV and MIMIC-IV-ED databases.
## Gina Marie Gerlach


####Set Up######################################################################
library(DBI)
library(RSQLite)
library(dplyr)
library(broom)
library(tidyverse)
library(mice)
library(tableone)
library(tibble)
library(gtable)
library(gt)
library(gtsummary)
library(car)
library(MatchIt)
library(WeightIt)
library(cobalt)
library(flextable)

DB_PATH <- "data/com_mimic_iv.db"
# NOTE: This script requires credentialed access to MIMIC-IV and MIMIC-IV-ED.
# Patient-level data and extracted datasets are not included in this repository.


#####SQL Query##################################################################
con_mimic <- dbConnect(RSQLite::SQLite(), DB_PATH)
dbListTables(con_mimic)

dbExecute(con_mimic, "CREATE INDEX idx_diagnosis_stay_id ON diagnosis (stay_id);")
dbExecute(con_mimic, "CREATE INDEX idx_edstays_stay_id ON edstays (stay_id);")
dbExecute(con_mimic, "CREATE INDEX idx_edstays_hadm_id ON edstays (hadm_id);")
dbExecute(con_mimic, "CREATE INDEX idx_diagnoses_icd_hadm_id ON diagnoses_icd (hadm_id);")
dbExecute(con_mimic, "CREATE INDEX idx_diagnoses_icd_subject_id ON diagnoses_icd (subject_id);")
dbExecute(con_mimic, "CREATE INDEX idx_patients_subject_id ON patients (subject_id);")

query <- "
WITH all_diagnoses AS (
  SELECT 
  d.subject_id,
  ed.hadm_id,
  d.icd_code,
  d.icd_version
  FROM diagnosis d
  INNER JOIN edstays ed ON d.stay_id = ed.stay_id
  
  UNION ALL
  
  SELECT 
  di.subject_id,
  di.hadm_id,
  di.icd_code,
  di.icd_version
  FROM diagnoses_icd di
),

diagnoses_icd_split AS (
  SELECT
  hadm_id,
  subject_id,
  CASE WHEN icd_version = 9 THEN icd_code ELSE NULL END AS icd9_code,
  CASE WHEN icd_version = 10 THEN icd_code ELSE NULL END AS icd10_code
  FROM all_diagnoses
),

cci_comorbid AS (
  SELECT 
  di.subject_id
  , MAX(CASE WHEN
        SUBSTR(icd9_code, 1, 3) IN ('410', '412')
        OR
        SUBSTR(icd10_code, 1, 3) IN ('I21', 'I22')
        OR
        SUBSTR(icd10_code, 1, 4) = 'I252'
        THEN 1
        ELSE 0 END) AS myocardial_infarct
  
  , MAX(CASE WHEN
        SUBSTR(icd9_code, 1, 3) = '428'
        OR
        SUBSTR(
          icd9_code, 1, 5
        ) IN ('39891', '40201', '40211', '40291', '40401', '40403'
              , '40411', '40413', '40491', '40493')
        OR
        SUBSTR(icd9_code, 1, 4) BETWEEN '4254' AND '4259'
        OR
        SUBSTR(icd10_code, 1, 3) IN ('I43', 'I50')
        OR
        SUBSTR(
          icd10_code, 1, 4
        ) IN ('I099', 'I110', 'I130', 'I132', 'I255', 'I420'
              , 'I425', 'I426', 'I427', 'I428', 'I429', 'P290'
        )
        THEN 1
        ELSE 0 END) AS congestive_heart_failure
  
  , MAX(CASE WHEN
        SUBSTR(icd9_code, 1, 3) IN ('440', '441')
        OR
        SUBSTR(
          icd9_code, 1, 4
        ) IN ('0930', '4373', '4471', '5571', '5579', 'V434')
        OR
        SUBSTR(icd9_code, 1, 4) BETWEEN '4431' AND '4439'
        OR
        SUBSTR(icd10_code, 1, 3) IN ('I70', 'I71')
        OR
        SUBSTR(icd10_code, 1, 4) IN ('I731', 'I738', 'I739', 'I771', 'I790'
                                     , 'I792'
                                     , 'K551'
                                     , 'K558'
                                     , 'K559'
                                     , 'Z958'
                                     , 'Z959'
        )
        THEN 1
        ELSE 0 END) AS peripheral_vascular_disease
  
  , MAX(CASE WHEN
        SUBSTR(icd9_code, 1, 3) BETWEEN '430' AND '438'
        OR
        SUBSTR(icd9_code, 1, 5) = '36234'
        OR
        SUBSTR(icd10_code, 1, 3) IN ('G45', 'G46')
        OR
        SUBSTR(icd10_code, 1, 3) BETWEEN 'I60' AND 'I69'
        OR
        SUBSTR(icd10_code, 1, 4) = 'H340'
        THEN 1
        ELSE 0 END) AS cerebrovascular_disease
  
  , MAX(CASE WHEN
        SUBSTR(icd9_code, 1, 3) = '290'
        OR
        SUBSTR(icd9_code, 1, 4) IN ('2941', '3312')
        OR
        SUBSTR(icd10_code, 1, 3) IN ('F00', 'F01', 'F02', 'F03', 'G30')
        OR
        SUBSTR(icd10_code, 1, 4) IN ('F051', 'G311')
        THEN 1
        ELSE 0 END) AS dementia
  
  , MAX(CASE WHEN
        SUBSTR(icd9_code, 1, 3) BETWEEN '490' AND '505'
        OR
        SUBSTR(icd9_code, 1, 4) IN ('4168', '4169', '5064', '5081', '5088')
        OR
        SUBSTR(icd10_code, 1, 3) BETWEEN 'J40' AND 'J47'
        OR
        SUBSTR(icd10_code, 1, 3) BETWEEN 'J60' AND 'J67'
        OR
        SUBSTR(icd10_code, 1, 4) IN ('I278', 'I279', 'J684', 'J701', 'J703')
        THEN 1
        ELSE 0 END) AS chronic_pulmonary_disease
  
  , MAX(CASE WHEN
        SUBSTR(icd9_code, 1, 3) = '725'
        OR
        SUBSTR(icd9_code, 1, 4) IN ('4465', '7100', '7101', '7102', '7103'
                                    , '7104', '7140', '7141', '7142', '7148'
        )
        OR
        SUBSTR(icd10_code, 1, 3) IN ('M05', 'M06', 'M32', 'M33', 'M34')
        OR
        SUBSTR(icd10_code, 1, 4) IN ('M315', 'M351', 'M353', 'M360')
        THEN 1
        ELSE 0 END) AS rheumatic_disease
  
  , MAX(CASE WHEN
        SUBSTR(icd9_code, 1, 3) IN ('531', '532', '533', '534')
        OR
        SUBSTR(icd10_code, 1, 3) IN ('K25', 'K26', 'K27', 'K28')
        THEN 1
        ELSE 0 END) AS peptic_ulcer_disease
  
  , MAX(CASE WHEN
        SUBSTR(icd9_code, 1, 3) IN ('570', '571')
        OR
        SUBSTR(
          icd9_code, 1, 4
        ) IN ('0706', '0709', '5733', '5734', '5738', '5739', 'V427')
        OR
        SUBSTR(
          icd9_code, 1, 5
        ) IN ('07022', '07023', '07032', '07033', '07044', '07054')
        OR
        SUBSTR(icd10_code, 1, 3) IN ('B18', 'K73', 'K74')
        OR
        SUBSTR(
          icd10_code, 1, 4
        ) IN ('K700', 'K701', 'K702', 'K703', 'K709', 'K713'
              , 'K714', 'K715', 'K717', 'K760', 'K762'
              , 'K763', 'K764', 'K768', 'K769', 'Z944')
        THEN 1
        ELSE 0 END) AS mild_liver_disease
  
  , MAX(CASE WHEN
        SUBSTR(
          icd9_code, 1, 4
        ) IN ('2500', '2501', '2502', '2503', '2508', '2509')
        OR
        SUBSTR(
          icd10_code, 1, 4
        ) IN ('E100', 'E101', 'E106', 'E108', 'E109', 'E110', 'E111'
              , 'E116'
              , 'E118'
              , 'E119'
              , 'E120'
              , 'E121'
              , 'E126'
              , 'E128'
              , 'E129'
              , 'E130'
              , 'E131'
              , 'E136'
              , 'E138'
              , 'E139'
              , 'E140'
              , 'E141', 'E146', 'E148', 'E149')
        THEN 1
        ELSE 0 END) AS diabetes_without_cc
  
  , MAX(CASE WHEN
        SUBSTR(icd9_code, 1, 4) IN ('2504', '2505', '2506', '2507')
        OR
        SUBSTR(
          icd10_code, 1, 4
        ) IN ('E102', 'E103', 'E104', 'E105', 'E107', 'E112', 'E113'
              , 'E114'
              , 'E115'
              , 'E117'
              , 'E122'
              , 'E123'
              , 'E124'
              , 'E125'
              , 'E127'
              , 'E132'
              , 'E133'
              , 'E134'
              , 'E135'
              , 'E137'
              , 'E142'
              , 'E143', 'E144', 'E145', 'E147')
        THEN 1
        ELSE 0 END) AS diabetes_with_cc
  
  , MAX(CASE WHEN
        SUBSTR(icd9_code, 1, 3) IN ('342', '343')
        OR
        SUBSTR(icd9_code, 1, 4) IN ('3341', '3440', '3441', '3442'
                                    , '3443', '3444', '3445', '3446', '3449'
        )
        OR
        SUBSTR(icd10_code, 1, 3) IN ('G81', 'G82')
        OR
        SUBSTR(icd10_code, 1, 4) IN ('G041', 'G114', 'G801', 'G802', 'G830'
                                     , 'G831'
                                     , 'G832'
                                     , 'G833'
                                     , 'G834'
                                     , 'G839'
        )
        THEN 1
        ELSE 0 END) AS paraplegia
  
  , MAX(CASE WHEN
        SUBSTR(icd9_code, 1, 3) IN ('582', '585', '586', 'V56')
        OR
        SUBSTR(icd9_code, 1, 4) IN ('5880', 'V420', 'V451')
        OR
        SUBSTR(icd9_code, 1, 4) BETWEEN '5830' AND '5837'
        OR
        SUBSTR(
          icd9_code, 1, 5
        ) IN (
          '40301'
          , '40311'
          , '40391'
          , '40402'
          , '40403'
          , '40412'
          , '40413'
          , '40492'
          , '40493'
        )
        OR
        SUBSTR(icd10_code, 1, 3) IN ('N18', 'N19')
        OR
        SUBSTR(icd10_code, 1, 4) IN ('I120', 'I131', 'N032', 'N033', 'N034'
                                     , 'N035'
                                     , 'N036'
                                     , 'N037'
                                     , 'N052'
                                     , 'N053'
                                     , 'N054'
                                     , 'N055'
                                     , 'N056'
                                     , 'N057'
                                     , 'N250'
                                     , 'Z490'
                                     , 'Z491'
                                     , 'Z492'
                                     , 'Z940'
                                     , 'Z992'
        )
        THEN 1
        ELSE 0 END) AS renal_disease
  
  , MAX(CASE WHEN
        SUBSTR(icd9_code, 1, 3) BETWEEN '140' AND '172'
        OR
        SUBSTR(icd9_code, 1, 4) BETWEEN '1740' AND '1958'
        OR
        SUBSTR(icd9_code, 1, 3) BETWEEN '200' AND '208'
        OR
        SUBSTR(icd9_code, 1, 4) = '2386'
        OR
        SUBSTR(icd10_code, 1, 3) IN ('C43', 'C88')
        OR
        SUBSTR(icd10_code, 1, 3) BETWEEN 'C00' AND 'C26'
        OR
        SUBSTR(icd10_code, 1, 3) BETWEEN 'C30' AND 'C34'
        OR
        SUBSTR(icd10_code, 1, 3) BETWEEN 'C37' AND 'C41'
        OR
        SUBSTR(icd10_code, 1, 3) BETWEEN 'C45' AND 'C58'
        OR
        SUBSTR(icd10_code, 1, 3) BETWEEN 'C60' AND 'C76'
        OR
        SUBSTR(icd10_code, 1, 3) BETWEEN 'C81' AND 'C85'
        OR
        SUBSTR(icd10_code, 1, 3) BETWEEN 'C90' AND 'C97'
        THEN 1
        ELSE 0 END) AS malignant_cancer
  
  , MAX(CASE WHEN
        SUBSTR(icd9_code, 1, 4) IN ('4560', '4561', '4562')
        OR
        SUBSTR(icd9_code, 1, 4) BETWEEN '5722' AND '5728'
        OR
        SUBSTR(
          icd10_code, 1, 4
        ) IN ('I850', 'I859', 'I864', 'I982', 'K704', 'K711'
              , 'K721', 'K729', 'K765', 'K766', 'K767')
        THEN 1
        ELSE 0 END) AS severe_liver_disease
  
  , MAX(CASE WHEN
        SUBSTR(icd9_code, 1, 3) IN ('196', '197', '198', '199')
        OR
        SUBSTR(icd10_code, 1, 3) IN ('C77', 'C78', 'C79', 'C80')
        THEN 1
        ELSE 0 END) AS metastatic_solid_tumor
  
  , MAX(CASE WHEN
        SUBSTR(icd9_code, 1, 3) IN ('042', '043', '044')
        OR
        SUBSTR(icd10_code, 1, 3) IN ('B20', 'B21', 'B22', 'B24')
        THEN 1
        ELSE 0 END) AS aids
  FROM diagnoses_icd_split di
  GROUP BY di.subject_id
),

fhq_patients AS (
  SELECT
  ed.subject_id,
  ed.stay_id,
  ed.hadm_id,
  d.seq_num,
  d.icd_code,
  dicd.long_title AS diagnosis_name,
  CASE
  WHEN d.icd_code IN ('4275', '42741', '42742') 
  OR d.icd_code IN ('I469', 'I462', 'I4901', 'I4902') 
  THEN 'cardiac_arrest'
  WHEN d.icd_code IN ('51881', '51882', '7991') 
  OR d.icd_code IN ('R092', 'J80')
  OR d.icd_code LIKE 'J960%'
  THEN 'severe_respiratory_difficulties'
  WHEN d.icd_code BETWEEN '800' AND '959'
  OR d.icd_code LIKE '958%'
  OR d.icd_code LIKE '959%'
  OR d.icd_code BETWEEN 'S00' AND 'S99'
  OR d.icd_code IN ('T07', 'T1491')
  OR d.icd_code LIKE 'T79%'
  THEN 'severe_trauma'
  WHEN d.icd_code IN ('78650', '78651')
  OR d.icd_code LIKE '410%'
  OR d.icd_code IN ('R079', 'R072', 'I200')
  OR d.icd_code LIKE 'I21%'
  THEN 'chest_pain'
  WHEN d.icd_code = '436'
  OR d.icd_code LIKE '433%1'
  OR d.icd_code LIKE '434%1'
  OR d.icd_code LIKE 'I63%'
  OR d.icd_code LIKE 'I61%'
  OR d.icd_code LIKE 'I60%'
  THEN 'stroke'
  ELSE NULL
  END AS fhq_category
  FROM edstays ed
  LEFT JOIN diagnosis d ON ed.stay_id = d.stay_id
  LEFT JOIN d_icd_diagnoses dicd ON d.icd_code = dicd.icd_code AND d.icd_version = dicd.icd_version
  WHERE 
  (d.icd_code IN ('4275', '42741', '42742') 
    OR d.icd_code IN ('I469', 'I462', 'I4901', 'I4902') 
    OR d.icd_code IN ('51881', '51882', '7991') 
    OR d.icd_code IN ('R092', 'J80')
    OR d.icd_code LIKE 'J960%'
    OR d.icd_code BETWEEN '800' AND '959'
    OR d.icd_code LIKE '958%'
    OR d.icd_code LIKE '959%'
    OR d.icd_code BETWEEN 'S00' AND 'S99'
    OR d.icd_code IN ('T07', 'T1491')
    OR d.icd_code LIKE 'T79%')
  OR d.icd_code IN ('78650', '78651')
  OR d.icd_code LIKE '410%'
  OR d.icd_code IN ('R079', 'R072', 'I200')
  OR d.icd_code LIKE 'I21%'
  OR d.icd_code = '436'
  OR d.icd_code LIKE '433%1'
  OR d.icd_code LIKE '434%1'
  OR d.icd_code LIKE 'I63%'
  OR d.icd_code LIKE 'I61%'
  OR d.icd_code LIKE 'I60%'
)

SELECT 
fp.subject_id,
fp.stay_id,
fp.seq_num,
fp.icd_code,
fp.fhq_category,

CASE WHEN ed.arrival_transport = 'AMBULANCE' THEN 1 ELSE 0 END AS ambulance_arrival,
CASE WHEN adm.hospital_expire_flag = 1 THEN 1 ELSE 0 END AS hospital_mortality,

p.gender,
p.anchor_age,
p.anchor_year,
CAST(SUBSTR(ed.intime,1,4) AS INT) - p.anchor_year + p.anchor_age AS age,
ed.race,
adm.insurance,

t.temperature,
t.heartrate,
t.resprate,
t.o2sat,
t.sbp,
t.dbp,
t.pain,
t.acuity,
t.chiefcomplaint,

ed.disposition,
ed.intime AS ed_intime,
ed.outtime AS ed_outtime,
adm.admittime AS hospital_admittime,
adm.dischtime AS hospital_dischtime,
adm.deathtime,
adm.admission_type,
adm.admission_location,
adm.discharge_location,

COALESCE(cci.myocardial_infarct, 0) AS myocardial_infarct,
COALESCE(cci.congestive_heart_failure, 0) AS congestive_heart_failure,
COALESCE(cci.peripheral_vascular_disease, 0) AS peripheral_vascular_disease,
COALESCE(cci.cerebrovascular_disease, 0) AS cerebrovascular_disease,
COALESCE(cci.dementia, 0) AS dementia,
COALESCE(cci.chronic_pulmonary_disease, 0) AS chronic_pulmonary_disease,
COALESCE(cci.rheumatic_disease, 0) AS rheumatic_disease,
COALESCE(cci.peptic_ulcer_disease, 0) AS peptic_ulcer_disease,
COALESCE(cci.mild_liver_disease, 0) AS mild_liver_disease,
COALESCE(cci.diabetes_without_cc, 0) AS diabetes_without_complications,
COALESCE(cci.diabetes_with_cc, 0) AS diabetes_with_complications,
COALESCE(cci.paraplegia, 0) AS paraplegia,
COALESCE(cci.renal_disease, 0) AS renal_disease,
COALESCE(cci.malignant_cancer, 0) AS malignant_cancer,
COALESCE(cci.severe_liver_disease, 0) AS severe_liver_disease,
COALESCE(cci.metastatic_solid_tumor, 0) AS metastatic_solid_tumor,
COALESCE(cci.aids, 0) AS aids,

CASE 
WHEN (CAST(SUBSTR(ed.intime, 1, 4) AS INT) - p.anchor_year + p.anchor_age) <= 50 THEN 0
WHEN (CAST(SUBSTR(ed.intime, 1, 4) AS INT) - p.anchor_year + p.anchor_age) <= 60 THEN 1
WHEN (CAST(SUBSTR(ed.intime, 1, 4) AS INT) - p.anchor_year + p.anchor_age) <= 70 THEN 2
WHEN (CAST(SUBSTR(ed.intime, 1, 4) AS INT) - p.anchor_year + p.anchor_age) <= 80 THEN 3
ELSE 4 
END AS age_score,

CASE 
WHEN (CAST(SUBSTR(ed.intime, 1, 4) AS INT) - p.anchor_year + p.anchor_age) <= 50 THEN 0
WHEN (CAST(SUBSTR(ed.intime, 1, 4) AS INT) - p.anchor_year + p.anchor_age) <= 60 THEN 1
WHEN (CAST(SUBSTR(ed.intime, 1, 4) AS INT) - p.anchor_year + p.anchor_age) <= 70 THEN 2
WHEN (CAST(SUBSTR(ed.intime, 1, 4) AS INT) - p.anchor_year + p.anchor_age) <= 80 THEN 3
ELSE 4 
END
+ COALESCE(cci.myocardial_infarct, 0)
+ COALESCE(cci.congestive_heart_failure, 0)
+ COALESCE(cci.peripheral_vascular_disease, 0)
+ COALESCE(cci.cerebrovascular_disease, 0)
+ COALESCE(cci.dementia, 0)
+ COALESCE(cci.chronic_pulmonary_disease, 0)
+ COALESCE(cci.rheumatic_disease, 0)
+ COALESCE(cci.peptic_ulcer_disease, 0)
+ CASE 
WHEN COALESCE(cci.severe_liver_disease, 0) > 0 THEN 3
ELSE COALESCE(cci.mild_liver_disease, 0)
END
+ CASE 
WHEN COALESCE(cci.diabetes_with_cc, 0) > 0 THEN 2
ELSE COALESCE(cci.diabetes_without_cc, 0)
END
+ CASE 
WHEN COALESCE(cci.metastatic_solid_tumor, 0) > 0 THEN 6
ELSE 2 * COALESCE(cci.malignant_cancer, 0)
END
+ 2 * COALESCE(cci.paraplegia, 0)
+ 2 * COALESCE(cci.renal_disease, 0)
+ 6 * COALESCE(cci.aids, 0)
AS charlson_comorbidity_index

FROM fhq_patients fp
LEFT JOIN edstays ed ON fp.stay_id = ed.stay_id
LEFT JOIN patients p ON fp.subject_id = p.subject_id
LEFT JOIN triage t ON fp.stay_id = t.stay_id
LEFT JOIN admissions adm ON ed.hadm_id = adm.hadm_id
LEFT JOIN cci_comorbid cci ON fp.subject_id = cci.subject_id
ORDER BY fp.subject_id, ed.intime;"

fhq_data <- dbGetQuery(con_mimic, query)

dbDisconnect(con_mimic)

######Data Cleaning#############################################################

print("Number of Observations After Deduplicating") 
print(length(unique(fhq_data$stay_id)))

question_data <- fhq_data %>% 
    drop_na(gender, age) 
  
print("Number of Observations After Deduplicating and Dropping NA:")
print(length(unique(question_data$stay_id)))


clean_and_transform_fhq_data <- function(fhq_data) {
  clean_data <- fhq_data %>% 
    drop_na(gender, age) %>% 
    mutate(
      stay_id_numeric = as.numeric(as.character(stay_id)),
      across(c(fhq_category, race, chiefcomplaint, disposition, 
               admission_type, admission_location, discharge_location), factor),
      insurance = factor(replace_na(insurance, "Unknown"),
                         levels = c("Private", 
                                    "Medicaid", 
                                    "Medicare", 
                                    "Other", 
                                    "Unknown")),
      gender = factor(ifelse(gender == "M", 1, 0), 
                      levels = c(0, 1), 
                      labels = c("Female", "Male")),
      ambulance_arrival = factor(ambulance_arrival, 
                                 levels = c(0, 1), 
                                 labels = c("No", "Yes")),
      hospital_mortality = factor(hospital_mortality, 
                                  levels = c(0, 1), 
                                  labels = c("No", "Yes")),
      across(c(myocardial_infarct, congestive_heart_failure, peripheral_vascular_disease, 
               cerebrovascular_disease, dementia, chronic_pulmonary_disease, 
               rheumatic_disease, peptic_ulcer_disease, mild_liver_disease, 
               diabetes_without_complications, diabetes_with_complications, 
               paraplegia, renal_disease, malignant_cancer, severe_liver_disease, 
               metastatic_solid_tumor, aids),
             ~ factor(.x, levels = c(0, 1), labels = c("No", "Yes")))
    )
  
  processed_data <- clean_data %>% 
    mutate(
      hospital_admission = factor(ifelse(!is.na(hospital_admittime), 1, 0),
                                  levels = c(0, 1),
                                  labels = c("ED Only", "Hospital Admission")),
      
      ed_mortality = factor(ifelse(disposition == "EXPIRED" & hospital_mortality == "No", 1, 0),
                            levels = c(0, 1), 
                            labels = c("No", "Yes")),
      
      all_mortality = factor(ifelse(disposition == "EXPIRED" | hospital_mortality == "Yes", 1, 0),
                             levels = c(0, 1),
                             labels = c("No", "Yes")),
      acuity = factor(acuity, levels = 1:5, ordered = FALSE),
      pain = factor(pain, levels = 0:10, ordered = FALSE),
    )
  
  first_stay_data <- processed_data %>%
    group_by(subject_id) %>%
    mutate(
      min_stay_id = min(stay_id_numeric, na.rm = TRUE),
      is_first_stay = factor(ifelse(stay_id_numeric == min_stay_id, 1, 0),
                             levels = c(0, 1),
                             labels = c("Subsequent Stay", "First Stay"))
    ) %>%
    select(-min_stay_id) %>%
    ungroup()
  
  pivot_data <- first_stay_data %>%
    group_by(subject_id, stay_id) %>%
    slice(1) %>%
    ungroup() %>%
    mutate(
      fhq_category_value = as.character(fhq_category)
    ) %>%
    pivot_wider(
      names_from = fhq_category_value,
      values_from = fhq_category_value,
      names_prefix = "fhq_",
      values_fn = ~ 1,        
      values_fill = 0        
    ) %>%
    mutate(
      across(starts_with("fhq_"), 
             ~ factor(.x, levels = c(0, 1), labels = c("No", "Yes")))
    ) 
  
  fhq_grouped_data <- pivot_data %>%
    mutate(
      fhq_grouped = case_when(
        fhq_severe_trauma == "Yes" ~ "Severe Trauma",
        fhq_stroke == "Yes" ~ "Stroke",
        fhq_chest_pain == "Yes" ~ "Chest Pain",
        fhq_severe_respiratory_difficulties == "Yes" ~ "Severe Respiratory Difficulty",
        fhq_cardiac_arrest == "Yes" ~ "Cardiac Arrest",
      ),
      fhq_grouped = factor(fhq_grouped, levels = c("Severe Trauma", "Chest Pain",
                                                   "Stroke", "Severe Respiratory Difficulty", 
                                                   "Cardiac Arrest"))
    )
  
  white_patterns <- c("WHITE", "WHITE -", "PORTUGUESE", "WHITE - BRAZILIAN", "WHITE - EASTERN EUROPEAN")
  black_patterns <- c("BLACK/", "AFRICAN")
  hispanic_patterns <- c("HISPANIC", "LATINO")
  asian_patterns <- c("ASIAN")
  
  race_grouped_data <- fhq_grouped_data %>%
    mutate(
      race_grouped = case_when(
        grepl(paste(white_patterns, collapse="|"), race) ~ "White",
        grepl(paste(black_patterns, collapse="|"), race) ~ "Black/African American",
        grepl(paste(hispanic_patterns, collapse="|"), race) ~ "Hispanic/Latino",
        grepl(paste(asian_patterns, collapse="|"), race) ~ "Asian",
        TRUE ~ "Other/Unknown"
      ),
      race_grouped = factor(race_grouped, levels = c("White", "Black/African American", 
                                                     "Hispanic/Latino", "Asian", 
                                                     "Other/Unknown"))
    )
  
  comorbidities_lists <- list(
    cardio_comorbidities = c("congestive_heart_failure", "peripheral_vascular_disease", "cerebrovascular_disease"),
    pulmonary_comorbidities = c("chronic_pulmonary_disease"),
    neuro_comorbidities = c("dementia", "paraplegia"),
    gi_liver_comorbidities = c("peptic_ulcer_disease", "mild_liver_disease", "severe_liver_disease"),
    diabetes_comorbidities = c("diabetes_without_complications", "diabetes_with_complications"),
    cancer_comorbidities = c("malignant_cancer", "metastatic_solid_tumor"),
    autoimmune_other_comorbidities = c("rheumatic_disease", "aids")
  )
  
  comorbid_data <- race_grouped_data %>%
    mutate(
      cardio_comorbidities = factor(if_any(all_of(comorbidities_lists$cardio_comorbidities), ~ . == "Yes"), levels = c(FALSE, TRUE), labels = c("No", "Yes")),
      pulmonary_comorbidities = factor(if_any(all_of(comorbidities_lists$pulmonary_comorbidities), ~ . == "Yes"), levels = c(FALSE, TRUE), labels = c("No", "Yes")),
      neuro_comorbidities = factor(if_any(all_of(comorbidities_lists$neuro_comorbidities), ~ . == "Yes"), levels = c(FALSE, TRUE), labels = c("No", "Yes")),
      gi_liver_comorbidities = factor(if_any(all_of(comorbidities_lists$gi_liver_comorbidities), ~ . == "Yes"), levels = c(FALSE, TRUE), labels = c("No", "Yes")),
      diabetes_comorbidities = factor(if_any(all_of(comorbidities_lists$diabetes_comorbidities), ~ . == "Yes"), levels = c(FALSE, TRUE), labels = c("No", "Yes")),
      renal_comorbidities = renal_disease,
      cancer_comorbidities = factor(if_any(all_of(comorbidities_lists$cancer_comorbidities), ~ . == "Yes"), levels = c(FALSE, TRUE), labels = c("No", "Yes")),
      autoimmune_other_comorbidities = factor(if_any(all_of(comorbidities_lists$autoimmune_other_comorbidities), ~ . == "Yes"), levels = c(FALSE, TRUE), labels = c("No", "Yes"))
    )
  
  comorbid_grouped_data <- comorbid_data %>%
    mutate(
      comorbidity_grouped = case_when(
        cardio_comorbidities == "Yes" ~ "Cardiovascular",
        pulmonary_comorbidities == "Yes" ~ "Pulmonary",
        neuro_comorbidities == "Yes" ~ "Neurologic",
        gi_liver_comorbidities == "Yes" ~ "GI / Liver",
        diabetes_comorbidities == "Yes" ~ "Diabetes",
        renal_comorbidities == "Yes" ~ "Renal",
        cancer_comorbidities == "Yes" ~ "Cancer",
        autoimmune_other_comorbidities == "Yes" ~ "Autoimmune / Other",
        TRUE ~ "None"
      ),
      comorbidity_grouped = factor(comorbidity_grouped, levels = c("None", "Cardiovascular", 
                                                                   "Pulmonary", "Neurologic", 
                                                                   "GI / Liver", "Diabetes", 
                                                                   "Renal", "Cancer", 
                                                                   "Autoimmune / Other"))
    )
  
  final_data <- comorbid_grouped_data %>%
    select(subject_id, stay_id, age, gender, race_grouped,
           charlson_comorbidity_index, acuity,
           insurance, ambulance_arrival, starts_with("fhq_"), fhq_grouped, 
           hospital_admission, is_first_stay, ed_mortality, hospital_mortality, all_mortality,
           temperature, heartrate, resprate, o2sat, sbp, dbp, pain,
           comorbidity_grouped,
           myocardial_infarct, congestive_heart_failure, peripheral_vascular_disease, 
           cerebrovascular_disease, dementia, chronic_pulmonary_disease, 
           rheumatic_disease, peptic_ulcer_disease, mild_liver_disease, 
           diabetes_without_complications, diabetes_with_complications, 
           paraplegia, renal_disease, malignant_cancer, severe_liver_disease, 
           metastatic_solid_tumor, aids,
           cardio_comorbidities, pulmonary_comorbidities, neuro_comorbidities,
           gi_liver_comorbidities, diabetes_comorbidities, renal_comorbidities,
           cancer_comorbidities, autoimmune_other_comorbidities,
           -race, -fhq_category)
  
  return(final_data)
}
clean_fhq_data <- clean_and_transform_fhq_data(fhq_data)

#######Missing Data#############################################################
print("Variables with Missing Data and Percentages")
missing_pct <- colSums(is.na(clean_fhq_data)) / nrow(clean_fhq_data) * 100
print(missing_pct[c("acuity", "temperature", "heartrate", "resprate", "o2sat", "sbp", "dbp", "pain")])

clean_variable <- function(data, var, lower = -Inf, upper = Inf, breaks = 50, xlim = NULL, make_factor = FALSE, factor_levels = NULL){
  cat("\n\n---", var, "---\n")
  var_data <- data[[var]]
  
  summary(var_data)
  
  outlier_flag <- var_data < lower | var_data > upper
  print(table(outlier_flag, useNA = "ifany"))
  
  data[[var]] <- ifelse(outlier_flag, NA, var_data)
  
  pct_missing <- sum(is.na(data[[var]])) / nrow(data) * 100
  cat(sprintf("%% missing: %.2f%%\n", pct_missing))

  hist(data[[var]], breaks = breaks, xlim = xlim, main = var)
  
  if (make_factor) {
    data[[var]] <- factor(data[[var]], levels = factor_levels, ordered = TRUE)
    print(levels(data[[var]]))
  }
  
  return(data)
}

clean_fhq_data <- clean_variable(clean_fhq_data, "temperature", lower = 93, upper = 107, breaks = 100, xlim = c(90,110))
clean_fhq_data <- clean_variable(clean_fhq_data, "heartrate", lower = 30, upper = 250, breaks = 100, xlim = c(25,250))
clean_fhq_data <- clean_variable(clean_fhq_data, "resprate", lower = 6, upper = 40, breaks = 50, xlim = c(6,40))
clean_fhq_data <- clean_variable(clean_fhq_data, "o2sat", lower = 50, upper = 100, breaks = 1000, xlim = c(50,100))
clean_fhq_data <- clean_variable(clean_fhq_data, "sbp", lower = 70, upper = 250, breaks = 50, xlim = c(70,250))
clean_fhq_data <- clean_variable(clean_fhq_data, "dbp", lower = 40, upper = 130, breaks = 50, xlim = c(40,130))

summary(clean_fhq_data$acuity)
summary(clean_fhq_data$pain)

# All variables <11% missing. Use predictive mean matching for cont. variables 
# proportional odds logistic regression for ordinal variables

########Imputation##############################################################

variables <- c("acuity", "temperature", "heartrate", "resprate", "o2sat", "sbp", "dbp", "pain")
methods <- c(
  "polr",  # acuity
  "pmm",   # temperature
  "pmm",   # heartrate
  "pmm",   # resprate
  "pmm",   # o2sat
  "pmm",   # sbp
  "pmm",   # dbp
  "polr"   # pain
)

final_fhq_data <- clean_fhq_data #checkpoint

set.seed(123)
imputed_data <- mice(clean_fhq_data[, variables], 
                     m = 5, 
                     method = methods)

complete_imputed_data <- complete(imputed_data, 1)

for (var in variables) {
  missing_rows <- is.na(final_fhq_data[, var])
  final_fhq_data[missing_rows, var] <- complete_imputed_data[missing_rows, var]
}

print("Missing Values BEFORE Imputation:") 
print(colSums(is.na(clean_fhq_data[, variables])))

print("Missing Values AFTER Imputation:")
print(colSums(is.na(final_fhq_data[, variables])))

#########Table 1################################################################
# Table1 - baseline characteristics and ambulance arrival status

table1 <- final_fhq_data %>%  
  tbl_summary(
    by = ambulance_arrival, 
    include = c(gender, age, race_grouped, insurance,
                fhq_grouped, comorbidity_grouped, charlson_comorbidity_index),
    label = list(
      gender ~ "Gender",
      age ~ "Age",
      race_grouped ~ "Race",
      insurance ~ "Insurance",
      fhq_grouped ~ "FHQ Condition",
      comorbidity_grouped ~ "Comorbidity Groups",
      charlson_comorbidity_index ~ "Charlson Comorbidity Index"
    )
  ) %>% 
  add_overall() %>% 
  add_p() %>% 
  modify_spanning_header(c("stat_1", "stat_2") ~ "**Arrived by Ambulance**") %>% 
  modify_header(label ~ "**Variable**") %>% 
  bold_labels()

print(table1)

##########Statistical Analysis##################################################
## Propensity Score Matching
psm_model <- glm(ambulance_arrival ~ age + gender + race_grouped + insurance + 
                  fhq_grouped + comorbidity_grouped + charlson_comorbidity_index + 
                  temperature + heartrate + resprate + o2sat + sbp + dbp + pain + acuity,
                data = final_fhq_data, family = binomial)

m_out <- matchit(ambulance_arrival ~ age + gender + race_grouped + insurance + 
                   fhq_grouped + comorbidity_grouped + charlson_comorbidity_index + 
                   temperature + heartrate + resprate + o2sat + sbp + dbp + pain + acuity,
                 data = final_fhq_data, method = "nearest", caliper = 0.1)
matched_data <- match.data(m_out)

summary(m_out)
bal.tab(m_out)
love.plot(m_out)
love.plot(m_out, binary = "std", continuous = "std")

matched_model <- glm(all_mortality ~ ambulance_arrival + age + gender + race_grouped +
                       insurance + temperature + heartrate + resprate + o2sat + sbp + dbp + 
                       pain + acuity + comorbidity_grouped,
                     data = matched_data, family = binomial)
summary(matched_model)


## Univariate Logistic Regression
uni_model <- glm(all_mortality ~ ambulance_arrival,
                 data = final_fhq_data,
                 family = binomial)

summary(uni_model)
confint(uni_model)

## Multivariate Logistic Regression Models
# Model 1: Demographics
model1 <- glm(all_mortality ~ ambulance_arrival + age + gender + race_grouped + insurance,
              data = final_fhq_data,
              family = binomial)

summary(model1)
confint(model1)

# Model 2: Model 1 + vitals + acuity + pain
model2 <- glm(all_mortality ~ ambulance_arrival + age + gender + race_grouped +
                insurance + temperature + heartrate + resprate + o2sat + sbp + dbp + pain + acuity,
              data = final_fhq_data,
              family = binomial)

summary(model2)
confint(model2)

# Model 3: Model 2 + comorbidities

# First compared different ways to model comorbidities, but decided on grouped
# comorbidities because it has good multicoliniarity/fit compared to the other
# models and is simpler to interpret. 

#other models code:
{  model3_all <- glm(all_mortality ~ ambulance_arrival + age + gender + race_grouped +
                insurance + temperature + heartrate + resprate + o2sat + sbp + dbp + pain + acuity +
                myocardial_infarct + congestive_heart_failure + peripheral_vascular_disease +
                cerebrovascular_disease + dementia + chronic_pulmonary_disease + rheumatic_disease +
                peptic_ulcer_disease + mild_liver_disease + diabetes_without_complications +
                diabetes_with_complications + paraplegia + renal_disease + malignant_cancer +
                severe_liver_disease + metastatic_solid_tumor + aids,
              data = final_fhq_data,
              family = binomial)

summary(model3_all)
vif(model3_all)
AIC(model3_all)

model3_cci <- glm(all_mortality ~ ambulance_arrival + age + gender + race_grouped +
                 insurance + temperature + heartrate + resprate + o2sat + sbp + dbp + pain + acuity +
                 charlson_comorbidity_index,
               data = final_fhq_data,
               family = binomial)
summary(model3_cci)
vif(model3_cci)
AIC(model3_cci)
}

model3_groups <- glm(all_mortality ~ ambulance_arrival + age + gender + race_grouped +
                       insurance + temperature + heartrate + resprate + o2sat + sbp + dbp + pain + acuity +
                       comorbidity_grouped,
                     data = final_fhq_data,
                     family = binomial)

summary(model3_groups)
confint(model3_groups)
vif(model3_groups)
AIC(model3_groups)

## Interaction Term Analysis
# All Based on Model 3

# Interaction with FHQ category
interaction_model1 <- glm(all_mortality ~ ambulance_arrival*fhq_grouped + age + gender + 
                            race_grouped + insurance + temperature + heartrate + resprate + 
                            o2sat + sbp + dbp + pain + acuity + comorbidity_grouped,
                          data = final_fhq_data, family = binomial)
summary(interaction_model1)

# Interaction with age
interaction_model2 <- glm(all_mortality ~ ambulance_arrival*age + gender + race_grouped + 
                            insurance + temperature + heartrate + resprate + o2sat + sbp + 
                            dbp + pain + acuity + comorbidity_grouped,
                          data = final_fhq_data, family = binomial)
summary(interaction_model2)

# Interaction with acuity
interaction_model3 <- glm(all_mortality ~ ambulance_arrival*acuity + age + gender + 
                            race_grouped + insurance + temperature + heartrate + resprate + 
                            o2sat + sbp + dbp + pain + comorbidity_grouped,
                          data = final_fhq_data, family = binomial)
summary(interaction_model3)

## Sensitivity Analysis:

# FHQ Condition Subgroups
severe_trauma_data <- subset(final_fhq_data, fhq_severe_trauma == "Yes")
severe_trauma_data <- droplevels(severe_trauma_data)

model_severe_trauma <- glm(all_mortality ~ ambulance_arrival + age + gender + race_grouped +
                             insurance + temperature + heartrate + resprate + o2sat + sbp + dbp +
                             pain + acuity + comorbidity_grouped,
                           data = severe_trauma_data,
                           family = binomial)
summary(model_severe_trauma)

chest_pain_data <- subset(final_fhq_data, fhq_chest_pain == "Yes")
chest_pain_data <- droplevels(chest_pain_data)

model_chest_pain <- glm(all_mortality ~ ambulance_arrival + age + gender + race_grouped +
                             insurance + temperature + heartrate + resprate + o2sat + sbp + dbp +
                             pain + acuity + comorbidity_grouped,
                           data = chest_pain_data,
                           family = binomial)
summary(model_chest_pain)

stroke_data <- subset(final_fhq_data, fhq_stroke == "Yes")
stroke_data <- droplevels(stroke_data)

model_stroke <- glm(all_mortality ~ ambulance_arrival + age + gender + race_grouped +
                          insurance + temperature + heartrate + resprate + o2sat + sbp + dbp +
                          pain + acuity,
                        data = stroke_data,
                        family = binomial)

factor_vars <- c("ambulance_arrival", "gender", "race_grouped", 
                 "insurance", "acuity", "comorbidity_grouped")

for (var in factor_vars) {
  if (is.factor(stroke_data[[var]])) {
    cat(var, "has", length(levels(stroke_data[[var]])), "levels:", 
        paste(levels(stroke_data[[var]]), collapse=", "), "\n")
  } else {
    cat(var, "is not a factor\n")
  }
}

summary(model_stroke)

severe_respiratory_difficulties_data <- subset(final_fhq_data, fhq_severe_respiratory_difficulties == "Yes")
severe_respiratory_difficulties_data <- droplevels(severe_respiratory_difficulties_data)

model_severe_respiratory_difficulties <- glm(all_mortality ~ ambulance_arrival + age + gender + race_grouped +
                          insurance + temperature + heartrate + resprate + o2sat + sbp + dbp +
                          pain + acuity + comorbidity_grouped,
                        data = severe_respiratory_difficulties_data,
                        family = binomial)
summary(model_severe_respiratory_difficulties)

cardiac_arrest_data <- subset(final_fhq_data, fhq_cardiac_arrest == "Yes")
cardiac_arrest_data <- droplevels(cardiac_arrest_data)

model_cardiac_arrest <- glm(all_mortality ~ ambulance_arrival + age + gender + race_grouped +
                                               insurance + temperature + heartrate + resprate + o2sat + sbp + dbp +
                                               pain + acuity + comorbidity_grouped,
                                             data = cardiac_arrest_data,
                                             family = binomial)
summary(model_cardiac_arrest)


# Age subgroups
elderly_data <- subset(final_fhq_data, age >= 65)
younger_data <- subset(final_fhq_data, age < 65)

model_elderly <- glm(all_mortality ~ ambulance_arrival + gender + race_grouped +
                       insurance + temperature + heartrate + resprate + o2sat + sbp + dbp +
                       pain + acuity + comorbidity_grouped,
                     data = elderly_data, family = binomial)
summary(model_elderly)

model_younger <- glm(all_mortality ~ ambulance_arrival + age + gender + race_grouped +
                       insurance + temperature + heartrate + resprate + o2sat + sbp + dbp +
                       pain + acuity + comorbidity_grouped,
                     data = younger_data, family = binomial)
summary(model_younger)

# Acuity Subgroup
high_acuity_data <- subset(final_fhq_data, as.numeric(as.character(acuity)) <= 2)
low_acuity_data <- subset(final_fhq_data, as.numeric(as.character(acuity)) > 2)

model_high_acuity <- glm(all_mortality ~ ambulance_arrival + age + gender + race_grouped +
                           insurance + temperature + heartrate + resprate + o2sat + sbp + dbp +
                           pain + comorbidity_grouped,
                         data = high_acuity_data, family = binomial)
summary(model_high_acuity)

model_low_acuity <- glm(all_mortality ~ ambulance_arrival + age + gender + race_grouped +
                          insurance + temperature + heartrate + resprate + o2sat + sbp + dbp +
                          pain + comorbidity_grouped, 
                        data = low_acuity_data, family = binomial)
summary(model_low_acuity)

# Insurance Subgroup (approximating socioeconomic status)
private_ins_data <- subset(final_fhq_data, insurance == "Private")
public_ins_data <- subset(final_fhq_data, insurance %in% c("Medicaid", "Medicare"))

model_private_ins <- glm(all_mortality ~ ambulance_arrival + age + gender + race_grouped +
                           temperature + heartrate + resprate + o2sat + sbp + dbp +
                           pain + acuity + comorbidity_grouped,
                         data = private_ins_data, family = binomial)
summary(model_private_ins)

model_public_ins <- glm(all_mortality ~ ambulance_arrival + age + gender + race_grouped +
                          temperature + heartrate + resprate + o2sat + sbp + dbp +
                          pain + acuity + comorbidity_grouped,
                        data = public_ins_data, family = binomial)

summary(model_public_ins)