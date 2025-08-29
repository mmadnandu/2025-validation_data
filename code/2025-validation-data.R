#####################################################################
# Delirium Screening Algorithm (Anirban's model) - Mayo Data
# Retraining algorithm using 2018 - 2023 years data
# Md Mohiuddin Adnan
# Date: 06/01/2024
#####################################################################

#############################
# Import required libraries
#############################

# library(bit64)
# library(tidyverse)
# Load required packages
if (!require("pacman")) install.packages("pacman")
pacman::p_load(udp,glue,DBI,readxl, xlsx,tidyverse,bit64)
# Set working directory
setwd("/projects/cshcd/kern24/s213735.Proton/Adnan/Delirium Screening Algorithm/2018-2023_Train_Data")
# connect with udp
edt4p <- udp::udp_connect("edt4p")
on.exit(dbDisconnect(edt4p))


#############################
# icu data
#############################

# query for icu data
icu_query = paste0(
  "SELECT S.ADMIT_DTM,
S.DISCHARGE_DTM,
S.LOCATION_BED_TYPE,
S.LOCATION_SITE_NAME,
S.PATIENT_AGE_AT_EVENT,
S.EVENT_DTM,
S.EVENT_END_DTM,
S.EVENT_TYPE_DK,
S.PATIENT_PROCESS_TYPE,
S.EVENT_LENGTH_OF_STAY_MINUTES,
S.VISIT_LENGTH_OF_STAY_MINUTES,
S.REASON_FOR_VISIT,
SOR.ADMIT_SOURCE_DESCRIPTION,
TY.ADMIT_TYPE_DESCRIPTION,
EV.EVENT_TYPE_DESCRIPTION,
ID.PATIENT_CLINIC_NUMBER,
S.PATIENT_DK,
ID.PATIENT_GENDER_NAME,
ID.PATIENT_ETHNICITY_NAME,
ID.PATIENT_RACE_NAME,
ID.PATIENT_MARITAL_STATUS_NAME
FROM EDTWH.FACT_ADMIT_DISCHARGE_TRANSFER_LOCATION S
LEFT JOIN EDTWH.DIM_PATIENT ID 
ON S.PATIENT_DK = ID.PATIENT_DK
LEFT JOIN EDTWH.DIM_ADMIT_SOURCE SOR
ON S.ADMIT_SOURCE_DK = SOR.ADMIT_SOURCE_DK
LEFT JOIN EDTWH.DIM_ADMIT_TYPE TY
ON S.ADMIT_TYPE_DK = TY.ADMIT_TYPE_DK
LEFT JOIN EDTWH.DIM_ADMIT_DISCHARGE_TRANSFER_EVENT_TYPE EV
ON S.EVENT_TYPE_DK = EV.EVENT_TYPE_DK

WHERE
S.LOCATION_SITE_NAME like '%RST%'
AND
S.DISCHARGE_DTM <  {d '2023-12-31'}
AND 
S.ADMIT_DTM > {d '2018-01-01'}
AND
S.LOCATION_BED_TYPE in ('ICU')"
)

# get icu data
icu_data = dbGetQuery(edt4p, icu_query)
saveRDS(icu_data,"data/icu_data.rds")

# get patients' clinic number
PATIENT_CLINIC_NUMBER = as.integer64(unique(icu_data$PATIENT_CLINIC_NUMBER))
# get patients' DK
PATIENT_DK = as.integer64(unique(icu_data$PATIENT_DK))

# Constructing PATIENT_CLINIC_NUMBER string
patient_clinic_numbers <- paste0("'", PATIENT_CLINIC_NUMBER, "'", collapse = ", ")
# Constructing PATIENT_CLINIC_NUMBER string
PATIENT_DK <- paste0("'", PATIENT_DK, "'", collapse = ", ")

# get patient clinic number corresponding to patient_dk
PATIENT_DK_CLINIC = icu_data %>%
  select(PATIENT_DK,PATIENT_CLINIC_NUMBER) %>%
  unique()

# save the unique MCN for further use 
write.csv(PATIENT_CLINIC_NUMBER, "data/PATIENT_CLINIC_NUMBER.csv")

#############################
# FLOWSHEET 
#############################

flowsheet_query <- paste0("SELECT FLOW.PATIENT_DK, FLOW.FLOWSHEET_ASSESSMENT_DTM, FLOW.FLOWSHEET_SUBTYPE_DESCRIPTION, FLOWSHEET_SUBTYPE_CODE, FLOW.FLOWSHEET_RESULT_TXT
FROM EDTWH.FACT_FLOWSHEETS FLOW
WHERE FLOW.PATIENT_DK in (", paste(PATIENT_DK, collapse = ","), ") AND
FLOW.FLOWSHEET_ASSESSMENT_DTM <  {d '2019-12-31'} AND 
FLOW.FLOWSHEET_ASSESSMENT_DTM > {d '2019-01-01'} ")
# get CAM-ICU data
flowsheet_data_2019 = dbGetQuery(edt4p, flowsheet_query)
saveRDS(flowsheet_data_2019,"data/flowsheet_data_2019.rds")


#############################
# CAM-ICU 
#############################

# # query for CAM-ICU
# cam_icu_query = paste0(
#   "SELECT DISTINCT FLOW.PATIENT_DK, ID.PATIENT_CLINIC_NUMBER, FLOW.PATIENT_AGE_AT_EVENT, FLOW.FLOWSHEET_ASSESSMENT_DTM, FLOW.FLOWSHEET_SUBTYPE_DESCRIPTION, FLOW.FLOWSHEET_RESULT_TXT
# FROM EDTWH.FACT_FLOWSHEETS FLOW 
# LEFT JOIN EDTWH.DIM_PATIENT ID
# ON FLOW.PATIENT_DK = ID.PATIENT_DK
# WHERE (FLOW.FLOWSHEET_SUBTYPE_DESCRIPTION LIKE '%CAM-ICU%') AND (FLOW.FLOWSHEET_ASSESSMENT_DTM BETWEEN '2024-01-01 00:00:00' AND '2024-05-31 23:59:59') AND
# FLOW.PATIENT_DK in (", PATIENT_DK, ")")
# # get CAM-ICU data
# cam_icu = dbGetQuery(edt4p, cam_icu_query)

cam_icu_edit = flowsheet_data %>%
  filter(FLOWSHEET_SUBTYPE_DESCRIPTION == "Overall CAM-ICU") %>%
  distinct() %>%
  left_join(PATIENT_DK_CLINIC, by = "PATIENT_DK") %>%
  rename(MCN = PATIENT_CLINIC_NUMBER) %>%
  select(-c(PATIENT_DK,FLOWSHEET_SUBTYPE_CODE))


saveRDS(cam_icu_edit,"data/cam_icu.rds")



############
## Height
############

# filter height data
height = flowsheet_data %>%
  filter(FLOWSHEET_SUBTYPE_DESCRIPTION == "Height (cm)")%>%
  left_join(PATIENT_DK_CLINIC, by = "PATIENT_DK") %>%
  select(MCN = PATIENT_CLINIC_NUMBER,ASSESSMENT_DTM = FLOWSHEET_ASSESSMENT_DTM, RESULT = FLOWSHEET_RESULT_TXT) %>%
  mutate(RESULT = as.numeric(RESULT) ,ASSESSMENT_NAME = "height", RESULT_UNITS = "cm")

# get mean height
mean_height = height %>%
  group_by(MCN) %>%
  summarize(mean_RESULT = mean(RESULT))

# replace mean height into height data
height = height %>%
  left_join(mean_height, by = "MCN") %>%
  select(-RESULT) %>%
  rename(RESULT = mean_RESULT)

# Calculate the 1st and 99th percentiles
percentiles <- quantile(height$RESULT, probs = c(0.01, 0.99), na.rm = TRUE)
lower_bound <- percentiles[1]
upper_bound <- percentiles[2]

# Filter based on calculated percentiles and remove NAs
height_data <- height %>%
  filter(!is.na(RESULT)) %>%
  filter(RESULT >= lower_bound & RESULT <= upper_bound) %>%
  distinct()

saveRDS(height,"data/Raw data/vitals/height.rds")


############
## Weight
############

# filter weight data
weight_data = flowsheet_data %>%
  filter(FLOWSHEET_SUBTYPE_CODE == 14) %>%
  left_join(PATIENT_DK_CLINIC, by = "PATIENT_DK") %>%
  select(MCN = PATIENT_CLINIC_NUMBER,ASSESSMENT_DTM = FLOWSHEET_ASSESSMENT_DTM, RESULT = FLOWSHEET_RESULT_TXT) %>%
  mutate(RESULT = as.numeric(RESULT) ,ASSESSMENT_NAME = "weight", RESULT_UNITS = "")

# Calculate the 1st and 99th percentiles
percentiles <- quantile(weight_data$RESULT, probs = c(0.01, 0.99), na.rm = TRUE)
lower_bound <- percentiles[1]
upper_bound <- percentiles[2]

# Filter based on calculated percentiles and remove NAs
weight <- weight_data %>%
  filter(!is.na(RESULT)) %>%
  filter(RESULT >= lower_bound & RESULT <= upper_bound) %>%
  distinct()

saveRDS(weight,"data/Raw data/vitals/weight.rds")

############
## SpO2
############

# filter weight data
SpO2 = flowsheet_data %>%
  filter(FLOWSHEET_SUBTYPE_DESCRIPTION == "SpO2") %>%
  left_join(PATIENT_DK_CLINIC, by = "PATIENT_DK") %>%
  select(MCN = PATIENT_CLINIC_NUMBER,ASSESSMENT_DTM = FLOWSHEET_ASSESSMENT_DTM, RESULT = FLOWSHEET_RESULT_TXT) %>%
  mutate(RESULT = as.numeric(RESULT) ,ASSESSMENT_NAME = "SpO2", RESULT_UNITS = "")

saveRDS(SpO2,"data/vitals/SpO2.rds")

############
## Heart Rate
############

# filter HR data
HR_data = flowsheet_data %>%
  filter(FLOWSHEET_SUBTYPE_DESCRIPTION == "Heart Rate") %>%
  left_join(PATIENT_DK_CLINIC, by = "PATIENT_DK") %>%
  select(MCN = PATIENT_CLINIC_NUMBER,ASSESSMENT_DTM = FLOWSHEET_ASSESSMENT_DTM, RESULT = FLOWSHEET_RESULT_TXT) %>%
  mutate(RESULT = as.numeric(RESULT) ,ASSESSMENT_NAME = "HR", RESULT_UNITS = "")

summary(HR_data$RESULT)

# Calculate the 1st and 99th percentiles
percentiles <- quantile(HR_data$RESULT, probs = c(0.01, 0.99), na.rm = TRUE)
lower_bound <- percentiles[1]
upper_bound <- percentiles[2]

# Filter based on calculated percentiles and remove NAs
HR <- HR_data %>%
  filter(!is.na(RESULT)) %>%
  filter(RESULT >= lower_bound & RESULT <= upper_bound) %>%
  distinct()

saveRDS(HR,"data/Raw data/vitals/HR.rds")


############
## Temp
############

# filter weight data
Temp_data = flowsheet_data %>%
  filter(FLOWSHEET_SUBTYPE_CODE == 6) %>%
  left_join(PATIENT_DK_CLINIC, by = "PATIENT_DK") %>%
  select(MCN = PATIENT_CLINIC_NUMBER,ASSESSMENT_DTM = FLOWSHEET_ASSESSMENT_DTM, RESULT = FLOWSHEET_RESULT_TXT) %>%
  mutate(RESULT = as.numeric(RESULT) ,ASSESSMENT_NAME = "Temp", RESULT_UNITS = "")

# Calculate the 1st and 99th percentiles
percentiles <- quantile(Temp_data$RESULT, probs = c(0.01, 0.99), na.rm = TRUE)
lower_bound <- percentiles[1]
upper_bound <- percentiles[2]

# Filter based on calculated percentiles and remove NAs
Temp <- Temp_data %>%
  filter(!is.na(RESULT)) %>%
  filter(RESULT >= lower_bound & RESULT <= upper_bound) %>%
  distinct()

saveRDS(Temp,"data/Raw data/vitals/Temp.rds")

#############################
# LAB 
#############################

# query for LAB
lab_query = paste0(
  "SELECT distinct
S.LAB_COLLECTION_DTM,
S.LAB_RESULT_DTM,
S.RESULT_TXT,
S.RESULT_VAL,
SOR.LAB_TEST_TYPE,
SOR.LAB_TEST_CODE,
SOR.LAB_TEST_DESCRIPTION,
SOR.STANDARD_LAB_TEST_TYPE,
SOR.STANDARD_LAB_TEST_DESCRIPTION,
ID.PATIENT_CLINIC_NUMBER

FROM EDTWH.FACT_LAB_TEST S
LEFT JOIN EDTWH.DIM_PATIENT ID
ON S.PATIENT_DK = ID.PATIENT_DK
LEFT JOIN EDTWH.DIM_LAB_TEST SOR
ON S.LAB_TEST_DK = SOR.LAB_TEST_DK
WHERE ID.PATIENT_CLINIC_NUMBER in (", patient_clinic_numbers, ") AND
S.LAB_COLLECTION_DTM <=  {d '2023-12-31'} AND 
S.LAB_COLLECTION_DTM >= {d '2018-01-01'}"
  
)

# get lab data
lab = dbGetQuery(edt4p, lab_query)
saveRDS(lab,"data/lab/lab.rds")


############
## WBC
############


# Filter WBC
wbc <- lab %>%
  filter(grepl("WBC", LAB_TEST_DESCRIPTION)) %>%
  filter(RESULT_TXT != "None Seen") %>%
  filter(!(RESULT_TXT %in% c("CANCELED", "<1 /HPF")))

# function to calculate the mean of ranges of WBC from RESULT_TXT column
mean_of_range <- function(range_str) {
  # Remove the ">" character
  range_str <- gsub(">", "", range_str)
  # Split the string on the "-" character
  range_parts <- str_split(range_str, "-")[[1]]
  # Calculate the mean if it's a range, otherwise convert to numeric
  if (length(range_parts) == 2) {
    return(mean(as.numeric(range_parts)))
  } else {
    return(as.numeric(range_parts))
  }
}

# Apply the function to the RESULT_TXT column
wbc <- wbc %>%
  mutate(RESULT_NUM = sapply(RESULT_TXT, mean_of_range)) 

wbc <- wbc %>%
  select(MCN = PATIENT_CLINIC_NUMBER,ASSESSMENT_DTM = LAB_COLLECTION_DTM,RESULT = RESULT_NUM) %>%
  mutate(MCN = as.integer64(MCN))%>%
  mutate(ASSESSMENT_NAME = "wbc") %>%
  mutate(RESULT_UNITS = "") %>% 
  distinct()

saveRDS(wbc,"data/lab/wbc.rds")


# ############
# ## creatinine
# ############
# 
# #############################
# # rough
# #############################
# 
# summary(creatinine$RESULT_VAL)
# quantile(creatinine$RESULT_VAL, probs = c(0.01, 0.5, 0.75, 0.98), na.rm = TRUE)
# 
# ##############################
# 
# # Filter creatinine
# creatinine <- lab %>%
#   filter(grepl("CREATININE", LAB_TEST_DESCRIPTION)) %>%
#   select(MCN = PATIENT_CLINIC_NUMBER,ASSESSMENT_DTM = LAB_COLLECTION_DTM,RESULT = RESULT_VAL) %>%
#   mutate(MCN = as.integer64(MCN))%>%
#   mutate(ASSESSMENT_NAME = "creatinine") %>%
#   mutate(RESULT_UNITS = "") %>%
#   filter(!is.na(RESULT)) %>%
#   filter(RESULT<=68.0 & RESULT >= 0.28) %>% # taking values within 0 to 95 percentile
#   distinct()
# 
# saveRDS(creatinine,"data/lab/creatinine.rds")

############
## function to get all lab results (Ex: sodium, chloride etc.)
############

# Define the function to process lab tests and calculate percentiles dynamically
process_lab_test <- function(lab_data, test_name, test_pattern, file_path) {
  # Filter for the specific test
  test_data <- lab_data %>%
    filter(grepl(test_pattern, LAB_TEST_DESCRIPTION, ignore.case = TRUE)) %>%
    select(MCN = PATIENT_CLINIC_NUMBER, ASSESSMENT_DTM = LAB_COLLECTION_DTM, RESULT = RESULT_VAL) %>%
    mutate(MCN = as.integer64(MCN)) %>%
    mutate(ASSESSMENT_NAME = test_name) %>%
    mutate(RESULT_UNITS = "")
  
  # Calculate the 1st and 99th percentiles
  percentiles <- quantile(test_data$RESULT, probs = c(0.01, 0.99), na.rm = TRUE)
  lower_bound <- percentiles[1]
  upper_bound <- percentiles[2]
  
  # Filter based on calculated percentiles and remove NAs
  filtered_data <- test_data %>%
    filter(!is.na(RESULT)) %>%
    filter(RESULT >= lower_bound & RESULT <= upper_bound) %>%
    distinct()
  
  # Save the result to an RDS file
  saveRDS(filtered_data, file_path)
}


# Sodium
process_lab_test(lab, "sodium", "SODIUM", "data/lab/sodium.rds")
# BUN
process_lab_test(lab, "BUN", "BUN", "data/lab/BUN.rds")
# Glucose
process_lab_test(lab, "glucose", "GLUCOSE", "data/lab/glucose.rds")
# hemoglobin
process_lab_test(lab, "hemoglobin", "HEMOGLOBIN", "data/lab/hemoglobin.rds")
# platelets
process_lab_test(lab, "platelets", "PLATELETS", "data/lab/platelets.rds")
# potassium
process_lab_test(lab, "potassium", "POTASSIUM", "data/lab/potassium.rds")
# chloride
process_lab_test(lab, "chloride", "CHLORIDE", "data/lab/chloride.rds")
# bicarbonate
process_lab_test(lab, "bicarbonate", "BICARBONATE", "data/lab/bicarbonate.rds")
# creatinine
process_lab_test(lab, "creatinine", "CREATININE", "data/lab/creatinine.rds")

############
## FIO2
############

# Filter FIO2
fio2_data <- lab %>%
  filter(LAB_TEST_DESCRIPTION == "FIO2") %>%
  mutate(RESULT_VAL = if_else(RESULT_VAL > 1, RESULT_VAL / 100, RESULT_VAL)) %>%
  select(MCN = PATIENT_CLINIC_NUMBER, ASSESSMENT_DTM = LAB_COLLECTION_DTM, RESULT = RESULT_VAL) %>%
  mutate(MCN = as.integer64(MCN)) %>%
  mutate(ASSESSMENT_NAME = "fio2") %>%
  mutate(RESULT_UNITS = "")

# Calculate the 1st and 99th percentiles
percentiles <- quantile(fio2$RESULT, probs = c(0.01, 0.99), na.rm = TRUE)
lower_bound <- percentiles[1]
upper_bound <- percentiles[2]

# Filter based on calculated percentiles and remove NAs
fio2 <- fio2_data %>%
  filter(!is.na(RESULT)) %>%
  filter(RESULT >= lower_bound & RESULT <= upper_bound) %>%
  distinct()

# Save the result to an RDS file
saveRDS(fio2, "data/lab/fio2.rds")



############
## Bilirubin
############

bilirubin_data = lab %>%
  filter(LAB_TEST_DESCRIPTION== "BILIRUBIN TOTAL, S") %>%
  mutate(RESULT_VAL = as.numeric(gsub("[^0-9.]", "", RESULT_TXT))) %>%
  select(MCN = PATIENT_CLINIC_NUMBER, ASSESSMENT_DTM = LAB_COLLECTION_DTM, RESULT = RESULT_VAL) %>%
  mutate(MCN = as.integer64(MCN)) %>%
  mutate(ASSESSMENT_NAME = "bilirubin") %>%
  mutate(RESULT_UNITS = "")

# Calculate the 1st and 99th percentiles
percentiles <- quantile(bilirubin_data$RESULT, probs = c(0.01, 0.99), na.rm = TRUE)
lower_bound <- percentiles[1]
upper_bound <- percentiles[2]

# Filter based on calculated percentiles and remove NAs
bilirubin <- bilirubin_data %>%
  filter(!is.na(RESULT)) %>%
  filter(RESULT >= lower_bound & RESULT <= upper_bound) %>%
  distinct()

saveRDS(bilirubin, "data/lab/bilirubin.rds")


#############################
# MED
#############################


# query for med
med_query = paste0(
  "SELECT 
  S.STARTED_DTM,
  S.ENDED_DTM,
  S.ADMINISTERED_DOSE,
  SOR.STANDARD_MED_NAME_DESCRIPTION,
  ID.PATIENT_CLINIC_NUMBER
FROM EDTWH.FACT_MEDS_ADMINISTERED S
  LEFT JOIN EDTWH.DIM_PATIENT ID 
  ON S.PATIENT_DK = ID.PATIENT_DK
  LEFT JOIN EDTWH.DIM_MED_NAME SOR
  ON S.MED_NAME_DK = SOR.MED_NAME_DK 
WHERE
ID.PATIENT_CLINIC_NUMBER in (", patient_clinic_numbers, ")
AND
S.ENDED_DTM <  {d '2023-12-31'}
AND 
S.STARTED_DTM > {d '2018-01-01'}"
  
)

# get med data
med = dbGetQuery(edt4p, med_query)
saveRDS(med, "data/Raw data/med/med.rds")

########################
# Mechanical Ventilation
########################
# Get CPT data
###############

cpt_query <- paste0("SELECT DISTINCT PAT.PATIENT_CLINIC_NUMBER MCN, 
DX.PROCEDURE_DTM CPT_DATE,
DX.PROCEDURE_TIME_DK, --DX.DIAGNOSIS_METHOD_CODE CODING,
DX.PROCEDURE_CODE CPT_CODE,
DX.PROCEDURE_METHOD_CODE, 
DX_INFO.PROCEDURE_NAME,
DX_INFO.PROCEDURE_DESCRIPTION,
DX_INFO.STANDARD_PROCEDURE_GROUPING,
DX.LOCATION_SITE_NAME SITE,
PRV.PROVIDER_SPECIALTY_DESCRIPTION SPECIALTY
FROM EDTWH.FACT_PROCEDURES DX
INNER JOIN EDTWH.DIM_PATIENT PAT ON DX.PATIENT_DK=PAT.PATIENT_DK
LEFT JOIN EDTWH.DIM_PROCEDURE_CODE DX_INFO ON DX.PROCEDURE_CODE_DK=DX_INFO.PROCEDURE_CODE_DK
LEFT JOIN EDTWH.DIM_HEALTHCARE_PROVIDER PRV ON DX.SERVICING_PROVIDER_DK=PRV.PROVIDER_DK
WHERE DX.PROCEDURE_METHOD_CODE LIKE '%CPT%' AND 
PAT.PATIENT_DK in (", paste(PATIENT_DK, collapse = ","), ") AND
DX.PROCEDURE_DTM <  {d '2023-12-31'} AND 
DX.PROCEDURE_DTM > {d '2018-01-01'} ")

# get CPT data
cpt_data = dbGetQuery(edt4p, cpt_query)

mech_vent_data = cpt_data %>%
  filter(CPT_CODE %in% c(94002,94003,94660,94662)) %>%
  select(MCN, ASSESSMENT_DTM = CPT_DATE) %>%
  mutate(ASSESSMENT_DTM = as.POSIXct(format(as.POSIXct(ASSESSMENT_DTM, tz = "UTC"), "%Y-%m-%d 00:00:00"), tz = "UTC")) %>%
  mutate(MCN = as.integer64(MCN), ASSESSMENT_NAME = "ventilator", RESULT = 1)%>%
  mutate(RESULT_UNITS = "")

saveRDS(mech_vent_data,"data/mech_vent/mech_vent_data.rds")


########################
# MAP
########################

flowsheet_data_sample = flowsheet_data %>%
  slice(10000:20000) %>%
  filter(FLOWSHEET_SUBTYPE_DESCRIPTION == "MAP (mmHg)")

MAP = flowsheet_data %>%
  filter(FLOWSHEET_SUBTYPE_DESCRIPTION == "MAP (mmHg)")%>%
  left_join(PATIENT_DK_CLINIC, by = "PATIENT_DK") %>%
  select(MCN = PATIENT_CLINIC_NUMBER,ASSESSMENT_DTM = FLOWSHEET_ASSESSMENT_DTM, RESULT = FLOWSHEET_RESULT_TXT) %>%
  mutate(RESULT = as.numeric(RESULT) ,ASSESSMENT_NAME = "MAP", RESULT_UNITS = "")

saveRDS(MAP,"data/MAP/MAP.rds")

########################
# GCS score
########################

GCS = flowsheet_data %>%
  filter(FLOWSHEET_SUBTYPE_DESCRIPTION == "Glasgow Coma Scale Score")%>%
  left_join(PATIENT_DK_CLINIC, by = "PATIENT_DK") %>%
  select(MCN = PATIENT_CLINIC_NUMBER,ASSESSMENT_DTM = FLOWSHEET_ASSESSMENT_DTM, RESULT = FLOWSHEET_RESULT_TXT) %>%
  mutate(RESULT = as.numeric(RESULT) ,ASSESSMENT_NAME = "GCS", RESULT_UNITS = "")

saveRDS(GCS,"data/GCS/GCS.rds")

