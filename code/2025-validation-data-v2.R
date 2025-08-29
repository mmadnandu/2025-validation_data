#####################################################################
# Delirium Screening Algorithm (Anirban's model) - Mayo Data
# File 4: Validating developed algorithm using 2024 year data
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
pacman::p_load(udp,glue,DBI,readxl, xlsx,purrr,tidyverse,bit64)
# Set working directory
setwd("/projects/cshcd/kern24/s213735.Proton/Adnan/Project_2_Delirium_Screening_Algorithm/2018-2023_Train_Data")
# when using delirium screening algorim project, directory is
# "/projects/cshcd/kern24/s213735.Proton/Adnan/Project 2 Delirium Screening Algorithm"

#############################
# icu data
#############################
icu_data <- readRDS("data/icu_data.rds")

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

#############################
# FLOWSHEET 
#############################

# load flowsheet data
flowsheet_data_2018 <- readRDS("data/Raw data/flowsheet/flowsheet_data_2018.rds")
flowsheet_data_2019 <- readRDS("2018-2023_Train_Data/data/Raw data/flowsheet/flowsheet_data_2019.rds")
flowsheet_data_2020 <- readRDS("2018-2023_Train_Data/data/Raw data/flowsheet/flowsheet_data_2020.rds")
flowsheet_data_2021 <- readRDS("2018-2023_Train_Data/data/Raw data/flowsheet/flowsheet_data_2021.rds")
flowsheet_data_2022 <- readRDS("2018-2023_Train_Data/data/Raw data/flowsheet/flowsheet_data_2022.rds")
flowsheet_data_2023 <- readRDS("2018-2023_Train_Data/data/Raw data/flowsheet/flowsheet_data_2023.rds")


# filter required assessments
filter_flowsheet_data <- function(data) {
  desired_descriptions <- c("Overall CAM-ICU", "Height (cm)", "SpO2", "Heart Rate", "MAP (mmHg)", "Glasgow Coma Scale Score", "GCS", "Total GCS Score")
  filtered_data <- data %>%
    filter(FLOWSHEET_SUBTYPE_DESCRIPTION %in% desired_descriptions |
             FLOWSHEET_SUBTYPE_CODE %in% c(5, 6114035, 14, 6)) # 5 - blood pressure; 6114035 - # respiratory rate/min
  return(filtered_data)
}

# filter data sets
filtered_data_2018 <- filter_flowsheet_data(flowsheet_data_2018)
filtered_data_2019 <- filter_flowsheet_data(flowsheet_data_2019)
filtered_data_2020 <- filter_flowsheet_data(flowsheet_data_2020)
filtered_data_2021 <- filter_flowsheet_data(flowsheet_data_2021)
filtered_data_2022 <- filter_flowsheet_data(flowsheet_data_2022)
filtered_data_2023 <- filter_flowsheet_data(flowsheet_data_2023)

# Remove original data sets
# rm(flowsheet_data_2018, flowsheet_data_2019, flowsheet_data_2020, flowsheet_data_2021, flowsheet_data_2022, flowsheet_data_2023)

# free up memory
gc()

# merge flowsheet data
flowsheet_data <- rbind(filtered_data_2018, filtered_data_2019, filtered_data_2020, filtered_data_2021, filtered_data_2022, filtered_data_2023)

saveRDS(flowsheet_data,"2018-2023_Train_Data/data/Raw data/flowsheet/flowsheet_data.rds")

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
flowsheet_data <- readRDS("/projects/cshcd/kern24/s213735.Proton/Adnan/Project_2_Delirium_Screening_Algorithm/2018-2023_Train_Data/data/Raw data/flowsheet/flowsheet_data.rds")

cam_icu_edit = flowsheet_data %>%
  filter(FLOWSHEET_SUBTYPE_DESCRIPTION == "Overall CAM-ICU") %>%
  distinct() %>%
  left_join(PATIENT_DK_CLINIC, by = "PATIENT_DK") %>%
  rename(MCN = PATIENT_CLINIC_NUMBER) %>%
  select(-c(PATIENT_DK,FLOWSHEET_SUBTYPE_CODE))


saveRDS(cam_icu_edit,"data/Raw data/cam_icu.rds")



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

saveRDS(height_data,"data/Raw data/height.rds")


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

####################################################################################
#-----------------------------------------------------------------------------------
# vitals
#-----------------------------------------------------------------------------------
####################################################################################


############
## SpO2
############

# filter weight data
SpO2 = flowsheet_data %>%
  filter(FLOWSHEET_SUBTYPE_DESCRIPTION == "SpO2") %>%
  left_join(PATIENT_DK_CLINIC, by = "PATIENT_DK") %>%
  select(MCN = PATIENT_CLINIC_NUMBER,ASSESSMENT_DTM = FLOWSHEET_ASSESSMENT_DTM, RESULT = FLOWSHEET_RESULT_TXT) %>%
  mutate(RESULT = as.numeric(RESULT) ,ASSESSMENT_NAME = "SpO2", RESULT_UNITS = "")

saveRDS(SpO2,"data/Raw data/vitals/SpO2.rds")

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

####################
## Respiratory Rate
####################

# filter RR data
RR_data = flowsheet_data %>%
  filter(FLOWSHEET_SUBTYPE_CODE == 6114035) %>%
  left_join(PATIENT_DK_CLINIC, by = "PATIENT_DK") %>%
  select(MCN = PATIENT_CLINIC_NUMBER,ASSESSMENT_DTM = FLOWSHEET_ASSESSMENT_DTM, RESULT = FLOWSHEET_RESULT_TXT) %>%
  mutate(RESULT = as.numeric(RESULT) ,ASSESSMENT_NAME = "RR", RESULT_UNITS = "")

# Calculate the 1st and 99th percentiles
percentiles <- quantile(RR_data$RESULT, probs = c(0.01, 0.99), na.rm = TRUE)
lower_bound <- percentiles[1]
upper_bound <- percentiles[2]

# Filter based on calculated percentiles and remove NAs
RR <- RR_data %>%
  filter(!is.na(RESULT)) %>%
  filter(RESULT >= lower_bound & RESULT <= upper_bound) %>%
  distinct()

saveRDS(RR,"2018-2023_Train_Data/data/Raw data/vitals/RR.rds")

####################
## Blood pressure
####################

# filter RR data
BP_data = flowsheet_data %>%
  filter(FLOWSHEET_SUBTYPE_CODE == 5) %>%
  left_join(PATIENT_DK_CLINIC, by = "PATIENT_DK") %>%
  select(MCN = PATIENT_CLINIC_NUMBER,ASSESSMENT_DTM = FLOWSHEET_ASSESSMENT_DTM, RESULT = FLOWSHEET_RESULT_TXT) #%>%
mutate(RESULT = as.numeric(RESULT) ,ASSESSMENT_NAME = "RR", RESULT_UNITS = "")

glimpse(BP_data)

#------------------
# systolic data
#------------------
SBP_data <- BP_data %>%
  mutate(SBP = as.numeric(str_extract(RESULT, "^\\d+"))) %>%
  select(MCN, ASSESSMENT_DTM, RESULT = SBP)

#------------------
# diastolic data
#------------------

DBP_data <- BP_data %>%
  mutate(DBP = as.numeric(str_extract(RESULT, "(?<=/)\\d+"))) %>%
  select(MCN, ASSESSMENT_DTM, RESULT = DBP)

# Calculate the 1st and 99th percentiles
percentiles <- quantile(DBP_data$RESULT, probs = c(0.01, 0.99), na.rm = TRUE)
lower_bound <- percentiles[1]
upper_bound <- percentiles[2]

# Filter based on calculated percentiles and remove NAs
DBP <- DBP_data %>%
  filter(!is.na(RESULT)) %>%
  filter(RESULT >= lower_bound & RESULT <= upper_bound) %>%
  distinct()

saveRDS(DBP,"data/Raw data/vitals/DBP.rds")


####################################################################################
#-----------------------------------------------------------------------------------
# LAB
#-----------------------------------------------------------------------------------
####################################################################################

lab <- readRDS("data/Raw data/lab/lab.rds")

############
## WBC
############

wbc <- lab %>%
  filter(grepl("WBC", LAB_TEST_DESCRIPTION))

# Function to calculate the mean of ranges of WBC from RESULT_TXT column 
mean_of_range <- function(range_str) {
  # Remove any non-numeric characters except for '-' and '>'
  range_str <- gsub("[^0-9.><-]", "", range_str)
  
  # Use tryCatch to handle any conversion errors and return NA if an error occurs
  tryCatch({
    # Handle ">" character separately
    if (startsWith(range_str, ">")) {
      return(as.numeric(sub(">", "", range_str)))
    }
    # Handle "<" character separately
    if (startsWith(range_str, "<")) {
      return(as.numeric(sub("<", "", range_str)))
    }
    # Split the string on the "-" character
    range_parts <- str_split(range_str, "-")[[1]]
    # Calculate the mean if it's a range, otherwise convert to numeric
    if (length(range_parts) == 2) {
      return(mean(as.numeric(range_parts)))
    } else {
      return(as.numeric(range_parts))
    }
  }, warning = function(w) {
    return(NA)
  }, error = function(e) {
    return(NA)
  })
}

wbc_copy = wbc
# Apply the function to the RESULT_TXT column
wbc_copy_edit <- wbc_copy %>%
  mutate(RESULT_NUM = sapply(RESULT_TXT, mean_of_range)) 

#############################################################
# Check the length of the list elements
list_lengths <- sapply(wbc_copy_edit$RESULT_NUM, length)
unique(list_lengths)

# If there are any elements with length != 1, inspect them
if (any(list_lengths != 1)) {
  problematic_indices <- which(list_lengths != 1)
  print(problematic_indices)
  print(wbc_copy_edit$RESULT_NUM[problematic_indices])
}

# Remove rows with problematic RESULT_NUM entries
wbc_copy_edit <- wbc_copy_edit %>%
  filter(sapply(RESULT_NUM, length) == 1)

# Convert RESULT_NUM column from list to numeric
wbc_copy_edit$RESULT_NUM <- as.numeric(unlist(wbc_copy_edit$RESULT_NUM))
summary(wbc_copy_edit$RESULT_NUM)
##################################################################################

wbc_copy_edit <- wbc_copy_edit %>%
  select(MCN = PATIENT_CLINIC_NUMBER,ASSESSMENT_DTM = LAB_COLLECTION_DTM,RESULT = RESULT_NUM) %>%
  mutate(MCN = as.integer64(MCN))%>%
  mutate(ASSESSMENT_NAME = "wbc") %>%
  mutate(RESULT_UNITS = "") %>% 
  distinct()

# Calculate the 1st and 99th percentiles
percentiles <- quantile(wbc_copy_edit$RESULT, probs = c(0.01, 0.99), na.rm = TRUE)
lower_bound <- percentiles[1]
upper_bound <- percentiles[2]

# Filter based on calculated percentiles and remove NAs
wbc_copy_edit_filtered <- wbc_copy_edit %>%
  filter(!is.na(RESULT)) %>%
  filter(RESULT >= lower_bound & RESULT <= upper_bound) %>%
  distinct()


saveRDS(wbc_copy_edit_filtered,"data/Raw data/lab/wbc.rds")


############
## creatinine
############

creatinine <- lab %>%
  filter(grepl("CREATININE", LAB_TEST_DESCRIPTION))

# Step 1: Create a mapping
creatinine_mapping <- c(
  "Creatinine",
  "Creatinine, Jaffe",
  "Creatinine, S",
  "Creatinine, B",
  "EXT Creatinine, S",
  "Creatinine, POCT, B",
  "EXT Creatinine, POCT, B"
)

# Step 2: Apply mapping to the column
# Filter the dataset
creatinine_filtered <- subset(creatinine, STANDARD_LAB_TEST_DESCRIPTION %in% creatinine_mapping)

creatinine_clean <- creatinine_filtered %>% 
  select(MCN = PATIENT_CLINIC_NUMBER, ASSESSMENT_DTM = LAB_COLLECTION_DTM, RESULT = RESULT_VAL,ASSESSMENT_UNIT = STANDARD_LAB_TEST_DESCRIPTION)%>%  
  mutate(MCN = as.integer64(MCN)) %>%
  mutate(ASSESSMENT_NAME = "creatinine") %>%
  select(MCN,ASSESSMENT_DTM, ASSESSMENT_NAME,RESULT) %>% 
  mutate(RESULT_UNITS = "")

# Calculate the 1st and 99th percentiles
percentiles <- quantile(creatinine_clean$RESULT, probs = c(0.01, 0.95), na.rm = TRUE)
lower_bound <- percentiles[1]
upper_bound <- percentiles[2]

# Filter based on calculated percentiles and remove NAs
filtered_data <- creatinine_clean %>%
  filter(!is.na(RESULT)) %>%
  filter(RESULT >= lower_bound & RESULT <= upper_bound) %>%
  distinct()

# Save the result to an RDS file
saveRDS(filtered_data, "data/Raw data/lab/creatinine.rds")

# ############
# ## BUN
# ############

BUN <- lab %>%
  filter(grepl("BUN", LAB_TEST_DESCRIPTION))

# Step 1: Create a mapping
bun_mapping <- c(
  "BUN (Blood Urea Nitrogen), P" = "BUN",
  "BUN (Blood Urea Nitrogen), S" = "BUN",
  "BUN (Blood Urea Nitrogen), POCT, B" = "BUN_POCT",
  "Pre BUN (Blood Urea Nitrogen), S" = "BUN",
  "Post BUN (Blood Urea Nitrogen), S" = "BUN",
  "EXT BUN" = "BUN_EXT",
  "EXT BUN (Blood Urea Nitrogen)" = "BUN_EXT",
  "EXT BUN (Blood Urea Nitrogen), P" = "BUN_EXT",
  "EXT BUN (Blood Urea Nitrogen), S/P" = "BUN_EXT",
  "EXT BUN (Blood Urea Nitrogen), POCT, B" = "BUN_POCT",
  "EXT Pre BUN (Blood Urea Nitrogen), S" = "BUN_EXT",
  "EXT Post BUN (Blood Urea Nitrogen), S" = "BUN_EXT",
  "EXT Bld Urea Nitrog(BUN), S" = "BUN_EXT",
  "Urea nitrogen [Mass/volume] in Serum or Plasma" = "BUN",
  "Urea nitrogen [Mass/volume] in Blood" = "BUN"
)

# Step 2: Apply mapping to the column
BUN2 <- BUN %>%
  mutate(
    TEST_GROUP = recode(STANDARD_LAB_TEST_DESCRIPTION, !!!bun_mapping)
  )

# Step 3: Filter to keep only BUN-related entries
BUN_clean <- BUN2 %>%
  filter(TEST_GROUP %in% c("BUN", "BUN_EXT", "BUN_POCT"))

BUN_clean2 <- BUN_clean %>% 
  select(MCN = PATIENT_CLINIC_NUMBER, ASSESSMENT_DTM = LAB_COLLECTION_DTM, RESULT = RESULT_VAL,ASSESSMENT_UNIT = STANDARD_LAB_TEST_DESCRIPTION)%>%  
  mutate(MCN = as.integer64(MCN)) %>%
  mutate(ASSESSMENT_NAME = "BUN") %>%
  select(MCN,ASSESSMENT_DTM, ASSESSMENT_NAME,RESULT) %>% 
  mutate(RESULT_UNITS = "")

# Calculate the 1st and 99th percentiles
percentiles <- quantile(BUN_clean2$RESULT, probs = c(0.01, 0.99), na.rm = TRUE)
lower_bound <- percentiles[1]
upper_bound <- percentiles[2]

# Filter based on calculated percentiles and remove NAs
filtered_data <- BUN_clean2 %>%
  filter(!is.na(RESULT)) %>%
  filter(RESULT >= lower_bound & RESULT <= upper_bound) %>%
  distinct()

# Save the result to an RDS file
saveRDS(filtered_data, "data/Raw data/lab/BUN.rds")

############
## hemoglobin
############

hemoglobin <- lab %>%
  filter(grepl("HEMOGLOBIN", STANDARD_LAB_TEST_DESCRIPTION,ignore.case = TRUE))

map_result_txt_to_numeric <- function(txt_value) {
  tryCatch({
    # Clean up spaces and convert to character
    txt_value <- gsub("[[:space:]]+", "", as.character(txt_value))
    
    # Check if length is not 1 (error case)
    if (length(txt_value) != 1) stop("Expected a single value")
    
    # Handle various cases using grepl for matching patterns
    if (grepl("trace", txt_value, ignore.case = TRUE)) {
      return(0.5)  # For "trace"
    } else if (grepl("negative", txt_value, ignore.case = TRUE)) {
      return(0)    # For "negative"
    } else if (grepl("positive", txt_value, ignore.case = TRUE)) {
      return(1)    # For "positive"
    } else if (grepl("^trace$", txt_value, ignore.case = TRUE)) {
      return(0)    # For exact "trace"
    } else if (grepl("^small$", txt_value, ignore.case = TRUE)) {
      return(1)    # For "small"
    } else if (grepl("^moderate$", txt_value, ignore.case = TRUE)) {
      return(2)    # For "moderate"
    } else if (grepl("^large$", txt_value, ignore.case = TRUE)) {
      return(3)    # For "large"
    } else if (grepl("^negative$|^normal$", txt_value, ignore.case = TRUE)) {
      return(0)    # For "negative" or "normal"
    } else if (grepl("^[0-9.]+$", txt_value)) {
      return(as.numeric(txt_value))  # For numeric values like "1.0"
    } else {
      return(NA_real_)  # Default return value if no match
    }
    
  }, error = function(e) {
    # Print a warning if an error occurs
    warning(paste("Error processing value:", txt_value, "|", e$message))
    return(NA_real_)  # Return NA if there's an error
  })
}


filtered_hemoglobin <- hemoglobin %>%
  mutate(RESULT_VAL = sapply(RESULT_TXT, map_result_txt_to_numeric))

hemoglobin_filtered <- filtered_hemoglobin %>%
  mutate(RESULT_VAL = if_else(str_detect(RESULT_TXT, regex("<1.0", ignore_case = TRUE)), 
                              1.0, 
                              RESULT_VAL))
# hemoglobin_filtered <- filtered_hemoglobin

valid_units <- c(
  "Hemoglobin",
  "Hemoglobin [Mass/volume] in Blood",
  "Hemoglobin, Venous",
  "Hemoglobin, Capillary Blood",
  "Hemoglobin, POCT, B",
  "Hemoglobin, B"
)

hemoglobin_filtered <- hemoglobin_filtered %>%
  filter(STANDARD_LAB_TEST_DESCRIPTION %in% valid_units)

hemoglobin_clean <- hemoglobin_filtered %>% 
  select(MCN = PATIENT_CLINIC_NUMBER, ASSESSMENT_DTM = LAB_COLLECTION_DTM, RESULT = RESULT_VAL,ASSESSMENT_UNIT = STANDARD_LAB_TEST_DESCRIPTION)%>%  
  mutate(MCN = as.integer64(MCN)) %>%
  mutate(ASSESSMENT_NAME = "hemoglobin") %>%
  select(MCN,ASSESSMENT_DTM, ASSESSMENT_NAME,RESULT) %>% 
  mutate(RESULT_UNITS = "")

# Calculate the 1st and 99th percentiles
percentiles <- quantile(hemoglobin_clean$RESULT, probs = c(0.01, 0.99), na.rm = TRUE)
lower_bound <- percentiles[1]
upper_bound <- percentiles[2]

# Filter based on calculated percentiles and remove NAs
filtered_data <- hemoglobin_clean %>%
  filter(!is.na(RESULT)) %>%
  filter(RESULT >= lower_bound & RESULT <= upper_bound) %>%
  distinct()

# Save the result to an RDS file
saveRDS(filtered_data, "data/Raw data/lab/hemoglobin.rds")



############
## bicarbonate
############

bicarbonate <- lab %>%
  filter(grepl("BICARBONATE", STANDARD_LAB_TEST_DESCRIPTION,ignore.case = TRUE))

################################################################################
quantile(test_data$RESULT_VAL, probs = c(0.01,0.5,0.75, 0.90,.99), na.rm = TRUE)
test_data <- hemoglobin %>% 
  filter(is.na(RESULT_VAL))
test_data2 <- hemoglobin %>% 
  filter(grepl("Trace", RESULT_TXT, ignore.case = TRUE))
################################################################################

############
## function to get all lab results (Ex: sodium, chloride etc.)
############

lab_data = lab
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
process_lab_test(lab, "sodium", "SODIUM", "data/Raw data/lab/sodium.rds")
# BUN
process_lab_test(lab, "BUN", "BUN", "data/Raw data/lab/BUN.rds")
# Glucose
process_lab_test(lab, "gRESULTlucose", "GLUCOSE", "data/Raw data/lab/glucose.rds")
# hemoglobin
process_lab_test(lab, "hemoglobin", "HEMOGLOBIN", "data/Raw data/lab/hemoglobin.rds")
# platelets
process_lab_test(lab, "platelets", "PLATELETS", "data/Raw data/lab/platelets.rds")
# potassium
process_lab_test(lab, "potassium", "POTASSIUM", "data/Raw data/lab/potassium.rds")
# chloride
process_lab_test(lab, "chloride", "CHLORIDE", "data/Raw data/lab/chloride.rds")
# bicarbonate
process_lab_test(lab, "bicarbonate", "BICARBONATE", "data/Raw data/lab/bicarbonate.rds")
# creatinine
process_lab_test(lab, "creatinine", "CREATININE", "data/Raw data/lab/creatinine.rds")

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
percentiles <- quantile(fio2_data$RESULT, probs = c(0.01, 0.99), na.rm = TRUE)
lower_bound <- percentiles[1]
upper_bound <- percentiles[2]

# Filter based on calculated percentiles and remove NAs
fio2 <- fio2_data %>%
  filter(!is.na(RESULT)) %>%
  filter(RESULT >= lower_bound & RESULT <= upper_bound) %>%
  distinct()

# Save the result to an RDS file
saveRDS(fio2, "data/Raw data/lab/fio2.rds")



############
## Bilirubin
############

bilirubin_data <- lab %>%
  filter(LAB_TEST_DESCRIPTION == "BILIRUBIN TOTAL, S") %>%
  mutate(RESULT_VAL = gsub("[^0-9.]", "", RESULT_TXT)) %>%
  mutate(RESULT_VAL = ifelse(grepl("[^0-9.]", RESULT_VAL), NA, as.numeric(RESULT_VAL))) %>%
  filter(!is.na(RESULT_VAL)) %>%  # Filter out rows where RESULT_VAL is NA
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

saveRDS(bilirubin, "data/Raw data/lab/bilirubin.rds")


#############################
# MED
#############################

med <- readRDS("data/Raw data/med/med.rds")

##########
# dopamine
##########

med_dopamine <- med %>%
  filter(grepl("dopamine", STANDARD_MED_NAME_DESCRIPTION, ignore.case = TRUE))

# extract the volume and concentration
dopamine_edit <- med_dopamine %>%
  filter(grepl("MG/ML", STANDARD_MED_NAME_DESCRIPTION)) %>%
  mutate(CONCENTRATION = sub(".* (\\d+\\.\\d+) MG/ML.*", "\\1", STANDARD_MED_NAME_DESCRIPTION),
         VOLUME = sub("^(\\d+) ML.*", "\\1", STANDARD_MED_NAME_DESCRIPTION)) %>%
  mutate(ADMINISTERED_DOSE = as.numeric(ADMINISTERED_DOSE)) %>%
  mutate(CONCENTRATION = as.numeric(CONCENTRATION)) %>%
  mutate(VOLUME = as.numeric(VOLUME)) %>%
  mutate(ADMINISTERED_DOSE = if_else(is.na(ADMINISTERED_DOSE), 0, ADMINISTERED_DOSE), 
         CONCENTRATION = if_else(is.na(CONCENTRATION), 0, CONCENTRATION),
         VOLUME = if_else(is.na(VOLUME), 0, VOLUME)) %>%
  mutate(TOTAL_MG = VOLUME * CONCENTRATION * ADMINISTERED_DOSE) %>%
  select(MCN = PATIENT_CLINIC_NUMBER, ASSESSMENT_DTM = ENDED_DTM,RESULT = TOTAL_MG) %>%
  mutate(ASSESSMENT_NAME = "dopamine")

# get total dose
dopamine <- dopamine_edit %>%
  group_by(MCN, ASSESSMENT_DTM, ASSESSMENT_NAME) %>%
  summarize(RESULT = sum(RESULT))%>%
  mutate(RESULT = as.integer64(RESULT)) %>%
  mutate(RESULT_UNITS = "")%>%
  ungroup()

saveRDS(dopamine,"data/Raw data/med/dopamine.rds")

##########
# epinephrine
##########

med_epinephrine <- med %>%
  filter(grepl("epinephrine", STANDARD_MED_NAME_DESCRIPTION, ignore.case = TRUE))

# extract the volume and concentration
epinephrine_edit <- med_epinephrine %>%
  filter(STANDARD_MED_NAME_DESCRIPTION == "250 ML norepinephrine 0.016 MG/ML Injection"|STANDARD_MED_NAME_DESCRIPTION == "Epinephrine 0.016 MG/ML Injectable Solution") %>%
  mutate(CONCENTRATION = sub(".* (\\d+\\.\\d+) MG/ML.*", "\\1", STANDARD_MED_NAME_DESCRIPTION),
         VOLUME = sub("^(\\d+) ML.*", "\\1", STANDARD_MED_NAME_DESCRIPTION)) %>%
  mutate(ADMINISTERED_DOSE = as.numeric(ADMINISTERED_DOSE)) %>%
  mutate(CONCENTRATION = as.numeric(CONCENTRATION)) %>%
  mutate(VOLUME = as.numeric(VOLUME)) %>%
  mutate(ADMINISTERED_DOSE = if_else(is.na(ADMINISTERED_DOSE), 0, ADMINISTERED_DOSE), 
         CONCENTRATION = if_else(is.na(CONCENTRATION), 0, CONCENTRATION),
         VOLUME = if_else(is.na(VOLUME), 0, VOLUME)) %>%
  mutate(TOTAL_MG = VOLUME * CONCENTRATION * ADMINISTERED_DOSE) %>%
  select(MCN = PATIENT_CLINIC_NUMBER, ASSESSMENT_DTM = ENDED_DTM,RESULT = TOTAL_MG) %>%
  mutate(ASSESSMENT_NAME = "epinephrine")


# get total dose
epinephrine <- epinephrine_edit %>%
  group_by(MCN, ASSESSMENT_DTM, ASSESSMENT_NAME) %>%
  summarize(RESULT = sum(RESULT))%>%
  mutate(RESULT = as.integer64(RESULT)) %>%
  mutate(RESULT_UNITS = "")%>%
  ungroup()

saveRDS(epinephrine,"data/Raw data/med/epinephrine.rds")


##########
# norepinephrine
##########

med_norepinephrine <- med %>%
  filter(grepl("norepinephrine", STANDARD_MED_NAME_DESCRIPTION, ignore.case = TRUE))

# extract the volume and concentration
norepinephrine_edit <- med_norepinephrine %>%
  mutate(CONCENTRATION = sub(".* (\\d+\\.\\d+) MG/ML.*", "\\1", STANDARD_MED_NAME_DESCRIPTION),
         VOLUME = sub("^(\\d+) ML.*", "\\1", STANDARD_MED_NAME_DESCRIPTION)) %>%
  mutate(ADMINISTERED_DOSE = as.numeric(ADMINISTERED_DOSE)) %>%
  mutate(CONCENTRATION = as.numeric(CONCENTRATION)) %>%
  mutate(VOLUME = as.numeric(VOLUME)) %>%
  mutate(ADMINISTERED_DOSE = if_else(is.na(ADMINISTERED_DOSE), 0, ADMINISTERED_DOSE), 
         CONCENTRATION = if_else(is.na(CONCENTRATION), 0, CONCENTRATION),
         VOLUME = if_else(is.na(VOLUME), 0, VOLUME)) %>%
  mutate(TOTAL_MG = VOLUME * CONCENTRATION * ADMINISTERED_DOSE) %>%
  select(MCN = PATIENT_CLINIC_NUMBER, ASSESSMENT_DTM = ENDED_DTM,RESULT = TOTAL_MG) %>%
  mutate(ASSESSMENT_NAME = "norepinephrine")


# get total dose
norepinephrine <- norepinephrine_edit %>%
  group_by(MCN, ASSESSMENT_DTM, ASSESSMENT_NAME) %>%
  summarize(RESULT = sum(RESULT))%>%
  mutate(RESULT = as.integer64(RESULT)) %>%
  mutate(RESULT_UNITS = "")%>%
  ungroup()

saveRDS(norepinephrine,"data/Raw data/med/norepinephrine.rds")

##########
# norepinephrine
##########

med_phenylephrine <- med %>%
  filter(grepl("phenylephrine", STANDARD_MED_NAME_DESCRIPTION, ignore.case = TRUE))


# extract the volume and concentration
phenylephrine_edit <- med_phenylephrine %>%
  filter(STANDARD_MED_NAME_DESCRIPTION == "phenylephrine") %>%
  mutate(ADMINISTERED_DOSE = as.numeric(ADMINISTERED_DOSE)) %>%
  mutate(ADMINISTERED_DOSE = if_else(is.na(ADMINISTERED_DOSE), 0, ADMINISTERED_DOSE)) %>%
  select(MCN = PATIENT_CLINIC_NUMBER, ASSESSMENT_DTM = ENDED_DTM,RESULT = ADMINISTERED_DOSE) %>%
  mutate(ASSESSMENT_NAME = "phenylephrine")


# get total dose
phenylephrine <- phenylephrine_edit %>%
  group_by(MCN, ASSESSMENT_DTM, ASSESSMENT_NAME) %>%
  summarize(RESULT = sum(RESULT))%>%
  mutate(RESULT = as.integer64(RESULT)) %>%
  mutate(RESULT_UNITS = "")%>%
  ungroup()

saveRDS(phenylephrine,"data/Raw data/med/phenylephrine.rds")


##########
# dobutamine
##########

med_dobutamine <- med %>%
  filter(grepl("dobutamine", STANDARD_MED_NAME_DESCRIPTION, ignore.case = TRUE))

# extract the volume and concentration
dobutamine_edit <- med_dobutamine %>%
  filter(grepl("MG/ML", STANDARD_MED_NAME_DESCRIPTION)) %>%
  mutate(CONCENTRATION = sub(".* (\\d+\\.?\\d*) MG/ML.*", "\\1", STANDARD_MED_NAME_DESCRIPTION),
         VOLUME = sub("^(\\d+) ML.*", "\\1", STANDARD_MED_NAME_DESCRIPTION)) %>%
  mutate(ADMINISTERED_DOSE = as.numeric(ADMINISTERED_DOSE)) %>%
  mutate(CONCENTRATION = as.numeric(CONCENTRATION)) %>%
  mutate(VOLUME = as.numeric(VOLUME)) %>%
  mutate(ADMINISTERED_DOSE = if_else(is.na(ADMINISTERED_DOSE), 0, ADMINISTERED_DOSE), 
         CONCENTRATION = if_else(is.na(CONCENTRATION), 0, CONCENTRATION),
         VOLUME = if_else(is.na(VOLUME), 0, VOLUME)) %>%
  mutate(TOTAL_MG = VOLUME * CONCENTRATION * ADMINISTERED_DOSE) %>%
  select(MCN = PATIENT_CLINIC_NUMBER, ASSESSMENT_DTM = ENDED_DTM,RESULT = TOTAL_MG) %>%
  mutate(ASSESSMENT_NAME = "dobutamine")

# get total dose
dobutamine <- dobutamine_edit %>%
  group_by(MCN, ASSESSMENT_DTM, ASSESSMENT_NAME) %>%
  summarize(RESULT = sum(RESULT))%>%
  mutate(RESULT = as.integer64(RESULT)) %>%
  mutate(RESULT_UNITS = "") %>%
  ungroup()

saveRDS(dobutamine,"data/Raw data/med/dobutamine.rds")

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

saveRDS(mech_vent_data,"data/Raw data/mech_vent/mech_vent_data.rds")


########################
# MAP
########################


MAP = flowsheet_data %>%
  filter(FLOWSHEET_SUBTYPE_DESCRIPTION == "MAP (mmHg)")%>%
  left_join(PATIENT_DK_CLINIC, by = "PATIENT_DK") %>%
  select(MCN = PATIENT_CLINIC_NUMBER,ASSESSMENT_DTM = FLOWSHEET_ASSESSMENT_DTM, RESULT = FLOWSHEET_RESULT_TXT) %>%
  mutate(RESULT = as.numeric(RESULT) ,ASSESSMENT_NAME = "MAP", RESULT_UNITS = "")

saveRDS(MAP,"data/Raw data/MAP/MAP.rds")

########################
# GCS score
########################
GCS = flowsheet_data %>%
  filter(FLOWSHEET_SUBTYPE_DESCRIPTION == "Glasgow Coma Scale Score"|FLOWSHEET_SUBTYPE_DESCRIPTION == "GCS"| FLOWSHEET_SUBTYPE_DESCRIPTION == "Total GCS Score") %>%
  left_join(PATIENT_DK_CLINIC, by = "PATIENT_DK") %>%
  select(MCN = PATIENT_CLINIC_NUMBER,ASSESSMENT_DTM = FLOWSHEET_ASSESSMENT_DTM, RESULT = FLOWSHEET_RESULT_TXT) %>%
  mutate(RESULT = as.numeric(RESULT) ,ASSESSMENT_NAME = "GCS", RESULT_UNITS = "")

saveRDS(GCS,"data/Raw data/GCS/GCS.rds")

