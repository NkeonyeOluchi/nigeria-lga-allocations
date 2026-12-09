# ============================================================
# PROJECT: Fiscal Transfers to Local Governments in Nigeria
# PERIOD: May 1999 - March 2026
# UNIT OF ANALYSIS: 774 Local Government Areas
#
# PURPOSE:
# To clean, organise and prepare monthly FAAC allocation data
# for statistical analysis and research.
#
# SCRIPT: 01_data_preparation.R
# ============================================================
# ------------------------------------------------------------
# 1. LOAD PACKAGES AND IMPORT DATA
# ------------------------------------------------------------

library(readxl)
library(dplyr)
library(tidyr)
library(writexl)

# Import the original FAAC dataset
faac_raw <- read_excel("DATA/FAAC (1999-2026).xlsx")

# Check the dimensions of the imported dataset
dim(faac_raw)
# ------------------------------------------------------------
# 2. RENAME IDENTIFIER AND CONVERT DATE HEADINGS
# ------------------------------------------------------------

# Rename the first column
names(faac_raw)[1] <- "state_lga"

# Convert Excel date serials into month-year labels
names(faac_raw)[-1] <- format(
  as.Date(
    as.numeric(names(faac_raw)[-1]),
    origin = "1899-12-30"
  ),
  "%b_%Y"
)
# ------------------------------------------------------------
# 3. REMOVE THE NATIONAL TOTAL ROW
# ------------------------------------------------------------

# Retain only local government area observations
faac_lga <- faac_raw[faac_raw$state_lga != "Total", ]

# Check the resulting number of observations
dim(faac_lga)
# ------------------------------------------------------------
# 4. EXTRACT STATE AND LOCAL GOVERNMENT AREA NAMES
# ------------------------------------------------------------

# List the 36 states and the Federal Capital Territory
states <- c(
  "Abia", "Adamawa", "Akwa Ibom", "Anambra", "Bauchi",
  "Bayelsa", "Benue", "Borno", "Cross River", "Delta",
  "Ebonyi", "Edo", "Ekiti", "Enugu", "FCT", "Gombe",
  "Imo", "Jigawa", "Kaduna", "Kano", "Katsina", "Kebbi",
  "Kogi", "Kwara", "Lagos", "Nasarawa", "Niger", "Ogun",
  "Ondo", "Osun", "Oyo", "Plateau", "Rivers", "Sokoto",
  "Taraba", "Yobe", "Zamfara"
)

# Identify the state at the beginning of each state-LGA entry
faac_lga$state <- vapply(
  faac_lga$state_lga,
  function(x) {
    states[which(startsWith(x, states))]
  },
  character(1)
)

# Extract the LGA name after the state name
faac_lga$lga <- substring(
  faac_lga$state_lga,
  nchar(faac_lga$state) + 1
)
# ------------------------------------------------------------
# 5. VALIDATE STATE AND LGA IDENTIFICATION
# ------------------------------------------------------------

# Check for missing state names
sum(is.na(faac_lga$state))

# Check for missing LGA names
sum(is.na(faac_lga$lga) | faac_lga$lga == "")

# Confirm that all 774 LGAs are uniquely identified
length(unique(faac_lga$state_lga))

# Check the number of LGAs in each state
table(faac_lga$state)
# ------------------------------------------------------------
# 6. ASSIGN GEOPOLITICAL ZONES
# ------------------------------------------------------------

faac_lga$zone <- case_when(
  faac_lga$state %in% c("Abia", "Anambra", "Ebonyi", "Enugu", "Imo") ~ "South East",
  
  faac_lga$state %in% c("Akwa Ibom", "Bayelsa", "Cross River",
               "Delta", "Edo", "Rivers") ~ "South South",
  
  faac_lga$state %in% c("Ekiti", "Lagos", "Ogun", "Ondo", "Osun", "Oyo") ~ "South West",
  
  faac_lga$state %in% c("Benue", "Kogi", "Kwara", "Nasarawa",
               "Niger", "Plateau", "FCT") ~ "North Central",
  
  faac_lga$state %in% c("Adamawa", "Bauchi", "Borno",
               "Gombe", "Taraba", "Yobe") ~ "North East",
  
  faac_lga$state %in% c("Jigawa", "Kaduna", "Kano", "Katsina",
               "Kebbi", "Sokoto", "Zamfara") ~ "North West",
  
  TRUE ~ NA_character_
)

# Check for missing geopolitical zone classifications
sum(is.na(faac_lga$zone))

# Count LGAs by geopolitical zone
table(faac_lga$zone)
# ------------------------------------------------------------
# 7. SAVE CLEANED LGA-LEVEL DATASET
# ------------------------------------------------------------

saveRDS(faac_lga, "DATA/faac_lga_cleaned.rds")
# ------------------------------------------------------------
# 8. CONVERT DATA FROM WIDE FORMAT TO LONG FORMAT
# ------------------------------------------------------------

faac_long <- faac_lga %>%
  pivot_longer(
    cols = -c(state_lga, state, lga, zone),
    names_to = "month",
    values_to = "allocation"
  )

# Check the dimensions of the long-format dataset
dim(faac_long)
# ------------------------------------------------------------
# 9. FORMAT MONTH VARIABLE AND CREATE YEAR
# ------------------------------------------------------------

# Convert month labels into proper R dates
faac_long$month <- as.Date(
  paste0("01_", faac_long$month),
  format = "%d_%b_%Y"
)

# Create a year variable
faac_long$year <- format(faac_long$month, "%Y")

# Check the date coverage
range(faac_long$month)
# ------------------------------------------------------------
# 10. VALIDATE THE LONG-FORMAT DATASET
# ------------------------------------------------------------

# Check the number of observations and variables
dim(faac_long)

# Check for missing allocation values
sum(is.na(faac_long$allocation))

# Check for missing dates
sum(is.na(faac_long$month))

# Confirm the date coverage
range(faac_long$month)

# Confirm the number of unique local governments
length(unique(faac_long$state_lga))
# ------------------------------------------------------------
# 11. SAVE PREPARED DATASETS AND EXPORT TO EXCEL
# ------------------------------------------------------------

# Save the original imported dataset
saveRDS(faac_raw, "DATA/faac_raw.rds")

# Save the cleaned long-format dataset
saveRDS(faac_long, "data/faac_long_cleaned.rds")

# Export the long-format dataset to Excel
write_xlsx(faac_long, "faac_long.xlsx")
# ============================================================
# END OF DATA PREPARATION
# NEXT STAGE: EXPLORATORY DATA ANALYSIS
# ============================================================