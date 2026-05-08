# 1. Install and load required packages
# install.packages(c("blockTools", "dplyr"))
library(blockTools)
library(dplyr)

# 2. Load your data
# The check.names = FALSE keeps AirTable's spaces and parentheses intact
teachers_raw <- read.csv("Impact Study Consent Form-NCES School Data.csv", check.names = FALSE)

# 3. Apply your specific Inclusion/Exclusion filters
teachers <- teachers_raw %>%
  filter(
    # Keep ONLY those explicitly tagged for eligibility check
    `Eligibility` == "Check eligibility in early-May 2026",
    `Participation Interest` == "Interested"
  )

# 4. Create an absolutely unique Teacher_ID for the randomizer
# Use grep to safely find your name columns even if AirTable capitalized them differently 
first_col <- grep("first name", colnames(teachers), ignore.case = TRUE, value = TRUE)[1]
last_col <- grep("last name", colnames(teachers), ignore.case = TRUE, value = TRUE)[1]

teachers$Teacher_ID <- paste(teachers[[first_col]], teachers[[last_col]], seq_len(nrow(teachers)), sep = "_")

# 5. Safely clean text and convert to numeric
# Strip commas from Enrollment before converting to numeric
teachers$`NCES Enrollment (total student)` <- as.numeric(gsub(",", "", teachers$`NCES Enrollment (total student)`))
# Strip any % signs or weird text from FRPL
teachers$`NCES % FRPL (Free/Reduced priced lunch)` <- as.numeric(gsub("[^0-9.]", "", teachers$`NCES % FRPL (Free/Reduced priced lunch)`))

# --- Calculate the actual FRPL percentage ---
teachers$`NCES % FRPL (Free/Reduced priced lunch)` <- teachers$`NCES % FRPL (Free/Reduced priced lunch)` / teachers$`NCES Enrollment (total student)`

# ---------------------------------------------------------
# HANDLE MISSING DATA TO PREVENT ROW DROPPING
# ---------------------------------------------------------

# 1. Continuous variables: Replace NAs with the median of the dataset
enrollment_median <- median(teachers$`NCES Enrollment (total student)`, na.rm = TRUE)
teachers$`NCES Enrollment (total student)`[is.na(teachers$`NCES Enrollment (total student)`)] <- enrollment_median

frpl_median <- median(teachers$`NCES % FRPL (Free/Reduced priced lunch)`, na.rm = TRUE)
teachers$`NCES % FRPL (Free/Reduced priced lunch)`[is.na(teachers$`NCES % FRPL (Free/Reduced priced lunch)`)] <- frpl_median

# 2. Categorical variables: Replace NAs (or blanks) with "Unknown"
teachers$`State`[is.na(teachers$`State`) | teachers$`State` == ""] <- "Unknown"
teachers$`NCES Locale Code`[is.na(teachers$`NCES Locale Code`) | teachers$`NCES Locale Code` == ""] <- "Unknown"
teachers$`NCES Type`[is.na(teachers$`NCES Type`) | teachers$`NCES Type` == ""] <- "Unknown"

# ---------------------------------------------------------
# DYNAMIC DUMMY VARIABLE CREATION 
# ---------------------------------------------------------

# Define the categorical variables we *want* to block on
potential_vars <- c("State", "NCES Locale Code", "NCES Type")

# Automatically keep ONLY the ones with 2 or more unique values
valid_vars <- potential_vars[sapply(teachers[potential_vars], function(x) length(unique(x)) > 1)]

# Safely create dummies and bind the dataframe
if (length(valid_vars) > 0) {
  # Build the formula string dynamically 
  formula_str <- paste("~", paste(sprintf("`%s`", valid_vars), collapse = " + "))
  
  # Create dummies. drop = FALSE ensures it stays a matrix even if only 1 variable is left
  dummies <- model.matrix(as.formula(formula_str), data = teachers)[, -1, drop = FALSE]
  
  # Combine into a clean numeric dataframe
  teachers_numeric <- cbind(
    teachers[, c("Teacher_ID", "NCES Enrollment (total student)", "NCES % FRPL (Free/Reduced priced lunch)")],
    as.data.frame(dummies)
  )
} else {
  # Fallback
  teachers_numeric <- teachers[, c("Teacher_ID", "NCES Enrollment (total student)", "NCES % FRPL (Free/Reduced priced lunch)")]
  dummies <- NULL 
}

# ---------------------------------------------------------

# SCALE the continuous variables so Euclidean distance works fairly
teachers_numeric$`NCES Enrollment (total student)` <- scale(teachers_numeric$`NCES Enrollment (total student)`)
teachers_numeric$`NCES % FRPL (Free/Reduced priced lunch)` <- scale(teachers_numeric$`NCES % FRPL (Free/Reduced priced lunch)`)

# 7. Create matched pairs using EUCLIDEAN distance
block_variables <- c(
  "NCES Enrollment (total student)", 
  "NCES % FRPL (Free/Reduced priced lunch)"
)

# Only add the dummy column names if dummy variables were actually created
if (!is.null(dummies)) {
  block_variables <- c(block_variables, colnames(dummies))
}

blocked_data <- block(
  data = as.data.frame(teachers_numeric), 
  n.tr = 2, 
  id.vars = "Teacher_ID",
  block.vars = block_variables,
  distance = "euclidean" 
)

# 8. Randomize within the pairs (Flips the coin: Treatment vs Control)
randomized_data <- assignment(blocked_data, seed = 2026) 

# 9. Extract the assignments
final_df <- randomized_data$assg$`1`

# 10. Assign ALL matched pairs to the active study
active_study_pairs <- final_df[complete.cases(final_df), ]
waitlist_pairs <- final_df[!complete.cases(final_df), ]

# ---------------------------------------------------------
# NEW: 11. Reshape the data and attach ALL original columns
# ---------------------------------------------------------

# Identify the assignment column names generated by blockTools (Usually "Treat 1" and "Treat 2")
trt1_name <- colnames(final_df)[2] 
trt2_name <- colnames(final_df)[3]

# Build the Active Study roster (One teacher per row)
active_roster <- bind_rows(
  data.frame(Teacher_ID = active_study_pairs[[trt1_name]], Assignment = "Treatment", Status = "Active Study"),
  data.frame(Teacher_ID = active_study_pairs[[trt2_name]], Assignment = "Control", Status = "Active Study")
)

# Build the Waitlist roster (if there is an odd one out)
if(nrow(waitlist_pairs) > 0) {
  waitlist_roster <- bind_rows(
    data.frame(Teacher_ID = waitlist_pairs[[trt1_name]], Assignment = "Waitlist - Unassigned", Status = "Waitlist"),
    data.frame(Teacher_ID = waitlist_pairs[[trt2_name]], Assignment = "Waitlist - Unassigned", Status = "Waitlist")
  ) %>% filter(!is.na(Teacher_ID)) # Drops the empty slot of the missing pair
  
  final_roster <- bind_rows(active_roster, waitlist_roster)
} else {
  final_roster <- active_roster
}

# MERGE ALL original data back into the roster using the Teacher_ID
final_export <- final_roster %>%
  left_join(teachers, by = "Teacher_ID")

# Clean up the dataframe by moving First and Last Name to the front for easy reading
final_export <- final_export %>%
  relocate(all_of(c(first_col, last_col)), .after = Teacher_ID)

# 12. Export the final clean lists back to CSV
write.csv(final_export %>% filter(Status == "Active Study"), "Active_Study_Assigned.csv", row.names = FALSE)
write.csv(final_export %>% filter(Status == "Waitlist"), "Waitlist_Assigned.csv", row.names = FALSE)
