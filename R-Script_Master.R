# ==============================================================================
# ==============================================================================
###           CLASSIFICATION OF MOMENTARY OCCUPATIONAL ROLES                 ###
###                           CLEAN R-SCRIPT                               ###  
# ==============================================================================
# ==============================================================================

###                      📚 LOAD THE LIBRARIES 📚

# install.packages(c("readxl", "tidyverse", "openxlsx", "clipr","psych"))
library(readxl)
library(openxlsx)
library(clipr)
library(tidyverse)
library(lme4)
library(lmerTest)
library(psych)
library(sjPlot)

# ==============================================================================
#             I. SOCIO-DEMOGRAPHIC DESCRIPTIVE STATISTICS
# ==============================================================================

# ⚠️ The data_subset Excel-file contains the sample data ⚠️

# ==============================================================================

# 2. Load data first 1000 rows
df_traits_raw <- head(data_subset, 1000)

# 3. Data cleaning
df_traits_clean <- df_traits_raw %>%
  # Recode unrealistic age values (< 18) to NA (missing)
  mutate(alter = ifelse (alter < 18, NA, alter))

# Keep exactly 1 row per participant ID
participants_df <- df_traits_clean %>%
  distinct(code, .keep_all = TRUE)

# Verify unique sample size
cat("Unique participants in subset:", nrow(participants_df), "\n\n")

# 4. Continuous demographics measures (Age, Work Experience, Income)
age_stats <- participants_df %>%
  summarise(
    Measure = "Age (Years)",
    N_Valid = sum(!is.na(alter)),
    Mean = round(mean(alter, na.rm = TRUE), 2),
    SD = round(sd(alter, na.rm = TRUE), 2),
    Median = round(median(alter, na.rm = TRUE), 2),
    Min = min(alter, na.rm = TRUE),
    Max = max(alter, na.rm = TRUE),
    Missing = sum(is.na(alter))
  )

exp_stats <- participants_df %>%
  summarise(
    Measure = "Work Experience (Years)",
    N_Valid = sum(!is.na(berufserfahrung)),
    Mean = round(mean(berufserfahrung, na.rm = TRUE), 2),
    SD = round(sd(berufserfahrung, na.rm = TRUE), 2),
    Median = round(median(berufserfahrung, na.rm = TRUE), 2),
    Min = min(berufserfahrung, na.rm = TRUE),
    Max = max(berufserfahrung, na.rm = TRUE),
    Missing = sum(is.na(berufserfahrung))
  )

income_stats <- participants_df %>%
  summarise(
    Measure = "Gross Annual Income (€)",
    N_Valid = sum(!is.na(gehalt)),
    Mean = round(mean(gehalt, na.rm = TRUE), 2),
    SD = round(sd(gehalt, na.rm = TRUE), 2),
    Median = round(median(gehalt, na.rm = TRUE), 2),
    Min = min(gehalt, na.rm = TRUE),
    Max = max(gehalt, na.rm = TRUE),
    Missing = sum(is.na(gehalt))
  )
# Continuous variables into one table
continuous_summary <- bind_rows(age_stats, exp_stats, income_stats)

# 5. Categorical demographics (Counts & Percentages)
calc_freq_table <- function(data, variable_col, label_name) {
  data %>%
    group_by({{ variable_col }}) %>%
    summarise(Count = n(), .groups = "drop") %>%
    mutate(
      Variable = label_name,
      Pct_Total = round((Count / sum(Count)) * 100, 2),
      Pct_Valid = ifelse(is.na({{ variable_col }}), NA, round((Count / sum(Count[!is.na({{ variable_col }})])) * 100, 2))
    ) %>%
    rename(Category_Code = {{ variable_col }}) %>%
    select(Variable, Category_Code, Count, Pct_Total, Pct_Valid)
}

gender_summary    <- calc_freq_table(participants_df, geschlecht, "Gender")
edu_summary       <- calc_freq_table(participants_df, abschluss, "Education Level")
employment_summary<- calc_freq_table(participants_df, employment_type, "Employment Status")
industry_summary  <- calc_freq_table(participants_df, job_description, "Industry Sector")
position_summary  <- calc_freq_table(participants_df, roles3, "Professional Position")
residence_summary <- calc_freq_table(participants_df, Wohnort, "State of Residence")

# 6. Print results
print(continuous_summary)
print(gender_summary)
print(edu_summary)
print(employment_summary)
print(industry_summary)
print(position_summary)
print(residence_summary)

# 7. Export to an Excel workbook, clipboard, and text file

# --- OPTION A: Save to an Excel workbook (.xlsx) ---
all_sheets <- list(
  "Continuous"        = continuous_summary,
  "Gender"            = gender_summary,
  "Education"         = edu_summary,
  "Employment_Status" = employment_summary,
  "Industry_Sector"   = industry_summary,
  "Professional_Role" = position_summary,
  "State_Residence"   = residence_summary
)
write.xlsx(all_sheets, "Demographic_Results_Subset.xlsx")

# --- OPTION B: Copy to Clipboard ---
# (e.g., to paste Gender table directly into Google Sheets, run this line):
write_clip(gender_summary)

# --- OPTION C: Save all printed text output to a .txt file ---
sink("Demographics_Output_Text.txt")

print(continuous_summary)
print(gender_summary)
print(edu_summary)
print(employment_summary)
print(industry_summary)
print(position_summary)
print(residence_summary)
sink()

# ==============================================================================
# ==============================================================================
#                           II. DESCRIPTIVE STATISTICS
# ==============================================================================
# ==============================================================================

#                       ⚠️ Change of Excel_data_file ⚠️

# ==============================================================================
# A. IDENTIFIED MOMENTARY OCCUPATIONAL ROLES DESCRIPTIVE STATISTICS
# ==============================================================================

#
# A.2. IDENTIFIED MOMENTARY OCCUPATIONAL ROLES 
#

# 1. Load the first 1,000 rows
df_subset <- head(data_subset, 1000)

# 2. Define all 30 momentary occupational roles
binary_role_cols <- c(
  "Listener", "Learner", "Inquierer", "Organizer", "Decision-maker", 
  "Controller", "Corrector", "Analyst", "Informer", "Adviser", 
  "Innovator", "Problem-solver", "Leader", "Technician", "Helper", 
  "Coordinator", "Moderator", "Mentor", "Communicator", 
  "Plannificator", "recherche", "experter", "Interlocutor", 
  "Executive", "Reviewer", "Supporter", "General"
)

# 3. Calculate total selections per category and grand total
role_category_counts <- df_subset %>%
  summarise(across(
    any_of(binary_role_cols),
    ~ sum(!is.na(.) & . != 0) # Counts non-empty / coded selections (1s)
  )) %>%
  pivot_longer(
    cols = everything(),
    names_to = "Role_Category",
    values_to = "Count"
  ) %>%
  mutate(Percentage = round((Count / 1000) * 100, 2)) %>%
  arrange(desc(Count))

# 4. Print overall total and per-category table
cat("Total Role Selections Across All Categories:", sum(role_category_counts$Count), "\n\n")
print(role_category_counts, n = 30)

#
# A.2.IDENTIFIED MISSING MOMENTARY OCCUPATIONAL ROLES 
#

# 1. Load the first 1,000 rows
df_subset <- head(data_subset, 1000)

# 2. Define momentary occupational roles
binary_role_cols <- c(
  "Listener", "Learner", "Inquierer", "Organizer", "Decision-maker", 
  "Controller", "Corrector", "Analyst", "Informer", "Adviser", 
  "Innovator", "Problem-solver", "Leader", "Technician", "Helper", 
  "Coordinator", "Moderator", "Mentor", "Communicator", 
  "Plannificator", "recherche", "experter", "Interlocutor", 
  "Executive", "Reviewer", "Supporter", "General"
)

# 3. Calculate metrics
role_missing_summary <- df_subset %>%
  summarise(
    Total_Observations = n(),
    
    # Unanswered 
    Unanswered_Roles = sum(is.na(role_intro_01) | role_intro_01 == ""),
    Pct_Unanswered = (Unanswered_Roles / n()) * 100,
    
    # Uncoded
    Uncoded_Role_Categories = sum(rowSums(!is.na(select(., any_of(binary_role_cols)))) == 0),
    Pct_Uncoded = (Uncoded_Role_Categories / n()) * 100
  )

# Print results
print(role_missing_summary)

#
# A.3. IDENTIFIED MOMENTARY OCCUPATIONAL ROLES (count, mean, standard-deviation and percentages)
#

# 1. Extract the first 1,000 rows 
df_subset <- head(data_subset, 1000)

# 2. Define momentary occupational roles 
exact_role_cols <- c(
  "Listener", "Learner", "Inquierer", "Organizer", "Decision-maker", 
  "Controller", "Corrector", "Analyst", "Informer", "Adviser", 
  "Innovator", "Problem-solver", "Leader", "Technician", "Helper", 
  "Coordinator", "Moderator", "Mentor", "Communicator", 
  "Plannificator", "recherche", "experter", "Interlocutor", 
  "Executive", "Reviewer", "Supporter", "General",
  "Technical supporter", "Social supporter", "Specialist"
)

# 3. Calculate Frequency, Mean, and Standard Deviation 
role_descriptives_subset <- df_subset %>%
  select(any_of(exact_role_cols)) %>%
  summarise(across(
    everything(),
    list(
      Frequency = ~ sum(!is.na(.) & . != 0),
      Mean      = ~ mean(!is.na(.) & . != 0, na.rm = TRUE),
      SD        = ~ sd(!is.na(.) & . != 0, na.rm = TRUE)
    ),
    .names = "{.fn}_{.col}"
  )) %>%
  pivot_longer(
    cols = everything(),
    names_to = c(".value", "Role"),
    names_pattern = "(Frequency|Mean|SD)_(.*)"
  ) %>%
  mutate(
    Percentage = round(Mean * 100, 2),
    Mean        = round(Mean, 3),
    SD          = round(SD, 3)
  ) %>%
  arrange(desc(Frequency))

# 4. Print N, Mean, SD, and Percentage
print(role_descriptives_subset, n = 35)

# ==============================================================================
# B. ACTIVITY DESCRIPTIVE STATISTICS
# ==============================================================================

# 1. Extract the first 1,000 rows
df_subset <- head(data_subset, 1000)

# 2. Calculate answered activity descriptions
participant_activity_summary <- df_subset %>%
  mutate(has_activity = !is.na(obj_activity_01) & obj_activity_01 != "") %>%
  group_by(code) %>%
  summarise(
    total_beeps = n(),
    answered_activities = sum(has_activity),
    .groups = "drop"
  )

# 3. Overall Metrics
overall_activity_metrics <- participant_activity_summary %>%
  summarise(
    total_participants = n(),
    
    # Average number of answered activity descriptions 
    mean_answered_activities = mean(answered_activities),
    sd_answered_activities = sd(answered_activities),
    
    # Participants who answered all 10 activity prompts
    count_completed_all_10 = sum(answered_activities == 10),
    pct_completed_all_10 = (sum(answered_activities == 10) / n()) * 100
  )
# Print Results
print(overall_activity_metrics)

# ==============================================================================
# C. PERSONALITY STATES AND TRAITS DESCRIPTIVE STATISTICS
# ==============================================================================

# 1. Extract the first 1,000 rows 
df_subset <- head(data_subset, 1000)

# 2. Compute composite scores for states and traits
df_subset <- df_subset %>%
  rowwise() %>%
  mutate(
    # --- LEVEL-1 STATES (bfs Composites) ---
    bfs_extraversion      = mean(c_across(matches("(?i)bfs_ext")), na.rm = TRUE),
    bfs_conscientiousness = mean(c_across(matches("(?i)bfs_con")), na.rm = TRUE),
    bfs_agreeableness     = mean(c_across(matches("(?i)bfs_agr")), na.rm = TRUE),
    bfs_neuroticism       = mean(c_across(matches("(?i)bfs_neu")), na.rm = TRUE),
    bfs_openness          = mean(c_across(matches("(?i)bfs_opn")), na.rm = TRUE),
    
    # --- LEVEL-2 TRAITS (bfi-2 Composites) ---
    bfi_extraversion      = mean(c_across(matches("(?i)bfi2.*ext")), na.rm = TRUE),
    bfi_conscientiousness = mean(c_across(matches("(?i)bfi2.*con")), na.rm = TRUE),
    bfi_agreeableness     = mean(c_across(matches("(?i)bfi2.*agr")), na.rm = TRUE),
    bfi_neuroticism       = mean(c_across(matches("(?i)bfi2.*neu")), na.rm = TRUE),
    bfi_openness          = mean(c_across(matches("(?i)bfi2.*opn")), na.rm = TRUE)
  ) %>%
  ungroup()

# 3. Calculate descriptive statistics

# a. State Descriptive Statistics
state_vars <- df_subset %>% 
  select(bfs_extraversion, bfs_conscientiousness, bfs_agreeableness, bfs_neuroticism, bfs_openness)

print(describe(state_vars))

# b. Trait Descriptive Statistics 
trait_person_subset <- df_subset %>%
  group_by(code) %>%
  summarise(
    bfi_extraversion      = first(bfi_extraversion),
    bfi_conscientiousness = first(bfi_conscientiousness),
    bfi_agreeableness     = first(bfi_agreeableness),
    bfi_neuroticism       = first(bfi_neuroticism),
    bfi_openness          = first(bfi_openness),
    .groups = "drop"
  ) %>%
  select(starts_with("bfi_"))

print(describe(trait_person_subset))

# ==============================================================================
# ==============================================================================
####                    III. MULTILEVEL REGRESSION ANALYSIS
# ==============================================================================
# ==============================================================================

# ==============================================================================
# A. MODEL 0 (NULL MODEL)
# ==============================================================================

# 1. Load data first 1000 rows
df_analysis <- data_subset %>%
  slice(1:1000)

colnames(df_analysis) <- str_trim(colnames(df_analysis))

# 2. Compute composite scores for states and traits 
df_analysis <- df_analysis %>%
  rowwise() %>%
  mutate(
    bfs_extraversion      = mean(c_across(matches("(?i)bfs_ext")), na.rm = TRUE),
    bfs_conscientiousness = mean(c_across(matches("(?i)bfs_con")), na.rm = TRUE),
    bfs_agreeableness     = mean(c_across(matches("(?i)bfs_agr")), na.rm = TRUE),
    bfs_neuroticism       = mean(c_across(matches("(?i)bfs_neu")), na.rm = TRUE),
    bfs_openness          = mean(c_across(matches("(?i)bfs_opn")), na.rm = TRUE),
    
    bfi_extraversion      = mean(c_across(matches("(?i)bfi2.*ext")), na.rm = TRUE),
    bfi_conscientiousness = mean(c_across(matches("(?i)bfi2.*con")), na.rm = TRUE),
    bfi_agreeableness     = mean(c_across(matches("(?i)bfi2.*agr")), na.rm = TRUE),
    bfi_neuroticism       = mean(c_across(matches("(?i)bfi2.*neu")), na.rm = TRUE),
    bfi_openness          = mean(c_across(matches("(?i)bfi2.*opn")), na.rm = TRUE)
  ) %>%
  ungroup()

# 3. Define state variables
state_vars  <- c("bfs_extraversion", "bfs_conscientiousness", "bfs_agreeableness", "bfs_neuroticism", "bfs_openness")
state_names <- c("extraversion", "conscientiousness", "agreeableness", "neuroticism", "openness")

# Create output folder for Model 0 HTML tables
output_dir <- file.path(getwd(), "Model_0_Tables")
if (!dir.exists(output_dir)) dir.create(output_dir)

# 4. Run Model 0 for each state
for (i in 1:5) {
  st <- state_vars[i]
  nm <- state_names[i]
  
  # Null model formula: State ~ 1 + (1 | code)
  f0 <- as.formula(paste0("`", st, "` ~ 1 + (1 | code)"))
  m0 <- lmer(f0, data = df_analysis, REML = FALSE)
  
  # Print model summary to console
  print(summary(m0))
  
  # Export individual HTML file
  file_m0 <- file.path(output_dir, paste0("Model_0_Null_", nm, ".html"))
  tab_model(m0, 
            dv.labels = paste("Model 0 (Null) -", tools::toTitleCase(nm)), 
            show.stat = TRUE, 
            show.se = TRUE, 
            file = file_m0)
}

# ==============================================================================
# B. MODEL 1 FOR SERIE A, B, AND C 
# ==============================================================================

# 1. Load data first 1000 rows 
df_analysis <- data_subset %>% 
  slice_head(n = 1000)

# Clean column names
names(df_analysis) <- trimws(names(df_analysis))


# 2. Compute composites for states
df_analysis <- df_analysis %>%
  rowwise() %>%
  mutate(
    bfs_extraversion      = mean(c_across(matches("(?i)bfs_ext") & !matches("(?i)bfi")), na.rm = TRUE),
    bfs_conscientiousness = mean(c_across(matches("(?i)bfs_con") & !matches("(?i)bfi")), na.rm = TRUE),
    bfs_agreeableness     = mean(c_across(matches("(?i)bfs_agr") & !matches("(?i)bfi")), na.rm = TRUE),
    bfs_neuroticism       = mean(c_across(matches("(?i)bfs_neu") & !matches("(?i)bfi")), na.rm = TRUE),
    bfs_openness          = mean(c_across(matches("(?i)bfs_opn") & !matches("(?i)bfi")), na.rm = TRUE)
  ) %>%
  ungroup()

# 3. Definition of the three category level
broad_cols  <- c("Executive", "Supporter", "Interlocutor", "Reviewer", "General")
subcat_cols <- c("Technical supporter", "Social supporter", "Specialist")
micro_cols  <- c(
  "Listener", "Learner", "Inquierer", "Organizer", "Decision-maker", 
  "Controller", "Corrector", "Analyst", "Informer", "Adviser", 
  "Innovator", "Problem-solver", "Leader", "Technician", "Helper", 
  "Coordinator", "Moderator", "Mentor", "Communicator", 
  "Plannificator", "recherche", "experter"
)

all_role_cols <- c(broad_cols, subcat_cols, micro_cols)
df_analysis <- df_analysis %>%
  mutate(across(any_of(all_role_cols), ~ replace_na(., 0)))

# Formula builder helper for Model 1 
make_formula_m1 <- function(vars, st) {
  preds <- paste(paste0("`", vars, "`"), collapse = " + ")
  as.formula(paste0("`", st, "` ~ ", preds, " + (1 | code)"))
}

state_vars  <- c("bfs_extraversion", "bfs_conscientiousness", "bfs_agreeableness", "bfs_neuroticism", "bfs_openness")
state_names <- c("Extraversion", "Conscientiousness", "Agreeableness", "Neuroticism", "Openness")

# 4. Fit Model 1 for all three category level across the five dimensions
m1_broad  <- list()
m1_subcat <- list()
m1_micro  <- list()

for (i in 1:5) {
  st <- state_vars[i]
  
  m1_broad[[st]]  <- lmer(make_formula_m1(broad_cols, st), data = df_analysis, REML = FALSE)
  m1_subcat[[st]] <- lmer(make_formula_m1(subcat_cols, st), data = df_analysis, REML = FALSE)
  m1_micro[[st]]  <- lmer(make_formula_m1(micro_cols, st), data = df_analysis, REML = FALSE)
}

# 5. Generate Model 1 tables
# Broad Categories Model 1 Table
tab_model(
  m1_broad[["bfs_extraversion"]], m1_broad[["bfs_conscientiousness"]], 
  m1_broad[["bfs_agreeableness"]], m1_broad[["bfs_neuroticism"]], m1_broad[["bfs_openness"]],
  dv.labels = state_names, p.style = "stars", show.se = TRUE, show.stat = TRUE,
  file = "model1_broad_categories_5dimensions.html"
)

# Sub-Categories Model 1 Table
tab_model(
  m1_subcat[["bfs_extraversion"]], m1_subcat[["bfs_conscientiousness"]], 
  m1_subcat[["bfs_agreeableness"]], m1_subcat[["bfs_neuroticism"]], m1_subcat[["bfs_openness"]],
  dv.labels = state_names, p.style = "stars", show.se = TRUE, show.stat = TRUE,
  file = "model1_subcategories_5dimensions.html"
)

# Narrow Roles Model 1 Table
tab_model(
  m1_micro[["bfs_extraversion"]], m1_micro[["bfs_conscientiousness"]], 
  m1_micro[["bfs_agreeableness"]], m1_micro[["bfs_neuroticism"]], m1_micro[["bfs_openness"]],
  dv.labels = state_names, p.style = "stars", show.se = TRUE, show.stat = TRUE,
  file = "model1_micro_roles_5dimensions.html"
)

# ==============================================================================
# C. MODEL 2 FOR SERIE A, B,and C
# ==============================================================================

# 1. Load data first 1000 rows 
df_analysis <- data_subset %>% 
  slice_head(n = 1000)

# Clean column names
names(df_analysis) <- trimws(names(df_analysis))

# 2. Compute composites for states and traits
df_analysis <- df_analysis %>%
  rowwise() %>%
  mutate(
    bfs_extraversion      = mean(c_across(matches("(?i)bfs_ext") & !matches("(?i)bfi")), na.rm = TRUE),
    bfs_conscientiousness = mean(c_across(matches("(?i)bfs_con") & !matches("(?i)bfi")), na.rm = TRUE),
    bfs_agreeableness     = mean(c_across(matches("(?i)bfs_agr") & !matches("(?i)bfi")), na.rm = TRUE),
    bfs_neuroticism       = mean(c_across(matches("(?i)bfs_neu") & !matches("(?i)bfi")), na.rm = TRUE),
    bfs_openness          = mean(c_across(matches("(?i)bfs_opn") & !matches("(?i)bfi")), na.rm = TRUE),
    
    bfi_extraversion      = mean(c_across(matches("(?i)(bfi2|bfi).*ext") & !matches("(?i)bfs")), na.rm = TRUE),
    bfi_conscientiousness = mean(c_across(matches("(?i)(bfi2|bfi).*con") & !matches("(?i)bfs")), na.rm = TRUE),
    bfi_agreeableness     = mean(c_across(matches("(?i)(bfi2|bfi).*agr") & !matches("(?i)bfs")), na.rm = TRUE),
    bfi_neuroticism       = mean(c_across(matches("(?i)(bfi2|bfi).*neu") & !matches("(?i)bfs")), na.rm = TRUE),
    bfi_openness          = mean(c_across(matches("(?i)(bfi2|bfi).*opn") & !matches("(?i)bfs")), na.rm = TRUE)
  ) %>%
  ungroup()

# 3. Definition of the three category level
broad_cols  <- c("Executive", "Supporter", "Interlocutor", "Reviewer", "General")
subcat_cols <- c("Technical supporter", "Social supporter", "Specialist")
micro_cols  <- c(
  "Listener", "Learner", "Inquierer", "Organizer", "Decision-maker", 
  "Controller", "Corrector", "Analyst", "Informer", "Adviser", 
  "Innovator", "Problem-solver", "Leader", "Technician", "Helper", 
  "Coordinator", "Moderator", "Mentor", "Communicator", 
  "Plannificator", "recherche", "experter"
)

all_role_cols <- c(broad_cols, subcat_cols, micro_cols)
df_analysis <- df_analysis %>%
  mutate(across(any_of(all_role_cols), ~ replace_na(., 0)))

# Formula builder 
make_formula <- function(vars, trait, st) {
  preds <- paste(paste0("`", vars, "`"), collapse = " + ")
  as.formula(paste0("`", st, "` ~ ", preds, " + `", trait, "` + (1 | code)"))
}

state_vars <- c("bfs_extraversion", "bfs_conscientiousness", "bfs_agreeableness", "bfs_neuroticism", "bfs_openness")
trait_vars <- c("bfi_extraversion", "bfi_conscientiousness", "bfi_agreeableness", "bfi_neuroticism", "bfi_openness")
state_names <- c("Extraversion", "Conscientiousness", "Agreeableness", "Neuroticism", "Openness")

# 4. Fit Model 2 for all three category level across the five dimensions
m2_broad  <- list()
m2_subcat <- list()
m2_micro  <- list()

for (i in 1:5) {
  st <- state_vars[i]
  tr <- trait_vars[i]
  
  m2_broad[[st]]  <- lmer(make_formula(broad_cols, tr, st), data = df_analysis, REML = FALSE)
  m2_subcat[[st]] <- lmer(make_formula(subcat_cols, tr, st), data = df_analysis, REML = FALSE)
  m2_micro[[st]]  <- lmer(make_formula(micro_cols, tr, st), data = df_analysis, REML = FALSE)
}

# 5. Generate Model 2 tables
# Broad Categories Model 2 Table
tab_model(
  m2_broad[["bfs_extraversion"]], m2_broad[["bfs_conscientiousness"]], 
  m2_broad[["bfs_agreeableness"]], m2_broad[["bfs_neuroticism"]], m2_broad[["bfs_openness"]],
  dv.labels = state_names, p.style = "stars", show.se = TRUE, show.stat = TRUE,
  file = "model2_broad_categories_5dimensions.html"
)

# Sub-Categories Model 2 Table
tab_model(
  m2_subcat[["bfs_extraversion"]], m2_subcat[["bfs_conscientiousness"]], 
  m2_subcat[["bfs_agreeableness"]], m2_subcat[["bfs_neuroticism"]], m2_subcat[["bfs_openness"]],
  dv.labels = state_names, p.style = "stars", show.se = TRUE, show.stat = TRUE,
  file = "model2_subcategories_5dimensions.html"
)

# Narrow Categories Model 2 Table
tab_model(
  m2_micro[["bfs_extraversion"]], m2_micro[["bfs_conscientiousness"]], 
  m2_micro[["bfs_agreeableness"]], m2_micro[["bfs_neuroticism"]], m2_micro[["bfs_openness"]],
  dv.labels = state_names, p.style = "stars", show.se = TRUE, show.stat = TRUE,
  file = "model2_micro_roles_5dimensions.html"
)

