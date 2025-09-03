#================================================================#
#== SECTION 0: SETUP                                           ==#
#================================================================#

# --- Load all necessary libraries for the analysis ---
library(tidyverse)
library(dplyr)
library(readxl)
library(afex)
library(emmeans)
library(ggplot2)
library(kableExtra)
library(pwr)

# --- Perform a priori power analysis to determine required sample size ---
power_analysis_result <- pwr.t.test(
  n = NULL,                   # We are solving for n (sample size)
  d = 0.2,                    # Target a "small" effect size
  power = 0.80,               # Standard desired power of 80%
  sig.level = 0.05,           # Standard significance level of 5%
  type = "paired",            # For a within-subjects design
  alternative = "two.sided"   # Standard for a priori analysis
)

print(power_analysis_result)


#================================================================#
#== SECTION 1: DATA IMPORT AND CLEANING                        ==#
#================================================================#

# --- 1a. Import and Clean Main Experimental Data ---
experiment <- read_excel("Behavioural Task Data.xlsx")

experiment_cleaned <- experiment %>%
  filter(Is_Practice != 1) %>%                                     # Remove practice rounds
  select(-c(Is_Practice, Price_t1:Price_t11)) %>%                  # Remove unused price columns
  mutate(Round_Payment = if_else(Is_Decision == 1, NA_real_, Round_Payment)) %>% # Blank out payment in decision rows to prepare for filling
  group_by(PROLIFIC_PID, Asset_Label) %>%                           # Group by participant and trial
  fill(Price_t13, Round_Payment, .direction = "downup") %>%         # Fill in the correct payment info for each trial
  filter(Is_Decision == 1) %>%                                     # Keep only the single decision row for each trial
  select(-c(Is_Feedback)) %>%                                      # Remove feedback column
  ungroup()

# --- 1b. Import and Clean Page Time Data ---
pagetime_raw <- read_excel("BES Project PageTimes.xlsx")

# Define the specific page indices that correspond to the 12 decision rounds
decision_pages <- c(26, 31, 36, 41, 46, 51, 56, 61, 66, 71, 76, 81)

pagetime_cleaned <- pagetime_raw %>%
  filter(page_index %in% decision_pages) %>%      # Keep only the 12 decision pages
  select(
    PROLIFIC_PID,
    Round_Number = round_number,                  # Use the existing round number
    PageTime = `time_spent_on_page`
  )

# --- 1c. Import and Clean Individual Difference Survey Data ---
id_survey <- read_csv("Individual Difference Data.csv")

id_survey_cleaned <- id_survey %>%
  select(c(Q37:Q15, PROLIFIC_PID)) %>%             # Select relevant survey question columns
  rename(                                         # Rename columns to be more readable
    Consent = Q37,
    Financial_Education = `Q4...19`,
    Investment_Experience = `Q5...20`,
    Trading_Frequency = `Q8...21`,
    Self_Assessment = Q9_1,
    Diversification = QID11,
    Inflation = Q12,
    Repayment = Q13,
    Saving = Q14,
    Reinvestment = Q15
  ) %>%
  slice(-c(1:2))                                   # Remove the first two header rows from the CSV

id_survey_cleaned %>% count(Consent)              # All entries agreed to take part in this study

# --- 1d. Score the Financial Literacy Questions ---
correct_answers <- c(
  FL_Q2 = "Multiple businesses or investments",
  FL_Q3 = "The same",
  FL_Q4 = "£100 plus three percent",
  FL_Q5 = "More",
  FL_Q6 = "More than £150"
)

scored_id <- id_survey_cleaned %>%
  mutate(
    Score_Div = case_when(Diversification == correct_answers["FL_Q2"] ~ 1, TRUE ~ 0),
    Score_Inf = case_when(Inflation == correct_answers["FL_Q3"] ~ 1, TRUE ~ 0),
    Score_Repay = case_when(Repayment == correct_answers["FL_Q4"] ~ 1, TRUE ~ 0),
    Score_Save = case_when(Saving == correct_answers["FL_Q5"] ~ 1, TRUE ~ 0),
    Score_Reinvest = case_when(Reinvestment == correct_answers["FL_Q6"] ~ 1, TRUE ~ 0)
  ) %>%
  mutate(
    FL_Score = rowSums(select(., starts_with("Score_"))) # Sum scores for a composite FL_Score
  )

# --- 1e. Import and Clean Demographics Data ---
demographics <- read_excel("Behavioural Demographics.xlsx", skip = 1)

demographics_cleaned <- demographics %>%
  mutate(Age = as.numeric(`What is your age? (In Years)`)) %>% # Convert age to a number
  filter(!is.na(Age)) %>%                                     # Remove rows with non-numeric age
  select(
    PROLIFIC_PID,
    Gender = `What is your sex? - Selected Choice`,
    Age
  )


#================================================================#
#== SECTION 2: DATA MERGING AND PREPARATION                    ==#
#================================================================#

# --- 2a. Merge All Cleaned Datasets ---
# Join the experimental data with page times
experiment_with_pagetime <- left_join(experiment_cleaned, pagetime_cleaned, by = c("PROLIFIC_PID", "Round_Number"))

# Use inner_join to keep only participants present in ALL datasets
merged_df <- inner_join(experiment_with_pagetime, scored_id, by = "PROLIFIC_PID")
merged_df <- inner_join(merged_df, demographics_cleaned, by = "PROLIFIC_PID")

# --- 2b. Calculate Primary Dependent Variables (DE and PageTime) ---
# This creates the main dataframe for analysis, with one row per participant per condition
de <- merged_df %>%
  group_by(PROLIFIC_PID, Purchase_Price_Salience, Warning_Message_Category) %>%
  summarise(
    Participant_Avg_Time = mean(PageTime, na.rm = TRUE), # Calculate mean page time for this condition
    RG = sum(Stock_Trend == 'winning' & Decision == 'sell'),
    PG = sum(Stock_Trend == 'winning' & Decision == 'hold'),
    RL = sum(Stock_Trend == 'losing' & Decision == 'sell'),
    PL = sum(Stock_Trend == 'losing' & Decision == 'hold'),
    FL_Score = first(FL_Score),
    Gender = first(Gender),
    .groups = 'drop'
  ) %>%
  mutate(
    PGR = ifelse((RG + PG) == 0, 0, RG / (RG + PG)),
    PLR = ifelse((RL + PL) == 0, 0, RL / (RL + PL)),
    DE = PGR - PLR # Calculate final Disposition Effect score
  )


#================================================================#
#== SECTION 3: DESCRIPTIVE STATISTICS                          ==#
#================================================================#

# --- 3a. Create a Summary of Unique Participants ---
# This is used for generating demographic and survey response counts
participant_summary <- merged_df %>%
  distinct(PROLIFIC_PID, .keep_all = TRUE)

# --- 3b. Generate Counts for Survey Responses and Demographics ---
age_summary <- participant_summary %>%
  summarise(Mean = mean(Age, na.rm = TRUE), SD = sd(Age, na.rm = TRUE)) %>%
  pivot_longer(everything(), names_to = "response", values_to = "value") %>%
  mutate(column_name = "Age")

value_counts <- participant_summary %>%
  select(Financial_Education, Investment_Experience, Trading_Frequency, Gender) %>%
  pivot_longer(everything(), names_to = "column_name", values_to = "response") %>%
  filter(!is.na(response)) %>%
  count(column_name, response, name = "count") %>%
  arrange(column_name, desc(count))

final_summary <- bind_rows(value_counts, age_summary)
print("--- Value Counts for Survey Responses (Matching Final Participants) ---")
print(final_summary, n = 20)

# --- 3c. Generate Counts for Each Financial Literacy Score Group ---
fl_score_counts <- participant_summary %>%
  group_by(FL_Score) %>%
  summarise(Count = n()) %>%
  arrange(FL_Score)
print("--- Counts for Each Financial Literacy Score Group ---")
print(fl_score_counts)

# --- 3d. Generate Descriptive Statistics for Main Conditions ---
descriptive_stats <- de %>%
  group_by(Purchase_Price_Salience, Warning_Message_Category) %>%
  summarise(
    N = n(),
    Mean_DE = mean(DE, na.rm = TRUE),
    SD_DE = sd(DE, na.rm = TRUE),
    Mean_PageTime = mean(Participant_Avg_Time, na.rm = TRUE),
    .groups = 'drop'
  )
print("--- Descriptive Statistics for Each Condition (with Page Time) ---")
print(descriptive_stats)


#================================================================#
#== SECTION 4: PRIMARY ANALYSIS (DISPOSITION EFFECT)           ==#
#================================================================#

# --- 4a. Main ANOVA for Disposition Effect ---
afex_results <- aov_ez(
  id = "PROLIFIC_PID",
  dv = "DE",
  data = de,
  within = c("Purchase_Price_Salience", "Warning_Message_Category")
)
print("--- afex ANOVA Results for Disposition Effect ---")
print(afex_results)

# --- 4b. Post-Hoc Test for Disposition Effect ---
# Run if the main effect of Warning_Message_Category is significant
print("--- Post-Hoc Test for Warning Message on DE ---")
emmeans(afex_results, ~ Warning_Message_Category) %>%
  pairs(adjust = "tukey")

# --- 4c. One-Sample T-Tests for Specific DE Hypotheses ---
h1_test <- de %>%
  filter(Purchase_Price_Salience == "high" & Warning_Message_Category == "none") %>%
  t_test(DE ~ 1, mu = 0, alternative = "greater") # Test if DE > 0 in control

h2_test <- de %>%
  filter(Purchase_Price_Salience == "low") %>%
  t_test(DE ~ 1, mu = 0, alternative = "less")    # Test if DE <= 0

h3_test <- de %>%
  filter(Warning_Message_Category == "general") %>%
  t_test(DE ~ 1, mu = 0, alternative = "less")    # Test if DE <= 0

h4_test <- de %>%
  filter(Warning_Message_Category == "CI") %>%
  t_test(DE ~ 1, mu = 0, alternative = "less")      # Test if DE <= 0

print("--- One-Sample T-Test Results for DE ---")
print(h1_test); print(h2_test); print(h3_test); print(h4_test)


#================================================================#
#== SECTION 5: SECONDARY ANALYSIS (PAGE TIME)                  ==#
#================================================================#

# --- 5a. Mixed ANOVA for Page Time ---
# Convert FL_Score to a factor for the ANOVA model
de_factored <- de %>%
  mutate(FL_Score = as.factor(FL_Score))

pagetime_anova_results <- aov_ez(
  id = "PROLIFIC_PID",
  dv = "Participant_Avg_Time",
  data = de_factored,
  between = "FL_Score",
  within = c("Purchase_Price_Salience", "Warning_Message_Category")
)
print("--- Mixed ANOVA Results for Page Time ---")
print(pagetime_anova_results)

# --- 5b. Post-Hoc Tests for Page Time ---
# Run if main effects in the page time ANOVA are significant
print("--- Post-Hoc Test for Warning Message on Page Time ---")
emmeans(pagetime_anova_results, ~ Warning_Message_Category) %>%
  pairs(adjust = "tukey")

print("--- Post-Hoc Test for Financial Literacy on Page Time ---")
emmeans(pagetime_anova_results, ~ FL_Score) %>%
  pairs(adjust = "tukey")


#================================================================#
#== SECTION 6: VISUALIZATIONS                                  ==#
#================================================================#

# --- 6a. Plot: Main Effect of Warning Message on Disposition Effect ---
# First, create the summary data needed for the plot
plot_data_de <- de %>%
  group_by(Warning_Message_Category) %>%
  summarise(
    Mean_DE = mean(DE),
    SE_DE = sd(DE) / sqrt(n())
  )

# Create the formatted dot plot
ggplot(plot_data_de, aes(x = Warning_Message_Category, y = Mean_DE, color = Warning_Message_Category)) +
  geom_errorbar(aes(ymin = Mean_DE - SE_DE, ymax = Mean_DE + SE_DE), width = 0.1, linewidth = 1.2) +
  geom_point(size = 5) +
  labs(x = "Warning Message Type", y = "Average Disposition Effect (DE)") +
  theme_linedraw(base_size = 14) +
  theme(
    plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
    axis.title.x = element_text(size = 12, face = "bold"),
    axis.title.y = element_text(size = 12, face = "bold"),
    axis.text.x = element_text(size = 10, face = "bold"),
    legend.position = "none"
  ) +
  scale_x_discrete(labels = c("CI"="Interval", "general"="General", "none"="None"))


# --- 6b. Plot: Interaction of Warning and Financial Literacy on Page Time ---
ggplot(de, aes(x = Warning_Message_Category, y = Participant_Avg_Time, fill = Warning_Message_Category)) +
  # Make the violin plot slightly transparent so overlays are visible
  geom_violin(alpha = 0.8) +
  # This calculates the mean +/- standard error and draws it as a pointrange
  # The black color helps it stand out against the fill
  stat_summary(fun.data = "mean_se", geom = "errorbar", width = 0.8) +
  stat_summary(fun = "mean", geom = "point", shape = 21, size = 1, fill = "red") +
  # Zoom in on the y-axis
  coord_cartesian(ylim = c(0, 35)) +
  # Add labels and a title
  labs(
    x = "Warning Message Type",
    y = "Average Page Time (s) Per Participant"
  ) +
  # Apply a clean theme and formatting
  theme_linedraw(base_size = 14) +
  theme(
    legend.position = "none",
    axis.title.x = element_text(size = 12, face = "bold"),
    axis.title.y = element_text(size = 12, face = "bold"),
    strip.text = element_text(size = 10)
  ) +
  scale_x_discrete(labels = c("CI"="Interval", "general"="General", "none"="None"))

# --- 6c. Plot: Main effect of Financial Literacy on Page Time ---
ggplot(de, aes(x = FL_Score, y = Participant_Avg_Time)) +
  stat_summary(fun.data = "mean_se", geom = "errorbar", width = 0.2, color = "black") +
  stat_summary(fun = "mean", geom = "line", aes(group = 1), color = "steelblue", linewidth = 1) +
  stat_summary(fun = "mean", geom = "point", size = 4, color = "steelblue") +
  labs(
    x = "Financial Literacy Score",
    y = "Average Page Time (s)"
  ) +
  theme_linedraw(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    axis.title.x = element_text(size = 12, face = "bold"),
    axis.title.y = element_text(size = 12, face = "bold")
  )