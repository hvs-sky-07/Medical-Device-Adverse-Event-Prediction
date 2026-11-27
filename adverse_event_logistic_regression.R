# ITAO7128 Assignment 2 — FDA Medical Device Adverse Event Analysis
# Student: 40502638

library(tidyverse)
library(caret)
library(pROC)
library(gridExtra)
library(scales)
library(readr)

# LOAD DATA
df <- read_csv("data/student_15_data.csv")  # see data/README.md
# view(df)  # interactive viewer, uncomment in RStudio
cat("Rows:", nrow(df), "\nColumns:", ncol(df), "\n")


# DATA QUALITY — STEP 1: Handle missing/unknown values FIRST (while still character)
# Must do this BEFORE converting to factors
# ifelse() on a factor returns numeric codes
df <- df %>%
  mutate(across(
    c(health_professional, single_use_flag, device_availabilitystr,
      device_evaluated_by_manstr),
    ~ifelse(. %in% c("*", "", " ", "U"), NA, .)
  ))

# STEP 2: Fix health_professional labels while still character
df <- df %>%
  mutate(health_professional = case_when(
    health_professional == "Y" ~ "Yes",
    health_professional == "N" ~ "No",
    health_professional == "I" ~ "Unknown",
    health_professional %in% c("*", "U", "") ~ NA_character_,
    TRUE ~ NA_character_
  ))

# Simplify device_operator into 3 business-relevant groups
# This reduces noise from 20+ sparse subcategories
df <- df %>%
  mutate(operator_group = case_when(
    device_operatorstr %in% c("HEALTH PROFESSIONAL", "PHYSICIAN",
                              "NURSE", "DENTIST",
                              "OTHER HEALTH CARE PROFESSIONAL",
                              "RADIOLOGIC TECHNOLOGIST",
                              "MEDICAL TECHNOLOGIST") ~ "Health Professional",
    device_operatorstr %in% c("LAY USER/PATIENT",
                              "PATIENT FAMILY MEMBER OR FRIEND",
                              "HOME HEALTH AIDE") ~ "Lay User / Patient",
    device_operatorstr %in% c("SERVICE AND TESTING PERSONNEL",
                              "BIOMEDICAL ENGINEER",
                              "MEDICAL EQUIPMENT COMPANY TECHNICIAN/REPRESENTATIVE",
                              "SERVICE PERSONNEL",
                              "HOSPITAL SERVICE TECHNICIAN") ~ "Technical Staff",
    TRUE ~ NA_character_
  ))

# Standardise device_availabilitystr labels
df <- df %>%
  mutate(device_availability_grp = case_when(
    device_availabilitystr == "Yes" ~ "Available",
    device_availabilitystr == "No" ~ "Not Available",
    device_availabilitystr == "Device was returned to manufacturer" ~ "Returned",
    device_availabilitystr == "No answer provided" ~ NA_character_,
    device_availabilitystr == "I" ~ NA_character_,
    TRUE ~ NA_character_
  ))

# DATA QUALITY — STEP 2: Convert to factors
df <- df %>%
  mutate(
    adverse_event_flag      = factor(adverse_event_flag, levels = c("N", "Y")),
    health_professional     = factor(health_professional,
                                     levels = c("No", "Unknown", "Yes")),
    single_use_flag         = factor(single_use_flag, levels = c("N", "Y")),
    device_class            = factor(device_class),
    operator_group          = factor(operator_group,
                                     levels = c("Lay User / Patient",
                                                "Technical Staff",
                                                "Health Professional")),
    device_availability_grp = factor(device_availability_grp,
                                     levels = c("Not Available",
                                                "Returned",
                                                "Available")),
    event_location          = factor(event_location, ordered = TRUE),
    patient_problems        = factor(patient_problems)
  )

# STEP 3: Check encoding worked
cat("health_professional levels:\n")
print(levels(df$health_professional))
cat("\nValue counts:\n")
print(table(df$health_professional, useNA = "always"))

# STEP 4: Dependent variable distribution check
cat("\nDependent Variable Distribution:\n")
dv_table <- table(df$adverse_event_flag)
print(dv_table)
cat("\nProportions:\n")
print(round(prop.table(dv_table) * 100, 1))

# DATA QUALITY — STEP 5: Full missing value audit (all variables)
full_missing <- df %>%
  summarise(across(everything(),
                   ~round(sum(is.na(.)) / n() * 100, 1))) %>%
  pivot_longer(everything(),
               names_to  = "Variable",
               values_to = "Pct_Missing") %>%
  filter(Pct_Missing > 0) %>%
  arrange(desc(Pct_Missing))

cat("\nAll variables with missing values (%):\n")
print(full_missing)

# DESCRIPTIVE STATISTICS
cat("\nSummary of key variables:\n")
summary(df %>% select(adverse_event_flag, health_professional,
                      single_use_flag, device_class,
                      operator_group, device_availability_grp))

# Numeric variable summaries — reporter_occupation_code is a continuous
# device complexity index per the data dictionary (0=least, 100=most complex)
cat("\nDescriptive stats — reporter_occupation_code (complexity index):\n")
df %>%
  group_by(adverse_event_flag) %>%
  summarise(
    Mean   = round(mean(reporter_occupation_code, na.rm = TRUE), 2),
    Median = round(median(reporter_occupation_code, na.rm = TRUE), 2),
    SD     = round(sd(reporter_occupation_code, na.rm = TRUE), 2),
    Min    = round(min(reporter_occupation_code, na.rm = TRUE), 2),
    Max    = round(max(reporter_occupation_code, na.rm = TRUE), 2),
    n      = sum(!is.na(reporter_occupation_code))
  ) %>%
  print()

# VISUALISATION 1: Adverse Event Rate by Device Class
# Business framing: risk stratification by FDA class
p_class <- df %>%
  filter(device_class %in% c("1", "2", "3")) %>%
  group_by(device_class) %>%
  summarise(
    ae_rate = mean(adverse_event_flag == "Y", na.rm = TRUE),
    n = n(),
    .groups = "drop"
  ) %>%
  mutate(risk_label = c("Class 1\nLow Risk",
                        "Class 2\nModerate Risk",
                        "Class 3\nHigh Risk")) %>%
  ggplot(aes(x = risk_label, y = ae_rate, fill = device_class)) +
  geom_col(width = 0.55) +
  geom_text(aes(label = paste0(round(ae_rate * 100, 1), "%\n(n=", comma(n), ")")),
            vjust = -0.3, size = 4, fontface = "bold") +
  scale_fill_manual(values = c("1" = "#27AE60",
                               "2" = "#F39C12",
                               "3" = "#E74C3C")) +
  scale_y_continuous(labels = percent,
                     expand = expansion(mult = c(0, 0.2)),
                     limits = c(0, 0.55)) +
  labs(
    title    = "Adverse Event Rate by FDA Device Risk Class",
    subtitle = "Higher-class devices show substantially elevated adverse event rates",
    x        = "FDA Device Class",
    y        = "Adverse Event Rate",
    caption  = paste0("Source: FDA MAUDE database | n = ",
                      comma(sum(df$device_class %in% c("1","2","3"))))
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "none",
        plot.title    = element_text(face = "bold"),
        plot.subtitle = element_text(colour = "grey40"))

print(p_class)

# VISUALISATION 2: Single-Use vs Reusable Device Risk
# Business framing: procurement and device lifecycle risk
p_suf <- df %>%
  filter(!is.na(single_use_flag)) %>%
  group_by(single_use_flag) %>%
  summarise(
    ae_rate = mean(adverse_event_flag == "Y", na.rm = TRUE),
    n = n(),
    .groups = "drop"
  ) %>%
  mutate(label = ifelse(single_use_flag == "Y",
                        "Single-Use Device",
                        "Reusable Device")) %>%
  ggplot(aes(x = label, y = ae_rate, fill = single_use_flag)) +
  geom_col(width = 0.5) +
  geom_text(aes(label = paste0(round(ae_rate * 100, 1), "%\n(n=", comma(n), ")")),
            vjust = -0.3, size = 4.5, fontface = "bold") +
  scale_fill_manual(values = c("N" = "#2980B9", "Y" = "#E74C3C")) +
  scale_y_continuous(labels = percent,
                     expand = expansion(mult = c(0, 0.2))) +
  labs(
    title    = "Adverse Event Rate: Single-Use vs Reusable Devices",
    subtitle = "Single-use devices carry significantly higher adverse event risk",
    x        = "Device Type",
    y        = "Adverse Event Rate",
    caption  = "Source: FDA MAUDE database"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "none",
        plot.title    = element_text(face = "bold"),
        plot.subtitle = element_text(colour = "grey40"))

print(p_suf)

# VISUALISATION 3: Operator Risk Profile
# Business framing: who is operating the device matters for safety
# FIX 3: Subtitle updated — removed causal claim about use error
p_operator <- df %>%
  filter(!is.na(operator_group)) %>%
  group_by(operator_group) %>%
  summarise(
    ae_rate = mean(adverse_event_flag == "Y", na.rm = TRUE),
    n = n(),
    .groups = "drop"
  ) %>%
  ggplot(aes(x = reorder(operator_group, ae_rate),
             y = ae_rate,
             fill = operator_group)) +
  geom_col(width = 0.5) +
  geom_text(aes(label = paste0(round(ae_rate * 100, 1), "%\n(n=", comma(n), ")")),
            hjust = -0.1, size = 4, fontface = "bold") +
  coord_flip() +
  scale_fill_manual(values = c("Lay User / Patient"  = "#E74C3C",
                               "Technical Staff"     = "#F39C12",
                               "Health Professional" = "#27AE60")) +
  scale_y_continuous(labels = percent,
                     expand = expansion(mult = c(0, 0.2))) +
  labs(
    title    = "Adverse Event Rate by Device Operator Group",
    subtitle = "Lay users report the highest adverse event rate across all device operator groups",
    x        = "",
    y        = "Adverse Event Rate",
    caption  = "Source: FDA MAUDE database"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "none",
        plot.title    = element_text(face = "bold"),
        plot.subtitle = element_text(colour = "grey40"))

print(p_operator)

# VISUALISATION 4: Device Availability x Adverse Event
# Business framing: post-incident device investigation patterns
p_avail <- df %>%
  filter(!is.na(device_availability_grp)) %>%
  group_by(device_availability_grp) %>%
  summarise(
    ae_rate = mean(adverse_event_flag == "Y", na.rm = TRUE),
    n = n(),
    .groups = "drop"
  ) %>%
  ggplot(aes(x = reorder(device_availability_grp, ae_rate),
             y = ae_rate,
             fill = device_availability_grp)) +
  geom_col(width = 0.5) +
  geom_text(aes(label = paste0(round(ae_rate * 100, 1), "%\n(n=", comma(n), ")")),
            hjust = -0.1, size = 4, fontface = "bold") +
  coord_flip() +
  scale_fill_manual(values = c("Available"     = "#27AE60",
                               "Returned"      = "#F39C12",
                               "Not Available" = "#E74C3C")) +
  scale_y_continuous(labels = percent,
                     expand = expansion(mult = c(0, 0.25))) +
  labs(
    title    = "Adverse Event Rate by Post-Incident Device Availability",
    subtitle = "Devices returned to manufacturers show highest adverse event association",
    x        = "",
    y        = "Adverse Event Rate",
    caption  = "Source: FDA MAUDE database"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "none",
        plot.title    = element_text(face = "bold"),
        plot.subtitle = element_text(colour = "grey40"))

print(p_avail)

# VISUALISATION 5: Risk Matrix — Device Class x Operator Group
# Business framing: where to prioritise safety monitoring effort
p_heatmap <- df %>%
  filter(device_class %in% c("1", "2", "3"),
         !is.na(operator_group)) %>%
  group_by(device_class, operator_group) %>%
  summarise(
    ae_rate = mean(adverse_event_flag == "Y", na.rm = TRUE),
    n = n(),
    .groups = "drop"
  ) %>%
  filter(n > 50) %>%
  mutate(device_label = case_when(
    device_class == "1" ~ "Class 1\n(Low Risk)",
    device_class == "2" ~ "Class 2\n(Moderate)",
    device_class == "3" ~ "Class 3\n(High Risk)"
  )) %>%
  ggplot(aes(x = device_label, y = operator_group, fill = ae_rate)) +
  geom_tile(colour = "white", linewidth = 1.5) +
  geom_text(aes(label = paste0(round(ae_rate * 100, 1), "%")),
            size = 5, fontface = "bold", colour = "white") +
  scale_fill_gradient(low = "#F9E79F", high = "#C0392B",
                      labels = percent, name = "AE Rate") +
  labs(
    title    = "Safety Risk Matrix: Device Class x Operator Group",
    subtitle = "Darkest cells represent highest priority areas for client safety monitoring",
    x        = "FDA Device Class",
    y        = "Device Operator",
    caption  = "Source: FDA MAUDE database | Cells with n < 50 excluded"
  ) +
  theme_minimal(base_size = 12) +
  theme(plot.title    = element_text(face = "bold"),
        plot.subtitle = element_text(colour = "grey40"),
        legend.position = "right")

print(p_heatmap)

# VISUALISATION 6: Health Professional Reporting
# Business framing: who reports and how it affects AE identification
p_hp <- df %>%
  filter(!is.na(health_professional)) %>%
  count(health_professional, adverse_event_flag) %>%
  group_by(health_professional) %>%
  mutate(pct = n / sum(n)) %>%
  ungroup() %>%
  ggplot(aes(x = health_professional, y = pct, fill = adverse_event_flag)) +
  geom_col(width = 0.55) +
  geom_text(aes(label = paste0(round(pct * 100, 1), "%")),
            position = position_stack(vjust = 0.5),
            colour = "white", size = 4, fontface = "bold") +
  scale_fill_manual(values = c("N" = "#2980B9", "Y" = "#E74C3C"),
                    labels = c("Product Problem Only", "Adverse Event"),
                    name = "") +
  scale_y_continuous(labels = percent) +
  labs(
    title    = "Adverse Event Composition by Reporter Type",
    subtitle = "Health professionals identify adverse events at twice the rate of non-professionals",
    x        = "Reporter is Health Professional",
    y        = "Proportion of Reports",
    caption  = "Source: FDA MAUDE database"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom",
        plot.title    = element_text(face = "bold"),
        plot.subtitle = element_text(colour = "grey40"))

print(p_hp)

# VISUALISATION 7: Health Professional x Device Complexity
# Business framing: does professional expertise matter across complexity tiers?
p_hp_complexity <- df %>%
  filter(health_professional %in% c("Yes", "No"),
         !is.na(event_location)) %>%
  group_by(health_professional, event_location) %>%
  summarise(
    ae_rate = mean(adverse_event_flag == "Y", na.rm = TRUE),
    n       = n(),
    .groups = "drop"
  ) %>%
  filter(n > 30) %>%
  ggplot(aes(x = event_location, y = ae_rate, fill = health_professional)) +
  geom_col(position = "dodge", width = 0.65) +
  geom_text(aes(label = paste0(round(ae_rate * 100, 1), "%")),
            position = position_dodge(width = 0.65),
            vjust = -0.4, size = 3.2, fontface = "bold") +
  scale_fill_manual(values = c("Yes" = "#27AE60", "No" = "#E74C3C"),
                    name = "Health Professional") +
  scale_y_continuous(labels = percent,
                     expand = expansion(mult = c(0, 0.2))) +
  labs(
    title    = "Adverse Event Rate: Reporter Type x Device Complexity",
    subtitle = "Health professionals report higher AE rates consistently across all complexity tiers",
    x        = "Device Complexity Tier (1 = Lowest, 5 = Highest)",
    y        = "Adverse Event Rate",
    caption  = "Source: FDA MAUDE database | Groups with n < 30 excluded"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom",
        plot.title    = element_text(face = "bold"),
        plot.subtitle = element_text(colour = "grey40"))

print(p_hp_complexity)

# Cross-tabulation: health_professional x adverse_event_flag
h1_table <- table(df$health_professional, df$adverse_event_flag)
cat("Cross-tabulation: health_professional x adverse_event_flag\n")
print(h1_table)

cat("\nRow proportions (% adverse events within each group):\n")
round(prop.table(h1_table, margin = 1) * 100, 1)

# MEASURES OF ASSOCIATION
# Chi-squared + Cramér's V for all 5 hypothesis variables
# Cramér's V gives effect size (0 = no association, 1 = perfect)

cramers_v <- function(tbl) {
  chi2 <- chisq.test(tbl)$statistic
  n    <- sum(tbl)
  k    <- min(nrow(tbl), ncol(tbl))
  sqrt(chi2 / (n * (k - 1)))
}

hypothesis_vars <- c("health_professional", "single_use_flag",
                     "device_class", "operator_group",
                     "device_availability_grp")

assoc_results <- map_dfr(hypothesis_vars, function(v) {
  tbl  <- table(df[[v]], df$adverse_event_flag)
  test <- chisq.test(tbl)
  data.frame(
    Variable    = v,
    Chi_Sq      = round(test$statistic, 2),
    df_         = test$parameter,
    P_Value     = format(test$p.value, scientific = TRUE, digits = 3),
    CramersV    = round(cramers_v(tbl), 3),
    Significant = ifelse(test$p.value < 0.05, "Yes", "No")
  )
})

cat("\nMeasures of Association (Hypothesis Variables):\n")
print(assoc_results)

# ============================================================
# FIX 1: Create model_df as a separate copy of df
# Visualisations and descriptive stats use df (full cleaned data)
# All modelling uses model_df (rare levels removed, stable)
# This avoids modifying df and keeps the two purposes separate
# ============================================================
model_df <- df

# FIX 2: Recode device_evaluated_by_manstr into interpretable groups
# Raw values in this dataset are Y, N, R (confirmed from earlier output)
# Creating device_evaluated_grp for cleaner model interpretation
model_df <- model_df %>%
  mutate(device_evaluated_grp = case_when(
    device_evaluated_by_manstr %in% c("Y") ~ "Evaluated",
    device_evaluated_by_manstr %in% c("N") ~ "Not Evaluated",
    device_evaluated_by_manstr %in% c("R") ~ "Returned",
    TRUE ~ NA_character_
  ),
  device_evaluated_grp = factor(device_evaluated_grp,
                                levels = c("Not Evaluated",
                                           "Returned",
                                           "Evaluated")))

cat("\ndevice_evaluated_grp distribution:\n")
print(table(model_df$device_evaluated_grp, useNA = "always"))

# TRAIN / TEST SPLIT
# Seed = student number for reproducibility
set.seed(40502638)

# Remove rare factor levels on model_df only (not df)
# Rare = fewer than 50 observations — prevents sparse category estimation issues
for (v in names(model_df)[sapply(model_df, is.factor)]) {
  if (v == "adverse_event_flag") next
  counts <- table(model_df[[v]])
  rare   <- names(counts[counts < 50])
  if (length(rare) > 0) {
    model_df[[v]][model_df[[v]] %in% rare] <- NA
    model_df[[v]] <- droplevels(model_df[[v]])
  }
}

# Drop any factor that collapsed to 1 level after rare removal
single_level_vars <- names(model_df)[sapply(model_df, function(x) {
  is.factor(x) && nlevels(x) < 2
})]
cat("\nDropping single-level factors:", paste(single_level_vars, collapse = ", "), "\n")
model_df <- model_df %>% select(-any_of(single_level_vars))

idx        <- createDataPartition(model_df$adverse_event_flag, p = 0.7, list = FALSE)
train_data <- model_df[idx, ]
test_data  <- model_df[-idx, ]

cat("Training set:", nrow(train_data), "rows |",
    round(mean(train_data$adverse_event_flag == "Y", na.rm = TRUE) * 100, 1),
    "% adverse events\n")
cat("Test set:", nrow(test_data), "rows\n")

# Create consistent dataset — drop NAs across all model variables
# This ensures AIC/BIC/LRT comparisons are valid across all 3 models
model_vars_all <- c("adverse_event_flag",
                    "health_professional", "single_use_flag",
                    "device_class", "operator_group",
                    "device_availability_grp", "event_location",
                    "patient_problems", "device_evaluated_grp",
                    "reporter_occupation_code")

train_clean <- train_data %>% drop_na(any_of(model_vars_all))
test_clean  <- test_data  %>% drop_na(any_of(model_vars_all))

cat("Consistent training set:", nrow(train_clean), "rows\n")
cat("Consistent test set:", nrow(test_clean), "rows\n")
cat("Rows dropped from training:",
    nrow(train_data) - nrow(train_clean), "\n")
cat("AE rate in clean training set:",
    round(mean(train_clean$adverse_event_flag == "Y") * 100, 1), "%\n")

# MODEL 1: Core hypothesis variables only — baseline model
model1 <- glm(
  adverse_event_flag ~ health_professional +
    single_use_flag +
    device_class +
    operator_group +
    device_availability_grp,
  data   = train_clean,
  family = binomial(link = "logit")
)

# MODEL 2: Hypothesis variables + device complexity and patient context
model2 <- glm(
  adverse_event_flag ~ health_professional +
    single_use_flag +
    device_class +
    operator_group +
    device_availability_grp +
    event_location +
    patient_problems,
  data   = train_clean,
  family = binomial(link = "logit")
)

# MODEL 3: Full model — adds manufacturer evaluation and complexity index
# device_evaluated_grp: post-incident investigation behaviour
# reporter_occupation_code: continuous device complexity index (data dictionary)
model3 <- glm(
  adverse_event_flag ~ health_professional +
    single_use_flag +
    device_class +
    operator_group +
    device_availability_grp +
    event_location +
    patient_problems +
    device_evaluated_grp +
    reporter_occupation_code,
  data   = train_clean,
  family = binomial(link = "logit")
)

# Confirm all three use same number of observations — required for valid LRT
cat("\nObservations per model:",
    nobs(model1), nobs(model2), nobs(model3), "\n")

# MODEL COMPARISON TABLE
mcfadden_r2 <- function(model) {
  1 - (logLik(model) / logLik(update(model, . ~ 1)))
}

comparison_table <- data.frame(
  Model = c("Model 1: Hypothesis Only",
            "Model 2: + Complexity",
            "Model 3: + Manufacturer Evaluation"),
  AIC         = round(c(AIC(model1), AIC(model2), AIC(model3)), 2),
  BIC         = round(c(BIC(model1), BIC(model2), BIC(model3)), 2),
  Resid_Dev   = round(c(deviance(model1), deviance(model2), deviance(model3)), 2),
  McFadden_R2 = round(c(as.numeric(mcfadden_r2(model1)),
                        as.numeric(mcfadden_r2(model2)),
                        as.numeric(mcfadden_r2(model3))), 4),
  Obs_Used    = c(nobs(model1), nobs(model2), nobs(model3))
)

cat("\n============================================================\n")
cat("MODEL COMPARISON — TRAINING SET (consistent sample)\n")
cat("============================================================\n")
print(comparison_table)

# LIKELIHOOD RATIO TESTS
cat("\nLRT: Model 1 vs Model 2\n")
print(anova(model1, model2, test = "Chisq"))

cat("\nLRT: Model 2 vs Model 3\n")
print(anova(model2, model3, test = "Chisq"))

cat("\nLRT: Model 1 vs Model 3 (overall improvement)\n")
print(anova(model1, model3, test = "Chisq"))

# COEFFICIENT SUMMARIES
cat("\nMODEL 1 COEFFICIENTS:\n")
print(round(summary(model1)$coefficients[ , c(1,2,4)], 4))

cat("\nMODEL 2 COEFFICIENTS:\n")
print(round(summary(model2)$coefficients[ , c(1,2,4)], 4))

cat("\nMODEL 3 COEFFICIENTS:\n")
print(round(summary(model3)$coefficients[ , c(1,2,4)], 4))

# Helper function: evaluate a model on test data
evaluate_model <- function(model, test_data, model_name, threshold = 0.5) {
  pred_prob  <- predict(model, newdata = test_data, type = "response")
  pred_class <- factor(ifelse(pred_prob > threshold, "Y", "N"),
                       levels = c("N", "Y"))
  cm      <- confusionMatrix(pred_class, test_data$adverse_event_flag,
                             positive = "Y")
  roc_obj <- roc(test_data$adverse_event_flag, pred_prob, quiet = TRUE)
  data.frame(
    Model       = model_name,
    Threshold   = threshold,
    Accuracy    = round(cm$overall["Accuracy"], 4),
    Sensitivity = round(cm$byClass["Sensitivity"], 4),
    Specificity = round(cm$byClass["Specificity"], 4),
    PPV         = round(cm$byClass["Pos Pred Value"], 4),
    NPV         = round(cm$byClass["Neg Pred Value"], 4),
    Kappa       = round(cm$overall["Kappa"], 4),
    AUC         = round(auc(roc_obj), 4)
  )
}

# Test set evaluation — all 3 models at threshold 0.50
results_m1 <- evaluate_model(model1, test_clean, "Model 1: Hypothesis Only")
results_m2 <- evaluate_model(model2, test_clean, "Model 2: + Complexity")
results_m3 <- evaluate_model(model3, test_clean, "Model 3: + Manufacturer Eval")

test_results <- bind_rows(results_m1, results_m2, results_m3)

cat("\n============================================================\n")
cat("TEST SET PERFORMANCE — ALL 3 MODELS (threshold = 0.50)\n")
cat("============================================================\n")
print(test_results[ , c("Model", "Accuracy", "Sensitivity",
                        "Specificity", "AUC", "Kappa")])

# Detailed confusion matrix for Model 3 at threshold 0.50
cat("\nDETAILED CONFUSION MATRIX — MODEL 3\n")
pred_prob3  <- predict(model3, newdata = test_clean, type = "response")
pred_class3 <- factor(ifelse(pred_prob3 > 0.5, "Y", "N"), levels = c("N", "Y"))
cm3 <- confusionMatrix(pred_class3, test_clean$adverse_event_flag, positive = "Y")
print(cm3)

# Threshold sensitivity analysis
# Lower threshold increases sensitivity at cost of specificity
# In safety monitoring, false negatives are more costly than false alarms
cat("\nTHRESHOLD SENSITIVITY ANALYSIS — MODEL 3\n")
thresholds <- c(0.30, 0.35, 0.40, 0.45, 0.50, 0.55)
threshold_results <- map_dfr(thresholds, function(t) {
  evaluate_model(model3, test_clean, "Model 3", threshold = t)
})
print(threshold_results[ , c("Threshold", "Accuracy",
                             "Sensitivity", "Specificity", "AUC")])

# ROC curves — all 3 models on one plot
pred_prob1 <- predict(model1, newdata = test_clean, type = "response")
pred_prob2 <- predict(model2, newdata = test_clean, type = "response")
pred_prob3 <- predict(model3, newdata = test_clean, type = "response")

roc1 <- roc(test_clean$adverse_event_flag, pred_prob1, quiet = TRUE)
roc2 <- roc(test_clean$adverse_event_flag, pred_prob2, quiet = TRUE)
roc3 <- roc(test_clean$adverse_event_flag, pred_prob3, quiet = TRUE)

plot(roc1, col = "#27AE60", lwd = 2,
     main = "ROC Curves — Model Comparison (Test Set)",
     xlab = "1 - Specificity (False Positive Rate)",
     ylab = "Sensitivity (True Positive Rate)")
lines(roc2, col = "#F39C12", lwd = 2)
lines(roc3, col = "#E74C3C", lwd = 2)
abline(a = 0, b = 1, lty = 2, col = "grey60")
legend("bottomright",
       legend = c(paste0("Model 1: AUC = ", round(auc(roc1), 3)),
                  paste0("Model 2: AUC = ", round(auc(roc2), 3)),
                  paste0("Model 3: AUC = ", round(auc(roc3), 3))),
       col = c("#27AE60", "#F39C12", "#E74C3C"),
       lwd = 2, bty = "n")

# VISUALISATION 8: Odds Ratio Forest Plot — Model 3
# Pre-compute confidence intervals once to avoid repeated profiling
ci_m3 <- confint(model3)
or_m3 <- data.frame(
  term = names(coef(model3))[-1],
  OR   = exp(coef(model3))[-1],
  lo   = exp(ci_m3[-1, 1]),
  hi   = exp(ci_m3[-1, 2])
) %>%
  filter(OR < 30) %>%
  mutate(
    Direction   = ifelse(OR > 1, "Increases Risk", "Decreases Risk"),
    Significant = ifelse((lo > 1 | hi < 1), "Significant", "Not Significant")
  )

ggplot(or_m3, aes(x = OR, y = reorder(term, OR),
                  colour = Direction, shape = Significant)) +
  geom_point(size = 3) +
  geom_errorbar(aes(xmin = lo, xmax = hi),
                width = 0.3, linewidth = 0.8, orientation = "y") +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "grey40") +
  scale_colour_manual(values = c("Increases Risk"  = "#E74C3C",
                                 "Decreases Risk"  = "#2980B9")) +
  scale_shape_manual(values  = c("Significant"     = 16,
                                 "Not Significant" = 1)) +
  labs(
    title    = "Odds Ratios — Model 3 (Full Model)",
    subtitle = "OR > 1 increases adverse event odds | Hollow points = non-significant",
    x        = "Odds Ratio (95% CI)",
    y        = "",
    colour   = "",
    shape    = "",
    caption  = paste0("Source: FDA MAUDE database | Training set n = ",
                      nobs(model3), " | Test set n = ", nrow(test_clean))
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom",
        plot.title    = element_text(face = "bold"),
        plot.subtitle = element_text(colour = "grey40"))

# STEP 3: Final prediction at threshold 0.35
# Threshold 0.35 selected: maximises sensitivity for safety monitoring context
# A threshold of 0.35 was selected as a safety-oriented operating point
# because it improves sensitivity while maintaining acceptable specificity
final_pred_prob  <- predict(model3, newdata = test_clean, type = "response")
final_pred_class <- factor(ifelse(final_pred_prob > 0.35, "Y", "N"),
                           levels = c("N", "Y"))

final_cm <- confusionMatrix(final_pred_class,
                            test_clean$adverse_event_flag,
                            positive = "Y")

cat("\n============================================================\n")
cat("FINAL MODEL PERFORMANCE — Model 3, Threshold = 0.35\n")
cat("============================================================\n")
print(final_cm)
cat("\nFinal AUC:", round(auc(roc3), 4), "\n")

# VISUALISATION 9: Model Comparison Bar Chart
model_perf <- test_results %>%
  select(Model, Accuracy, Sensitivity, Specificity, AUC) %>%
  pivot_longer(cols = c(Accuracy, Sensitivity, Specificity, AUC),
               names_to  = "Metric",
               values_to = "Value") %>%
  mutate(
    Model  = str_remove(Model, "Model [123]: "),
    Metric = factor(Metric, levels = c("AUC", "Accuracy",
                                       "Sensitivity", "Specificity"))
  )

ggplot(model_perf, aes(x = Metric, y = Value, fill = Model)) +
  geom_col(position = "dodge", width = 0.65) +
  geom_text(aes(label = round(Value, 3)),
            position = position_dodge(width = 0.65),
            vjust = -0.4, size = 3.2, fontface = "bold") +
  scale_fill_manual(values = c("Hypothesis Only"     = "#27AE60",
                               "+ Complexity"        = "#F39C12",
                               "+ Manufacturer Eval" = "#E74C3C")) +
  scale_y_continuous(labels = percent,
                     limits = c(0, 1.0),
                     expand = expansion(mult = c(0, 0.05))) +
  labs(
    title    = "Test Set Performance Comparison — All Three Models",
    subtitle = "Model 3 achieves highest AUC (0.835) and Kappa (0.520) across all metrics",
    x        = "",
    y        = "Value",
    fill     = "Model",
    caption  = paste0("Test set n = ", nrow(test_clean),
                      " | Threshold = 0.50 for comparability")
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom",
        plot.title    = element_text(face = "bold"),
        plot.subtitle = element_text(colour = "grey40"))

# VISUALISATION 10: Predicted Probability Distribution
# Calibration check — how well does Model 3 separate AE from non-AE reports?
test_clean %>%
  mutate(pred_prob = final_pred_prob) %>%
  ggplot(aes(x = pred_prob, fill = adverse_event_flag)) +
  geom_histogram(bins = 50, alpha = 0.7,
                 position = "identity", colour = "white") +
  geom_vline(xintercept = 0.35, linetype = "dashed",
             colour = "black", linewidth = 0.8) +
  annotate("text", x = 0.37, y = Inf,
           label = "Threshold = 0.35",
           hjust = 0, vjust = 1.5, size = 3.5) +
  scale_fill_manual(values = c("N" = "#2980B9", "Y" = "#E74C3C"),
                    labels = c("Product Problem Only", "Adverse Event"),
                    name   = "") +
  scale_x_continuous(labels = percent) +
  labs(
    title    = "Predicted Probability Distribution by Outcome (Model 3)",
    subtitle = "Good separation between adverse event and non-adverse event reports",
    x        = "Predicted Probability of Adverse Event",
    y        = "Count",
    caption  = paste0("Test set n = ", nrow(test_clean),
                      " | Dashed line = classification threshold (0.35)")
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom",
        plot.title    = element_text(face = "bold"),
        plot.subtitle = element_text(colour = "grey40"))

# VISUALISATION 11: Outcome Severity Distribution by Device Class
# Business framing: not all adverse events are equal —
# Class 3 devices may produce more severe outcomes
# This informs which manufacturers need most urgent client attention

df %>%
  filter(
    device_class %in% c("1", "2", "3"),
    adverse_event_flag == "Y",
    !is.na(sequence_number_outcome),
    sequence_number_outcome != "",
    sequence_number_outcome %in% c("Death", "Life Threatening",
                                   "Hospitalization",
                                   "Required Intervention",
                                   "Disability", "Other")
  ) %>%
  count(device_class, sequence_number_outcome) %>%
  group_by(device_class) %>%
  mutate(
    pct = n / sum(n),
    device_label = case_when(
      device_class == "1" ~ "Class 1\n(Low Risk)",
      device_class == "2" ~ "Class 2\n(Moderate)",
      device_class == "3" ~ "Class 3\n(High Risk)"
    ),
    severity_order = case_when(
      sequence_number_outcome == "Death"                ~ 1,
      sequence_number_outcome == "Life Threatening"     ~ 2,
      sequence_number_outcome == "Hospitalization"      ~ 3,
      sequence_number_outcome == "Disability"           ~ 4,
      sequence_number_outcome == "Required Intervention"~ 5,
      TRUE                                              ~ 6
    )
  ) %>%
  ungroup() %>%
  ggplot(aes(x = device_label,
             y = pct,
             fill = reorder(sequence_number_outcome, severity_order))) +
  geom_col(width = 0.6) +
  geom_text(aes(label = ifelse(pct > 0.04,
                               paste0(round(pct * 100, 1), "%"), "")),
            position = position_stack(vjust = 0.5),
            colour = "white", size = 3.2, fontface = "bold") +
  scale_fill_manual(
    values = c(
      "Death"                 = "#C0392B",
      "Life Threatening"      = "#E74C3C",
      "Hospitalization"       = "#E67E22",
      "Disability"            = "#F39C12",
      "Required Intervention" = "#F7DC6F",
      "Other"                 = "#BDC3C7"
    ),
    name = "Patient Outcome"
  ) +
  scale_y_continuous(labels = percent) +
  labs(
    title    = "Patient Outcome Severity by FDA Device Risk Class",
    subtitle = "Among adverse events only — Class 3 devices associated with more severe outcomes",
    x        = "FDA Device Class",
    y        = "Proportion of Adverse Events",
    caption  = "Source: FDA MAUDE database | Adverse event reports only"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    plot.title      = element_text(face = "bold"),
    plot.subtitle   = element_text(colour = "grey40"),
    plot.margin     = margin(t = 10, r = 20, b = 10, l = 10, unit = "pt")
  )

# FINAL SUMMARY
cat("\n============================================================\n")
cat("FINAL RESULTS SUMMARY FOR REPORT\n")
cat("============================================================\n")
cat("\nTraining set: n =", nobs(model3), "| AE rate = 34.1%\n")
cat("Test set: n =", nrow(test_clean), "\n")
cat("Selected model: Model 3 (AIC = 30,257 | McFadden R2 = 0.2818)\n")
cat("Classification threshold: 0.35 (safety monitoring rationale)\n\n")
cat("Final test set metrics at threshold 0.35:\n")
cat("  Accuracy   :", round(final_cm$overall["Accuracy"], 4), "\n")
cat("  Sensitivity:", round(final_cm$byClass["Sensitivity"], 4), "\n")
cat("  Specificity:", round(final_cm$byClass["Specificity"], 4), "\n")
cat("  AUC        :", round(auc(roc3), 4), "\n")
cat("  Kappa      :", round(final_cm$overall["Kappa"], 4), "\n")