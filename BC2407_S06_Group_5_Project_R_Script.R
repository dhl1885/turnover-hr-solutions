# BC2407 Project - Employee Turnover
# Seminar 06
# Team 05

library(earth)
library(caret)
library(data.table)
library(ggplot2)
library(dplyr)
library(caTools)
library(randomForest)
library(cowplot)
library(grid)




setwd("C:/Users/7evan/OneDrive/Desktop/BC2407_S06_Group_5_Project")
data <- fread("turnover.csv", stringsAsFactors = T)


##====================================== DATA Preparation and Cleaning ===========================


setnames(data, "selfcontrol", "conscientiousness")
setnames(data, "anxiety", "neuroticism")
setnames(data, "novator", "openness")
setnames(data, "independ", "agreeableness")
setnames(data, "stag", "experience")
setnames(data, "traffic", "source")
setnames(data, "way", "transport")

data[, agreeableness := 11 - agreeableness]

data$profession <- iconv(data$profession, from = "latin1", to = "UTF-8")
# Encoding(data$profession)
data[, profession := gsub("Finanñe", "Finance", profession)]
data[, profession := gsub("etc", "Others", profession)]
data[, profession := gsub("manage", "Management", profession)]
data[, industry := gsub("etc", "Others", industry)]
data[, industry := gsub("manufacture", "Manufacture", industry)]
data[, industry := gsub("transport", "Transport", industry)]

data[, source := factor(source, levels = c("advert", "recNErab", "referal", 
                                             "youjs", "KA", "friends",
                                             "empjs", "rabrecNErab"),
                         labels = c("Advertising", "Referred by Non-Employee", "Referred by Employee", 
                                    "Job Site Application", "Recruitment Agency Referral", "Employer Direct Invitation", 
                                    "Resume Found by Employer", "Employer Contacted via Referral"))]

data[, coach := factor(coach, levels = c("my head", "yes", "no"),
                       labels = c("Supervisor", "NonSupervisor", "No"))]

data$profession <- as.factor(data$profession)
data$event <- as.factor(data$event)
data$industry <- as.factor(data$industry)

# Overwrite 'industry' column with grouped values
data[, industry := fcase(
  industry %in% c("Banks"), "Finance",
  industry %in% c("PowerGeneration", "Mining"), "Energy",
  industry %in% c("Retail", "HoReCa"), "Consumer",
  industry %in% c("Manufacture", "Building", "Transport"), "Industrial",
  industry %in% c("Consult", "State", "RealEstate"), "Professional",
  industry %in% c("IT", "Telecom"), "Technology",
  industry %in% c("Pharma"), "Healthcare",
  industry %in% c("Agriculture"), "Agriculture",
  industry %in% c("Others"), "Others"
)]

# Overwrite 'profession' column with grouped values
data[, profession := fcase(
  profession %in% c("Sales", "BusinessDevelopment", "Commercial", "Marketing", "PR", 
                    "Finance", "Accounting", "Management"), "Business",
  profession %in% c("Engineer", "IT"), "Technical",
  profession == "HR", "HR",
  profession %in% c("Law", "Consult"), "Legal/Consulting",
  default = "Others"
)]

# Drop columns with only 1 unique value (excluding 'event')
constant_cols <- setdiff(
  names(which(sapply(data, function(col) length(unique(col)) <= 1))),
  "event"
)


# Drop them safely
data <- data[, !..constant_cols]

data$profession <- as.factor(data$profession)
data$industry <- as.factor(data$industry)
# Save the cleaned dataset to a new CSV file
fwrite(data, "C:/Users/7evan/OneDrive/Desktop/BC2407_S06_Group_5_Project/cleaned_turnover.csv")



#================================================Data Exploration =============================================================

#EDA
temp <- data[, .N, by = event]
temp

temp[, proportion := N / sum(N)]
temp

industry_turnover <- data[, .(turnover_rate = mean(event == 1), count = .N), by = industry][order(-turnover_rate)]
industry_turnover

ggplot(industry_turnover, aes(x = reorder(industry, turnover_rate), y = turnover_rate)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  coord_flip() +
  labs(title = "Turnover Rate by Industry", x = "Industry", y = "Turnover Rate")

profession_turnover <- data[, .(turnover_rate = mean(event == 1), count = .N), by = profession][order(-turnover_rate)]
profession_turnover

ggplot(profession_turnover, aes(x = reorder(profession, turnover_rate), y = turnover_rate)) +
  geom_bar(stat = "identity", fill = "slategray") +
  coord_flip() +
  labs(title = "Turnover Rate by Profession", x = "Profession", y = "Turnover Rate")

ggplot(data, aes(x = factor(event), y = experience, fill = factor(event))) +
  geom_boxplot() +
  labs(title = "Experience vs Turnover", x = "Turnover Event (0=Stay, 1=Leave)", y = "Experience")

ggplot(data, aes(x = industry, fill = factor(event))) +
  geom_bar(position = "fill") +
  coord_flip() +
  labs(title = "Proportion of Turnover by Industry", x = "Industry", y = "Proportion", fill = "Event")

ind_data <- data[industry == "Industrial"]
ind_data[, turnover_rate := ifelse(event == 1, 1, 0)]

ggplot(ind_data, aes(x = greywage, fill = factor(turnover_rate))) +
  geom_bar(position = "fill", alpha = 0.7) + 
  labs(title = "Turnover Rate by Greywage (Industrial Industries)", 
       x = "Greywage", 
       y = "Percentage") +
  scale_fill_manual(values = c("red", "steelblue"), labels = c("Stayed", "Left")) +
  guides(fill = guide_legend(title = "Event")) + 
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), plot.title = element_text(size = 14, face = "bold"))

fin_data <- data[industry == "Finance"]
fin_data[, turnover_rate := ifelse(event == 1, 1, 0)]

ggplot(fin_data, aes(x = source, fill = factor(turnover_rate))) +
  geom_bar(position = "fill", alpha = 0.7) +  
  labs(title = "Turnover Rate by Source (Finance Industry)", 
       x = "Source", 
       y = "Percentage") +
  scale_fill_manual(values = c("red", "steelblue"), labels = c("Stayed", "Left")) +
  guides(fill = guide_legend(title = "Event")) +  
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), plot.title = element_text(size = 14, face = "bold"))

#===========================================Hongchao
# Filter for Technical group only
technical_data <- data[profession == "Technical"]

# Show count of event = 1 (left) vs event = 0 (stayed) for each transport mode
table(technical_data$transport, technical_data$event)

# Count data by transport + event for Technical
tech_summary <- technical_data[, .N, by = .(transport, event)]

# Plot
ggplot(tech_summary, aes(x = transport, y = N, fill = factor(event))) +
  geom_col(position = "dodge") +
  labs(
    title = "Turnover Distribution by Transport Mode (Technical Roles)",
    x = "Transport Method",
    y = "Count",
    fill = "Event (0 = Stay, 1 = Leave)"
  ) +
  theme_minimal()

# Filter for HR group
hr_data <- data[profession== "HR"]

# Create experience bins
hr_data[, experience_bin := cut(
  experience,
  breaks = c(0, 5, 10, 15, 20, 30, 40, 50, Inf),
  labels = c("0–5", "6–10", "11–15", "16–20", "21–30", "31–40", "41–50", "50+"),
  right = FALSE
)]

# Summarize turnover count per experience range


ggplot(hr_data[, .N, by = .(experience_bin, event)], aes(x = experience_bin, y = N, fill = factor(event))) +
  geom_col(position = "dodge") +
  labs(
    title = "Turnover by Experience Range (HR Roles)",
    x = "Experience Range (Years)",
    y = "Count",
    fill = "Event (0 = Stay, 1 = Leave)"
  ) +
  theme_minimal()

business_data <- data[profession == "Business"]

ggplot(business_data, aes(x = neuroticism, fill = factor(event))) +
  geom_histogram(position = "dodge", bins = 30, color = "black") +
  labs(
    title = "Neuroticism Distribution in Business Roles",
    subtitle = "Separated by Turnover Event",
    x = "Neuroticism Score",
    y = "Count",
    fill = "Event (0 = Stay, 1 = Leave)"
  ) +
  theme_minimal()

# Step 1: Create neuroticism group
business_data[, neuro_group := ifelse(neuroticism > 5, "High (>5)", "Low (≤5)")]

# Step 2: Bar plot of event distribution by neuro group
ggplot(business_data, aes(x = neuro_group, fill = factor(event))) +
  geom_bar(position = "fill") +  # Fill makes it percentage-based
  scale_y_continuous(labels = scales::percent_format()) +
  labs(
    title = "Turnover Rate by Neuroticism Level (Business Roles)",
    subtitle = "Event = 1 (Leave), Event = 0 (Stay)",
    x = "Neuroticism Group",
    y = "Proportion of Employees",
    fill = "Event"
  ) +
  theme_minimal()

# Step 1: Filter for Legal/Consulting group
legal_data <- data[profession== "Legal/Consulting"]

# Step 2: Plot distribution of openness by event

ggplot(legal_data, aes(x = openness, fill = factor(event))) +
  geom_histogram(position = "dodge", bins = 10, color = "black") +
  labs(
    title = "Openness Distribution in Legal/Consulting Roles",
    subtitle = "Colored by Turnover Event",
    x = "Openness Score",
    y = "Count",
    fill = "Event (0 = Stay, 1 = Leave)"
  ) +
  theme_minimal()

# Step 1: Filter data
legal_data <- data[profession == "Legal/Consulting"]

# Step 2: Create grouped openness column
legal_data[, openness_group := ifelse(openness > 5, "High (>5)", "Low (≤5)")]

# Step 3: Plot proportion of turnover by group

ggplot(legal_data, aes(x = openness_group, fill = factor(event))) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent_format()) +
  labs(
    title = "Turnover Rate by Openness Level (Legal/Consulting Roles)",
    subtitle = "Event = 1 (Leave), Event = 0 (Stay)",
    x = "Openness Group",
    y = "Proportion of Employees",
    fill = "Event"
  ) +
  theme_minimal()

# Filter for technical roles and drop NA transport
technical_data <- data %>%
  filter(profession == "Technical", !is.na(transport))

# Calculate proportions
plot_data <- technical_data %>%
  group_by(transport, event) %>%
  summarise(count = n(), .groups = "drop") %>%
  group_by(transport) %>%
  mutate(percentage = count / sum(count))

# Convert event to factor with labels
plot_data$event <- factor(plot_data$event, levels = c(0,1), labels = c("Stay", "Leave"))

# Plot
ggplot(plot_data, aes(x = transport, y = percentage, fill = event)) +
  geom_bar(stat = "identity", position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  labs(
    title = "Turnover Rate by Transport Mode (Technical Roles)",
    subtitle = "Proportions of stayers vs leavers per transport method",
    x = "Transport Method",
    y = "Percentage",
    fill = "Event"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    axis.title = element_text(size = 12),
    axis.text = element_text(size = 11)
  )

# Filter for Industrial industry and non-missing greywage
industrial_data <- data %>%
  filter(industry == "Industrial", !is.na(greywage))

# Create summarized data with percentages
plot_data <- industrial_data %>%
  group_by(greywage, event) %>%
  summarise(count = n(), .groups = "drop") %>%
  group_by(greywage) %>%
  mutate(
    percentage = count / sum(count),
    label = paste0(round(percentage * 100), "%")
  )

# Assign labels to event
plot_data$event <- factor(plot_data$event, levels = c(0, 1), labels = c("Stayed", "Left"))

# Plot the stacked percentage bar chart
ggplot(plot_data, aes(x = greywage, y = percentage, fill = event)) +
  geom_bar(stat = "identity", position = "stack") +
  geom_text(aes(label = label), position = position_stack(vjust = 0.5), size = 4.5) +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(values = c("Stayed" = "#F8766D", "Left" = "#619CFF")) +
  labs(
    title = "Turnover Rate by Greywage (Industrial Industries)",
    subtitle = "Proportions of stayers vs leavers by wage type",
    x = NULL,
    y = "Percentage",
    fill = "Event"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    axis.text = element_text(size = 11)
  )

#======================Turnove Rate by Experience Group
# Step 1: Filter out experience > 150 months
filtered_data <- data %>%
  filter(experience <= 150)

# Step 2: Create experience groups
filtered_data <- filtered_data %>%
  mutate(experience_group = cut(
    experience,
    breaks = c(0, 50, 100, 150),
    labels = c("0–50", "51–100", "101–150"),
    include.lowest = TRUE,
    right = TRUE
  ))

# Step 3: Calculate percentage of each event within each group
experience_dist <- filtered_data %>%
  group_by(experience_group, event) %>%
  summarise(count = n(), .groups = "drop") %>%
  group_by(experience_group) %>%
  mutate(percentage = count / sum(count) * 100)

# Step 4: Plot
ggplot(experience_dist, aes(x = experience_group, y = percentage, fill = factor(event))) +
  geom_bar(stat = "identity", position = "stack") +
  labs(
    title = "Turnover Rate by Experience Group ",
    subtitle = "Event = 0 (Stay), Event = 1 (Leave)",
    x = "Experience Range (Months)",
    y = "Percentage",
    fill = "Event"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 11),
    axis.text = element_text(size = 11),
    axis.title = element_text(size = 12)
  )

#==== Turnover Rate by Age group
data[, age_group := fcase(
  age < 27, "Gen Z",
  age >= 27 & age < 42, "Millennials",
  age >= 42, "Gen X"
)]

# Plot: Turnover by Age Group (percentage stacked)
data %>%
  filter(!is.na(age_group)) %>%
  group_by(age_group, event) %>%
  summarise(count = n(), .groups = 'drop') %>%
  group_by(age_group) %>%
  mutate(percentage = count / sum(count)) %>%
  ggplot(aes(x = age_group, y = percentage, fill = factor(event))) +
  geom_bar(stat = "identity", position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  labs(
    title = "Turnover Rate by Age Group",
    subtitle = "Event = 0 (Stay), Event = 1 (Leave)",
    x = "Age Group",
    y = "Percentage",
    fill = "Event"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    axis.text = element_text(size = 11)
  )


#######################################################################################################




#====================================== MARS Modelling ===========================


# Set seed for reproducibility
set.seed(123)

# Create 70:30 train-test split
trainIndex <- createDataPartition(data$event, p = 0.7, list = FALSE)
train_data <- data[trainIndex]
test_data <- data[-trainIndex]

# Fit MARS model with binomial family (classification)
mars_model <- earth(event ~ ., 
                    data = train_data, 
                    glm = list(family = binomial),
                    degree = 2)

# Predict on test set
pred_prob <- predict(mars_model, newdata = test_data, type = "response")
pred_class <- ifelse(pred_prob > 0.5, 1, 0)
pred_class <- as.factor(pred_class)

# Evaluate performance
conf_mat <- confusionMatrix(pred_class, test_data$event)
print(conf_mat)



# Get importance from MARS model
importance <- evimp(mars_model)
print(importance)

# Plot directly using base R
plot(importance, main = "MARS Variable Importance", cex.main = 1.2)


library(ggplot2)

# 1. Predict probabilities for Industry from the MARS model
mars_prob <- predict(mars_model, newdata = test_data, type = "response")

# Check structure
head(mars_prob)  # Should be numeric vector

# 2. Combine predictions with test_data
mars_plot_data <- test_data  # Copy test_data
mars_plot_data$PredictedProb <- mars_prob  # Add prediction as a new column

# Check the column exists
head(mars_plot_data$PredictedProb)

# 3. Boxplot of predicted probabilities by industry
library(ggplot2)
ggplot(mars_plot_data, aes(x = industry, y = PredictedProb)) +
  geom_boxplot(fill = "white", color = "black") +
  labs(
    title = "Turnover Probability by Industry (MARS)",
    y = "Predicted Turnover Probability",
    x = "Industry"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    axis.title.x = element_text(size = 14, face = "bold"),
    axis.title.y = element_text(size = 14, face = "bold"),
    axis.text.x = element_text(size = 12, angle = 45, hjust = 1),
    axis.text.y = element_text(size = 12)
  )


# 1. Predict probabilities for each profession
# mars_prob <- predict(mars_model, newdata = test_data, type = "response")

# 2. Ensure the prediction is attached to the test set
mars_plot_data <- test_data
mars_plot_data$PredictedProb <- mars_prob
library(ggplot2)

ggplot(mars_plot_data, aes(x = profession, y = PredictedProb)) +
  geom_boxplot(fill = "white", color = "black") +
  labs(
    title = "Turnover Probability by Profession (MARS)",
    y = "Predicted Turnover Probability",
    x = "Profession"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    axis.title.x = element_text(size = 14, face = "bold"),
    axis.title.y = element_text(size = 14, face = "bold"),
    axis.text.x = element_text(size = 12, face = "bold"),
    axis.text.y = element_text(size = 12),
    axis.ticks.x = element_line(),
    axis.line.x = element_line(),
    axis.line.y = element_line()
  )



# Confusion Matrix Plot
cm <- as.table(conf_mat$table)
cm_df <- as.data.frame(cm)

ggplot(cm_df, aes(x = Prediction, y = Reference)) +
  geom_tile(aes(fill = Freq), color = "white") +
  geom_text(aes(label = Freq), vjust = 0.5, fontface = "bold", size = 7) +  # increased size
  scale_fill_gradient(low = "white", high = "steelblue") +
  labs(
    title = "Confusion Matrix (MARS Model)",
    x = "Predicted Label",
    y = "Actual Label",
    fill = "Count"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    axis.text = element_text(size = 13),
    axis.title = element_text(size = 14)
  )

#========================================================= MARS Each Industry ==========

# Store results
industry_group_factors <- list()

# Loop through each industry group
for (group in unique(data$industry)) {
  
  cat("Processing industry group:", group, "\n")
  
  # Subset data for this group
  sub_data <- data[industry== group]
  
  # Skip small groups
  if (nrow(sub_data) < 50) {
    cat(" - Skipping due to insufficient data\n")
    next
  }
  
  # Drop columns with only one unique value
  constant_cols <- names(which(sapply(sub_data, function(col) length(unique(col)) <= 1)))
  sub_data <- sub_data[, !..constant_cols]
  
  # Drop unused factor levels
  sub_data <- droplevels(sub_data)
  
  # Fit MARS model
  mars_model <- earth(event ~ ., data = sub_data, glm = list(family = binomial))
  
  # Get variable importance
  var_imp <- evimp(mars_model)
  
  # Get top variable
  top_var <- rownames(var_imp)[1]
  
  # Save results
  industry_group_factors[[as.character(group)]] <- list(
    top_variable = top_var,
    importance = var_imp[1, ]
  )
}

# Convert results to data.table
results <- rbindlist(lapply(names(industry_group_factors), function(group) {
  list(
    industry_group = group,
    top_variable = industry_group_factors[[group]]$top_variable,
    nsubsets = industry_group_factors[[group]]$importance["nsubsets"],
    gcv = industry_group_factors[[group]]$importance["gcv"],
    rss = industry_group_factors[[group]]$importance["rss"]
  )
}), fill = TRUE)

print(results)

# Make a basic copy of the results just in case
results_clean <- results

library(ggplot2)
library(grid)  # For unit()

ggplot(results_clean, aes(x = reorder(industry_group, gcv), y = gcv, fill = top_variable)) +
  geom_col(show.legend = FALSE) +
  geom_text(aes(label = top_variable), 
            hjust = 1.1, 
            color = "white", 
            size = 4, 
            fontface = "bold") +
  coord_flip() +
  labs(
    title = "Top Predictor of Turnover by Industry Group (MARS)",
    subtitle = "Based on top variable's contribution to Generalized Cross Validation",
    x = "Industry Group",
    y = "GCV (Model Importance)"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(size = 12, margin = unit(c(0, 0, 10, 0), "pt")),
    axis.text.y = element_text(face = "bold"),
    panel.grid.major.y = element_blank()
  )
unique(data$profession)


#======================================================== MARS - Each Profession ============================================

# Initialize storage
profession_group_factors <- list()

# Loop through each profession group
for (group in unique(data$profession)) {
  
  cat("Processing profession group:", group, "\n")
  
  # Subset data
  sub_data <- data[profession == group]
  
  # ❗ Skip if event has only 1 level
  if (length(unique(sub_data$event)) < 2) {
    cat(" - Skipping (only one class in event)\n")
    next
  }
  
  # Remove columns with only 1 unique value (except 'event')
  constant_cols <- setdiff(
    names(which(sapply(sub_data, function(col) length(unique(col)) <= 1))),
    "event"
  )
  
  # Manually exclude unrelated/confounding columns
  manual_exclude <- c("industry", "industry_group")
  
  # Combine all columns to drop
  cols_to_drop <- union(constant_cols, manual_exclude)
  
  # ✅ Also drop profession & professionXYZ dummy vars
  cols_to_drop <- union(cols_to_drop, grep("^profession", names(sub_data), value = TRUE))
  
  # Drop columns
  sub_data <- sub_data[, !..cols_to_drop]
  
  # Drop unused factor levels
  sub_data <- droplevels(sub_data)
  
  # Fit MARS model
  mars_model <- earth(event ~ ., data = sub_data, glm = list(family = binomial))
  
  # Get variable importance
  var_imp <- evimp(mars_model)
  
  # ❗ Skip if evimp() returns nothing
  if (nrow(var_imp) == 0) {
    cat(" - Skipping (no variable importance returned)\n")
    next
  }
  
  # Get top variable
  top_var <- rownames(var_imp)[1]
  
  # Save result
  profession_group_factors[[as.character(group)]] <- list(
    top_variable = top_var,
    importance = var_imp[1, ]
  )
}

# Convert to data.table
results_profession <- rbindlist(lapply(names(profession_group_factors), function(group) {
  list(
    profession = group,
    top_variable = profession_group_factors[[group]]$top_variable,
    nsubsets = profession_group_factors[[group]]$importance["nsubsets"],
    gcv = profession_group_factors[[group]]$importance["gcv"],
    rss = profession_group_factors[[group]]$importance["rss"]
  )
}), fill = TRUE)

# View results
View(results_profession)
print(results_profession)

# Optional: make a safe copy of the results
results_profession_clean <- results_profession

# Plot
ggplot(results_profession_clean, aes(x = reorder(profession, gcv), y = gcv, fill = top_variable)) +
  geom_col(show.legend = FALSE) +
  geom_text(aes(label = top_variable), 
            hjust = 1.1, 
            color = "white", 
            size = 4, 
            fontface = "bold") +
  coord_flip() +
  labs(
    title = "Top Predictor of Turnover by Profession Group (MARS)",
    subtitle = "Based on top variable's contribution to Generalized Cross Validation (GCV)",
    x = "Profession Group",
    y = "GCV (Model Importance)"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(size = 12, margin = unit(c(0, 0, 10, 0), "pt")),
    axis.text.y = element_text(face = "bold"),
    panel.grid.major.y = element_blank()
  )
#================================================Random Forest =============================================================

set.seed(1)
train <- sample.split(Y = data$event, SplitRatio = 0.7)
trainset <- subset(data, train == T)
testset <- subset(data, train == F)

summary(trainset)
summary(testset)

# Random Forest Model

set.seed(123)

rf <- randomForest(event ~ . , data = trainset, na.action = na.omit, importance = T, keep.inbag = T)
rf

# Check if error stabilized 
plot(rf, main = "OOB Error Rate vs. Number of Trees in Random Forest")

summary(rf)

inbag <- rf$inbag
nrow(inbag)
#rf$votes

rfImpt <- importance(rf)
rfImpt

varImpPlot(rf, type = 1, main = "Random Forest Variable Importance")

rfYhat <- predict(rf, newdata = testset)

rfYhat <- as.factor(rfYhat)
testset$event <- as.factor(testset$event)

# Confusion Matrix
conf_matrix <- confusionMatrix(rfYhat, testset$event)
print(conf_matrix)

# False Negative Rate
FNR <- 1 - conf_matrix[["byClass"]][["Sensitivity"]]
FNR

# False Positive Rate
FPR <- 1 - conf_matrix[["byClass"]][["Specificity"]]
FPR

# Extract confusion matrix as table & convert to data frame
cm_table <- as.table(conf_matrix)
cm_df <- as.data.frame(cm_table)
colnames(cm_df) <- c("Reference", "Prediction", "Freq")

ggplot(cm_df, aes(x = Reference, y = Prediction, fill = Freq)) +
  geom_tile() +
  scale_fill_gradient(low = "white", high = "steelblue") +
  theme_minimal() +
  labs(title = "Confusion Matrix (Random Forest)", x = "True Event", y = "Predicted Event") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +  
  geom_text(aes(label = Freq), color = "black", size = 8) 


# Boxplot for predicted turnover probability by industry
testset$pred_turnover <- predict(rf, newdata = testset, type = "prob")[, 2]

ggplot(testset, aes(x = industry, y = pred_turnover)) +
  geom_boxplot() +
  labs(title = "Turnover Probability by Industry (Random Forest)", x = "Industry", y = "Predicted Turnover Probability") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

med_prob_ind <- testset[, .(median_prob = median(pred_turnover, na.rm = TRUE)), by = industry][order(-median_prob)]
print(med_prob_ind)

# Boxplot for predicted turnover probability by profession
ggplot(testset, aes(x = profession, y = pred_turnover)) +
  geom_boxplot() +
  labs(title = "Turnover Probability by Profession (Random Forest)", 
       x = "Profession", 
       y = "Predicted Turnover Probability") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

med_prob_prof <- testset[, .(median_prob = median(pred_turnover, na.rm = TRUE)), by = profession][order(-median_prob)]
print(med_prob_prof)


#
# Plotting random forest for industry to find respective variable importance

ind_var_impt <- list()
for (ind in unique(data$industry)) {
  
  cat("Fitting model for industry:", ind, "\n")
  ind_subset <- data[industry == ind]
  
  # Random Forest for each industry
  set.seed(1)
  rf_ind <- randomForest(event ~ ., data = ind_subset, na.action = na.omit, importance = TRUE, keep.inbag = TRUE)
  
  # Variable Importance
  imp <- importance(rf_ind, type = 1)
  imp_dt <- data.table(feature = rownames(imp), MeanDecreaseAccuracy = imp[, "MeanDecreaseAccuracy"])
  imp_dt[, industry := ind]
  ind_var_impt[[ind]] <- imp_dt
}

ind_imp <- rbindlist(ind_var_impt)

# Top 5 variables per industry
top_ind <- ind_imp[order(-MeanDecreaseAccuracy), head(.SD, 5), by = industry]
print(top_ind)

# Plot top 5 impt variables for each industry
top_ind[, feature := factor(feature, levels = feature[order(-MeanDecreaseAccuracy)]), by = industry]

ggplot(top_ind, aes(x = feature, y = MeanDecreaseAccuracy, fill = industry)) +
  geom_bar(stat = "identity") +
  facet_wrap(~ industry, scales = "free_y") +
  coord_flip() +
  theme_minimal() +
  labs(title = "Top Predictors of Turnover by Industry (Random Forest)", x = "Feature", y = "Mean Decrease in Accuracy")

# Plot most important variable for each industry
best_ind <- ind_imp[order(-MeanDecreaseAccuracy), .SD[1], by = industry]
best_ind$industry <- factor(best_ind$industry, levels = best_ind$industry[order(best_ind$MeanDecreaseAccuracy)])

ggplot(best_ind, aes(x = MeanDecreaseAccuracy, y = industry, fill = feature)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = feature), position = position_stack(vjust = 0.5), hjust = 0.5, color = "white", size = 5) +
  theme_minimal() +
  labs(title = "Most Important Predictors of Turnover by Industry (Random Forest)", x = "Mean Decrease in Accuracy", y = "Industry") +
  theme(axis.text.y = element_text(size = 10))


# Plotting random forest for profession to find respective variable importance

prof_var_impt <- list()
for (prof in unique(data$profession)) {
  
  cat("Fitting model for profession:", prof, "\n")
  prof_subset <- data[profession == prof]
  
  # Random Forest for each profession
  set.seed(1)
  rf_profession <- randomForest(event ~ ., data = prof_subset, na.action = na.omit, importance = TRUE, keep.inbag = TRUE)
  
  # Variable Importance
  imp_prof <- importance(rf_profession, type = 1)
  imp_dt_prof <- data.table(feature = rownames(imp_prof), MeanDecreaseAccuracy = imp_prof[, "MeanDecreaseAccuracy"])
  imp_dt_prof[, profession := prof]
  prof_var_impt[[prof]] <- imp_dt_prof
}

prof_imp <- rbindlist(prof_var_impt)

# Top 5 variables per profession
top_prof <- prof_imp[order(-MeanDecreaseAccuracy), head(.SD, 5), by = profession]
print(top_prof)

# Plot top 5 variables per profession
top_prof[, feature := factor(feature, levels = feature[order(-MeanDecreaseAccuracy)]), by = profession]

ggplot(top_prof, aes(x = feature, y = MeanDecreaseAccuracy, fill = profession)) +
  geom_bar(stat = "identity") +
  facet_wrap(~ profession, scales = "free_y") +
  coord_flip() +
  theme_minimal() +
  labs(title = "Top Predictors of Turnover by Profession (Random Forest)", x = "Feature", y = "Mean Decrease in Accuracy")

# Plot most impt variable for each profession
best_prof <- prof_imp[order(-MeanDecreaseAccuracy), .SD[1], by = profession]
best_prof$profession <- factor(best_prof$profession, levels = best_prof$profession[order(best_prof$MeanDecreaseAccuracy)])

ggplot(best_prof, aes(x = MeanDecreaseAccuracy, y = profession, fill = feature)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = feature), position = position_stack(vjust = 0.5), hjust = 0.5, color = "white", size = 5) +
  theme_minimal() +
  labs(title = "Most Important Predictors of Turnover by Profession (Random Forest)", x = "Mean Decrease in Accuracy", y = "Profession") +
  theme(axis.text.y = element_text(size = 10))




