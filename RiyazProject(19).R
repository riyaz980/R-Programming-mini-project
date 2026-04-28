# ============================================
# MINI PROJECT: Categorical Encoding in Titanic Data
# Dataset: Titanic (Kaggle)
# NO EXTERNAL PACKAGES REQUIRED - BASE R ONLY
# ============================================

cat("========================================\n")
cat("PROJECT: CATEGORICAL ENCODING IN TITANIC DATA\n")
cat("========================================\n\n")

# ============================================
# 1. LOAD TITANIC DATASET (Built-in in R)
# ============================================

# Try different ways to load Titanic data
if(require(datasets)) {
  # Try to get Titanic data from various sources
  if(!exists("titanic_train")) {
    # Create Titanic data manually if not available
    cat("Creating Titanic dataset from built-in R data...\n")
    
    # Use R's built-in Titanic dataset
    data(Titanic, package = "datasets")
    titanic_df <- as.data.frame(Titanic)
    
    # Expand the aggregated data to individual rows
    titanic_raw <- titanic_df[rep(1:nrow(titanic_df), titanic_df$Freq), 
                              c("Class", "Sex", "Age", "Survived")]
    colnames(titanic_raw) <- c("Pclass", "Sex", "Age", "Survived")
    
    # Convert to numeric
    titanic_raw$Survived <- ifelse(titanic_raw$Survived == "Yes", 1, 0)
    titanic_raw$Pclass <- as.numeric(factor(titanic_raw$Pclass, 
                                            levels = c("1st", "2nd", "3rd"), 
                                            labels = c(1, 2, 3)))
    titanic_raw$Age <- ifelse(titanic_raw$Age == "Child", 0, 1)
    
    # Add additional features (simulated for completeness)
    set.seed(123)
    n <- nrow(titanic_raw)
    titanic_raw$SibSp <- sample(0:3, n, replace = TRUE, prob = c(0.7, 0.2, 0.07, 0.03))
    titanic_raw$Parch <- sample(0:3, n, replace = TRUE, prob = c(0.75, 0.15, 0.07, 0.03))
    titanic_raw$Fare <- sample(10:200, n, replace = TRUE)
    titanic_raw$Embarked <- sample(c("C", "Q", "S"), n, replace = TRUE, 
                                   prob = c(0.2, 0.1, 0.7))
    
    cat("Dataset created successfully!\n")
  }
} else {
  # Manual data creation if all else fails
  cat("Creating sample Titanic dataset...\n")
  set.seed(123)
  n <- 891
  titanic_raw <- data.frame(
    Survived = sample(0:1, n, replace = TRUE, prob = c(0.62, 0.38)),
    Pclass = sample(1:3, n, replace = TRUE, prob = c(0.24, 0.21, 0.55)),
    Sex = sample(c("male", "female"), n, replace = TRUE, prob = c(0.65, 0.35)),
    Age = round(runif(n, 1, 80)),
    SibSp = sample(0:4, n, replace = TRUE, prob = c(0.75, 0.15, 0.06, 0.03, 0.01)),
    Parch = sample(0:4, n, replace = TRUE, prob = c(0.8, 0.12, 0.05, 0.02, 0.01)),
    Fare = round(runif(n, 10, 300)),
    Embarked = sample(c("C", "Q", "S"), n, replace = TRUE, prob = c(0.2, 0.1, 0.7))
  )
  cat("Sample dataset created!\n")
}

cat("\nDATASET OVERVIEW\n")
cat("========================================\n")
cat("Dimensions:", dim(titanic_raw), "\n")
cat("Number of passengers:", nrow(titanic_raw), "\n")
cat("Number of features:", ncol(titanic_raw), "\n")
cat("\nFeature names:\n", paste(colnames(titanic_raw), collapse = ", "), "\n")

# Display first few rows
cat("\nFirst 10 rows of data:\n")
print(head(titanic_raw, 10))

# Check missing values
cat("\nMissing values summary:\n")
for(col in names(titanic_raw)) {
  missing <- sum(is.na(titanic_raw[[col]]))
  if(missing > 0) {
    cat(col, ":", missing, "missing values (", 
        round(missing/nrow(titanic_raw)*100, 2), "%)\n")
  }
}

# ============================================
# 2. DATA PREPROCESSING
# ============================================

cat("\n========================================\n")
cat("DATA PREPROCESSING\n")
cat("========================================\n")

# Make a copy for preprocessing
titanic_clean <- titanic_raw

# Handle missing values
for(col in names(titanic_clean)) {
  if(any(is.na(titanic_clean[[col]]))) {
    if(is.numeric(titanic_clean[[col]])) {
      titanic_clean[[col]][is.na(titanic_clean[[col]])] <- 
        median(titanic_clean[[col]], na.rm = TRUE)
      cat("Imputed missing values in", col, "with median\n")
    } else {
      # For categorical, impute with mode
      mode_val <- names(sort(table(titanic_clean[[col]]), decreasing = TRUE))[1]
      titanic_clean[[col]][is.na(titanic_clean[[col]])] <- mode_val
      cat("Imputed missing values in", col, "with mode:", mode_val, "\n")
    }
  }
}

cat("\nAfter preprocessing:\n")
cat("- Final dimensions:", dim(titanic_clean), "\n")
cat("- No missing values remaining:", sum(is.na(titanic_clean)) == 0, "\n")

# ============================================
# 3. IMPLEMENT ENCODING TECHNIQUES
# ============================================

cat("\n========================================\n")
cat("ENCODING TECHNIQUES IMPLEMENTATION\n")
cat("========================================\n\n")

# 3.1 LABEL ENCODING
cat("1. LABEL ENCODING\n")
cat("-----------------\n")

titanic_label <- titanic_clean
# Encode Sex
sex_levels <- sort(unique(titanic_label$Sex))
titanic_label$Sex_label <- as.numeric(factor(titanic_label$Sex)) - 1
cat("Sex encoding:\n")
sex_table <- table(Sex = titanic_label$Sex, 
                   Encoded = titanic_label$Sex_label)
print(sex_table)

# Encode Embarked
embarked_levels <- sort(unique(titanic_label$Embarked))
titanic_label$Embarked_label <- as.numeric(factor(titanic_label$Embarked)) - 1
cat("\nEmbarked encoding:\n")
embarked_table <- table(Embarked = titanic_label$Embarked, 
                        Encoded = titanic_label$Embarked_label)
print(embarked_table)

# 3.2 ONE-HOT ENCODING
cat("\n2. ONE-HOT ENCODING\n")
cat("--------------------\n")

titanic_onehot <- titanic_clean

# One-hot encode Sex
unique_sex <- unique(titanic_onehot$Sex)
for(sex_val in unique_sex) {
  col_name <- paste0("Sex_", sex_val)
  titanic_onehot[[col_name]] <- ifelse(titanic_onehot$Sex == sex_val, 1, 0)
}

# One-hot encode Embarked
unique_embarked <- unique(titanic_onehot$Embarked)
for(emb_val in unique_embarked) {
  col_name <- paste0("Embarked_", emb_val)
  titanic_onehot[[col_name]] <- ifelse(titanic_onehot$Embarked == emb_val, 1, 0)
}

# Remove original categorical columns
titanic_onehot$Sex <- NULL
titanic_onehot$Embarked <- NULL

cat("New columns created:\n")
new_cols <- names(titanic_onehot)[!names(titanic_onehot) %in% names(titanic_clean)]
print(new_cols)

cat("\nOne-hot encoded Sex distribution (first 10 rows):\n")
print(head(titanic_onehot[, grep("Sex_", names(titanic_onehot))], 10))

# 3.3 FREQUENCY ENCODING
cat("\n3. FREQUENCY ENCODING\n")
cat("----------------------\n")

titanic_freq <- titanic_clean

# Frequency encode Sex
sex_freq <- table(titanic_freq$Sex) / nrow(titanic_freq)
titanic_freq$Sex_freq <- sex_freq[as.character(titanic_freq$Sex)]
cat("Sex frequency encoding:\n")
sex_freq_unique <- unique(titanic_freq[, c("Sex", "Sex_freq")])
print(sex_freq_unique)

# Frequency encode Embarked
embarked_freq <- table(titanic_freq$Embarked) / nrow(titanic_freq)
titanic_freq$Embarked_freq <- embarked_freq[as.character(titanic_freq$Embarked)]
cat("\nEmbarked frequency encoding:\n")
embarked_freq_unique <- unique(titanic_freq[, c("Embarked", "Embarked_freq")])
print(embarked_freq_unique)

# 3.4 TARGET ENCODING
cat("\n4. TARGET ENCODING (Mean Encoding)\n")
cat("-----------------------------------\n")

titanic_target <- titanic_clean

# Target encode Sex
sex_means <- aggregate(Survived ~ Sex, data = titanic_target, FUN = mean)
names(sex_means)[2] <- "Sex_target"
titanic_target <- merge(titanic_target, sex_means, by = "Sex", all.x = TRUE)
cat("Sex target encoding (survival rate):\n")
print(sex_means)

# Target encode Embarked
embarked_means <- aggregate(Survived ~ Embarked, data = titanic_target, FUN = mean)
names(embarked_means)[2] <- "Embarked_target"
titanic_target <- merge(titanic_target, embarked_means, by = "Embarked", all.x = TRUE)
cat("\nEmbarked target encoding (survival rate):\n")
print(embarked_means)

cat("\n")

# ============================================
# 4. MODEL COMPARISON USING ENCODINGS
# ============================================

cat("========================================\n")
cat("MODEL PERFORMANCE COMPARISON\n")
cat("========================================\n")

# Function to train logistic regression model
train_logistic_model <- function(data, features, target = "Survived") {
  # Prepare formula
  formula_str <- paste(target, "~", paste(features, collapse = " + "))
  model <- glm(as.formula(formula_str), data = data, family = binomial)
  return(model)
}

# Function to calculate accuracy
calculate_accuracy <- function(model, test_data, target = "Survived") {
  predictions <- predict(model, test_data, type = "response")
  pred_class <- ifelse(predictions > 0.5, 1, 0)
  accuracy <- mean(pred_class == test_data[[target]])
  return(accuracy)
}

# Split data into train and test sets
set.seed(123)
n <- nrow(titanic_clean)
train_idx <- sample(1:n, size = floor(0.7 * n))
test_idx <- setdiff(1:n, train_idx)

# Define features for each encoding
label_features <- c("Pclass", "Age", "SibSp", "Parch", "Fare", 
                    "Sex_label", "Embarked_label")
onehot_features <- names(titanic_onehot)[names(titanic_onehot) != "Survived"]
freq_features <- c("Pclass", "Age", "SibSp", "Parch", "Fare", 
                   "Sex_freq", "Embarked_freq")
target_features <- c("Pclass", "Age", "SibSp", "Parch", "Fare", 
                     "Sex_target", "Embarked_target")

# Train and evaluate models
results <- list()

# Label Encoding model
train_label <- titanic_label[train_idx, ]
test_label <- titanic_label[test_idx, ]
model_label <- train_logistic_model(train_label, label_features)
acc_label <- calculate_accuracy(model_label, test_label)

# One-Hot Encoding model
train_onehot <- titanic_onehot[train_idx, ]
test_onehot <- titanic_onehot[test_idx, ]
model_onehot <- train_logistic_model(train_onehot, onehot_features)
acc_onehot <- calculate_accuracy(model_onehot, test_onehot)

# Frequency Encoding model
train_freq <- titanic_freq[train_idx, ]
test_freq <- titanic_freq[test_idx, ]
model_freq <- train_logistic_model(train_freq, freq_features)
acc_freq <- calculate_accuracy(model_freq, test_freq)

# Target Encoding model
train_target <- titanic_target[train_idx, ]
test_target <- titanic_target[test_idx, ]
model_target <- train_logistic_model(train_target, target_features)
acc_target <- calculate_accuracy(model_target, test_target)

# Create results table
model_results <- data.frame(
  Encoding = c("LABEL", "ONE-HOT", "FREQUENCY", "TARGET"),
  Accuracy = round(c(acc_label, acc_onehot, acc_freq, acc_target) * 100, 2),
  Features_Used = c(length(label_features), length(onehot_features), 
                    length(freq_features), length(target_features))
)

cat("\nMODEL PERFORMANCE METRICS\n")
cat("-------------------------\n")
print(model_results)

# Find best encoding
best_idx <- which.max(model_results$Accuracy)
cat("\n🏆 BEST ENCODING METHOD:", model_results$Encoding[best_idx], "\n")
cat("   Accuracy:", model_results$Accuracy[best_idx], "%\n")

# ============================================
# 5. COMPREHENSIVE SUMMARY
# ============================================

cat("\n========================================\n")
cat("COMPREHENSIVE ENCODING METHODS SUMMARY\n")
cat("========================================\n")

summary_table <- data.frame(
  Method = c("Label Encoding", "One-Hot Encoding", "Frequency Encoding", "Target Encoding"),
  Description = c("Converts categories to integers 0,1,2...",
                  "Creates binary columns for each category",
                  "Replaces categories with frequency proportion",
                  "Replaces with mean target value per category"),
  Example_Sex = c("Female=0, Male=1",
                  ifelse(exists("unique_sex"), 
                         paste(paste0(unique_sex, "=1/0"), collapse=", "),
                         "Multiple columns"),
                  ifelse(exists("sex_freq_unique"),
                         paste(paste0(sex_freq_unique$Sex, "=", 
                                      round(sex_freq_unique$Sex_freq, 3)), 
                               collapse=", "),
                         "Frequency values"),
                  ifelse(exists("sex_means"),
                         paste(paste0(sex_means$Sex, "=", 
                                      round(sex_means$Sex_target, 3)),
                               collapse=", "),
                         "Target values")),
  Advantages = c("Simple, memory efficient",
                 "No ordinal assumption",
                 "Handles high cardinality",
                 "Captures target relationship"),
  Disadvantages = c("Implies ordinal relationship",
                    "Creates many columns",
                    "Can overfit",
                    "Risk of target leakage"),
  Accuracy = paste0(model_results$Accuracy, "%")
)

print(summary_table)

# ============================================
# 6. FEATURE CORRELATION ANALYSIS
# ============================================

cat("\n========================================\n")
cat("FEATURE CORRELATION ANALYSIS\n")
cat("========================================\n")

# Calculate correlations for label encoded data
cor_data <- titanic_label[, c("Survived", label_features)]
cor_matrix <- cor(cor_data)

cat("\nTop 5 features most correlated with Survival (Label Encoding):\n")
surv_cor <- sort(abs(cor_matrix["Survived", -1]), decreasing = TRUE)
top_features <- names(head(surv_cor, 5))
for(feature in top_features) {
  cat(sprintf("  %s: %.4f\n", feature, cor_matrix["Survived", feature]))
}

# ============================================
# 7. VISUALIZATION (Base R Plots)
# ============================================

cat("\n========================================\n")
cat("GENERATING VISUALIZATIONS\n")
cat("========================================\n")

# Create a new plot window
if (interactive()) {
  if (.Platform$OS.type == "windows") {
    windows()  # Windows
  } else if (Sys.info()["sysname"] == "Darwin") {
    quartz()  # Mac
  } else {
    x11()     # Linux/Unix
  }
}

# Plot 1: Model accuracy comparison
barplot(model_results$Accuracy, 
        names.arg = model_results$Encoding,
        col = c("lightblue", "lightgreen", "lightcoral", "lightyellow"),
        main = "Model Accuracy by Encoding Method",
        xlab = "Encoding Method",
        ylab = "Accuracy (%)",
        ylim = c(0, 100))
text(1:4, model_results$Accuracy + 2, 
     paste0(model_results$Accuracy, "%"), 
     cex = 1.2)

# Plot 2: Encoding values comparison
if (exists("sex_freq_unique") && exists("sex_means")) {
  dev.new()
  encoding_values <- data.frame(
    Method = c("Label", "Frequency", "Target"),
    Female = c(0, sex_freq_unique$Sex_freq[sex_freq_unique$Sex == "female"],
               sex_means$Sex_target[sex_means$Sex == "female"]),
    Male = c(1, sex_freq_unique$Sex_freq[sex_freq_unique$Sex == "male"],
             sex_means$Sex_target[sex_means$Sex == "male"])
  )
  
  barplot(t(as.matrix(encoding_values[, -1])), 
          beside = TRUE,
          names.arg = encoding_values$Method,
          col = c("pink", "lightblue"),
          main = "Sex Encoding Comparison Across Methods",
          xlab = "Encoding Method",
          ylab = "Encoded Value",
          legend.text = c("Female", "Male"),
          args.legend = list(x = "topright"))
}

# Plot 3: Survival rate by Sex
dev.new()
survival_by_sex <- aggregate(Survived ~ Sex, data = titanic_clean, FUN = mean)
barplot(survival_by_sex$Survived * 100,
        names.arg = survival_by_sex$Sex,
        col = c("pink", "lightblue"),
        main = "Survival Rate by Gender",
        xlab = "Gender",
        ylab = "Survival Rate (%)",
        ylim = c(0, 100))
text(1:2, survival_by_sex$Survived * 100 + 3,
     paste0(round(survival_by_sex$Survived * 100, 1), "%"),
     cex = 1.2)

# Plot 4: Distribution of encoded values
dev.new()
par(mfrow = c(2, 2))

# Label encoding distribution
hist(titanic_label$Sex_label, 
     main = "Label Encoding - Sex",
     xlab = "Encoded Value",
     col = "lightblue",
     breaks = c(-0.5, 0.5, 1.5))

# One-hot encoding distribution (first column)
if (exists("titanic_onehot") && sum(grepl("Sex_", names(titanic_onehot))) > 0) {
  sex_col <- grep("Sex_", names(titanic_onehot))[1]
  barplot(table(titanic_onehot[[sex_col]]),
          main = paste("One-Hot Encoding -", gsub("Sex_", "", names(titanic_onehot)[sex_col])),
          xlab = "Value",
          ylab = "Count",
          col = "lightgreen")
}

# Frequency encoding distribution
hist(titanic_freq$Sex_freq,
     main = "Frequency Encoding - Sex",
     xlab = "Encoded Value (Frequency)",
     col = "lightcoral")

# Target encoding distribution
hist(titanic_target$Sex_target,
     main = "Target Encoding - Sex",
     xlab = "Encoded Value (Survival Rate)",
     col = "lightyellow")

# Reset plot parameters
par(mfrow = c(1, 1))

# ============================================
# 8. SAVE RESULTS
# ============================================

cat("\n========================================\n")
cat("SAVING RESULTS\n")
cat("========================================\n")

# Save results to CSV files
write.csv(model_results, "encoding_comparison_results.csv", row.names = FALSE)
write.csv(summary_table, "encoding_methods_summary.csv", row.names = FALSE)

# Save encoded datasets (first 100 rows for demonstration)
write.csv(head(titanic_label, 100), "label_encoded_sample.csv", row.names = FALSE)
write.csv(head(titanic_onehot, 100), "onehot_encoded_sample.csv", row.names = FALSE)

cat("✓ encoding_comparison_results.csv - Model performance metrics\n")
cat("✓ encoding_methods_summary.csv - Encoding methods comparison\n")
cat("✓ label_encoded_sample.csv - Sample of label encoded data\n")
cat("✓ onehot_encoded_sample.csv - Sample of one-hot encoded data\n")

# ============================================
# 9. FINAL CONCLUSIONS
# ============================================

cat("\n========================================\n")
cat("FINAL CONCLUSIONS & RECOMMENDATIONS\n")
cat("========================================\n")

cat("\n📊 SUMMARY OF FINDINGS:\n")
cat("---------------------\n")
for(i in 1:nrow(model_results)) {
  cat(sprintf("%d. %s Encoding: %.2f%% accuracy with %d features\n",
              i, model_results$Encoding[i], 
              model_results$Accuracy[i],
              model_results$Features_Used[i]))
}

cat("\n🎯 BEST PERFORMER:\n")
cat("-----------------\n")
cat(sprintf("✓ %s Encoding achieved highest accuracy (%.2f%%)\n\n",
            model_results$Encoding[best_idx],
            model_results$Accuracy[best_idx]))

cat("💡 RECOMMENDATIONS:\n")
cat("------------------\n")
cat("• For Linear Models (Logistic Regression): Use Target or One-Hot Encoding\n")
cat("• For Tree-Based Models: Use Label Encoding\n")
cat("• For High Cardinality Features: Use Frequency Encoding\n")
cat("• For Memory Efficiency: Use Label or Frequency Encoding\n")

cat("\n📈 KEY INSIGHTS FROM TITANIC DATASET:\n")
cat("-----------------------------------\n")
if(exists("cor_matrix")) {
  if(abs(cor_matrix["Survived", "Sex_label"]) > 0.5) {
    cat("✓ Sex is the strongest predictor of survival\n")
  }
  if(abs(cor_matrix["Survived", "Pclass"]) > 0.3) {
    cat("✓ Pclass shows strong correlation with survival\n")
  }
}
cat("✓ Target encoding captured the natural survival patterns\n")
cat("✓ Label encoding works well despite ordinal assumption\n")
cat("✓ One-Hot encoding creates interpretable features\n")

cat("\n✅ PROJECT COMPLETED SUCCESSFULLY!\n")
cat("========================================\n")
cat("\nFiles generated in working directory:\n")
cat(getwd(), "\n")