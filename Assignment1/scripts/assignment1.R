# ============================================================
# BU425 - Assignment 1
# Logistic Regression Classification
# Student: Hiba Fatima ID: 210406550
# Winter 2026
# ============================================================

rm(list = ls())

# ------------------------------------------------------------
# 1. Load the Dataset
# ------------------------------------------------------------

advertising <- read.csv("Assignment1/data/advertising.csv")

# Inspect structure and columns in this daraset
str(advertising)
head(advertising)

# ------------------------------------------------------------
# 2. Select the Relevant Variables
# ------------------------------------------------------------
# Target: clicked on Ad (0/1) (our binary!)

model_data <- advertising[, c(
  "Daily.Time.Spent.on.Site",
  "Age",
  "Area.Income",
  "Daily.Internet.Usage",
  "Male",
  "Clicked.on.Ad"
)]

# Convert target variable to factor
model_data$Clicked.on.Ad <- factor(model_data$Clicked.on.Ad, levels = c(0, 1))

# ------------------------------------------------------------
# 3. Train-Test Split (70/30)
# ------------------------------------------------------------

set.seed(123)

index <- sample(1:nrow(model_data), 0.7 * nrow(model_data))
train_data <- model_data[index, ]
test_data  <- model_data[-index, ]

# ------------------------------------------------------------
# 4. Train Logistic Regression Model
# ------------------------------------------------------------

model <- glm(Clicked.on.Ad ~ .,data = train_data, family = binomial)
summary(model)

# ------------------------------------------------------------
# 5. Predict Probabilities on Test Data
# ------------------------------------------------------------

probabilities <- predict(
  model,
  newdata = test_data,
  type = "response"
)

# ------------------------------------------------------------
# 6. Convert Probabilities to Class Labels
# ------------------------------------------------------------

predicted_class <- ifelse(probabilities > 0.5, 1, 0)

predicted_class <- factor(
  predicted_class,
  levels = c(0, 1)
)

# ------------------------------------------------------------
# 7. Confusion Matrix
# ------------------------------------------------------------

conf_matrix <- table(
  Predicted = predicted_class,
  Actual = test_data$Clicked.on.Ad
)

conf_matrix #print the confusuon matrix 

# ------------------------------------------------------------
# 8. Model Accuracy
# ------------------------------------------------------------

accuracy <- mean(
  predicted_class == test_data$Clicked.on.Ad
)

accuracy #print accuracy 

# ------------------------------------------------------------
# 9. Visualization of Predicted Probabilities
# ------------------------------------------------------------

par(mar = c(4,4,2,1))

plot(
  probabilities,
  col = ifelse(test_data$Clicked.on.Ad == 1, "red", "blue"),
  pch = 19,
  xlab = "Observation",
  ylab = "Predicted Probability of Clicking",
  main = "Logistic Regression Predictions"
)

abline(h = 0.5, lty = 2)

legend(
  "topright",
  legend = c("No Click (Actual)", "Clicked (Actual)"),
  col = c("blue", "red"),
  pch = 19
)

# ------------------------------------------------------------
# 10. Predict for New Customer 
# ------------------------------------------------------------

new_customer <- data.frame(
  Daily.Time.Spent.on.Site = 70,
  Age = 35,
  Area.Income = 60000,
  Daily.Internet.Usage = 200,
  Male = 1
)

new_prob <- predict(model, newdata = new_customer, type = "response")

new_class <- ifelse(new_prob > 0.5, 1, 0)

new_result <- new_customer
new_result$Predicted_Probability_Click <- new_prob
new_result$Predicted_Class <- factor(new_class, levels = c(0,1), labels = c("No Click", "Clicked"))

new_result #print the resulting classification for the new customer