set.seed(1101)

library(rpart)
library(rpart.plot)
library(class)
library(ROCR)
library(e1071)

# The dataset (diabetes_5050.csv) must be in the current working directory.
# Set the working directory to the project root (or place the CSV alongside
# this script) before running, e.g. setwd("/path/to/project"); source("src/main.R").
diabetes <- read.csv("diabetes_5050.csv")

# Convert the binary/categorical columns to factors
factor_cols <- c("Diabetes_binary", "HighBP", "HighChol", "CholCheck",
                 "Stroke", "HeartDiseaseorAttack", "Veggies",
                 "HvyAlcoholConsump", "DiffWalk")
diabetes[factor_cols] <- lapply(diabetes[factor_cols], as.factor)


### ANALYSING DATA SET
dim(diabetes)
head(diabetes)
summary(diabetes)
# min, 1st, median, mean, 3rd, max of each column
table(diabetes$Diabetes_binary)
table(diabetes$Stroke)
table(diabetes$BMI)

### ASSOCIATION BW VARIABLES
# Perform logistic regression to identify variables that have a strong association
# with the response variable, i.e. important variables in generating classifiers.
Test_model <- glm(Diabetes_binary ~ ., data = diabetes, family = binomial)
summary(Test_model)

# Based on the p value
# Reject variables "Smoker", "PhysActivity", "Fruits", "AnyHealthcare", "NoDocbcCost"
# Do not have a strong association to the response Diabetes_binary

### ODDS RATIOS FROM THE LOGISTIC MODEL
# exp(coefficient) is the odds ratio for each predictor: for numeric variables it
# is the change in odds per one-unit increase, and for factors it is the odds
# relative to the reference level. A single 2x2 odds ratio is only meaningful for
# binary predictors, so the model-based odds ratios are used here to cover the
# multi-level variables (BMI, GenHlth, Age, ...) correctly as well.
odds_ratios <- exp(coef(Test_model))
odds_ratios

# Based on the odds ratios (values close to 1 indicate a weak association) the
# variables "PhysHlth", "Sex" and "Income" are also rejected.

# In totality the variables "Smoker", "PhysActivity", "Fruits", "AnyHealthcare",
# "NoDocbcCost", "Income", "PhysHlth", "Sex" are removed.
drops <- c("Smoker", "PhysActivity", "Fruits", "AnyHealthcare", "NoDocbcCost",
           "PhysHlth", "Sex", "Income")
diabetes <- diabetes[, !(names(diabetes) %in% drops)]
head(diabetes)

### SPLITTING DATA INTO TRAIN AND TEST SETS
# test data : train data <- 1:4
# test and train data will have equal percentage of positive and negative response
n_folds <- 5

# Split by the actual response so the code does not depend on the rows being
# pre-sorted or on a hard-coded row count.
negative_data <- diabetes[diabetes$Diabetes_binary == 0, ]
positive_data <- diabetes[diabetes$Diabetes_binary == 1, ]

folds_negative <- sample(rep(1:n_folds, length.out = nrow(negative_data)))
folds_positive <- sample(rep(1:n_folds, length.out = nrow(positive_data)))

table(folds_negative)
table(folds_positive)

# Helper: FPR and FNR from a table(pred, actual) confusion matrix whose rows and
# columns are ordered ("0", "1").
confusion_rates <- function(cm) {
  TP <- cm[2, 2]  # pred = 1, actual = 1
  TN <- cm[1, 1]  # pred = 0, actual = 0
  FP <- cm[2, 1]  # pred = 1, actual = 0
  FN <- cm[1, 2]  # pred = 0, actual = 1
  list(acc = (TP + TN) / sum(cm),
       err = 1 - (TP + TN) / sum(cm),
       fpr = FP / (FP + TN),
       fnr = FN / (FN + TP))
}

### DECISION TREE CLASSIFIER

acc_1 <- numeric(n_folds)
err_1 <- numeric(n_folds)
fpr_values_1 <- numeric(n_folds)
fnr_values_1 <- numeric(n_folds)
oof_scores_dt <- c()   # pooled held-out scores for a cross-validated ROC/AUC
oof_labels_dt <- c()

for (j in 1:n_folds) {
  test_nej <- which(folds_negative == j)
  test_pos <- which(folds_positive == j)

  train_nej <- negative_data[-test_nej, ]
  train_pos <- positive_data[-test_pos, ]
  test_nej <- negative_data[test_nej, ]
  test_pos <- positive_data[test_pos, ]

  train <- rbind(train_nej, train_pos)
  test <- rbind(test_nej, test_pos)

  model_decision_tree <- rpart(Diabetes_binary ~ .,
                               method = "class", data = train,
                               control = rpart.control(minsplit = 1),
                               parms = list(split = "information"))
  pred <- predict(model_decision_tree, newdata = test[, 2:14], type = "class")
  prob <- predict(model_decision_tree, newdata = test[, 2:14], type = "prob")[, 2]
  confusion.matrix <- table(pred, test[, 1])

  rates <- confusion_rates(confusion.matrix)
  acc_1[j] <- rates$acc
  err_1[j] <- rates$err
  fpr_values_1[j] <- rates$fpr
  fnr_values_1[j] <- rates$fnr

  oof_scores_dt <- c(oof_scores_dt, prob)
  oof_labels_dt <- c(oof_labels_dt, as.numeric(as.character(test[, 1])))
}
acc_decision_tree <- mean(acc_1); acc_decision_tree           # accuracy rate
err_decision_tree <- mean(err_1); err_decision_tree           # error rate
fpr_values_decision_tree <- mean(fpr_values_1); fpr_values_decision_tree  # FPR
fnr_values_decision_tree <- mean(fnr_values_1); fnr_values_decision_tree  # FNR

pred_dt <- prediction(oof_scores_dt, oof_labels_dt)
roc_dt <- performance(pred_dt, measure = "tpr", x.measure = "fpr")
plot(roc_dt)
auc_dc <- performance(pred_dt, measure = "auc")
auc_dc@y.values[[1]]  # AUC value

### KNN CLASSIFIER

acc_2 <- numeric(n_folds)
err_2 <- numeric(n_folds)
fpr_values_2 <- numeric(n_folds)
fnr_values_2 <- numeric(n_folds)
oof_scores_knn <- c()
oof_labels_knn <- c()

# Tune k from 1 to 100 on a single held-out fold (kept outside the CV loop so the
# program runs in a reasonable amount of time).
K <- 100
accuracy <- numeric(K)

random <- 5
test_nej <- which(folds_negative == random)
test_pos <- which(folds_positive == random)

train_nej <- negative_data[-test_nej, ]
train_pos <- positive_data[-test_pos, ]
test_nej <- negative_data[test_nej, ]
test_pos <- positive_data[test_pos, ]

train_knn <- rbind(train_nej, train_pos)
test_knn <- rbind(test_nej, test_pos)

for (i in 1:K) {
  pred <- knn(train = train_knn[, 2:14], test = test_knn[, 2:14],
              cl = train_knn$Diabetes_binary, k = i)
  accuracy[i] <- mean(test_knn[, 1] == pred)
}
which(accuracy == max(accuracy))

# The model that gives the best accuracy is k = 88
best_k <- 88

for (j in 1:n_folds) {
  test_nej <- which(folds_negative == j)
  test_pos <- which(folds_positive == j)

  train_nej <- negative_data[-test_nej, ]
  train_pos <- positive_data[-test_pos, ]
  test_nej <- negative_data[test_nej, ]
  test_pos <- positive_data[test_pos, ]

  train_knn <- rbind(train_nej, train_pos)
  test_knn <- rbind(test_nej, test_pos)

  model_knn <- knn(train = train_knn[, 2:14], test = test_knn[, 2:14],
                   cl = train_knn$Diabetes_binary, k = best_k, prob = TRUE)
  confusion.matrix <- table(model_knn, test_knn[, 1])

  rates <- confusion_rates(confusion.matrix)
  acc_2[j] <- rates$acc
  err_2[j] <- rates$err
  fpr_values_2[j] <- rates$fpr
  fnr_values_2[j] <- rates$fnr

  # attr(., "prob") is the vote proportion for the winning class; convert it to
  # the probability of the positive class ("1") for the ROC curve.
  win_prob <- attr(model_knn, "prob")
  score1 <- ifelse(model_knn == "1", win_prob, 1 - win_prob)
  oof_scores_knn <- c(oof_scores_knn, score1)
  oof_labels_knn <- c(oof_labels_knn, as.numeric(as.character(test_knn[, 1])))
}

acc_knn <- mean(acc_2); acc_knn           # accuracy rate
err_knn <- mean(err_2); err_knn           # error rate
fpr_values_knn <- mean(fpr_values_2); fpr_values_knn  # FPR
fnr_values_knn <- mean(fnr_values_2); fnr_values_knn  # FNR

pred_knn <- prediction(oof_scores_knn, oof_labels_knn)
roc_knn <- performance(pred_knn, measure = "tpr", x.measure = "fpr")
plot(roc_knn)
auc_knn <- performance(pred_knn, measure = "auc")
auc_knn@y.values[[1]]  # AUC value


### LOGISTIC REGRESSION CLASSIFIER

acc_3 <- numeric(n_folds)
err_3 <- numeric(n_folds)
fpr_values_3 <- numeric(n_folds)
fnr_values_3 <- numeric(n_folds)
oof_scores_lr <- c()
oof_labels_lr <- c()

for (j in 1:n_folds) {
  test_nej <- which(folds_negative == j)
  test_pos <- which(folds_positive == j)

  train_nej <- negative_data[-test_nej, ]
  train_pos <- positive_data[-test_pos, ]
  test_nej <- negative_data[test_nej, ]
  test_pos <- positive_data[test_pos, ]

  train <- rbind(train_nej, train_pos)
  test <- rbind(test_nej, test_pos)

  model_logistic_regression <- glm(Diabetes_binary ~ .,
                                   data = train, family = binomial(link = "logit"))
  prob <- predict(model_logistic_regression, newdata = test[, 2:14], type = "response")
  pred <- ifelse(prob > 0.5, 1, 0)
  confusion.matrix <- table(pred, test[, 1])

  rates <- confusion_rates(confusion.matrix)
  acc_3[j] <- rates$acc
  err_3[j] <- rates$err
  fpr_values_3[j] <- rates$fpr
  fnr_values_3[j] <- rates$fnr

  oof_scores_lr <- c(oof_scores_lr, prob)
  oof_labels_lr <- c(oof_labels_lr, as.numeric(as.character(test[, 1])))
}
acc_lr <- mean(acc_3); acc_lr           # accuracy rate
err_lr <- mean(err_3); err_lr           # error rate
fpr_values_lr <- mean(fpr_values_3); fpr_values_lr  # FPR
fnr_values_lr <- mean(fnr_values_3); fnr_values_lr  # FNR

pred_lr <- prediction(oof_scores_lr, oof_labels_lr)
roc_lr <- performance(pred_lr, measure = "tpr", x.measure = "fpr")
plot(roc_lr)
auc_lr <- performance(pred_lr, measure = "auc")
auc_lr@y.values[[1]]  # AUC value

### NAIVE BAYES CLASSIFIER

acc_4 <- numeric(n_folds)
err_4 <- numeric(n_folds)
fpr_values_4 <- numeric(n_folds)
fnr_values_4 <- numeric(n_folds)
oof_scores_nb <- c()
oof_labels_nb <- c()

for (j in 1:n_folds) {
  test_nej <- which(folds_negative == j)
  test_pos <- which(folds_positive == j)

  train_nej <- negative_data[-test_nej, ]
  train_pos <- positive_data[-test_pos, ]
  test_nej <- negative_data[test_nej, ]
  test_pos <- positive_data[test_pos, ]

  train <- rbind(train_nej, train_pos)
  test <- rbind(test_nej, test_pos)

  model_nb <- naiveBayes(Diabetes_binary ~ ., data = train)
  pred <- predict(model_nb, newdata = test[, 2:14], type = "class")
  prob <- predict(model_nb, newdata = test[, 2:14], type = "raw")[, 2]
  confusion.matrix <- table(pred, test[, 1])

  rates <- confusion_rates(confusion.matrix)
  acc_4[j] <- rates$acc
  err_4[j] <- rates$err
  fpr_values_4[j] <- rates$fpr
  fnr_values_4[j] <- rates$fnr

  oof_scores_nb <- c(oof_scores_nb, prob)
  oof_labels_nb <- c(oof_labels_nb, as.numeric(as.character(test[, 1])))
}
acc_nb <- mean(acc_4); acc_nb           # accuracy rate
err_nb <- mean(err_4); err_nb           # error rate
fpr_values_nb <- mean(fpr_values_4); fpr_values_nb  # FPR
fnr_values_nb <- mean(fnr_values_4); fnr_values_nb  # FNR

pred_nb <- prediction(oof_scores_nb, oof_labels_nb)
roc_nb <- performance(pred_nb, measure = "tpr", x.measure = "fpr")
plot(roc_nb)
auc_nb <- performance(pred_nb, measure = "auc")
auc_nb@y.values[[1]]  # AUC value

# COMPARING THE MODELS
# create vectors containing all factors to examine goodness of fit
ACCURACY <- c(acc_decision_tree, acc_knn, acc_lr, acc_nb); ACCURACY
ERROR <- c(err_decision_tree, err_knn, err_lr, err_nb); ERROR
FPR <- c(fpr_values_decision_tree, fpr_values_knn, fpr_values_lr, fpr_values_nb); FPR
FNR <- c(fnr_values_decision_tree, fnr_values_knn, fnr_values_lr, fnr_values_nb); FNR
AUC <- c(auc_dc@y.values[[1]], auc_knn@y.values[[1]],
         auc_lr@y.values[[1]], auc_nb@y.values[[1]]); AUC

model_names <- c("DecisionTree", "KNN", "LogisticRegression", "NaiveBayes")
highest_accuracy <- model_names[which.max(ACCURACY)]; highest_accuracy
lowest_error <- model_names[which.min(ERROR)]; lowest_error
lowest_fpr <- model_names[which.min(FPR)]; lowest_fpr
lowest_fnr <- model_names[which.min(FNR)]; lowest_fnr
highest_auc <- model_names[which.max(AUC)]; highest_auc

# The best model is selected programmatically from the comparison above
# (highest accuracy / AUC, lowest error / FPR / FNR).

# Illustrative check: distribution of the logistic-regression predicted
# probabilities grouped by the actual response. A good model produces higher
# predicted probabilities for the actual-positive class.
final_model <- glm(Diabetes_binary ~ ., data = diabetes, family = binomial(link = "logit"))
response_best_model <- predict(final_model, newdata = diabetes, type = "response")

boxplot(response_best_model ~ diabetes$Diabetes_binary,
        col = c("blue", "red"),
        xlab = "Actual response (Diabetes_binary)",
        ylab = "Predicted probability",
        main = "Predicted probability by actual response")
