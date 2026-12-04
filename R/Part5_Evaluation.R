# Part 5: Model Evaluation and Comparison
# Data: models and train/test sets from Part 4 (run R/Part4_Models.R first)

# install.packages(c("ggplot2", "rpart"))
library(ggplot2)
library(rpart)
options(scipen = 999)
dir.create("output", showWarnings = FALSE)

# Setup: Load the models and the train/test sets
part4       <- readRDS("data/part4_models.rds")
train       <- part4$train
test        <- part4$test
logit_model <- part4$logit_model
tree_model  <- part4$tree_model

positive <- "Over $50K" 

# Metrics from a confusion matrix (positive class = Over $50K)
get_metrics <- function(actual, predicted) {
  tp <- sum(predicted == positive & actual == positive)
  tn <- sum(predicted != positive & actual != positive)
  fp <- sum(predicted == positive & actual != positive)
  fn <- sum(predicted != positive & actual == positive)
  precision <- tp / (tp + fp)
  recall    <- tp / (tp + fn)
  c(Accuracy    = (tp + tn) / length(actual),
    Precision   = precision,
    Recall      = recall,
    Specificity = tn / (tn + fp),
    F1          = 2 * precision * recall / (precision + recall))
}

get_auc <- function(actual, prob) {
  yes <- actual == positive
  r <- rank(prob)
  (sum(r[yes]) - sum(yes) * (sum(yes) + 1) / 2) / (sum(yes) * sum(!yes))
}

# Step 1: Evaluate each model on the testing set
test$logit_prob <- predict(logit_model, newdata = test, type = "response")
test$logit_pred <- factor(ifelse(test$logit_prob > 0.5, positive, "$50K or less"),
                          levels = levels(test$high_wage))
log_odds   <- predict(logit_model, newdata = test, type = "link")
hand_prob  <- exp(log_odds) / (1 + exp(log_odds))
all.equal(unname(hand_prob), unname(test$logit_prob))   
c(Converged = logit_model$converged, Iterations = logit_model$iter, LogLik = as.numeric(logLik(logit_model)))

# Decision tree: share of "Over $50K" workers in the worker's leaf, and the leaf's majority class
test$tree_prob <- predict(tree_model, newdata = test, type = "prob")[, positive]
test$tree_pred <- predict(tree_model, newdata = test, type = "class")

logit_cm <- table(Actual = test$high_wage, Predicted = test$logit_pred)
tree_cm  <- table(Actual = test$high_wage, Predicted = test$tree_pred)
logit_cm
tree_cm

# Step 2: Compare performance with several metrics 
baseline <- max(prop.table(table(test$high_wage)))   # always guess the larger class
round(baseline * 100, 1)

results <- rbind(
  Logistic_Regression = c(get_metrics(test$high_wage, test$logit_pred),
                          AUC = get_auc(test$high_wage, test$logit_prob)),
  Decision_Tree       = c(get_metrics(test$high_wage, test$tree_pred),
                          AUC = get_auc(test$high_wage, test$tree_prob))
)
round(results * 100, 1)

# Are the differences between models real or luck? 
logit_right <- test$logit_pred == test$high_wage
tree_right  <- test$tree_pred  == test$high_wage
table(Logistic_Correct = logit_right, Tree_Correct = tree_right)
mcnemar.test(table(logit_right, tree_right))

# ROC curves
roc_points <- function(actual, prob, model) {
  cuts <- seq(0, 1, by = 0.01)
  data.frame(Model = model,
             FPR = sapply(cuts, function(t) mean(prob[actual != positive] >= t)),
             TPR = sapply(cuts, function(t) mean(prob[actual == positive] >= t)))
}
roc_df <- rbind(roc_points(test$high_wage, test$logit_prob, "Logistic regression"),
                roc_points(test$high_wage, test$tree_prob,  "Decision tree"))
ggplot(roc_df, aes(x = FPR, y = TPR, color = Model)) +
  geom_step(linewidth = 1) +
  geom_abline(linetype = "dashed", color = "gray50") +
  labs(x = "False Positive Rate (1 - Specificity)", y = "True Positive Rate (Recall)",
       title = "ROC Curves on the Testing Set") +
  theme_minimal()
ggsave("output/part5_roc_curves.png", width = 7, height = 5)


# Step 3: Which model performed better and why 
round(tree_model$variable.importance / sum(tree_model$variable.importance) * 100, 1)
c(Tree     = length(unique(test$tree_prob)),    
  Logistic = length(unique(test$logit_prob)))

# Does the 0.5 cutoff matter? Logistic regression at other cutoffs
cutoffs <- c(0.3, 0.4, 0.5, 0.6, 0.7)
cutoff_table <- function(prob) {
  t(sapply(cutoffs, function(cut) {
    pred <- ifelse(prob > cut, positive, "$50K or less")
    round(c(Cutoff = cut, get_metrics(test$high_wage, pred) * 100), 1)
  }))
}
cutoff_table(test$logit_prob)


# Step 4: Overfitting - training vs. testing performance
train_logit_pred <- ifelse(predict(logit_model, newdata = train, type = "response") > 0.5,
                           positive, "$50K or less")
train_tree_pred  <- as.character(predict(tree_model, newdata = train, type = "class"))
overfit <- rbind(
  Logistic_Regression = c(Train = get_metrics(train$high_wage, train_logit_pred)["Accuracy"],
                          Test  = get_metrics(test$high_wage,  test$logit_pred)["Accuracy"]),
  Decision_Tree       = c(Train = get_metrics(train$high_wage, train_tree_pred)["Accuracy"],
                          Test  = get_metrics(test$high_wage,  test$tree_pred)["Accuracy"])
)
overfit <- round(overfit * 100, 1)
cbind(overfit, Gap = overfit[, 1] - overfit[, 2])

# Second check: 5-fold cross-validation of the logistic regression on the training set
set.seed(42)
folds <- sample(rep(1:5, length.out = nrow(train)))
cv_acc <- sapply(1:5, function(k) {
  fit  <- glm(formula(logit_model), data = train[folds != k, ], family = binomial)
  hold <- train[folds == k, ]
  hold <- hold[sapply(seq_len(nrow(hold)), function(i)
    all(hold$occ_group[i] %in% fit$xlevels$occ_group,
        hold$ind_group[i] %in% fit$xlevels$ind_group)), ]
  pred <- ifelse(predict(fit, newdata = hold, type = "response") > 0.5, positive, "$50K or less")
  mean(pred == hold$high_wage)
})
round(cv_acc * 100, 1)
round(c(Mean = mean(cv_acc), SD = sd(cv_acc)) * 100, 1)


# Step 5: Are the selected predictors useful? 
drop_test <- function(term) {
  fit  <- update(logit_model, as.formula(paste(". ~ . -", term)))
  pred <- ifelse(predict(fit, newdata = test, type = "response") > 0.5, positive, "$50K or less")
  mean(pred == test$high_wage)
}
terms_to_drop <- c("edu_group", "occ_group", "ind_group", "cow_group", "WKHP", "WKWN",
                   "SEX", "race_group", "commute", "age_c + age_c_sq")
full_acc <- mean(test$logit_pred == test$high_wage)
drop_results <- sapply(terms_to_drop, function(t) round((full_acc - drop_test(t)) * 100, 2))
sort(drop_results, decreasing = TRUE)   # % points of accuracy lost without each predictor


# Step 6: Evaluating the models on our three Part 3 questions 
# Part 3 asked three questions about specific groups of workers. Here we use the same groups
# (subsets) of the TESTING set to ask: does each model work as well for these groups, and does it
# reproduce the patterns we found in Part 3, or does it miss them?
test$age_group <- cut(test$AGEP, c(15, 29, 49, 64, Inf),
                      labels = c("16-29", "30-49", "50-64", "65+"))
test$full_time <- ifelse(test$WKHP >= 35 & test$WKWN >= 50, "Full-time", "Part-time/part-year")

models <- c(Logistic = "logit", Tree = "tree")   # column prefixes in test

# Metrics for every model inside each group of a subset.
#   Actual_Pct    = share of the group that really earns over $50K
#   Predicted_Pct = average predicted probability (what the model "thinks" the share is)
#   Recall        = share of the group's real high earners that the model finds
#   Miss_Rate     = share of the group's real high earners the model misses (1 - recall)
group_eval <- function(data, group_var) {
  out <- do.call(rbind, lapply(names(models), function(m) {
    pred <- data[[paste0(models[m], "_pred")]]
    prob <- data[[paste0(models[m], "_prob")]]
    do.call(rbind, lapply(levels(factor(data[[group_var]])), function(g) {
      i <- data[[group_var]] == g
      met <- get_metrics(data$high_wage[i], pred[i])
      data.frame(Model = m, Group = g, n = sum(i),
                 Actual_Pct    = mean(data$high_wage[i] == positive) * 100,
                 Predicted_Pct = mean(prob[i]) * 100,
                 Accuracy      = met["Accuracy"] * 100,
                 Precision     = met["Precision"] * 100,
                 Recall        = met["Recall"] * 100,
                 Miss_Rate     = (1 - met["Recall"]) * 100,
                 AUC           = get_auc(data$high_wage[i], prob[i]) * 100,
                 row.names = NULL)
    }))
  }))
  out[, 4:ncol(out)] <- round(out[, 4:ncol(out)], 1)
  out
}

# Gap in the share over $50K between two groups: actual vs. what each model predicts
gap_check <- function(data, group_var, high, low, by_var) {
  do.call(rbind, lapply(levels(factor(data[[by_var]])), function(b) {
    s <- data[data[[by_var]] == b, ]
    hi <- s[[group_var]] == high
    lo <- s[[group_var]] == low
    gap <- function(x) (mean(x[hi]) - mean(x[lo])) * 100
    round(data.frame(row.names = b, n_high = sum(hi), n_low = sum(lo),
                     Actual_Gap   = gap(s$high_wage == positive),
                     Logistic_Gap = gap(s$logit_prob),
                     Tree_Gap     = gap(s$tree_prob)), 1)
  }))
}

# Q1: Does education make a bigger difference for younger or older workers?
# Subset: the four age groups (whole testing set).
q1 <- group_eval(test, "age_group")
q1
test$edu_hs_grad <- ifelse(test$edu_group == "HS diploma/GED", "HS",
                           ifelse(test$edu_group == "Graduate/professional", "Graduate", NA))
q1_gap <- gap_check(test[!is.na(test$edu_hs_grad), ], "edu_hs_grad", "Graduate", "HS", "age_group")
q1_gap

# Q2: Among full-time workers, are women as likely as men to earn over $50K?
ft <- test[test$full_time == "Full-time", ]
q2 <- group_eval(ft, "SEX")
q2
# Actual vs. predicted gender gap within each education level (full-time workers only)
q2_gap <- gap_check(ft, "SEX", "Male", "Female", "edu_group")
q2_gap
q2_miss <- do.call(rbind, lapply(levels(ft$edu_group), function(e) {
  s <- ft[ft$edu_group == e & ft$high_wage == positive, ]
  round(c(Logit_Men   = mean(s$logit_pred[s$SEX == "Male"]   == positive) * 100,
          Logit_Women = mean(s$logit_pred[s$SEX == "Female"] == positive) * 100,
          Tree_Men    = mean(s$tree_pred[s$SEX == "Male"]    == positive) * 100,
          Tree_Women  = mean(s$tree_pred[s$SEX == "Female"]  == positive) * 100), 1)
}))
rownames(q2_miss) <- levels(ft$edu_group)
q2_miss

# Q3: Are remote workers more likely to earn over $50K, and is it only education?
at_work <- droplevels(test[test$commute != "Not at work last week", ])
q3 <- group_eval(at_work, "commute")
q3
# Actual vs. predicted remote-work advantage within each education level
q3_gap <- gap_check(at_work, "commute", "Worked from home", "Commuted", "edu_group")
q3_gap

# Other subset checks
subgroup_metrics <- function(group_var) group_eval(test, group_var)
subgroup_metrics("full_time")

# Charts for the three questions
q_all <- rbind(cbind(Question = "Q1: Age group", q1),
               cbind(Question = "Q2: Full-time, by sex", q2),
               cbind(Question = "Q3: At work, by commute", q3))
q_all$Model <- factor(q_all$Model, levels = names(models),
                      labels = c("Logistic regression", "Decision tree"))
q_all$Group <- factor(q_all$Group, levels = unique(q_all$Group))
ggplot(q_all, aes(x = Group, y = Recall, fill = Model)) +
  geom_col(position = "dodge") +
  facet_wrap(~ Question, scales = "free_x") +
  coord_cartesian(ylim = c(0, 100)) +
  labs(x = NULL, y = "Recall: high earners found (%)",
       title = "How Many High Earners Each Model Finds, by Part 3 Question") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 20, hjust = 1), legend.position = "bottom")
ggsave("output/part5_recall_by_question.png", width = 10, height = 5)

q1_long <- data.frame(Age_Group = factor(rep(rownames(q1_gap), 3), levels = rownames(q1_gap)),
                      Source = factor(rep(c("Actual", "Logistic regression", "Decision tree"),
                                          each = nrow(q1_gap)),
                                      levels = c("Actual", "Logistic regression", "Decision tree")),
                      Gap = c(q1_gap$Actual_Gap, q1_gap$Logistic_Gap, q1_gap$Tree_Gap))
ggplot(q1_long, aes(x = Age_Group, y = Gap, fill = Source)) +
  geom_col(position = "dodge") +
  labs(x = "Age Group", y = "Graduate minus high school (% points over $50K)",
       title = "Q1: Education Gap by Age, Actual vs. Predicted (Testing Set)") +
  theme_minimal() +
  theme(legend.position = "bottom")
ggsave("output/part5_q1_education_gap.png", width = 8, height = 5)

model_names <- c("Logistic regression", "Decision tree")
acc_by_age <- data.frame(
  Age_Group = factor(rep(levels(test$age_group), 2), levels = levels(test$age_group)),
  Model     = factor(rep(model_names, each = 4), levels = model_names),
  Accuracy  = c(tapply(logit_right, test$age_group, mean),
                tapply(tree_right,  test$age_group, mean)) * 100
)
ggplot(acc_by_age, aes(x = Age_Group, y = Accuracy, fill = Model)) +
  geom_col(position = "dodge") +
  coord_cartesian(ylim = c(50, 100)) +
  labs(x = "Age Group", y = "Test Accuracy (%)",
       title = "Model Accuracy by Age Group (Testing Set)") +
  theme_minimal()
ggsave("output/part5_accuracy_by_age.png", width = 7, height = 5)


#Step 7: Limitations - where the models go wrong
# Do the models do worse on workers whose wages the Census imputed?
t(sapply(c(FALSE, TRUE), function(w) {
  s <- test[test$wage_imputed == w, ]
  round(c(Wage_Imputed = w, n = nrow(s),
          Logit_Accuracy = mean(s$logit_pred == s$high_wage) * 100,
          Tree_Accuracy  = mean(s$tree_pred  == s$high_wage) * 100), 1)
}))

# Workers near the $50K line are the hardest to classify
test$near_cutoff <- cut(test$logit_prob, c(0, 0.3, 0.45, 0.55, 0.7, 1), include.lowest = TRUE)
round(tapply(logit_right, test$near_cutoff, mean) * 100, 1)
table(test$near_cutoff)

saveRDS(list(results = results, overfit = overfit, q1 = q1, q1_gap = q1_gap, q2 = q2,
             q2_gap = q2_gap, q3 = q3, q3_gap = q3_gap, test = test), "data/part5_results.rds")
