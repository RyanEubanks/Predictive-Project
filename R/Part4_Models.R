# CS 445 - Final Project
# Part 4: Predictive Model Development
# Data: cleaned workers from Part 2 (run R/Part2_Data_Quality.R first)

# install.packages(c("car", "rpart", "rpart.plot"))
library(car)
library(rpart)
library(rpart.plot)
options(scipen = 999)
dir.create("output", showWarnings = FALSE)

# ---- Setup: Load the data ----
workers <- droplevels(readRDS("data/workers_clean.rds"))

# ==== A. Preparing Data for Modeling ====

# ---- A1: Identify the target variable ----
table(workers$high_wage)
round(prop.table(table(workers$high_wage)) * 100, 1)

# ---- A6: Transformations and encoding (row by row, nothing learned from the data) ----
cow <- as.character(workers$COW)
workers$cow_group <- factor(ifelse(grepl("private for-profit", cow), "Private for-profit",
                            ifelse(grepl("not-for-profit", cow), "Private nonprofit",
                            ifelse(grepl("^Local", cow), "Local government",
                            ifelse(grepl("^State", cow), "State government",
                            ifelse(grepl("^Federal", cow), "Federal government",
                                   "Self-employed/family"))))))
workers$cow_group <- relevel(workers$cow_group, ref = "Private for-profit")

race <- as.character(workers$RAC1P)
workers$race_group <- factor(ifelse(race == "White alone", "White",
                             ifelse(race == "Black or African American alone", "Black",
                             ifelse(race == "Asian alone", "Asian", "Other/Multiracial"))),
                             levels = c("White", "Black", "Asian", "Other/Multiracial"))

workers$hispanic  <- factor(ifelse(workers$HISP == "Not Spanish/Hispanic/Latino", "No", "Yes"))
workers$ind_group <- relevel(factor(sub("-.*$", "", as.character(workers$INDP))), ref = "RET")
workers$occ_group <- relevel(workers$occ_group, ref = "OFF")
workers$DIS       <- relevel(workers$DIS, ref = "Without a disability")
workers$age_c     <- workers$AGEP - 45   # centered at 45 so age and age^2 aren't collinear
workers$age_c_sq  <- workers$age_c^2

table(workers$cow_group)
table(workers$race_group)
table(workers$ind_group)

# ---- A2: Select predictor variables ----
predictors <- c("AGEP", "edu_group", "occ_group", "ind_group", "cow_group", "WKHP", "WKWN",
                "SEX", "race_group", "hispanic", "MAR", "NATIVITY", "DIS", "HICOV", "commute")
model_data <- workers[c("high_wage", predictors, "age_c", "age_c_sq", "wage_imputed")]
colSums(is.na(model_data))

# ---- A3: Why the predictors may be useful ----
spread <- sapply(predictors[!predictors %in% c("AGEP", "WKHP", "WKWN")], function(v) {
  p <- tapply(model_data$high_wage == "Over $50K", model_data[[v]], mean) * 100
  round(max(p, na.rm = TRUE) - min(p, na.rm = TRUE), 1)
})
sort(spread, decreasing = TRUE)   # % point range in "Over $50K" across categories
round(cor(model_data[c("AGEP", "WKHP", "WKWN")], model_data$high_wage == "Over $50K"), 2)

# ---- A4: Divide into training and testing sets ----
set.seed(42)
yes_rows  <- which(model_data$high_wage == "Over $50K")
no_rows   <- which(model_data$high_wage == "$50K or less")
train_idx <- c(sample(yes_rows, round(0.7 * length(yes_rows))),
               sample(no_rows,  round(0.7 * length(no_rows))))
train <- model_data[train_idx, ]
test  <- model_data[-train_idx, ]

# ---- A5: Check the split ----
c(Train = nrow(train), Test = nrow(test))
round(prop.table(table(train$high_wage)) * 100, 1)
round(prop.table(table(test$high_wage)) * 100, 1)
sapply(c("occ_group", "ind_group"), function(v) all(unique(test[[v]]) %in% unique(train[[v]])))

# ==== B. Building Predictive Models ====

# ---- Model 1: Logistic regression ----
round(cor(train[c("AGEP", "WKHP", "WKWN")]), 2)

full_formula <- high_wage ~ age_c + age_c_sq + edu_group + occ_group + ind_group + cow_group +
  WKHP + WKWN + SEX + race_group + hispanic + MAR + NATIVITY + DIS + HICOV + commute
logit_full <- glm(full_formula, data = train, family = binomial)
vif(logit_full)

logit_partial <- update(logit_full, . ~ . - ind_group)
anova(logit_partial, logit_full, test = "Chisq")
c(Full_AIC = AIC(logit_full), Partial_AIC = AIC(logit_partial))

logit_model <- logit_full
summary(logit_model)

lr_stat <- logit_model$null.deviance - logit_model$deviance
lr_df   <- logit_model$df.null - logit_model$df.residual
c(LR_Chi_Square = lr_stat, df = lr_df,
  p_value = pchisq(lr_stat, df = lr_df, lower.tail = FALSE))

odds <- round(exp(coef(logit_model)), 2)
odds[c("edu_groupHS diploma/GED", "edu_groupBachelor's", "edu_groupGraduate/professional",
       "WKHP", "WKWN", "SEXFemale", "commuteWorked from home",
       "cow_groupFederal government", "race_groupBlack", "DISWith a disability", "HICOVNo health insurance coverage")]

test$logit_prob <- predict(logit_model, newdata = test, type = "response")
test$logit_pred <- factor(ifelse(test$logit_prob > 0.5, "Over $50K", "$50K or less"),
                          levels = levels(test$high_wage))
logit_cm <- table(Actual = test$high_wage, Predicted = test$logit_pred)
logit_cm
round(mean(test$logit_pred == test$high_wage) * 100, 1)

# ---- Model 2: Decision tree ----
tree_formula <- high_wage ~ AGEP + edu_group + occ_group + ind_group + cow_group + WKHP +
  WKWN + SEX + race_group + hispanic + MAR + NATIVITY + DIS + HICOV + commute
tree_model <- rpart(tree_formula, data = train, method = "class")
printcp(tree_model)
tree_model

png("output/part4_decision_tree.png", width = 2400, height = 1500, res = 220)
rpart.plot(tree_model, type = 2, extra = 104, under = TRUE, box.palette = "RdGn",
           main = "Decision Tree: Earning Over $50K")
dev.off()

round(tree_model$variable.importance / sum(tree_model$variable.importance) * 100, 1)

test$tree_prob <- predict(tree_model, newdata = test, type = "prob")[, "Over $50K"]
test$tree_pred <- predict(tree_model, newdata = test, type = "class")
tree_cm <- table(Actual = test$high_wage, Predicted = test$tree_pred)
tree_cm
round(mean(test$tree_pred == test$high_wage) * 100, 1)

# ==== C. Connecting EDA to Modeling ====
round(tapply(train$high_wage == "Over $50K", cut(train$AGEP, c(15, 29, 49, 64, Inf)), mean) * 100, 1)
coef(logit_model)[c("age_c", "age_c_sq")]
45 - coef(logit_model)["age_c"] / (2 * coef(logit_model)["age_c_sq"])   # age where the effect peaks

saveRDS(list(train = train, test = test, logit_model = logit_model, tree_model = tree_model),
        "data/part4_models.rds")
