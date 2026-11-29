# CS 445 - Final Project
# Part 2: Data Quality Assessment and Missing Data
# Data: 2024 ACS 1-Year PUMS, Alabama (run R/01_load_data.R first)

# install.packages(c("ggplot2", "psych"))
library(ggplot2)
library(psych)
options(scipen = 999)
dir.create("output", showWarnings = FALSE)

# ---- Setup: Load the data ----
acs     <- readRDS("data/acs_al_2024_labeled.rds")
workers <- readRDS("data/workers_al_2024.rds")
vars <- c("AGEP", "SEX", "RAC1P", "HISP", "NATIVITY", "MAR", "SCHL", "COW", "OCCP",
          "INDP", "WKHP", "WKWN", "ESR", "JWTRNS", "HICOV", "DIS", "WAGP")

# ---- Step 1: Examine the dataset for missing values ----
missing_all <- data.frame(Missing = colSums(is.na(acs[vars])),
                          Percent = round(colMeans(is.na(acs[vars])) * 100, 1))
missing_all

missing_workers <- data.frame(Missing = colSums(is.na(workers[vars])),
                              Percent = round(colMeans(is.na(workers[vars])) * 100, 1))
missing_workers

table(Blank_JWTRNS = is.na(workers$JWTRNS), workers$ESR)

flags <- c("FAGEP", "FSEXP", "FMARP", "FSCHLP", "FCOWP", "FOCCP",
           "FWKHP", "FWAGP", "FPINCP", "FHICOVP", "FDISP")
imputed <- data.frame(Imputed = colSums(workers[flags]),
                      Percent = round(colMeans(workers[flags]) * 100, 1))
imputed[order(-imputed$Percent), ]

# ---- Step 2: Reasons for missing data and MCAR / MAR / MNAR ----
workers$Wage_Missing <- as.integer(workers$FWAGP)   # 1 = wage not reported
workers$Edu_Level    <- as.integer(workers$SCHL)    # 1-24, higher = more education

aggregate(cbind(AGEP, WKHP, WKWN, Edu_Level) ~ Wage_Missing, data = workers, FUN = mean)
round(prop.table(table(workers$edu_group, workers$Wage_Missing), margin = 1) * 100, 1)
round(prop.table(table(workers$MAR, workers$Wage_Missing), margin = 1) * 100, 1)

ggplot(workers, aes(x = factor(Wage_Missing), y = Edu_Level)) +
  geom_boxplot(aes(fill = factor(Wage_Missing)), alpha = 0.5) +
  geom_jitter(width = 0.2, alpha = 0.03) +
  labs(x = "Wage Missingness (0 = Reported, 1 = Not Reported)",
       y = "Education Level (SCHL code, 1-24)",
       title = "Education Level vs. Wage Missingness") +
  scale_fill_manual(values = c("blue", "red"), name = "Missingness") +
  theme_minimal()
ggsave("output/part2_boxplot_education_missingness.png", width = 7, height = 5)

ggplot(workers, aes(x = edu_group, fill = factor(Wage_Missing))) +
  geom_bar(position = "fill") +
  labs(x = "Education", y = "Share of Workers",
       title = "Share of Wages Not Reported, by Education") +
  scale_fill_manual(values = c("blue", "red"), name = "Wage Missing",
                    labels = c("Reported", "Not reported")) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))
ggsave("output/part2_bar_missingness_by_education.png", width = 7, height = 5)

# ANOVA: do the missing / not-missing groups differ?
summary(aov(Edu_Level ~ factor(Wage_Missing), data = workers))
summary(aov(AGEP ~ factor(Wage_Missing), data = workers))
summary(aov(WKHP ~ factor(Wage_Missing), data = workers))
summary(aov(WKWN ~ factor(Wage_Missing), data = workers))

# Correlation of the missingness indicator with other variables
cor.test(workers$Wage_Missing, workers$AGEP)
cor.test(workers$Wage_Missing, workers$WKHP)
cor.test(workers$Wage_Missing, workers$Edu_Level, method = "spearman", exact = FALSE)

# Logistic regression predicting missingness
missing_model <- glm(Wage_Missing ~ AGEP + WKHP + WKWN + Edu_Level + SEX + MAR + NATIVITY,
                     data = workers, family = binomial)
summary(missing_model)

# Are other answers missing for the same people?
workers$Other_Imputed <- workers$FSCHLP | workers$FOCCP | workers$FWKHP | workers$FMARP
round(prop.table(table(Wage_Missing = workers$Wage_Missing,
                       Other_Imputed = workers$Other_Imputed), margin = 1) * 100, 1)

# ---- Step 3: Select and apply treatment methods ----
# (a) Legitimate missing: commute blank because the person was not at work that week
workers$commute <- factor(ifelse(is.na(workers$JWTRNS), "Not at work last week",
                          ifelse(workers$work_from_home, "Worked from home", "Commuted")),
                          levels = c("Commuted", "Worked from home", "Not at work last week"))
table(workers$commute, useNA = "ifany")

# (b) Wages not reported: keep the Census imputations, flag them, and check sensitivity
workers$wage_imputed <- workers$FWAGP

round(prop.table(table(workers$high_wage)) * 100, 1)                        # all workers
round(prop.table(table(workers$high_wage[!workers$wage_imputed])) * 100, 1)  # listwise deletion

model_all      <- glm(high_wage ~ edu_group + AGEP + WKHP + SEX,
                      data = workers, family = binomial)
model_reported <- glm(high_wage ~ edu_group + AGEP + WKHP + SEX,
                      data = subset(workers, !wage_imputed), family = binomial)
round(cbind(All_Workers = coef(model_all), Reported_Only = coef(model_reported)), 3)

# ---- Step 4: Identify data quality problems ----
# Duplicates
sum(duplicated(workers[c("SERIALNO", "SPORDER")]))
content <- setdiff(names(acs), c("SERIALNO", "SPORDER", "PWGTP", "PUMA"))
dup_rows <- duplicated(workers[content]) | duplicated(workers[content], fromLast = TRUE)
sum(dup_rows)

workers$group_quarters <- grepl("GQ", workers$SERIALNO)
table(Group_Quarters = workers$group_quarters, Duplicate = dup_rows)
head(workers[dup_rows, c("SERIALNO", "AGEP", "SEX", "SCHL", "OCCP", "WAGP", "WKHP")][
  order(workers$WAGP[dup_rows]), ], 10)
summary(workers$AGEP[workers$group_quarters])
round(prop.table(table(workers$group_quarters, workers$high_wage), margin = 1) * 100, 1)

# Inconsistent values
sum(workers$AGEP < 18 & workers$edu_group %in% c("Bachelor's", "Graduate/professional"))
table(workers$ESR[workers$WAGP > 0])
sum(workers$PINCP < workers$WAGP)

# Unusual observations and outliers
describe(workers[c("AGEP", "WKHP", "WKWN", "wage_adj")])

ggplot(workers, aes(x = wage_adj)) +
  geom_histogram(binwidth = 10000, fill = "steelblue", color = "white") +
  geom_vline(xintercept = 50000, color = "red", linetype = "dashed") +
  labs(x = "Wages, past 12 months (2024 dollars)", y = "Number of Workers",
       title = "Distribution of Wages (red line = $50,000)") +
  theme_minimal()
ggsave("output/part2_hist_wages.png", width = 7, height = 5)

sum(workers$WAGP == max(workers$WAGP))   # top-coded wages
max(workers$WAGP)
sum(workers$WKHP >= 99)
sum(workers$WKHP < 5)

workers$hourly_wage <- workers$wage_adj / (workers$WKHP * workers$WKWN)
summary(workers$hourly_wage)
sum(workers$hourly_wage < 2)
sum(workers$hourly_wage > 200)

# ---- Step 5: Document changes made to the dataset ----
workers_clean <- subset(workers, !group_quarters)
workers_clean <- workers_clean[, setdiff(names(workers_clean),
                                         c("Wage_Missing", "Edu_Level", "Other_Imputed",
                                           "group_quarters"))]

change_log <- data.frame(
  Change = c("Removed group-quarters residents (source of duplicate records)",
             "Added 'commute' (3 levels) to replace blank work_from_home values",
             "Added 'wage_imputed' flag (Census-imputed wages kept)",
             "Added 'hourly_wage' (wages / (hours x weeks)) for checking"),
  Rows_Before = c(nrow(workers), nrow(workers_clean), nrow(workers_clean), nrow(workers_clean)),
  Rows_After  = rep(nrow(workers_clean), 4)
)
change_log

dim(workers_clean)
sum(duplicated(workers_clean[content]))
round(prop.table(table(workers_clean$high_wage)) * 100, 1)

saveRDS(workers_clean, "data/workers_clean.rds")
