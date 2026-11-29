# CS 445 - Final Project
# Part 1: Dataset Selection and Problem Definition
# Data: 2024 ACS 1-Year PUMS, Alabama (run R/01_load_data.R first)

options(scipen = 999)

# ---- Setup: Load the data ----
acs     <- readRDS("data/acs_al_2024_labeled.rds")
workers <- readRDS("data/workers_al_2024.rds")

# ---- Step 1: Describe the dataset ----
dim(acs)
dim(workers)
length(unique(acs$SERIALNO))   # households
length(unique(acs$PUMA))       # areas of Alabama
sum(acs$PWGTP)                 # people represented
sum(workers$PWGTP)             # wage earners represented
table(Age16plus = acs$AGEP >= 16, HasWages = !is.na(acs$WAGP) & acs$WAGP > 0)
str(workers)

# ---- Step 2: Identify the problem ----
# Information Need: What factors determine whether a worker in Alabama earns
# more than $50,000 a year, and which groups are most and least likely to?
quantile(workers$wage_adj, probs = c(0.10, 0.25, 0.50, 0.75, 0.90))

# ---- Step 3: Identify the dependent and independent variables ----
table(workers$high_wage)
round(prop.table(table(workers$high_wage)) * 100, 1)

predictors <- c("AGEP", "edu_group", "occ_group", "INDP", "COW", "WKHP", "WKWN",
                "SEX", "RAC1P", "HISP", "MAR", "NATIVITY", "DIS", "HICOV",
                "work_from_home")

var_table <- data.frame(
  Variable = predictors,
  Type     = sapply(workers[predictors], function(x) class(x)[1]),
  Levels_or_Range = sapply(workers[predictors], function(x) {
    if (is.numeric(x)) paste(min(x, na.rm = TRUE), "to", max(x, na.rm = TRUE))
    else paste(length(unique(na.omit(x))), "categories")
  }),
  row.names = NULL
)
var_table

# ---- Step 4: Explain why the dataset is appropriate ----
nrow(workers)
round(prop.table(table(workers$high_wage)) * 100, 1)
table(var_table$Type)
round(prop.table(table(workers$edu_group, workers$high_wage), margin = 1) * 100, 1)
round(100 * mean(workers$FWAGP), 1)   # % of wages imputed by the Census




