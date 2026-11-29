# CS 445 - Final Project
# Part 3: Exploratory Data Analysis and Critical-Thinking Investigation
# Data: cleaned workers from Part 2 (run R/Part2_Data_Quality.R first)

# install.packages(c("ggplot2", "psych", "corrplot"))
library(ggplot2)
library(psych)
library(corrplot)
options(scipen = 999)
dir.create("output", showWarnings = FALSE)

# ---- Setup: Load the data ----
workers <- droplevels(readRDS("data/workers_clean.rds"))
workers$over_50k  <- workers$high_wage == "Over $50K"
workers$Edu_Level <- as.integer(workers$SCHL)
workers$age_group <- cut(workers$AGEP, c(15, 29, 49, 64, Inf),
                         labels = c("16-29", "30-49", "50-64", "65+"))
workers$full_time <- workers$WKHP >= 35 & workers$WKWN >= 50

pct_yes <- function(group) round(tapply(workers$over_50k, group, mean) * 100, 1)

# ==== A. Exploratory Data Analysis ====

# ---- A1: Descriptive statistics ----
num_vars <- c("AGEP", "WKHP", "WKWN", "wage_adj")
describe(workers[num_vars])
summary(workers[num_vars])
round(sapply(workers[num_vars], sd) / sapply(workers[num_vars], mean) * 100, 1)   # CV %

table(workers$high_wage)
round(prop.table(table(workers$edu_group)) * 100, 1)
round(prop.table(table(workers$SEX)) * 100, 1)
round(prop.table(table(workers$commute)) * 100, 1)
sort(round(prop.table(table(workers$occ_group)) * 100, 1), decreasing = TRUE)

# ---- A2: Distributions ----
ggplot(workers, aes(x = AGEP)) +
  geom_histogram(aes(y = after_stat(density)), binwidth = 2, fill = "steelblue", color = "white") +
  geom_density(color = "red", linewidth = 1) +
  labs(x = "Age", y = "Density", title = "Distribution of Age") +
  theme_minimal()
ggsave("output/part3_hist_age.png", width = 7, height = 5)

ggplot(workers, aes(x = WKHP)) +
  geom_histogram(binwidth = 5, fill = "steelblue", color = "white") +
  labs(x = "Usual Hours Worked per Week", y = "Number of Workers",
       title = "Distribution of Hours Worked") +
  theme_minimal()
ggsave("output/part3_hist_hours.png", width = 7, height = 5)

ggplot(workers, aes(x = edu_group)) +
  geom_bar(fill = "steelblue") +
  labs(x = "Education", y = "Number of Workers", title = "Workers by Education") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))
ggsave("output/part3_bar_education.png", width = 7, height = 5)

# ---- A3: Relationships among variables ----
cor_data <- data.frame(Age = workers$AGEP, Hours = workers$WKHP, Weeks = workers$WKWN,
                       Education = workers$Edu_Level, Wage = workers$wage_adj,
                       High_Wage = as.integer(workers$over_50k))
cor_matrix <- round(cor(cor_data), 2)
cor_matrix

png("output/part3_correlation_matrix.png", width = 1400, height = 1200, res = 200)
corrplot(cor_matrix, method = "color", type = "upper", addCoef.col = "black",
         tl.col = "black", title = "Correlation Matrix", mar = c(0, 0, 2, 0))
dev.off()

pct_yes(workers$edu_group)
pct_yes(workers$SEX)
pct_yes(workers$age_group)
pct_yes(workers$commute)
pct_yes(workers$COW)
pct_yes(workers$RAC1P)
sort(pct_yes(workers$occ_group))

occ_pct <- data.frame(Occupation = names(pct_yes(workers$occ_group)),
                      Percent = as.numeric(pct_yes(workers$occ_group)))
ggplot(occ_pct, aes(x = reorder(Occupation, Percent), y = Percent)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(x = "Occupation Group", y = "% Earning Over $50K",
       title = "Share Earning Over $50K by Occupation Group") +
  theme_minimal()
ggsave("output/part3_bar_occupation.png", width = 7, height = 6)

ggplot(workers, aes(x = high_wage, y = WKHP, fill = high_wage)) +
  geom_boxplot(alpha = 0.6) +
  labs(x = "Wage Group", y = "Hours per Week", title = "Hours Worked by Wage Group") +
  theme_minimal()
ggsave("output/part3_boxplot_hours.png", width = 7, height = 5)

ggplot(workers, aes(x = high_wage, y = AGEP, fill = high_wage)) +
  geom_boxplot(alpha = 0.6) +
  labs(x = "Wage Group", y = "Age", title = "Age by Wage Group") +
  theme_minimal()
ggsave("output/part3_boxplot_age.png", width = 7, height = 5)

# ---- A5: Unusual observations ----
no_hs_high <- subset(workers, edu_group == "Less than HS" & over_50k)
nrow(no_hs_high)
head(sort(table(droplevels(no_hs_high$occ_group)), decreasing = TRUE), 5)

grad_low <- subset(workers, edu_group == "Graduate/professional" & !over_50k)
nrow(grad_low)
round(c(Part_Time = mean(grad_low$WKHP < 35), Age_65_Plus = mean(grad_low$AGEP >= 65)) * 100, 1)

# ==== B. Investigative Questions ====
# Q1: Does education matter more for younger or older workers?
# Q2: Does the gender gap remain among full-time workers with the same education and occupation?
# Q3: Are remote workers more likely to earn over $50K, and is it only because they are more educated?

# ==== C. Investigating Subsets ====

# ---- C. Question 1: Education by age group ----
table(workers$age_group)
q1 <- round(tapply(workers$over_50k, list(workers$edu_group, workers$age_group), mean) * 100, 1)
q1
q1["Graduate/professional", ] - q1["HS diploma/GED", ]

q1_df <- as.data.frame(as.table(q1))
names(q1_df) <- c("Education", "Age_Group", "Percent")
ggplot(q1_df, aes(x = Education, y = Percent, color = Age_Group, group = Age_Group)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  labs(x = "Education", y = "% Earning Over $50K", color = "Age Group",
       title = "Education and Earning Over $50K, by Age Group") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))
ggsave("output/part3_q1_education_by_age.png", width = 7, height = 5)

full_model <- glm(over_50k ~ Edu_Level + WKHP, data = workers, family = binomial)
coef(full_model)
q1_models <- sapply(levels(workers$age_group), function(g)
  coef(glm(over_50k ~ Edu_Level + WKHP, data = subset(workers, age_group == g), family = binomial)))
round(q1_models, 3)

# ---- C. Question 2: Gender gap among full-time workers ----
ft <- subset(workers, full_time)
nrow(ft)
pct_yes(interaction(workers$SEX, workers$full_time))
tapply(ft$wage_adj, ft$SEX, median)

q2_edu <- round(tapply(ft$over_50k, list(ft$edu_group, ft$SEX), mean) * 100, 1)
q2_edu
q2_edu[, "Male"] - q2_edu[, "Female"]

q2_df <- as.data.frame(as.table(q2_edu))
names(q2_df) <- c("Education", "Sex", "Percent")
ggplot(q2_df, aes(x = Education, y = Percent, fill = Sex)) +
  geom_col(position = "dodge") +
  labs(x = "Education", y = "% Earning Over $50K",
       title = "Full-Time Workers Earning Over $50K, by Sex and Education") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))
ggsave("output/part3_q2_sex_by_education.png", width = 7, height = 5)

top_occ <- names(sort(table(ft$occ_group), decreasing = TRUE))[1:8]
ft_top  <- subset(ft, occ_group %in% top_occ)
ft_top$occ_group <- droplevels(ft_top$occ_group)
round(tapply(ft_top$over_50k, list(ft_top$occ_group, ft_top$SEX), mean) * 100, 1)
table(ft_top$occ_group, ft_top$SEX)
tapply(ft$WKHP, ft$SEX, mean)

# ---- C. Question 3: Working from home ----
table(workers$commute)
pct_yes(workers$commute)
round(prop.table(table(workers$commute, workers$edu_group), margin = 1) * 100, 1)

q3_edu <- round(tapply(workers$over_50k, list(workers$edu_group, workers$commute), mean) * 100, 1)
q3_edu
table(workers$edu_group, workers$commute)

q3_df <- as.data.frame(as.table(q3_edu[, c("Commuted", "Worked from home")]))
names(q3_df) <- c("Education", "Commute", "Percent")
ggplot(q3_df, aes(x = Education, y = Percent, fill = Commute)) +
  geom_col(position = "dodge") +
  labs(x = "Education", y = "% Earning Over $50K",
       title = "Earning Over $50K: Remote vs. Commuting Workers, by Education") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))
ggsave("output/part3_q3_remote_by_education.png", width = 7, height = 5)

at_work <- subset(workers, commute != "Not at work last week")
top_wfh <- names(sort(table(at_work$occ_group[at_work$commute == "Worked from home"]),
                      decreasing = TRUE))[1:6]
wfh_occ <- subset(at_work, occ_group %in% top_wfh)
wfh_occ$occ_group <- droplevels(wfh_occ$occ_group)
wfh_occ$commute   <- droplevels(wfh_occ$commute)
round(tapply(wfh_occ$over_50k, list(wfh_occ$occ_group, wfh_occ$commute), mean) * 100, 1)
table(wfh_occ$occ_group, wfh_occ$commute)

# ==== D. Critical Thinking Checks ====

# Q1: does the pattern hold among full-time workers only?
round(tapply(ft$over_50k, list(ft$edu_group, ft$age_group), mean) * 100, 1)

# Q2: is the gap explained by hours? Compare men and women working 40-44 hours
ft_40 <- subset(ft, WKHP >= 40 & WKHP <= 44)
round(tapply(ft_40$over_50k, list(ft_40$edu_group, ft_40$SEX), mean) * 100, 1)

# Q3: does the remote advantage hold among full-time workers?
ft_work <- subset(ft, commute != "Not at work last week")
round(tapply(ft_work$over_50k, list(ft_work$edu_group, droplevels(ft_work$commute)), mean) * 100, 1)
