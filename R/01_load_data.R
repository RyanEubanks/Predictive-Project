# CS 445 - Final Project
# Load the 2024 ACS 1-Year PUMS person file (Alabama) and label the Census codes

data_file <- "data/psam_p01.csv"
dict_file <- "data/PUMS_Data_Dictionary_2024.csv"

# ---- Step 1: Choose the variables to keep ----
id_vars      <- c("SERIALNO", "SPORDER", "PUMA", "PWGTP", "ADJINC")
numeric_vars <- c("AGEP", "WKHP", "WAGP", "PINCP")
coded_vars   <- c("SEX", "RAC1P", "HISP", "NATIVITY", "CIT", "MAR", "SCHL", "COW",
                  "OCCP", "INDP", "WKWN", "ESR", "JWTRNS", "HICOV", "DIS")
flag_vars    <- c("FAGEP", "FSEXP", "FMARP", "FSCHLP", "FCOWP", "FOCCP",
                  "FWKHP", "FWAGP", "FPINCP", "FHICOVP", "FDISP")   # 1 = imputed by Census
keep <- c(id_vars, numeric_vars, coded_vars, flag_vars)

# ---- Step 2: Read only those columns ----
header <- names(read.csv(data_file, nrows = 1, check.names = FALSE))
setdiff(keep, header)   # should be empty

col_classes <- ifelse(header %in% keep, "character", "NULL")
acs <- read.csv(data_file, colClasses = col_classes, na.strings = "", check.names = FALSE)

for (v in c("PWGTP", "ADJINC", numeric_vars, "WKWN", "SPORDER")) {
  acs[[v]] <- as.numeric(acs[[v]])
}

# ---- Step 3: Label coded variables with the data dictionary ----
dict <- read.csv(dict_file, header = FALSE, colClasses = "character", fill = TRUE,
                 col.names = c("type", "var", "datatype", "length",
                               "code_min", "code_max", "label"))
values <- dict[dict$type == "VAL", ]

label_var <- function(x, var) {
  v <- values[values$var == var & !grepl("^b+$", values$code_min), ]
  v <- v[!duplicated(v$code_min), ]
  factor(suppressWarnings(as.integer(x)),
         levels = suppressWarnings(as.integer(v$code_min)), labels = v$label)
}

for (v in setdiff(coded_vars, "WKWN")) {
  acs[[v]] <- label_var(acs[[v]], v)
}

for (v in flag_vars) {
  acs[[v]] <- acs[[v]] == "1"
}

# ---- Step 4: Derived variables ----
acs$wage_adj   <- acs$WAGP  * acs$ADJINC / 1e6   # 2024 dollars
acs$income_adj <- acs$PINCP * acs$ADJINC / 1e6

acs$edu_group <- cut(as.integer(acs$SCHL),
                     breaks = c(0, 15, 17, 19, 20, 21, 24),
                     labels = c("Less than HS", "HS diploma/GED", "Some college",
                                "Associate's", "Bachelor's", "Graduate/professional"))

acs$occ_group      <- factor(sub("-.*$", "", as.character(acs$OCCP)))   # e.g. "MGR", "MED"
acs$work_from_home <- acs$JWTRNS == "Worked from home"

# ---- Step 5: Analysis set and target variable ----
workers <- subset(acs, AGEP >= 16 & !is.na(WAGP) & WAGP > 0)
workers$high_wage <- factor(ifelse(workers$wage_adj > 50000, "Over $50K", "$50K or less"),
                            levels = c("$50K or less", "Over $50K"))

# ---- Step 6: Summary and save ----
dim(acs)
dim(workers)
round(prop.table(table(workers$high_wage)) * 100, 1)
round(100 * mean(workers$FWAGP), 1)

saveRDS(acs,     "data/acs_al_2024_labeled.rds")
saveRDS(workers, "data/workers_al_2024.rds")
