library(tidyverse) 
library(dplyr)
library(ggplot2)

# 1. Load raw data and assign reference-number names
#new_data <- read.table('~/Documents/IML-Final-Project/nsly97/nsly97.dat', sep = ' ')
new_data = read.table('nsly97.dat', sep = ' ')
names(new_data) <- c(
  'E5021710', 'E5022010', 'E5022210', 'E5022410', 'E5022610',
  'R0000100', 'R0074500', 'R0514100', 'R0514200', 'R0514300',
  'R0536300', 'R0536401', 'R0536402', 'R1200400', 'R1235800',
  'R1302600', 'R1302700', 'R1482600', 'R1485600', 'R1487000',
  'R9829600', 'U4950200', 'U5753500', 'U6356900', 'U7150400'
)

# 2. Handle missing values
new_data[new_data == -1] <- NA  # Refused
new_data[new_data == -2] <- NA  # Dont know
new_data[new_data == -3] <- NA  # Invalid missing
new_data[new_data == -4] <- NA  # Valid missing
new_data[new_data == -5] <- NA  # Non-interview

# 3. Helper functions and labels
vallabels <- function(data) {
  data$R0536300 <- factor(data$R0536300,
                          levels = c(0.0, 1.0, 2.0),
                          labels = c("No Information", "Male", "Female")
  )
  
  data$R0536401 <- factor(data$R0536401,
                          levels = 1:12,
                          labels = c(
                            "1: January", "2: February", "3: March", "4: April",
                            "5: May", "6: June", "7: July", "8: August",
                            "9: September", "10: October", "11: November", "12: December"
                          )
  )
  
  data$R1200400 <- factor(data$R1200400,
                          levels = c(1.0, 2.0, 3.0, 4.0),
                          labels = c(
                            "Northeast (CT, ME, MA, NH, NJ, NY, PA, RI, VT)",
                            "North Central (IL, IN, IA, KS, MI, MN, MO, NE, OH, ND, SD, WI)",
                            "South (AL, AR, DE, DC, FL, GA, KY, LA, MD, MS, NC, OK, SC, TN , TX, VA, WV)",
                            "West (AK, AZ, CA, CO, HI, ID, MT, NV, NM, OR, UT, WA, WY)"
                          )
  )
  
  data$R1235800 <- factor(data$R1235800,
                          levels = c(0.0, 1.0),
                          labels = c("Oversample", "Cross-sectional")
  )
  
  grade_labels <- c(
    "NONE", "1ST GRADE", "2ND GRADE", "3RD GRADE", "4TH GRADE",
    "5TH GRADE", "6TH GRADE", "7TH GRADE", "8TH GRADE", "9TH GRADE",
    "10TH GRADE", "11TH GRADE", "12TH GRADE",
    "1ST YEAR COLLEGE", "2ND YEAR COLLEGE", "3RD YEAR COLLEGE",
    "4TH YEAR COLLEGE", "5TH YEAR COLLEGE", "6TH YEAR COLLEGE",
    "7TH YEAR COLLEGE", "8TH YEAR COLLEGE OR MORE", "UNGRADED"
  )
  grade_levels <- c(0:20, 95)
  
  data$R1302600 <- factor(data$R1302600, levels = grade_levels, labels = grade_labels)
  data$R1302700 <- factor(data$R1302700, levels = grade_levels, labels = grade_labels)
  
  data$R1482600 <- factor(data$R1482600,
                          levels = c(1.0, 2.0, 3.0, 4.0),
                          labels = c("Black", "Hispanic", "Mixed Race (Non-Hispanic)", "Non-Black / Non-Hispanic")
  )
  
  deg_labels <- c(
    "None", "GED", "High school diploma (Regular 12 year program)",
    "Associate/Junior college (AA)", "Bachelor's degree (BA, BS)",
    "Master's degree (MA, MS)", "PhD", "Professional degree (DDS, JD, MD)"
  )
  data$U4950200 <- factor(data$U4950200, levels = 0:7, labels = deg_labels)
  data$U6356900 <- factor(data$U6356900, levels = 0:7, labels = deg_labels)
  
  return(data)
}

varlabels <- c(
  "1997 SCH: TYPE AND TERM/GRADE L10",
  "2000 SCH: TYPE AND TERM/GRADE L10",
  "2002 SCH: TYPE AND TERM/GRADE L10",
  "2004 SCH: TYPE AND TERM/GRADE L10",
  "2006 SCH: TYPE AND TERM/GRADE L10",
  "PUBID - YTH ID CODE 1997",
  "TIME/WKEND WATCH TV (HR) 1997",
  "% CHNC PREG BY NEXT YR 1997",
  "% CHNC GET SOMEONE PREG IN  NEXT YR 1997",
  "% CHNC GET DRUNK NEXT YR 1997",
  "KEY!SEX (SYMBOL) 1997",
  "KEY!BDATE M/Y (SYMBOL) 1997",
  "KEY!BDATE M/Y (SYMBOL) 1997",
  "CV_CENSUS_REGION_AGE_12 1997",
  "CV_SAMPLE_TYPE 1997",
  "CV_HGC_RES_DAD 1997",
  "CV_HGC_RES_MOM 1997",
  "KEY!RACE_ETHNICITY (SYMBOL) 1997",
  "INDEX OF FAMILY ROUTINES, YTH RPT 1997",
  "FAMILY/HOME RISK INDEX 1997",
  "ASVAB_MATH_VERBAL_SCORE_PCT XRND",
  "CV_HIGHEST_DEGREE_EVER 2021",
  "TTL INC WAGES, SALARY PAST YR 2021",
  "CV_HIGHEST_DEGREE_EVER 2023",
  "TTL INC WAGES, SALARY PAST YR 2023"
)

qnames <- function(data) {
  names(data) <- c(
    "SCH_TERM_1997.10_XRND", "SCH_TERM_2000.10_XRND", "SCH_TERM_2002.10_XRND",
    "SCH_TERM_2004.10_XRND", "SCH_TERM_2006.10_XRND", "PUBID_1997",
    "YTIM-3300_000001_1997", "YEXP-900_1997", "YEXP-1000_1997", "YEXP-1100_1997",
    "KEY_SEX_1997", "KEY_BDATE_M_1997", "KEY_BDATE_Y_1997",
    "CV_CENSUS_REGION_AGE_12_1997", "CV_SAMPLE_TYPE_1997",
    "CV_HGC_RES_DAD_1997", "CV_HGC_RES_MOM_1997", "KEY_RACE_ETHNICITY_1997",
    "FP_YHROUTIN_1997", "FP_ADHRISKI_1997", "ASVAB_MATH_VERBAL_SCORE_PCT_XRND",
    "CV_HIGHEST_DEGREE_EVER_EDT_2021", "YINC-1700_2021",
    "CV_HIGHEST_DEGREE_EVER_EDT_2023", "YINC-1700_2023"
  )
  return(data)
}

rename_cols <- function(data) {
  data %>%
    rename(any_of(c(
      id                        = "PUBID_1997",
      sch_1997                  = "SCH_TERM_1997.10_XRND",
      sch_2000                  = "SCH_TERM_2000.10_XRND",
      sch_2002                  = "SCH_TERM_2002.10_XRND",
      sch_2004                  = "SCH_TERM_2004.10_XRND",
      sch_2006                  = "SCH_TERM_2006.10_XRND",
      tv_hrs_wkend_1997         = "YTIM-3300_000001_1997",
      pct_preg_1997             = "YEXP-900_1997",
      pct_get_someone_preg_1997 = "YEXP-1000_1997",
      pct_drunk_1997            = "YEXP-1100_1997",
      sex                       = "KEY_SEX_1997",
      birth_month               = "KEY_BDATE_M_1997",
      birth_year                = "KEY_BDATE_Y_1997",
      region_age12              = "CV_CENSUS_REGION_AGE_12_1997",
      sample_type               = "CV_SAMPLE_TYPE_1997",
      dad_edu                   = "CV_HGC_RES_DAD_1997",
      mom_edu                   = "CV_HGC_RES_MOM_1997",
      race_eth                  = "KEY_RACE_ETHNICITY_1997",
      family_routines           = "FP_YHROUTIN_1997",
      home_risk_idx             = "FP_ADHRISKI_1997",
      asvab_pct                 = "ASVAB_MATH_VERBAL_SCORE_PCT_XRND",
      highest_deg_2021          = "CV_HIGHEST_DEGREE_EVER_EDT_2021",
      income_2021               = "YINC-1700_2021",
      highest_deg_2023          = "CV_HIGHEST_DEGREE_EVER_EDT_2023",
      income_2023               = "YINC-1700_2023"
    )))
}

# 4. Create labeled copy and apply Qnames while both still have exactly 25 columns
categories <- vallabels(new_data)
new_data   <- qnames(new_data)
categories <- qnames(categories)

# 5. Aggregate school type across 1997–2006 (most recent year first)
new_data <- new_data %>%
  mutate(
    across(
      c(
        SCH_TERM_1997.10_XRND,
        SCH_TERM_2000.10_XRND,
        SCH_TERM_2002.10_XRND,
        SCH_TERM_2004.10_XRND,
        SCH_TERM_2006.10_XRND
      ),
      ~ case_when(
        floor(.x / 100) == 10 ~ 1,             # Public
        floor(.x / 100) == 20 ~ 2,             # Private
        floor(.x / 100) %in% c(30, 40) ~ 3,    # Other (religious / unknown)
        TRUE ~ NA_real_
      ),
      .names = "{.col}_type"
    ),
    school_type = coalesce(
      SCH_TERM_2006.10_XRND_type,
      SCH_TERM_2004.10_XRND_type,
      SCH_TERM_2002.10_XRND_type,
      SCH_TERM_2000.10_XRND_type,
      SCH_TERM_1997.10_XRND_type
    )
  )

categories <- categories %>%
  mutate(
    across(
      c(
        SCH_TERM_1997.10_XRND,
        SCH_TERM_2000.10_XRND,
        SCH_TERM_2002.10_XRND,
        SCH_TERM_2004.10_XRND,
        SCH_TERM_2006.10_XRND
      ),
      ~ case_when(
        floor(.x / 100) == 10 ~ "Public",
        floor(.x / 100) == 20 ~ "Private",
        floor(.x / 100) %in% c(30, 40) ~ "Other",
        TRUE ~ NA_character_
      ),
      .names = "{.col}_type"
    ),
    school_type = coalesce(
      SCH_TERM_2006.10_XRND_type,
      SCH_TERM_2004.10_XRND_type,
      SCH_TERM_2002.10_XRND_type,
      SCH_TERM_2000.10_XRND_type,
      SCH_TERM_1997.10_XRND_type
    )
  )

# 6. Rename columns to your custom short names
categories <- rename_cols(categories)
new_data   <- rename_cols(new_data)

# For new_data (1 = Male, 2 = Female)
new_data <- new_data %>%
  mutate(
    odds_pregnant = case_when(
      sex == 2 ~ pct_preg_1997,
      sex == 1 ~ pct_get_someone_preg_1997,
      TRUE ~ NA_real_
    )
  )

# For categories (labeled factor)
categories <- categories %>%
  mutate(
    odds_pregnant = case_when(
      sex == "Female" ~ pct_preg_1997,
      sex == "Male"   ~ pct_get_someone_preg_1997,
      TRUE ~ NA_real_
    )
  )

# 7. Aggregate parent education, highest degree, and income
new_data <- new_data %>%
  mutate(
    highest_parent_edu = pmax(
      na_if(dad_edu, 95),
      na_if(mom_edu, 95),
      na.rm = TRUE
    ),
    highest_degree = pmax(highest_deg_2021, highest_deg_2023, na.rm = TRUE),
    income = pmax(income_2021, income_2023, na.rm = TRUE)
  )

parent_levels <- setdiff(levels(categories$dad_edu), "UNGRADED")
deg_levels    <- levels(categories$highest_deg_2021)

categories <- categories %>%
  mutate(
    highest_parent_edu = factor(
      pmax(
        as.numeric(factor(dad_edu, levels = parent_levels)),
        as.numeric(factor(mom_edu, levels = parent_levels)),
        na.rm = TRUE
      ),
      levels = seq_along(parent_levels),
      labels = parent_levels
    ),
    highest_degree = factor(
      pmax(
        as.numeric(highest_deg_2021),
        as.numeric(highest_deg_2023),
        na.rm = TRUE
      ),
      levels = seq_along(deg_levels),
      labels = deg_levels
    ),
    income = pmax(income_2021, income_2023, na.rm = TRUE)
  )

# 8. Summaries & regression model
summary(new_data)
summary(categories)

model <- lm(
  income ~ highest_degree + highest_parent_edu + asvab_pct +
    factor(school_type) + factor(sex) + factor(race_eth) +
    factor(region_age12) + birth_year + family_routines + home_risk_idx,
  data = new_data,
  na.action = na.omit
)

summary(model)

library(corrplot)

plot_cols <- c(
  "income", "highest_degree", "asvab_pct", "highest_parent_edu",
  "school_type", "tv_hrs_wkend_1997", "odds_pregnant", "pct_drunk_1997",
  "family_routines", "home_risk_idx", "birth_year", "sex", "race_eth", "region_age12"
)

corr_mat <- cor(new_data[, plot_cols], use = "pairwise.complete.obs")

corrplot(
  corr_mat,
  method = "color",
  type = "lower",
  addCoef.col = "black",
  number.cex = 0.65,
  tl.col = "black",
  tl.srt = 45
)

## deal with all those darn NAs

# Summary of key numeric variables
num_vars <- c(
  "income", "asvab_pct", "highest_parent_edu", "tv_hrs_wkend_1997",
  "odds_pregnant", "pct_drunk_1997", "family_routines", "home_risk_idx", "birth_year"
)

summary(new_data[, num_vars])

# Missing count per variable
colSums(is.na(new_data[, c(num_vars, "highest_degree", "school_type", "sex", "race_eth", "region_age12")]))


# A. Distribution of raw income vs. log(income)
ggplot(categories %>% filter(!is.na(income)), aes(x = income)) +
  geom_histogram(bins = 40, fill = "steelblue", color = "white") +
  labs(title = "Distribution of Income", x = "Income ($)", y = "Count") +
  theme_minimal()

ggplot(categories %>% filter(!is.na(income)), aes(x = log(income))) +
  geom_histogram(bins = 40, fill = "darkgreen", color = "white") +
  labs(title = "Distribution of log(Income)", x = "log(Income)", y = "Count") +
  theme_minimal()

# B. Numeric predictors vs. income (check linearity with smooth + lm line)
cont_long <- new_data %>%
  select(income, asvab_pct, highest_parent_edu, tv_hrs_wkend_1997,
         odds_pregnant, pct_drunk_1997, family_routines, home_risk_idx) %>%
  pivot_longer(-income, names_to = "variable", values_to = "value") %>%
  filter(!is.na(income), !is.na(value))

ggplot(cont_long, aes(x = value, y = income)) +
  geom_point(alpha = 0.08, size = 0.8) +
  geom_smooth(method = "lm", color = "red", se = FALSE) +
  facet_wrap(~ variable, scales = "free_x") +
  labs(title = "Numeric Predictors vs. Income", x = NULL, y = "Income ($)") +
  theme_minimal()

### Delete drunk and pregnant cuz they unfortunately do nothing
new_data <- new_data %>%
  select(-any_of(c(
    "pct_preg_1997",
    "pct_get_someone_preg_1997",
    "odds_pregnant",
    "pct_drunk_1997"
  )))

new_data <- new_data %>%
  select(-starts_with("SCH_TERM_"),
         -any_of(c("sch_1997", "sch_2000", "sch_2002", "sch_2004", "sch_2006",
                   "dad_edu", "mom_edu",
                   "highest_deg_2021", "highest_deg_2023",
                   "income_2021", "income_2023")))

# run a new regression leaving out a bunch of stuff
model2 <- lm(
  income ~ highest_degree + highest_parent_edu + asvab_pct +
    factor(school_type) + factor(sex) + factor(race_eth) +
    factor(region_age12) + birth_year,
  data = new_data,
  na.action = na.omit
)

summary(model2)
# Merge in num_kids, asvab_math, major_pre2010, and major_post2010
# Merge in num_kids, asvab_math, and ONE unified college_major (1997–2023)
extra <- read.csv("default.csv")

# 1. Total biological kids (-4 Valid Skip = 0 kids, not NA)
extra$num_kids <- ifelse(extra$Z9085400 == -4, 0, extra$Z9085400)
extra$num_kids[extra$num_kids %in% c(-1, -2, -3, -5)] <- NA

# 2. ASVAB Math Knowledge ability score (combine POS & NEG, 3 implied decimals)
pos <- ifelse(extra$R9706000 %in% c(-1, -2, -3, -4, -5), NA, extra$R9706000)
neg <- ifelse(extra$R9707200 %in% c(-1, -2, -3, -4, -5), NA, -extra$R9707200)
extra$asvab_math <- dplyr::coalesce(pos, neg) / 1000

# 3. Map pre-2010 pick list & 2010–2023 CIP codes to unified broad majors
map_pre2010 <- function(x) {
  dplyr::case_when(
    x %in% c(7, 11, 37)                               ~ "Business",
    x %in% c(22, 23, 27, 29, 30, 36)                  ~ "Health",
    x %in% c(9, 13, 42)                               ~ "Engineering_CS",
    x %in% c(1, 6, 21, 25, 48)                        ~ "Science_Math",
    x == 12                                           ~ "Education",
    x %in% c(2, 3, 5, 10, 15, 26, 31, 32, 40, 41, 43, 44) ~ "Social_Sciences",
    x %in% c(8, 14, 16, 17, 18, 24, 33)               ~ "Humanities_Arts",
    x %in% c(28, 46, 47)                              ~ "Law_Protective",
    x %in% c(4, 19, 39, 45)                           ~ "Trades_Applied",
    x %in% c(20, 38, 99)                              ~ "Other",
    TRUE                                              ~ NA_character_  # 0=undeclared, 999=uncodable, -1..-5=missing
  )
}

map_post2010 <- function(x) {
  dplyr::case_when(
    x == 52                                           ~ "Business",
    x %in% c(34, 51, 60, 61)                          ~ "Health",
    x %in% c(10, 11, 14, 15, 29)                      ~ "Engineering_CS",
    x %in% c(1, 3, 26, 27, 40, 41)                    ~ "Science_Math",
    x == 13                                           ~ "Education",
    x %in% c(5, 42, 44, 45)                           ~ "Social_Sciences",
    x %in% c(9, 16, 23, 24, 25, 38, 39, 50, 54)       ~ "Humanities_Arts",
    x %in% c(22, 43)                                  ~ "Law_Protective",
    x %in% c(4, 12, 19, 31, 46, 47, 48, 49)           ~ "Trades_Applied",
    x %in% c(28, 30, 35, 36, 53)                      ~ "Other",
    TRUE                                              ~ NA_character_  # 999=uncodable, -1..-5=missing
  )
}

non_major <- c("R0000100", "R9706000", "R9707200", "Z9085400", "num_kids", "asvab_math")
idx_2010  <- which(names(extra) == "T5479300")
pre_cols  <- setdiff(names(extra)[2:(idx_2010 - 1)], non_major)
post_cols <- setdiff(names(extra)[idx_2010:ncol(extra)], non_major)

pre_mapped  <- lapply(extra[pre_cols],  map_pre2010)
post_mapped <- lapply(extra[post_cols], map_post2010)

# Pick the most recent valid major (2023 -> 2010 -> 2009 -> 1997)
extra$college_major <- do.call(dplyr::coalesce, rev(c(pre_mapped, post_mapped)))

# 4. Merge onto new_data & save
new_data <- new_data %>%
  left_join(
    extra %>% select(id = R0000100, num_kids, asvab_math, college_major),
    by = "id"
  )

write.csv(new_data, "nsly97cleaned.csv", row.names = FALSE)

# Quick check
table(new_data$college_major, useNA = "ifany")


write.csv(new_data, "nsly97cleaned.csv", row.names = FALSE)
lasso_coefs
