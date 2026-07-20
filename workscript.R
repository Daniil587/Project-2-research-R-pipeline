##############################################################################################################
##                                                                                                          ##
##            PROJECT 2 "How student loan is associated with the probability of being employed?"            ##         
##                                                                                                          ##
##############################################################################################################


rm(list = ls())
setwd("C:/Users/danii/OneDrive/Документы/Даниил/Corvinus/Semester 4/Project 2/workfolder")


# Import data (NAV and DHK)
library(readr)
output_001_004_1_00_NISZ_DHK_2016001 <- read_delim("output_001_004_1.00_NISZ_DHK_2016001.csv", 
                                                   delim = ";", escape_double = FALSE, trim_ws = TRUE)
df_loan1 <- output_001_004_1_00_NISZ_DHK_2016001
rm(output_001_004_1_00_NISZ_DHK_2016001) 

output_005_004_1_00_NISZ_DHK_2016001 <- read_delim("output_005_004_1.00_NISZ_DHK_2016001.csv", 
                                                   delim = ";", escape_double = FALSE, trim_ws = TRUE)
df_loan2 <- output_005_004_1_00_NISZ_DHK_2016001
rm(output_005_004_1_00_NISZ_DHK_2016001)

output_001_001_1_00_NISZ_NAV_AAE_2017001_a_v1 <- read_delim("output_001_001_1.00_NISZ_NAV_AAE_2017001_a_v1.csv", 
                                                            delim = ";", escape_double = FALSE, trim_ws = TRUE)
df_NAVa <- output_001_001_1_00_NISZ_NAV_AAE_2017001_a_v1
rm(output_001_001_1_00_NISZ_NAV_AAE_2017001_a_v1)

output_001_001_1_00_NISZ_NAV_AAE_2017001_b_v1 <- read_delim("output_001_001_1.00_NISZ_NAV_AAE_2017001_b_v1.csv", 
                                                            delim = ";", escape_double = FALSE, trim_ws = TRUE)
df_NAVb <- output_001_001_1_00_NISZ_NAV_AAE_2017001_b_v1
rm(output_001_001_1_00_NISZ_NAV_AAE_2017001_b_v1)

output_001_001_1_00_NISZ_NAV_AAE_2017001_c_v1 <- read_delim("output_001_001_1.00_NISZ_NAV_AAE_2017001_c_v1.csv", 
                                                            delim = ";", escape_double = FALSE, trim_ws = TRUE)
df_NAVc <- output_001_001_1_00_NISZ_NAV_AAE_2017001_c_v1
rm(output_001_001_1_00_NISZ_NAV_AAE_2017001_c_v1)

df_NAV <- rbind(df_NAVa, df_NAVb, df_NAVc)
rm(df_NAVa, df_NAVb, df_NAVc)


# General info
cat("NAV dataset",
    "\nNumber of observations:", length(df_NAV$AZONOSITO),
    "\nUnique ID values:", length(unique(df_NAV$AZONOSITO)), 
    "\nMissing ID values:", sum(is.na(df_NAV$AZONOSITO)))

cat("Loan1 dataset",
    "\nNumber of observations:", length(df_loan1$AZONOSITO),
    "\nUnique ID values:", length(unique(df_loan1$AZONOSITO)), 
    "\nMissing ID values:", sum(is.na(df_loan1$AZONOSITO)))

cat("Loan1 dataset",
    "\nNumber of observations:", length(df_loan2$AZONOSITO),
    "\nUnique ID values:", length(unique(df_loan2$AZONOSITO)), 
    "\nMissing ID values:", sum(is.na(df_loan2$AZONOSITO)))


# Rename columns
library(dplyr)
df_loan1 <- df_loan1 %>% rename(n_contracts = Sorszam, date_conclusion = Szerzdatum, fin_closure = Penzlezok,
                                date_termination = Felmdatum, date_fin_closure = Penzlezdatum, amount = Hitelosszeg,
                                n_semesters = Hitelszem, monthly_loan = Havihitelosszeg, freq = Hitelfelvgyak,
                                interruption = Hitelfelvmegsz, n_early = Elotorlalk, amount_prepaid = Elotorlosszeg,
                                amount_paid_total = Kottorlosszeg, repayment_stage = Torlszakasz)

df_loan2 <- df_loan2 %>% rename(n_contracts = Sorszam, date_conclusion = Szerzdatum, fin_closure = Penzlezok,
                                date_termination = Felmdatum, date_fin_closure = Penzlezdatum, amount = Hitelosszeg,
                                n_semesters = Hitelszem, monthly_loan = Havihitelosszeg, freq = Hitelfelvgyak,
                                interruption = Hitelfelvmegsz, n_early = Elotorlalk, amount_prepaid = Elotorlosszeg,
                                amount_paid_total = Kottorlosszeg, repayment_stage = Torlszakasz)

df_NAV <- df_NAV %>% rename(enterprise_size = Vallalatmeret, declaration_start08 = Bevid08kezd, declaration_end08 = Bevid08veg,
                            income_taxbase08 = Jovedelem08, insuarance_start08 = Biztjogkezd, insuarance_end08 = Biztjogveg,
                            occupation = Feor1, job_start08 = Munkakorkezd1, job_end08 = Munkakorveg1, hours_week08 = MunkaOra2,
                            contractor_field08 = Tev, employment_place08 = Foglirsz08, income_st_pension08 = Jovedel08,
                            lm_contribution08 = Munkajarossz08,declaration_start58 = Bevid58kezd, 
                            declaration_end58 = Bevid58veg, residence58 = Foglirsz58,
                            income_st_pension58 = Jovedel58, lm_contribution58 = Munkajarossz58)


# Prepare loan data for merging
library(lubridate)
df_loan1$date_conclusion <- ymd_hms(gsub("\\.", "-", df_loan1$date_conclusion))
df_loan1_summary <- df_loan1 %>%
  group_by(AZONOSITO) %>%
  summarise(
    has_loan = 1,  # Everyone in this dataset has at least one loan
    total_amount = sum(amount, na.rm = TRUE),
    first_loan_date = min(date_conclusion),
    last_loan_date = max(date_conclusion),
  )

df_loan2$date_conclusion <- ymd_hms(gsub("\\.", "-", df_loan2$date_conclusion))
df_loan2_summary <- df_loan2 %>%
  group_by(AZONOSITO) %>%
  summarise(
    has_loan = 1,  # Everyone in this dataset has at least one loan
    total_amount = sum(amount, na.rm = TRUE),
    first_loan_date = min(date_conclusion),
    last_loan_date = max(date_conclusion),
  )


# Prepare NAV data for merging
df_NAV$declaration_start08 <- as.Date(as.character(df_NAV$declaration_start08), format = "%Y%m%d")
df_NAV$declaration_end08 <- as.Date(as.character(df_NAV$declaration_end08), format = "%Y%m%d")
df_NAV$declaration_start58 <- as.Date(as.character(df_NAV$declaration_start58), format = "%Y%m%d")
df_NAV$declaration_end58 <- as.Date(as.character(df_NAV$declaration_end58), format = "%Y%m%d")
df_NAV$job_start08 <- as.Date(as.character(df_NAV$job_start08), format = "%Y%m%d")
df_NAV$job_end08 <- as.Date(as.character(df_NAV$job_end08), format = "%Y%m%d")
df_employment <- df_NAV %>%
  group_by(AZONOSITO) %>%
  summarise(
    first_declaration_start08 = min(declaration_start08[income_taxbase08 > 0], na.rm = TRUE),
    first_job_start08 = min(job_start08[income_taxbase08 > 0], na.rm = TRUE),
    n_observations = n()
  )


# Add a loan type label
df_loan1_summary <- df_loan1_summary %>% mutate(type1 = 1)
df_loan2_summary <- df_loan2_summary %>% mutate(type1 = 0)


# Combine loan data
loan_all <- bind_rows(df_loan1_summary, df_loan2_summary)


# Merging NAV and loan data
merged_data <- df_employment %>%
  left_join(loan_all, by = "AZONOSITO") %>%
  mutate(
    has_loan = ifelse(is.na(has_loan), 0, has_loan)  # Fill NA with 0 for those without loans
  )
merged_data <- merged_data %>%
  filter(if_all(everything(), ~ !is.infinite(.)))


# Import higher education data
df_educ <- read_delim("output_NISZ_OH_DPR_FIR_4.csv", 
                                       delim = ";", escape_double = FALSE, trim_ws = TRUE)


# Extract the graduation dates
merged_df <- merged_data %>%
  left_join(select(df_educ, AZONOSITO, DPR_HKPZ_KIVIZSGA_DAT_12_13_1, DPR_HKPZ_KIVIZSGA_DAT_14_15_1), by = "AZONOSITO")

merged_df <- merged_df %>% rename(exam_compl_date_1 = DPR_HKPZ_KIVIZSGA_DAT_12_13_1, exam_compl_date_2 = DPR_HKPZ_KIVIZSGA_DAT_14_15_1)
merged_df$exam_compl_date_1 <- as.Date(as.character(merged_df$exam_compl_date_1), format = "%Y.%m.%d")
merged_df$exam_compl_date_2 <- as.Date(as.character(merged_df$exam_compl_date_2), format = "%Y.%m.%d")


# Merge graduation date columns 
merged_df <- merged_df %>%
  mutate(
    combined_date_grad = case_when(
      !is.na(exam_compl_date_1) & !is.na(exam_compl_date_2) ~ pmin(exam_compl_date_1, exam_compl_date_2, na.rm = TRUE),  # both exist, take earlier
      TRUE ~ coalesce(exam_compl_date_1, exam_compl_date_2)  # only one exists, or both are NA
    )
  )


# Extract the training start date
merged_df <- merged_df %>%
  left_join(select(df_educ, AZONOSITO, DPR_HJV_KEZDDAT_12_13_1, DPR_HJV_KEZDDAT_14_15_1), by = "AZONOSITO")

merged_df <- merged_df %>% rename(training_start_1 = DPR_HJV_KEZDDAT_12_13_1, training_start_2 = DPR_HJV_KEZDDAT_14_15_1)
merged_df$training_start_1 <- as.Date(as.character(merged_df$training_start_1), format = "%Y.%m.%d")
merged_df$training_start_2 <- as.Date(as.character(merged_df$training_start_2), format = "%Y.%m.%d")


# Merge the training start date columns
merged_df <- merged_df %>%
  mutate(
    combined_training_start = case_when(
      !is.na(training_start_1) & !is.na(training_start_2) ~ pmin(training_start_1, training_start_2, na.rm = TRUE),  # both exist, take earlier
      TRUE ~ coalesce(training_start_1, training_start_2)  # only one exists, or both are NA
    )
  )


# Remove unnecessary columns
merged_df <- merged_df %>% select(-training_start_1, -training_start_2, -exam_compl_date_1, -exam_compl_date_2)


# Filter out individuals who started to work before training
merged_df <- merged_df %>% filter(first_job_start08 >= combined_training_start)


# Extract control variables 
merged_df <- merged_df %>%
  left_join(select(df_educ, AZONOSITO, DPR_KPT_KCS_NEV_12_13_1, DPR_KPT_KCS_NEV_14_15_1, DPR_KPZE_KPZSZINT_12_13_1,
                   DPR_KPZE_KPZSZINT_14_15_1, DPR_IIN_NEV_JELENLEG_HATALYOS_12_13_1, DPR_IIN_NEV_JELENLEG_HATALYOS_14_15_1), by = "AZONOSITO")
merged_df <- merged_df %>%
  mutate(training_level = coalesce(DPR_KPZE_KPZSZINT_12_13_1, DPR_KPZE_KPZSZINT_14_15_1))
merged_df <- merged_df %>%
  mutate(training_field = coalesce(DPR_KPT_KCS_NEV_12_13_1, DPR_KPT_KCS_NEV_14_15_1))
merged_df <- merged_df %>%
  mutate(university = coalesce(DPR_IIN_NEV_JELENLEG_HATALYOS_12_13_1, DPR_IIN_NEV_JELENLEG_HATALYOS_14_15_1))


# Remove unnecessary columns
merged_df <- merged_df %>% select(-DPR_KPT_KCS_NEV_12_13_1, -DPR_KPT_KCS_NEV_14_15_1, -DPR_KPZE_KPZSZINT_12_13_1,
                                  -DPR_KPZE_KPZSZINT_14_15_1, -DPR_IIN_NEV_JELENLEG_HATALYOS_12_13_1, -DPR_IIN_NEV_JELENLEG_HATALYOS_14_15_1)


# Import personal data
df_personal <- read_delim("output_NISZ_OH_DPR_FIR_1.csv", 
                                       delim = ";", escape_double = FALSE, trim_ws = TRUE)


# Join personal data (age, gender, county)
merged_df <- merged_df %>%
  left_join(select(df_personal, AZONOSITO, DPR_HLG_NEM_ID, DPR_HLG_SZULDAT, DPR_HLG_SZUL_TLP_ID_KOZE_MEGYE_NEV), by = "AZONOSITO")

merged_df$DPR_HLG_NEM_ID <- ifelse(merged_df$DPR_HLG_NEM_ID == 239, 1,
                           ifelse(merged_df$DPR_HLG_NEM_ID == 238, 0, NA))

merged_df <- merged_df %>% rename(female = DPR_HLG_NEM_ID, birth_date = DPR_HLG_SZULDAT, county = DPR_HLG_SZUL_TLP_ID_KOZE_MEGYE_NEV)
merged_df$birth_date <- as.Date(as.character(merged_df$birth_date), format = "%Y.%m.%d")

merged_df <- merged_df %>%
  mutate(age_at_graduation = as.integer(floor(time_length(interval(birth_date, combined_date_grad), "years"))))


# Calculate time needed for employment and the outcome variable
merged_df <- merged_df %>%
  mutate(time_to_employment = as.integer(floor(time_length(interval(combined_date_grad, first_job_start08), "days"))))

merged_df$employed_at_2_years <- ifelse(merged_df$time_to_employment <= 730, 1, 0)
merged_df$employed_at_1_year <- ifelse(merged_df$time_to_employment <= 365, 1, 0)


# Convert factor variables to appropriate type
merged_df <- merged_df %>%
  mutate(across(where(is.character), as.factor))


# Remove unnecessary data from memory
rm(df_educ, df_employment, df_loan1, df_loan2, df_loan1_summary, df_loan2_summary, df_NAV,
   df_personal, merged_data)


# Logit model
library(marginaleffects)
  
logit_model_2 <- glm(employed_at_2_years ~ has_loan + female + age_at_graduation + 
               training_level + training_field + university + county,
             data = merged_df,
             family = binomial())

avg_effects_2 <- avg_slopes(logit_model_2, variables = c("has_loan", "female", "age_at_graduation"))
avg_effects_2


# PSM
library(MatchIt)
library(cobalt)


# Drop missing values 
df_nomiss <- merged_df[complete.cases(merged_df[, c("has_loan", "female", "age_at_graduation", 
                                                    "training_level", "training_field", 
                                                    "university", "county")]), ]


# Doing an exact match
exact_match <- matchit(has_loan ~ female + age_at_graduation + training_level + 
                         training_field + university + county,
                       exact = ~ female + age_at_graduation + training_level + 
                         training_field + university + county,
                       data = df_nomiss)
exact_match


# Doing a propensity score match
ps_match <- matchit(has_loan ~ female + age_at_graduation + training_level + 
                      training_field + university + county, data = df_nomiss)
ps_match


# Store the matched data
matched_df <- match.data(ps_match)
matched_df_exact <- match.data(exact_match)


# Run a linear model on the matched data
linear_model_2 <- lm(employed_at_2_years ~ has_loan + female + age_at_graduation + 
                       training_level + training_field + university + county,
                   data = matched_df)
summary(linear_model_2)

linear_model_exact_2 <- lm(employed_at_2_years ~ has_loan + female + age_at_graduation + 
                             training_level + training_field + university + county,
                   data = matched_df_exact)
summary(linear_model_exact_2)


# Repeat the analysis for employment within 1 year after graduation
# Logit model
logit_model_1 <- glm(employed_at_1_year ~ has_loan + female + age_at_graduation + 
                     training_level + training_field + university + county,
                   data = merged_df,
                   family = binomial())

avg_effects_1 <- avg_slopes(logit_model_1, variables = c("has_loan", "female", "age_at_graduation"))
avg_effects_1


# Run a linear model on the matched data
linear_model_1 <- lm(employed_at_1_year ~ has_loan + female + age_at_graduation + 
                       training_level + training_field + university + county,
                      data = matched_df)
summary(linear_model_1)

linear_model_exact_1 <- lm(employed_at_1_year ~ has_loan + female + age_at_graduation + 
                             training_level + training_field + university + county,
                           data = matched_df_exact)
summary(linear_model_exact_1)


##############################################################################################################
##                                                                                                          ##
##                                          Stuff for the paper                                             ##         
##                                                                                                          ##
##############################################################################################################

# LPMs 
library(fixest)

model1 <- feols(employed_at_2_years ~ has_loan, data = merged_df, vcov="hetero")
model2 <- feols(employed_at_2_years ~ has_loan + female + age_at_graduation, data = merged_df,
                vcov="hetero")
model3 <- feols(employed_at_2_years ~ has_loan + female + age_at_graduation + training_level + 
                  training_field, data = merged_df, vcov="hetero")
model4 <- feols(employed_at_2_years ~ has_loan + female + age_at_graduation + training_level + 
                  training_field + university + county, data = merged_df, vcov="hetero")

model1 <- feglm(employed_at_2_years ~ has_loan,
                data = merged_df,
                family = binomial(link = "logit"), vcov = "hetero")
model2 <- feglm(employed_at_2_years ~ has_loan + female + age_at_graduation,
                data = merged_df,
                family = binomial(link = "logit"), vcov = "hetero")
model3 <- feglm(employed_at_2_years ~ has_loan + female + age_at_graduation + 
                  training_level + training_field,
                data = merged_df,
                family = binomial(link = "logit"), vcov = "hetero")
model4 <- feglm(employed_at_2_years ~ has_loan + female + age_at_graduation + 
                  training_level + training_field + university + county,
                data = merged_df,
                family = binomial(link = "logit"), vcov = "hetero")

library(modelsummary)
etable(model1, model2, model3, model4,
       drop = c("county", "university", "training_field", "training_level"),
       digits = "r3",
       digits.stats = "r3",
       fitstat = ~ aic + bic + r2 + ar2,
       notes = "Model 3 controls for education (training level and field), Model 4 for education,
       University and county",
       view = TRUE)

# Logit model
library(marginaleffects)

logit_model_2 <- feglm(employed_at_2_years ~ has_loan + female + age_at_graduation + 
                       training_level + training_field + university + county,
                     data = merged_df,
                     family = binomial(link = "logit"), vcov = "hetero")

avg_effects_2 <- avg_slopes(logit_model_2, variables = c("has_loan", "female", "age_at_graduation"))
avg_effects_2

modelsummary(list('LPM' = model4, 
                  'logit coeffs' = logit_model_2,
                  'logit marginals' = avg_effects_2),
             coef_omit = 'country|Intercept', 
             gof_omit = 'Within|AIC|BIC|Log.Lik|Std.Errors|R2',
             stars=c('*' = .05, '**' = .01, "***" = .001))


# R2 for all models:
R2_manually <- function(x){
  y <- x$fitted.values + x$residuals
  ssr <- sum(x$residual^2, na.rm = TRUE)
  sst <- sum((y - mean(y, na.rm = TRUE))^2, na.rm = TRUE)
  
  r_sq <- 1 - ssr / sst
  return(r_sq)
}

## save this manual R^2 instead of modr2
fitstat_register('modr2', R2_manually, 'R2')


## log-likelihood
logloss_manually <- function(x){
  valid_values <- !is.na(x$fitted.values) & 
    x$fitted.values < 1 &
    x$fitted.values > 0
  
  y <- x$fitted.values[valid_values] + x$residuals[valid_values]
  nobs <- sum(valid_values)
  
  lp  <- log(x$fitted.values[valid_values])
  lnp <- log(1 - x$fitted.values[valid_values ])
  
  log_loss <-  - 1 / nobs * sum(y * lp + (1 - y) * lnp)
  return(log_loss)
}

fitstat_register('logloss', logloss_manually, 'Log-loss')

## BRIER
##
# Task:
# define the `brier` score, which is the mean of squared residuals
brier_manually <- function(x){
  brier <- mean(x$residual^2, na.rm = TRUE)
  return(brier)
}

fitstat_register('brier', brier_manually, 'Brier score')

# Model performance comparison
etable(model4, logit_model_2,
       keep = 'has_loan',
       digits = 'r3', digits.stats = 'r3',
       fitstat = ~ modr2 + brier + logloss, view = TRUE)

####################
## PREDICTIONS
####################
vars_used <- all.vars(formula(model4))
clean_df <- merged_df[complete.cases(merged_df[, vars_used]), ]

# Save predictions
clean_df$pred_lpm <- predict(model4, newdata = clean_df)

# predicted probabilities
clean_df$pred_logit <- predict(logit_model_2, type='response', newdata = clean_df)

library(ggplot2)
ggplot(data = clean_df) +
  geom_point(aes(x=pred_lpm, y=pred_logit, color='Logit'), size=1) +
  geom_line(aes(x=pred_lpm, y=pred_lpm,
                color='45 degree line (LPM)'), size=1) +
  labs(x = 'Predicted probability of getting employed within 2 years or during studies (LPM)', y='Predicted probability', size=18)+
  scale_y_continuous(expand = c(0.00, 0.0), limits = c(0.5, 1), breaks = seq(0.5, 1, 0.05)) +
  scale_x_continuous(expand = c(0.00, 0.0), limits = c(0.75, 1), breaks = seq(0.75, 1, 0.05)) +
  scale_color_manual(name = '', values=c('blue','red')) +
  theme_bw()+
  theme(legend.position=c(0.55,0.08),
        legend.direction = 'horizontal',
        legend.text = element_text(size = 14))

# Step 1: Binning – use equal-sized bins by number of observations
num_bins <- 10

binned_data_logit <- clean_df %>%
  mutate(prob_bin = cut_number(pred_logit, n = num_bins)) %>%
  group_by(prob_bin) %>%
  summarise(mean_prob = mean(pred_logit),
            mean_actual = mean(employed_at_2_years),
            n = n())

binned_data_lpm <- clean_df %>%
  mutate(prob_bin = cut_number(pred_lpm, n = num_bins)) %>%
  group_by(prob_bin) %>%
  summarise(mean_prob_lpm = mean(pred_lpm),
            mean_actual_lpm = mean(employed_at_2_years),
            n = n())

# Merge for joint plotting
binned_data <- full_join(binned_data_logit, binned_data_lpm, by = "prob_bin")

# Step 2: Plot
ggplot(data = binned_data) +
  geom_point(aes(x = mean_prob, y = mean_actual, color = "Logit"), size = 1.5, alpha = 0.8) +
  geom_line(aes(x = mean_prob, y = mean_actual, color = "Logit"), size = 1) +
  geom_point(aes(x = mean_prob_lpm, y = mean_actual_lpm, color = "LPM"), size = 1.5, alpha = 0.8) +
  geom_line(aes(x = mean_prob_lpm, y = mean_actual_lpm, color = "LPM"), size = 1) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "black") +
  scale_color_manual(name = "Model", values = c("Logit" = "blue", "LPM" = "red")) +
  labs(
    x = "Predicted event probability",
    y = "Observed employment rate"
  ) +
  coord_cartesian(xlim = c(0.75, 1), ylim = c(0.75, 1)) +
  scale_x_continuous(breaks = seq(0.75, 1, by = 0.05)) +
  scale_y_continuous(breaks = seq(0.75, 1, by = 0.05)) +
  theme_bw(base_size = 12) +
  theme(
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  )


###########MATCHING#################
model1 <- feols(employed_at_2_years ~ has_loan, data = matched_df_exact, vcov="hetero")
model2 <- feols(employed_at_2_years ~ has_loan + female + age_at_graduation, data = matched_df_exact,
                vcov="hetero")
model3 <- feols(employed_at_2_years ~ has_loan + female + age_at_graduation + training_level + 
                  training_field, data = matched_df_exact, vcov="hetero")
model4 <- feols(employed_at_2_years ~ has_loan + female + age_at_graduation + training_level + 
                  training_field + university + county, data = matched_df_exact, vcov="hetero")

library(modelsummary)
etable(model1, model2, model3, model4,
       drop = c("county", "university", "training_field", "training_level"),
       digits = "r3",
       digits.stats = "r3",
       fitstat = ~ aic + bic + r2 + ar2,
       notes = "Model 3 controls for education (training level and field), Model 4 for education,
       University and county",
       view = TRUE)

# Logit model
library(marginaleffects)

logit_model_2 <- feglm(employed_at_2_years ~ has_loan + female + age_at_graduation + 
                         training_level + training_field + university + county,
                       data = matched_df_exact,
                       family = binomial(link = "logit"), vcov = "hetero")

avg_effects_2 <- avg_slopes(logit_model_2, variables = c("has_loan", "female", "age_at_graduation"))
avg_effects_2

modelsummary(list('LPM' = model4, 
                  'logit coeffs' = logit_model_2,
                  'logit marginals' = avg_effects_2),
             coef_omit = 'country|Intercept', 
             gof_omit = 'Within|AIC|BIC|Log.Lik|Std.Errors|R2',
             stars=c('*' = .05, '**' = .01, "***" = .001))

# R2 for all models:
R2_manually <- function(x){
  y <- x$fitted.values + x$residuals
  ssr <- sum(x$residual^2, na.rm = TRUE)
  sst <- sum((y - mean(y, na.rm = TRUE))^2, na.rm = TRUE)
  
  r_sq <- 1 - ssr / sst
  return(r_sq)
}

## save this manual R^2 instead of modr2
fitstat_register('modr2', R2_manually, 'R2')


## log-likelihood
logloss_manually <- function(x){
  valid_values <- !is.na(x$fitted.values) & 
    x$fitted.values < 1 &
    x$fitted.values > 0
  
  y <- x$fitted.values[valid_values] + x$residuals[valid_values]
  nobs <- sum(valid_values)
  
  lp  <- log(x$fitted.values[valid_values])
  lnp <- log(1 - x$fitted.values[valid_values ])
  
  log_loss <-  - 1 / nobs * sum(y * lp + (1 - y) * lnp)
  return(log_loss)
}

fitstat_register('logloss', logloss_manually, 'Log-loss')

## BRIER
##
# Task:
# define the `brier` score, which is the mean of squared residuals
brier_manually <- function(x){
  brier <- mean(x$residual^2, na.rm = TRUE)
  return(brier)
}

fitstat_register('brier', brier_manually, 'Brier score')

# Model performance comparison
etable(model4, logit_model_2,
       keep = 'has_loan',
       digits = 'r3', digits.stats = 'r3',
       fitstat = ~ modr2 + brier + logloss, view = TRUE)

ggplot(clean_df) +
  geom_density(aes(pred_lpm), fill = "red", alpha = 0.4) +
  geom_density(aes(pred_logit), fill = "blue", alpha = 0.4) +
  labs(x = "Predicted Probability", y = "Density") +
  theme_minimal()


ggplot(data = clean_df, aes(x = age_at_graduation)) +
  geom_histogram(binwidth = 1, fill = "steelblue", color = "white", alpha = 0.8) +
  labs(
    title = "Age at graduation distribution",
    x = "Age at Graduation",
    y = "Number of Students"
  ) +
  theme_minimal(base_size = 14)


ggplot(clean_df, aes(x = training_level)) +
  geom_bar(fill = "steelblue") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(x= "Training level", y = "Count") 
  

ggplot(clean_df, aes(x = training_field)) +
  geom_bar(fill = "steelblue") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(x = "Training field", y = "Count")

ggplot(clean_df, aes(x = county)) +
  geom_bar(fill = "steelblue") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "Category Distribution", x = "Female", y = "Count")

tab <- table(clean_df$county, clean_df$female)
colnames(tab) <- c("Male", "Female")
library(viridis)

heatmap(tab,
        Rowv = NA, Colv = NA, scale = "none",
        col = viridis(100),  # or viridis(256)
        cexRow = 1.2, cexCol = 1.2,
        main = "Heatmap with Viridis Palette")

custom_palette <- colorRampPalette(c("lightblue", "blue", "red"))

heatmap(tab,
        Rowv = NA, Colv = NA, scale = "none",
        col = custom_palette(100),
        cexRow = 1.2, cexCol = 1.2,
        main = "Cross-tabulation heatmap: genders and county")

library(RColorBrewer)

heatmap(tab,
        Rowv = NA, Colv = NA, scale = "none",
        col = brewer.pal(9, "YlOrRd"),  # Or try "Blues", "Reds", etc.
        cexRow = 1.2, cexCol = 1.2,
        main = "Heatmap with Brewer Colors")

library(cobalt)

# 1. Get the balance object from your matchit object
bal <- bal.tab(exact_match, un = TRUE)

# 2. Extract the balance data frame
bal_df <- bal$Balance

# 3. Identify top 10 most imbalanced variables (before matching)
top_vars <- rownames(bal_df[order(-abs(bal_df$Diff.Un)), ])[1:10]

# 4. Subset the balance object manually
bal$Balance <- bal$Balance[top_vars, ]

# 5. Now pass the modified bal.tab object to love.plot
love.plot(bal,
          stats = "mean.diffs",
          abs = FALSE,
          var.order = "unadjusted")

love.plot(exact_match)




