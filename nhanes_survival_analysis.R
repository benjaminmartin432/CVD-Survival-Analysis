#Load in required packages
requiredPackages = c("nhanesA", "tidyverse", "survival", "survminer", "broom",     
                     "gtsummary", "knitr", "scales", 'survey', 'srvyr')
for (p in requiredPackages){
  if(!require(p,character.only = TRUE)) install.packages(p)
  library(p, character.only = TRUE)}

#Load in required data from NHANES 2013-14 cycle
#Each component should take ~1 minute to download on first run, subsequent runs use R's cache and should not take as long
demo <- nhanes("DEMO_H") #demographic data
bmx  <- nhanes("BMX_H") #body measurements
bpx  <- nhanes("BPX_H") #blood pressure
tchol_raw <- nhanes("TCHOL_H") #cholesterol | named differently here to avoid naming conflict later
mcq  <- nhanes("MCQ_H") #medical conditions (e.g. Coronary Heart Disease, angina, heart attacks)
diq  <- nhanes("DIQ_H") #diabetes
smq  <- nhanes("SMQ_H") #smoking


#merge datasets 
#note, documentation lists these variables as lower case i.e. MCQ160c and not MCQ160C, but are only accessible as their upper case forms in this syntax
#SEQN is the unique ID linking participants across NHANES datasets, here we use left_join to merge datasets and retain all participants. Those missing a component get NA instead of being dropped from the final dataframe

df <- demo |>
  select(SEQN,
         age = RIDAGEYR, 
         sex = RIAGENDR, 
         race_eth = RIDRETH3) |>
  
  left_join(bmx |> select(SEQN, bmi = BMXBMI), by = 'SEQN') |>
  
  left_join(bpx |> mutate(sbp = rowMeans(across(c(BPXSY1, BPXSY2, BPXSY3,
                                                  BPXSY4)), na.rm = TRUE)) |>
              select(SEQN,sbp), by = 'SEQN') |>
  
  left_join(tchol_raw |> select(SEQN, tchol = LBXTC), by = "SEQN") |>
  
  left_join(mcq |> select(SEQN,
                          chd_ever = MCQ160C,
                          chd_age = MCQ180C, 
                          angina = MCQ160D,
                          angina_age = MCQ180D,
                          mi_ever = MCQ160E,
                          mi_age = MCQ180E), by = 'SEQN') |>
  
  left_join(diq |> select(SEQN, diabetes = DIQ010), by = 'SEQN') |>
  
  left_join(smq |> select(SEQN, smoke100 = SMQ020), by = 'SEQN')


#recode variables
#Factors have levels set explicitly, continuous variables are separated into categories
df <- df |>
  mutate(
    sex = factor(sex, levels = c('Male', 'Female')),
    
    race_eth = factor(race_eth, levels =
                        c('Mexican American', 'Other Hispanic', 
                          'Non-Hispanic White', 'Non-Hispanic Black', 
                          'Non-Hispanic Asian', 
                          'Other Race - Including Multi-Racial')),
    #Any cardiovascular event, heart attack, coronary heart disease or angina
    cvd_event = case_when( chd_ever == 'Yes' | angina =='Yes' | mi_ever == 'Yes' ~ 1,    
                           chd_ever == 'No' & angina == 'No' & mi_ever == 'No' ~ 0,
                           TRUE ~ NA_real_), 
    
    #Either current age or age at diagnosis
    chd_age = if_else(as.numeric(chd_age) >= 99999, NA_real_, as.numeric(chd_age)),
    
    time_years = case_when(
      cvd_event == 1 & !is.na(chd_age) ~ pmax(as.numeric(chd_age), 1),
      cvd_event == 0 ~ as.numeric(age),
      TRUE ~ NA_real_),
    
    #WHO definition using BMI
    bmi_cat = cut(bmi, breaks = c(0, 18.5, 25, 30, Inf),
                  labels = c('Underweight', 'Normal', 'Overweight', 'Obese'),
                  right = FALSE, ordered_result = FALSE) |> relevel(ref = 'Normal'),
    #Binary categories BMI for RMST analysis
    bmi_excess = factor(case_when(
      bmi_cat %in% c('Normal', 'Underweight') ~ 'Normal/Underweight',
      bmi_cat %in% c('Overweight', 'Obese') ~ 'Overweight/Obese',
      TRUE ~ NA_character_),
      levels = c('Normal/Underweight', 'Overweight/Obese')),
    bmi_obese = factor(case_when(
      bmi_cat %in% c('Underweight', 'Normal', 'Overweight') ~ 'Not Obese',
      bmi_cat %in% c('Obese') ~ 'Obese',
      TRUE ~ NA_character_),
      levels = c('Not Obese', 'Obese')
    ),
    #Hypertension defined as measured at systolic bp >= 140 mmHg
    hypertension = factor(ifelse(sbp >= 140, "Hypertensive", 'Normotensive'),
                          levels = c('Normotensive', 'Hypertensive')),
    #High cholesterol defined as >= 200 mg/dL
    high_chol = factor(ifelse(tchol >= 200, 'High (>=200)', 'Normal (<200)'),
                       levels = c('Normal (<200)', 'High (>=200)')),
    
    diabetes = factor(diabetes, levels = c('No', 'Borderline', 'Yes')),
    
    smoker = factor(case_when(smoke100 == 'Yes' ~ 'Ever',
                              smoke100 == 'No' ~ 'Never',
                              TRUE ~ NA_character_),
                    levels = c('Never', 'Ever'))
    )

#Make the analysis dataframe, people >= 20 years old with full outcome and time data
df_analysis <- df |> 
  filter( age >= 20, !is.na(cvd_event), !is.na(time_years), time_years > 0)
cat("Analytic sample size:", nrow(df_analysis), "participants\n")
cat("CVD events:", sum(df_analysis$cvd_event, na.rm = T), '\n')
cat('Event rate:', round(mean(df_analysis$cvd_event, na.rm = T) * 100, 1), "%\n")

#Table with characteristics of sample
df_analysis |> 
  mutate(cvd_event = factor(cvd_event, labels = c('No CVD', 'CVD'))) |>
  select(cvd_event, age, sex, race_eth, bmi, sbp, tchol, diabetes, smoker) |>
  tbl_summary(by = cvd_event, statistic = list(all_continuous() ~ "{mean} ({sd})",
                                               all_categorical() ~ "{n} ({p}%)"),
              label = list(
                age ~ 'Age (years)',
                sex ~ 'Sex',
                race_eth ~ 'Race / ethnicity',
                bmi ~ "BMI (kg/m^2)",
                sbp ~ 'Systolic BP (mmHg)',
                tchol ~ "Total cholesterol (mg/dL)",
                diabetes ~ "Diabetes",
                smoker ~ 'Ever smoker'
              ),
              missing = 'no'
              ) |>
  add_p() |> add_overall() |> bold_labels() |>
  modify_caption("**Table 1.** Baseline characteristics by CVD status, NHANES 2013-2014")


#Kaplan-Meier survival curve
#Surv(time, event) are the key survival objects in this analysis where time is either the participants age at diagnosis or age at time of survey, and event is a binary outcome for whether or not they have been diagnosed
#survfit estimates the survival function non-parametrically
surv_obj <- Surv(time = df_analysis$time_years, event = df_analysis$cvd_event)

#ggsurvplot produces a warning: Ignoring unknown labels for legend.title, this is a cosmetic error with no impact on the output
km_diabetes <- survfit(surv_obj ~ diabetes, data = df_analysis)
ggsurvplot(km_diabetes, data = df_analysis,
           pval = TRUE,
           pval.coord = c(21, 0.1),
           conf.int = T,
           risk.table = T,
           legend.title = 'Diabetes',
           legend.labs = levels(df_analysis$diabetes),
           xlim = c(20, NA),
           xlab = 'Age (years)',
           ylab = 'CVD-free survival probability',
           title = 'KM Curves: CVD-Free Survival by Diabetes Status',
           palette = c('#2E86AB', '#E84855', '#3BB273'),
           ggtheme = theme_bw())

km_bmi <- survfit(surv_obj ~ bmi_cat, data = df_analysis)
ggsurvplot(km_bmi, data = df_analysis,
           pval = T,
           pval.coord = c(21, 0.1),
           conf.int = F,
           risk.table = T,
           legend.title = 'BMI Category',
           legend.labs = levels(df_analysis$bmi_cat),
           xlim = c(20, NA),
           xlab = 'Age (years)',
           ylab = 'CVD-free survival probability',
           title = 'KM Curves: CVD-Free Survival by BMI Category',
           palette = c('#264653', '#2A9D8F', '#E9C64A','#E76F51'),
           ggtheme = theme_bw())

km_smoke <- survfit(surv_obj ~ smoker, data = df_analysis)
ggsurvplot(km_smoke, data = df_analysis, 
           pval = T,
           pval.coord = c(21, 0.1),
           conf.int = T,
           risk.table = T,
           legend.title = 'Smoking',
           legend.labs = levels(df_analysis$smoker),
           xlim = c(20, NA),
           xlab = 'Age (years)',
           ylab = 'CVD-free survival probability',
           title = 'KM Curves: CVD-Free Survival by Smoking Status',
           palette = c('#6A0572', '#AB83A1'),
           ggtheme = theme_bw())

km_hypertension <- survfit(surv_obj ~ hypertension, data = df_analysis)
ggsurvplot(km_hypertension, data = df_analysis, 
           pval = T,
           pval.coord = c(21, 0.1),
           conf.int = T,
           risk.table = T,
           legend.title = 'Blood pressure',
           legend.labs = levels(df_analysis$hypertension),
           xlim = c(20, NA),
           xlab = 'Age (years)',
           ylab = 'CVD-free survival probability',
           title = 'KM Curves: CVD-Free Survival by Hypertension Status',
           palette = c('#1B998B', '#E84855'),
           ggtheme = theme_bw())

km_chol <- survfit(surv_obj ~ high_chol, data = df_analysis)
ggsurvplot(km_chol, data = df_analysis, 
           pval = T,
           pval.coord = c(21, 0.1),
           conf.int = T,
           risk.table = T,
           legend.title = 'Cholesterol',
           legend.labs = levels(df_analysis$high_chol),
           xlim = c(20, NA),
           xlab = 'Age (years)',
           ylab = 'CVD-free survival probability',
           title = 'KM Curves: CVD-Free Survival by Cholesterol status',
           palette = c('#F4A261', '#264653'),
           ggtheme = theme_bw())

km_sex <- survfit(surv_obj ~ sex, data = df_analysis)
ggsurvplot(km_sex, data = df_analysis, 
           pval = T,
           pval.coord = c(21, 0.1),
           conf.int = T,
           risk.table = T,
           legend.title = 'Sex',
           legend.labs = levels(df_analysis$sex),
           xlim = c(20, NA),
           xlab = 'Age (years)',
           ylab = 'CVD-free survival probability',
           title = 'KM Curves: CVD-Free Survival by Sex',
           palette = c('#3A86FF', '#FF006E'),
           ggtheme = theme_bw())


#Cox proportional hazards regression
#Cox models estimate hazard ratios for each exposure
#HR > 1 indicates a higher hazard (shorter survival) vs the reference group
#We're fitting separate models here for each individual exposure and then stacking the results into the one dataframe
exposures <- c('bmi_cat', 'hypertension', 'high_chol', 'diabetes', 'smoker')
unadjusted_results <- map_dfr(exposures, function(var) {
  formula <- as.formula(paste('surv_obj ~', var))
  fit <- coxph(formula, data = df_analysis)
  tidy(fit, exponentiate = T, conf.int = T) |> mutate(exposure = var)})
unadjusted_results |> select(exposure, term, estimate, conf.low, conf.high, p.value) |>
  mutate(
    term = str_remove(term, exposure),
    across(c(estimate, conf.low, conf.high), ~ round(.x, 2)),
         p.value = ifelse(p.value < 0.001, "<0.001", round(p.value, 3))) |>
  knitr::kable(
    col.names = c('Exposure', 'Level', 'HR', '95% CI low', '95% CI high', 'p-value'),
    caption = '**Table 2.** Unadjusted hazard ratios for CVD from univariable Cox models'
  )

#Here all exposures are entered simultaneously and age and sex are included as potential confounders
adjusted_results <- coxph(surv_obj ~ bmi_cat + hypertension + diabetes + high_chol + smoker + age + sex, data = df_analysis)
summary(adjusted_results)

tidy(adjusted_results, exponentiate = T, conf.int = T) |> 
  mutate(
    across(c(estimate, conf.low, conf.high), ~ round(.x, 2)),
         p.value = ifelse(p.value < 0.001, "<0.001", round(p.value, 3))) |>
  knitr::kable(
    col.names = c("Term", "HR", "SE", "Statistic", "p-value", "95% CI low", "95% CI high"),
    caption = "**Table 3**. Adjusted hazard ratios from multivariable Cox model.")

#Forest plot of adjusted Hazard Rates
#Recode renames labels to be more human readable
#Plots are produced on a log10 scale, equal distances represent multiplicative changes 
#Age and sex are not the exposures of interest here and are excluded from this plot
forest_data <- tidy(adjusted_results, exponentiate = T, conf.int = T) |>
  filter(!term %in% c('age', 'sexFemale')) |>
  mutate(
    term = recode(term,
                  'bmi_catUnderweight' = 'BMI: Underweight vs Normal',
                  #'bmi_catNormal' = 'BMI: Normal (reference)',
                  'bmi_catOverweight' = 'BMI: Overweight vs Normal',
                  'bmi_catObese' = 'BMI: Obese vs Normal',
                  'hypertensionHypertensive' = 'BP: Hypertensive vs Normotensive',
                  #'hypertensionNormotensive' = 'BP: Normotensive (reference)',
                  'high_cholHigh (>=200)' = 'Cholesterol: High vs Normal',
                  #'high_cholNormal (<200)' = 'Cholesterol: Normal (reference)',
                  'diabetesNo' = 'Diabetes: No (reference)',
                  'diabetesBorderline' = 'Diabetes: Borderline vs No',
                  'diabetesYes' = 'Diabetes: Yes vs No',
                  #'smokerNever' = 'Smoking: Never (reference)',
                  'smokerEver' = 'Smoking: Ever vs Never'),
    significant = p.value < 0.05)

ggplot(forest_data, aes(x = estimate, y = reorder(term, estimate), colour = significant)) +
  geom_vline(xintercept = 1, linetype = 'dashed', colour = 'grey50') +
  geom_errorbar(aes(xmin = conf.low, xmax = conf.high), width = 0.2, orientation = 'y') + 
  geom_point(size = 3) +
  scale_colour_manual(values = c("FALSE" = 'grey60', 'TRUE' = '#E84855'),
                      labels = c('p >= 0.05', 'p < 0.05'),
                      name = 'Significance') +
  scale_x_log10() +
  labs(x = 'Hazard Ratio (log scale)', y = NULL, title = 'Adjusted Hazard Ratios for CVD',
       subtitle = 'Multivariate Cox model, adjusted for age and sex') +
  theme_bw(base_size=12) +
  theme(legend.position = 'bottom')

#Testing Cox model assumptions i.e. are HRs constant over time (proportional)?
#If p > 0.05 the assumption holds for the covariate, otherwise may need some stratification or time-interaction term
#The plots should look smooth and flat if assumptions hold
ph_test <- cox.zph(adjusted_results)
print(ph_test)

n_terms <- nrow(ph_test$table) -1L
ncols <- 3L
n_rows <- ceiling(n_terms / ncols)
par(mfrow = c(n_rows, ncols))
for (i in seq_len(n_terms)){
  plot(ph_test, var = i)
}
par(mfrow = c(1,1))
###DIABETES AND SEX VIOLATE THESE ASSUMPTIONS AND NEED STRATIFYING###
cox_stratified <- coxph(
  surv_obj ~ bmi_cat + hypertension + high_chol + smoker + age + strata(diabetes) + strata(sex),
  data = df_analysis
)
summary(cox_stratified)
tidy(cox_stratified, exponentiate = TRUE, conf.int = TRUE) |>
  mutate(
    across(c(estimate, conf.low, conf.high), ~ round(.x, 2)),
    p.value = ifelse(p.value < 0.001, "<0.001", round(p.value, 3))) |>
  knitr::kable(
    col.names = c('Term', 'HR', 'SE', 'Statistic', 'p-value', '95% CI low', '95% CI high'),
    caption = paste0('**Table 3b** Adjusted HRs from stratified Cox model ',
                     '(diabetes and sex as strata), NHANES 2013-14. ',
                     'HRs for stratified variables are not estimable.')
  )

ph_test_stratified <- cox.zph(cox_stratified)
print(ph_test_stratified)
n_terms <- nrow(ph_test_stratified$table) -1L
ncols <- 3L
n_rows <- ceiling(n_terms / ncols)
par(mfrow = c(n_rows, ncols))
for (i in seq_len(n_terms)){
  plot(ph_test_stratified, var = i)
}
par(mfrow = c(1,1))

forest_stratified <- tidy(cox_stratified, exponentiate = TRUE, conf.int = TRUE) |>
  filter(!term %in% c('age')) |>
  mutate(
    term = recode(term,
                  'bmi_catUnderweight' = 'BMI: Underweight vs Normal',
                  #'bmi_catNormal' = 'BMI: Normal (reference)',
                  'bmi_catOverweight' = 'BMI: Overweight vs Normal',
                  'bmi_catObese' = 'BMI: Obese vs Normal',
                  'hypertensionHypertensive' = 'BP: Hypertensive vs Normotensive',
                  #'hypertensionNormotensive' = 'BP: Normotensive (reference)',
                  'high_cholHigh (>=200)' = 'Cholesterol: High vs Normal',
                  #'high_cholNormal (<200)' = 'Cholesterol: Normal (reference)',
                  #'smokerNever' = 'Smoking: Never (reference)',
                  'smokerEver' = 'Smoking: Ever vs Never'),
    significant = p.value < 0.05)

ggplot(forest_stratified, aes(x = estimate, y = reorder(term, estimate), colour = significant)) +
  geom_vline(xintercept = 1, linetype = 'dashed', colour = 'grey50') +
  geom_errorbar(aes(xmin = conf.low, xmax = conf.high), width = 0.2, orientation = 'y') + 
  geom_point(size = 3) +
  scale_colour_manual(values = c("FALSE" = 'grey60', 'TRUE' = '#E84855'),
                      labels = c('p >= 0.05', 'p < 0.05'),
                      name = 'Significance') +
  scale_x_log10() +
  labs(x = 'Hazard Ratio (log scale)', y = NULL, title = 'Adjusted HRs - Stratified Cox Model',
       subtitle = 'Statified on diabetes and sex ; age included as continuous covariate') +
  theme_bw(base_size=12) +
  theme(legend.position = 'bottom')
#No more global violation of Cox assumptions!

##Pooled and weighted analysis
#This section is intended to be ran separately from the above code, will extend by several minutes from downloading extra data
#Pooling cycles increases sample size and statistical power, survey weights re-scale groups to be proportional to the US population
cycles <- list(
  list(suffix = '', years = '1999-2000'),
  list(suffix = '_B', years = '2001-2002'),
  list(suffix = '_C', years = '2003-2004'),
  list(suffix = '_D', years = '2005-2006'),
  list(suffix = '_E', years = '2007-2008'),
  list(suffix = '_F', years = '2009-2010'),
  list(suffix = '_G', years = '2011-2012'),
  list(suffix = '_H', years = '2013-2014'))
n_cycles <- length(cycles)

#If the section is re-ran the CDC might refuse the connection or the connection might drop, either way this function should allow for the dataset to download reliably
nhanes_retry <- function(dataset, max_tries = 3, wait_secs = 10){
  for (attempt in seq_len(max_tries)){
    result <- tryCatch(nhanes(dataset), error = function(e){
      message(" Atempt ", atempt, " failed for ", dataset,
              ": ", conditionMessage(e))
      NULL
    })
    if(!is.null(result)) return(result)
    if (attempt < max_tries){
      message(" Retrying in ", wait_secs, "seconds...")
      Sys.sleep(wait_secs)
    }
  }
  stop("Failed to download", dataset, "after ", max_tries, " attempts. Check CDC server availability.")
}

#This function performs the merging logic for all data, taking a year and label and returning the dataframe
#There are some known cross-cycle inconsistencies, TCHOL is only available from 2005-06 (_D) onwards, and RIDRETH3 is only available from 2011 (_G) onwards, so RIDRETH1 is used throughout for consistency
#Where TCHOL is not available, participants receive NA for that measurement but are retained for other measurements and exposures
#RIDRETH1 collapses Non-Hispanic Asian into Other Race but is consistent across all cycles
#Otherwise, the same logic is used as earlier when merging and filtering data from NHANES
prepare_cycle <- function(suffix, years) {
  message('Downloading cycle: ', years)
  demo_c <- nhanes_retry(paste0('DEMO', suffix))
  bmx_c <- nhanes_retry(paste0('BMX', suffix))
  bpx_c <- nhanes_retry(paste0('BPX', suffix))
  mcq_c <- nhanes_retry(paste0('MCQ', suffix))
  diq_c <- nhanes_retry(paste0('DIQ', suffix))
  smq_c <- nhanes_retry(paste0("SMQ", suffix))
  
  tchol_available <- suffix %in% c('_D', '_E', '_F', '_G', '_H')
  if (tchol_available){
    tchol_c <- nhanes_retry(paste0('TCHOL', suffix))
  }
  
  check_vars <- function(df, expected, component){
    missing <- setdiff(expected, names(df))
    if (length(missing) > 0){
      stop(
        "Cycle ", years, "- missing variables in ", component, ": ",
        paste(missing, collapse = ', '),
        '\nRun nhanesTableVars() on this component to inspect available variables.'
      )
    }
  }
  check_vars(demo_c, c('SEQN', 'RIDAGEYR', 'RIAGENDR', 'RIDRETH1', 'WTMEC2YR', 'SDMVPSU', 'SDMVSTRA'), 'DEMO')
  check_vars(bmx_c, c('SEQN', 'BMXBMI'), 'BMX')
  if (tchol_available){
    check_vars(tchol_c, c('SEQN', 'LBXTC'), 'TCHOL')}
  check_vars(mcq_c, c('SEQN', 'MCQ160C', 'MCQ180C', 'MCQ160D', 'MCQ160E'), 'MCQ')
  check_vars(diq_c, c('SEQN', 'DIQ010'), 'DIQ')
  check_vars(smq_c, c("SEQN", 'SMQ020'), 'SMQ')
  check_vars(bpx_c, c('SEQN', 'BPXSY1'), 'BPX')
  
  demo_c <- demo_c |>
    select(SEQN, age = RIDAGEYR, sex = RIAGENDR, race_eth = RIDRETH1, wt_exam = WTMEC2YR, psu = SDMVPSU, strata = SDMVSTRA)
  cycle_df <- demo_c |>
    left_join(bmx_c |> select(SEQN, bmi = BMXBMI), by = 'SEQN') |>
    left_join(bpx_c |>
                mutate(sbp = rowMeans(
                  across(any_of(c('BPXSY1', 'BPXSY2', 'BPXSY3', 'BPXSY4'))),
                  na.rm = TRUE)) |>
                select(SEQN, sbp), by = 'SEQN') |>
    left_join(mcq_c |> select(SEQN, chd_ever = MCQ160C, chd_age = MCQ180C, 
                              angina = MCQ160D, mi_ever = MCQ160E), by = 'SEQN') |>
    left_join(diq_c |> select(SEQN, diabetes = DIQ010), by = 'SEQN') |>
    left_join(smq_c |> select(SEQN, smoke100 = SMQ020), by = 'SEQN') |>
    mutate(cycle = years)
  if (tchol_available){
    cycle_df <- cycle_df |>
      left_join(tchol_c |> select(SEQN, tchol = LBXTC), by = 'SEQN')
  } else{
    cycle_df <- cycle_df |>
      mutate(tchol = NA_real_)
  }
  
  cycle_df
}

df_pooled_raw <- map2(map(cycles, 'suffix'), map(cycles, 'years'), prepare_cycle) |>
  list_rbind()
cat('Total rows before filtering: ', nrow(df_pooled_raw), '\n')

df_pooled <- df_pooled_raw|>
  mutate(
    sex = factor(sex, levels = c('Male', 'Female')),
    race_eth = factor(race_eth, levels = c('Mexican American', 'Other Hispanic',
                                           'Non-Hispanic White', 'Non-Hispanic Black',
                                           'Other Race - Including Multi-Racial')),
    cvd_event = case_when(
      chd_ever == 'Yes' | angina == 'Yes' | mi_ever == 'Yes' ~ 1,
      chd_ever == 'No' & angina == 'No' & mi_ever == 'No' ~ 0,
      TRUE ~ NA_real_),
    chd_age = if_else(as.numeric(chd_age) >=99999, NA_real_, as.numeric(chd_age)),
    
    time_years = case_when(
    cvd_event == 1 & !is.na(chd_age) ~ pmax(chd_age,1),
    cvd_event == 0 ~ as.numeric(age),
    TRUE ~ NA_real_),
    
    bmi_cat = cut(bmi, breaks = c(0, 18.5, 25, 30, Inf),
                  labels = c('Underweight', 'Normal', 'Overweight', 'Obese'),
                  right = FALSE,
                  ordered_result = FALSE) |> relevel(ref = 'Normal'),
    hypertension = factor(ifelse(sbp >=140, 'Hypertensive', 'Normotensive'),
                          levels = c('Normotensive', 'Hypertensive')),
    high_chol = factor(ifelse(tchol >= 200, 'High (>=200)', 'Normal (<200)'),
      levels = c('Normal (<200)', 'High (>=200)')),
    diabetes = factor(diabetes, levels = c('No', 'Borderline', 'Yes')),
    smoker = factor(case_when(smoke100 == 'Yes' ~ 'Ever',
                              smoke100 == 'No' ~ 'Never',
                              TRUE ~ NA_character_), levels = c('Never', 'Ever')),
    wt_pooled = wt_exam / n_cycles) |>
  filter( age >= 20, !is.na(cvd_event), !is.na(time_years), time_years > 0, wt_pooled > 0)

cat('Pooled analytic sample: ', nrow(df_pooled), 'participants\n')
cat('CVD events: ', sum(df_pooled$cvd_event, na.rm = TRUE), '\n')

nhanes_design <- svydesign(
  ids =  ~psu,
  strata = ~strata,
  weights = ~wt_pooled,
  nest = TRUE,
  data = df_pooled)

cat('Unweighted CVD event rate: ', round(mean(df_pooled$cvd_event, na.rm = TRUE) * 100, 1), '%\n')
cat('Weighted CVD event rate: ', round(svymean(~cvd_event, nhanes_design, na.rm=TRUE)['cvd_event'] * 100, 1), '%\n')


#This function is necessary to produce correct standard errors with downstream functions
srvyr_design <- as_survey_design(df_pooled,
                                 ids = psu,
                                 strata = strata,
                                 weights = wt_pooled,
                                 nest = TRUE)

weighted_summary <- srvyr_design |>
  filter(!is.na(cvd_event)) |> 
  group_by(cvd_event = factor(cvd_event, labels = c('No CVD', 'CVD'))) |>
  summarise(
    n_unweighted = unweighted(n()),
    mean_age = survey_mean(age, na.rm=TRUE),
    mean_bmi = survey_mean(bmi, na.rm=TRUE),
    mean_sbp = survey_mean(sbp, na.rm=TRUE),
    mean_tchol = survey_mean(tchol, na.rm=TRUE),
    pct_diabetes = survey_mean(diabetes == 'Yes', na.rm=TRUE) * 100,
    pct_smoker = survey_mean(smoker == 'Ever', na.rm=TRUE) * 100)
print(weighted_summary)


#Same logic as previous Cox model, but with adjusted standard errors and race_eth included
cox_weighted <- svycoxph(Surv(time_years, cvd_event) ~ bmi_cat + hypertension + high_chol + diabetes + smoker + age + sex + race_eth,
                         design = nhanes_design)
tidy(cox_weighted, exponentiate = TRUE, conf.int = TRUE) |>
  select(term, estimate, robust.se, statistic, p.value, conf.low, conf.high) |>
  mutate(across(c(estimate, robust.se, conf.low, conf.high), ~round(.x, 2)),
         p.value = ifelse(p.value < 0.001, "<0.001", round(p.value, 3))) |>
  knitr::kable(
    col.names = c('Term', 'HR', 'Robust SE', 'Statistic', 'p-value', '95% CI low', '95% CI high'),
    caption = '**Table 4**. Survey-weighted adjusted hazard ratios, pooled NHANES 1999-2014'
  )

##Absolute effect measures
#RMST and Cumulative Incidence curves
#Absolute measures express how much time is gained or lost, or what the actual probability of the event at a fixed time is

#Cumulative Incidence
#These are essentially complement curves for the survival curves, and are a bit easier to read than survival curves for determining absolute risk at time-points
ci_diabetes <- survfit(surv_obj ~ diabetes, data = df_analysis)
ci_bmi <- survfit(surv_obj ~ bmi_cat, data = df_analysis)
ci_smoke <- survfit(surv_obj ~ smoker, data = df_analysis)
ci_htn <- survfit(surv_obj ~ hypertension, data = df_analysis)
ci_chol <- survfit(surv_obj ~ high_chol, data = df_analysis)
ci_sex <- survfit(surv_obj ~ sex, data = df_analysis)
ggsurvplot(
  ci_diabetes,
  data = df_analysis,
  fun = 'event',
  pval = T,
  conf.int = T,
  risk.table = T,
  legend.title = 'Diabetes',
  xlim = c(20, NA),
  xlab = 'Age (years)',
  ylab = 'Cumulative incidence of CVD',
  title = 'Cumulative incidence of CVD by Diabetes Status',
  palette = c('#2E86AB', '#E84855', '#3BB273'),
  ggtheme = theme_bw()
)
ggsurvplot(
  ci_bmi,
  data = df_analysis,
  fun = 'event',
  pval = T,
  conf.int = T,
  risk.table = T,
  legend.title = 'BMI category',
  xlim = c(20, NA),
  xlab = 'Age (years)',
  ylab = 'Cumulative incidence of CVD',
  title = 'Cumulative incidence of CVD by BMI category',
  palette = c('#264653', '#2A9D8F', '#E9C46A', '#E76F51'),
  ggtheme = theme_bw()
)
ggsurvplot(
  ci_smoke,
  data = df_analysis,
  fun = 'event',
  pval = T,
  conf.int = T,
  risk.table = T,
  legend.title = 'Smoking',
  xlim = c(20, NA),
  xlab = 'Age (years)',
  ylab = 'Cumulative incidence of CVD',
  title = 'Cumulative incidence of CVD by Smoker status',
  palette = c('#6A0572', '#AB83A1'),
  ggtheme = theme_bw()
)
ggsurvplot(
  ci_htn,
  data = df_analysis,
  fun = 'event',
  pval = T,
  conf.int = T,
  risk.table = T,
  legend.title = 'Blood Pressure',
  xlim = c(20, NA),
  xlab = 'Age (years)',
  ylab = 'Cumulative incidence of CVD',
  title = 'Cumulative incidence of CVD by Hypertension status',
  palette = c('#1B998B', '#E84855'),
  ggtheme = theme_bw()
)
ggsurvplot(
  ci_chol,
  data = df_analysis,
  fun = 'event',
  pval = T,
  conf.int = T,
  risk.table = T,
  legend.title = 'Cholesterol',
  xlim = c(20, NA),
  xlab = 'Age (years)',
  ylab = 'Cumulative incidence of CVD',
  title = 'Cumulative incidence of CVD by Cholesterol status',
  palette = c('#F4A261', '#264653'),
  ggtheme = theme_bw()
)
ggsurvplot(
  ci_sex,
  data = df_analysis,
  fun = 'event',
  pval = T,
  conf.int = T,
  risk.table = T,
  legend.title = 'Sex',
  xlim = c(20, NA),
  xlab = 'Age (years)',
  ylab = 'Cumulative incidence of CVD',
  title = 'Cumulative incidence of CVD by Sex',
  palette = c('#3A86FF', '#FF006E'),
  ggtheme = theme_bw()
)

#Restricted Mean Survival Time (RMST)
#RMST is the average time lived event-free up to a chosen time (tau)
#The RMST difference between two groups is directly interpretable e.g. Smokers develop CVD on average X years earlier than non-smokers by age 70
#Unlike Cox ratios, RMST differences do not assume proportional hazards and are more robust in this assumption
tau <- quantile(df_analysis$time_years, 0.9)
cat('RMST time horizon (tau): ', round(tau, 1), 'years\n')
rmst_compare <- function(arm_var, arm_levels, label){
  df_rmst <- df_analysis |> filter(!is.na(.data[[arm_var]]),
                                   .data[[arm_var]] %in% arm_levels)
  fit <- survfit(
    reformulate(arm_var, response = 'Surv(time_years, cvd_event)'),
    data = df_rmst)
  tbl <- summary(fit, rmean = tau)$table
  rmean <- tbl[,'rmean']
  rmean_se <- tbl[, 'se(rmean)']
  groups <- rownames(tbl)
  
  diff <- rmean[2] - rmean[1]
  diff_se <- sqrt(rmean_se[1]^2 + rmean_se[2]^2)
  diff_ci_lower <- diff -1.96 * diff_se
  diff_ci_upper <- diff + 1.96 * diff_se
  z <- diff / diff_se
  p <- 2 * pnorm(-abs(z))
  
  cat('---', label, strrep('-', max(1, 48 - nchar(label))), '\n')
  for (i in seq_along(groups)){
    cat(sprintf(' %-40s RMST = %.2f years (SE = %.2f)\n',
                groups[i], rmean[i], rmean_se[i]))
  }
  cat(sprintf('Difference (col 2 - col 1): %.2f years (95%% CI: %.2f to %.2f)\n',
              diff, diff_ci_lower, diff_ci_upper))
  cat(sprintf('p-value: %s\n',
              ifelse(p < 0.001, '<0.001', round(p, 3))))
  invisible(list(rmean = rmean, diff = diff, diff_se = diff_se, p = p))
}

rmst_diabetes <- rmst_compare('diabetes', c('No', 'Yes'), 'Diabetes: Yes vs No')
rmst_htn <- rmst_compare('hypertension', c('Normotensive', 'Hypertensive'), 'Hypertension: Hypertensive vs Normotensive')
rmst_smoke <- rmst_compare('smoker', c('Never', 'Ever'), 'Smoking: Ever vs Never')
rmst_chol <- rmst_compare('high_chol', c('Normal (<200)', 'High (>=200)'), 'Cholesterol: High vs Normal')
rmst_bmi_excess <- rmst_compare('bmi_excess', c('Normal/Underweight', 'Overweight/Obese'), 'BMI: Overweight/Obese vs Normal/Underweight')
rmst_bmi_obese <- rmst_compare('bmi_obese', c('Not Obese', 'Obese'), 'BMI: Underweight/Normal/Overweight vs Obese')
#Absolute risk at a time point
#Extract cumulative incidence at age 70 for diabetics stratum and compute absolute risk difference
t_horizon <- 70
km_diab_summary <- summary(ci_diabetes, times = t_horizon)
ci_table <- data.frame(
  group = km_diab_summary$strata,
  ci_pct = round((1-km_diab_summary$surv)*100, 1),
  ci_lower_pct = round((1-km_diab_summary$upper)*100, 1),
  ci_upper_pct = round((1-km_diab_summary$lower)*100, 1)
)
cat('Cumulative CVD incidence at age ', t_horizon, ' by diabetes status:\n')
print(ci_table)

ci_yes <- ci_table$ci_pct[grepl('Yes', ci_table$group)]
ci_no <- ci_table$ci_pct[grepl('No', ci_table$group)]
cat('Absolute risk difference (Yes - no): ',
    round(ci_yes-ci_no, 1), '%')

##Cause specific survival analyses
#Rather than a composite cardiovascular disease here we're modelling each condition separately
#Participants are censored for an outcome if they don't report it, these models do not account for competing risks (e.g. dying before developing angina after diagnosis with another CVD)
df_analysis <- df_analysis |> mutate(
  chd_event = case_when(
    chd_ever ==  'Yes' ~ 1,
    chd_ever == 'No' ~ 0,
    TRUE ~ NA_real_),
  chd_time = case_when(
    chd_event == 1 & !is.na(chd_age) & as.numeric(chd_age) < 99999 ~ pmax(as.numeric(chd_age), 1),
    chd_event == 0 ~ as.numeric(age),
    TRUE  ~ NA_real_),
  angina_event = case_when(
    angina ==  'Yes' ~ 1,
    angina == 'No' ~ 0,
    TRUE ~ NA_real_),
  angina_time = case_when(
    angina_event == 1 & !is.na(angina_age) & as.numeric(angina_age) < 99999 ~ pmax(as.numeric(angina_age), 1),
    chd_event == 0 ~ as.numeric(age),
    TRUE  ~ NA_real_),
  mi_event = case_when(
    mi_ever ==  'Yes' ~ 1,
    mi_ever == 'No' ~ 0,
    TRUE ~ NA_real_),
  mi_time = case_when(
    mi_event == 1 & !is.na(mi_age) & as.numeric(mi_age) < 99999 ~ pmax(as.numeric(mi_age), 1),
    mi_event == 0 ~ as.numeric(age),
    TRUE  ~ NA_real_),
  )
cat('CHD events: ', sum(df_analysis$chd_event, na.rm= TRUE), '\n')
cat('Angina events: ', sum(df_analysis$angina_event, na.rm= TRUE), '\n')
cat('Heart attack events: ', sum(df_analysis$mi_event, na.rm= TRUE), '\n')


#The analysis process here is as follows: Look at cox hazard ratios for an outcome, for variables that are significantly associated (i.e. p < 0.05), make survival curves and carry out RMST
run_cause_specific <- function(time_var, event_var, label, sig_threshold = 0.05){
  cat('Cause specific analysis: ', label, '\n')
  df_cs <- df_analysis |> filter(!is.na(.data[[time_var]]),
                                 !is.na(.data[[event_var]]),
                                 .data[[time_var]]>0)
  df_cs$cs_time <- df_cs[[time_var]]
  df_cs$cs_event <- df_cs[[event_var]]
  cat('Analytic n: ', nrow(df_cs),
      '| Events: ', sum(df_cs[[event_var]], na.rm = TRUE), '\n')
  
  cox_cs <- coxph(Surv(cs_time, cs_event) ~ bmi_cat + hypertension
                  + high_chol + diabetes + smoker + age + sex, data = df_cs)
  cat('Adjusted Cox model - ', label, ':\n')
  
  cox_tidy_raw <- tidy(cox_cs, exponentiate = TRUE, conf.int = TRUE)
  
  cox_tidy_raw |> mutate(
      term = str_remove(term, '^[a-z_]+(?=[A-Z(])'),
      across(c(estimate, conf.low, conf.high), ~ round(.x, 2)),
      p.value = ifelse(p.value <0.001, '<0.001', round(p.value, 3))) |>
    knitr::kable(
      col.names = c('Term', 'HR', 'SE', 'Statistic', 'p-value', '95% CI low', 
                    '95% CI high'),
      caption = paste0('adjusted HRs - ', label, ' NHANES 2013-14')) |>
    print()
  
  selected_vars <- cox_tidy_raw |>
    filter(!grepl("^age$", term)) |>
    mutate(parent_var = str_extract(term, '^[a-z_]+(?=[A-Z(])|^[a-z_]+$')) |>
    group_by(parent_var) |>
    summarise(min_p = min(p.value, na.rm = TRUE), .groups = 'drop') |>
    filter(min_p < sig_threshold) |> 
    pull(parent_var)
  
  excluded_vars <- cox_tidy_raw |>
    filter(!grepl("^age$|Female", term)) |>
    mutate(parent_var = str_extract(term, '^[a-z_]+(?=[A-Z(])|^[a-z_]+$')) |>
    group_by(parent_var) |> summarise(min_p = min(p.value, na.rm = TRUE), .groups = 'drop') |>
    filter(min_p >= sig_threshold) |> pull(parent_var)
  
  cat('Exposures selected for visualisation (p <', sig_threshold, '):',
      paste(selected_vars, collapse = ', '), '\n')
  if(length(excluded_vars) > 0){
    cat('Exposures excluded (p >=', sig_threshold, '):',
        paste(excluded_vars, collapse = ', '), '\n')
  }
  #cat('\n', var, '\n')
  selected_vars <- as.character(selected_vars)
  tau_cs <- quantile(df_cs$cs_time, 0.90)
  
  #cat('DEBUG: selected vars =', paste(selected_vars, collapse = ', '), '\n')
  #cat('DEBUG: tau_cs =', round(tau_cs, 2), '\n')
  #cat('DEBUG: nrow(df_cs) =', nrow(df_cs), '\n')
  
  for (var in selected_vars){
    #cat('DEBUG: starting loop for var:', var, '\n')
    if(!var %in% names(df_cs)) {next}
    df_cs$loop_var <- factor(df_cs[[var]])
    #cat('DEBUG: loop_var levels:', paste(levels(df_cs$loop_var), collapse = ', '), '\n')
    #cat('DEBUG: loop_var class:', class(df_cs$loop_var), '\n')
    #cat('DEBUG: loop_var n:', sum(!is.na(df_cs$loop_var)), '\n')
    #km_formula_cs <- reformulate(var, response = 'Surv(cs_time, cs_event)')
    #km_cs <- survfit(Surv(cs_time, cs_event) ~ diabetes, data = df_cs)
   # cat('DEBUG: fitting KM for', var, '\n')
    km_var <- local({
      cs_time <- df_cs$cs_time
      cs_event <- df_cs$cs_event
      loop_var <- df_cs$loop_var
      survfit(Surv(cs_time, cs_event) ~ loop_var, data = df_cs)
    })
    #cat('DEBUG: KM fitted, attempting ggsurvplot\n')
    p_km <-
      local({
        cs_time <- df_cs$cs_time
        cs_event <- df_cs$cs_event
        loop_var <- df_cs$loop_var
        var_labs <- levels(df_cs$loop_var)
        var_title <- tools::toTitleCase(gsub("_", " ", var))
        var_palette <- if (var %in% names(palette_lookup)) palette_lookup[[var]] else NULL
        km_local <- survfit(
          Surv(cs_time, cs_event)~loop_var, data = df_cs)
        
        ggsurvplot(
          km_local,
          data = df_cs,
          fun = 'event',
          pval = TRUE,
          pval.coord = c(21, 0.1),
          conf.int = TRUE,
          risk.table = TRUE,
          legend.title = var_title,
          legend.labs = var_labs,
          xlim = c(20, NA),
          xlab = 'Age (years)',
          ylab = paste0('Cumulative incidence of ', label),
          title = paste0('Cumulative incidence: ', label, ' by ', var_title),
          palette = var_palette,
          ggtheme = theme_bw())
      })
    #cat('DEBUG: ggsurvplot complete, printing\n')
    print(p_km)
   # cat('DEBUG: printing complete\n')
    
    var_levels <- levels(df_cs$loop_var)
    ref_level <- var_levels[1]
    #cat('DEBUG: RMST var_levels:', paste(var_levels, collapse = ', '), '\n')
    #cat('DEBUG: ref_level', ref_level, '\n')
    
    for (lvl in var_levels[-1]){
     # cat('DEBUG: RMST comparing', lvl, 'vs', ref_level, '\n')
      df_rmst_cs <- df_cs |>
        filter(loop_var %in% c(ref_level, lvl)) |>
        mutate(arm = as.integer(loop_var == lvl))
      
     # cat('DEBUG: df_rmst_cs nrow = ', nrow(df_rmst_cs), '| events =', 
          #sum(df_rmst_cs$cs_event, na.rm = TRUE), '\n')
      
      fit_rmst_cs <- local({
        cs_time <- df_rmst_cs$cs_time
        cs_event <- df_rmst_cs$cs_event
        survfit(Surv(cs_time, cs_event) ~ arm, data = df_rmst_cs)
      })
      
      tbl_rmst <- summary(fit_rmst_cs, rmean = tau_cs)$table
      #cat('DEBUG: tbl_rmst dims:', nrow(tbl_rmst), 'x', ncol(tbl_rmst), '\n')
      rmean_r <- tbl_rmst[, 'rmean']
      rmean_se_r <- tbl_rmst[, 'se(rmean)']
      diff_r <- rmean_r[2] - rmean_r[1]
      diff_se_r <- sqrt(rmean_se_r[1]^2 + rmean_se_r[2]^2)
      ci_lower_r <- diff_r - 1.96 * diff_se_r
      ci_upper_r <- diff_r + 1.96 * diff_se_r
      p_r <- 2*pnorm(-abs(diff_r/diff_se_r))
      
      cat(sprintf(' RMST %s vs %s (tau = %.1f yrs): diff = %.2f yrs\n',
                  lvl, ref_level, tau_cs, diff_r))
      cat(sprintf(' (95%% CI: %.2f to %.2f), p = %s\n',
                  ci_lower_r, ci_upper_r, ifelse(p_r <0.001, '<0.001', round(p_r, 3))))
    }
    
  }
  invisible(list(cox=cox_cs, selected_vars = selected_vars))
}

palette_lookup <- list(
  bmi_cat = c('#264653', '#2A9D8F', '#E9C46A', '#E76F51'),
  hypertension = c('#1B998B', '#E84855'),
  high_chol = c('#F4A261', '#264653'),
  diabetes = c('#2E86AB', '#E84855', '#3BB273'),
  smoker = c('#6A0572', '#AB83A1'),
  sex = c('#3A86FF', '#FF006E')
)

results_chd_cs <- run_cause_specific('chd_time', 'chd_event', 'Coronary Heart Disease')
results_angina_cs <- run_cause_specific('angina_time', 'angina_event', 'Angina', sig_threshold = 0.1)
results_mi_cs <- run_cause_specific('mi_time', 'mi_event', 'Heart Attack')

##Adjusting cause-specific analyses for proportional hazard correction
#Fit adjusted Cox model with all exposures -> run cox.zph to test PH assumptions, iteratively remove exposures that violate PH assumptions ->
#Produce KM cumulative incidence curves and RMST for exposures that remain as covariates and meet significance threshold

run_cause_specific_ph <- function(time_var, event_var, label, sig_threshold = 0.05,
                                  ph_threshold = 0.05, max_iter = 10){
  df_cs <- df_analysis |>
    filter(!is.na(.data[[time_var]]),
           !is.na(.data[[event_var]]),
           .data[[time_var]] > 0)
  df_cs$cs_time <- df_cs[[time_var]]
  df_cs$cs_event <- df_cs[[event_var]]
  
  covariate_vars <- c('bmi_cat', 'hypertension', 'high_chol', 'diabetes', 'smoker',
                      'age', 'sex')
  strata_vars <- character(0)
  iter <- 0
  repeat{
    iter <- iter + 1
    if (iter > max_iter){
      cat('WARNING: Maximum iterations reached, PH assumption may still be violated')
      break
    }
    rhs <- paste(c(covariate_vars, if (length(strata_vars) > 0){paste0('strata(', strata_vars, ')')}),
                 collapse = ' + ')
    formula_iter <- as.formula(paste('Surv(cs_time, cs_event) ~', rhs))
    cox_iter <- coxph(formula_iter, data = df_cs)
    ph_iter <- cox.zph(cox_iter)
    
    cat('Iteration: ', iter, '\n')
    if(length(strata_vars) > 0){cat('Current strata: ', paste(strata_vars, collapse = ', '), '\n')}
    cat('Current covariates: ', paste(covariate_vars, collapse = ', '), '\n')
    print(ph_iter$table)
    
    ph_table <- ph_iter$table[rownames(ph_iter$table) != 'GLOBAL', ,drop = FALSE]
    global_p <- ph_iter$table['GLOBAL', 'p']
    min_viol_p <- min(ph_table[, 'p'], na.rm = TRUE)
    
    if (min_viol_p >= ph_threshold) {
      if (global_p < ph_threshold) {
        cat('NOTE: No covariates are violating PH but global test is significant, this may indicate a combined effect\n')
      }
      else{
        cat('PH assumption satisfied (all individual p >=', ph_threshold, ', global p =', round(global_p, 3),')\n')
      }
      break
    }
    violator_row <- which.min(ph_table[,'p'])
    violator <- rownames(ph_table)[violator_row]
    violator_p <- round(ph_table[violator_row, 'p'], 3)
    parent_var <- str_extract(violator, '^[a-z_]+(?=[A-Z(])|^[a-z_]+$')
    cat('Stratifying ', parent_var, ' (p =', violator_p, ')\n')
    covariate_vars <- covariate_vars[covariate_vars != parent_var]
    strata_vars <- c(strata_vars, parent_var)
    if(length(covariate_vars[covariate_vars != 'age']) == 0){
      cat('WARNING: all primary covariates stratified', 
          'Global PH p =', round(global_p, 3),'\n',
          'no HRs can be estimated, review model specifications')
      break
    }
  }
  cat('Final model: \n')
  if(length(strata_vars) > 0){
    cat('Stratified variables (no HR):', paste(strata_vars, collapse = ', '), '\n')}
  cat('Covariate variables (HR estimated):', paste(covariate_vars, collapse = ', '), '\n')
  cox_final <- cox_iter
  cox_tidy_raw <- tidy(cox_final, exponentiate = TRUE, conf.int = TRUE)
  cox_tidy_raw |>
    mutate(
      across(c(estimate, conf.low, conf.high), ~ round(.x, 2)),
      p.value = ifelse(p.value < 0.001, '< 0.001', as.character(round(p.value, 3)))) |>
    knitr::kable(
      col.names = c('Term', 'HR', 'SE', 'Statistic', 'p-value', '95% CI Low', '95% CI High'),
      caption = paste0(
        'Adjusted HRs (PH-corrected) - ', label, ', NHANES 2013-2014.\n',
        if (length(strata_vars) > 0){paste0('Stratified on: ', paste(strata_vars, collapse = ', '), '.\n')}
        else{''},
        'HRs for stratified varaibles are not estimable')
    )|>
    print()
  selected_vars <- as.character(cox_tidy_raw |>
                                  filter(!grepl('^age$', term)) |>
                                  mutate(parent_var = str_extract(term, "^[a-z_]+(?=[A-Z(])|^[a-z_]+$")) |>
                                  group_by(parent_var) |>
                                  summarise(min_p = min(p.value, na.rm = TRUE), .groups = 'drop') |>
                                  filter(min_p < sig_threshold) |>
                                  pull(parent_var))
  excluded_vars <- as.character(cox_tidy_raw |>
                                  filter(!grepl('^age$', term)) |>
                                  mutate(parent_var = str_extract(term, '^[a-z_]+(?=[A-Z(])|^[a-z_]+$')) |>
                                  group_by(parent_var) |>
                                  summarise(min_p = min(p.value, na.rm = TRUE), .groups = 'drop') |>
                                  filter(min_p >= sig_threshold) |>
                                  pull(parent_var))
  cat('Exposures selected for visualisation:', paste(selected_vars, collapse =', '), '\n')
  if(length(excluded_vars) > 0){cat('Exposures excluded:', paste(excluded_vars, collapse = ', '),'\n')}
  
  tau_cs <- quantile(df_cs$cs_time, 0.90)
  for(var in selected_vars){
    if(!var %in% names(df_cs)) next
    df_cs$loop_var <- factor(df_cs[[var]])
    p_km <- local({
      cs_time <- df_cs$cs_time
      cs_event <- df_cs$cs_event
      loop_var <- df_cs$loop_var
      var_labs <- levels(df_cs$loop_var)
      var_title <- tools::toTitleCase(gsub('_', ' ', var))
      var_palette <- if (var %in% names(palette_lookup)) palette_lookup[[var]] else NULL
      km_plot <- survfit(Surv(cs_time, cs_event) ~ loop_var, data = df_cs)
      names(km_plot$strata) <- gsub('loop_var', var, names(km_plot$strata))
      
      ggsurvplot(
        km_plot,
        data = df_cs,
        fun = 'event',
        pval= TRUE,
        pval.coord = c(21, 0.1),
        conf.int = TRUE,
        risk.table = TRUE,
        legend.title = var_title,
        legend.labs = var_labs,
        xlim = c(20, NA),
        xlab = 'Age (years)',
        ylab = paste0('Cumulative incidence of ', label),
        title = paste0(label, '(PH-corrected): Cumulative incidence by ', var_title),
        palette = var_palette,
        ggtheme = theme_bw())
    })
    print(p_km)
    
    var_levels <- levels(df_cs$loop_var)
    ref_level <- var_levels[1]
    
    for(lvl in var_levels[-1]){
      df_rmst_cs <- df_cs |>
        filter(loop_var %in% c(ref_level, lvl)) |>
        mutate(arm = as.integer(loop_var == lvl))
      
      fit_rmst_cs <- local({
        cs_time <- df_cs$cs_time
        cs_event <- df_cs$cs_event
        survfit(Surv(cs_time, cs_event) ~ arm, data = df_rmst_cs)
      })
      
      tbl_rmst <- summary(fit_rmst_cs, rmean = tau_cs)$table
      rmean_r <- tbl_rmst[, 'rmean']
      rmean_se_r <- tbl_rmst[, 'se(rmean)']
      diff_r <- rmean_r[2] - rmean_r[1]
      diff_se_r <- sqrt(rmean_se_r[1]^2 + rmean_se_r[2]^2)
      ci_lower_r <- diff_r - 1.96 * diff_se_r
      ci_upper_r <- diff_r + 1.96 * diff_se_r
      p_r <- 2* pnorm(-abs(diff_r / diff_se_r))
      
      cat(sprintf('RMST %s vs %s (tau = %.1f yrs): diff = %.2f yrs',
                  lvl, ref_level, tau_cs, diff_r))
      cat(sprintf(' (95%% CI: %.2f to %.2f), p = %s\n',
                  ci_lower_r, ci_upper_r, ifelse(p_r < 0.001, '< 0.001', as.character(round(p_r, 3)))))
    }
    cat('\n')
  }
  invisible(list(cox = cox_final, strata = strata_vars, covariates = covariate_vars, selected = selected_vars))
}
results_chd_ph <- run_cause_specific_ph('chd_time', 'chd_event', 'Coronary Heart Disease')
results_angina_ph <- run_cause_specific_ph('angina_time', 'angina_event', 'Angina')
results_mi_ph <- run_cause_specific_ph('mi_time', 'mi_event', 'Heart Attack')

sessionInfo()
