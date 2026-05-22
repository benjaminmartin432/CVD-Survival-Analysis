#Load in required packages
requiredPackages = c("nhanesA", "tidyverse", "survival", "survminer", "broom",     
                     "gtsummary", "knitr", "scales", 'survey', 'srvyr')
for (p in requiredPackages){
  if(!require(p,character.only = TRUE)) install.packages(p)
  library(p, character.only = TRUE)}

#Load in required data from NHANES
demo <- nhanes("DEMO_H") #demographic data
bmx  <- nhanes("BMX_H") #body measurements
bpx  <- nhanes("BPX_H") #blood pressure
tchol_raw <- nhanes("TCHOL_H") #cholesterol
mcq  <- nhanes("MCQ_H") #medical conditions (e.g. CVD, diabetes)
diq  <- nhanes("DIQ_H") #diabetes
smq  <- nhanes("SMQ_H") #smoking

#merge datasets - note, documentation lists these variables as lower case i.e. MCQ160c and not MCQ160C, but are only accessible as their upper case forms in this syntax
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
df <- df |>
  mutate(
    sex = factor(sex, levels = c('Male', 'Female')),
    
    race_eth = factor(race_eth, levels =
                        c('Mexican American', 'Other Hispanic', 
                          'Non-Hispanic White', 'Non-Hispanic Black', 
                          'Non-Hispanic Asian', 
                          'Other Race - Including Multi-Racial')),
    #Any cardiovascular event, heart attack, coronary heart disease or angina
    cvd_event = case_when( chd_ever == 'Yes' | angina =='Yes' | mi_ever == 'Yes' ~ 1,                    #Cases as an individual that has experienced either CHD or a heart attack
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
surv_obj <- Surv(time = df_analysis$time_years, event = df_analysis$cvd_event)

km_diabetes <- survfit(surv_obj ~ diabetes, data = df_analysis)
ggsurvplot(km_diabetes, data = df_analysis,
           pval = T,
           conf.int = T,
           risk.table = T,
           legend.title = 'Diabetes',
           xlab = 'Age (years)',
           ylab = 'CVD-free survival probability',
           title = 'KM Curves: CVD-Free Survival by Diabetes Status',
           palette = c('#2E86AB', '#E84855', '#3BB273'),
           ggtheme = theme_bw())

km_bmi <- survfit(surv_obj ~ bmi_cat, data = df_analysis)
ggsurvplot(km_bmi, data = df_analysis,
           pval = T,
           conf.int = F,
           risk.table = T,
           legend.title = 'BMI Category',
           xlab = 'Age (years)',
           ylab = 'CVD-free survival probability',
           title = 'KM Curves: CVD-Free Survival by BMI Category',
           palette = c('#264653', '#2A9D8F', '#E9C64A','#E76F51'),
           ggtheme = theme_bw())

km_smoke <- survfit(surv_obj ~ smoker, data = df_analysis)
ggsurvplot(km_smoke, data = df_analysis, 
           pval = T,
           conf.int = T,
           risk.table = T,
           legend.title = 'Smoking',
           xlab = 'Age (years)',
           ylab = 'CVD-free survival probability',
           title = 'KM Curves: CVD-Free Survival by Smoking Status',
           palette = c('#6A0572', '#AB83A1'),
           ggtheme = theme_bw())

km_hypertension <- survfit(surv_obj ~ hypertension, data = df_analysis)
ggsurvplot(km_hypertension, data = df_analysis, 
           pval = T,
           conf.int = T,
           risk.table = T,
           legend.title = 'Blood pressure',
           xlab = 'Age (years)',
           ylab = 'CVD-free survival probability',
           title = 'KM Curves: CVD-Free Survival by Hypertension Status',
           palette = c('#1B998B', '#E84855'),
           ggtheme = theme_bw())

km_chol <- survfit(surv_obj ~ high_chol, data = df_analysis)
ggsurvplot(km_chol, data = df_analysis, 
           pval = T,
           conf.int = T,
           risk.table = T,
           legend.title = 'Cholesterol',
           xlab = 'Age (years)',
           ylab = 'CVD-free survival probability',
           title = 'KM Curves: CVD-Free Survival by Cholesterol status',
           palette = c('#F4A261', '#264653'),
           ggtheme = theme_bw())

km_sex <- survfit(surv_obj ~ sex, data = df_analysis)
ggsurvplot(km_sex, data = df_analysis, 
           pval = T,
           conf.int = T,
           risk.table = T,
           legend.title = 'Sex',
           xlab = 'Age (years)',
           ylab = 'CVD-free survival probability',
           title = 'KM Curves: CVD-Free Survival by Sex',
           palette = c('#3A86FF', '#FF006E'),
           ggtheme = theme_bw())

#Cox proportional hazards regression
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

##Pooled and weighted analysis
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

##Absolute effect measures and cause-specific analysis

ci_diabetes <- survfit(surv_obj ~ diabetes, data = df_analysis)
ci_bmi <- survfit(surv_obj ~ bmi_cat, data = df_analysis)
ggsurvplot(
  ci_diabetes,
  data = df_analysis,
  fun = 'event',
  pval = T,
  conf.int = T,
  risk.table = T,
  legend.title = 'Diabetes',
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
  xlab = 'Age (years)',
  ylab = 'Cumulative incidence of CVD',
  title = 'Cumulative incidence of CVD by BMI category',
  palette = c('#264653', '#2A9D8F', '#E9C46A', '#E76F51'),
  ggtheme = theme_bw()
)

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

#Cause specific survival analyses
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

run_cause_specific <- function(time_var, event_var, label){
  cat('Cause specific analysis: ', label, '\n')
  df_cs <- df_analysis |> filter(!is.na(.data[[time_var]]),
                                 !is.na(.data[[event_var]]),
                                 .data[[time_var]]>0)
  cat('Analytic n: ', nrow(df_cs),
      '| Events: ', sum(df_cs[[event_var]], na.rm = TRUE), '\n')
  surv_cs <- Surv(time = df_cs[[time_var]],
                  event = df_cs[[event_var]])
  km_cs <- survfit(surv_cs ~ diabetes, data = df_cs)
  p_km <- ggsurvplot(
    km_cs,
    data = df_cs,
    fun = 'event',
    pval = TRUE,
    conf.int = TRUE,
    risk.table = TRUE,
    legend.title = 'Diabetes',
    xlab = 'Age (years)',
    ylab = paste0('Cumulative incidence of ', label),
    title = paste0('Cumulative incidence: ', label, ' by Diabetes status'),
    palette = c('#2E86AB', '#E84855', '#3BB273'),
    ggtheme = theme_bw())
  print(p_km)
  
  cox_cs <- coxph(surv_cs ~ bmi_cat + hypertension + high_chol + diabetes + smoker + age + sex,
                  data = df_cs)
  cat('Adjusted Cox model - ', label, ':\n')
  tidy(cox_cs, exponentiate = TRUE, conf.int = TRUE) |>
    mutate(
      term = str_remove(term, '^[a-z_]+(?=[A-Z(])'),
      across(c(estimate, conf.low, conf.high), ~ round(.x, 2)),
      p.value = ifelse(p.value <0.001, '<0.001', round(p.value, 3))) |>
    knitr::kable(
      col.names = c('Term', 'HR', 'SE', 'Statistic', 'p-value', '95% CI low', 
                    '95% CI high'),
      caption = paste0('adjusted HRs - ', label, 'NHANES 2013-14')) |>
    print()
  
  tau_cs <- quantile(df_cs[[time_var]], 0.90)
  df_cs_diab <- df_cs |> filter(diabetes %in% c('No', 'Yes'))
  fit_rmst <- survfit(
    Surv(df_cs_diab[[time_var]], df_cs_diab[[event_var]]) ~ diabetes,
         data = df_cs_diab)
  tbl_cs <- summary(fit_rmst, rmean = tau_cs)$table
  rmean_cs <- tbl_cs[, 'rmean']
  rmean_se_cs <- tbl_cs[, 'se(rmean)']
  diff_cs <- rmean_cs[2] - rmean_cs[1]
  diff_ci_lower_cs <- diff_cs - 1.96 * diff_se_cs
  diff_ci_upper_cs <- diff_cs + 1.96 * diff_se_cs
  p_cs <- 2*pnorm(-abs(diff_cs/diff_se_cs))
  
  cat(sprintf("\nRMST — %s (tau = %.1f years)\n", label, tau_cs))
  cat(sprintf("  No diabetes:  %.2f years (SE = %.2f)\n",
              rmean_cs[1], rmean_se_cs[1]))
  cat(sprintf("  Diabetes:     %.2f years (SE = %.2f)\n",
              rmean_cs[2], rmean_se_cs[2]))
  cat(sprintf("  Difference:   %.2f years (95%% CI: %.2f to %.2f), p = %s\n",
              diff_cs, diff_ci_l_cs, diff_ci_u_cs,
              ifelse(p_cs < 0.001, "<0.001", round(p_cs, 3))))
  
  invisible(list(km = km_cs, cox = cox_cs))
}

results_chd <- run_cause_specific('chd_time', 'chd_event', 'Coronary Heart Disease')
results_angina <- run_cause_specific('angina_time', 'angina_event', 'Angina')
results_mi <- run_cause_specific('mi_time', 'mi_event', 'Heart Attack')

