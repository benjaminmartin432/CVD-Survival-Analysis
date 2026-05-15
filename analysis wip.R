#Load in required packages
requiredPackages = c("nhanesA", "tidyverse", "survival", "survminer", "broom",     
                     "gtsummary", "knitr", "scales")
for (p in requiredPackages){
  if(!require(p,character.only = TRUE)) install.packages(p)
  library(p, character.only = TRUE)}

#Load in required data from NHANES
demo <- nhanes("DEMO_H") #demographic data
bmx  <- nhanes("BMX_H") #body measurements
bpx  <- nhanes("BPX_H") #blood pressure
tchol <- nhanes("TCHOL_H") #cholesterol
mcq  <- nhanes("MCQ_H") #medical conditions (e.g. CVD, diabetes)
diq  <- nhanes("DIQ_H") #diabetes
smq  <- nhanes("SMQ_H") #smoking

#merge datasets - note, documentation lists these variables as lower case i.e. MCQ160c and not MCQ160C, but are only accessible as their upper case forms in this syntax
df <- demo |>
  select(SEQN, age = RIDAGEYR, sex = RIAGENDR, race_eth = RIDRETH3) |>
  left_join(bmx |> select(SEQN, bmi = BMXBMI), by = 'SEQN') |>
  left_join(bpx |> mutate(sbp = rowMeans(across(c(BPXSY1, BPXSY2, BPXSY3,
                                                  BPXSY4)), na.rm = TRUE)) |>
              select(SEQN,sbp), by = 'SEQN') |>
  left_join(tchol |> select(SEQN, tchol = LBXTC), by = 'SEQN') |>
  left_join(mcq |> select(SEQN, chd_ever = MCQ160C, chd_age = MCQ180C, 
                          angina = MCQ160D, mi_ever = MCQ160E), by = 'SEQN') |>
  left_join(diq |> select(SEQN, diabetes = DIQ010), by = 'SEQN') |>
  left_join(smq |> select(SEQN, smoke100 = SMQ020), by = 'SEQN')

df <- df |>
  mutate(
    sex = factor(sex, levels = c(1,2), labels = c('Male', 'Female'))
    race_eth = factor(race_eth, levels = c(1,2,3,4,6,7), labels = 
                        c('Mexican American', 'Other Hispanic', 
                          'Non-Hispanic White', 'Non-Hispanic Black', 
                          'Non-Hispanic Asian', 
                          'Other Race - Including Multi-Racial')),
    cvd_event = case_when( chd_ever == 1 | mi_ever == 1 ~ 1,                    #Cases as an individual that has experienced either CHD or a heart attack
                           chd_ever == 2 | mi_ever == 2 ~ 0,
                           TRUE ~ NA_real_),
    time_years = case_when(
      cvd_event == 1 & !is.na(chd_age) ~ pmax(as.numeric(chd_age), 1),
      cvd_event == 0 ~ as.numeric(age),
      TRUE ~ NA_real_),
    bmi_cat = cut(bmi, breaks = c(0, 18.5, 25, 30, Inf),
                  labels = c('Underweight', 'Normal', 'Overweight', 'Obese'),
                  right = FALSE),
    hypertension = factor(ifelse(sbp >= 140, "Hypertensive", 'Normotensive'),
                          levels = c('Normotensive', 'Hypertensive')),
    high_chol = factor(ifelse(tchol > 200, 'High (>= 200)', 'Normal (<200)'),
                       levels = c('Normal(<200)', 'High (>=200)')),
    diabetes = factor(case_when(diabetes == 1 ~ 'Yes',
                                diabetes == 2 ~ 'No',
                                diabetes == 3 ~ 'Borderline',
                                TRUE ~ NA_character_),
                      levels = c('No', 'Borderline', 'Yes')),
    smoker = factor(case_when(smoke100 == 1 ~ 'Ever',
                              smoke100 == 2 ~ 'Never',
                              TRUE ~ NA_character_),
                    levels = c('Never', 'Ever'))
    )

