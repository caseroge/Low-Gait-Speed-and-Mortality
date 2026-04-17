#852 Project
pacman::p_load(tidyverse, readr, readxl, lubridate, arsenal, openxlsx)

setwd("~/Downloads/Spring 26/BS852 (Biostatistical Methods for Observational Studies)")
project <- read_csv("project_data.csv")
dim(project)
summary(project)
unique(project$Alive)

#data cleaning
new_project <- project %>% mutate(
  sexM = case_when(
  sex == 1 ~ 1,
  sex == 2 ~ 0,
  TRUE ~ NA),
  sexM.f = factor(sexM),
  alive = case_when(
    Alive == "Yes" ~ 0,
    Alive == "No" ~ 1,
    TRUE ~ NA
    ),
  alive.f = factor(alive),
  low_gait_speed = case_when(
    gait_speed < 0.6 ~ 1,
    gait_speed >= 0.6 ~ 0,
    TRUE ~ NA
  ),
  low_gait_speed.f = factor(low_gait_speed),
  smoke.f = factor(smoke),
  high_ed.f = factor(high_ed),
  follow_time = Age_last_contact - Age_enrollment
)


#using the arsenal package to create the table 1
table1_project <- tableby(
  low_gait_speed.f~ + alive.f + Age_enrollment + sexM.f + grip_strength + fev1 + smoke.f + high_ed.f + DSST + BMI,
  data = new_project,
  control = tableby.control(
    test = TRUE,                 
    total = TRUE,
    numeric.stats = c("meansd", "Nmiss2"),
    cat.stats = c("countpct", "Nmiss2"),
    stats.labels = list(
      meansd = "Mean (SD)",
      countpct = "N (%)",
      Nmiss2 = "Missing(N)") ) )


#writing it into a word document
write2word(table1_project,
           title = "Table 1.",
           digits = 2,
           file = "Table1111.doc",
           labelTranslations = c(
             alive.f = "Alive or Not at Last Contact ",
             Age_enrollment= "Age at Enrollment",
             sexM.f= "Sex",
             grip_strength="Grip Strength",
             fev1="Lung Function (L)",
             smoke.f="Smoking Status",
             high_ed.f="Educational Status",
             DSST="Cognitive Score",
             bmi = "BMI Score"
           ))
