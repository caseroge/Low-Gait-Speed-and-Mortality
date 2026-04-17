#Question 1
source("852_project_cleaning.R")
pacman::p_load(DescTools, car)

#Question 1: Is there association between low gait speed and potential covariates?
#Exposure - potential covariates for death - fev1, smoke, high_ed, DSST, BMI, grip_strength, sex
#Outcome - low gait speed


#conduct crude association testing, no confounding, confirm that it matchese the values from the arsenal package

#create 
cont_vars <- c("fev1", "DSST", "BMI", "grip_strength", "Age_enrollment", "Age_last_contact")
cat_vars <- c("smoke.f", "sexM.f", "alive.F", "high_ed.f")

#t tests 
lapply(cont_vars, function(x) {t.test(new_project[[x]] ~ new_project$low_gait_speed.f)})


#chi squared tests
chisq.test(table(new_project$smoke.f, new_project$low_gait_speed.f), correct = F)
chisq.test(table(new_project$sexM.f, new_project$low_gait_speed.f), correct = F)
chisq.test(table(new_project$alive.f, new_project$low_gait_speed.f), correct = F)
chisq.test(table(new_project$high_ed.f, new_project$low_gait_speed.f), correct = F)



#significant = fev1, DSST, grip strength, smoke, sex, alive, educaito
#not significant = BMI
