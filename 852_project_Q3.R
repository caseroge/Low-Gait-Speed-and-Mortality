#Question 3
source("852_project_Q2.R")
library(multcomp)
library(gtsummary)

#Is the association between low gait speed and mortality confounded by other factors?
#CoxPH with covariates - check against crude assocation 

#create a new dataset using only complete cases so that the stepwise regression will work
complete_cases <- new_project[complete.cases(new_project), ]

#create full model
model.full <- coxph(Surv(follow_time, as.numeric(alive.f)) ~ low_gait_speed.f + 
                                      fev1 + sexM.f + smoke.f + high_ed.f + BMI + DSST + Age_enrollment, data = complete_cases)
#create null model
model.null <- coxph(Surv(follow_time, as.numeric(alive.f)) ~ 1, data = complete_cases)


#stepwise regression to determine covariates 
step(model.null, scope = list(upper=model.full), direction="forward", test="Chisq")
#determined smoking and education to not be significant, removing them from the model

#create new adjusted model with identified covariates
cox.proj.adj <- coxph(Surv(follow_time, as.numeric(alive.f)) ~ low_gait_speed.f + 
                        fev1 + sexM.f + BMI + DSST + Age_enrollment, data = new_project)
summary(cox.proj.adj) #1.8749 (1.5055, 2.33) the association decreased p = 1.97 e-8

ph_test2 <- cox.zph(cox.proj.adj)
print(ph_test2)  # all p values > 0.5, assumption met
plot(ph_test2)   # visual check - line looks flat


#confounding yes 
(3.85 - 1.87) / 3.85 #51%, yes confoundng


#using the gt summary package to put results into a word document table.
#checking these results with previously found values to make sure they match

#crude table 
crude <- cox.proj %>% tbl_regression(exponentiate = T, label = list(low_gait_speed.f ~ "Low Gait Speed"))

#adjusted table 
adjusted <- cox.proj.adj %>%
  tbl_regression(exponentiate = T,
                 label = list(low_gait_speed.f ~ "Low Gait Speed",
                              fev1 ~ "Lung Function",
                              sexM.f ~ "Sex (Male)",
                              BMI ~ "BMI",
                              DSST ~ "Cognitive Score",
                              Age_enrollment ~ "Age at Enrollment"))

#put the tables together 
table.2 <- tbl_merge(list(crude, adjusted), tab_spanner = c("Crude", "Adjusted"))

#print to word
table.2 %>% as_gt() %>% gt::gtsave("table.2.docx")






