#Question 4
source("852_project_Q3.R")
library(multcomp)
library(gtsummary)

#Is the association between low gait speed and mortality the same in males and females

#same model, but add sex as a modifier variable instead of a traditional confounding var
cox.proj.adj.emm <- coxph(Surv(follow_time, as.numeric(alive.f)) ~ low_gait_speed.f * sexM.f + 
                            fev1 + BMI + DSST + Age_enrollment, data = new_project)
summary(cox.proj.adj.emm) #0.9831 (.6405, 1.41) p = 8.05, cannot reject null.


#glht testing
#isolate the interaction term
Int.base1 <- matrix(c(0,0,0,0,0,0,1), 1)
inter1 <- glht(cox.proj.adj.emm, linfct=Int.base1)
summary(inter1) #p = 0.805, not significant


ph_test3 <- cox.zph(cox.proj.adj.emm)
print(ph_test3)  # all p > 0.05 , assumption is met
plot(ph_test3)   # visual check - line looks flat.

#split dataset by sex 
new_project.m <- new_project %>% subset(sexM.f == 1)
new_project.f <- new_project %>% subset(sexM.f == 0)

#report results for male 
#create male model
male <- coxph(Surv(follow_time, as.numeric(alive.f)) ~ low_gait_speed.f + 
                                    fev1 + BMI + DSST + Age_enrollment, data = new_project.m)
summary(male) #1.905, (1.l422, 2.55) p = 1.53e-5

#assumptions
ph_testm <- cox.zph(male)
print(ph_testm)  # age enrollment is < 0.05, assumption not met
plot(ph_testm)   # visual check - line looks flat with a little upward trend

#report results for female
#create female model
female <- coxph(Surv(follow_time, as.numeric(alive.f)) ~ low_gait_speed.f + 
                fev1 + BMI + DSST + Age_enrollment, data = new_project.f)
summary(female) #1.79, (1.28, 2.51) p = 0.0006

ph_testf <- cox.zph(female)
print(ph_testf)  # all p > 0.05, assumptions met
plot(ph_testf)   # visual check - line looks relatively flat

#making the table 

#using gtsummary package 

#make male table 
male_tab <- male %>% tbl_regression(exponentiate = T, label = list(low_gait_speed.f ~ "Low Gait Speed",
                                                                   fev1 ~ "Lung Function",
                                                                   BMI ~ "BMI",
                                                                   DSST ~ "Cognitive Score",
                                                                   Age_enrollment ~ "Age at Enrollment"))
#make female table 
female_tab <- female %>% tbl_regression(exponentiate = T, list(low_gait_speed.f ~ "Low Gait Speed",
                                                               fev1 ~ "Lung Function",
                                                               BMI ~ "BMI",
                                                               DSST ~ "Cognitive Score",
                                                               Age_enrollment ~ "Age at Enrollment"))

#combine the two
table.3 <- tbl_merge(list(male_tab, female_tab), tab_spanner = c("Male", "Female"))

#print to word 
table.3 %>% as_gt() %>% gt::gtsave("table.3.docx")



