#Question 2
source("852_project_cleaning.R")
library(survival)
library(survminer)

#Is low gait speed associated with mortality?
#use only covoriates that show association
source("852_project_Q1.R")
#kaplan meier curve
#log rank test 
#COXPH regression 

km.proj <- survfit(Surv(follow_time, as.numeric(alive.f)) ~ low_gait_speed.f, data = new_project)
ggsurvplot(km.proj, pval = T, pval.method = T, 
           xlab = "Time",
           ylab = "Survival Probability",
           title = "Survival Curves for Low Gait Speed vs High Gait Speed",
           legend.labs = c("Normal Gait Speed", "Low Gait Speed"))

#visually, the lines appear separate, and the log rank test agrees. 

survdiff(Surv(follow_time, as.numeric(alive.f)) ~ low_gait_speed.f, data = new_project)
# p = 0.002, significant


#fit a crude coxph regression 
cox.proj <- coxph(Surv(follow_time, as.numeric(alive.f)) ~ low_gait_speed.f, data = new_project)
summary(cox.proj) #3.85 (3.295, 4.519) p = 2e-16 

ph_test1 <- cox.zph(cox.proj)
print(ph_test1)  # p = 0.12, assumption met, but 0.12 is relatively small
plot(ph_test1)   # visual check - line looks flat. 
