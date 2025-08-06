library(survival)
library(tidyverse)
data(cancer)
View(ovarian)

# This creates a survival object, S1, using the Surv() function:
# "Create a survival object representing the survival time and 
#  censoring status for each subject in the ovarian dataset."

ovarian_survival <- Surv(ovarian$futime, ovarian$fustat)

# Survival Times
# A + indicates a censored observation
# (ie. the event [death] did not occur during the study period)
# No + means the event did not occur
ovarian_survival


# To do K-M in R 

fit <- survfit(Surv(futime, fustat)~1, data = ovarian)
summary(fit)

#   | Column         | Meaning                                                                         |
#   | -------------- | ------------------------------------------------------------------------------- |
#   | `time`         | Time in days when an event (death) occurred                                     |
#   | `n.risk`       | Number of patients still at risk (alive and not censored) just before that time |
#   | `n.event`      | Number of events (deaths) that occurred at that time                            |
#   | `survival`     | Estimated survival probability at that time                                     |
#   | `std.err`      | Standard error of the survival estimate                                         |
#   | `lower 95% CI` | Lower bound of the 95% confidence interval for survival                         |
#   | `upper 95% CI` | Upper bound of the 95% confidence interval                                      |
  
  
plot(fit, xlab = 't', ylab= expression(hat(S)*'(t)'))


ovarian_survival_2 <- survreg(Surv(futime,fustat)~1,ovarian, dist='exponential')
summary(ovarian_survival_2)

# In the R output, lamba = exp(-(intercept)) = exp(-7.17)

# Therefore, S(t) = exp(-exp(-7.17)t)

# Plot - parametric estimate 

plot(fit, xlab = 't', ylab= expression(hat(S)*'(t)'))
curve(exp(-(exp(-ovarian_survival_2$coefficients)*x)),
      col = 'red', 
      add = T)


# In Class Exercise -------------------------------------------------------

# Use the lung dataset under “cancer”

head(lung)
View(lung)

# Preliminary / Explanatory Questions

### How many subjects in the beginning?

nrow(lung)
# there are 228 subjects

### How many were censored and how many were observed?

table(lung$status)
# there are 63 censored subjects 
# and 165 uncensored subjects

lung_survival <- Surv(lung$time,lung$status)
lung_survival

# Find the KM estimate of the survival function and plot it 
# along with 95% confidence interval

lung_survfit <- survfit(lung_survival~1, data = lung)
summary(lung_survfit)

lung_survreg <- survreg(lung_survival~1, data = lung, dist = 'exponential')
summary(lung_survreg)


plot(lung_survfit, xlab = 't', ylab= expression(hat(S)*'(t)'))
curve(exp(-(exp(-lung_survreg$coefficients)*x)),
      col = 'red', 
      add = T)


# Day 2  ------------------------------------------------------------------

head(lung)
View(lung)

str(lung)

survboth <- 
  survfit(Surv(lung$time,lung$status)~lung$sex, conf.type="plain")

plot(survboth,lty=1:2,xlab="Time (days)",ylab="Survival")
legend(5,0.2,c("male","female"),lty=1:2)

# perform a logrank test to test for difference in survival rates across males and females 

survdiff(Surv(lung$time, lung$status)~lung$sex)

# how many levels of ph.ecog, there are 4 levels

unique(lung$ph.ecog)

survdiff(Surv(lung$time, lung$status)~lung$ph.ecog)

# 0 1 2 3

install.packages('survminer')
library(survminer)

pairwise_survdiff(Surv(time, status)~ph.ecog, data = lung)

# Hazard Ratio  -----------------------------------------------------------

# Find the hazard ratio for females vs males 

coxph(Surv(time, status)~sex, data = lung)

# Find the hazard ratio for age

coxph(Surv(time, status)~age, data = lung)

# hazard ratio of 1.02 

# for every 1 unit increase in age the hazard is multiplied by 1.02
# can also say you have a 2% increase for every 1 unit increase in age

# hazard is expected to increase with age

# we have decreasing survival probability with age


## 

coxph(Surv(time, status)~sex+age+as.numeric(ph.ecog), data = lung)
 



