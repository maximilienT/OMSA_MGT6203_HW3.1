#install.packages("survival")
library(survival)

loan.data <- read.csv("Bank_Attrition.csv")

# 1. Estimate proportional hazard model with the weibull distribution
surv.reg <- survreg(Surv(ChurnTime,1-Censored)~.-CustomerID, data = loan.data, dist = "weibull")
summary(surv.reg)                    

# 2. Transform the B estimates and shape parameter A in weibull model
a <- 1/surv.reg$scale

beta <- -coef(surv.reg)*a

# 3. plot the hazard function