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

xbar <- colMeans(loan.data[,2:10])
xbeta <- crossprod(c(1,xbar),beta)

curve(exp(c(xbeta))*a*x^(a-1),xlim=c(0,20),xlab="Time",ylab = "Hazard")

# 4. plot the density function of the duration

curve(dweibull(x, shape=a, scale = exp(-xbeta/a)), xlab = "Churn Time", ylab = "density", xlim = c(0,20), ylim =c(0,0.11))
hist(loan.data$ChurnTime[loan.data$Censored==0], breaks = 40, freq = FALSE, add = TRUE, col = NULL)
