install.packages("mlogit")
library(mlogit)

mydata <- read.csv("Commute_Mode.csv")
head(mydata)


# 1. import wtih mloit.data
commute <- mlogit.data(mydata, shape = "long", choice = "choice", alt.var = "mode", chid.var = "id")
head(commute)

# 2. use mlogit function
ml.res <- mlogit(choice~cost+time, commute)
summary(ml.res)

# 4. compute predicted choice prob
head(fitted(ml.res, outcome=FALSE))

# 5. calculate marginal effects
cost.avg <- tapply(commute$cost, commute$mode, mean)
cost.avg

time.avg <- tapply(commute$time, commute$mode, mean)
time.avg

xval <- data.frame(cost = cost.avg, time = time.avg)
xval

effects(ml.res, covariate = "time", data = xval)
