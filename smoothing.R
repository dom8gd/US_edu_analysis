# LOESS, NW, & Spline Smoothing
library(dplyr)
library(ggplot2)
set.seed(1234)


# West
plss <- predict(loess(effort~necm_fundinggap_state, 
                      data=west, span = 0.85), newdata=west)

mean.plss <- mean(plss)

ytrue <- west$effort

# bias
bias.lpss <- mean.plss - ytrue

# variance

var.lpss <- (plss-mean.plss)^2/154


# MSE
mse.lpss <- bias.lpss^2 + var.lpss


par(mfrow=c(3,1))
plot(bias.lpss, type="l", ylim=c(min(bias.lpss), max(bias.lpss)), col="darkgreen", main="West",
     cex.main=2)

plot(var.lpss, type="l", ylim=c(min(var.lpss), max(var.lpss)), col="red")

plot(mse.lpss, type="l", ylim=c(min(mse.lpss), max(mse.lpss)), col="blue")





# Mid-west

mwlss <- predict(loess(effort~necm_fundinggap_state, data=midwest, span = 0.85), newdata=midwest)

mean.mwlss <- mean(mwlss)

ytrue1 <- midwest$effort

# bias
bias.mwss <- mean.mwlss - ytrue1

# variance

var.mwss <- (mwlss-mean.mwlss)^2/168


# MSE
mse.mwss <- bias.mwss^2 + var.mwss

par(mfrow=c(3,1))
plot(bias.mwss, type="l", ylim=c(min(bias.mwss), max(bias.mwss)), col="darkgreen", main="Midwest",
     cex.main=2)

plot(var.mwss, type="l", ylim=c(min(var.mwss), max(var.mwss)), col="red")

plot(mse.mwss, type="l", ylim=c(min(mse.mwss), max(mse.mwss)), col="blue")



# South

solss <- predict(loess(effort~necm_fundinggap_state, data=south, span = 0.85), newdata=south)
length(solss)

mean.solss <- mean(solss)

ytrue2 <- south$effort

# bias
bias.soss <- mean.solss - ytrue2

# variance

var.soss <- (solss-mean.solss)^2/224


# MSE
mse.soss <- bias.soss^2 + var.soss

par(mfrow=c(3,1))
plot(bias.soss, type="l", ylim=c(min(bias.soss), max(bias.soss)), col="darkgreen", main="South",
     cex.main=2)

plot(var.soss, type="l", ylim=c(min(var.soss), max(var.soss)), col="red")

plot(mse.soss, type="l", ylim=c(min(mse.soss), max(mse.soss)), col="blue")





# Northeast

nelss <- predict(loess(effort~necm_fundinggap_state, data=northeast, span = 0.85), newdata=northeast)

mean.nelss <- mean(nelss)

ytrue4 <- northeast$effort

# bias
bias.ness <- mean.nelss - ytrue4

# variance

var.ness <- (nelss-mean.nelss)^2/179


# MSE
mse.ness <- bias.ness^2 + var.ness

par(mfrow=c(3,1))
plot(bias.ness, type="l", ylim=c(min(bias.ness), max(bias.ness)), col="darkgreen", main="Northeast",
     cex.main=2)

plot(var.ness, type="l", ylim=c(min(var.ness), max(var.ness)), col="red")

plot(mse.ness, type="l", ylim=c(min(mse.ness), max(mse.ness)), col="blue")



