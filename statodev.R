#STAT102 HW1 R code, Yağmur Çınar 2561157

# set seed so the random numbers are reproducible
set.seed(123)

# define population parameters
mu <- 10
sigma <- 2

# define sample size
n <- 20

# define number of repetitions
k <- 1000

# create vectors to store results
xbar <- numeric(k)
s2 <- numeric(k)

# repeat the sampling process k times
for(i in 1:k){

  # generate uniform random numbers from U(0,1), as Barış Hoca requested during lesson.
  u <- runif(n)

  # transform uniform values to normal distribution using inverse CDF
  x <- qnorm(u, mean = mu, sd = sigma)

  # compute sample mean
  xbar[i] <- mean(x)

  # compute sample variance
  s2[i] <- var(x)
}

# compute chi-square statistic
chisq <- ((n-1)*s2)/(sigma^2)

# compute mean and variance values
mean_xbar <- mean(xbar)
var_xbar <- var(xbar)
mean_chisq <- mean(chisq)
var_chisq <- var(chisq)

#VISUALIZATION PART

# plot graphs side by side
par(mfrow=c(1,2))


# histogram of sample mean
hist(xbar,
     probability = TRUE,
     main = "Histogram of Xbar",
     col = "skyblue",
     border = "white",
     ylim = c(0, max(hist(xbar, plot=FALSE, probability=TRUE)$density)*1.35))

# add density curve
lines(density(xbar), col="darkblue", lwd=2)

# write mean and variance values above the histogram
text(x = mean(range(xbar)),
     y = max(hist(xbar, plot=FALSE, probability=TRUE)$density*1.28),
     labels = paste("Mean =", round(mean_xbar,3)))

text(x = mean(range(xbar)),
     y = max(hist(xbar, plot=FALSE, probability=TRUE)$density*1.18),
     labels = paste("Variance =", round(var_xbar,3)))

# histogram of chi-square values
hist(chisq,
     probability = TRUE,
     main = "Histogram of Chi-square",
     col = "palegreen",
     border = "white",
     ylim = c(0, max(hist(chisq, plot=FALSE, probability=TRUE)$density)*1.35))

# add density curve
lines(density(chisq), col="darkgreen", lwd=2)

# write mean and variance values above the histogram
text(x = mean(range(chisq)),
     y = max(hist(chisq, plot=FALSE, probability=TRUE)$density*1.28),
     labels = paste("Mean =", round(mean_chisq,3)))

text(x = mean(range(chisq)),
     y = max(hist(chisq, plot=FALSE, probability=TRUE)$density*1.18),
     labels = paste("Variance =", round(var_chisq,3)))
## to observe the empirical behaviours of the sampling distributions, we run this code several times
