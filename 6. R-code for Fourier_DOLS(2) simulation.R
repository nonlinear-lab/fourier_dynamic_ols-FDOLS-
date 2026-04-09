#+++++++++++++++++++++++=======++++++++++
# Step 1:  library and data generation
#++++++++++++++++++++++++++++++++++++++++
library(cointReg)
reps<- 1000
fn  <- 5
mout<- matrix(data=NA,nrow=reps,ncol=fn)
for (f in 1:fn) {
  for (j in 1:reps) {
    T <- 200
    k       <- f
    n_leads <- 2
    n_lags  <- 2
    u_x <- rnorm(T, mean = 0, sd = 1)
    x <- cumsum(u_x)
    u_y <- arima.sim(model = list(ar = 0.6), n = T, sd = 1)
    y <- 10 + 2.5 * x + u_y
    y <- as.matrix(y)
    x <- as.matrix(x)
    N_total <- nrow(x)
    dx <- diff(x)
    t_index <- 1:N_total
    sin_term <- sin(2*pi*k*t_index/N_total)
    cos_term <- cos(2*pi*k*t_index/N_total)
    deter <- cbind(1, sin_term, cos_term)
    dols_model <- cointRegD(y = y, x = x, deter = deter, n.lead = 2, n.lag = 2)
    fdols   <- dols_model$theta[4]
    mout[j,f]   <- fdols
   }
}
# empirical distribution
percen <- c(0.01, 0.05, 0.10, 0.50, 0.90, 0.95, 0.99)
ed     <- apply(mout, 2, quantile, probs = percen, na.rm = TRUE)
print(ed)
plot(mout[,1], type="l", col="black", ylab="", xlab="", main="simulation k=1")
plot(mout[,2], type="l", col="black", ylab="", xlab="", main="simulation k=2")
plot(mout[,3], type="l", col="black", ylab="", xlab="", main="simulation k=3")
plot(mout[,4], type="l", col="black", ylab="", xlab="", main="simulation k=4")
plot(mout[,5], type="l", col="black", ylab="", xlab="", main="simulation k=5")
