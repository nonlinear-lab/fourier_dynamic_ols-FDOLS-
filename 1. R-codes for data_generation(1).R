#+++++++++++++++++++++++++++++++++
# Step 1: set a dorking directory
#+++++++++++++++++++++++++++++++
setwd("C:/R/fmols")

#+++++++++++++++++++++++++++++++++
# Step 2:  Define the data
#+++++++++++++++++++++++++++++++
# 1. Set seed for reproducibility
set.seed(42)

# 2. Define sample size
T <- 200

# 3. Generate X as a Random Walk (an I(1) process)
u_x <- rnorm(T, mean = 0, sd = 1)
X <- cumsum(u_x)

#+++++++++++++++++++++++++++++++++
# Step 3:  Generate data
#+++++++++++++++++++++++++++++++
# 1. Generate a serially correlated stationary error term for Y
# This simulates the serial correlation that FMOLS/DOLS are designed to fix
u_y <- arima.sim(model = list(ar = 0.6), n = T, sd = 1)

# 2. Generate Y (Cointegrated with X)
# True intercept = 10, True Beta = 2.5
Y <- 10 + 2.5 * X + u_y

# 3. Plot the data just to see them move together (optional)
plot(X, type="l", col="blue", ylim=range(c(X,Y)), ylab="Values", main="Simulated Cointegrated Data")
lines(Y, col="red")
legend("topleft", legend=c("X (Regressor)", "Y (Dependent)"), col=c("blue", "red"), lty=1)

# 4. Combine Y and X into a single dataset
my_data <- data.frame(Y = Y, X = X)

# 5. Look at the first 6 rows in the console
head(my_data)

# 6. Save the data to your hard drive
write.csv(my_data, file = "data(1).csv", row.names = FALSE)
