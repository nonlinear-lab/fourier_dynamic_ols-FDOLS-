#++++++++++++++++++++++++++++++++++++++++++++++++
# Step 1: set a dorking directory and library
#++++++++++++++++++++++++++++++++++++++++++++++++
setwd("C:/R/fmols")

# load the package
# install.packages("cointReg")
library(cointReg)

#++++++++++++++++++++++++++++++++++++++++++++++++
# Step 2: load data
#++++++++++++++++++++++++++++++++++++++++++++++++
my_data <- read.csv("data(2).csv")

# get y
# y <- my_data$Y with name
y <- my_data[, 1]

# get X
# X <- as.matrix(my_data$X) with name
x <- as.matrix(my_data[, 2])

#++++++++++++++++++++++++++++++++++++++++++++++++
# Step 3: DOLS analysis
#++++++++++++++++++++++++++++++++++++++++++++++++
# Manual DOLS Function
manual_dols <- function(y, x, n_leads, n_lags) {
  # Ensure inputs are matrices
  y <- as.matrix(y)
  x <- as.matrix(x)
  T <- nrow(x)

  # 1. First difference of x
  dx <- diff(x)

  # 2. Create leads and lags matrix for dx
  # We lose 1 observation due to differencing, plus leads and lags
  valid_idx <- (n_lags + 2):(T - n_leads)

  # Trim y and x to match the valid indices
  y_trim <- y[valid_idx, , drop = FALSE]
  x_trim <- x[valid_idx, , drop = FALSE]

  # Initialize the augmented regressor matrix with the base x variable
  X_aug <- x_trim

  # Populate leads and lags of dx
  for (j in (-n_leads):n_lags) {
    # If j is negative, it's a lead. If positive, it's a lag.
    dx_shifted <- dx[(valid_idx - 1 - j), , drop = FALSE]
    X_aug <- cbind(X_aug, dx_shifted)
  }

  # 3. Add an intercept
  X_aug <- cbind(1, X_aug)

  # 4. Standard OLS Estimation: (X'X)^(-1) X'Y
  beta_hat <- solve(t(X_aug) %*% X_aug) %*% t(X_aug) %*% y_trim

  # The first coefficient is the intercept, the second is our cointegrating vector
  return(beta_hat[2, 1]) }

#++++++++++++++++++++++++++++++++++++++++++++++++
# Step 4: Run the function and print the result!
#++++++++++++++++++++++++++++++++++++++++++++++++

# Call the function using your 'y' and 'x' data, specifying leads and lags
my_result <- manual_dols(y = y, x = x, n_leads = 2, n_lags = 2)

# Print the result to the console
cat("My Manual DOLS Estimate is:", my_result, "\n")
