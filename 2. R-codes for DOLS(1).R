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
X <- as.matrix(my_data[, 2])

#++++++++++++++++++++++++++++++++++++++++++++++++
# Step 3: DOLS analysis
#++++++++++++++++++++++++++++++++++++++++++++++++
# 2. DOLS Estimation
# Create a constant intercept
intercept <- rep(1, length(y))

# We use the cointRegD function. You need to specify the number of leads and lags.
# Here we use 2 leads and 2 lags as an example.
dols_model <- cointRegD(y = y, x = X, deter = intercept, n.lead = 2, n.lag = 2)
print(dols_model)
