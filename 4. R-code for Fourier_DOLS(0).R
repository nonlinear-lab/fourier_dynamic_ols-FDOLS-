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
# Step 3: To create Fourier function
#++++++++++++++++++++++++++++++++++++++++++++++++
k      <- 4
n_leads <- 2
n_lags  <- 2
N_total <- nrow(x)
valid_idx <- (n_lags + 2):(N_total - n_leads)
t_index <- 1:N_total
# t_index <- valid_idx
sin_term <- sin(2 * pi * k * t_index / N_total)
cos_term <- cos(2 * pi * k * t_index / N_total)
deter <- cbind(1, sin_term, cos_term)

#++++++++++++++++++++++++++++++++++++++++++++++++
# Step 4: To run FDOLS
#++++++++++++++++++++++++++++++++++++++++++++++++

# We use the cointRegD function. You need to specify the number of leads and lags.
# Here we use 2 leads and 2 lags as an example.
dols_model <- cointRegD(y = y, x = x, deter = deter, n.lead = 2, n.lag = 2)
print(dols_model)
