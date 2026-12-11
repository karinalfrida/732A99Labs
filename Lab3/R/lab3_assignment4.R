# Lab 3, Assignment 4: Neural networks
library(neuralnet)

# (1) Learn sin(x) on [0, 10] ----------------------------------------------------
set.seed(1234567890)
Var <- runif(500, 0, 10)
mydata <- data.frame(Var, Sin = sin(Var))
tr <- mydata[1:25, ]    # Training
te <- mydata[26:500, ]  # Test

# Random initialization of the weights in the interval [-1, 1]
# 1 input, 10 hidden units, 1 output: 10 * (1 + 1) + (10 + 1) = 31 weights
winit <- runif(31, -1, 1)

nn <- neuralnet(Sin ~ Var, data = tr, hidden = 10, startweights = winit)

# Plot of the training data (black), test data (blue), and predictions (red)
plot(tr, cex = 2)
points(te, col = "blue", cex = 1)
points(te[, 1], predict(nn, te), col = "red", cex = 1)

# (2) Custom activation functions ----------------------------------------------
linear   <- function(x) x
relu     <- function(x) (x + sqrt(x^2)) / 2  # max(0, x), written so deriv() can differentiate it
softplus <- function(x) log(1 + exp(x))

nn_linear   <- neuralnet(Sin ~ Var, data = tr, hidden = 10,
                         startweights = winit, act.fct = linear)
nn_relu     <- neuralnet(Sin ~ Var, data = tr, hidden = 10,
                         startweights = winit, act.fct = relu)
nn_softplus <- neuralnet(Sin ~ Var, data = tr, hidden = 10,
                         startweights = winit, act.fct = softplus)

# One plot per activation function
par(mfrow = c(1, 3))
for (m in list(list(nn_linear, "Linear"),
               list(nn_relu, "ReLU"),
               list(nn_softplus, "Softplus"))) {
  plot(tr, cex = 2, main = m[[2]], ylim = c(-1.5, 1.5))
  points(te, col = "blue", cex = 1)
  points(te[, 1], predict(m[[1]], te), col = "red", cex = 1)
}
par(mfrow = c(1, 1))

# (3) Predict on [0, 50] with the network from (1) -----------------------------
set.seed(1234567890)
Var_new <- runif(500, 0, 50)
newdata <- data.frame(Var = Var_new, Sin = sin(Var_new))

pred_new <- predict(nn, newdata)

plot(newdata, col = "blue", cex = 1,
     ylim = range(c(newdata$Sin, pred_new)))
points(newdata$Var, pred_new, col = "red", cex = 1)
abline(v = 10, lty = 2)  # End of the training interval

# (4) Limit of the predictions for large x -------------------------------------
nn$weights

W1 <- nn$weights[[1]][[1]]  # input -> hidden: row 1 = bias, row 2 = weight on Var
W2 <- nn$weights[[1]][[2]]  # hidden -> output: row 1 = bias, rows 2-11 = one per hidden unit

# For large x, sigmoid(w0 + w1 * x) -> 1 if w1 > 0 and -> 0 if w1 < 0
limit <- W2[1] + sum(W2[-1][W1[2, ] > 0])
limit

# Check against a prediction far outside the training interval
pred_far <- predict(nn, data.frame(Var = 1000))
pred_far

# (5) Predict x from sin(x) ----------------------------------------------------
set.seed(1234567890)
Var5 <- runif(500, 0, 10)
data5 <- data.frame(Var = Var5, Sin = sin(Var5))

nn5 <- neuralnet(Var ~ Sin, data = data5, hidden = 10, startweights = winit,
                 threshold = 0.1)

pred5 <- predict(nn5, data5)

plot(data5$Sin, data5$Var, col = "blue", cex = 1,
     xlab = "sin(x)", ylab = "x")
points(data5$Sin, pred5, col = "red", cex = 1)
