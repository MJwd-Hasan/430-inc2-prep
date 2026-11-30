# Loading packages
library(MASS)
library(class)
library(e1071)

# Data 
train <- Pima.tr
test  <- Pima.te

perf <- function(pred, actual) {
  tab  <- table(Predicted = pred, Actual = actual)
  TP <- tab["Yes", "Yes"]
  TN <- tab["No", "No"]
  FP <- tab["Yes", "No"]
  FN <- tab["No", "Yes"]
  n  <- sum(tab)
  acc  <- (TP + TN) / n
  sens <- TP / (TP + FN)
  spec <- TN / (TN + FP)
  prec <- TP / (TP + FP)
  npv  <- TN / (TN + FN)
  f1   <- 2 * prec * sens / (prec + sens)
  bacc <- (sens + spec) / 2
  pe   <- ((TP + FP) * (TP + FN) + (TN + FN) * (TN + FP)) / n^2
  kap  <- (acc - pe) / (1 - pe)
  mcc  <- (TP * TN - FP * FN) /
    sqrt((TP + FP) * (TP + FN) * (TN + FP) * (TN + FN))
  c(Accuracy = acc, Sensitivity = sens, Specificity = spec,
    Precision = prec, NPV = npv, F1 = f1,
    BalancedAcc = bacc, Kappa = kap, MCC = mcc)
}

# Logistic Regression
fit_lr  <- glm(type ~ ., data = train, family = binomial)
prob_lr <- predict(fit_lr, test, type = "response")
pred_lr <- factor(ifelse(prob_lr > 0.5, "Yes", "No"), levels = c("No", "Yes"))
table(Predicted = pred_lr, Actual = test$type)

# LDA
fit_lda  <- lda(type ~ ., data = train)
pred_lda <- predict(fit_lda, test)$class
table(Predicted = pred_lda, Actual = test$type)

# QDA
fit_qda  <- qda(type ~ ., data = train)
pred_qda <- predict(fit_qda, test)$class
table(Predicted = pred_qda, Actual = test$type)

# KNN
x_train <- scale(train[, -8])
x_test  <- scale(test[, -8],
                 center = attr(x_train, "scaled:center"),
                 scale  = attr(x_train, "scaled:scale"))
set.seed(123)
pred_knn <- knn(x_train, x_test, cl = train$type, k = 5)
table(Predicted = pred_knn, Actual = test$type)

# Naive Bayes
fit_nb  <- naiveBayes(type ~ ., data = train)
pred_nb <- predict(fit_nb, test)
table(Predicted = pred_nb, Actual = test$type)

# Comparison
results <- rbind(
  Logistic    = perf(pred_lr,  test$type),
  LDA         = perf(pred_lda, test$type),
  QDA         = perf(pred_qda, test$type),
  KNN         = perf(pred_knn, test$type),
  NaiveBayes  = perf(pred_nb,  test$type)
)
round(results, 3)


library(ISLR2)

# need library(ISLR2)
train <- sample(nrow(Auto), 0.7 * nrow(Auto))

lm.fit1 <- glm(mpg~horsepower, data = Auto, subset = train) # linear model


# Linear Results
mse_train <- mean((Auto$mpg - predict(lm.fit1, newdata = Auto))[train]^2)


mse_test <- mean((Auto$mpg - predict(lm.fit1, newdata = Auto))[-train]^2)


cat("Linear MSE Train and Test", mse_train, mse_test, "\n")

lm.fit2 <- glm(mpg~poly(horsepower, 2), data = Auto, subset = train) # quadratic model

# Quadratic Results
mse_train.2 <- mean((Auto$mpg - predict(lm.fit2, newdata = Auto))[train]^2)


mse_test.2 <- mean((Auto$mpg - predict(lm.fit2, newdata = Auto))[-train]^2)

cat("Quadratic MSE Train and Test", mse_train.2, mse_test.2, "\n")

lm.fit3 <- glm(mpg~poly(horsepower, 3), data = Auto, subset = train) # cubic model

# Quadratic Results
mse_train.3 <- mean((Auto$mpg - predict(lm.fit3, newdata = Auto))[train]^2)


mse_test.3 <- mean((Auto$mpg - predict(lm.fit2, newdata = Auto))[-train]^2)


cat("Cubic MSE Train and Test", mse_train.3, mse_test.3, "\n")



# need library(ISLR2)
train <- sample(nrow(Auto), 0.7 * nrow(Auto))

lm.fit1 <- glm(mpg~horsepower, data = Auto, subset = train) # linear model


# Linear Results
mse_train <- mean((Auto$mpg - predict(lm.fit1, newdata = Auto))[train]^2)


mse_test <- mean((Auto$mpg - predict(lm.fit1, newdata = Auto))[-train]^2)


cat("Linear MSE Train and Test", mse_train, mse_test, "\n")

lm.fit2 <- glm(mpg~poly(horsepower, 2), data = Auto, subset = train) # quadratic model

# Quadratic Results
mse_train.2 <- mean((Auto$mpg - predict(lm.fit2, newdata = Auto))[train]^2)


mse_test.2 <- mean((Auto$mpg - predict(lm.fit2, newdata = Auto))[-train]^2)

cat("Quadratic MSE Train and Test", mse_train.2, mse_test.2, "\n")

lm.fit3 <- glm(mpg~poly(horsepower, 3), data = Auto, subset = train) # cubic model

# Quadratic Results
mse_train.3 <- mean((Auto$mpg - predict(lm.fit3, newdata = Auto))[train]^2)


mse_test.3 <- mean((Auto$mpg - predict(lm.fit2, newdata = Auto))[-train]^2)


cat("Cubic MSE Train and Test", mse_train.3, mse_test.3, "\n")

# single fit — don't reuse the name cv.err
cv.single <- cv.glm(Auto, glmfit = glm.fit, K = 10)
cat("10 Fold Cross Validation MSE:", cv.single$delta[1])

# loop — preallocate numeric vector
cv.err <- rep(0, 10)
for (i in 1:10) {
  glm.fit <- glm(mpg ~ poly(horsepower, i), data = Auto)
  cv.err[i] <- cv.glm(data = Auto, glmfit = glm.fit, K = 10)$delta[1]
}

results.10 <- rbind(
  Polynomial = 1:10,
  MSE        = cv.err
)

cat("The minimum CV MSE", min(cv.err),
    "for polynomial value", results.10["Polynomial", which.min(cv.err)])