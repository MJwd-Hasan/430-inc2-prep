library(MASS)
library(class)
library(e1071)
library(tidyverse)
library(ISLR2)


# Load the data

train <- Pima.tr
test <- Pima.te
actual <- test$type

# Logistic-Regression: predict "Yes" if probabolity > 0.5 (threshold)
lr_fit <- glm(type ~ ., data = Pima.tr, family = binomial)
lr_prob <- predict(lr_fit, test, type = 'response')

p_lr <- ifelse(lr_prob > 0.5, "Yes", "No")



# PDA
p_lda <- predict(lda(type ~ ., data = train), test)$class

# QDA
p_qda <- predict(qda(type ~ ., data = train), test)$class

x_train <- scale(train[, -8])
x_test <- scale(train[, -8], center = attr(x_train, "scaled:center"),
                scale = attr(x_train, "scaled:scale"))


# KNN (direct predition)
set.seed(123)
p_knn <- knn(x_train, x_test, cl = train$type, k = 5)


# Naive-Bayes (direct prediction)
p_nb <- predict(naiveBayes(type ~ ., data = train), test)

get_metrices <- function(pred){
  pred <- as.character(pred)
  act <- as.character(actual)
  
  TP <- sum(pred == "Yes" & act == "Yes")
  FP <- sum(pred == "Yes" & act == "No")
  TN <- sum(pred == "No" & act == "No")
  FN <- sum(pred == "No" & act == "Yes")
  
  n <- TP + FP + TN + FN
  
  accuracy <- (TP + TN) / n
  
  sensitivity <- TP / (TP + FN)
  specificity <- TN / (TN + FP)
  precision <- TP / (TP + FP)
  npv <- TN / (TN + FN)
  f1 <- 2 * (precision * sensitivity) / (precision + sensitivity)
  
  balanced <- (sensitivity + specificity)  / 2
  
  # kappa
  pe <- ((TP + FP) * (TP + FN) + (TN + FN) * (TN + FP)) / n^2 # sum based on TP and FN side-by-side
  kappa <- (accuracy - pe) / (1-pe)
  
  # MCC
  mcc <- (TP * TN - FP * FN) / sqrt((TP + FP) *
                                      (TP + FN) *
                                      (FN + TN) *
                                      (FP + TN))
  
  return(c(
    Accuracy = accuracy,
    Sensitivity = sensitivity,
    Specificity = specificity,
    Precision = precision,
    NPV = npv, 
    F1 = f1,
    BalancedAcc = balanced,
    Kappa = kappa,
    MCC = mcc
  ))
}


results <- rbind(
  Logistic = get_metrices(p_lr),
  LDA = get_metrices(p_lda),
  QDA = get_metrices(p_qda),
  KNN = get_metrices(p_knn),
  NAiveBayes = get_metrices(p_nb)
)

results


# library(boot)

set.seed(42)
# function to caulculate the Alpha
alpha.fn <- function(data, i){
  X <- data$X[i]
  Y <- data$Y[i]
  
  (var(X) - cov(X, Y)) / (var(X) + var(Y) - 2 * cov(X, Y))
}

n <- nrow(Portfolio)

alpha.fn(Portfolio, 1:n)


# Alpha using single bootstrap sample
boot.sample1 <- sample(n, n, replace = T)
alpha.fn(Portfolio, boot.sample1)


# 1000 bootstrap sampling
boot.results1 <- boot(Portfolio, alpha.fn, R = 1000)
boot.results1

cat("Mean boot results", mean(boot.results1$t), "\n")
boot.ci(boot.out = boot.results1, conf  = 0.95, type = 'perc')




set.seed(42)

boot.fn <- function(data, size){
  coef(lm(mpg~horsepower, data = data, subset = size))
}

n <- nrow(Auto)

boot.fn(Auto, 1:n)

# Now sample as you desire
boot.sample1 <- sample(n, n, replace = T)
boot.fn(Auto, boot.sample1)
# Generating 1000 bootstrap and results
boot.results2 <- boot(Auto, boot.fn, R = 1000)
boot.results2

boot.ci(boot.out = boot.results2, conf = 0.95, type = "perc")

mean(boot.results2$t)

set.seed(42)

x <- rnorm(100, mean=10, sd = 2)

mu.hat <- mean(x)
sigma.hat <- sd(x)
n <- length(x)

param.boot.fn <- function() {
  x.star <- rnorm(n, mean = mu.hat, sd = sigma.hat)
  mean(x.star)
}

param.boot.results <- replicate(1000, param.boot.fn())
cat("Mean of parameter bootstrap for mean 10 and standard deviation 2 is:",mean(param.boot.results), "\n")
cat("Standard Deviation of parameter bootstrap for mean 10 and standard deviation 2 is:", sd(param.boot.results), "\n")


quantile(param.boot.results, c(0.025, 0.975))


# End of Bootstrap here









### canonical correlation analysis
library(ggplot2)
library(GGally)
library(CCA)
library(CCP)


###  Libraries to be used ###
#library(ggplot2)
#library(GGally)
#library(CCA)
#library(CCP

data <- read.csv("mmreg.csv")
colnames(data) <- c("control", "concept", "motivation", "read", "write", "science", "female")


psych <- data[, 1:3]
acad <- data[, 4:8]

ggpairs(psych)
matcor(psych, acad)


cc1 <- cc(psych, acad)

# canonical correaltions
cc1$cor


# raw canonical correlation
cc1[3:4]


# canonical loadings
cc2 <- comput(psych, acad, cc1)

# display loadings
cc2[3:6]

rho <- cc1$cor

n <- dim(psych)[1]
p <- length(psych)
q <- length(acad)

p.asym(rho, n, p, q, tstat = "Wilks")
p.asym(rho, n, p, q, tstat = "Hotelling")
p.asym(rho, n, p, q, tstat = "Pillai")


s1 <- diag(sqrt(diag(cov(psych))))
s1 %*% cc1$xcoef

s2 <- diag(sqrt(diag(cov(acad))))
s2 %*% cc1$ycoef
