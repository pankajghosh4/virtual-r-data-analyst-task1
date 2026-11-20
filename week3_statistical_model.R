# Week 3: Statistical Analysis and Predictive Modeling using R
# Dataset: iris_week3.csv (keep this file in the same folder)
# Outcome: petal_length; predictors: sepal_length, sepal_width, petal_width

iris_data <- read.csv("iris_week3.csv")
iris_data$species <- factor(iris_data$species)
str(iris_data)
summary(iris_data)
cat("Rows:", nrow(iris_data), " Columns:", ncol(iris_data), "\n")

# 1. Descriptive statistics by species
aggregate(cbind(sepal_length, sepal_width, petal_length, petal_width) ~ species,
          data=iris_data, FUN=mean)
aggregate(cbind(sepal_length, sepal_width, petal_length, petal_width) ~ species,
          data=iris_data, FUN=sd)

# 2. Hypothesis test: petal length differs between setosa and virginica
# H0: the two population means are equal; H1: they differ
setosa <- subset(iris_data, species=="setosa")$petal_length
virginica <- subset(iris_data, species=="virginica")$petal_length
t.test(setosa, virginica, var.equal=FALSE)

# 3. Correlation and normality check
cor.test(iris_data$sepal_length, iris_data$petal_length, method="pearson")
cor.test(iris_data$sepal_length, iris_data$petal_length, method="spearman")
# Normality is checked on model residuals, not assumed from each raw variable
model <- lm(petal_length ~ sepal_length + sepal_width + petal_width,
            data=iris_data)
shapiro.test(residuals(model))

# 4. Multiple linear regression
summary(model)
confint(model)

# 5. Diagnostic plots and Breusch-Pagan test (install lmtest once if needed)
par(mfrow=c(2,2))
plot(model)
par(mfrow=c(1,1))
# install.packages("lmtest") # run once if package is not installed
if (requireNamespace("lmtest", quietly=TRUE)) {
  lmtest::bptest(model)
}

# 6. Five-fold cross-validation (fixed seed for reproducibility)
set.seed(42)
k <- 5
fold_id <- sample(rep(1:k, length.out=nrow(iris_data)))
cv_results <- data.frame(actual=iris_data$petal_length, predicted=NA_real_)
for (fold in 1:k) {
  train <- iris_data[fold_id != fold, ]
  test  <- iris_data[fold_id == fold, ]
  fit <- lm(petal_length ~ sepal_length + sepal_width + petal_width,
            data=train)
  cv_results$predicted[fold_id == fold] <- predict(fit, newdata=test)
}
cv_rmse <- sqrt(mean((cv_results$actual-cv_results$predicted)^2))
cv_mae <- mean(abs(cv_results$actual-cv_results$predicted))
cv_r2 <- 1 - sum((cv_results$actual-cv_results$predicted)^2) /
              sum((cv_results$actual-mean(cv_results$actual))^2)
cat("5-fold CV RMSE:", cv_rmse, "\n")
cat("5-fold CV MAE:", cv_mae, "\n")
cat("5-fold CV R-squared:", cv_r2, "\n")

# 7. Save model diagnostics and CV plot
png("week3_residuals_vs_fitted.png", width=1000, height=700, res=120)
plot(fitted(model), residuals(model), xlab="Fitted values",
     ylab="Residuals", main="Residuals vs Fitted")
abline(h=0, lty=2)
dev.off()

png("week3_cv_observed_predicted.png", width=1000, height=700, res=120)
plot(cv_results$actual, cv_results$predicted,
     xlab="Observed petal length", ylab="CV predicted petal length",
     main="Five-fold cross-validation")
abline(0, 1, lty=2)
dev.off()
