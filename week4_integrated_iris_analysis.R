# WEEK 4: Integrated Iris analysis (Weeks 1–3)
# Run in R / RStudio. Base R is sufficient; ggplot2 and lmtest are optional.
# The original datasets::iris has 150 rows and no missing values.

# 1. Load and inspect the original dataset
data(iris)
d <- iris
names(d) <- c("sepal_length","sepal_width","petal_length","petal_width","species")
d$species <- factor(d$species)
str(d); dim(d); summary(d)
colSums(is.na(d))

# 2. Week 1 teaching demonstration: introduce five NA cells
d_missing <- d
na_cells <- list(c(1,"sepal_length"), c(12,"sepal_width"),
                 c(55,"petal_length"), c(103,"petal_width"),
                 c(140,"sepal_length"))
for (cell in na_cells) d_missing[cell[[1]], cell[[2]]] <- NA
colSums(is.na(d_missing))

# Group-wise median imputation for numeric columns
num_cols <- c("sepal_length","sepal_width","petal_length","petal_width")
d_clean <- d_missing
for (v in num_cols) {
  d_clean[[v]] <- ave(d_clean[[v]], d_clean$species,
                      FUN=function(x) {
                        x[is.na(x)] <- median(x, na.rm=TRUE)
                        x
                      })
}
stopifnot(sum(is.na(d_clean[num_cols])) == 0)

# Duplicate check and IQR outlier flags (do not delete automatically)
sum(duplicated(d_clean))
outlier_flags <- lapply(num_cols, function(v) {
  q <- quantile(d_clean[[v]], c(.25,.75))
  i <- IQR(d_clean[[v]])
  which(d_clean[[v]] < q[1]-1.5*i | d_clean[[v]] > q[2]+1.5*i)
})
names(outlier_flags) <- num_cols

# One-hot encoding and a separate min-max normalized copy
species_dummy <- model.matrix(~ species - 1, data=d_clean)
d_scaled <- d_clean
for (v in num_cols) {
  rng <- range(d_clean[[v]])
  d_scaled[[v]] <- (d_clean[[v]]-rng[1])/(rng[2]-rng[1])
}
write.csv(d_clean, "week4_cleaned_iris.csv", row.names=FALSE)

# 3. Week 2 visualizations
if (requireNamespace("ggplot2", quietly=TRUE)) {
  library(ggplot2)
  p1 <- ggplot(d, aes(species, petal_length, fill=species)) +
    stat_summary(fun=mean, geom="col") +
    labs(title="Mean Petal Length by Species", x="Species",
         y="Mean petal length (cm)") + theme_minimal()
  ggsave("week4_mean_petal_length.png", p1, width=7, height=4, dpi=300)

  p2 <- ggplot(d, aes(sepal_length, petal_length, color=species)) +
    geom_point() + theme_minimal() +
    labs(title="Sepal Length vs Petal Length")
  ggsave("week4_scatter.png", p2, width=7, height=4, dpi=300)

  p3 <- ggplot(d, aes(petal_length, fill=species)) +
    geom_histogram(bins=18, color="white") + facet_wrap(~species) +
    theme_minimal() + labs(title="Petal Length Distribution")
  ggsave("week4_histogram.png", p3, width=7, height=4, dpi=300)

  p4 <- ggplot(d, aes(species, petal_length, fill=species)) +
    geom_boxplot() + theme_minimal() +
    labs(title="Petal Length by Species")
  ggsave("week4_boxplot.png", p4, width=7, height=4, dpi=300)
}

# 4. Week 3 statistical analysis on original complete Iris data
aggregate(cbind(sepal_length,sepal_width,petal_length,petal_width) ~ species,
          data=d, FUN=mean)

setosa <- subset(d, species=="setosa")$petal_length
virginica <- subset(d, species=="virginica")$petal_length
t.test(setosa, virginica, var.equal=FALSE)  # Welch two-sample t-test

cor.test(d$sepal_length, d$petal_length, method="pearson")
cor.test(d$sepal_length, d$petal_length, method="spearman")

# Multiple linear regression: predict petal length
fit <- lm(petal_length ~ sepal_length + sepal_width + petal_width, data=d)
summary(fit)
confint(fit)
shapiro.test(residuals(fit))
par(mfrow=c(2,2)); plot(fit); par(mfrow=c(1,1))

# Optional Breusch-Pagan test
if (requireNamespace("lmtest", quietly=TRUE)) lmtest::bptest(fit)

# 5. Five-fold cross-validation with fixed seed
set.seed(42)
k <- 5
fold_id <- sample(rep(1:k, length.out=nrow(d)))
cv_pred <- rep(NA_real_, nrow(d))
for (fold in 1:k) {
  train <- d[fold_id != fold, ]
  test  <- d[fold_id == fold, ]
  fold_fit <- lm(petal_length ~ sepal_length + sepal_width + petal_width,
                 data=train)
  cv_pred[fold_id == fold] <- predict(fold_fit, newdata=test)
}
cv_rmse <- sqrt(mean((d$petal_length-cv_pred)^2))
cv_mae  <- mean(abs(d$petal_length-cv_pred))
cv_r2   <- 1-sum((d$petal_length-cv_pred)^2) /
             sum((d$petal_length-mean(d$petal_length))^2)
cat("5-fold CV RMSE:", cv_rmse, "\\n")
cat("5-fold CV MAE:", cv_mae, "\\n")
cat("5-fold CV R-squared:", cv_r2, "\\n")
write.csv(data.frame(actual=d$petal_length, predicted=cv_pred),
          "week4_cv_predictions.csv", row.names=FALSE)
