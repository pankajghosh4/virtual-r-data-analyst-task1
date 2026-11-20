# Week 2: Data Visualization and Insight Communication using R
# Keep iris_week2.csv in the same folder. Install ggplot2 once if needed:
# install.packages("ggplot2")
library(ggplot2)
iris_data <- read.csv("iris_week2.csv")
iris_data$species <- factor(iris_data$species,
  levels=c("setosa","versicolor","virginica"))
str(iris_data)
summary(iris_data)

# 1. Bar chart: mean petal length by species
bar_data <- aggregate(petal_length ~ species, iris_data, mean)
p1 <- ggplot(bar_data, aes(species, petal_length, fill=species)) +
  geom_col() + labs(title="Average Petal Length by Species",
  x="Species", y="Mean petal length (cm)") + theme_minimal() +
  theme(legend.position="none")
print(p1); ggsave("01_bar.png", p1, width=7, height=4, dpi=300)

# 2. Scatter plot: relationship between two numeric variables
p2 <- ggplot(iris_data, aes(sepal_length, petal_length, color=species)) +
  geom_point(size=2.3, alpha=.8) +
  labs(title="Sepal Length vs Petal Length", x="Sepal length (cm)",
  y="Petal length (cm)") + theme_minimal()
print(p2); ggsave("02_scatter.png", p2, width=7, height=4, dpi=300)

# 3. Histogram: compare distributions by species
p3 <- ggplot(iris_data, aes(petal_length, fill=species)) +
  geom_histogram(bins=18, color="white") + facet_wrap(~species, ncol=1) +
  labs(title="Petal Length Distribution by Species",
  x="Petal length (cm)", y="Frequency") + theme_minimal() +
  theme(legend.position="none")
print(p3); ggsave("03_histogram.png", p3, width=7, height=6, dpi=300)

# 4. Line chart: ordered species means (not a time trend)
species_means <- aggregate(petal_length ~ species, iris_data, mean)
p4 <- ggplot(species_means, aes(species, petal_length, group=1)) +
  geom_line() + geom_point(size=3) +
  labs(title="Mean Petal Length Across Species",
  x="Species (category order)", y="Mean petal length (cm)") + theme_minimal()
print(p4); ggsave("04_line.png", p4, width=7, height=4, dpi=300)

# 5. Box plot: compare spread and possible unusual values
p5 <- ggplot(iris_data, aes(species, petal_length, fill=species)) +
  geom_boxplot() + labs(title="Petal Length Spread by Species",
  x="Species", y="Petal length (cm)") + theme_minimal() +
  theme(legend.position="none")
print(p5); ggsave("05_boxplot.png", p5, width=7, height=4, dpi=300)

# Supporting numerical analysis
print(bar_data)
print(cor(iris_data[,c("sepal_length","sepal_width",
  "petal_length","petal_width")]))
