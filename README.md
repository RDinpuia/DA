Experiment 07 – K Nearest Neighbours (KNN)
install.packages("class")
install.packages("caret")
install.packages("e1071")

library(class)
library(caret)
library(e1071)

data(iris)
head(iris)

sampleSize <- floor(0.67 * nrow(iris))
set.seed(123)

index <- sample(seq_len(nrow(iris)), size = sampleSize)
length(index)
print(index)

trainset <- iris[index, ]
nrow(trainset)
head(trainset)

testset <- iris[-index, ]
nrow(testset)
head(testset)

train_scale <- scale(trainset[, 1:4])
head(train_scale)

test_scale <- scale(testset[, 1:4])
head(test_scale)

classifier_knn <- knn(
  train = train_scale,
  test = test_scale,
  cl = trainset$Species,
  k = 1
)

print(classifier_knn)
length(classifier_knn)

cm <- table(testset$Species, classifier_knn)
print(cm)

misclasserror <- mean(classifier_knn != testset$Species)
print(misclasserror)

print(paste("K=1 Accuracy =", 1 - misclasserror))

classifier_knn3 <- knn(
  train = train_scale,
  test = test_scale,
  cl = trainset$Species,
  k = 3
)

print(classifier_knn3)
length(classifier_knn3)

cm3 <- table(testset$Species, classifier_knn3)
print(cm3)

misclasserror3 <- mean(classifier_knn3 != testset$Species)
print(paste("K=3 Accuracy =", 1 - misclasserror3))

classifier_knn7 <- knn(
  train = train_scale,
  test = test_scale,
  cl = trainset$Species,
  k = 7
)

print(classifier_knn7)
length(classifier_knn7)

cm7 <- table(testset$Species, classifier_knn7)
print(cm7)

misclasserror7 <- mean(classifier_knn7 != testset$Species)
print(paste("K=7 Accuracy =", 1 - misclasserror7))
Experiment 08 – Simple Linear Regression
df <- data.frame(
  hours = c(1,2,4,5,5,6,6,7,8,10,11,11,12,14),
  score = c(69,66,76,73,74,81,83,82,80,85,84,82,91,89)
)

nrow(df)
head(df)

scatter.smooth(df$hours, df$score,
               main = "Hours vs Score")

model <- lm(df$score ~ df$hours)

summary(model)

ps <- 64.334 + 1.982 * 9
print(ps)

print(df)

pre_score <- c()
i <- 1

for(val in df$hours)
{
  pre_val <- 64.334 + 1.982 * val
  pre_score[i] <- pre_val
  i <- i + 1
}

print(pre_score)

calbus <- df$score - pre_score
print(calbus)

plot(pre_score, pre_score + calbus)

res <- resid(model)
print(res)

plot(fitted(model), res)

abline(0,0)

qqnorm(res)
qqline(res)
Experiment 09 – K Means Clustering
data(iris)

install.packages("cluster")
library(cluster)

iris1 <- iris[, -5]

set.seed(240)

kmeans_res <- kmeans(iris1, centers = 3, nstart = 20)

kmeans_res

cm <- table(iris$Species, kmeans_res$cluster)
cm

plot(iris1[, c("Sepal.Length","Sepal.Width")])

plot(
  iris1[, c("Sepal.Length","Sepal.Width")],
  col = kmeans_res$cluster
)

plot(
  iris1[, c("Sepal.Length","Sepal.Width")],
  col = kmeans_res$cluster,
  main = "K-means with 3 clusters"
)

kmeans_res$centers

kmeans_res$centers[, c("Sepal.Length","Sepal.Width")]

points(
  kmeans_res$centers[, c("Sepal.Length","Sepal.Width")],
  col = 1:3,
  pch = 8,
  cex = 3
)

y_kmeans <- kmeans_res$cluster

clusplot(
  iris1[, c("Sepal.Length","Sepal.Width")],
  y_kmeans,
  lines = 0,
  shade = TRUE,
  color = TRUE,
  labels = 2,
  plotchar = FALSE,
  span = TRUE,
  main = paste("Cluster iris"),
  xlab = "Sepal Length",
  ylab = "Sepal Width"
)
Experiment 10 – Apriori Algorithm
install.packages("arules")
install.packages("arulesViz")
install.packages("RColorBrewer")

library(arules)
library(arulesViz)
library(RColorBrewer)

SupMarTra <- read.transactions(
  "snackItems.csv",
  format = "basket",
  sep = ","
)

summary(SupMarTra)
length(SupMarTra)
dim(SupMarTra)

View(SupMarTra)

rules <- apriori(
  SupMarTra,
  parameter = list(supp = 0.3, conf = 0.8)
)

inspect(rules)

rules <- apriori(
  SupMarTra,
  parameter = list(supp = 0.5, conf = 0.8)
)

inspect(rules)
