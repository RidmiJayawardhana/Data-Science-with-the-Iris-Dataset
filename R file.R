data(iris)
print(head(iris))
print(summary(iris))
print(str(iris))


table(iris$Species)
barplot(table(iris$Species),
        col = c("skyblue", "orange", "lightgreen"),
        main = "Species Distribution")

boxplot(Sepal.Length ~ Species, data = iris, col = "lightblue", main = "Sepal Length")
boxplot(Petal.Length ~ Species, data = iris, col = "lightgreen", main = "Petal Length")

pairs(iris[,1:4], col = iris$Species, pch = 19)

cor(iris[,1:4])

if (!require(corrplot)) install.packages("corrplot")
library(corrplot)
corrplot(cor(iris[,1:4]), method = "circle")


iris$Petal.Area <- iris$Petal.Length * iris$Petal.Width
iris$Sepal.Area <- iris$Sepal.Length * iris$Sepal.Width


anova_model <- aov(Petal.Length ~ Species, data = iris)
summary(anova_model)

t.test(Petal.Length ~ Species,
       data = subset(iris, Species != "virginica"))


set.seed(42)
index <- sample(1:nrow(iris), 0.7 * nrow(iris))

train <- iris[index, ]
test <- iris[-index, ]


if (!require(rpart)) install.packages("rpart")
library(rpart)

dt_model <- rpart(Species ~ ., data = train, method = "class")

plot(dt_model)
text(dt_model, use.n = TRUE)

dt_pred <- predict(dt_model, test, type = "class")
dt_acc <- mean(dt_pred == test$Species)


if (!require(class)) install.packages("class")
library(class)

train_x <- train[,1:6]
test_x <- test[,1:6]

knn_pred <- knn(train_x, test_x, train$Species, k = 5)
knn_acc <- mean(knn_pred == test$Species)


if (!require(randomForest)) install.packages("randomForest")
library(randomForest)

rf_model <- randomForest(Species ~ ., data = train, ntree = 100)

rf_pred <- predict(rf_model, test)
rf_acc <- mean(rf_pred == test$Species)

importance(rf_model)
varImpPlot(rf_model)

cat("Decision Tree Accuracy:", dt_acc, "\n")
cat("KNN Accuracy:", knn_acc, "\n")
cat("Random Forest Accuracy:", rf_acc, "\n")


pca <- prcomp(iris[,1:4], scale. = TRUE)

plot(pca$x[,1], pca$x[,2],
     col = iris$Species,
     pch = 19,
     main = "PCA - Iris Dataset")

cat("\n--- KEY INSIGHTS ---\n")
cat("1. Petal features are strongest predictors\n")
cat("2. Setosa is clearly separable\n")
cat("3. Random Forest performs best\n")
cat("4. PCA shows clear clustering\n")