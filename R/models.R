# The models. Each takes training and test songs and returns predicted classes
# Everything learned (scaling, clusters, pruning) comes from the training songs
library(rpart)
library(nnet)

scale_like <- function(train, test) {
  train <- scale(train)
  list(train = train, test = scale(test, attr(train, "scaled:center"),
                                   attr(train, "scaled:scale")))
}

nearest_centre <- function(x, centres) {
  max.col(2 * x %*% t(centres) - outer(rowSums(x^2), rowSums(centres^2), "+"), "first")
}

# k-means on the training songs; test songs join the nearest training cluster
add_clusters <- function(train, test, columns = FEATURES, k = 6) {
  x <- scale_like(train[columns], test[columns])
  set.seed(123)
  centres <- kmeans(x$train, k, nstart = 10, iter.max = 100, algorithm = "MacQueen")$centers
  train$cluster <- factor(nearest_centre(x$train, centres), seq_len(k))
  test$cluster <- factor(nearest_centre(x$test, centres), seq_len(k))
  list(train = train, test = test)
}

# Decision tree, pruned to the size with the lowest cross-validated error
pruned_tree <- function(train, features = FEATURES) {
  set.seed(123)
  tree <- rpart(reformulate(features, "popularity"), train, method = "class")
  prune(tree, cp = tree$cptable[which.min(tree$cptable[, "xerror"]), "CP"])
}

tree_with_clusters <- function(train, test, columns) {
  d <- add_clusters(train, test, columns)
  unname(predict(pruned_tree(d$train, c(FEATURES, "cluster")), d$test, type = "class"))
}

MODELS <- list(
  "Always the most common class" = function(train, test) {
    classes <- levels(train$popularity)
    factor(rep(classes[which.max(table(train$popularity))], nrow(test)), classes)
  },
  "Logistic regression" = function(train, test) {
    x <- scale_like(train[FEATURES], test[FEATURES])
    fit <- multinom(popularity ~ ., data.frame(x$train, popularity = train$popularity),
                    trace = FALSE)
    unname(predict(fit, data.frame(x$test)))
  },
  "Pruned tree" = function(train, test) {
    unname(predict(pruned_tree(train), test, type = "class"))
  },
  "Pruned tree, sound only" = function(train, test) {
    sound <- setdiff(FEATURES, "artist.hotttnesss")
    unname(predict(pruned_tree(train, sound), test, type = "class"))
  },
  "Pruned tree + clusters" = function(train, test) {
    tree_with_clusters(train, test, FEATURES)
  },
  # Kept to show the mistake: these clusters are built from the answer itself
  "LEAKY tree + clusters" = function(train, test) {
    tree_with_clusters(train, test, c(FEATURES, TARGET))
  }
)
