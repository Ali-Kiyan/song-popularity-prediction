# Cross-validation, metrics and figures

# Songs by one artist stay in one fold, since they share artist.hotttnesss
artist_folds <- function(artist, k = 10) {
  artists <- unique(artist)
  set.seed(123)
  sample(rep_len(seq_len(k), length(artists)))[match(artist, artists)]
}

# Per-class scores. Rows of the confusion matrix are the actual classes
class_metrics <- function(actual, predicted) {
  confusion <- table(actual, predicted)
  hits <- diag(confusion)
  f1 <- 2 * hits / (rowSums(confusion) + colSums(confusion))
  list(confusion = confusion, accuracy = sum(hits) / sum(confusion),
       precision = hits / colSums(confusion), recall = hits / rowSums(confusion), f1 = f1)
}

# One column per model: the prediction for each song while it was held out
cross_validate <- function(songs, fold, models = MODELS) {
  as.data.frame(lapply(models, function(model) {
    predicted <- songs$popularity
    for (k in unique(fold)) {
      predicted[fold == k] <- model(songs[fold != k, ], songs[fold == k, ])
    }
    predicted
  }), optional = TRUE)
}

# Accuracy and macro F1 of every model in every fold
fold_scores <- function(actual, predictions, fold) {
  do.call(rbind, lapply(names(predictions), function(name) {
    do.call(rbind, lapply(sort(unique(fold)), function(k) {
      m <- class_metrics(actual[fold == k], predictions[[name]][fold == k])
      data.frame(model = name, fold = k, accuracy = m$accuracy, macro_f1 = mean(m$f1))
    }))
  }))
}

plot_scores <- function(scores) {
  means <- sort(tapply(scores$accuracy, scores$model, mean))
  y <- match(scores$model, names(means))
  par(mar = c(4.5, 14, 3, 2), las = 1)
  plot(scores$accuracy, y, pch = 19, col = "#257de055", yaxt = "n", bty = "n",
       xlim = range(scores$accuracy) + c(-0.01, 0.01), ylim = c(0.6, length(means) + 0.6),
       ylab = "", xlab = "Accuracy on artists the model has not seen")
  title("Dots are the 10 folds, bars their mean", adj = 0, font.main = 1)
  axis(2, seq_along(means), names(means), tick = FALSE)
  segments(means, seq_along(means) - 0.2, y1 = seq_along(means) + 0.2, lwd = 3, col = "#257de0")
  text(means, seq_along(means) + 0.42, sprintf("%.3f", means))
}

plot_confusion <- function(confusion) {
  share <- prop.table(confusion, 1)
  n <- nrow(share)
  par(mar = c(1, 6, 5, 1), las = 1)
  image(seq_len(n), seq_len(n), t(share[n:1, ]), zlim = c(0, 1), axes = FALSE, xlab = "",
        ylab = "", col = colorRampPalette(c("#eef5fd", "#257de0", "#0b3a73"))(50))
  abline(h = 1:2 + 0.5, v = 1:2 + 0.5, col = "white", lwd = 3)
  axis(3, seq_len(n), colnames(share), tick = FALSE, line = -0.8)
  axis(2, n:1, rownames(share), tick = FALSE)
  mtext("Predicted", 3, line = 1.6)
  mtext("Actual", 2, line = 4.5, las = 0)
  text(col(share), n + 1 - row(share), sprintf("%.0f%%", 100 * share),
       col = ifelse(share > 0.35, "white", "#191919"), cex = 1.3)
}
