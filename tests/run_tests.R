# Run from the project root: Rscript tests/run_tests.R
for (f in list.files("R", full.names = TRUE)) source(f)

check <- function(name, ok) {
  if (!isTRUE(ok)) stop("FAILED: ", name, call. = FALSE)
  cat("ok  ", name, "\n")
}

# --- labels and data ---
check("popularity thresholds", identical(
  as.character(popularity_class(c(0, 0.01, 0.5, 0.51))),
  c("unknown", "low", "low", "popular")))

songs <- load_songs()
check("only songs with a real popularity score are kept",
      nrow(songs) == 5638 && !anyNA(songs[c(FEATURES, TARGET)]))
check("the target is not a feature", !TARGET %in% FEATURES)

# --- folds ---
fold <- artist_folds(songs$artist.id, k = 5)
check("no artist is in two folds",
      all(tapply(fold, songs$artist.id, function(f) length(unique(f))) == 1))
check("folds are reproducible", identical(fold, artist_folds(songs$artist.id, k = 5)))

# --- metrics, worked by hand ---
lv <- c("a", "b")
actual    <- factor(c("a", "a", "a", "b"), lv)
predicted <- factor(c("a", "a", "b", "b"), lv)
m <- class_metrics(actual, predicted)
check("precision", isTRUE(all.equal(m$precision, c(a = 1, b = 0.5))))
check("recall", isTRUE(all.equal(m$recall, c(a = 2 / 3, b = 1))))
check("a class that is never predicted scores F1 of 0",
      class_metrics(actual, factor(rep("a", 4), lv))$f1[["b"]] == 0)

# --- models ---
train <- songs[fold != 1, ]
test <- songs[fold == 1, ]
shuffled <- test
set.seed(1)
shuffled[c(TARGET, "popularity")] <- test[sample(nrow(test)), c(TARGET, "popularity")]
for (name in names(MODELS)) {
  same <- identical(MODELS[[name]](train, test), MODELS[[name]](train, shuffled))
  if (grepl("LEAKY", name)) {
    check(paste(name, "- does read the test answers"), !same)
  } else {
    check(paste(name, "- never reads the test answers"), same)
  }
}
check("clusters of a song do not depend on the songs around it", identical(
  add_clusters(train, test)$test$cluster[1:10],
  add_clusters(train, test[1:10, ])$test$cluster))

cat("All tests passed\n")
