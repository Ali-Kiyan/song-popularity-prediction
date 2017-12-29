# Full analysis: compare the models by cross-validation and draw the figures
# Run from the project root: Rscript analysis.R
for (f in list.files("R", full.names = TRUE)) source(f)

songs <- load_songs()
cat(sprintf("%d songs by %d artists\n", nrow(songs), length(unique(songs$artist.id))))
print(table(songs$popularity))

# 1. Score every model on artists it has not seen
fold <- artist_folds(songs$artist.id)
predictions <- cross_validate(songs, fold)
scores <- fold_scores(songs$popularity, predictions, fold)
cat("\nMean over 10 folds\n")
print(aggregate(cbind(accuracy, macro_f1) ~ model, scores, mean), digits = 3, row.names = FALSE)

# 2. Compare the two fold by fold
accuracy <- function(name) scores$accuracy[scores$model == name]
gain <- accuracy("Pruned tree + clusters") - accuracy("Pruned tree")
cat(sprintf("\nAccuracy gained by adding clusters: %+.4f (folds range %+.4f to %+.4f)\n",
            mean(gain), min(gain), max(gain)))

# 3. Look inside the tree
tree_scores <- class_metrics(songs$popularity, predictions[["Pruned tree"]])
cat("\nPruned tree, per class\n")
print(do.call(cbind, tree_scores[c("precision", "recall", "f1")]), digits = 2)
importance <- pruned_tree(songs)$variable.importance
cat("\nFeature importance (% of total)\n")
print(round(100 * importance / sum(importance), 1))

# 4. Figures
png("figures/model_comparison.png", width = 1200, height = 675, res = 150)
plot_scores(scores)
invisible(dev.off())
png("figures/confusion_matrix.png", width = 750, height = 675, res = 150)
plot_confusion(tree_scores$confusion)
invisible(dev.off())
