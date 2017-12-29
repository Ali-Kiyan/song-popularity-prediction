# Predicting Song Popularity

This project sorts 5,638 songs into three classes (*popular*, *low* and *unknown* popularity) in R, and compares decision trees, logistic regression and a hybrid of clustering and trees.

**Mostly not from the sound.** A tree that knows how popular the artist is gets 55% of songs right. A tree that only knows the sound gets 45%, barely better than always guessing the most common class (44%).

![Accuracy of each model in 10 folds](figures/model_comparison.png)

## Run

`Rscript analysis.R` 

`Rscript tests/run_tests.R` 

## Results

| Model | Accuracy | Macro F1 |
|---|---|---|
| Always the most common class | 0.443 | 0.205 |
| Pruned tree, sound only | 0.451 | 0.298 |
| Logistic regression | 0.543 | 0.486 |
| **Pruned tree** | **0.549** | **0.530** |
| Pruned tree + k-means clusters | 0.549 | 0.530 |
| *Leaky tree + clusters (not a valid result)* | *0.567* | *0.562* |

- **The artist matters most.** Artist popularity carries 98% of the pruned tree's feature importance.

![Confusion matrix of the pruned tree](figures/confusion_matrix.png)