# Run from repository root: Rscript benchmark.R [output-directory]
# Optional --without-cart is an explicitly incomplete offline run.
source("R/id3.R")
source("R/metrics.R")

run_benchmark <- function(output = "results", include_cart = TRUE, plots = TRUE) {
  if (include_cart && !requireNamespace("rpart", quietly = TRUE))
    stop("Install rpart to run the full benchmark: install.packages('rpart')")
  dir.create(output, recursive = TRUE, showWarnings = FALSE)
  seed <- 42L
  k <- 5L
  data <- datasets::iris
  labels <- levels(data$Species)
  fold <- stratified_folds(data$Species, k, seed)
  predictors <- setdiff(names(data), "Species")
  records <- list()
  fold_metrics <- list()
  complexity <- list()

  for (i in seq_len(k)) {
    train <- data[fold != i, , drop = FALSE]
    test <- data[fold == i, , drop = FALSE]
    fit <- fit_discretizer(train[predictors], bins = 4L)
    train_x <- apply_discretizer(train[predictors], fit)
    test_x <- apply_discretizer(test[predictors], fit)
    train_x$Species <- as.character(train$Species)
    tree <- DTL(train_x, "Species")
    preds <- list(Majority = rep(majority_class(train$Species), nrow(test)),
                  ID3 = predict_id3(tree, test_x))
    complexity[[length(complexity)+1L]] <- data.frame(
      model = "ID3", fold = i, nodes = tree_nodes(tree), depth = tree_depth(tree))
    if (include_cart) {
      # CART uses numeric predictors and Gini splits, with fixed, declared
      # controls. No tuning on the held-out folds, no nested internal CV.
      cart <- rpart::rpart(Species ~ ., data = train, method = "class",
                           parms = list(split = "gini"),
                           control = rpart::rpart.control(cp = 0.01,
                             minsplit = 20L, minbucket = 7L, maxdepth = 30L, xval = 0L))
      preds$CART_rpart <- as.character(predict(cart, test, type = "class"))
      complexity[[length(complexity)+1L]] <- data.frame(
        model = "CART_rpart", fold = i, nodes = nrow(cart$frame),
        depth = max(floor(log2(as.integer(row.names(cart$frame))))))
    }
    for (model in names(preds)) {
      pred <- as.character(preds[[model]])
      scores <- classification_metrics(test$Species, pred, labels)$summary
      records[[length(records)+1L]] <- data.frame(
        model = model, fold = i, row_id = which(fold == i),
        actual = as.character(test$Species), predicted = pred)
      fold_metrics[[length(fold_metrics)+1L]] <- data.frame(
        model = model, fold = i, t(scores), check.names = FALSE)
    }
  }

  predictions <- do.call(rbind, records)
  fold_scores <- do.call(rbind, fold_metrics)
  model_order <- unique(predictions$model)
  summary <- do.call(rbind, lapply(model_order, function(model) {
    part <- predictions[predictions$model == model, ]
    metrics <- classification_metrics(part$actual, part$predicted, labels)
    data.frame(model = model, n = nrow(part), t(metrics$summary),
               accuracy_fold_sd = sd(fold_scores$accuracy[fold_scores$model == model]),
               macro_f1_fold_sd = sd(fold_scores$macro_f1[fold_scores$model == model]),
               check.names = FALSE)
  }))
  per_class <- do.call(rbind, lapply(model_order, function(model) {
    part <- predictions[predictions$model == model, ]
    data.frame(model = model,
      classification_metrics(part$actual, part$predicted, labels)$by_class)
  }))
  confusions <- do.call(rbind, lapply(model_order, function(model) {
    part <- predictions[predictions$model == model, ]
    data.frame(model = model,
      as.data.frame(classification_metrics(part$actual, part$predicted, labels)$confusion))
  }))
  for (model in model_order) {
    part <- predictions[predictions$model == model, ]
    stopifnot(nrow(part) == nrow(data), identical(sort(part$row_id), seq_len(nrow(data))))
  }
  write.csv(predictions, file.path(output, "predictions.csv"), row.names = FALSE)
  write.csv(fold_scores, file.path(output, "fold_metrics.csv"), row.names = FALSE)
  write.csv(summary, file.path(output, "summary.csv"), row.names = FALSE)
  write.csv(per_class, file.path(output, "per_class_metrics.csv"), row.names = FALSE)
  write.csv(confusions, file.path(output, "confusion_matrices.csv"), row.names = FALSE)
  write.csv(do.call(rbind, complexity), file.path(output, "tree_complexity.csv"), row.names = FALSE)
  write.csv(data.frame(row_id = seq_len(nrow(data)), species = data$Species, fold = fold),
            file.path(output, "fold_assignments.csv"), row.names = FALSE)
  writeLines(c(paste("R:", R.version.string),
               paste("platform:", R.version$platform),
               paste("rpart:", if (include_cart) as.character(packageVersion("rpart")) else "NOT RUN"),
               paste("seed:", seed), paste("folds:", k),
               "dataset: datasets::iris (150 rows; 50 per species)",
               "ID3: 4 training-only quantile bins; multiway categorical splits; no pruning",
               "CART: raw continuous predictors; Gini; cp=0.01; minsplit=20; minbucket=7; maxdepth=30; xval=0",
               "metrics: pooled out-of-fold predictions; macro average across three classes; zero division = 0"),
             file.path(output, "manifest.txt"))
  if (plots) {
    source("R/plots.R")
    plot_benchmark(summary, confusions, output)
  }
  print(summary, row.names = FALSE)
  invisible(summary)
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  paths <- args[!startsWith(args, "--")]
  output <- if (length(paths)) paths[1] else "results"
  run_benchmark(output, include_cart = !"--without-cart" %in% args,
                plots = !"--no-plots" %in% args)
}
