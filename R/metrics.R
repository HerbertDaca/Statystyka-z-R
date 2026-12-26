# Rows = actual class, columns = predicted class. Zero denominator -> 0.
classification_metrics <- function(actual, predicted, labels) {
  stopifnot(length(actual) == length(predicted), length(actual) > 0L,
            !anyNA(actual), !anyNA(predicted), !anyDuplicated(labels),
            length(labels) > 0L, all(actual %in% labels), all(predicted %in% labels))
  cm <- table(actual = factor(actual, levels = labels),
              predicted = factor(predicted, levels = labels))
  tp <- diag(cm)
  div <- function(a, b) ifelse(b == 0, 0, a / b)
  precision <- div(tp, colSums(cm))
  recall <- div(tp, rowSums(cm))
  f1 <- div(2 * precision * recall, precision + recall)
  by_class <- data.frame(class = labels, precision = unname(precision),
                         recall = unname(recall), f1 = unname(f1),
                         support = as.integer(rowSums(cm)))
  list(confusion = cm, by_class = by_class,
       summary = c(accuracy = sum(tp) / sum(cm),
                   macro_precision = mean(precision),
                   macro_recall = mean(recall), macro_f1 = mean(f1)))
}

stratified_folds <- function(y, k = 5L, seed = 42L) {
  stopifnot(length(y) > 0L, !anyNA(y), k >= 2L, k == as.integer(k),
            min(table(y)) >= k)
  set.seed(seed)
  fold <- integer(length(y))
  for (label in sort(unique(as.character(y)))) {
    idx <- which(as.character(y) == label)
    fold[sample(idx)] <- rep(seq_len(k), length.out = length(idx))
  }
  fold
}
