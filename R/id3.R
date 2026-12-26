# Modernized implementation of Herbert Daca's original ID3-style algorithm.
# Original: entropy(), Calc_gain(), Choose_attr(), recursive DTL().
# The core entropy / information-gain / recursion rule is unchanged.

entropy <- function(col) {
  if (length(col) == 0L) return(0)
  counts <- table(col, useNA = "ifany")
  probs <- as.numeric(counts[counts > 0]) / sum(counts)
  -sum(probs * log2(probs))
}

# Explicit target name (no hard-coded PlayTennis); weighted child entropy.
Calc_gain <- function(df, att, target = names(df)[ncol(df)]) {
  stopifnot(is.data.frame(df), att %in% names(df), target %in% names(df),
            att != target, nrow(df) > 0L, !anyNA(df[, c(att, target)]))
  values <- unique(df[[att]])
  entropy(df[[target]]) - sum(vapply(values, function(val) {
    part <- df[df[[att]] == val, , drop = FALSE]
    nrow(part) / nrow(df) * entropy(part[[target]])
  }, numeric(1)))
}

# Deterministic tie-breaking: prefer the first attribute in column order.
Choose_attr <- function(df, target = names(df)[ncol(df)]) {
  attrs <- setdiff(names(df), target)
  if (!length(attrs)) return(NULL)
  gains <- vapply(attrs, function(att) Calc_gain(df, att, target), numeric(1))
  i <- which.max(gains)
  list(attribute = attrs[i], gain = unname(gains[i]))
}

majority_class <- function(y) {
  if (!length(y) || anyNA(y)) stop("Labels must be nonempty and nonmissing")
  # table sorts labels: ties resolve to the first label in lexical order.
  counts <- table(as.character(y))
  names(counts)[which.max(counts)]
}

DTL <- function(df, target = names(df)[ncol(df)]) {
  stopifnot(is.data.frame(df), nrow(df) > 0L, target %in% names(df),
            !anyDuplicated(names(df)), !anyNA(df))
  if (any(vapply(df[setdiff(names(df), target)], is.numeric, logical(1)))) {
    stop("ID3 expects categorical predictors; fit a discretizer first")
  }
  y <- as.character(df[[target]])
  node <- list(prediction = majority_class(y), n = nrow(df), counts = table(y),
               attribute = NULL, gain = 0, children = list())
  if (length(unique(y)) == 1L || ncol(df) == 1L) return(node)
  best <- Choose_attr(df, target)
  # Do not stop at zero gain: interactions (e.g. XOR) can still be informative.
  # Each recursive step removes an attribute; termination is guaranteed.
  node$attribute <- best$attribute
  node$gain <- best$gain
  values <- sort(unique(as.character(df[[node$attribute]])))
  node$children <- setNames(lapply(values, function(val) {
    part <- df[as.character(df[[node$attribute]]) == val,
               setdiff(names(df), node$attribute), drop = FALSE]
    DTL(part, target)
  }), values)
  node
}

predict_id3 <- function(tree, newdata) {
  stopifnot(is.data.frame(newdata))
  predict_one <- function(node, row) {
    if (is.null(node$attribute)) return(node$prediction)
    if (!node$attribute %in% names(row)) stop("Missing feature: ", node$attribute)
    value <- as.character(row[[node$attribute]])
    # Unseen or missing feature value: majority label at the current node.
    if (is.na(value) || !value %in% names(node$children)) return(node$prediction)
    predict_one(node$children[[value]], row)
  }
  vapply(seq_len(nrow(newdata)), function(i) {
    predict_one(tree, newdata[i, , drop = FALSE])
  }, character(1))
}

tree_depth <- function(node) {
  if (is.null(node$attribute)) return(0L)
  1L + max(vapply(node$children, tree_depth, integer(1)))
}

tree_nodes <- function(node) {
  1L + sum(vapply(node$children, tree_nodes, integer(1)))
}

# Fit quantile edges using TRAINING rows only, extending outer bins to infinity.
fit_discretizer <- function(x, bins = 4L) {
  stopifnot(is.data.frame(x), nrow(x) > 0L, bins >= 2L, bins == as.integer(bins),
            !anyNA(x))
  lapply(x, function(col) {
    if (!is.numeric(col)) return(NULL)
    if (any(!is.finite(col))) stop("Nonfinite numeric feature")
    if (length(unique(col)) < 2L) return(c(-Inf, Inf))
    edges <- unique(as.numeric(quantile(col, probs = seq(0, 1, length.out = bins + 1L),
                                        names = FALSE, type = 7)))
    c(-Inf, edges[-c(1L, length(edges))], Inf)
  })
}

apply_discretizer <- function(x, fit) {
  stopifnot(is.data.frame(x), setequal(names(x), names(fit)))
  out <- x
  for (att in names(fit)) {
    if (!is.null(fit[[att]])) {
      if (!is.numeric(x[[att]])) stop("Expected numeric feature: ", att)
      out[[att]] <- as.character(cut(x[[att]], breaks = fit[[att]], include.lowest = TRUE,
                                      labels = FALSE))
    } else {
      out[[att]] <- as.character(x[[att]])
    }
  }
  out
}
