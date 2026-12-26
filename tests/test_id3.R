source("R/id3.R")
source("R/metrics.R")
passed <- 0L
test <- function(name, expr) {
  force(expr)
  passed <<- passed + 1L
  cat("PASS:", name, "\n")
}
equal <- function(a,b) stopifnot(isTRUE(all.equal(a,b, tolerance=1e-10)))
test("pure entropy", equal(entropy(c("Y","Y")), 0))
test("balanced entropy", equal(entropy(c("Y","N")), 1))
test("empty entropy", equal(entropy(character()), 0))
df <- data.frame(feature=c("a","a","b","b"), other=c("u","v","u","v"), label=c("Y","Y","N","N"))
test("perfect information gain with arbitrary target name", equal(Calc_gain(df,"feature","label"), 1))
test("irrelevant feature has zero gain", equal(Calc_gain(df,"other","label"), 0))
test("first best attribute and deterministic tie", {
  equal(Choose_attr(df,"label")$attribute,"feature")
  d <- data.frame(a=df$feature,b=df$feature,label=df$label)
  equal(Choose_attr(d,"label")$attribute,"a")
})
tree <- DTL(df,"label")
test("perfect training prediction", equal(predict_id3(tree,df),df$label))
test("unseen branch and missing value fallback", equal(
  predict_id3(tree,data.frame(feature=c("new",NA))), c("N","N")))
test("single target column terminates with majority", {
  leaf <- DTL(data.frame(label=c("Y","Y","N")),"label")
  stopifnot(is.null(leaf$attribute)); equal(leaf$prediction,"Y")
})
test("pure node terminates immediately", {
  leaf <- DTL(data.frame(a=c("x","y"),label=c("yes","yes")),"label")
  equal(tree_depth(leaf),0L)
})
test("XOR interaction remains learnable at zero first-step gain", {
  xor <- data.frame(a=c("0","0","1","1"),b=c("0","1","0","1"),y=c("N","Y","Y","N"))
  equal(predict_id3(DTL(xor,"y"),xor),xor$y)
})
test("conflicting duplicate features terminate", {
  d <- data.frame(a=c("x","x","x"),y=c("N","Y","Y"))
  equal(predict_id3(DTL(d,"y"),d),rep("Y",3))
})
test("invalid missing training targets rejected", {
  d <- data.frame(a=c("x","y"),y=c("Y",NA))
  stopifnot(inherits(try(DTL(d,"y"),silent=TRUE),"try-error"))
})
test("quantile preprocessing uses train only and covers extreme test values", {
  fit <- fit_discretizer(data.frame(x=1:8))
  equal(fit$x,c(-Inf,2.75,4.5,6.25,Inf))
  equal(apply_discretizer(data.frame(x=c(-100,100)),fit)$x,c("1","4"))
})
test("constant numeric feature remains valid", {
  fit <- fit_discretizer(data.frame(x=rep(2,8)))
  equal(apply_discretizer(data.frame(x=c(-100,100)),fit)$x,c("1","1"))
})
test("stratification balances fold sizes", {
  folds <- stratified_folds(iris$Species)
  stopifnot(all(table(folds,iris$Species)==10))
  equal(folds,stratified_folds(iris$Species))
})
test("metric calculation and zero division policy", {
  m <- classification_metrics(c("A","A","B","B"),rep("A",4),c("A","B"))
  equal(unname(m$summary),c(.5,.25,.5,1/3))
})
test("perfect metrics", equal(unname(classification_metrics(df$label,df$label,c("N","Y"))$summary),rep(1,4)))
test("metrics reject predictions outside class set", {
  stopifnot(inherits(try(classification_metrics("A","C",c("A","B")),silent=TRUE),"try-error"))
})
test("tree counts and depth", {
  equal(tree_depth(tree),1L); equal(tree_nodes(tree),3L)
})
source("R/statistics.R")
test("latest year ignores NA", equal(latest_year(data.frame(Rok=c(2020,NA,2021),x=1:3))$x,3L))
test("decimal conversion keeps both comma and dot values", equal(parse_decimal(c("1,5","2.5","3")),c(1.5,2.5,3)))
test("regional quartiles correctly distinguish 25 and 75 percent", {
  d <- data.frame(Rok=rep(2020,4),Wojewodztwo="A",XB03=1:4)
  m <- regional_childcare(d); equal(m$q25,1.75);equal(m$q75,3.25)
})
test("PCA reconstructs sample covariance", {
  x <- as.matrix(iris[1:4]); p <- pca_analysis(x)
  equal(unname(p$covariance),unname(p$reconstructed_covariance))
})
test("weighted outer products", equal(weighted_outer_sum(diag(2),c(4,9)),diag(c(4,9))))
cat("Total:",passed,"regression tests passed.\n")
