# Run from repository root: Rscript examples/demo.R
source("R/id3.R")
source("R/statistics.R")
# Tiny synthetic categorical example, no third-party input file.
sample <- data.frame(outlook=c("sunny","sunny","rain","rain"),
                     wind=c("low","high","low","high"),
                     play=c("yes","yes","no","no"))
tree <- DTL(sample,"play")
print(tree)
print(predict_id3(tree, data.frame(outlook=c("sunny","rain","unknown"),wind="low")))
print(pca_analysis(as.matrix(iris[1:4]))$explained_variance)
