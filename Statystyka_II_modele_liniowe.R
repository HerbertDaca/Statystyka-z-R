install.packages("factoextra")
library(factoextra)
#teoria Analiza głównych składowych - PCA
 Y = matrix(c(1, 2, 3, 4, 5, 2, 3, 4, 1, 5, 3, 5, 7, 5, 10), nrow = 5, ncol = 3)
 


 Centrowanie_macierzy <- function(x) {
   apply(x, 2, function(y) y - mean(y))
 }
 
X = Centrowanie_macierzy(Y)


X 
sigma = t(X) %*% X

sigma

#ev = eigen(sigma, symmetric = F, only.values = T, EISPACK = T)
#ev

#
my_pca <- prcomp(X, center = F, tol = 1)
my_pca
my_pca$sdev
my_pca$rotation
my_pca$x

my_pca$x %>% var() %>% round(4)

fviz_eig(my_pca)
#zad 2

A = matrix(c(0.579, 0.511, 0.634, -0.049,
             0.996, -0.066, -0.055, 0.000,
             0.362, 0.910, 0.202, -0.026,
             0.050, -0.927, 0.373, -0.011,
             0.578, 0.507, 0.633, 0.087
             ) 
           ,nrow = 4, ncol = 5)

AT = t(A)
lambda = A %*% AT

pca_zad2 = prcomp(A) 

pca_zad2





