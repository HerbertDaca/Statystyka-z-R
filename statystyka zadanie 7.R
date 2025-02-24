#zad 7
library(dplyr)
library(haven)

dane = read_spss("C:/Users/ziela/Downloads/st2-egzamin-zadania_pomocnicze-dane (1)/PC_e1.sav")
dane = dane %>% select(2:6) 
pca7 = prcomp(dane, center = T)
pca7$sdev # odchylenia standardowe sk³adowych g³ównych
n = 1000
war = dane %>% summarise( x1 = (n-1)/n*var(X1), x2 = (n-1)/n*var(X2), x3 = (n-1)/n*var(X3), x4 = (n-1)/n*var(X4), x5 = (n-1)/n*var(X5))
sum(war)
dat = pca7$x #macierz danych - wartoœci sk³adowych g³ównych dla poszczególnych obiektów 
dat
wariancje_sk³adowych = pca7$x %>% var() %>% round(4) #na diagonali wariancje sk³adowych g³ównych, 
?prcomp()

wariancje_sk³adowych                              #to jest macierz covariancji sk³adowych g³ównych
sum(wariancje_sk³adowych)

wektory_w³asne = pca7$rotation #parametry przekszta³cenia
wektory_w³asne







wariancje_sk³adowych
sum(wariancje_sk³adowych[1,]) 
(wektory_w³asne[1,]%*% t(wektory_w³asne[1,]))*sum(wariancje_sk³adowych[1,]) 

dane2 = as.matrix(t(dane)) %*% as.matrix(dane)  
dane2
licz = matrix(0,nrow = 5, ncol=5)
licz
for(i in 1:5){
licz = matrix(0,nrow = 5, ncol=5)
licz = licz + (wektory_w³asne[i,] %*% t(wektory_w³asne[i,]))*sum(wariancje_sk³adowych[i,]) 
}

for(i in 1:5){
  print(i)
}
licz
