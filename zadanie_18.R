#zadanie 18
library(dplyr)
dane = t(matrix(c(1.055, 2.087, 1.613,
                4.245, 2.465, -0.973,
                5.636, -2.247, 0.431), nrow = 3, ncol = 3))

dane    #macierz głównych składowych
X1 = (dane[1,] %*% t(dane[1,]))    #iloczyn wiersz razy wiersz transponowany
X2 = (dane[2,] %*% t(dane[2,]))
X3 = (dane[3,] %*% t(dane[3,]))
X1
dane[1,] #wiersz
t(dane[1,]) #wiersz transponowany

wyn = 144*X1 + 64*X2 + 16*X3 #mnożę przez wartości własne każdą macierz i dodaje z sobą
wyn

    

