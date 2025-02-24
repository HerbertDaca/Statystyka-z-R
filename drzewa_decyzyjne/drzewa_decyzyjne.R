#decyzyjne drzewa implementacja

library(rmarkdown)
packages <- c("ggplot2", "data.tree", "DiagrammeR", "tidyverse", "rmarkdown")

lapply(packages, function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg)
  library(pkg, character.only = TRUE)
})



S <- read.csv("C:/Users/ziela/Documents/R/Statystyka/play_tennis_dataset.csv")

entropy <- function(col){
  freq_table <- table(col)
  probs <- freq_table / sum(freq_table)
  entropy_val <- -sum(probs*log2(probs))
  return(entropy_val)
}


#kalkulujemy dla danego atrybutu ilość informacji, które zyskamy jeśli damy go na wierzchołek drzewa decyzyjnego. 

Calc_gain <- function(df, att){
  vals <- unique(df[[att]])
  gain <- entropy(df[, ncol(df)]) # to samo co df -> df %>% select(last_col()) ; gain <- entropy(df[, ncol(df)])
  for (val in vals){
      new_S <- df[df[[att]] == val, ]
      prob <- nrow(new_S) / nrow(df)
      gain <- gain - prob * entropy(new_S$PlayTennis) 
      }
  
  return(gain)
}



#Podejmujemy decyzje w tym węźle. Funkcja pozwoli wybrać atrybut, który  maksymalizuje gain(). Ostatnia kolumna musi być kolumną decyzji.  
Choose_attr <- function(df){
  gains <- vector()
  chosen <- list()
  df2 <- df %>% select(-last_col())
  for (att in colnames(df2)){
    calc <- Calc_gain(df, att)
    if(calc > max(gains))
      chosen <- c(att, calc)
    gains <- c(gains, calc)
  }
  return(chosen) 
}



Count1 <- function(col, val){
  tab <- table(col)
  return(paste("[" , tab[val], "]"))
}

Count2 <- function(col){
  tab <-table(col)
  return(paste("[" ,paste0(tab, collapse = "/"), "]", sep=""))
}

Count2(S$PlayTennis)


DTL <- function(df){
  #część kodu gdzie sprawdzamy czy tablica nie jest pusta, czy są co najmniej dwa atrybuty.
  if (ncol(df) < 2){
    df[, 1]
    tree <- Node$new(paste(colnames(df)[1], entropy(df[,2])))
    return(tree) 
  }
  else{
  #wybieramy atrybut zgodnie z funkcją wyboru
  best <- Choose_attr(df)
  att <- best[1]
  info_gain <- best[2]
  tree <- Node$new(paste(att, info_gain, Count2(df[,ncol(df)]) ) )
  decisions <- unique(df[, ncol(df)])
  leaf = FALSE
  for (val in unique(df[[att]])){                 #Patrzymy czy entropia w węźle nie jest 1 czyli czy dla najlepszego atrybutu w węźle
    for (val2 in decisions){                      # istnieje wartość dla, której możemy podjąć decyzje
      if(all(df[df[[att]] == val, ncol(df)] == val2 ) ){
        child <- tree$AddChild(paste(val2, Count1(df[df[[att]] == val,ncol(df)], val2) ) )
        child$attribute <- val
        leaf = TRUE
      }
    }
    if(!leaf){                      #rekurencja. Jeśli wartość atrybutu nie daje pełnej informacji co do decyzji to wybieramy następny atrybut i patrzymy
      df2 <- df[df[[att]] == val, ] #czy z koniunkcją z poprzednim daje pełną informacje co do decyzji i tak dalej na dalszych poziomach
      df2[att] <- NULL
      subtree <- tree$AddChildNode(Clone(DTL(df2)))
      subtree$attribute <- val
    }
    leaf = FALSE
  }
  
  }
  return(tree)
}



S <- S %>% select(-Day)     #kolumna day nie jest potrzebna


tree <- DTL(S)


# Drukowanie strukturę drzewa
print(tree, "attribute")




SetEdgeStyle(tree, label = function(node) node$attribute, fontname = "Arial")

# Rysowanie drzewa czytalniej za pomocą funckji z DiagrammeR
plot(tree)


X <- iris

numeric_columns <- sapply(iris, is.numeric)

X[numeric_columns] <- lapply(iris[numeric_columns], function(col) {
  cut(col, breaks = quantile(col, probs = seq(0, 1, length.out = 5), na.rm = TRUE), include.lowest = TRUE)
})



X[] <- lapply(X, as.character)
tree <- DTL(X)
print(tree, "attribute")
SetEdgeStyle(tree, label = function(node) node$attribute, fontname = "Arial")
plot(tree)



