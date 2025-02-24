install.packages("dplyr")
library(dplyr)
library(doBy)

df = read.csv("C:/Users/ziela/Documents/R/Statystyka/Dane (tymczasowe)-20241112/DaneR.csv", header = TRUE, sep = ";", encoding = "UTF-8");


# Wykonuję punkt a pracy domowej
#wybieram dane dla roku, który jest największy
rok = df %>% summarize(Rok =max(Rok, na.mr =TRUE)) %>% pull(Rok)
df2 = df %>% filter(Rok == rok)
#należy wyczyścić dane miałem problem z wykonywaniem tych funkcji, dlatego trzeba wykonać taką linijkę
df_filter = df2 %>% filter(is.na(as.numeric(XB03)) & !is.na(XB03)) %>% mutate(XB03 = gsub(",", ".", XB03))%>% mutate(XB03 = as.numeric(XB03))
#teraz liczymy statystykę opisową 
df_a = df_filter  %>% group_by(Wojewodztwo) %>% summarise(med = median(XB03),
                                                         śr = mean(XB03),    
                                                         min = min(XB03),
                                                         max = max(XB03),
                                                         odch_stand = sd(XB03),
                                                         kwant_0.25 = quantile(XB03,0.25, na.rm = TRUE),
                                                         kwant_0.5 = quantile(XB03,0.5, na.rm = TRUE),
                                                         kwant_0.75 = quantile(XB03,0.25, na.rm = TRUE),
                                                         )                                                      

# Wykonuję punkt b pracy domowej
#należy wyczyścić dane miałem problem z wykonywaniem tych funkcji, dlatego trzeba wykonać taką linijkę
df_pom = df %>% select(Wojewodztwo, Rok, XA29, XA17)%>%  mutate(XA29 = as.numeric(gsub(",", ".", XA29))) %>% mutate(XA17 = as.numeric(gsub(",", ".", XA17))) %>% mutate( naklady_na_mieszkanca = XA17/ XA29)
df_pom %>% filter(!is.na(XA17)) %>% group_by(Wojewodztwo) %>% summarise(max = max(naklady_na_mieszkanca))
#maksymalna wartość to 0.0301 co podpowiada nam jakie breaksy powinniśmy ustawić

tab_b = with(df_pom, table(cut(naklady_na_mieszkanca,breaks = (0:5)/100), Rok))
addmargins(tab_b, FUN=list(list(Min=min, Max=max, Sum=sum), Sum=sum))

# Wykonuje punkt c pracy domowej 

round(prop.table(tab_b,2),2) 
#najsensowniej jest sumować po latach.

# Wykonuje zadanie d

# Kiedy wykonamy addmargins zobaczymy, ze nieprawda, że w każdym roku jest taka sama liczba powiatów. wiersz sum pokazuje, że w 2012 r. jest 379, a w 2013 jest 380.
addmargins(tab_b, FUN=list(list(Min=min, Max=max, Sum=sum), Sum=sum))
