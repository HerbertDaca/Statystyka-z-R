install.packages("dplyr")
library(dplyr)


df = read.csv("C:/Users/ziela/Documents/R/Statystyka/Dane (tymczasowe)-20241112/PracR.csv", header = TRUE, sep = ";", encoding = "UTF-8");
#wybieram automatycznie rok który jest największy
rok = df %>% summarize(Rok =max(Rok, na.mr =TRUE)) %>% pull(Rok)
# Wykonuję punkt a pracy domowej
# Tworzę tabelę, która ma obserwacje tylko z ostatniego możliwego roku, bez zbędnej kolumny kod i ze zmienionymi nazwami kolumn, które 
# interesują mnie jeśli chodzi o analize
df_a = df %>% filter(Rok == rok) %>% select(-Rok, -Kod) %>% rename(zatr_roln = XA03, zatr_przem = XA04 , zatr_usł = XA05)
# Wykonuję punkt b pracy domowej
# Tworzę tabelę, która ma dodatkową kolumnę będącą sumą trzech kolumn wyrażających sumę osób zatrudnionych w poszczególnych sektorach 

df_b = df_a %>% mutate(zatr_ogółem = zatr_roln +zatr_przem+ zatr_usł)
# Wykonuję punkt c pracy domowej
# Kolejny raz tworzę obiekt- tabelę, która różni się tym, że ma dodatkowe 3 kolumny wyrażające udział procentowy osób zatrudnionych
# w poszczeóglnych sektorach
df_c = df_b %>% mutate(
  proc_zatr_roln = zatr_roln/zatr_ogółem,
  proc_zatr_usł = zatr_usł/zatr_ogółem,
  proc_zatr_przem = zatr_przem/zatr_ogółem
)
# Wykonuję punkt d pracy domowej
# Kwantyle zatrudnienia policzone

kwantyle = quantile(df_c$zatr_ogółem,probs=c(0,1,5,10,90,95,96,97,98,99,100)/100, na.rm=TRUE)
kwantyle
# Wykonuję punkt e pracy domowej
# Tworzę nową tabelę, która jest poddabelą df_c. Obserwacje są uporządkowane rosnąco względem proc_zatr_roln. Biorę pod uwagę tylko te powiaty
# których udział procentowy osób zatrudnionych w rolnictwie wynosi co najmniej 20 procent. Interesuje mnie pierwszy 10 takich powiatów.
df_e = df_c %>% filter(proc_zatr_roln > 0.2) %>% arrange(proc_zatr_roln) %>% slice_head(n=10)
