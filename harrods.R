#wczytanie danych
rm(list=ls())
harrods <- readRDS("harrods.rds")

#pobranie pakietow
install.packages("tidyverse")
install.packages("wordcloud")
install.packages("NbClust")
install.packages("tidytext")
install.packages("textdata")

#zaladowanie pakietow
library(tidyverse) #ggplot2, dplyr, tidyr
library(wordcloud)
library(NbClust)
library(tidytext)
library(textdata) #sentymenty

#wskazujemy kolumny, ktore sa istotne. One zostaną
harrods_istotne <- harrods %>% 
  select(stars, text, publishedAtDate, reviewerNumberOfReviews, isLocalGuide, originalLanguage)

#wyodrebnienie miesiaca i roku do analizy trendow w czasie
harrods_czas <- harrods_istotne %>%
  mutate(
    #zamiana tekstu na czytelny dla RStudio format daty
    data_publikacji = as.POSIXct(publishedAtDate, format="%Y-%m-%dT%H:%M:%S", tz="UTC"),
    
    #wyodrębnienie roku (rok jako %Y i zamiana na liczbe)
    rok = as.numeric(format(data_publikacji, "%Y")),
    
    #wyodrębnienie miesiąca (miesiac jako %m i zamiana na liczbe)
    miesiac = as.numeric(format(data_publikacji, "%m")),
    
    #nowa zmienna binarnej (logiczna) TRUE/FALSE dla komentarza
    czy_komentarz = ifelse(!is.na(text) & text != "", TRUE, FALSE)
  )

#filtrowanie na 2 ostatnie lata
harrods_ostateczne <- harrods_czas %>%
  filter(rok %in% c(2024, 2025))

#---- czesc 3 ----- 
#1.srednia ocena domu towarowego
srednia_ocena <- mean(harrods_ostateczne$stars, na.rm = TRUE) #usuwamy NA, aby nie bylo bledow
print(paste("Ogólna średnia ocena:", round(srednia_ocena, 2))) #zaokraglanie wyniku

#2.zmiana oceny w czasie w latach i miesiacach
wykres_czasowy <- harrods_ostateczne %>%
  group_by(rok, miesiac) %>%
  summarise(srednia_gwiazdek = mean(stars, na.rm = TRUE)) %>% 
  ungroup() %>% #pozbywamy sie calkowicie grupowania
  ggplot(aes(x = as.factor(miesiac), y = srednia_gwiazdek, color = as.factor(rok), group = rok)) + #osobna linia dla kazdego roku
  geom_line(linewidth = 1) + #pogrubienie linii
  geom_point(linewidth = 2) + #zeby sie lepiej odznaczaly
  labs(
    title = "Dynamika średniej oceny domu towarowego Harrods",
    x = "Miesiąc",
    y = "Średnia ocena",
    color = "Rok"
  ) +
  theme_minimal()

print(wykres_czasowy)

#3.Odsetek osób zostawiających komentarz słowny
odsetek_komentarzy <- harrods_ostateczne %>%
  summarise(procent_z_tekstem = mean(czy_komentarz) * 100)
print(odsetek_komentarzy)

# Wykres kołowy do odsetka
wykres_odsetek <- harrods_ostateczne %>%
  count(czy_komentarz) %>% #zliczanie, n to liczba wystapien
  mutate(procent = n / sum(n) * 100, #tworzenie nowej kolumny w %
         etykieta = ifelse(czy_komentarz == TRUE, "Z komentarzem", "Tylko ocena")) %>% 
  #jesli jest komentarz dodaj z komentarzem, jesli nie ma - tylko ocena
  ggplot(aes(x = "", y = procent, fill = etykieta)) + 
  #wypelnij na podstawie etykiety - komentarz albo bez
  geom_bar(stat = "identity", width = 1) + #wziecie dokladnych wartosci liczbowych
  coord_polar("y", start = 0) + #zamiana slupka na wykres kolowy
  labs(title = "Odsetek ocen z komentarzem słownym", fill = "Typ opinii") + #podpisanie tytulu i legendy
  theme_void() #aby usunac niepotrzebne osie

print(wykres_odsetek)

#4. Czy wyższa ocena = większa szansa na komentarz?
wykres_gwiazdki_komentarz <- harrods_ostateczne %>%
  group_by(stars) %>% #podziel na grupy wg stars 1-5
  summarise(procent_z_tekstem = mean(czy_komentarz) * 100) %>% 
  #srednia z 0 i 1 (komentarz bez albo z) da nam odsetek 1
  ungroup() %>%
  ggplot(aes(x = as.factor(stars), y = procent_z_tekstem)) + #as factor aby byly sztywne liczby a nie ulamki
  geom_col(fill = "steelblue") + #poza aes aby nie uzalezniac koloru od zmiennych
  geom_text(aes(label = paste0(round(procent_z_tekstem, 1), "%")), vjust = -0.5) +
  #vjust przesuwa do gory, paste0 dokleja %
  labs(
    title = "Skłonność do komentowania a wystawiona ocena",
    x = "Liczba gwiazdek",
    y = "Odsetek opinii z tekstem (%)"
  ) +
  theme_minimal()

print(wykres_gwiazdki_komentarz)

#5.Inne powiązania: Local Guide i liczba recenzji
#wplyw statusu Local Guide
wykres_przewodnik <- harrods_ostateczne %>%
  filter(!is.na(isLocalGuide)) %>% 
  #pozbywamy sie osob o ktorych nie wiemy czy sa przewodnikami czy nie
  group_by(isLocalGuide) %>% #dzielimy na przewodnikow i norm. uzytkownikow
  summarise(procent_z_tekstem = mean(czy_komentarz) * 100) %>% #srednia z 1 = odsetek z komentarzem
  ungroup() %>%
  ggplot(aes(x = isLocalGuide, y = procent_z_tekstem, fill = isLocalGuide)) +
  #pokoloruj w zaleznosci od tego czy jest przewodnikiem czy nie
  geom_col(show.legend = FALSE) + #pozbywamy sie legendy
  labs(
    title = "Status Lokalnego Przewodnika a skłonność do komentowania",
    x = "Czy użytkownik jest Lokalnym Przewodnikiem? (TRUE/FALSE)",
    y = "Odsetek opinii z tekstem (%)"
  ) +
  theme_minimal() #usuwamy szare tlo

print(wykres_przewodnik)

#======4rozdzial=========
#tylko anglojezyczne opinie zawierajace tekst
komentarze_en <- harrods_ostateczne %>%
  filter(originalLanguage == "en", czy_komentarz == TRUE) %>%
  mutate(ID_komentarza = row_number(),
    #obliczamy długosc poprzez rozbicie na słowa po spacji \\s+ to spacja
    dlugosc_komentarza = sapply(strsplit(text, "\\s+"), length)
  )
#sezonowosc - kiedy najwiecej
wykres_sezonowosc <- komentarze_en %>%
  count(miesiac) %>%
  ggplot(aes(x = as.factor(miesiac), y = n)) +
  geom_col(fill = "orange") +
  labs(
    title = "Liczba angl. komentarzy w poszczególnych miesiącach",
    x = "Miesiąc",
    y = "Liczba komentarzy"
  ) +
  theme_minimal()

print(wykres_sezonowosc)

#dlugosc komow
wykres_dlugosc <- ggplot(komentarze_en, aes(x = dlugosc_komentarza)) +
  geom_histogram(binwidth = 5, fill = "turquoise", color = "white") +
  xlim(0, 100) + #skracamy OX
  labs(
    title = "Rozkład długości komentarzy",
    x = "Liczba słów w recenzji",
    y = "Częstość"
  ) +
  theme_minimal()

print(wykres_dlugosc)

#TOKENIZACJA i cleaning
tekst_tokeny <- komentarze_en %>%
  unnest_tokens(word, text) %>%
  anti_join(stop_words, by = "word") #usuwamy stopwords

#najczestsze slowa
czestosc_slow <- tekst_tokeny %>%
  count(word, sort = TRUE)

#top10slow
print(head(czestosc_slow, 10))

#slowochmura
set.seed(1234) #aby byly te same wyniki
wordcloud(words = czestosc_slow$word, 
          freq = czestosc_slow$n, 
          min.freq = 5, #przynajmniej 5 razy
          max.words = 100, #zeby nie bylo za duzo 
          random.order = FALSE, 
          colors = c("darkblue", "darkgreen", "darkred", "orange"))

#SENTYMENTY
#1 bing - pozytywne i negatywne
wykres_bing <- tekst_tokeny %>%
  inner_join(get_sentiments("bing"), by = "word") %>% #laczymy ze slownikiem
  count(word, sentiment, sort = TRUE) %>% #ile razy slowo o danym sentymencie
  group_by(sentiment) %>%
  slice_max(n, n = 10) %>% #10 najczestszych dla kazdej z 2 grup
  ungroup() %>%
  mutate(word = reorder(word, n)) %>%
  ggplot(aes(n, word, fill = sentiment)) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~sentiment, scales = "free_y") +
  labs(
    title = "Najczęstsze słowa pozytywne i negatywne",
    x = "Liczba wystąpień",
    y = "Słowo"
  ) +
  theme_minimal()

print(wykres_bing)

#2 afinn - wart liczbowa
wykres_afinn <- tekst_tokeny %>%
  inner_join(get_sentiments("afinn"), by = "word") %>%
  group_by(ID_komentarza) %>%
  summarise(wynik_afinn = sum(value)) %>% #calego komentarza
  ggplot(aes(x = wynik_afinn)) +
  geom_histogram(binwidth = 1, fill = "darkblue", color = "white") +
  labs(
    title = "Ogólny rozkład wydźwięku komentarzy",
    x = "Wynik sentymentu",
    y = "Liczba komentarzy"
  ) +
  theme_minimal()

print(wykres_afinn)

#=======5czesc=======
#1.afinn dla kazdego komentarza
sentyment_do_klastrow <- tekst_tokeny %>%
  inner_join(get_sentiments("afinn"), by = "word") %>%
  group_by(ID_komentarza) %>%
  summarise(wynik_afinn = sum(value)) %>%
  ungroup()
#tabela z 3 zmiennymi
dane_segmentacja <- komentarze_en %>%
  left_join(sentyment_do_klastrow, by = "ID_komentarza") %>%
  #jesli komentarz nie mial slow nacechowanych emocjonalnie, dostaje 0
  mutate(wynik_afinn = replace_na(wynik_afinn, 0)) %>%
  select(stars, dlugosc_komentarza, wynik_afinn) %>% #3 zmienne numeryczne
  drop_na() #usuwamy na zeby nie bylo bledow w razie co

#2.skalowanie bo dlugosc komentarza by zdominowala
dane_skalowane <- scale(dane_segmentacja)
set.seed(123) #aby byly te same wyniki
probka_index <- sample(1:nrow(dane_skalowane), min(1000, nrow(dane_skalowane)))
#1000 zeby komputer nie padl
probka_skalowana <- dane_skalowane[probka_index, ]

#3.oprymalna liczba klastrow
wynik_nbclust <- NbClust(data = probka_skalowana, 
                         distance = "euclidean", #metryka euklidesowa
                         min.nc = 2, max.nc = 5, #szukamy od 2 do 5 klastrow
                         method = "kmeans", #k-srednie
                         index = "all") #srawdz wszystkie wskazniki
#4.algorytm k-means
#wyliczyl ze najlepsze to 4 zatem
optymalne_k <- 4
set.seed(123)
kmeans_model <- kmeans(dane_skalowane, centers = optymalne_k, nstart = 25)
#ciachamy na 4 kawalki. 25 razy z innym miejscem startowym i wypluje najlepszy

#5.profilowanie podsumowanie
dane_z_klastrami <- dane_segmentacja %>%
  mutate(klaster = as.factor(kmeans_model$cluster))
#wyciagamy liste i dodajemy kolumne

#tabela podsumowująca.Odczytamy kim sa ludzie w danym segmencie
podsumowanie_klastrow <- dane_z_klastrami %>%
  group_by(klaster) %>%
  summarise(
    liczebnosc = n(),
    srednia_ocena = mean(stars),
    srednia_dlugosc = mean(dlugosc_komentarza),
    sredni_sentyment = mean(wynik_afinn)
  ) %>%
  ungroup()

print("Profilowanie Klastrów:")
print(podsumowanie_klastrow)

#6.wizualizacja
wykres_segmentacja <- ggplot(dane_z_klastrami, aes(x = wynik_afinn, y = dlugosc_komentarza, color = klaster)) +
  geom_point(alpha = 0.5, size = 2) + #zwiekszamy kropki poprzezroczyste
  labs(
    title = "Segmentacja recenzji Harrods",
    subtitle = "Podział opinii z algorytmem k-means",
    x = "Wynik sentymentu (słownik AFINN)",
    y = "Długość komentarza (liczba słów)",
    color = "Segment (Klaster)"
  ) +
  theme_minimal() +
  scale_color_manual(values = c("red", "blue", "green", "purple"))

print(wykres_segmentacja)
