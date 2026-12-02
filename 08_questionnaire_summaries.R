library(ggplot2)

library(dplyr)
library(ggrepel)
dane <- read.csv2("data/Wyniki_ankiety.csv", header = TRUE, stringsAsFactors = TRUE)
dane$wag_lc_jaka <- factor(dane$wag_lc_jaka, levels = c("nie dotyczy", "lekkie", "srednie", "ciezkie"))
dane$wiek_lc_jaka <- factor(dane$wiek_lc_jaka, levels = c("nie dotyczy", "junior", "senior"))
dane$plec_lc_jaka <- factor(dane$plec_lc_jaka, levels = c("nie dotyczy", "M", "F"))
dane$czy_kick <- factor(dane$czy_kick, levels = c("Tak", "Nie"))
dane$wag_lc <- factor(dane$wag_lc, levels = c("Tak", "Nie"))
dane$plec_lc <- factor(dane$plec_lc, levels = c("Tak", "Nie"))
dane$wiek_lc <- factor(dane$wiek_lc, levels = c("Tak", "Nie"))
dane$runda_lc <- factor(dane$runda_lc, levels = c("Tak", "Nie"))
dane$kolor_wynik <- factor(dane$kolor_wynik, levels = c("Tak", "Nie"))
head(dane)
summary(dane$runda_lc_jaka)

generuj_tabele_licznosci <- function(dane, zmienna) {
  tabela <- table(dane[[zmienna]], useNA = "ifany")

knitr::kable(tabela,
        caption = paste("Tabela liczności dla zmiennej", zmienna),
        align = "c",
        col.names = c(zmienna, "Liczba występowań"),
        booktabs = TRUE) %>%
    kableExtra::kable_styling(latex_options = c("striped", "hold_position"))
}

generuj_tabele_licznosci(dane, "czy_kick")
generuj_tabele_licznosci(dane, "wag_lc")
generuj_tabele_licznosci(dane, "plec_lc")
generuj_tabele_licznosci(dane, "wiek_lc")
generuj_tabele_licznosci(dane, "runda_lc")
generuj_tabele_licznosci(dane, "kolor_wynik")

dane_wag <- dane %>%
  group_by(wag_lc_jaka) %>%
  summarise(wartosc = n()) %>%
  mutate(
    procent = wartosc / sum(wartosc) * 100,
    etykieta = ifelse(procent > 35, paste0(round(procent, 1), "%"), ""),
    etykieta_3 = ifelse(procent > 5 & procent < 35, paste0(round(procent, 1), "%"), ""),
    etykieta_2 = ifelse(procent <= 5, paste0(round(procent, 1), "%"), "")
  )

if (!dir.exists("outputs")) {
  dir.create("outputs")
}

ggplot(dane_wag, aes(x = "", y = wartosc, fill = factor(wag_lc_jaka))) +
  geom_bar(stat = "identity", width = 2.8, color = "white") +
  geom_label_repel(data = dane_wag,
                   aes(label = etykieta_2),
                   size = 7, nudge_x = 1.8, color = "black", show.legend = FALSE) +
  coord_polar("y", start = pi / 2) +
  geom_text(
    aes(label = etykieta),
    position = position_stack(vjust = 0.45),
    size = 8,
    color = "#000000"
  ) +
    geom_text(
    aes(label = etykieta_3),
    position = position_stack(vjust = 0.45),
    size = 8,
    color = "white"
  ) +
  scale_fill_viridis_d() +
  labs(title = "Zależność liczby wyprowadzonych \n punktowanych technik od \n kategorii wagowej", fill = "Kategorie wagowe") +
  theme_void() +
  theme(
    plot.title = element_text(size = 35, hjust = 0.5),
    legend.text = element_text(size = 20),
    legend.title = element_text(size = 25),
    legend.margin = margin(15, 15, 15, 15)
  )
ggsave("Ankieta__liczbaTechnik_waga.jpg", path = "outputs")

dane_plec <- dane %>%
  group_by(plec_lc_jaka) %>%
  summarise(wartosc = n()) %>%
  mutate(
    procent = wartosc / sum(wartosc) * 100,
    etykieta = ifelse(procent > 35, paste0(round(procent, 1), "%"), ""),
    etykieta_3 = ifelse(procent > 5 & procent < 35, paste0(round(procent, 1), "%"), ""),
    etykieta_2 = ifelse(procent <= 5, paste0(round(procent, 1), "%"), "")
  )

ggplot(dane_plec, aes(x = "", y = wartosc, fill = factor(plec_lc_jaka))) +
  geom_bar(stat = "identity", width = 3.5,  color = "white") +
  geom_label_repel(data = dane_plec,
                   aes(label = etykieta_2),
                   size = 7, nudge_x = 2.6, color = "black", show.legend = FALSE) +
  coord_polar("y", start = pi / 2) +
  geom_text(
    aes(label = etykieta),
    position = position_stack(vjust = 0.45),
    size = 8,
    color = "white"
  ) +
    geom_text(
    aes(label = etykieta_3),
    position = position_stack(vjust = 0.45),
    size = 8,
    color = "black"
  ) +
  scale_fill_viridis_d() +
  labs(title = "Zależność liczby \n wyprowadzonych punktowanych \n technik od płci", fill = "Płeć") +
  theme_void() +
  theme(
    plot.title = element_text(size = 35, hjust = 0.5),
    legend.text = element_text(size = 20),
    legend.title = element_text(size = 25),
    legend.margin = margin(15, 15, 15, 15)
  )
ggsave("Ankieta__liczbaTechnik_plec.jpg", path = "outputs")

dane_wiek <- dane %>%
  group_by(wiek_lc_jaka) %>%
  summarise(wartosc = n()) %>%
  mutate(
    procent = wartosc / sum(wartosc) * 100,
    etykieta = ifelse(procent > 30, paste0(round(procent, 1), "%"), ""),
    etykieta_3 = ifelse(procent > 5 & procent < 30, paste0(round(procent, 1), "%"), ""),
    etykieta_2 = ifelse(procent <= 5, paste0(round(procent, 1), "%"), "")
  )

ggplot(dane_wiek, aes(x = "", y = wartosc, fill = factor(wiek_lc_jaka))) +
  geom_bar(stat = "identity", width = 3.5,  color = "white") +
  coord_polar("y", start = pi / 2) +
  geom_text(
    aes(label = etykieta),
    position = position_stack(vjust = 0.45),
    size = 8,
    color = "#000000"
  ) +
    geom_text(
    aes(label = etykieta_3),
    position = position_stack(vjust = 0.45),
    size = 8,
    color = "white"
  ) +
  scale_fill_manual(values = c("#90d744", "#21908c", "#481f70")) +
  labs(title = "Zależność liczby \n wyprowadzonych punktowanych \n technik od kategorii wiekowej", fill = "Liczba technik") +
  theme_void() +
  theme(
    plot.title = element_text(size = 35, hjust = 0.5),
    legend.text = element_text(size = 20),
    legend.title = element_text(size = 25),
    legend.margin = margin(15, 15, 15, 15)
  )
ggsave("Ankieta__liczbaTechnik_wiek.jpg", path = "outputs")

dane_runda <- dane %>%
  group_by(runda_lc_jaka) %>%
  summarise(wartosc = n()) %>%
  mutate(
    procent = wartosc / sum(wartosc) * 100,
    etykieta = ifelse(procent > 35, paste0(round(procent, 1), "%"), ""),
    etykieta_4 = ifelse(procent >= 20 & procent < 25, paste0(round(procent, 1), "%"), ""),
    etykieta_3 = ifelse(procent < 35 & procent >= 30, paste0(round(procent, 1), "%"), ""),
    etykieta_2 = ifelse(procent < 15, paste0(round(procent, 1), "%"), "")
  )

ggplot(dane_runda, aes(x = "", y = wartosc, fill = factor(runda_lc_jaka))) +
  geom_bar(stat = "identity", width = 3.5,  color = "white") +
  coord_polar("y", start = pi / 2) +
  geom_text(
    aes(label = etykieta),
    position = position_stack(vjust = 0.45),
    size = 8,
    color = "white"
  ) +
    geom_text(
    aes(label = etykieta_4),
    position = position_stack(vjust = 0.45),
    size = 8,
    color = "white"
  ) +
    geom_text(
    aes(label = etykieta_2),
    position = position_stack(vjust = 0.45),
    size = 8,
    color = "black"
  ) +
    geom_text(
    aes(label = etykieta_3),
    position = position_stack(vjust = 0.45),
    size = 8,
    color = "black"
  ) +
  scale_fill_viridis_d() +
  labs(title = "Zależność liczby \n wyprowadzonych punktowanych \n technik od rundy", fill = "Liczba technik") +
  theme_void() +
  theme(
    plot.title = element_text(size = 35, hjust = 0.5),
    legend.text = element_text(size = 20),
    legend.title = element_text(size = 25),
    legend.margin = margin(15, 15, 15, 15)
  )
ggsave("Ankieta__liczbaTechnik_runda.jpg", path = "outputs")

dane <- read.csv2("data/Wyniki_ankiety.csv", header = TRUE, stringsAsFactors = TRUE)
dane <- dane %>%
  filter(wag_lc_jaka != "nie dotyczy")
dane$wag_lc_jaka <- factor(dane$wag_lc_jaka, levels = c("lekkie", "srednie", "ciezkie"))

dane_wag_2 <- dane %>%
  group_by(wag_lc_jaka) %>%
  summarise(wartosc = n()) %>%
  mutate(
    procent = wartosc / sum(wartosc) * 100,
    etykieta = ifelse(procent > 5 & procent < 50, paste0(round(procent, 1), "%"), ""),
    etykieta_3 = ifelse(procent > 50, paste0(round(procent, 1), "%"), ""),
    etykieta_2 = ifelse(procent <= 5, paste0(round(procent, 1), "%"), "")
  )

ggplot(dane_wag_2, aes(x = "", y = wartosc, fill = factor(wag_lc_jaka))) +
  geom_bar(stat = "identity", width = 3.5,  color = "white") +
  geom_label_repel(data = dane_wag_2,
                   aes(label = etykieta_2),
                   size = 7, nudge_x = 2.6, color = "black", show.legend = FALSE) +
  coord_polar("y", start = pi / 2) +
  geom_text(
    aes(label = etykieta_3),
    position = position_stack(vjust = 0.45),
    size = 8,
    color = "white"
  ) +
    geom_text(
    aes(label = etykieta),
    position = position_stack(vjust = 0.45),
    size = 8,
    color = "black"
  ) +
  scale_fill_manual(values = c("#90d744", "#21908c", "#481f70")) +
  labs(fill = "Kategorie wagowe:") +
  theme_void() +
  theme(
    plot.title = element_text(size = 35, hjust = 0.5),
    legend.text = element_text(size = 20),
    legend.title = element_text(size = 25),
    legend.margin = margin(15, 15, 15, 15)
  )
ggsave("Ankieta__liczbaTechnik_waga_2.jpg", path = "outputs")

dane <- read.csv2("data/Wyniki_ankiety.csv", header = TRUE, stringsAsFactors = TRUE)
dane <- dane %>%
  filter(plec_lc_jaka != "nie dotyczy")
dane$plec_lc_jaka <- factor(dane$plec_lc_jaka, levels = c("M", "F"))

dane_plec_2 <- dane %>%
  group_by(plec_lc_jaka) %>%
  summarise(wartosc = n()) %>%
  mutate(
    procent = wartosc / sum(wartosc) * 100,
    etykieta = ifelse(procent > 15, paste0(round(procent, 1), "%"), ""),
    etykieta_2 = ifelse(procent < 15, paste0(round(procent, 1), "%"), "")
  )

ggplot(dane_plec_2, aes(x = "", y = wartosc, fill = factor(plec_lc_jaka))) +
  geom_bar(stat = "identity", width = 3.5,  color = "white") +
  coord_polar("y", start = pi / 2) +
  geom_text(
    aes(label = etykieta),
    position = position_stack(vjust = 0.45),
    size = 8,
    color = "white"
  ) +
    geom_text(
    aes(label = etykieta_2),
    position = position_stack(vjust = 0.45),
    size = 8,
    color = "black"
  ) +
  scale_fill_viridis_d() +
  labs(fill = "Płeć:") +
  theme_void() +
  theme(
    plot.title = element_text(size = 35, hjust = 0.5),
    legend.text = element_text(size = 20),
    legend.title = element_text(size = 25),
    legend.margin = margin(15, 15, 15, 15)
  )
ggsave("Ankieta__liczbaTechnik_plec)2.jpg", path = "outputs")

dane <- read.csv2("data/Wyniki_ankiety.csv", header = TRUE, stringsAsFactors = TRUE)
dane <- dane %>%
  filter(wiek_lc_jaka != "nie dotyczy")

dane_wiek_2 <- dane %>%
  group_by(wiek_lc_jaka) %>%
  summarise(wartosc = n()) %>%
  mutate(
    procent = wartosc / sum(wartosc) * 100,
    etykieta = ifelse(procent > 50, paste0(round(procent, 1), "%"), ""),
    etykieta_2 = ifelse(procent < 50, paste0(round(procent, 1), "%"), "")
  )

ggplot(dane_wiek_2, aes(x = "", y = wartosc, fill = factor(wiek_lc_jaka))) +
  geom_bar(stat = "identity", width = 3.5,  color = "white") +
  coord_polar("y", start = pi / 2) +
  geom_text(
    aes(label = etykieta),
    position = position_stack(vjust = 0.45),
    size = 8,
    color = "white"
  ) +
  geom_text(
    aes(label = etykieta_2),
    position = position_stack(vjust = 0.45),
    size = 8,
    color = "black"
  ) +
  scale_fill_viridis_d() +
  labs(fill = "Kategoria wiekowa:") +
  theme_void() +
  theme(
    plot.title = element_text(size = 35, hjust = 0.5),
    legend.text = element_text(size = 20),
    legend.title = element_text(size = 25),
    legend.margin = margin(15, 15, 15, 15)
  )
ggsave("Ankieta__liczbaTechnik_wiek_2.jpg", path = "outputs")

dane <- read.csv2("data/Wyniki_ankiety.csv", header = TRUE, stringsAsFactors = TRUE)
dane <- dane %>%
  filter(runda_lc_jaka != "nie dotyczy")

dane_runda_2 <- dane %>%
  group_by(runda_lc_jaka) %>%
  summarise(wartosc = n()) %>%
  mutate(
    procent = wartosc / sum(wartosc) * 100,
    etykieta = ifelse(procent > 40, paste0(round(procent, 1), "%"), ""),
    etykieta_2 = ifelse(procent < 40, paste0(round(procent, 1), "%"), "")
  )

ggplot(dane_runda_2, aes(x = "", y = wartosc, fill = factor(runda_lc_jaka))) +
  geom_bar(stat = "identity", width = 3.5,  color = "white") +
  coord_polar("y", start = pi / 2) +
  geom_text(
    aes(label = etykieta),
    position = position_stack(vjust = 0.45),
    size = 8,
    color = "white"
  ) +
  geom_text(
    aes(label = etykieta_2),
    position = position_stack(vjust = 0.45),
    size = 8,
    color = "black"
  ) +
  scale_fill_viridis_d() +
  labs(fill = "Runda") +
  theme_void() +
  theme(
    plot.title = element_text(size = 35, hjust = 0.5),
    legend.text = element_text(size = 20),
    legend.title = element_text(size = 25),
    legend.margin = margin(15, 15, 15, 15)
  )
ggsave("Ankieta__liczbaTechnik_runda_2.jpg", path = "outputs")

dane <- read.csv2("data/Wyniki_ankiety.csv", header = TRUE, stringsAsFactors = TRUE)
generuj_tabele_licznosci(dane, "kolor_wynik")

dane <- dane %>%
  filter(kolor_wynik_jaki != "nie dotyczy")

dane_kolor <- dane %>%
  group_by(kolor_wynik_jaki) %>%
  summarise(wartosc = n()) %>%
  mutate(
    procent = wartosc / sum(wartosc) * 100,
    etykieta = ifelse(procent > 5, paste0(round(procent, 1), "%"), ""),
    etykieta_2 = ifelse(procent <= 5, paste0(round(procent, 1), "%"), "")
  )

ggplot(dane_kolor, aes(x = "", y = wartosc, fill = factor(kolor_wynik_jaki))) +
  geom_bar(stat = "identity", width = 3.5,  color = "white") +
  coord_polar("y", start = pi / 2) +
  geom_text(
    aes(label = etykieta),
    position = position_stack(vjust = 0.45),
    size = 8,
    color = "black"
  ) +
  scale_fill_viridis_d() +
  scale_fill_manual(
    values = c("czerwony" = "red", "niebieski" = "#00a6ff")
  ) +
  labs(title = "Prawdopodobieństwo wygranej \n w zależności od koloru", fill = "Kolor") +
  theme_void() +
  theme(
    plot.title = element_text(size = 35, hjust = 0.5),
    legend.text = element_text(size = 20),
    legend.title = element_text(size = 25),
    legend.margin = margin(15, 15, 15, 15)
  )
ggsave("Ankieta__kolor_wynik.jpg", path = "outputs")
