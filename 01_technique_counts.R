library(ggplot2)

library(xtable)

library(dplyr)

dane <- read.csv2("data/dane_wszystkie.csv", header = TRUE, stringsAsFactors = TRUE)
dane$l_c_kat <- factor(dane$l_c_kat, levels = c("mala", "srednia", "duza"), labels = c("mała", "średnia", "duża"))
dane$runda <- factor(dane$runda, levels = c("1", "2", "3"))
dane$kat_wag_kat <- factor(dane$kat_wag_kat, levels = c("lekka", "srednia", "ciezka"), labels = c("lekka", "średnia", "ciezka"))
dane$kat_wiek <- factor(dane$kat_wiek, levels = c("junior", "senior"))
dane_czyste <- na.omit(dane)
head(dane)
summary(dane)
summary(dane_czyste)

tabela_czestosci_r <- table(dane$l_ciosow_r)
proporcje_r <- prop.table(tabela_czestosci_r)
xtable(proporcje_r, digits = c(0, 6))
print(proporcje_r)

tabela_czestosci_n <- table(dane$l_ciosow_n)
proporcje_n <- prop.table(tabela_czestosci_n)
xtable(proporcje_n, digits = c(0, 6))

tabela_czestosci <- table(dane$l_ciosow)
proporcje <- prop.table(tabela_czestosci)
xtable(proporcje, digits = c(0, 6))

library(ggrepel)

dane_n <- dane_czyste %>%
  group_by(l_ciosow_n) %>%
  summarise(wartosc = n()) %>%
  mutate(
    procent = wartosc / sum(wartosc) * 100,
    etykieta = ifelse(procent > 6, paste0(round(procent, 1), "%"), ""),
    etykieta_2 = ifelse(procent <= 6, paste0(round(procent, 1), "%"), "")
  )

if (!dir.exists("outputs")) {
  dir.create("outputs")
}

ggplot(dane_n, aes(x = "", y = wartosc, fill = factor(l_ciosow_n))) +
  geom_bar(stat = "identity", width = 2.8, color = "white") +
  geom_label_repel(data = dane_n,
                   aes(label = etykieta_2),
                   size = 7, nudge_x = 1.8, show.legend = FALSE) +
  coord_polar("y", start = pi / 2) +
  geom_text(
    aes(label = etykieta),
    position = position_stack(vjust = 0.45),
    size = 8,
    color = "white"
  ) +
  scale_fill_viridis_d() +
  labs(title = "Liczba wyprowadzonych \n punktowanych technik nożnych", fill = "Liczba technik") +
  theme_void() +
  theme(
    plot.title = element_text(size = 35, hjust = 0.5),
    legend.text = element_text(size = 20),
    legend.title = element_text(size = 25),
    legend.margin = margin(15, 15, 15, 15)
  )
ggsave("Liczba wyprowadzonych punktowanych technik nożnych_kołowy.jpg", path = "outputs")

dane_r <- dane_czyste %>%
  group_by(l_ciosow_r) %>%
  summarise(wartosc = n()) %>%
  mutate(
    procent = wartosc / sum(wartosc) * 100,
    etykieta = ifelse(procent > 5, paste0(round(procent, 1), "%"), ""),
    etykieta_2 = ifelse(procent <= 5, paste0(round(procent, 1), "%"), "")
  )

ggplot(dane_r, aes(x = "", y = wartosc, fill = factor(l_ciosow_r))) +
  geom_bar(stat = "identity", width = 2.8, color = "white") +
  geom_label_repel(data = dane_r,
                   aes(label = etykieta_2),
                   size = 7, nudge_x = 1.8, show.legend = FALSE) +
  coord_polar("y", start = pi / 2) +
  geom_text(
    aes(label = etykieta),
    position = position_stack(vjust = 0.4),
    size = 7,
    color = "white"
  ) +
  scale_fill_viridis_d() +
  labs(title = "Liczba wyprowadzonych \n punktowanych technik ręcznych", fill = "Liczba technik") +
  theme_void() +
  theme(
    plot.title = element_text(size = 35, hjust = 0.5),
    legend.text = element_text(size = 20),
    legend.title = element_text(size = 25),
    legend.margin = margin(15, 15, 15, 15)
  )

ggsave("Liczba wyprowadzonych punktowanych technik ręcznych_kołowy.jpg", path = "outputs")

dane <- dane_czyste %>%
  group_by(l_ciosow) %>%
  summarise(wartosc = n()) %>%
  mutate(
    procent = wartosc / sum(wartosc) * 100,
    etykieta = ifelse(procent > 5, paste0(round(procent, 1), "%"), ""),
    etykieta_2 = ifelse(procent <= 5, paste0(round(procent, 1), "%"), "")
  )

ggplot(dane, aes(x = "", y = wartosc, fill = factor(l_ciosow))) +
  geom_bar(stat = "identity", width = 2.8, color = "white") +
  geom_label_repel(data = dane,
                   aes(label = etykieta_2),
                   size = 7, nudge_x = 1.8, show.legend = FALSE) +
  coord_polar("y", start = pi / 2) +
  geom_text(
    aes(label = etykieta),
    position = position_stack(vjust = 0.45),
    size = 7,
    color = "white"
  ) +
  scale_fill_viridis_d() +
  labs(title = "Liczba wszystkich \n wyprowadzonych punktowanych \n technik", fill = "Liczba technik") +
  theme_void() +
  theme(
    plot.title = element_text(size = 35, hjust = 0.5),
    legend.text = element_text(size = 20),
    legend.title = element_text(size = 25),
    legend.margin = margin(15, 15, 15, 15)
  )
ggsave("Liczba wszystkich wyprowadzonych punktowanych technik_kołowy.jpg", path = "outputs")

myColors <- c("#90d744", "#21908c", "#481f70")
par(cex.lab = 3,
    cex.axis = 20)

mosaicplot(table(dane_czyste$l_c_kat, dane_czyste$kat_wag_kat), color=myColors, xlab = 'Liczba wszystkich uderzeń', ylab = 'Kategoria wagowa')
mosaicplot(table(dane_czyste$l_c_kat, dane_czyste$plec), color=myColors, xlab = 'Liczba wszystkich uderzeń', ylab = 'Płeć')
mosaicplot(table(dane_czyste$l_c_kat, dane_czyste$runda), color=myColors, xlab = 'Liczba wszystkich uderzeń', ylab = 'Runda')
mosaicplot(table(dane_czyste$l_c_kat, dane_czyste$kat_wiek), color=myColors, xlab = 'Liczba wszystkich uderzeń', ylab = 'Kategoria wiekowa')

generuj_tabele_licznosci <- function(dane_czyste, zmienna) {
  tabela <- table(dane_czyste[[zmienna]], useNA = "ifany")

knitr::kable(tabela,
        caption = paste("Tabela liczności dla zmiennej", zmienna),
        align = "c",
        col.names = c(zmienna, "Liczba występowań"),
        booktabs = TRUE) %>%
    kableExtra::kable_styling(latex_options = c("striped", "hold_position"))
}

dane_agg <- dane_czyste %>%
  group_by(kat_wag_kat, l_c_kat) %>%
  summarise(liczba = n()) %>%
  group_by(l_c_kat) %>%
  mutate(procent = liczba / sum(liczba) * 100)

ggplot(dane_agg, aes(x = l_c_kat, y = liczba, fill = kat_wag_kat)) +
  geom_bar(color = "lightblue", position = "dodge", stat = "identity") +
  geom_text(aes(label = paste0(round(procent, 1), "%")),
            position = position_dodge(width = 0.9), vjust = -0.45, size = 5) +
  labs(x = "Liczba wszystkich uderzeń",
       y = "Liczba wystąpień",
       fill = "Kategoria \n wagowa:") +
  scale_fill_manual(values = c("#90d744", "#21908c", "#481f70")) +
  theme(
    plot.title = element_text(size = 35, hjust = 0.5),
    axis.title.x = element_text(size = 25),
    axis.title.y = element_text(size = 25),
    axis.text = element_text(size = 20),
    legend.text = element_text(size = 25),
    legend.title = element_text(size = 25)
  )
ggsave("Liczba wszystkich technik_waga__słupki.jpg", path = "outputs")

dane_agg <- dane_czyste %>%
  group_by(plec, l_c_kat) %>%
  summarise(liczba = n()) %>%
  group_by(l_c_kat) %>%
  mutate(procent = liczba / sum(liczba) * 100)

ggplot(dane_agg, aes(x = l_c_kat, y = liczba, fill = plec)) +
  geom_bar(position = "dodge", stat = "identity") +
  geom_text(aes(label = paste0(round(procent, 1), "%")),
            position = position_dodge(width = 0.9), vjust = -0.3, size = 6) +
  labs(x = "Liczba wszystkich uderzeń",
       y = "Liczba wystąpień",
       fill = "Płeć:") +
  scale_fill_manual(values = c("#90d744", "#21908c", "#481f70")) +
  theme(
    plot.title = element_text(size = 35, hjust = 0.5),
    axis.title.x = element_text(size = 25),
    axis.title.y = element_text(size = 25),
    axis.text = element_text(size = 20),
    legend.text = element_text(size = 25),
    legend.title = element_text(size = 25)
  )
ggsave("Liczba wszystkich technik_płeć_słupki.jpg", path = "outputs")

dane_agg <- dane_czyste %>%
  group_by(runda, l_c_kat) %>%
  summarise(liczba = n()) %>%
  group_by(l_c_kat) %>%
  mutate(procent = liczba / sum(liczba) * 100)

ggplot(dane_agg, aes(x = l_c_kat, y = liczba, fill = runda)) +
  geom_bar(position = "dodge", stat = "identity") +
  geom_text(aes(label = paste0(round(procent, 1), "%")),
            position = position_dodge(width = 0.9), vjust = -0.3, size = 6) +
  labs(x = "Liczba wyprowadzonych, punktowanych technik",
       y = "Liczba wystąpień",
       fill = "Runda") +
  scale_fill_manual(values = c("#90d744", "#21908c", "#481f70")) +
  theme(
    plot.title = element_text(size = 35, hjust = 0.5),
    axis.title.x = element_text(size = 30),
    axis.title.y = element_text(size = 30),
    axis.text = element_text(size = 20),
    legend.text = element_text(size = 25),
    legend.title = element_text(size = 25)
  )
ggsave("Liczba wszystkich technik_runda_słupki.jpg", path = "outputs")

dane_agg <- dane_czyste %>%
  group_by(kat_wiek, l_c_kat) %>%
  summarise(liczba = n()) %>%
  group_by(l_c_kat) %>%
  mutate(procent = liczba / sum(liczba) * 100)

ggplot(dane_agg, aes(x = l_c_kat, y = liczba, fill = kat_wiek)) +
  geom_bar(position = "dodge", stat = "identity") +
  geom_text(aes(label = paste0(round(procent, 1), "%")),
            position = position_dodge(width = 0.9), vjust = -0.3, size = 6) +
  labs(x = "Liczba wyprowadzonych, punktowanych technik",
       y = "Liczba wystąpień",
       fill = "Kategoria \n wiekowa") +
  scale_fill_manual(values = c("#90d744", "#21908c", "#481f70")) +
  theme(
    plot.title = element_text(size = 35, hjust = 0.5),
    axis.title.x = element_text(size = 30),
    axis.title.y = element_text(size = 30),
    axis.text = element_text(size = 20),
    legend.text = element_text(size = 25),
    legend.title = element_text(size = 25)
  )
ggsave("Liczba wszystkich technik_wiek_słupki.jpg", path = "outputs")

suma_kopniec <- sum(dane_czyste$l_ciosow_n)
print(suma_kopniec)

suma_uderzen <- sum(dane_czyste$l_ciosow_r)
print(suma_uderzen)

suma <- sum(dane_czyste$l_ciosow)
print(suma)

srednia_l_ciosow_r <- mean(dane_czyste$l_ciosow_r)
print(srednia_l_ciosow_r)

srednia_l_ciosow_n <- mean(dane_czyste$l_ciosow_n)
print(srednia_l_ciosow_n)

srednia_l_ciosow <- mean(dane_czyste$l_ciosow)
print(srednia_l_ciosow)

sd_l_ciosow_r <- sd(dane_czyste$l_ciosow_r)
print(sd_l_ciosow_r)

sd_l_ciosow_n <- sd(dane_czyste$l_ciosow_n)
print(sd_l_ciosow_n)

sd_l_ciosow <- sd(dane_czyste$l_ciosow)
print(sd_l_ciosow)

mediana_l_ciosow_r <- median(dane_czyste$l_ciosow_r)
print(mediana_l_ciosow_r)

mediana_l_ciosow_n <- median(dane_czyste$l_ciosow_n)
print(mediana_l_ciosow_n)

mediana_l_ciosow <- median(dane_czyste$l_ciosow)
print(mediana_l_ciosow)
