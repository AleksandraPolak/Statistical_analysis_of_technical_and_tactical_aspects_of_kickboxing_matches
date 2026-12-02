library(dplyr)
library(ggplot2)

dane <- read.csv2("data/dane_kolor_pkt.csv", header = TRUE, stringsAsFactors = TRUE)
dane$wynik <- as.numeric(dane$wynik) - 1
dane$kolor <- as.factor(dane$kolor)
dane_czyste <- na.omit(dane)
head(dane_czyste)

probabilities <- dane_czyste %>%
  group_by(kolor) %>%
  summarize(
    total = n(),
    wins = sum(wynik),
    probability = wins / total
  )

probabilities <- probabilities %>%
  mutate(
    etykieta = ifelse(probability * 100 > 50, paste0(round(probability * 100, 1), "%"), ""),
    etykieta_2 = ifelse(probability * 100 < 50, paste0(round(probability * 100, 1), "%"), "")
  )

if (!dir.exists("outputs")) {
  dir.create("outputs")
}

ggplot(probabilities, aes(x = "", y = probability, fill = factor(kolor))) +
  geom_bar(stat = "identity", width = 2.8, color = "white") +
  coord_polar("y", start = pi / 2) +
  geom_text(
    aes(label = etykieta),
    position = position_stack(vjust = 0.45),
    size = 8,
    color = "black"
  ) +
  geom_text(
    aes(label = etykieta_2),
    position = position_stack(vjust = 0.45),
    size = 8,
    color = "black"
  ) +
  scale_fill_manual(
    values = c("cz" = "red", "n" = "#00a6ff")
  ) +
  labs(title = "Prawdopodobieństwo wygranej \n w zależności od koloru", fill = "Kolor") +
  theme_void() +
  theme(
    plot.title = element_text(size = 35, hjust = 0.5),
    legend.text = element_text(size = 20),
    legend.title = element_text(size = 25),
    legend.margin = margin(15, 15, 15, 15)
  )
ggsave("Kolor_wygrana.jpg", path = "outputs")
