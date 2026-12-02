dane <- read.csv2("data/dane_kolor_pkt.csv", header = TRUE, stringsAsFactors = TRUE)
dane$wynik <- as.numeric(dane$wynik) - 1
dane$kolor <- as.factor(dane$kolor)
dane_czyste <- na.omit(dane)
head(dane_czyste)

logit_model <- glm(wynik ~ kolor, data = dane_czyste, family = binomial(link = "logit"))

summary(logit_model)

probit_model <- glm(wynik ~ kolor, data = dane_czyste, family = binomial(link = "probit"))

summary(probit_model)
