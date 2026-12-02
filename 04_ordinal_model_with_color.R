library(MASS)

dane <- read.csv2("data/dane_wszystkie.csv", header = TRUE, stringsAsFactors = TRUE)

unique(dane$l_c_kat)
unique(dane$kat_wiek)
unique(dane$kat_wag_kat)
unique(dane$runda)
unique(dane$plec)

dane$l_c_kat <- factor(dane$l_c_kat, levels = c("mala", "srednia", "duza"))
dane$kat_wiek <- as.factor(dane$kat_wiek)
dane$kat_wag_kat <- as.factor(dane$kat_wag_kat)
dane$runda <- as.factor(dane$runda)
dane$plec <- as.factor(dane$plec)
dane$kolor <- as.factor(dane$kolor)

dane_czyste <- na.omit(dane)

levels(dane_czyste$l_c_kat)

model <- polr(l_c_kat ~ kat_wag_kat + kat_wiek + plec + runda + kolor , data = dane_czyste, method = "logistic", Hess = TRUE)
model
summary(model)
zeta <- model$zeta
zeta

step(model)

model_summary <- summary(model)
coefficients <- model_summary$coefficients[, "Value"]
standard_errors <- model_summary$coefficients[, "Std. Error"]
z_values <- coefficients / standard_errors
p_values <- 2 * (1 - pnorm(abs(z_values), 0, 1))
p_values
