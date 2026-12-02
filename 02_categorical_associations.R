library(magrittr)

dane <- read.csv2("data/dane_wszystkie.csv", header = TRUE, stringsAsFactors = TRUE)
dane$l_c_kat <- factor(dane$l_c_kat, levels = c("mala", "srednia", "duza"))
dane$kat_wiek <- factor(dane$kat_wiek, levels = c("junior", "senior"))
dane$kat_wag_kat <- factor(dane$kat_wag_kat, levels = c("lekka", "srednia", "ciezka"))
head(dane)
dane_czyste <- na.omit(dane)
head(dane_czyste)

generuj_tabele_wielodzielcza <- function(dane, zmienna1, zmienna2) {
  tabela <- table(dane[[zmienna1]], dane[[zmienna2]])

sumy_wierszy <- rowSums(tabela)

sumy_kolumn <- colSums(tabela)

tabela_sumy <- cbind(tabela, "Suma" = sumy_wierszy)
  tabela_sumy <- rbind(tabela_sumy, "Suma" = c(sumy_kolumn, ""))

knitr::kable(tabela_sumy,
        caption = paste("Tabela liczności dla zmiennych", zmienna1, "i", zmienna2),
        align = "c",
        booktabs = TRUE) %>%
    kableExtra::kable_styling(latex_options = c("striped", "hold_position"))
}

generuj_tabele_wielodzielcza(dane_czyste, "kat_wag_kat", "l_c_kat")
generuj_tabele_wielodzielcza(dane_czyste, "runda", "l_c_kat")
generuj_tabele_wielodzielcza(dane_czyste, "plec", "l_c_kat")
generuj_tabele_wielodzielcza(dane_czyste, "kat_wiek", "l_c_kat")

alpha = 0.05

fisher_waga <- fisher.test(dane_czyste$l_c_kat, dane_czyste$kat_wag_kat, conf.level = 1 - alpha, workspace = 2e8)$p.value
fisher_waga

fisher_plec <- fisher.test(dane_czyste$l_c_kat, dane_czyste$plec, conf.level = 1 - alpha, workspace = 2e8)$p.value
fisher_plec

fisher_runda <- fisher.test(dane_czyste$l_c_kat, dane_czyste$runda, conf.level = 1 - alpha, workspace = 2e8)$p.value
fisher_runda

fisher_wiek <- fisher.test(dane_czyste$l_c_kat, dane_czyste$kat_wiek, conf.level = 1 - alpha, workspace = 2e8)$p.value
fisher_wiek

tabela_runda <- table(dane_czyste$l_c_kat, dane_czyste$runda)
pearson_runda <- chisq.test(tabela_runda)
print(pearson_runda)

tabela_plec <- table(dane_czyste$l_c_kat, dane_czyste$plec)
pearson_plec <- chisq.test(tabela_plec)
print(pearson_plec)

tabela_wiek <- table(dane_czyste$l_c_kat, dane_czyste$kat_wiek)
pearson_wiek <- chisq.test(tabela_wiek)
print(pearson_wiek)

tabela_waga <- table(dane_czyste$l_c_kat, dane_czyste$kat_wag_kat)
pearson_waga <- chisq.test(tabela_waga)
print(pearson_waga)

perform_chi_squared_tests <- function(dane_czyste, var1, var2) {

if (!all(c(var1, var2) %in% names(dane_czyste))) {
    stop("Jedna lub więcej zmiennych nie istnieje w danych.")
  }

contingency_table <- table(dane_czyste[[var1]], dane_czyste[[var2]])

pearson_test <- chisq.test(contingency_table, correct = FALSE)

g_test <- DescTools::GTest(contingency_table)

list(
    pearson_chi_squared = list(
      statistic = pearson_test$statistic,
      p_value = pearson_test$p.value
    ),
    g_test = list(
      statistic = g_test$statistic,
      p_value = g_test$p.value
    ),
    pearson_test
  )
}

chi_waga = perform_chi_squared_tests(dane_czyste, "l_c_kat", "kat_wag_kat")
print(chi_waga)

chi_wiek = perform_chi_squared_tests(dane_czyste, "l_c_kat", "kat_wiek")
print(chi_wiek)

chi_runda = perform_chi_squared_tests(dane_czyste, "l_c_kat", "runda")
print(chi_runda)

chi_plec = perform_chi_squared_tests(dane_czyste, "l_c_kat", "plec")
print(chi_plec)

srednia_l_kop_p <- aggregate(l_ciosow_n ~ plec, data = dane, FUN = mean)
print(srednia_l_kop_p)

srednia_l_ude_p <- aggregate(l_ciosow_r ~ plec, data = dane, FUN = mean)
print(srednia_l_ude_p)

srednia_l_p <- aggregate(l_ciosow ~ plec, data = dane, FUN = mean)
print(srednia_l_p)

srednia_l_kop_wag <- aggregate(l_ciosow_n ~ kat_wag_kat, data = dane, FUN = mean)
print(srednia_l_kop_wag)

srednia_l_ude_wag <- aggregate(l_ciosow_r ~ kat_wag_kat, data = dane, FUN = mean)
print(srednia_l_ude_wag)

srednia_l_wag <- aggregate(l_ciosow ~ kat_wag_kat, data = dane, FUN = mean)
print(srednia_l_wag)

srednia_l_kop_runda <- aggregate(l_ciosow_n ~ runda, data = dane, FUN = mean)
print(srednia_l_kop_runda)

srednia_l_ude_runda <- aggregate(l_ciosow_r ~ runda, data = dane, FUN = mean)
print(srednia_l_ude_runda)

srednia_l_runda <- aggregate(l_ciosow ~ runda, data = dane, FUN = mean)
print(srednia_l_runda)

srednia_l_kop_wiek <- aggregate(l_ciosow_n ~ kat_wiek, data = dane, FUN = mean)
print(srednia_l_kop_wiek)

srednia_l_ude_wiek <- aggregate(l_ciosow_r ~ kat_wiek, data = dane, FUN = mean)
print(srednia_l_ude_wiek)

srednia_l_wiek <- aggregate(l_ciosow ~ kat_wiek, data = dane, FUN = mean)
print(srednia_l_wiek)
