dane <- read.csv2("data/dane_wszystkie.csv", header = TRUE, stringsAsFactors = TRUE)
dane$l_c_kat <- as.factor(dane$l_c_kat)
dane$runda <- as.factor(dane$runda)
dane$plec <- as.factor(dane$plec)
dane$kat_wag_kat <- as.factor(dane$kat_wag_kat)
dane$kat_wiek <- as.factor(dane$kat_wiek)
dane$kolor <- as.factor(dane$kolor)
dane_czyste <- na.omit(dane)

library(dplyr)

grouped_contingency <- dane_czyste %>%
  group_by(kat_wag_kat, l_c_kat) %>%
  summarize(Count = n()) %>%
  tidyr::spread(l_c_kat, Count, fill = 0)

marginal_contingency <- dane_czyste %>%
  group_by(l_c_kat) %>%
  summarize(Count = n())

grouped_percents <- dane_czyste %>%
  group_by(kat_wag_kat, l_c_kat) %>%
  summarize(Count = n()) %>%
  mutate(Percent = Count / sum(Count) * 100)

marginal_percents <- dane_czyste %>%
  group_by(l_c_kat) %>%
  summarize(Count = n()) %>%
  mutate(Percent = Count / sum(Count) * 100)

print("Procentowe rozkłady dla kategorii wagowych:")
print(grouped_percents)

print("Procentowe rozkłady marginalne:")
print(marginal_percents)

merged_percents <- merge(
  grouped_percents,
  marginal_percents,
  by = "l_c_kat",
  suffixes = c("_group", "_marginal")
)

merged_percents <- merged_percents %>%
  mutate(Difference = abs(Percent_group - Percent_marginal))

print("Różnice procentowe pomiędzy grupami a rozkładem marginalnym:")
print(merged_percents)

if (any(merged_percents$Difference > 10)) {
  print("Możliwy paradoks Simpsona: Znaczące różnice w rozkładach procentowych.")
} else {
  print("Nie zaobserwowano znaczących różnic w rozkładach procentowych.")
}

grouped_contingency <- dane_czyste %>%
  group_by(plec, l_c_kat) %>%
  summarize(Count = n()) %>%
  tidyr::spread(l_c_kat, Count, fill = 0)

marginal_contingency <- dane_czyste %>%
  group_by(l_c_kat) %>%
  summarize(Count = n())

grouped_percents <- dane_czyste %>%
  group_by(plec, l_c_kat) %>%
  summarize(Count = n()) %>%
  mutate(Percent = Count / sum(Count) * 100)

marginal_percents <- dane_czyste %>%
  group_by(l_c_kat) %>%
  summarize(Count = n()) %>%
  mutate(Percent = Count / sum(Count) * 100)

print("Procentowe rozkłady dla płci:")
print(grouped_percents)

print("Procentowe rozkłady marginalne:")
print(marginal_percents)

merged_percents <- merge(
  grouped_percents,
  marginal_percents,
  by = "l_c_kat",
  suffixes = c("_group", "_marginal")
)

merged_percents <- merged_percents %>%
  mutate(Difference = abs(Percent_group - Percent_marginal))

print("Różnice procentowe pomiędzy grupami a rozkładem marginalnym:")
print(merged_percents)

if (any(merged_percents$Difference > 10)) {
  print("Możliwy paradoks Simpsona: Znaczące różnice w rozkładach procentowych.")
} else {
  print("Nie zaobserwowano znaczących różnic w rozkładach procentowych.")
}

grouped_contingency <- dane_czyste %>%
  group_by(kat_wiek, l_c_kat) %>%
  summarize(Count = n()) %>%
  tidyr::spread(l_c_kat, Count, fill = 0)

marginal_contingency <- dane_czyste %>%
  group_by(l_c_kat) %>%
  summarize(Count = n())

grouped_percents <- dane_czyste %>%
  group_by(kat_wiek, l_c_kat) %>%
  summarize(Count = n()) %>%
  mutate(Percent = Count / sum(Count) * 100)

marginal_percents <- dane_czyste %>%
  group_by(l_c_kat) %>%
  summarize(Count = n()) %>%
  mutate(Percent = Count / sum(Count) * 100)

print("Procentowe rozkłady dla kategorii wiekowych:")
print(grouped_percents)

print("Procentowe rozkłady marginalne:")
print(marginal_percents)

merged_percents <- merge(
  grouped_percents,
  marginal_percents,
  by = "l_c_kat",
  suffixes = c("_group", "_marginal")
)

merged_percents <- merged_percents %>%
  mutate(Difference = abs(Percent_group - Percent_marginal))

print("Różnice procentowe pomiędzy grupami a rozkładem marginalnym:")
print(merged_percents)

if (any(merged_percents$Difference > 10)) {
  print("Możliwy paradoks Simpsona: Znaczące różnice w rozkładach procentowych.")
} else {
  print("Nie zaobserwowano znaczących różnic w rozkładach procentowych.")
}

grouped_contingency <- dane_czyste %>%
  group_by(runda, l_c_kat) %>%
  summarize(Count = n()) %>%
  tidyr::spread(l_c_kat, Count, fill = 0)

marginal_contingency <- dane_czyste %>%
  group_by(l_c_kat) %>%
  summarize(Count = n())

grouped_percents <- dane_czyste %>%
  group_by(runda, l_c_kat) %>%
  summarize(Count = n()) %>%
  mutate(Percent = Count / sum(Count) * 100)

marginal_percents <- dane_czyste %>%
  group_by(l_c_kat) %>%
  summarize(Count = n()) %>%
  mutate(Percent = Count / sum(Count) * 100)

print("Procentowe rozkłady dla rund:")
print(grouped_percents)

print("Procentowe rozkłady marginalne:")
print(marginal_percents)

merged_percents <- merge(
  grouped_percents,
  marginal_percents,
  by = "l_c_kat",
  suffixes = c("_group", "_marginal")
)

merged_percents <- merged_percents %>%
  mutate(Difference = abs(Percent_group - Percent_marginal))

print("Różnice procentowe pomiędzy grupami a rozkładem marginalnym:")
print(merged_percents)

if (any(merged_percents$Difference > 10)) {
  print("Możliwy paradoks Simpsona: Znaczące różnice w rozkładach procentowych.")
} else {
  print("Nie zaobserwowano znaczących różnic w rozkładach procentowych.")
}

grouped_contingency <- dane_czyste %>%
  group_by(kolor, l_c_kat) %>%
  summarize(Count = n()) %>%
  tidyr::spread(l_c_kat, Count, fill = 0)

marginal_contingency <- dane_czyste %>%
  group_by(l_c_kat) %>%
  summarize(Count = n())

grouped_percents <- dane_czyste %>%
  group_by(kolor, l_c_kat) %>%
  summarize(Count = n()) %>%
  mutate(Percent = Count / sum(Count) * 100)

marginal_percents <- dane_czyste %>%
  group_by(l_c_kat) %>%
  summarize(Count = n()) %>%
  mutate(Percent = Count / sum(Count) * 100)

print("Procentowe rozkłady dla koloru:")
print(grouped_percents)

print("Procentowe rozkłady marginalne:")
print(marginal_percents)

merged_percents <- merge(
  grouped_percents,
  marginal_percents,
  by = "l_c_kat",
  suffixes = c("_group", "_marginal")
)

merged_percents <- merged_percents %>%
  mutate(Difference = abs(Percent_group - Percent_marginal))

print("Różnice procentowe pomiędzy grupami a rozkładem marginalnym:")
print(merged_percents)

if (any(merged_percents$Difference > 10)) {
  print("Możliwy paradoks Simpsona: Znaczące różnice w rozkładach procentowych.")
} else {
  print("Nie zaobserwowano znaczących różnic w rozkładach procentowych.")
}

overall_table <- table(dane_czyste$l_c_kat, dane_czyste$kat_wag_kat)

overall_test <- chisq.test(overall_table)

print("Wyniki testu chi-kwadrat dla całej grupy:")
print(overall_test)

perform_test_by_group <- function(dane_czyste) {
  results <- list()

for (level in unique(dane_czyste$kat_wag_kat)) {
    subset_data <- subset(dane_czyste, kat_wag_kat == level)
    contingency_table <- table(subset_data$l_c_kat)

test_result <- chisq.test(contingency_table)
    results[[level]] <- list(
      p_value = test_result$p.value,
      test_result = test_result
    )
  }
  return(results)
}

group_tests <- perform_test_by_group(dane_czyste)

print("Wyniki testu chi-kwadrat dla poszczególnych kategorii wagowych:")
for (level in names(group_tests)) {
  cat("\nKategoria wagowa:", level, "\n")
  print(group_tests[[level]]$test_result)
}

if (overall_test$p.value < 0.05) {
  print("Hipoteza zerowa o niezależności jest odrzucona dla całej grupy.")
} else {
  print("Brak podstaw do odrzucenia hipotezy zerowej dla całej grupy.")
}

for (level in names(group_tests)) {
  if (group_tests[[level]]$p_value < 0.05) {
    cat("Hipoteza zerowa o niezależności jest odrzucona dla grupy:", level, "\n")
  } else {
    cat("Brak podstaw do odrzucenia hipotezy zerowej dla grupy:", level, "\n")
  }
}

overall_table <- table(dane_czyste$l_c_kat, dane_czyste$plec)

overall_test <- chisq.test(overall_table)

print("Wyniki testu chi-kwadrat dla całej grupy:")
print(overall_test)

perform_test_by_group <- function(dane_czyste) {
  results <- list()

for (level in unique(dane_czyste$plec)) {
    subset_data <- subset(dane_czyste, plec == level)
    contingency_table <- table(subset_data$l_c_kat)

test_result <- chisq.test(contingency_table)
    results[[level]] <- list(
      p_value = test_result$p.value,
      test_result = test_result
    )
  }
  return(results)
}

group_tests <- perform_test_by_group(dane_czyste)

print("Wyniki testu chi-kwadrat dla poszczególnych płci:")
for (level in names(group_tests)) {
  cat("\nPłeć:", level, "\n")
  print(group_tests[[level]]$test_result)
}

if (overall_test$p.value < 0.05) {
  print("Hipoteza zerowa o niezależności jest odrzucona dla całej grupy.")
} else {
  print("Brak podstaw do odrzucenia hipotezy zerowej dla całej grupy.")
}

for (level in names(group_tests)) {
  if (group_tests[[level]]$p_value < 0.05) {
    cat("Hipoteza zerowa o niezależności jest odrzucona dla grupy:", level, "\n")
  } else {
    cat("Brak podstaw do odrzucenia hipotezy zerowej dla grupy:", level, "\n")
  }
}

overall_table <- table(dane_czyste$l_c_kat, dane_czyste$kat_wiek)

overall_test <- chisq.test(overall_table)

print("Wyniki testu chi-kwadrat dla całej grupy:")
print(overall_test)

perform_test_by_group <- function(dane_czyste) {
  results <- list()

for (level in unique(dane_czyste$kat_wiek)) {
    subset_data <- subset(dane_czyste, kat_wiek == level)
    contingency_table <- table(subset_data$l_c_kat)

test_result <- chisq.test(contingency_table)
    results[[level]] <- list(
      p_value = test_result$p.value,
      test_result = test_result
    )
  }
  return(results)
}

group_tests <- perform_test_by_group(dane_czyste)

print("Wyniki testu chi-kwadrat dla poszczególnych kategorii wiekowych:")
for (level in names(group_tests)) {
  cat("\nKategoria wiekowa:", level, "\n")
  print(group_tests[[level]]$test_result)
}

if (overall_test$p.value < 0.05) {
  print("Hipoteza zerowa o niezależności jest odrzucona dla całej grupy.")
} else {
  print("Brak podstaw do odrzucenia hipotezy zerowej dla całej grupy.")
}

for (level in names(group_tests)) {
  if (group_tests[[level]]$p_value < 0.05) {
    cat("Hipoteza zerowa o niezależności jest odrzucona dla grupy:", level, "\n")
  } else {
    cat("Brak podstaw do odrzucenia hipotezy zerowej dla grupy:", level, "\n")
  }
}

overall_table <- table(dane_czyste$l_c_kat, dane_czyste$runda)

overall_test <- chisq.test(overall_table)

print("Wyniki testu chi-kwadrat dla całej grupy:")
print(overall_test)

perform_test_by_group <- function(dane_czyste) {
  results <- list()

for (level in unique(dane_czyste$runda)) {
    subset_data <- subset(dane_czyste, runda == level)
    contingency_table <- table(subset_data$l_c_kat)

test_result <- chisq.test(contingency_table)
    results[[level]] <- list(
      p_value = test_result$p.value,
      test_result = test_result
    )
  }
  return(results)
}

group_tests <- perform_test_by_group(dane_czyste)

print("Wyniki testu chi-kwadrat dla poszczególnych rund:")
for (level in names(group_tests)) {
  cat("\nRunda:", level, "\n")
  print(group_tests[[level]]$test_result)
}

if (overall_test$p.value < 0.05) {
  print("Hipoteza zerowa o niezależności jest odrzucona dla całej grupy.")
} else {
  print("Brak podstaw do odrzucenia hipotezy zerowej dla całej grupy.")
}

for (level in names(group_tests)) {
  if (group_tests[[level]]$p_value < 0.05) {
    cat("Hipoteza zerowa o niezależności jest odrzucona dla grupy:", level, "\n")
  } else {
    cat("Brak podstaw do odrzucenia hipotezy zerowej dla grupy:", level, "\n")
  }
}

overall_table <- table(dane_czyste$l_c_kat, dane_czyste$kolor)

overall_test <- chisq.test(overall_table)

print("Wyniki testu chi-kwadrat dla całej grupy:")
print(overall_test)

perform_test_by_group <- function(dane_czyste) {
  results <- list()

for (level in unique(dane_czyste$kolor)) {
    subset_data <- subset(dane_czyste, kolor == level)
    contingency_table <- table(subset_data$l_c_kat)

test_result <- chisq.test(contingency_table)
    results[[level]] <- list(
      p_value = test_result$p.value,
      test_result = test_result
    )
  }
  return(results)
}

group_tests <- perform_test_by_group(dane_czyste)

print("Wyniki testu chi-kwadrat dla poszczególnych kolorów:")
for (level in names(group_tests)) {
  cat("\nKKolor:", level, "\n")
  print(group_tests[[level]]$test_result)
}

if (overall_test$p.value < 0.05) {
  print("Hipoteza zerowa o niezależności jest odrzucona dla całej grupy.")
} else {
  print("Brak podstaw do odrzucenia hipotezy zerowej dla całej grupy.")
}

for (level in names(group_tests)) {
  if (group_tests[[level]]$p_value < 0.05) {
    cat("Hipoteza zerowa o niezależności jest odrzucona dla grupy:", level, "\n")
  } else {
    cat("Brak podstaw do odrzucenia hipotezy zerowej dla grupy:", level, "\n")
  }
}
