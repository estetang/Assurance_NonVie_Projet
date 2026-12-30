
rm(list = ls())

# Packages
library(tidyverse)
library(ggcorrplot)
library(xtable)
library(sf)
library(geodata)
library(DescTools)
library(patchwork)

# Ouverture de la database
data_desc <- read.csv("data_desc.csv", sep = ",", na.strings = c("", "NA"),
               check.names = FALSE)

### j'enlève les variables qui me serviront à rien dans l'analyse
vars_inutile <- c("years_claim_free", "veh_weight_og", "veh_power_og",
                  "power_imputed", "weight_imputed")

prep <- function(d, drop = vars_inutile, keep = NULL) {
  d <- d %>%
    select(-any_of(setdiff(drop, keep)))
}

data_desc <- prep(data_desc)
glimpse(data_desc)

# On réordonne les modalités ; pratique par la suite
data_desc <- data_desc %>%
  mutate(
    across(where(is.character), as.factor),
    car_value_cat = fct_reorder(car_value_cat, car_value, .fun = median),
    seniority_cat = fct_reorder(seniority_cat, seniority, .fun = median),
    nb_seats = fct_reorder(nb_seats, veh_seats, .fun = median)
  )

# 1. Analyse du portefeuille
data_desc %>%
  summarise(
    nb_contrats = n(),
    exposition_totale = sum(exposure),
    nb_sin_mat = sum(nb_claim_mat),
    nb_sin_corp = sum(nb_claim_bi),
    freq_mat = nb_sin_mat/exposition_totale,
    freq_corp = nb_sin_corp/exposition_totale
  )

data_desc %>% count(nb_claim_mat, nb_claim_bi)
table(materiel = data_desc$nb_claim_mat, corporel = data_desc$nb_claim_bi)

### Fréquence moyenne du portefeuille, en tenant compte des expositions
portfolio_mat <- sum(data_desc$nb_claim_mat) / sum(data_desc$exposure)
portfolio_corp <- sum(data_desc$nb_claim_bi) / sum(data_desc$exposure)
round(c(materiel = portfolio_mat, corporel = portfolio_corp), 4)

## 1.1 Exposition en mois
data_desc %>%
  mutate(mois = ceiling(exposure*12)) %>%
  count(mois) %>%
  mutate(part = n / sum(n))

data_desc %>%
  mutate(mois = ceiling(exposure*12)) %>%
  ggplot(aes(x = factor(mois))) +
  geom_bar(fill = "steelblue") +
  labs(x = "Nombre de mois d'exposition", y = "Nombre de contrats",
       title = "Exposition en mois") +
  theme_minimal(base_size = 12)

# Composition du portefeuille selon les différentes variables ; rapport
# Sélection des graphiques

# Figure 1 : caractéristiques contrat & assurés

# Exposition
g_expo <- data_desc %>%
  mutate(mois = ceiling(exposure * 12)) %>%
  ggplot(aes(x = factor(mois), y = after_stat(count / sum(count)))) +
  geom_bar(fill = "steelblue", colour = "steelblue4", alpha = .5) +
  labs(x = "Exposition en mois", y = "Proportion")+
  theme_minimal(base_size = 12)

# Année
g_annee <- ggplot(data_desc, aes(x = factor(year), y = after_stat(count / sum(count)))) +
  geom_bar(fill = "steelblue", colour = "steelblue4", alpha = .5) +
  labs(x = "Année", y = "Proportion") +
  theme_minimal(base_size = 12)

# Année sans sinistre
g_cf <- ggplot(data_desc, aes(x = factor(years_claim_free_cat), 
                              y = after_stat(count / sum(count)))) +
  geom_bar(fill = "steelblue", colour = "steelblue4", alpha = .5) +
  labs(x = "Nombre d'années sans sinistre enregistré", y = "Proportion") +
  theme_minimal(base_size = 12)

# Ancienneté
g_seniority <- ggplot(data_desc, aes(x = seniority, y = after_stat(count / sum(count)))) +
  geom_histogram(binwidth = 1, fill = "steelblue", colour = "steelblue4", alpha = .5) +
  labs(x = "Ancienneté (années)", y = "Proportion") +
  theme_minimal(base_size = 12)

# Age du conducteur principal
g_age <- ggplot(data_desc, aes(x = age, y = after_stat(count / sum(count)))) +
  geom_histogram(binwidth = 1, fill = "steelblue", colour = "steelblue4", alpha = .5) +
  labs(x = "Age du conducteur principal", y = "Proportion") +
  theme_minimal(base_size = 12)

# Age du second conducteur
g_age2 <- ggplot(data_desc, aes(x = factor(age_second_cat), y = after_stat(count / sum(count)))) +
  geom_bar(fill = "steelblue", colour = "steelblue4", alpha = .5) +
  labs(x = "Age du second conducteur", y = "Proportion") +
  theme_minimal(base_size = 12) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Use
g_use <- ggplot(data_desc, aes(x = factor(use), y = after_stat(count / sum(count)))) +
  geom_bar(fill = "steelblue", colour = "steelblue4", alpha = .5) +
  labs(x = "Use", y = "Proportion") +
  theme_minimal(base_size = 12)

disposition <- "
AABB
CCDD
EEFF
#GG#
"

figure_contrat <- g_expo + g_annee + g_cf + g_seniority + g_age + g_age2 + g_use +
  plot_layout(design = disposition)

figure_contrat

#ggsave("figure_contrat.png", figure_contrat, width = 18, height = 24, units = "cm", dpi = 300, bg = "white")

# Figure 2 : caractéristiques voiture

# Fuel
g_fuel <- ggplot(data_desc, aes(x = factor(fuel), y = after_stat(count / sum(count)))) +
  geom_bar(fill = "steelblue", colour = "steelblue4", alpha = .5) +
  labs(x = "Carburant", y = "Proportion") +
  theme_minimal(base_size = 12)

# Marque
g_brand <- ggplot(data_desc, aes(x = factor(brand), y = after_stat(count / sum(count)))) +
  geom_bar(fill = "steelblue", colour = "steelblue4", alpha = .5) +
  labs(x = "Marque", y = "Proportion") +
  theme_minimal(base_size = 12) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Nombre de sièges
g_seat <- ggplot(data_desc, aes(x = factor(nb_seats), y = after_stat(count / sum(count)))) +
  geom_bar(fill = "steelblue", colour = "steelblue4", alpha = .5) +
  labs(x = "Nombre de sièges", y = "Proportion") +
  theme_minimal(base_size = 12)

# Type de véhicule
g_type <- ggplot(data_desc, aes(x = factor(car_type), y = after_stat(count / sum(count)))) +
  geom_bar(fill = "steelblue", colour = "steelblue4", alpha = .5) +
  labs(x = "Type de véhicule", y = "Proportion") +
  theme_minimal(base_size = 12)

# Age du véhicule
g_carage <- ggplot(data_desc, aes(x = car_age, y = after_stat(count / sum(count)))) +
  geom_histogram(binwidth = 1, fill = "steelblue", colour = "steelblue4", alpha = .5) +
  labs(x = "Age du véhicule", y = "Proportion") +
  theme_minimal(base_size = 12)

# Puissance du véhicule
g_power <- ggplot(data_desc, aes(x = power, y = after_stat(count / sum(count)))) +
  geom_histogram(binwidth = 10, fill = "steelblue", colour = "steelblue4", alpha = .5) +
  labs(x = "Puissance (kW)", y = "Proportion") +
  theme_minimal(base_size = 12)

# Poids du véhicule
g_weight <- ggplot(data_desc, aes(x = weight, y = after_stat(count / sum(count)))) +
  geom_histogram(binwidth = 100, fill = "steelblue", colour = "steelblue4", alpha = .5) +
  labs(x = "Poids (kg)", y = "Proportion") +
  theme_minimal(base_size = 12)

# Valeur du véhicule
g_value <- ggplot(data_desc, aes(x = car_value, y = after_stat(count / sum(count)))) +
  geom_histogram(binwidth = 2000, fill = "steelblue", colour = "steelblue4", alpha = .5) +
  labs(x = "Valeur du véhicule", y = "Proportion") +
  theme_minimal(base_size = 12)

figure_vehicule <- g_type + g_fuel + g_seat + g_brand +
  g_carage + g_power + g_weight + g_value +
  plot_layout(ncol = 2)

figure_vehicule

#ggsave("figure_vehicule.png", figure_vehicule, width = 18, height = 24, units = "cm", dpi = 300, bg = "white")

# 2. Analyse de la fréquence & de l'exposition

## 2.1 Par variable
resume <- function(data, var) {
  data %>%
    group_by(.data[[var]]) %>%
    summarise(exposition = sum(exposure),
              nb_contrats = n(),
              nb_sin_mat = sum(nb_claim_mat),
              nb_sin_corp = sum(nb_claim_bi),
              freq_mat = nb_sin_mat/exposition,
              freq_corp  = nb_sin_corp/exposition)
}

year_summary <- resume(data_desc, "year")
fuel_summary <- resume(data_desc, "fuel")
second_driver_summary <- resume(data_desc, "second_driver")
brand_summary <- resume(data_desc, "brand")
type_summary <- resume(data_desc, "car_type")
use_summary <- resume(data_desc, "use")
region_summary <- resume(data_desc, "region")
province_summary <- resume(data_desc, "province")
years_CF_summary <- resume(data_desc, "years_claim_free_cat")
nb_seats_summary <- resume(data_desc, "nb_seats")
value_summary <- resume(data_desc, "car_value_cat")
seniority_summary <- resume(data_desc, "seniority_cat")

#### Utile pour les graphiques
en_long <- function(tab) {
  tab %>%
    pivot_longer(c(freq_mat, freq_corp), names_to = "garantie",
                 names_prefix = "freq_", values_to = "frequence") %>%
    mutate(garantie = factor(garantie, levels = c("mat", "corp"),
                             labels = c("Matériel", "Corporel")))
}

freq_pf <- tibble(garantie = factor(c("Matériel", "Corporel"), levels = c("Matériel", "Corporel")),
                  frequence = c(portfolio_mat, portfolio_corp))

# Year
ggplot(year_summary, aes(x = factor(year), y = exposition, fill = factor(year))) +
  geom_col(show.legend = FALSE) +
  scale_fill_viridis_d(option = "plasma", begin = 0.1, end = 0.9) +
  labs(x = "year", y = "Exposition (années)",
       title = "Exposition par modalité : year") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggplot(en_long(year_summary), aes(x = factor(year), y = frequence, 
                                  fill = factor(year))) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~garantie, scales = "free_y") +
  scale_fill_viridis_d(option = "plasma", begin = 0.1, end = 0.9) +
  labs(x = "year", y = "Fréquence observée",
       title = "Fréquence observée par modalité : year") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Fuel
ggplot(fuel_summary, aes(x = factor(fuel), y = exposition, fill = factor(fuel))) +
  geom_col(show.legend = FALSE) +
  scale_fill_viridis_d(option = "plasma", begin = 0.1, end = 0.9) +
  labs(x = "fuel", y = "Exposition (années)",
       title = "Exposition par modalité : fuel") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggplot(en_long(fuel_summary), aes(x = factor(fuel), y = frequence, fill = factor(fuel))) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~garantie, scales = "free_y") +
  scale_fill_viridis_d(option = "plasma", begin = 0.1, end = 0.9) +
  labs(x = "fuel", y = "Fréquence observée",
       title = "Fréquence observée par modalité : fuel") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Marques
ggplot(brand_summary, aes(x = reorder(brand, exposition), y = exposition,
                          fill = reorder(brand, exposition))) +
  geom_col(show.legend = FALSE) +
  coord_flip() +
  scale_fill_viridis_d(option = "D", begin = 0.1, end = 0.9) +
  labs(x = NULL, y = "Exposition (années)",
       title = "Exposition par modalité : brand")

ggplot(en_long(brand_summary), aes(x = frequence, y = reorder(brand, frequence),
                                   fill = reorder(brand, frequence))) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~garantie, scales = "free_x") +
  scale_fill_viridis_d(option = "D", begin = 0.1, end = 0.9) +
  labs(x = "Fréquence observée", y = NULL,
       title = "Fréquence observée par marque")

### Fonction qui permet d'aller plus vite ; utiliser pour sélectionner uniquement
analyse_var <- function(var, type = "qualitative", option = "plasma") {
  tab <- resume(data_desc, var)
  
  graph_expo <- ggplot(tab, aes(x = .data[[var]], y = exposition)) +
    labs(x = var, y = "Exposition (années)", title = paste("Exposition :", var))
  
  graph_freq <- ggplot(en_long(tab), aes(x = .data[[var]], y = frequence)) +
    facet_wrap(~garantie, scales = "free_y") +
    labs(x = var, y = "Fréquence observée", title = paste("Fréquence observée :", var))
  
  if (type == "qualitative") {
    print(levels(data_desc[[var]]))
    print(table(data_desc[[var]], useNA = "ifany"))
    
    graph_expo <- graph_expo +
      geom_col(aes(fill = factor(.data[[var]])), width = 0.8, show.legend = FALSE) +
      geom_text(aes(label = round(exposition, 0)), vjust = -0.5, size = 3) +
      scale_fill_viridis_d(option = option, begin = 0.1, end = 0.9) +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    graph_freq <- graph_freq +
      geom_col(aes(fill = factor(.data[[var]])), show.legend = FALSE) +
      scale_fill_viridis_d(option = option, begin = 0.1, end = 0.9) +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
  } else {
    graph_expo <- graph_expo +
      geom_col(aes(fill = .data[[var]]), width = 0.8, show.legend = FALSE) +
      scale_fill_viridis_c(option = option, begin = 0.1, end = 0.9)
    
    graph_freq <- graph_freq +
      geom_point(aes(colour = .data[[var]]), show.legend = FALSE) +
      scale_colour_viridis_c(option = option, begin = 0.1, end = 0.9)
  }
  graph_freq <- graph_freq
  
  print(graph_expo)
  print(graph_freq)
  tab
}

analyse_var("second_driver")
analyse_var("use")
analyse_var("province")
analyse_var("region")
analyse_var("years_claim_free_cat", option = "D")
analyse_var("nb_seats")
analyse_var("seniority_cat")
analyse_var("car_type", option = "D")
analyse_var("car_value_cat")
analyse_var("age_second_cat")

analyse_var("age", type = "quantitative", option = "plasma")
analyse_var("car_age", type = "quantitative", option = "plasma")
analyse_var("seniority", type = "quantitative", option = "plasma")

#### Utile pour les graphiques ; rapport
en_long <- function(tab) {
  tab %>%
    pivot_longer(c(nb_sin_mat, nb_sin_corp, freq_mat, freq_corp),
                 names_to = c(".value", "garantie"),
                 names_pattern = "(nb_sin|freq)_(.*)") %>%
    mutate(garantie = factor(garantie, levels = c("mat", "corp"),
                             labels = c("Matériel", "Corporel")),
           ic_bas = qchisq(0.025, 2 * nb_sin) / 2 / exposition,
           ic_haut = qchisq(0.975, 2 * (nb_sin + 1)) / 2 / exposition)
}

freq_pf <- tibble(garantie = factor(c("Matériel", "Corporel"), levels = c("Matériel", "Corporel")),
                  frequence = c(portfolio_mat, portfolio_corp))

# Variables catégorielles : point = fréquence, barre = IC 95 %,
# ligne grise = fréquence moyenne du portefeuille
graph_freq <- function(var, titre) {
  ggplot(en_long(resume(data_desc, var)), aes(x = factor(.data[[var]]), y = freq)) +
    geom_hline(data = freq_pf, aes(yintercept = frequence), colour = "grey50", linetype = 2) +
    geom_errorbar(aes(ymin = ic_bas, ymax = ic_haut), width = 0.15, colour = "steelblue4") +
    geom_point(colour = "steelblue4", size = 2) +
    facet_wrap(~garantie, scales = "free_y") +
    labs(x = titre, y = "Fréquence observée") +
    theme_minimal(base_size = 12)
}

f_type <- graph_freq("car_type", "Type de véhicule")
f_fuel <- graph_freq("fuel", "Carburant")
f_seat <- graph_freq("nb_seats", "Nombre de sièges")
f_use  <- graph_freq("use", "Usage du véhicule")
f_year <- graph_freq("year", "Année")
f_cf   <- graph_freq("years_claim_free_cat", "Nombre d'années sans sinistre enregistré")
f_age2 <- graph_freq("age_second_cat", "Age du second conducteur") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Age du conducteur principal
age_freq <- en_long(resume(data_desc, "age")) %>%
  filter(exposition >= 50)

f_age <- ggplot(age_freq, aes(x = age, y = freq)) +
  geom_hline(data = freq_pf, aes(yintercept = frequence), colour = "grey50", linetype = 2) +
  geom_errorbar(aes(ymin = ic_bas, ymax = ic_haut), width = 0.5, colour = "steelblue4", alpha = .5) +
  geom_point(colour = "steelblue4", size = 1.5) +
  geom_smooth(aes(weight = exposition), method = "loess", formula = y ~ x, se = FALSE,
              colour = "red", linetype = "dotted") +
  facet_wrap(~garantie, scales = "free_y") +
  labs(x = "Age du conducteur principal", y = "Fréquence observée") +
  theme_minimal(base_size = 12)

# Assemblage
figure_freq_1 <- f_type / f_fuel
figure_freq_2 <- f_seat / f_use
figure_freq_3 <- f_age / f_age2
figure_freq_4 <- f_cf / f_year

figure_freq_1
figure_freq_2
figure_freq_3
figure_freq_4

#ggsave("figure_freq_1.png", figure_freq_1, width = 18, height = 14, units = "cm", dpi = 300, bg = "white")
#ggsave("figure_freq_2.png", figure_freq_2, width = 18, height = 14, units = "cm", dpi = 300, bg = "white")
#ggsave("figure_freq_3.png", figure_freq_3, width = 18, height = 14, units = "cm", dpi = 300, bg = "white")
#ggsave("figure_freq_4.png", figure_freq_4, width = 18, height = 14, units = "cm", dpi = 300, bg = "white")

# 2.2 Au niveau de la carte
provinces_be <- gadm(country = "BEL", level = 2, path = tempdir()) %>% st_as_sf()
provinces_be$NAME_2 # noms des provinces dans GADM

# Les noms GADM sont en partie en néerlandais alors que nous c'est en français,
# on va rattacher chaque code postal à la province GADM la plus proche.
cp_province <- data_desc %>%
  distinct(postcode, longitude, latitude) %>%
  st_as_sf(coords = c("longitude", "latitude"), crs = 4326, remove = FALSE)
cp_province$province_gadm <- provinces_be$NAME_2[st_nearest_feature(cp_province, provinces_be)]
cp_province <- st_drop_geometry(cp_province)

data_desc <- data_desc %>% left_join(cp_province, 
                                     by = c("postcode", "longitude", "latitude"))

# Contrôle : chaque province doit correspondre à une seule province GADM
table(data_desc$province, data_desc$province_gadm)

carte <- provinces_be %>%
  left_join(resume(data_desc, "province_gadm"), by = c("NAME_2" = "province_gadm"))

# Fréquence observée, de vert (faible) à rouge (élevée)
ggplot(carte) +
  geom_sf(aes(fill = freq_mat), colour = "white") +
  scale_fill_gradient(low = "lightblue1", high = "steelblue4", name = "Fréquence\nobservée") +
  theme_void(base_size = 12) +
  ggtitle("Matériel")

ggplot(carte) +
  geom_sf(aes(fill = freq_corp), colour = "white") +
  scale_fill_gradient(low = "lightblue1", high = "steelblue4", name = "Fréquence\nobservée") +
  theme_void(base_size = 12) +
  ggtitle("Corporel")

# Exposition
ggplot(carte) +
  geom_sf(aes(fill = exposition), colour = "white") +
  scale_fill_gradient(low = "#D5EFEC", high = "#00695C", name = "Exposition\n(années)") +
  theme_void(base_size = 12)

# 3. Analyse de la sévérité
sinistres <- data_desc %>%
  pivot_longer(c(nb_claim_mat, nb_claim_bi, cost_claim_mat, cost_claim_bi),
               names_to = c(".value", "garantie"), names_pattern = "(.*)_claim_(.*)") %>%
  filter(nb == 1)

sinistres<- sinistres %>%
  mutate(garantie = factor(garantie, levels = c("mat", "bi"),
                           labels = c("Matériel", "Corporel")))

## 3.1 Distribution des coûts
sinistres %>%
  group_by(garantie) %>%
  summarise(
    nb_sinistres = n(),
    moyenne = mean(cost),
    mediane = median(cost),
    q75 = quantile(cost, 0.75),
    q90 = quantile(cost, 0.90),
    q95 = quantile(cost, 0.95),
    q99 = quantile(cost, 0.99),
    max = max(cost)
  )

### 3.1.1 Dommages matériels
sinistres %>%
  filter(garantie == "Matériel") %>%
  ggplot(aes(x = cost)) +
  geom_histogram(bins = 50, fill = "steelblue", colour = "steelblue4", alpha = .5) +
  scale_x_log10(breaks = c(10, 100, 1000, 10000, 100000),
                labels = scales::label_number(big.mark = " ", accuracy = 1)) +
  labs(x = "Coût du sinistre (échelle log)", y = "Nombre de sinistres",
       title = "Distribution des coûts - dommages matériels") +
  theme_minimal(base_size = 12)

### 3.1.2 Dommages corporels
sinistres %>%
  filter(garantie == "Corporel") %>%
  ggplot(aes(x = cost)) +
  geom_histogram(bins = 25, fill = "steelblue", colour = "steelblue4", alpha = .5) +
  scale_x_log10(breaks = c(10, 100, 1000, 10000, 100000),
                labels = scales::label_number(big.mark = " ", accuracy = 1)) +
  labs(x = "Coût du sinistre (échelle log)", y = "Nombre de sinistres", 
       title = "Distribution des coûts - dommages corporels") +
  theme_minimal()

## 3.2 Gros sinistres
# Quelle part de la charge totale (somme de tous les coûts) vient des plus gros sinistres ?
sinistres %>%
  group_by(garantie) %>%
  summarise(
    seuil_q95 = quantile(cost, 0.95),
    part_charge_top5 = sum(cost[cost >= seuil_q95]) / sum(cost),
    seuil_q99 = quantile(cost, 0.99),
    part_charge_top1 = sum(cost[cost >= seuil_q99]) / sum(cost)
  )

# Les 10 plus gros sinistres de chaque garantie
sinistres %>%
  group_by(garantie) %>%
  slice_max(cost, n = 10) %>%
  select(garantie, cost) # plafonnement des coûts?

## 3.3 Coût moyen par modalité
# Le nombre de sinistres est écrit au-dessus de chaque point.
# Points gris = moins de 30 sinistres : coût moyen peu fiable, à ne pas interpréter.

sev_var <- function(var) {
  tab <- sinistres %>%
    group_by(garantie, modalite = factor(.data[[var]])) %>%
    summarise(nb_sinistres = n(), cost_moyen = mean(cost), 
              cost_median = median(cost), .groups = "drop_last") %>%
    mutate(cost_moyen_global = weighted.mean(cost_moyen, nb_sinistres), 
           credible = nb_sinistres >= 30) %>%
    ungroup()
  
  graph <- ggplot(tab, aes(x = modalite, y = cost_moyen)) +
    geom_hline(aes(yintercept = cost_moyen_global), colour = "red", linetype = 2) +
    geom_point(aes(colour = credible), size = 2) +
    geom_text(aes(label = nb_sinistres), vjust = -1, size = 3) +
    scale_colour_manual(values = c("TRUE" = "black", "FALSE" = "grey70")) +
    facet_wrap(~garantie, scales = "free_y") +
    labs(x = var, y = "Coût moyen", colour = "30 sinistres ou plus", title = paste("Coût moyen par modalité :", var)) +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
  
  print(graph)
  tab
}

sev_var("year")
sev_var("car_type")
sev_var("fuel")
sev_var("second_driver")
sev_var("brand")
sev_var("use")
sev_var("region")
sev_var("province")
sev_var("age_second_cat")
sev_var("car_value_cat")

## 3.4 Sévérité par année
sinistres %>%
  group_by(garantie) %>%
  group_by(garantie, year) %>%
  summarise(
    nb_sinistres = n(),
    moyenne = mean(cost),
    mediane = median(cost),
    q75 = quantile(cost, 0.75),
    q90 = quantile(cost, 0.90),
    max = max(cost),
    .groups = "drop_last"
  ) %>%
  arrange(year, .by_group = TRUE) %>%
  ungroup() %>%
  print(width = Inf)

### Distribution des coûts selon l'année
ggplot(sinistres, aes(x = cost, colour = factor(year))) +
  geom_density(linewidth = 0.8) +
  scale_x_log10() +
  scale_colour_viridis_d(option = "plasma", begin = 0.1, end = 0.85) +
  facet_wrap(~garantie, scales = "free") +
  labs(x = "Coût du sinistre (échelle log)", y = "Densité", colour = "Année",
       title = "Distribution des coûts par année") +
  theme_minimal()

# 4. Lien entre variables explicatives
## 4.1 Variables continues : corrélation de Spearman
data_quant <- data_desc %>%
  select(car_age, power, car_value, weight, seniority, age, age_second,
         longitude, latitude, veh_seats)

cor_matrix <- cor(data_quant, method = "spearman", use = "pairwise.complete.obs")
cor_matrix

ggcorrplot(cor_matrix, hc.order = TRUE, type = "lower", lab = TRUE, lab_size = 3,
           colors = c("#E08E45", "white", "steelblue"),
           outline.color = "white", legend.title = "Spearman")

## 4.2 Variables qualitatives : V de Cramér

vars_cat <- c("second_driver", "fuel", "brand", "car_type", "use", "region",
              "age_second_cat", "nb_seats","car_value_cat","seniority_cat")

cramer <- PairApply(as.data.frame(data_desc[vars_cat]), CramerV, symmetric = TRUE)

ggcorrplot(cramer, type = "lower", lab = TRUE, lab_size = 3, outline.color = "white") +
  scale_fill_gradient(low = "white", high = "steelblue", limits = c(0, 1),
                      name = "V de Cramér")
