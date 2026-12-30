# ==============================================================================
# PROJET : ACTU-F506 Projet - Assurance non vie II
# Auteurs : Tang Estée - Bahassou Basma
# Date   : 2026
# Source : P&V
# ==============================================================================

rm(list = ls())

# Packages
library(tidyverse)
library(openxlsx)
library(skimr)
library(visdat)
library(mice)
library(caret)
library(beepr)

# Ouverture de la database
df <- read.csv("Database.csv", sep = ",", na.strings = c("", "NA"),
  check.names = FALSE)

glimpse(df)

# Extraction du train/test set
train_raw <- filter(df, purpose == "train")
test_raw <- filter(df, purpose == "game")

###############################################################################
# Exploration de train_raw
glimpse(train_raw)

# Regarder les valeurs manquantes
na_count <- sapply(train_raw, function(y) sum(length(which(is.na(y)))))
na_count <- data.frame(na_count)

## Lignes avec > 60 % de valeurs manquantes :
missing_percentage <- rowSums(is.na(train_raw)) / ncol(train_raw)
sum(missing_percentage > 0.6) # Il y'en a pas : super

## Structure des NA sur un échantillon de 10 000
set.seed(42)
vis_miss(train_raw[sample(nrow(train_raw), size = 10000), ], cluster = TRUE)

# Analyse en détails des valeurs manquantes selon les variables
# 1. Exploration des NA de veh_year_claim_free

## Même proportion dans le train et le test ?
mean(is.na(train_raw$veh_years_claim_free))
mean(is.na(test_raw$veh_years_claim_free)) # oui

## NA par année
train_raw %>%
  group_by(admi_risk_year) %>%
  summarise(n = n(), prop_na = mean(is.na(veh_years_claim_free)))

# 2. Conducteur additionnel
## Cohérence entre le flag et l'âge du conducteur secondaire
train_raw %>% count(driv_y_add_flg, age_y_na = is.na(driv_y_age))

# Nettoyage de base (propre au test_raw & train_raw)

# Conducteur additionnel : 0, 1 ou unknown
train_raw <- train_raw %>%
  mutate(driv_y_add_flg = factor(replace_na(as.character(driv_y_add_flg), "Unknown"),
                                 levels = c("0", "1", "Unknown")))
test_raw <- test_raw %>%
  mutate(driv_y_add_flg = factor(replace_na(as.character(driv_y_add_flg), "Unknown"),
                                 levels = c("0", "1", "Unknown")))

# Catégoriser certaines variables
# 1. Age du conducteur secondaire
summary(train_raw$driv_y_age)

Age_Summary <- train_raw %>%
  group_by(driv_y_age) %>%
  summarise(
    totalExposure = sum(admi_risk_exposure),
    Number.Observations = n())

Age_Summary

ggplot(Age_Summary, aes(x = driv_y_age,y = totalExposure)) +
  geom_bar(stat='identity') + ylab("Exposure in years") +
  theme_minimal(base_size = 12)

ggplot(train_raw, aes(x = driv_y_age)) +
  geom_histogram(binwidth = 1, fill = "darkgreen", colour = "white") +
  labs(title = "Distribution de l'âge des conducteurs secondaires",
       x = "Âge", y = "Nombre de contrats") +
  theme_minimal(base_size = 12)
## Beaucoup de jeunes dans les conducteurs secondaires

age_breaks <- quantile(train_raw$driv_y_age, probs = seq(0, 1, by = 0.2), na.rm = TRUE)
table(cut(train_raw$driv_y_age, breaks = age_breaks, include.lowest = TRUE))

age2_breaks <- c(-Inf, 22, 26, 33, 47, Inf)
age2_labels <- c("<=22", "23-26", "27-33", "34-47", "48+")

cat_driv_y_age <- function(df) {
  age_cat <- as.character(cut(df$driv_y_age, breaks = age2_breaks, labels = age2_labels))
  age_cat <- case_when(
    is.na(df$driv_y_add_flg) | df$driv_y_add_flg == "Unknown" ~ "Unknown",
    df$driv_y_add_flg == 0 ~ "No 2nd driver",
    TRUE ~ age_cat)
  # "No 2nd driver" comme modalité de de référence
  factor(age_cat, levels = c("No 2nd driver", age2_labels, "Unknown"))
}

train_raw$driv_y_age_cat <- cat_driv_y_age(train_raw)
test_raw$driv_y_age_cat  <- cat_driv_y_age(test_raw)
 
## Vérification
table(train_raw$driv_y_add_flg, train_raw$driv_y_age_cat, useNA = "ifany")
table(test_raw$driv_y_add_flg, test_raw$driv_y_age_cat,  useNA = "ifany")

# 2. Nombre d'années sans sinistres
summary(train_raw$veh_years_claim_free)

Years_CF_Summary <- train_raw %>%
  group_by(veh_years_claim_free) %>%
  summarise(
    totalExposure = sum(admi_risk_exposure),
    Number.Observations = n())
Years_CF_Summary

ggplot(Years_CF_Summary, aes(x = veh_years_claim_free,y = totalExposure)) +
  geom_bar(stat='identity') + ylab("Exposure in years") +
  theme_minimal(base_size = 12)

ggplot(train_raw, aes(x = veh_years_claim_free)) +
  geom_histogram(binwidth = 1, fill = "darkorange", colour = "white") +
  labs(title = "Distribution du nombres d'années sans sinistres",
       x = "Nombre d'années", y = "Nombre de contrats") +
  theme_minimal(base_size = 12)

train_raw <- train_raw %>%
  mutate(veh_years_CF_cat = case_when(
    is.na(veh_years_claim_free) ~ "Unknown",
    veh_years_claim_free <= 10 ~ "0-10",
    TRUE ~ "11+"),
    veh_years_CF_cat = factor(veh_years_CF_cat, 
                              levels = c("0-10", "11+", "Unknown")))

test_raw <- test_raw %>%
  mutate(veh_years_CF_cat = case_when(
    is.na(veh_years_claim_free) ~ "Unknown",
    veh_years_claim_free <= 10 ~ "0-10",
    TRUE ~ "11+"),
    veh_years_CF_cat = factor(veh_years_CF_cat, 
                              levels = c("0-10", "11+", "Unknown")))
# 3. Nombre de sièges
train_raw %>% count(veh_seats)

sum(train_raw$veh_seats < 5)
sum(train_raw$veh_seats > 5)

Nb_Seats_Summary <- train_raw %>%
  group_by(veh_seats) %>%
  summarise(
    totalExposure = sum(admi_risk_exposure),
    Number.Observations = n())
Nb_Seats_Summary

train_raw <- train_raw %>%
  mutate(veh_seats_cat = factor(case_when(veh_seats < 5 ~ "<5",
                                          veh_seats == 5 ~ "5",
                                          TRUE ~ ">5"),
                                levels = c("5","<5",">5")))

test_raw <- test_raw %>%
  mutate(veh_seats_cat = factor(case_when(veh_seats < 5 ~ "<5",
                                          veh_seats == 5 ~ "5",
                                          TRUE ~ ">5"),
                                levels = c("5","<5",">5")))

# 4. Puissance du véhicule
summary(train_raw$veh_power)

ggplot(train_raw, aes(x = veh_power)) +
  geom_histogram(binwidth = 30, fill = "lightblue", colour = "white") +
  labs(title = "Distribution de la puissance des véhicules",
       x = "kg", y = "Fréquence") +
  theme_minimal(base_size = 12)

sum(train_raw$veh_power < 20)

# 5. Poids du véhicule
summary(train_raw$veh_weight) 
train_raw %>% count(veh_weight) # suspect

sum(train_raw$veh_weight < 400) # très léger
sum(train_raw$veh_weight > 7500) # très lourd

train_raw %>% filter(veh_weight > 3500) %>% count(veh_type)
train_raw %>% filter(veh_weight < 400) %>% count(veh_type)
train_raw %>% filter(veh_weight > 7500) %>% count(veh_type)

train_raw %>% filter(veh_weight < 400 | veh_weight > 7500) %>% 
  count(veh_weight, sort = TRUE)
test_raw %>% filter(veh_weight < 400 | veh_weight > 7500) %>% 
  count(veh_weight, sort = TRUE)

# Imputation via le package 'MICE' du poids et de la puissance

## Seuils
min_poids <- 400
max_poids_quadricycle <- 600
max_power_quadricycle  <- 20
max_poids <- 7500 # au-delà : camion (permis C)
min_power <- 30
max_power <- 500 # limite même si pas observé

## Mise à NA des valeurs aberrantes
train_clean <- train_raw %>%
  filter(veh_weight <= max_poids) %>%
  mutate(veh_weight_og = veh_weight,
         veh_power_og  = veh_power,
         poids_ko = veh_power <= 0 |
           veh_weight < min_poids |
           veh_weight > max_poids |
           (veh_weight <= max_poids_quadricycle &
              veh_power > max_power_quadricycle),
         power_ko = veh_power <= 0 |
           veh_power > max_power |
           (veh_power < min_power & veh_weight > max_poids_quadricycle),
         veh_weight = ifelse(poids_ko, NA, veh_weight),
         veh_power  = ifelse(power_ko, NA, veh_power),
         weight_imputed = as.integer(poids_ko),
         power_imputed  = as.integer(power_ko)) %>%
  select(-poids_ko, -power_ko)

test_clean <- test_raw %>%
  mutate(veh_weight_og = veh_weight,
         veh_power_og  = veh_power,
         poids_ko = veh_power <= 0 |
           veh_weight < min_poids |
           veh_weight > max_poids|
           (veh_weight <= max_poids_quadricycle&
              veh_power > max_power_quadricycle),
         power_ko = veh_power <= 0 |
           veh_power > max_power |
           (veh_power < min_power & veh_weight > max_poids_quadricycle),
         veh_weight = ifelse(poids_ko, NA, veh_weight),
         veh_power  = ifelse(power_ko, NA, veh_power),
         weight_imputed = as.integer(poids_ko),
         power_imputed  = as.integer(power_ko)) %>%
  select(-poids_ko, -power_ko)

## Imputation MICE
vars <- c("veh_weight", "veh_power", "veh_type", "veh_make", "veh_seats",
          "veh_value", "veh_age", "veh_fuel")

df_train <- train_clean[vars] %>% mutate(across(where(is.character), as.factor))
df_test <- test_clean[vars]  %>% mutate(across(where(is.character), as.factor))

imputed_train <- mice(df_train, m = 5, method = "rf", ntree = 10, maxit = 5,
                      seed = 42, printFlag = FALSE)
beep(sound = 3, expr = NULL)

imputed_test <- mice.mids(imputed_train, newdata = df_test, ntree = 10, maxit = 5,
                           printFlag = FALSE)
beep(sound = 3, expr = NULL)

# Imputation finale = médiane des 5 tirages
med_train <- complete(imputed_train, "long") %>%
  group_by(.id) %>%
  summarise(veh_weight = median(veh_weight), veh_power = median(veh_power))

med_test <- complete(imputed_test, "long") %>%
  group_by(.id) %>%
  summarise(veh_weight = median(veh_weight), veh_power = median(veh_power))

train_clean$veh_weight <- med_train$veh_weight
train_clean$veh_power <- med_train$veh_power
test_clean$veh_weight <- med_test$veh_weight
test_clean$veh_power <- med_test$veh_power

## Check
colSums(train_clean[c("weight_imputed", "power_imputed")])
colSums(test_clean[c("weight_imputed", "power_imputed")])

train_clean %>% filter(weight_imputed == 1) %>%
  count(veh_type, veh_weight_og, veh_weight)

train_clean %>% filter(power_imputed == 1) %>%
  count(veh_type, veh_power_og, veh_power, veh_weight)

train_clean %>% filter(power_imputed == 1, veh_power_og == 0) %>%
  select(veh_make, veh_type, veh_fuel, veh_value, veh_age, veh_seats,
         veh_weight, veh_power)

controle <- bind_rows(train = train_clean, test = test_clean, .id = "base") %>%
  as_tibble() %>%
  mutate(categorie = ifelse(weight_imputed == 0 & veh_weight_og <= max_poids_quadricycle,
                            "quadricycle", as.character(veh_type)),
         motif_poids = case_when(
           weight_imputed == 0 ~ NA_character_,
           veh_weight_og == 0 ~ "poids = 0",
           veh_weight_og < min_poids ~ "poids < 400 kg",
           veh_weight_og > max_poids ~ "poids > 7 500 kg",
           veh_power_og <= 0 ~ "puissance = 0",
           TRUE ~ "400-600 kg non quadricycle"),
         motif_puiss = case_when(
           power_imputed == 0 ~ NA_character_,
           veh_power_og <= 0 ~ "puissance = 0",
           veh_power_og > max_power ~ "puissance > 500 kW",
           TRUE ~ "puissance < 30 kW et poids > 600 kg"))

controle %>%
  group_by(base) %>%
  summarise(n_lignes = n(),
            poids_imputes = sum(weight_imputed),
            puissances_imputees = sum(power_imputed),
            les_deux = sum(weight_imputed == 1 & power_imputed == 1),
            quadricycles_conserves = sum(categorie == "quadricycle"))

## Nombre de valeurs mises à NA (puis imputées) par motif
controle %>% filter(weight_imputed == 1) %>% count(base, categorie, motif_poids)
controle %>% filter(power_imputed == 1) %>% count(base, categorie, motif_puiss)

## Détail des véhicules imputés
controle %>%
  filter(weight_imputed == 1 | power_imputed == 1) %>%
  transmute(base, categorie, motif = coalesce(motif_poids, motif_puiss),
            veh_make, veh_fuel, veh_seats, veh_value, veh_age,
            poids_avant = veh_weight_og, poids_apres = veh_weight,
            puiss_avant = veh_power_og,  puiss_apres = veh_power,
            kg_kw_apres = round(veh_weight / veh_power, 1)) %>%
  arrange(base, categorie, motif) %>%
  print(n = Inf, width = Inf)

# Préparation des données pour l'analyse descriptive ---------------------------
data_desc <- train_clean

# Catégoriser certaines variables
# 1. Valeur du véhicule
summary(data_desc$veh_value)

ggplot(data_desc, aes(x = veh_value)) +
  geom_histogram(binwidth = 10000, fill = "pink", colour = "white") +
  labs(title = "Distribution de la valeur des véhicules",
       x = "Valeur (€)", y = "Fréquence") +
  theme_minimal(base_size = 12)

value_breaks <- quantile(data_desc$veh_value, probs = seq(from = 0, to = 1, by = 0.2),
                         na.rm = TRUE)
value_labels <- c("<=15k", "15k-19k", "19k-25k", "25k-35k", ">35k")

data_desc$veh_value_cat <- cut(data_desc$veh_value, breaks = value_breaks,
                           labels = value_labels, include.lowest = TRUE)

table(data_desc$veh_value_cat)

# 2. Séniorité du contrat
summary(data_desc$cont_seniority)

ggplot(data_desc, aes(x = cont_seniority)) +
  geom_histogram(binwidth = 1, fill = "red", colour = "white") +
  labs(title = "Histogramme",
       x = "Nombre d'années", y = "Fréquence") +
  theme_minimal(base_size = 12)

data_desc$seniority_cat <- cut(data_desc$cont_seniority,
                        breaks = c(-Inf, 0, 1, 2, 4, 7, 12, Inf),
                        labels = c("0", "1", "2", "3-4", "5-7", "8-12", "13+"))

table(data_desc$seniority_cat)

# Préparation des données pour les modèles -------------------------------------
target_cols <- c("claim_nb_tpl_bi", "claim_nb_tpl_md",
                 "claim_amt_cut_tpl_bi", "claim_amt_cut_tpl_md")

train_data <- train_clean
test_evaluation <- test_clean %>% select(-any_of(target_cols))

# Contrôle check
nrow(test_evaluation) == nrow(test_raw) # on a perdu aucune ligne pour le game set

# Mêmes variables explicatives dans les deux bases
setdiff(setdiff(names(train_data), target_cols), names(test_evaluation))

# FIN DU NETTOYAGE DES DONNEES : ENFIN !!! #####################################

# Enlever les variables inutiles
vars_inutile <- c("purpose")

prep <- function(d, drop = vars_inutile, keep = NULL) {
  d <- d %>%
    select(-any_of(setdiff(drop, keep)))
}

data_desc <- prep(data_desc)
train_data <- prep(train_data)
test_evaluation <- prep(test_evaluation)

# Renommer les variables pour l'analyse descriptive
names_desc <- c(
  exposure = "admi_risk_exposure",
  year = "admi_risk_year",
  years_claim_free = "veh_years_claim_free",
  years_claim_free_cat = "veh_years_CF_cat",
  nb_claim_mat = "claim_nb_tpl_md",
  nb_claim_bi = "claim_nb_tpl_bi",
  cost_claim_mat = "claim_amt_cut_tpl_md",
  cost_claim_bi = "claim_amt_cut_tpl_bi",
  car_age = "veh_age",
  power = "veh_power",
  car_value = "veh_value",
  car_value_cat = "veh_value_cat",
  weight = "veh_weight",
  seniority = "cont_seniority",
  age = "driv_m_age",
  age_second = "driv_y_age",
  age_second_cat = "driv_y_age_cat",
  second_driver = "driv_y_add_flg",
  fuel = "veh_fuel",
  brand = "veh_make",
  nb_seats = "veh_seats_cat",
  use = "veh_use",
  car_type = "veh_type",
  postcode = "geo_postcode_2digits",
  longitude = "geo_postcode_lng",
  latitude = "geo_postcode_lat",
  region = "geo_region_fr",
  province = "geo_province_fr",
  city = "geo_munty_fr"
)

data_desc <- rename(data_desc, any_of(names_desc))

# Train/validation set split

train_data_split <- train_data %>%
  mutate(
    id = row_number(),
    strate = factor(paste0("mat", claim_nb_tpl_md, "_corp", claim_nb_tpl_bi))
  )

table(train_data_split$strate) # effectif de chaque strate

## Tirage stratifié : 80 % de chaque strate en training
set.seed(42)
indices_training <- createDataPartition(train_data_split$strate, p = 0.8, 
                                        list = FALSE)

train_data_split <- train_data_split %>%
  mutate(purpose = if_else(id %in% indices_training, "training", "validation")) %>%
  select(-strate)

## Contrôles : les deux bases doivent se ressembler
prop.table(table(train_data_split$purpose)) # environ 0.8 / 0.2

train_data_split %>%
  group_by(purpose) %>%
  summarise(
    nb_contrats = n(),
    exposition = sum(admi_risk_exposure),
    nb_sin_mat = sum(claim_nb_tpl_md),
    nb_sin_corp = sum(claim_nb_tpl_bi),
    nb_les_deux = sum(claim_nb_tpl_md == 1 & claim_nb_tpl_bi == 1),
    freq_mat = nb_sin_mat / exposition,
    freq_corp = nb_sin_corp / exposition
  ) %>%
  print(width = Inf)

## Répartition des années dans chaque base (proportions par colonne)
round(prop.table(table(train_data_split$admi_risk_year, train_data_split$purpose), 
                 margin = 2), 3)

# Double check si toutes les variables sont ok
glimpse(data_desc)
glimpse(train_data)
glimpse(train_data_split)
glimpse(test_evaluation)

write.csv(data_desc, "data_desc.csv", row.names = FALSE)
write.csv(train_data, "train_data.csv", row.names = FALSE)
write.csv(train_data_split, "train_data_split.csv", row.names = FALSE)
write.csv(test_evaluation, "test_evaluation.csv", row.names = FALSE)
