
# Script à lancer au moment de l'initialisation de l'application

##########  PACKAGES  ##########

library(dplyr) # Tidyverse : traitement des données
library(readxl) # Tidyverse : importation de fichier Excel
library(ggplot2) # Tidyverse : graphiques
library(tidyr)
library(janitor)
library(ggplot2) # Tidyverse : graphiques
library(forcats) # Tidyverse : facteurs
library(lubridate) # Tidyverse : dates
library(plotly) # Graphiques interactifs
library(shiny) 
library(shinydashboard)
library(bslib)
library(leaflet) # pour carte interactive
library(RColorBrewer)



##########  IMPORTATION  ##########

# Importation du fichier csv des données
data_ponant <- read_excel("Data/Data_Ponant.xlsx") %>% 
  # Harmoniser les noms des colonnes (remplace les espaces par _, enlève les accents, met tout en minuscules)
  clean_names()



##########  TRAITEMENTS PREPARATOIRES  ##########

## Corrections
data_ponant <- data_ponant %>%
  # On ne conserve pas la dernière ligne qui contient des données ne correspondant pas aux îles Ponant  
  filter(!grepl("Adil56", prix_median_du_bati_au_m2_2023)) %>%
  # Transformation de la colonne de caractères en numérique
  mutate(prix_median_du_bati_au_m2_2023 = as.numeric(prix_median_du_bati_au_m2_2023)) %>%
  # Renommer les colonnes car erreur au niveau du "résidence"
  rename(taux_residences_secondaires_2019 = taux_de_residendes_secondaires_2019) %>% 
  rename(taux_residences_secondaires_2013 = taux_de_residendes_secondaires_2013) %>% 
  rename(taux_residences_secondaires_2008 = taux_de_residendes_secondaires_2008) %>% 
  rename(taux_residences_secondaires_1999 = taux_de_residendes_secondaires_1999) %>% 
  # Associer la bonne ile aux communes de Belle-Ile
  mutate(ile = ifelse(nom_commune %in% c("Locmaria", "Le Palais", "Sauzon", "Bangor"), "Belle-île", ile)) %>% 
  # Exclure les communes spécifiques de Belle-île (pour ne garder que le total Belle-île) 
  filter(!(ile == "Belle-île" & nom_commune != "Total Belle-île"))


## Transformation en format "long"
df_ponant_long <- data_ponant %>%
  pivot_longer(
    cols = -c(ile, nom_commune),   # colonnes ile et nom_commune fixes
    names_to = c("categorie", "annee"),  # Séparation en deux colonnes
    names_pattern = "(.*)_(\\d{4})$",   # après le dernier _, il y a l’année
    values_to = "valeur"
  ) %>%
  mutate(annee = as.integer(annee))


# Dictionnaire contenant le nom "lisible" (pour l'affichage) des indicateurs
noms_indicateurs <- c(
  "nb_dhabitants" = "Nombre d'habitants", 
  "taux_residences_secondaires" = "Taux de résidences secondaires", 
  "prix_median_du_bati_au_m2" = "Prix au m² (en €)")

# Dictionnaire contenant le nom "lisible" (pour l'affichage) du nom des colonnes
noms_colonnes <- c(
  "ile" = "Ile", 
  "annee" = "Année")

# Data frame contenant le nom des îles et leurs coordonnées issues de Wikipédia
iles_ponant <- data.frame(
  # Nom des îles
  ile = c("Île d'Aix", "Île de Batz", "Île de Bréhat", "Île de Sein", "Île de Molène", "Île d'Ouessant", "Île de Groix", "Île de Hoëdic","Île de Houat","Île aux Moines","Île d'Arz", "Île d'Yeu", "Belle-île-en-Mer"),
  # Coordonnées en DMS (degrés, minutes, secondes) issues de Wikipédia
  lat_deg = c(46, 48, 48, 48, 48, 48, 47, 47, 47, 47, 47, 46, 47),
  lat_min = c(0, 44, 50, 2, 23, 28, 38, 20, 23, 35, 35, 43, 19),
  lat_sec = c(46, 43, 49, 12, 50, 0, 0, 25, 25, 51, 27, 30, 55),
  long_deg = c(1, 4, 2, 4, 4, 5, 3, 2, 2, 2, 2, 2, 3),
  long_min = c(10, 0, 59, 50, 57, 6, 28, 52, 57, 50, 48, 20, 10),
  long_sec = c(21, 35, 55, 65, 20, 0, 0, 40, 22, 36, 5, 50, 1),
  # Région et département
  region = c("Nouvelle-Aquitaine", "Bretagne", "Bretagne", "Bretagne", "Bretagne", "Bretagne", "Bretagne", "Bretagne", "Bretagne", "Bretagne", "Bretagne", "Pays de la Loire", "Bretagne"),
  departement = c("Charente-Maritime (17)", "Finistère (29)", "Côtes d'Armor (22)", "Finistère (29)", "Finistère (29)", "Finistère (29)", "Morbihan (56)", "Morbihan (56)", "Morbihan (56)", "Morbihan (56)", "Morbihan (56)", "Vendée (85)", "Morbihan (56)")
)

# Ajout de colonnes contenant les coordonnées en degré décimaux
iles_ponant <- iles_ponant %>%
  mutate(
    # Les latitudes des îles sont toutes Nord donc positive
    lat = lat_deg + lat_min/60 + lat_sec/3600,
    # Les longitudes des îles sont toutes Ouest donc négatives
    long = -(long_deg + long_min/60 + long_sec/3600)
  )


