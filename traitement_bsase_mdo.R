library(ggplot2)
library(DT)
library(jsonlite)
library(shiny)
library(plotly)
library(readxl)
library(shiny)
library(DT)
library(tidyverse) 
library(patchwork)
library(sf)
library(rnaturalearth)
library(rnaturalearthdata)
library(terra)
library(maps)
library(shinythemes)

# Charger toutes les feuilles
file_path <- "C:/Users/hp/Projet Visualisation/BASE_MDO.xlsx"

sheets <- excel_sheets(file_path)

# Lire les feuilles et afficher les types de colonnes
data_list <- lapply(sheets, function(sheet) {
  data <- read_excel(file_path, sheet = sheet)
  glimpse(data)  # Vérifie les types de colonnes
})

#Uniformiser les types de colonnes
data_list <- lapply(data_list, function(data) {
  data <- data %>%
    mutate(
      across(
        .cols = starts_with("Létalité"),
        .fns = as.numeric  # Convertir en numérique
      )
    )
  return(data)
})

####base complete
data_combined <- bind_rows(data_list)

#harmoniser les noms
data_list <- lapply(data_list, function(data) {
  names(data) <- make.names(names(data), unique = TRUE)
  return(data)
})


#### aperçu de la base 
glimpse(data_combined)
summary(data_combined)


# Nettoyage des données (exemple pour renommer les colonnes)
data_rename  <-  rename_with(data_combined, tolower)

#########
data_clean <- data_rename %>%
  rename(region = `régions`,
         district = `districts`,
         population = `population 2024`,
         completude = `complétude`,
         promptitude = `promptitude`,
         roueole_cas = `rougeole cim-10-b05 cas`,
         rougeole_deces = `rougeole cim-10-b05 deces`,
         meningite_cas = `méningite cim-10-a39 cas`,
         meningite_deces = `méningite cim-10-a39 deces`,
         diphterie_cas = `diphtérie cim-10-a36 cas`,
         diphterie_deces = `diphtérie cim-10-a36 décès`,
         tetanos_neo_cas = `tétanos néonatal cim-10-a33 cas`,
         tetanos_neo_deces = `tétanos néonatal cim-10-a33 décès`,
         tetanos_autres_cas = `autres tétanos cas`,
         tetanos_autres_deces = `autres tétanos décès`,
         paralyse_cas = `paralysie flasque aigue(pfa) cim-10-a80 cas`,
         paralyse_deces = `paralysie flasque aigue(pfa) cim-10-a80 deces`,
         coqueluche_cas = `coqueluche cim-10-a37 cas`,
         coqueluche_deces = `coqueluche cim-10-a37 décès`,
         cholera_cas = `choléra cim-10-a00 cas`,
         cholera_deces = `choléra cim-10-a00 décès`,
         fievre_cas = `fièvre jaune cim-10-a95 cas`,
         fievre_deces = `fièvre jaune cim-10-a95 décès`,
         palu_suspect_cas = `paludisme suspect cas`,
         palu_suspect_deces = `paludisme suspect deces`,
         palu_confirme_cas = `paludisme confirmé cim-10-b50.9 cas`,
         palu_confirme_deces = `paludisme confirmé cim-10-b50.9 deces`,
         palu_FE_cas =  `paludisme chez la femme enceinte cim-10-b53 cas`,
         palu_FE_deces = `paludisme chez la femme enceinte cim-10-b53 deces`,
         diarrhee_cas = `diarrhées sanguinolentes (shigellose) cim-10-a03 cas`,
         diarrhee_deces = `diarrhées sanguinolentes (shigellose) cim-10-a03 deces`,
         ver_guinee_cas = `ver de guinée (rumeur) cas`,
         ver_guinee_deces = `ver de guinee (rumeur) deces`,
         grippes_cas = `grippes cim-10-j11 cas`,
         grippes_deces = `grippes cim-10-j11 deces`,
         covid_cas = `mers cov (corona virus) cim-10-b34.2 cas`,
         covid_deces = `mers cov (corona virus) cim-10-b34.2 deces`,
         ebola_cas = `maladies à virus ebola cim-10-a98.4 cas`,
         ebola_deces = `maladies à virus ebola cim-10-a98.4 deces`,
         rage_cas = `rage cim-10-a82 cas`,
         rage_deces = `rage cim-10-a82 décès`,
         fievre_rift_cas = `fièvre de la vallée de rift cas`,
         fievre_rift_deces = `fièvre de la vallée de rift deces`,
         dengue_cas = `dengue cas`,
         dengue_deces = `dengue deces`,
         hepatite_cas = `hepatite virale e cas`,
         hepatite_deces = `hepatite virale e deces`
  )

data_clean <- data_clean %>%
  rename(
    taux_attaque_roueole = `taux d'attaque...9`,
    letalite_roueole = `létalité...10`, 
    taux_attaque_meningite = `taux d'attaque...13`,
    letalite_meningite = `létalité...14`,
    taux_attaque_diphterie = `taux d'attaque...17`,
    letalite_diphterie = `létalité...18`,
    taux_attaque_tetanos = `taux d'attaque...21`,
    letalite_tetanos = `létalité...22`,
    taux_attaque_autre_tetanos = `taux d'attaque...25`,
    letalite_autre_tetanos = `létalité...26`,
    taux_attaque_paralyse = `taux d'attaque...29`,
    letalite_paralyse = `létalité...30`,
    taux_attaque_coqueluche = `taux d'attaque...33`,
    letalite_coqueluche = `létalité...34`,
    taux_attaque_cholera = `taux d'attaque...37`,
    letalite_cholera = `létalité...38`,
    taux_attaque_fievre = `taux d'attaque...41`,
    letalite_fievre = `létalité...42`,
    taux_attaque_palu_suspect = `taux d'attaque...45`,
    letalite_palu_suspect = `létalité...46`,
    taux_attaque_palu_confirme = `taux d'attaque...49`,
    letalite_palu_confirme = `létalité...50`,
    taux_attaque_palu_EF = `taux d'attaque...53`,
    letalite_ver_palu_EF = `létalité...54`,
    taux_attaque_diarrhee = `taux d'attaque...57`,
    letalite_diarrehee = `létalité...58`,
    taux_attaque_ver_guinee = `taux d'attaque...61`,
    letalite_guinee = `létalité...62`,
    taux_attaque_grippes = `taux d'attaque...65`,
    letalite_grippes = `létalité...66`,
    taux_attaque_covid = `taux d'attaque...69`,
    letalite_covid = `létalité...70`,
    taux_attaque_ebola = `taux d'attaque...73`,
    letalite_ebola = `létalité...74`,
    taux_attaque_rage = `taux d'attaque...77`,
    letalite_rage = `létalité...78`,
    taux_attaque_fievre_rift = `taux d'attaque...81`,
    letalite_fievre_rift = `létalité...82`,
    taux_attaque_dengue = `taux d'attaque...85`,
    letalite_dengue = `létalité...86`,
    taux_attaque_hepatite =  `taux d'attaque...89`,
    letalite_hepatite = `létalité...90`,
    
    
  )

#pour supprimer les totaux
df <- filter(data_clean, region != "is.na")


######### replacer les valeurs manquantes par 0
df[is.na(df)] <- 0

####modification des periodes
df <- 
  df |> 
  mutate(periode = periodname)

df$periode <- recode(df$periode,
                     "W1 2024" = 1,
                     "W2 2024" = 2,
                     "W3 2024" = 3,
                     "W4 2024" = 4,
                     "W5 2024" = 5,
                     "W6 2024" = 6,
                     "W7 2024" = 7,
                     "W8 2024" = 8,
                     "W9 2024"= 9,
                     "W10 2024" = 10,
                     "W11 2024" = 11,
                     "W12 2024" = 12,
                     "W13 2024" = 13,
                     "W14 2024" = 14,
                     "W15 2024" = 15, 
                     "W16 2024" = 16,
                     "W17 2024" = 17,
                     "W18 2024" = 18,
                     "W19 2024" = 19,
                     "W20 2024" = 20,
                     "W21 2024" = 21,
                     "W22 2024" = 22,
                     "W23 2024" = 23,
                     "W24 2024" = 24,
                     
)
df <- 
  df |> 
  mutate(date = periodname)

df$date <- recode(df$date,
                  "W1 2024" = "2024-01-07",
                  "W2 2024" = "2024-01-14",
                  "W3 2024" = "2024-01-21",
                  "W4 2024" = "2024-01-28",
                  "W5 2024" = "2024-02-04",
                  "W6 2024" = "2024-02-11",
                  "W7 2024" = "2024-02-18",
                  "W8 2024" = "2024-02-25",
                  "W9 2024" = "2024-03-05",
                  "W10 2024" = "2024-03-12",
                  "W11 2024" = "2024-03-19",
                  "W12 2024" = "2024-03-26",
                  "W13 2024" = "2024-04-02",
                  "W14 2024" = "2024-04-09",
                  "W15 2024" = "2024-04-16", 
                  "W16 2024" = "2024-04-23",
                  "W17 2024" = "2024-04-30",
                  "W18 2024" = "2024-05-07",
                  "W19 2024" = "2024-05-14",
                  "W20 2024" = "2024-05-21",
                  "W21 2024" = "2024-05-28",
                  "W22 2024" = "2024-06-04",
                  "W23 2024" = "2024-06-13",
                  "W24 2024" = "2024-01-20",
                  
)
df$date <- as.Date(df$date, format = "%Y-%m-%d")
dfff <- as.data.frame(df) 

### chargeement des données geographiques
niger_region <- read_sf("C:/Users/hp/Desktop/DATASCIENCE/VUZIALISATION/Projet/shape/Régions_Niger_2018.shp")

#### id pour la jointure
niger_region <- 
  niger_region |> 
  mutate(region_id = row.names(niger_departments))

dfff <- 
  dfff |> 
  mutate(region_id = region)

dfff$region_id <- recode(dfff$region_id,
                         "Agadez" = "1",
                         "Diffa" = "2",
                         "Dosso" = "3",
                         "Maradi" = "4",
                         "Niamey" = "5",
                         "Tahoua" = "6",
                         "Tillaberi" = "7",
                         "Zinder" = "8",
)

###base pour la carte
dpt2 <- inner_join(niger_departments,dfff,by="region_id")

### periode sous format date
dfff$date <- as.POSIXct(dfff$date, format = "%Y-%m-%d", tz = "UTC")

###enregister la base
write.csv(data_clean,file = "C:/Users/hp/Desktop/DATASCIENCE/VUZIALISATION/Projet/shiny/dfff.csv")
# Enregistrer le fichier shapefile
st_write(dpt2, "C:/Users/hp/Desktop/DATASCIENCE/VUZIALISATION/Projet/shiny/shapefile.gpkg")


dfff <- read.csv("C:/Users/hp/Desktop/DATASCIENCE/VUZIALISATION/Projet/shiny/dfff.csv")

