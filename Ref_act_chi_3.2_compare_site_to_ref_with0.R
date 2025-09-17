#____________________________________________#
#-----     REFERENTIAL - REPORTS       ------# 
#____________________________________________# 

# name of the park as wrote in the csv file 
# nom_parc <- "Beau soleil"
# nom_parc <- "Tréméheuc"
# nom_parc <- "Boussay E8"
# nom_parc <- "Boussay E3"
# nom_parc <- "La Grande Lande"
# nom_parc <- "Longeville"
# nom_parc <- "Goazivinec"
# nom_parc <- "Brem"
# nom_parc <- "Beauce haut"
# nom_parc <- "Roman II"
# nom_parc <- "Noyal Muzillac"
# nom_parc <- "Plouarzel"
# nom_parc <- "Le Horps E5"
# nom_parc <- "Familly_E2"
# nom_parc <- "Familly_E4"
# nom_parc <- "Campbon"
# nom_parc <- "Bois Violette"
# nom_parc <- "Haimps"
# nom_parc <- "Xanton"
# nom_parc <- "Nieul_E4"
# nom_parc <- "Nieul_E8"
# nom_parc <- "St Julien-du-Terroux"
nom_parc <- "Tillières"
# nom_parc <- "Lauzach"
# nom_parc <- "Penquer 1"
# nom_parc <- "Penquer 2"
# nom_parc <- "Les Monts"
# nom_parc <- "Plestan_E2"
# nom_parc <- "Lan Vraz"
# nom_parc <- "Crossais"
# nom_parc <- "Les Touches E1"
# nom_parc <- "Les Touches E3"
# nom_parc <- "Derval 2"
# nom_parc <- "Malaunay nord"
# nom_parc <- "Rougé"
# nom_parc <- "Malaunay sud"

# for (nom_parc in c("Beau soleil","Tréméheuc","Boussay E8","Boussay E3" )) {  

# library --------
require(tidyverse)
require(openxlsx)
require(lubridate)
library(stringi)
require(conflicted)
require(readxl)
conflict_prefer("filter", "dplyr")
Sys.setlocale("LC_TIME", "English")

# import activity data  -----
setwd("C:/Users/a.ravache/OneDrive - ouestam.fr/Documents/Post-doc Concarneau/_ACTIVITE/reports_2023/")

col_types <- cols(
  `Location name` = col_character(),
  `Sample date` = col_character(),
  `Start time` = col_character(),
  `Stop time` = col_character(),
  Sunrise = col_character(),
  Sunset = col_character(),
  Filename = col_character(),
  Species = col_character(),
  `Recording time` = col_character(),
  Comment = col_character(),
  Prob = col_double(),
  Length = col_double(),
  Temperature = col_double(),
  `Number Recs` = col_double()
)

data <- read_delim(paste0("_raw_data_treated/",nom_parc,"_export_referentiel.csv"), locale=locale(decimal_mark = ","),
                   col_types = col_types)  %>%
  janitor::clean_names() %>%
  separate(recording_time, into=c("date","time"), sep = " at ") %>%
  mutate(date = dmy(date)) %>%
  mutate(time = hms(time)) %>%
  mutate(datetime = date + time) %>%
  # month au mauvais format
  mutate(sample_date = stringr::str_replace_all(string=sample_date, pattern="-", replacement=" ") ) %>%
  mutate(sample_date = stringr::str_replace_all(string=sample_date, pattern="juin", replacement="Jun") ) %>%
  mutate(sample_date = stringr::str_replace_all(string=sample_date, pattern="juil", replacement="Jul") ) %>%
  mutate(sample_date = stringr::str_replace_all(string=sample_date, pattern=" 22", replacement=" 2022") ) %>%
  mutate(sample_date = dmy(sample_date)) %>%
  # mutate(month =   format(sample_date, format="%m")) %>% # month en nombre
  mutate(month = month(sample_date, label=TRUE)) %>%
  mutate(species = if_else(comment %in% c( "Paur", "Paus", "P austriacus", "P auritus"), comment, species)) %>%
  filter(! species %in% c("Nycmi", "Nyctaloid", "Nyctief", "Ptief", "Phoch", "Pmid", "Spec.", "Misch" ,"Plecotus") ) %>%
  mutate(groupe = case_when(
    species %in% c("Ppip", "Pkuh", "Ppyg", "Eser") ~ "intermediaire",
    species %in% c("Nlei", "Nnoc", "Pnat", "Vmur") ~ "haut",
    species %in% c("Mmyo", "Mdau", "Paur", "Paus", "Bbar") ~ "bas",
    TRUE ~ "autre"
  )) %>%
  mutate(
    species = case_when(
      species == "Ppip" ~ "Pipistrelle commune",
      species == "Pkuh" ~ "Pipistrelle de Kuhl",
      species == "Ppyg" ~ "Pipistrelle pygmée",
      species == "Eser" ~ "Sérotine commune",
      species == "Nlei" ~ "Noctule de Leisler",
      species == "Nnoc" ~ "Noctule commune",
      species == "Pnat" ~ "Pipistrelle de Nathusius",
      species == "Mmyo" ~ "Grand murin",
      species == "Mdau" ~ "Murin de Daubenton",
      species %in% c("Paur", "P auritus", "Ple auc") ~ "Oreillard roux",
      species %in% c("Paus", "P austriacus", "Ple aur")  ~ "Oreillard gris",
      species == "Hsav" ~ "Vespère de Savi",
      species == "Nlas" ~ "Grande noctule",
      species == "Ppyg" ~ "Pipistrelle pygmée",
      species == "Mmys" ~ "Murin à moustaches",
      species == "Vmur" ~ "Sérotine bicolore",
      species == "Enil" ~ "Sérotine de Nilsson",
      species == "Msch" ~ "Minioptère de Schreibers",
      species == "Bbar" ~ "Barbastelle d'Europe",
      TRUE ~ species ))  # Keep the original species if none of the patterns match

# Import region, coord start date, end_date ----

# meta <- read_excel("C:/Users/a.ravache/OneDrive - ouestam.fr/Documents/Post-doc Concarneau/_ACTIVITE/reports_2023/_parc_coord_recording_start_end/parc_coord_recording_start_end.xlsx") %>%
#   janitor::clean_names() %>%
#   select(c(location_name,region,longitude,latitude,start_date_2023,end_date_2023)) %>%
#   mutate_at(c("latitude","longitude"),~as.numeric(.)) %>%
#   mutate_at(c("start_date_2023","end_date_2023"),~as.Date(.)) 

meta <- read_excel("C:/Users/a.ravache/OneDrive - ouestam.fr/Documents/Post-doc Concarneau/_ACTIVITE/_parc_coord_recording_start_end/parc_coord_recording_start_end.xlsx") %>%
  janitor::clean_names() %>%
  select(c(location_name,region,longitude,latitude,start_date_2023,end_date_2023)) %>%
  mutate_at(c("latitude","longitude"),~as.numeric(.)) %>%
  filter(location_name == nom_parc) %>%
  mutate(location_name = unique(data$location_name))

data <- full_join(data, meta) %>%
  filter(! sample_date < start_date_2023  ) %>%
  filter(! sample_date > end_date_2023  )

activity_period <- data %>%
  # mutate(year = year(sample_date)) %>%
  # group_by(rec_id,year) %>%
  summarize(debut = unique(start_date_2023), fin = unique(end_date_2023))

# create df with night without activity

# compute mean activity by night by group and species -----

all <- data  %>%
  group_by(sample_date) %>%
  summarize(duree_activite = sum(length) ) %>%
  arrange(sample_date) %>%
  ungroup()

activity_period_all <- activity_period %>%
  rowwise() %>%
  mutate(all_dates = list(seq.Date(from = as.Date(debut), to = as.Date(fin), by = "day"))) %>%
  unnest(all_dates) %>%
  rename(sample_date = all_dates) 


all_with0 <- all %>%
  full_join(activity_period_all)%>%
  mutate(
    # Si aucune activite n'a ete enregistree, definir la duree et les contacts à 0
    duree_activite = ifelse(is.na(duree_activite), 0, duree_activite))

ref_all <- all %>%
  summarize(
    nb_nuits_act = length(unique(sample_date[duree_activite>0])),
    act_totale = sum(duree_activite),
    mean_duree = mean(duree_activite)
    ) %>%
  mutate(species = "Toutes especes confondues")

# add code here ton integrate night without activity 
all_species <- unique(data$species)  # Liste de toutes les espèces présentes dans le fichier

activity_period_species <- activity_period %>%
  rowwise() %>%
  mutate(all_dates = list(seq.Date(from = as.Date(debut), to = as.Date(fin), by = "day"))) %>%
  unnest(all_dates) %>%
  rename(sample_date = all_dates) %>%
  # Créer toutes les combinaisons possibles de rec_id, année, date et espèces
  crossing(species = all_species)

# summarize data by species 
espece <- data  %>%
  group_by(sample_date, species) %>%
  summarize(duree_activite = sum(length)) %>%
  arrange(sample_date) %>%
  ungroup()

# add night without activity
espece_with0 <- activity_period_species %>%
  full_join(espece) %>%
  mutate(
    # Si aucune activite n'a ete enregistree, definir la duree et les contacts à 0
    duree_activite = ifelse(is.na(duree_activite), 0, duree_activite))

ref_species <- espece_with0 %>% 
  group_by(species) %>%
  summarize(
    nb_nuits_act = length(unique(sample_date[duree_activite>0])),
    act_totale = sum(duree_activite),
    mean_duree = mean(duree_activite)
  )  

act_report <- bind_rows(ref_all,ref_species)  
rm(all,espece,ref_all,ref_species)

# compute mean activity by night by group and species and month -----

all_month <- data  %>%
  group_by(sample_date, month) %>%
  summarize(duree_activite = sum(length) ) %>%
  arrange(sample_date) %>%
  ungroup()

activity_period_all_month <- activity_period %>%
  rowwise() %>%
  mutate(all_dates = list(seq.Date(from = as.Date(debut), to = as.Date(fin), by = "day"))) %>%
  unnest(all_dates) %>%
  rename(sample_date = all_dates) %>% 
  mutate(month = month(sample_date, label=TRUE)) %>%
  arrange(sample_date)

all_month_with0 <- all_month %>%
  full_join(activity_period_all_month)%>%
  mutate(
    # Si aucune activite n'a ete enregistree, definir la duree et les contacts à 0
    duree_activite = ifelse(is.na(duree_activite), 0, duree_activite))

ref_all_month <- all_month_with0 %>% 
  group_by(month) %>%
  summarize(
    nb_nuits_act = length(unique(sample_date[duree_activite > 0 ])),
    act_totale = sum(duree_activite),
    mean_duree = mean(duree_activite)
  ) %>%
  mutate(species = "Toutes especes confondues")

espece_month <- data  %>%
  group_by(sample_date, species, month) %>%
  summarize(duree_activite = sum(length)) %>%
  arrange(sample_date) %>%
  ungroup()


activity_period_species_month <- activity_period %>%
  rowwise() %>%
  mutate(all_dates = list(seq.Date(from = as.Date(debut), to = as.Date(fin), by = "day"))) %>%
  unnest(all_dates) %>%
  rename(sample_date = all_dates) %>%
  # Créer toutes les combinaisons possibles de rec_id, année, date et espèces
  crossing(species = all_species) %>% 
  mutate(month = month(sample_date, label=TRUE)) 


# add night without activity
espece_month_with0 <- activity_period_species_month %>%
  full_join(espece_month) %>%
  mutate(
    # Si aucune activite n'a ete enregistree, definir la duree et les contacts à 0
    duree_activite = ifelse(is.na(duree_activite), 0, duree_activite))

ref_species_month <- espece_month_with0 %>% 
  group_by(species, month) %>%
  summarize(
    nb_nuits_act = length(unique(sample_date[duree_activite > 0 ])),
    act_totale = sum(duree_activite),
    mean_duree = mean(duree_activite)
  )  

act_report_month <- bind_rows(ref_all_month,ref_species_month)  
rm(all,espece,ref_all,ref_species)

# import referentials ---- 

# if not by region, take first import line and deselect region filter
# ref <- read.xlsx("C:/Users/a.ravache/OneDrive - ouestam.fr/Documents/Post-doc Concarneau/_ACTIVITE/Referentiel activite chiropteres nacelle/referentiel_ouestam_2023/referential_nacelle_2023_.xlsx") %>%
ref <- read.xlsx("C:/Users/a.ravache/OneDrive - ouestam.fr/Documents/Post-doc Concarneau/_ACTIVITE/Referentiel activite chiropteres nacelle/referentiel_ouestam_2024/referential_nacelle_2024_region.xlsx") %>%
  # define region here
  dplyr::filter(region == as.character(unique(data$region))) %>%
  dplyr::filter(!groupe %in% c("Espèces de vol bas", "Espèces de vol haut", "Espèces de vol intermédiaire")) %>%
  rename("species" = "groupe") %>%
  select(-c(nb_nuits_act, act_totale)) %>%
  mutate(species = stringr::str_replace_all(string=species, pattern="Pip pip", replacement="Pipistrelle commune") ) %>%
  mutate(species = stringr::str_replace_all(string=species, pattern="Pip kuh", replacement="Pipistrelle de Kuhl") ) %>%
  mutate(species = stringr::str_replace_all(string=species, pattern="Pip pyg", replacement="Pipistrelle pygmée") ) %>%
  mutate(species = stringr::str_replace_all(string=species, pattern="Ept ser", replacement="Sérotine commune") ) %>%
  mutate(species = stringr::str_replace_all(string=species, pattern="Nyc lei", replacement="Noctule de Leisler") ) %>%
  mutate(species = stringr::str_replace_all(string=species, pattern="Nyc las", replacement="Grande noctule") ) %>%
  mutate(species = stringr::str_replace_all(string=species, pattern="Nyc noc", replacement="Noctule commune") ) %>%
  mutate(species = stringr::str_replace_all(string=species, pattern="Pip nat", replacement="Pipistrelle de Nathusius") ) %>%
  mutate(species = stringr::str_replace_all(string=species, pattern="Myo myo", replacement="Grand murin") ) %>%
  mutate(species = stringr::str_replace_all(string=species, pattern="Myo dau", replacement="Murin de Daubenton") ) %>%
  mutate(species = stringr::str_replace_all(string=species, pattern="Ple aur", replacement="Oreillard roux") ) %>%
  mutate(species = stringr::str_replace_all(string=species, pattern="Ple aus", replacement="Oreillard gris") ) %>%
  mutate(species = stringr::str_replace_all(string=species, pattern="Bar bar", replacement="Barbastelle d'Europe") ) %>%
  mutate(species = stringr::str_replace_all(string=species, pattern="Hyp sav", replacement="Vespère de Savi") ) %>%
  mutate(species = stringr::str_replace_all(string=species, pattern="Toutes especes confondues confondues", replacement="Toutes especes confondues") )
  
# if not by region, take first import line and deselect region filter
# ref_month <- read.xlsx("C:/Users/a.ravache/OneDrive - ouestam.fr/Documents/Post-doc Concarneau/_ACTIVITE/Referentiel activite chiropteres nacelle/referentiel_ouestam_2023/referential_nacelle_2023_month.xlsx") %>%
ref_month <- read.xlsx("C:/Users/a.ravache/OneDrive - ouestam.fr/Documents/Post-doc Concarneau/_ACTIVITE/Referentiel activite chiropteres nacelle/referentiel_ouestam_2024/referential_nacelle_2024_month_region.xlsx") %>%
  # define region here
  dplyr::filter(region == as.character(unique(data$region))) %>%
  dplyr::filter(!groupe %in% c("Espèces de vol bas", "Espèces de vol haut", "Espèces de vol intermédiaire")) %>%
  rename("species" = "groupe") %>%
  select(-c(nb_nuits_act, act_totale)) %>%
  mutate(species = stringr::str_replace_all(string=species, pattern="Pip pip", replacement="Pipistrelle commune") ) %>%
  mutate(species = stringr::str_replace_all(string=species, pattern="Pip kuh", replacement="Pipistrelle de Kuhl") ) %>%
  mutate(species = stringr::str_replace_all(string=species, pattern="Pip pyg", replacement="Pipistrelle pygmée") ) %>%
  mutate(species = stringr::str_replace_all(string=species, pattern="Ept ser", replacement="Sérotine commune") ) %>%
  mutate(species = stringr::str_replace_all(string=species, pattern="Nyc lei", replacement="Noctule de Leisler") ) %>%
  mutate(species = stringr::str_replace_all(string=species, pattern="Nyc las", replacement="Grande noctule") ) %>%
  mutate(species = stringr::str_replace_all(string=species, pattern="Nyc noc", replacement="Noctule commune") ) %>%
  mutate(species = stringr::str_replace_all(string=species, pattern="Pip nat", replacement="Pipistrelle de Nathusius") ) %>%
  mutate(species = stringr::str_replace_all(string=species, pattern="Myo myo", replacement="Grand murin") ) %>%
  mutate(species = stringr::str_replace_all(string=species, pattern="Myo dau", replacement="Murin de Daubenton") ) %>%
  mutate(species = stringr::str_replace_all(string=species, pattern="Ple aur", replacement="Oreillard roux") ) %>%
  mutate(species = stringr::str_replace_all(string=species, pattern="Ple aus", replacement="Oreillard gris") ) %>%
  mutate(species = stringr::str_replace_all(string=species, pattern="Bar bar", replacement="Barbastelle d'Europe") ) %>%
  mutate(species = stringr::str_replace_all(string=species, pattern="Hyp sav", replacement="Vespère de Savi") ) %>%
  mutate(species = stringr::str_replace_all(string=species, pattern="Toutes especes confondues confondues", replacement="Toutes especes confondues") ) 


# define activity -----

niveau_report <- full_join(ref,act_report) %>%
  mutate(niveau = NA) %>%
  mutate(niveau = ifelse( mean_duree < q10_duree, "très faible", 
                          ifelse( mean_duree >= q10_duree & mean_duree < q20_duree, "faible",
                                  ifelse( mean_duree >= q20_duree & mean_duree < q30_duree, "faible à modéré", 
                                          ifelse( mean_duree >= q30_duree & mean_duree < mediane_duree, "modéré",
                                                  ifelse( mean_duree >= mediane_duree & mean_duree < q75_duree, "modéré à fort", 
                                                          ifelse( mean_duree >=  q75_duree & mean_duree < q99_duree, "fort",
                                                                  ifelse( mean_duree >=  q99_duree , "très fort", niveau)))))))) %>%
  drop_na(nb_nuits_act) %>%
  select(c(species, nb_nuits_act, act_totale, mean_duree, mediane_duree, niveau)) %>%
  mutate(across(where(is.numeric), ~ round(., 1))) %>%
  rename("Nombre de nuits avec activité" = "nb_nuits_act")  %>%
  rename("Activité sur site (en s.) " = "act_totale") %>%
  rename("Moyenne activité locale par nuit (en s.) " = "mean_duree") %>%
  rename("Médiane activité régionale par nuit (en s.) " = "mediane_duree") %>%
  rename("Espèce" = "species")%>%
  rename("Niveau d'activité estimé" = "niveau")

niveau_report_month <- full_join(ref_month,act_report_month) %>%
  mutate(niveau = NA) %>%
  mutate(niveau = ifelse( mean_duree < q10_duree, "très faible", 
                          ifelse( mean_duree >= q10_duree & mean_duree < q20_duree, "faible",
                                  ifelse( mean_duree >= q20_duree & mean_duree < q30_duree, "faible à modéré", 
                                          ifelse( mean_duree >= q30_duree & mean_duree < mediane_duree, "modéré",
                                                  ifelse( mean_duree >= mediane_duree & mean_duree < q75_duree, "modéré à fort", 
                                                          ifelse( mean_duree >=  q75_duree & mean_duree < q99_duree, "fort",
                                                                  ifelse( mean_duree >=  q99_duree , "très fort", niveau)))))))) %>%
  drop_na(nb_nuits_act) %>%
  select(c(month,species, nb_nuits_act, act_totale, mean_duree, mediane_duree, niveau)) %>%
  relocate(month) %>%
  arrange(month, species) %>%
  mutate(across(where(is.numeric), ~ round(., 1))) %>%
  rename("Nombre de nuits avec activité" = "nb_nuits_act")  %>%
  rename("Activité sur site (en s.) " = "act_totale") %>%
  rename("Moyenne activité locale par nuit (en s.) " = "mean_duree") %>%
  rename("Médiane activité régionale par nuit (en s.) " = "mediane_duree") %>%
  rename("Espèce" = "species")%>%
  rename("Niveau d'activité estimé" = "niveau")
  

# save files ------

# create folder to store plots
if(!file.exists(paste0("C:/Users/a.ravache/OneDrive - ouestam.fr/Documents/Post-doc Concarneau/_ACTIVITE/reports_2023/",nom_parc," - graphiques et tableaux")))
  dir.create(paste0("C:/Users/a.ravache/OneDrive - ouestam.fr/Documents/Post-doc Concarneau/_ACTIVITE/reports_2023/",nom_parc," - graphiques et tableaux"))


openxlsx::write.xlsx(niveau_report,
                     file=paste0(nom_parc," - graphiques et tableaux/",nom_parc,"_report_activity2024.xlsx"))

openxlsx::write.xlsx(niveau_report_month,
                     file=paste0(nom_parc," - graphiques et tableaux/",nom_parc,"_report_activity_month2024.xlsx"))

# }



