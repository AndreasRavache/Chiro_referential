#____________________________________________#
#-----    REFERENTIAL - FORMATTING      -----# 
#____________________________________________# 


# Library 
require(tidyverse)
require(lubridate)
require(openxlsx)
library(ggpubr)
library(stringi)
library(readxl)
library(scales)
require(forcats)

library(conflicted) 
conflicted::conflict_prefer("filter", "dplyr")

Sys.setlocale("LC_TIME", "English")


# 2022 and 2023 activity and meteo data -----


# DEFINE YEAR HERE 

year <- "2022"
# year <- "2023"

setwd(paste0("C:/Users/a.ravache/OneDrive - ouestam.fr/Documents/",
             "Post-doc Concarneau/_ACTIVITE/reports_",year,"/"))

# Function to identify datetime columns
find_datetime_columns <- function(data) {
  datetime_columns <- names(data) %>%
    keep(str_detect(tolower(.), "date|time|temps|heure|hour"))
  
  if (length(datetime_columns) == 1) {
    return(datetime_columns)
  } else if (length(datetime_columns) == 2) {
    return(datetime_columns)
  } else {
    return(NULL)
  }
}

# define column types for activity data 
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
  Temperature = col_double()
)


# list files in folder
files <- list.files(paste0("C:/Users/a.ravache/OneDrive - ouestam.fr/Documents/",
                           "Post-doc Concarneau/_ACTIVITE/reports_",
                           year,"/_raw_data_treated"), full.names = TRUE)
files <- basename(files)

# Filter files that end with "_export_referentiel.csv"
export_files <- files[grepl("_export_referentiel.csv$", files)]

# Create a list to store valid files with matching meteo data
valid_parcs <- list()

# Loop through each export file to check for corresponding meteo file
for (export_file in export_files) {
  # Extract the base name (without "_export_referentiel.csv")
  base_name <- gsub("_export_referentiel.csv$", "", export_file)
  
  # Check if corresponding meteo file exists (either .csv or .xlsx)
  if (any(file.exists(paste0("C:/Users/a.ravache/OneDrive - ouestam.fr/Documents",
                             "/Post-doc Concarneau/_ACTIVITE/reports_",year,
                             "/_raw_data_treated/", base_name, "_meteo.csv")),
          file.exists(paste0("C:/Users/a.ravache/OneDrive - ouestam.fr/Documents",
                             "/Post-doc Concarneau/_ACTIVITE/reports_",year,
                             "/_raw_data_treated/", base_name, "_meteo.xlsx")))) {
    
    # If meteo file exists, add the base name to the valid_parcs list
    valid_parcs <- append(valid_parcs, base_name)
  }
}

# list of valid parcs with both export and meteo data
parcs <- unlist(valid_parcs)

# parks to omit
parcs <- parcs[!parcs  %in% c(
  # Les Touches -> données manquantes
  "Les Touches E1",     
  "Les Touches E3",
  "Les Touches E1 et E3",
  # Fait par un autre BE -> ne pas intégrer
  "Scaer_E1",
  "Scaer_E2")]

rm(valid_parcs)
  
# create list to store results by park 
all_data_meteo <- list()

all_meteo <- list()

# loop to apply to each park
for (nom_parc in parcs ) {
  
  print(paste0("-------------------------   ",
               nom_parc,
               "   -------------------------"))
  
  # Import activity data ----

  data <- read_delim(paste0("_raw_data_treated/",nom_parc,"_export_referentiel.csv"), 
                     locale=locale(decimal_mark = ","),
                     col_types = col_types) %>%
    janitor::clean_names() %>%
    # convert datetimes
    mutate_at(
      c("start_time", "stop_time", "sunrise","sunset","recording_time"),
      ~ strptime(gsub(" at ", " ", .), format = "%d %B %Y %H:%M:%S"))  %>%
    mutate_at(
      c("start_time", "stop_time", "sunrise","sunset","recording_time"),
      ~ ymd_hms(., tz="Europe/Paris")) %>%
    rename(datetime = recording_time) %>%
    relocate(datetime, 1) %>%
    # round time to 10 min (useful for correlation)
    mutate(datetime_10min = round_date(datetime,unit="10 minutes")) %>%
    relocate(datetime_10min, .after = datetime) %>%
    relocate(length, .after = datetime_10min) %>%
    # Correct month at wrong format
    # Identify language of month names
    mutate(sample_date_language = ifelse(
      any(str_detect(sample_date, "Jan|Feb|Mar|Apr|May|Jun|Jul|Aug|Sep|Oct|Nov|Dec")),
      "english", "french"
    )) %>%
    # Convert month names to French
    mutate(sample_date = ifelse(sample_date_language == "english",
                                str_replace_all(sample_date,
                                                c("jan" = "Jan", "févr" = "Feb", "février" = "Feb",
                                                  "mar" = "Mar", "avr" = "Apr", "mai" = "May",
                                                  "juin" = "Jun", "juil" = "Jul", "août" = "Aug",
                                                  "sep" = "Sep", "oct" = "Oct", "nov" = "Nov", "déc" = "Dec")),
                                sample_date)) %>%
    select(-sample_date_language) %>%
    # convert dates in good format and month, week, etc.. 
    mutate(sample_date = dmy(sample_date)) %>%
    mutate(date = as.Date(datetime)) %>%
    mutate(time = hms(format(datetime, "%H:%M:%S"))) %>%
    mutate(month = month(sample_date, label=TRUE)) %>%
    mutate(week = week(sample_date)) %>%
    # mauvaise classif de BC admin -> on choisi l'espece indiquee par Loic, dans les commentaires
    mutate(species = if_else(comment %in% c( "Paur", "Paus", "P austriacus", "P auritus"), comment, species)) %>%
    # enlever les especes rares et classif intermediraire
    filter(! species %in% c("Nycmi", "Nyctaloid", "Nyctief", "Ptief", "Phoch", "Pmid", "Spec.", "Misch" ,"Plecotus") ) %>%
    filter(! (comment == "sp" & species == "Myotis")) %>%
    
    # define names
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
        species %in% c("Paur", "P auritus", "Ple aur") ~ "Oreillard roux",
        species %in% c("Paus", "P austriacus", "Ple aus")  ~ "Oreillard gris",
        species == "Hsav" ~ "Vespère de Savi",
        species == "Nlas" ~ "Grande noctule",
        species == "Ppyg" ~ "Pipistrelle pygmée",
        species == "Vmur" ~ "Sérotine bicolore",
        species == "Enil" ~ "Sérotine de Nilsson",
        species == "Msch" ~ "Minioptère de Schreibers",
        species == "Bbar" ~ "Barbastelle d'Europe",
        species == "Mbec" ~ "Murin de Bechstein",
        species == "Malc" ~ "Murin d’Alcathoé",
        species == "Mnat" ~ "Murin de Natterer",
        species %in% c("Mmys", "M mystacinus", "Myo mys")  ~ "Murin à moustaches",
        species %in% c("Mbra", "M brandtii", "Myo bra")  ~ "Murin de Brandt",
        TRUE ~ species )) # Keep the original species if none of the patterns match
  
  # do not delete doublons 
  
  
  # Import region, coord start date, end_date ----
  
  meta <- read_excel(paste0("C:/Users/a.ravache/OneDrive - ouestam.fr/Documents/",
                            "Post-doc Concarneau/_ACTIVITE/",
                            "_parc_coord_recording_start_end/parc_coord_recording_start_end.xlsx")) %>%
    janitor::clean_names() %>%
    select(c(location_name, region, dept, longitude, latitude,
             paste0("start_date_", year),
             paste0("end_date_", year))) %>%
    mutate_at(c("latitude", "longitude"), ~as.numeric(.)) %>%
    filter(location_name == nom_parc) %>%
    mutate(location_name = unique(data$location_name)) %>%
    rename(start_date =  paste0("start_date_", year),
           end_date =  paste0("end_date_", year)) 
  
  data <- left_join(data, meta) 
  # no restriction in time needed here for referential and data description
  # %>%
  #   filter(sample_date >= start_date) %>%
  #   filter(sample_date <= end_date)
  
  # Import meteo data -----
  
  # Import meteo data, either in .xlsx or .csv
  if (file.exists(paste0("_raw_data_treated/", nom_parc, "_meteo.csv"))) {
    meteo <- read_delim(paste0("_raw_data_treated/",nom_parc, "_meteo.csv"), 
                        locale = locale(decimal_mark = ","))
  } else if (file.exists(paste0("_raw_data_treated/",nom_parc, "_meteo.xlsx"))) {
    meteo <- read_excel(paste0("_raw_data_treated/",nom_parc, "_meteo.xlsx"))
  } else {
    stop("Meteo file not found.")
  }
  
  
  # Identify datetime columns
  datetime_columns <- find_datetime_columns(meteo)
  
  # Process datetime columns using lubridate
  meteo <- meteo %>%
    mutate(
      datetime = case_when(
        !is.null(datetime_columns) ~ {
          if (length(datetime_columns) == 1) {
            dmy_hm(meteo[[datetime_columns]]) #, tz="Europe/Paris"
          } else {
            dmy_hms(paste(meteo[[datetime_columns[1]]], 
                          meteo[[datetime_columns[2]]], sep = " ")) #, tz="Europe/Paris"
          }
        },
        TRUE ~ NA  # If no datetime-related columns found, set datetime to NA
      )
    ) %>%
    select(-all_of(datetime_columns))  %>%
    rename_with(
      ~ case_when(
        str_detect(tolower(.), "wind|vent|°C") ~ "wind",
        str_detect(tolower(.), "temp|m/s") ~ "temp",
        TRUE ~ .
      ),
      everything()
    ) %>%
    # mutate(datetime_10min = dmy_hm(datetime, tz="Europe/Paris")) %>%
    # select(-datetime) %>%
    rename(datetime_10min = datetime) %>%
    mutate(date = as.Date(datetime_10min)) %>%
    # modify all date to force tz from UTC (in df -> to verify) to Paris tz
    mutate(across(where(is.POSIXct), ~ with_tz(., tzone = "Europe/Paris"))) %>%
    # filter(date >= meta[[paste0("start_date_", year)]]) %>%
    # filter(date <= meta[[paste0("end_date_", year)]]) %>%
    select(-date) %>%
    # replace with NA when both are 0
    mutate(temp = ifelse(wind == 0 & temp == 0, NA, temp),
           wind = ifelse(wind == 0 & temp == 0, NA, wind)) %>%
    # replace with NA when temp = 0
    mutate(temp = ifelse(temp == 0, NA, temp)) %>%
    # replace with NA when temp < 0
    mutate(temp = ifelse(temp < 0, NA, temp)) %>%
    select(c(datetime_10min,wind,temp)) %>%
    mutate(
      wind = as.numeric(gsub(",", ".", wind)),
      temp = as.numeric(gsub(",", ".", temp))
    )
  
  
  duplicates <- meteo[duplicated(meteo$datetime_10min) | duplicated(meteo$datetime_10min, fromLast = TRUE), ]
  
  if (length(duplicates >0)) {
    meteo_filtered <- meteo[-sample(unique(c(which(duplicated(meteo$datetime_10min)), which(meteo$temp == 0 | meteo$wind == 0))), 1), ]
    
    # remove duplicates in meteo data, sterting by duplicates containing 0
    
    # Identifier les doublons 
    duplicates <- meteo[duplicated(meteo$datetime_10min) | duplicated(meteo$datetime_10min, fromLast = TRUE), ]
    # Identifier les indices des lignes à supprimer (avec des zéros dans "temp" ou "wind")
    rows_to_remove <- which(meteo$datetime_10min %in% duplicates$datetime_10min & (meteo$temp == 0 | meteo$wind == 0))
    # Créer un nouveau dataframe sans les lignes a enlever
    if (length(rows_to_remove) >0) {
      meteo <- meteo[-rows_to_remove, ]
    }
    # remove other duplicates randomly
    meteo <- meteo %>%
      group_by(datetime_10min) %>% slice_sample(n = 1)%>%
      ungroup()
    
  }
  
  meteo$nom_parc = nom_parc
  

  
  data_meteo <- left_join(data, meteo %>% select(-nom_parc)) %>%
    rename(nom_parc = location_name)
  
  suppressWarnings(rm(duplicates,  datetime_columns, meteo_filtered, data, meta)) 

  # bind all in a list 
  all_data_meteo[[nom_parc]] <- data_meteo
  all_meteo[[nom_parc]] <- meteo
  
  # Combine all data_meteo into a single dataframe ----
  final_data_meteo <- bind_rows(all_data_meteo, .id = "rec_id")
  meteo_only <- bind_rows(all_meteo, .id = "nom_parc")
  
}

# verify -----

res_reg <- final_data_meteo %>%
  group_by(region, rec_id, start_date, end_date, latitude, longitude) %>%
  summarise(n_calls = n(),
            missing_temp = sum(is.na(temp)),
            missing_wind = sum(is.na(wind))) %>%
  mutate(recording_length = as.numeric(difftime(end_date, start_date, units = "days"))) 

# Save data -----

# saveRDS(final_data_meteo,
#         file = paste0("C:/Users/a.ravache/OneDrive - ouestam.fr/Documents/",
#                       "Post-doc Concarneau/R_DATA/inputs/activite/",
#                       "data_act_meteo_nacelle_",year,".rds"))

saveRDS(meteo_only,
        file = paste0("C:/Users/a.ravache/OneDrive - ouestam.fr/Documents/",
                      "Post-doc Concarneau/R_DATA/inputs/activite/",
                      "meteo_nacelle_",year,".rds"))



#-----------------------------------------------------------------------------####








# 2020 2021 activity and meteo data ----

# Import activity data ----

load(paste0("C:/Users/a.ravache/OneDrive - ouestam.fr/Documents/",
            "Post-doc Concarneau/R_Data/inputs/activite/act_chiro_nacelle_2020_2021.rda"))

# reorganize and rename as 2022 and 2023 data 

act21 <- data %>%
  rename(
    rec_id = nom,
    num_eol = eol, 
    recording_time = d_h_rec,
    start_time = h_demarage,
    stop_time = h_arret,
    nom_parc = parc_eolien,
    species = espece,
    comment = commentaire,
    length = duree
  ) %>%
  select(-c(recording_time,nb_sessions,habitat,littoral,
            dist_lisiere,groupe,periode)) %>% # temperature
  mutate_at(c("start_time","stop_time"), ~ openxlsx::convertToDateTime(.) ) %>%
  mutate(year = year(sample_date)) %>%
  relocate(datetime, 1) %>%
  # round time to 10 min (useful for correlation)
  mutate(datetime_10min = round_date(datetime,unit="10 minutes")) %>%
  relocate(datetime_10min, .after = datetime) %>%
  relocate(length, .after = datetime_10min) %>%
  mutate(date = as.Date(datetime)) %>%
  mutate(time = hms(format(datetime, "%H:%M:%S"))) %>%
  # define all hours to Paris TZ
  mutate(across(where(is.POSIXct), ~ with_tz(., tzone = "Europe/Paris"))) %>%
  mutate(month = month(sample_date, label=TRUE)) %>%
  mutate(week = week(sample_date)) %>%
  # mauvaise classif de BC admin -> on choisi l'espece indiquee par Loic, dans les commentaires
  mutate(species = if_else(comment %in% c( "Paur", "Paus", "P austriacus", "P auritus"), comment, species)) %>%
  # enlever les especes rares et classif intermediraire
  dplyr::filter(! species %in% c("Nycmi", "Nyctaloid", "Nyctief", "Ptief", "Phoch", "Pmid", "Spec.", "Misch" ,"Plecotus") ) %>%
  dplyr::filter(! (comment == "sp" & species == "Myotis")) %>%
  # define guilds
  mutate(groupe= if_else(species %in% c("Ppip", "Pkuh", "Ppyg", "Eser",
                                        "Pip pip", "Pip kuh", "Pip pyg",
                                        "Ept ser"), "intermediaire",
                         if_else(species %in% c("Nlei","Nnoc","Pnat",
                                                "Nyc lei","Nyc noc","Pip nat" ) , "haut" ,
                                 if_else(species %in% c("Mmyo","Myo myo", "Mdau", "Myo dau",
                                                        "Paur", "Paus", "P austriacus", 
                                                        "P auritus","Bbar","Bar bar"), "bas", "autre"))) ) %>%
  # define names
  mutate(
    species = case_when(
      species %in% c( "Ppip", "Pip pip" ) ~ "Pipistrelle commune",
      species %in% c( "Pkuh", "Pip kuh") ~ "Pipistrelle de Kuhl",
      species %in% c( "Ppyg", "Pip pyg" ) ~ "Pipistrelle pygmée",
      species %in% c( "Eser", "Ept ser") ~ "Sérotine commune",
      species %in% c( "Nlei", "Nyc lei") ~ "Noctule de Leisler",
      species %in% c( "Nnoc", "Nyc noc") ~ "Noctule commune",
      species %in% c( "Pnat", "Pip nat") ~ "Pipistrelle de Nathusius",
      species %in% c( "Mmyo", "Myo myo") ~ "Grand murin",
      species %in% c( "Mdau", "Myo dau") ~ "Murin de Daubenton",
      species %in% c( "Paur", "P auritus", "Ple aur") ~ "Oreillard roux",
      species %in% c( "Paus", "P austriacus", "Ple aus")  ~ "Oreillard gris",
      species %in% c( "Hsav" , "Hyp sav")~ "Vespère de Savi",
      species %in% c( "Nlas" , "Nyc las")~ "Grande noctule",
      species %in% c( "Vmur" , "Ves mur")~ "Sérotine bicolore",
      species %in% c( "Enil" , "Ept nil")~ "Sérotine de Nilsson",
      species %in% c( "Msch" , "Min sch")~ "Minioptère de Schreibers",
      species %in% c( "Bbar" , "Bar bar")~ "Barbastelle d'Europe",
      species %in% c( "Mbec" , "Myo bec")~ "Murin de Bechstein",
      species %in% c( "Malc" , "Myo alc")~ "Murin d’Alcathoé",
      species %in% c( "Mnat" ," Myo nat")~ "Murin de Natterer",
      species %in% c( "Mmys", "M mystacinus", "Myo mys")  ~ "Murin à moustaches",
      species %in% c( "Mbra", "M brandtii", "Myo bra")  ~ "Murin de Brandt",
      TRUE ~ species )) %>% # Keep the original species if none of the patterns match
  mutate(
    rec_id = if_else(str_detect(rec_id, "St Etienne du Brillouet"), 
                     "St-Etienne-du-Brillouet", 
                     rec_id)
  )

# Import meteo data -----

# meteo data were merged in script :
# Act_1.1_Meteo_2020_2021_data_formatting

# # test which time transformation seems more appropriate -> force_tz(tzone = "Europe/Paris"))
# meteo_utc <- read.csv2("inputs/meteo_data/meteo_nacelles/data_meteo_nacelles_2021_v2022.10.20.csv") %>%
#   separate(datetime , into = c("date", "time"), sep = "T", remove=F) %>%
#   rename(datetime_raw = datetime) %>%
#   mutate(datetime =  ymd(date) + hms(time)) %>%
#   # change timezone to Paris to correspond to activity data ? 
#   # Or keep original data ??????????
#   mutate(datetime_10min = datetime) %>%
#   select(-c(date, time, datetime)) %>%
#   rename(nom_parc = site) 
# 
# force_paris <- meteo_utc %>%
#   mutate(datetime_10min = force_tz(datetime_10min, tzone = "Europe/Paris"))
#   
# with_paris <- meteo_utc %>%
#   mutate(datetime_10min = with_tz(datetime_10min, tzone = "Europe/Paris"))
# 
# data_utc <- left_join(act21, meteo_utc) %>%
#   drop_na(c(temp,temperature))
# 
# data_force_tz <- left_join(act21, force_paris)%>%
#   drop_na(c(temp,temperature))
# 
# data_with_tz <- left_join(act21, with_paris)%>%
#   drop_na(c(temp,temperature))
# 
# cor(data_utc$temperature, data_utc$temp)
# cor(data_force_tz$temperature, data_force_tz$temp) # best correlation
# cor(data_with_tz$temperature, data_with_tz$temp)
# # force tz to Paris (Ie settle to Paris timezone after having transform the hour)
# # seems the best solution, as temperature of batcorder and eol is more correlated


meteo <- read.csv2(paste0("C:/Users/a.ravache/OneDrive - ouestam.fr/Documents/",
            "Post-doc Concarneau/R_Data/inputs/meteo_data/",
            "meteo_nacelles/data_meteo_nacelles_2021_v2022.10.20.csv")) %>%
  separate(datetime , into = c("date", "time"), sep = "T", remove=F) %>%
  rename(datetime_raw = datetime) %>%
  mutate(datetime =  ymd(date) + hms(time)) %>%
  # change timezone to Paris to correspond to activity data 
  mutate(datetime_10min = force_tz(datetime, tzone = "Europe/Paris")) %>%
  mutate(datetime_10min = datetime) %>%
  select(-c(date, time, datetime)) %>%
  rename(nom_parc = site)

act_meteo <- left_join(act21, meteo)


# Import region, coord start date, end_date ----

meta <- read_excel(paste0("C:/Users/a.ravache/OneDrive - ouestam.fr/Documents/",
                          "Post-doc Concarneau/_ACTIVITE/",
                          "_parc_coord_recording_start_end/",
                          "parc_coord_recording_start_end.xlsx")) %>%
  janitor::clean_names() %>%
  mutate_at(vars(start_date_2020, end_date_2020, 
                 start_date_2021, end_date_2021), dmy) %>%
  select(c(location_name, region, dept, longitude, latitude,
           start_date_2020, end_date_2020, 
           start_date_2021, end_date_2021 )) %>%
  mutate_at(c("latitude", "longitude"), ~ as.numeric(.)) %>%
  rename(rec_id = location_name)

data_2020_2021 <- left_join(act_meteo, meta, by = c("rec_id", "region", "dept")) %>%
  mutate(
    # Convertir les colonnes en type Date si nécessaire
    start_date_2020 = as.Date(start_date_2020),
    start_date_2021 = as.Date(start_date_2021),
    end_date_2020 = as.Date(end_date_2020),
    end_date_2021 = as.Date(end_date_2021),
    
    # Utiliser case_when pour créer start_date et end_date
    start_date = case_when(
      year(sample_date) == 2020 ~ start_date_2020,
      year(sample_date) == 2021 ~ start_date_2021,
      TRUE ~ NA_Date_  # Si l'année n'est ni 2020 ni 2021
    ),
    end_date = case_when(
      year(sample_date) == 2020 ~ end_date_2020,
      year(sample_date) == 2021 ~ end_date_2021,
      TRUE ~ NA_Date_  # Si l'année n'est ni 2020 ni 2021
    )
  ) %>%
  select(-c(start_date_2020, start_date_2021, end_date_2020, end_date_2021))

# Verify ----
res_reg <- data_2020_2021 %>%
  group_by(region, rec_id, start_date, end_date, latitude, longitude) %>%
  summarise(n_calls = n(),
            missing_temp = sum(is.na(temp)),
            missing_wind = sum(is.na(wind))) %>%
  mutate(recording_length = as.numeric(difftime(end_date, start_date, units = "days"))) 

# Save ----
saveRDS(data_2020_2021,
        file = paste0("C:/Users/a.ravache/OneDrive - ouestam.fr/Documents/",
                      "Post-doc Concarneau/R_DATA/inputs/activite/",
                      "data_act_meteo_nacelle_2020_2021.rds"))


#-----------------------------------------------------------------------------####







