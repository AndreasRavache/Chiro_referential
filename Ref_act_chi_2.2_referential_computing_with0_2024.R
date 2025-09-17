#____________________________________________#
#-----    REFERENTIAL - COMPUTING      ------#
#____________________________________________#


# choose variables in which divide referential :

group_var_specific <- NULL # all regions together
# group_var_specific <- c("region")
# group_var_specific <- c("month")
# group_var_specific <- c("period", "region")
# group_var_specific <- c("month", "region")


# no need to specify num_eol as park name has been replace by rec_id,
# which is already a unique id by recording by year
group_vars <- c("sample_date", "rec_id", "year") # ,"month_day"

# Library ----
require(tidyverse)
require(lubridate)
require(openxlsx)
library(ggpubr)
library(stringi)
library(conflicted)
conflicted::conflict_prefer("filter", "dplyr")

# Import activity data ----

# load NACELLE data
data <- readRDS(paste0("C:/Users/a.ravache/OneDrive - ouestam.fr/Documents/",
                       "Post-doc Concarneau/R_DATA/inputs/activite/",
                       "act_chiro_nacelle_2020-2023.rds"))

data <- data %>%
  mutate(
    year = year(sample_date),
    month = month(sample_date, label=TRUE),
    day = day(sample_date),
    month_day = as.Date(paste("2000", month(sample_date), day, sep = "-")),
    rec_id = paste0(nom_parc,"_",year)
  ) %>%
  # eliminate data when we do not have start recording date
  filter(!is.na(start_date)) %>%
  filter(!is.na(end_date)) %>%
  filter(!is.na(sample_date)) %>% 
  filter(sample_date >= start_date & sample_date <= end_date)

length(unique(data$rec_id))
names(data)

# data <- data  %>%
#   mutate(month = month(sample_date, label=TRUE)) %>%
#   mutate(week = week(sample_date))

# # load MAT data
# load("C:/Users/a.ravache/OneDrive - ouestam.fr/Documents/Post-doc Concarneau/R_DATA/inputs/activite/act_chiro_mat.rda")
# data <- join %>%
#   rename("espece" = "final_id") %>%
#   relocate(c("espece","manual_id_id")) %>%
#   arrange(rec_id, datetime) %>%
#   mutate(sample_date = month.day) %>%
#   mutate(hour = hour(datetime) ) %>%
#   mutate(sample_date = if_else(hour<10 , sample_date - days(1), sample_date )) %>%
#   select(-hour) %>%
#   rename("length" = "duration")
# rm(join)
#
#   ## Chose altitude here ----
# data <- data %>%
#   dplyr::filter(altitude_m < 40)

# Referential ----
group_species <- "species"
group_group <- "groupe"

# Prepare empty df with start and end dates for each site ----

activity_period <- data %>%
  mutate(year = year(sample_date)) %>%
  group_by(rec_id,year) %>%
  summarize(debut = unique(start_date), fin = unique(end_date))

all_species <- unique(data$species)  # Liste de toutes les espèces présentes dans le fichier

activity_period_species <- activity_period %>%
  rowwise() %>%
  mutate(all_dates = list(seq.Date(from = as.Date(debut), to = as.Date(fin), by = "day"))) %>%
  unnest(all_dates) %>%
  rename(sample_date = all_dates) %>%
  # Créer toutes les combinaisons possibles de rec_id, année, date et espèces
  crossing(species = all_species)

## Summarize activity by night/species/parc/eol/date ----
espece <- data  %>%
  group_by_at(c(group_vars, group_species, group_var_specific)) %>%
  summarize(duree_activite = sum(length), nb_contact = n() ) %>%
  arrange(rec_id,sample_date) %>%
  ungroup()

# save mean activity data with old method ----

saveRDS(
  espece,
  file = paste0(
    "C:/Users/a.ravache/OneDrive - ouestam.fr/Documents/",
    "Post-doc Concarneau/_ACTIVITE/Referentiel activite chiropteres nacelle/",
    "referentiel_ouestam_2024/act_data_bynight_byspecies_WITHOUT_0_",
    paste(group_var_specific, collapse = "_"),
    ".rds"
  )
)

# add night without activity
espece_with0 <- activity_period_species %>%
  left_join(espece) %>%
  mutate(
    # Si aucune activite n'a ete enregistree, definir la duree et les contacts à 0
    duree_activite = ifelse(is.na(duree_activite), 0, duree_activite),
    nb_contact = ifelse(is.na(nb_contact), 0, nb_contact)  # Compter 1 contact s'il y a une activité
  )

if ("region" %in% group_var_specific) {
  espece_with0 <- espece_with0  %>%
    select(-region) %>%
    left_join(data %>%
                select(c(rec_id, region)) %>%
                distinct())
}

if("month" %in% group_var_specific) {
  espece_with0 <- espece_with0  %>%
    select(-month) %>%
    mutate(month = month(sample_date, label=TRUE))
}

# save activity data with night at 0 activity ----

saveRDS(
  espece_with0,
  file = paste0(
    "C:/Users/a.ravache/OneDrive - ouestam.fr/Documents/",
    "Post-doc Concarneau/_ACTIVITE/Referentiel activite chiropteres nacelle/",
    "referentiel_ouestam_2024/act_data_bynight_byspecies_with0_",
    paste(group_var_specific, collapse = "_"),
    ".rds"
  )
)

# # Referential - Species -----
#
# ref_species <- espece_with0 %>%
#   group_by_at(c(group_species, group_var_specific)) %>% #
#   summarize(
#     nb_nuits_total = length(sample_date),
#     nb_nuits_act = sum(nb_contact > 0),
#     act_totale = sum(duree_activite),
#     nb_site_act = n_distinct(rec_id[nb_contact > 0]),
#     nb_site_total = n_distinct(rec_id),
#     min_duree = min(duree_activite),
#     q10_duree = quantile(duree_activite, probs = 0.10),
#     q20_duree = quantile(duree_activite, probs = 0.20),
#     q25_duree = quantile(duree_activite, probs = 0.25),
#     q30_duree = quantile(duree_activite, probs = 0.30),
#     mediane_duree = median(duree_activite),
#     q75_duree = quantile(duree_activite, probs = 0.75),
#     q90_duree = quantile(duree_activite, probs = 0.90),
#     q98_duree = quantile(duree_activite, probs = 0.98),
#     q99_duree = quantile(duree_activite, probs = 0.99),
#     min_contacts = min(nb_contact),
#     q10_contacts = quantile(nb_contact, probs = 0.10),
#     q20_contacts = quantile(nb_contact, probs = 0.20),
#     q25_contacts = quantile(nb_contact, probs = 0.25),
#     q30_contacts = quantile(nb_contact, probs = 0.30),
#     mediane_contacts = median(nb_contact),
#     q75_contacts = quantile(nb_contact, probs = 0.75),
#     q90_contacts = quantile(nb_contact, probs = 0.90),
#     q98_contacts = quantile(nb_contact, probs = 0.98),
#     q99_contacts = quantile(nb_contact, probs = 0.99),
#     maximum_contacts = max(nb_contact)
#   ) %>%
#   rename(groupe = species)

# Referential - all ----
  ## Summarize activity by night/parc/eol/date ----

all <- data  %>%
  # same but without group_species
  group_by_at(c(group_vars, group_var_specific)) %>%
  summarize(duree_activite = sum(length), nb_contact = n() ) %>%
  arrange(rec_id,sample_date) %>%
  ungroup()

# save mean activity data with old method

saveRDS(
  all,
  file = paste0(
    "C:/Users/a.ravache/OneDrive - ouestam.fr/Documents/",
    "Post-doc Concarneau/_ACTIVITE/Referentiel activite chiropteres nacelle/",
    "referentiel_ouestam_2024/act_data_bynight_WITHOUT_0_",
    paste(group_var_specific, collapse = "_"),
    ".rds"
  )
)

activity_period_all <- activity_period %>%
  rowwise() %>%
  mutate(all_dates = list(seq.Date(from = as.Date(debut), to = as.Date(fin), by = "day"))) %>%
  unnest(all_dates) %>%
  rename(sample_date = all_dates)

# add night without activity
all_with0 <- activity_period_all %>%
  left_join(all) %>%
  mutate(
    # Si aucune activite n'a ete enregistree, definir la duree et les contacts à 0
    duree_activite = ifelse(is.na(duree_activite), 0, duree_activite),
    nb_contact = ifelse(is.na(nb_contact), 0, nb_contact)  # Compter 1 contact s'il y a une activité
  ) %>%
  mutate(month = month(sample_date, label=TRUE))

if ("region" %in% group_var_specific) {
  all_with0 <- all_with0  %>%
    select(-region) %>%
    left_join(data %>%
                select(c(rec_id, region)) %>%
                distinct())
}

if("month" %in% group_var_specific) {
  all_with0 <- all_with0  %>%
    select(-month) %>%
    mutate(month = month(sample_date, label=TRUE))
}

# save activity data with night at 0 activity ----

saveRDS(
  all_with0,
  file = paste0(
    "C:/Users/a.ravache/OneDrive - ouestam.fr/Documents/",
    "Post-doc Concarneau/_ACTIVITE/Referentiel activite chiropteres nacelle/",
    "referentiel_ouestam_2024/act_data_bynight_with0_",
    paste(group_var_specific, collapse = "_"),
    ".rds"
  )
)

# ## Compute quantiles - all species ----
# ref_all <- all_with0 %>%
#   group_by_at(c(group_var_specific)) %>% #
#   summarize(
#     nb_nuits_total = length(sample_date),
#     nb_nuits_act = sum(nb_contact > 0),
#     act_totale = sum(duree_activite),
#     nb_site_act = n_distinct(rec_id[nb_contact > 0]),
#     nb_site_total = n_distinct(rec_id),
#     min_duree = min(duree_activite),
#     q10_duree = quantile(duree_activite, probs = 0.10),
#     q20_duree = quantile(duree_activite, probs = 0.20),
#     q25_duree = quantile(duree_activite, probs = 0.25),
#     q30_duree = quantile(duree_activite, probs = 0.30),
#     mediane_duree = median(duree_activite),
#     q75_duree = quantile(duree_activite, probs = 0.75),
#     q90_duree = quantile(duree_activite, probs = 0.90),
#     q98_duree = quantile(duree_activite, probs = 0.98),
#     q99_duree = quantile(duree_activite, probs = 0.99),
#     min_contacts = min(nb_contact),
#     q10_contacts = quantile(nb_contact, probs = 0.10),
#     q20_contacts = quantile(nb_contact, probs = 0.20),
#     q25_contacts = quantile(nb_contact, probs = 0.25),
#     q30_contacts = quantile(nb_contact, probs = 0.30),
#     mediane_contacts = median(nb_contact),
#     q75_contacts = quantile(nb_contact, probs = 0.75),
#     q90_contacts = quantile(nb_contact, probs = 0.90),
#     q98_contacts = quantile(nb_contact, probs = 0.98),
#     q99_contacts = quantile(nb_contact, probs = 0.99),
#     maximum_contacts = max(nb_contact)
#   )  %>%
#   mutate(groupe = "Toutes especes confondues")

# referential - guilds  ----
  ## Summarize activity by guild/night/parc/eol/date ----
groupes <- data  %>%
  dplyr::filter(groupe != "autre") %>%
  group_by_at(c(group_vars, group_group, group_var_specific)) %>%
  summarize(duree_activite = sum(length), nb_contact = n() ) %>%
  arrange(rec_id,sample_date) %>%
  arrange(sample_date)

# save mean activity data with old method

saveRDS(
  groupes,
  file = paste0(
    "C:/Users/a.ravache/OneDrive - ouestam.fr/Documents/",
    "Post-doc Concarneau/_ACTIVITE/Referentiel activite chiropteres nacelle/",
    "referentiel_ouestam_2024/act_data_bynight_bygroup_WITHOUT_0_",
    paste(group_var_specific, collapse = "_"),
    ".rds"
  )
)

all_groupes <- unique(data$groupe)

activity_period_groupe <- activity_period %>%
  rowwise() %>%
  mutate(all_dates = list(seq.Date(from = as.Date(debut), to = as.Date(fin), by = "day"))) %>%
  unnest(all_dates) %>%
  rename(sample_date = all_dates) %>%
  # Créer toutes les combinaisons possibles de rec_id, année, date et espèces
  crossing(groupe = all_groupes)

groupes_with0 <-  activity_period_groupe %>%
  left_join(groupes) %>%
  mutate(
    # Si aucune activite n'a ete enregistree, definir la duree et les contacts à 0
    duree_activite = ifelse(is.na(duree_activite), 0, duree_activite),
    nb_contact = ifelse(is.na(nb_contact), 0, nb_contact)  # Compter 1 contact s'il y a une activité
  ) %>%
  filter( ! groupe == "autre")

if ("region" %in% group_var_specific) {
  groupes_with0 <- groupes_with0  %>%
    select(-region) %>%
    left_join(data %>%
                select(c(rec_id, region)) %>%
                distinct())
}

if("month" %in% group_var_specific) {
  groupes_with0 <- groupes_with0  %>%
    select(-month) %>%
    mutate(month = month(sample_date, label=TRUE))
}

## save activity data with night at 0 activity ----

saveRDS(
  groupes_with0,
  file = paste0(
    "C:/Users/a.ravache/OneDrive - ouestam.fr/Documents/",
    "Post-doc Concarneau/_ACTIVITE/Referentiel activite chiropteres nacelle/",
    "referentiel_ouestam_2024/act_data_bynight_bygroup_with0_",
    paste(group_var_specific, collapse = "_"),
    ".rds"
  )
)

# ## Compute quantiles - by groups ----
#
# ref_groupes <- groupes_with0 %>%
#   group_by_at(c(group_group, group_var_specific)) %>% #
#   summarize(
#     nb_nuits_total = length(sample_date),
#     nb_nuits_act = sum(nb_contact > 0),
#     act_totale = sum(duree_activite),
#     nb_site_act = n_distinct(rec_id[nb_contact > 0]),
#     nb_site_total = n_distinct(rec_id),
#     min_duree = min(duree_activite),
#     q10_duree = quantile(duree_activite, probs = 0.10),
#     q20_duree = quantile(duree_activite, probs = 0.20),
#     q25_duree = quantile(duree_activite, probs = 0.25),
#     q30_duree = quantile(duree_activite, probs = 0.30),
#     mediane_duree = median(duree_activite),
#     q75_duree = quantile(duree_activite, probs = 0.75),
#     q90_duree = quantile(duree_activite, probs = 0.90),
#     q98_duree = quantile(duree_activite, probs = 0.98),
#     q99_duree = quantile(duree_activite, probs = 0.99),
#     min_contacts = min(nb_contact),
#     q10_contacts = quantile(nb_contact, probs = 0.10),
#     q20_contacts = quantile(nb_contact, probs = 0.20),
#     q25_contacts = quantile(nb_contact, probs = 0.25),
#     q30_contacts = quantile(nb_contact, probs = 0.30),
#     mediane_contacts = median(nb_contact),
#     q75_contacts = quantile(nb_contact, probs = 0.75),
#     q90_contacts = quantile(nb_contact, probs = 0.90),
#     q98_contacts = quantile(nb_contact, probs = 0.98),
#     q99_contacts = quantile(nb_contact, probs = 0.99),
#     maximum_contacts = max(nb_contact)
#   )
#
# # Join all referentials -----
# referential <- bind_rows(ref_all,ref_groupes,ref_species)  %>%
#   relocate(groupe) %>%
#   mutate(groupe = if_else(groupe == "intermediaire","Espèces de vol intermédiaire",groupe)) %>%
#   mutate(groupe = if_else(groupe == "haut","Espèces de vol haut",groupe)) %>%
#   mutate(groupe = if_else(groupe == "bas","Espèces de vol bas",groupe))
#
# referential <- referential %>%
#   dplyr::filter(! groupe %in% c( "NoID", "NOID")) %>%
#   drop_na()
#
# # Save ----
#
# openxlsx::write.xlsx(referential,
#                      file = paste0("C:/Users/a.ravache/OneDrive - ouestam.fr/Documents/",
#                                    "Post-doc Concarneau/_ACTIVITE/Referentiel activite chiropteres nacelle/",
#                                    "referentiel_ouestam_2024/referential_nacelle_2024_",
#                                    paste(group_var_specific, collapse = "_"), ".xlsx"))











