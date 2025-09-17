#____________________________________________#
#-----    REFERENTIAL - FORMATTING      -----# 
#____________________________________________# 

# library --------
require(tidyverse)
require(openxlsx)
require(stringi)
library(readr)
require(lubridate)

Sys.setlocale("LC_TIME", "English")

# Import data ----

# Specify the custom locale with comma as decimal point
custom_locale <- readr::locale(decimal_mark = ",")

# meta <- read.xlsx("C:/Users/a.ravache/OneDrive - ouestam.fr/Documents/Post-doc Concarneau/_ACTIVITE/reports_2023/_parc_coord_recording_start_end/parc_coord_recording_start_end.xlsx") %>%
#   rename(id = location_name) %>%
#   select(c(id, region, start_date_2022, end_date_2022, start_date_2023, 
#            end_date_2023, Latitude, Longitude)) %>%
#   mutate(
#     Latitude = as.numeric(Latitude),
#     Longitude = as.numeric(Longitude),
#     start_date_2022 = convertToDate(start_date_2022),
#     end_date_2022 = convertToDate(end_date_2022),
#     start_date_2023 = convertToDate(start_date_2023),
#     end_date_2023 = convertToDate(end_date_2023)
#   )
  

# import activity data 

act22 <- readRDS(paste0("C:/Users/a.ravache/OneDrive - ouestam.fr/Documents/",
                         "Post-doc Concarneau/R_DATA/inputs/activite/",
                         "data_act_meteo_nacelle_2022.rds"))

act23 <- readRDS(paste0("C:/Users/a.ravache/OneDrive - ouestam.fr/Documents/",
                         "Post-doc Concarneau/R_DATA/inputs/activite/",
                         "data_act_meteo_nacelle_2023.rds"))

act21 <- readRDS(paste0("C:/Users/a.ravache/OneDrive - ouestam.fr/Documents/",
                        "Post-doc Concarneau/R_DATA/inputs/activite/",
                        "data_act_meteo_nacelle_2020_2021.rds"))

# bind both dataframe by the common columns ----

common_columns <- intersect(names(act21), names(act23))

act21 <- act21 %>%
  select(all_of(common_columns))

data <- bind_rows(
  act21,
  act22,
  act23
  )

# Save ----
saveRDS(data, file=
          paste0("C:/Users/a.ravache/OneDrive - ouestam.fr/Documents/",
                 "Post-doc Concarneau/R_DATA/inputs/activite/",
                 "act_chiro_nacelle_2020-2023.rds"))


# Summary of data used for referential -----

data <- readRDS(paste0("C:/Users/a.ravache/OneDrive - ouestam.fr/Documents/",
               "Post-doc Concarneau/R_DATA/inputs/activite/",
               "act_chiro_nacelle_2020-2023.rds"))

data <- data %>%
  mutate(id = paste0(rec_id,"_",year(sample_date)))
  

num_reg <- data %>%
  mutate(year = year(sample_date)) %>%
  select(region, rec_id, year) %>%
  unique() %>%
  group_by(region,year) %>%
  summarise(n = n())

openxlsx::write.xlsx(num_reg, file = "C:/Users/a.ravache/OneDrive - ouestam.fr/Documents/Post-doc Concarneau/_ACTIVITE/Referentiel activite chiropteres nacelle/referentiel_ouestam_2024/Activity data summary.xlsx")


res_reg <- data %>%
  group_by(region, rec_id, start_date, end_date, latitude, longitude) %>%
  summarise(n_calls = n(),
            missing_temp = sum(is.na(temp)),
            missing_wind = sum(is.na(wind))) %>%
  mutate(recording_length = as.numeric(difftime(end_date, start_date, units = "days"))) 
  
openxlsx::write.xlsx(res_reg, file = "C:/Users/a.ravache/OneDrive - ouestam.fr/Documents/Post-doc Concarneau/_ACTIVITE/Referentiel activite chiropteres nacelle/referentiel_ouestam_2024/Activity data summary.xlsx")








