


#Standardize to names used in rest of scripts
All_Points_DS = DS_Points
# Observation data
All_Obs_DS = DS_Observations

#File with MAAL call densities contains all point information
Points_ARU = ARU_Points

#This file contains all observations but no GIS info
All_Obs_ARU = ARU_HAAM_MAAL_Obs


#Data Cleaning DWS----
All_Points_DS <- All_Points_DS %>%
  mutate(Sample.Label = row_number())

# simplify the datasets for GAMs
All_Points_DS <- All_Points_DS  %>%
  mutate(Region.Label = Year,
         Area = 0) %>%
  select(Region.Label, Area, SURVEYNO, SAMPLINGNO, 
         Date = OBSVDATE, Year, surarea = SURVEYAREA,
         tran = TRANSECT, sta = STATION, utmX = EASTING, utmY = NORTHING,
         Sample.Label)

All_Points_DS_2022 <- All_Points_DS  %>%
  dplyr::filter(Year == 2022)


#Data Cleaning ARU----



#Only using this for point GIS data
Points_ARU = Points_ARU |>
  select(Year, Grid, X, Y)

All_points_ARU = All_Obs_ARU |>
  distinct(Year, Month, Grid, .keep_all = TRUE) |>
  left_join(Points_ARU, by = join_by(Grid, Year)) |>
  mutate(Sample.Label = row_number()) |>
  select(Year, Month, Grid, X, Y, Site)


# 
# All_Points_ARU <- All_Points_ARU %>%
#   #dplyr::filter(Year == 2022) %>%
#   dplyr::distinct_at(vars(Year, Grid, X, Y, HFBS.stn, HFBS.notes)) %>%
#   dplyr::arrange(Grid) %>%
#   dplyr::mutate(Sample.Label = row_number())

#Standardize species to abbreviation codes
All_Obs_ARU = All_Obs_ARU |> mutate(Species = case_when(
  Species == "Hawaii_Amakihi" ~ "HAAM",
  Species == "Maui_Alauahio" ~ "MAAL"
))


# 
# 
# #Filter to call densities at same time point as ds
# ARU_Points <- All_Obs_ARU %>%
#   # dplyr::distinct_at(vars(Year, Grid)) %>%
#   dplyr::arrange(Grid) %>%
#   dplyr::mutate(Sample.Label = row_number()) |>
#   rename(callden = MLE_Q)


