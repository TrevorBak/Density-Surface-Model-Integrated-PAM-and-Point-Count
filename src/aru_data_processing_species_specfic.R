

#Filter to call densities at same time point as ds and select for species
Filt_Obs_ARU <- All_Obs_ARU %>%
  dplyr::filter(Year == year,
                Month %in% month,
                Species == species) %>%
  # dplyr::distinct_at(vars(Year, Grid)) %>%
  dplyr::arrange(Grid) %>%
  dplyr::mutate(Sample.Label = row_number()) |>
  rename(callden = MLE_Q)

#Filter points to same time period

Filt_points_ARU = All_points_ARU |>
  filter(Year == year,
         Month %in% month) 



# join with points data to assign xy to ARUs with data
Filt_Obs_ARU <- Filt_Obs_ARU %>%
  #Add spatial locations to the observations
  dplyr::right_join(Filt_points_ARU, by = join_by(Grid, Year, Site, Month)) %>%
  dplyr::select(ID, Species, Site, Grid, Year, Month, callden, 
                Low_Q, High_Q, Easting, Northing) 

#Points with no detections should have call densities of 0, not NA.

Filt_Obs_ARU = Filt_Obs_ARU |> replace_na(list(callden = 0))
