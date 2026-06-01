#Points in database are a bit off for UTMs. Replacing those UTMs with a more recent 
#version with corrected UTMs

All_Points_DS_2022 = All_Points_DS_2022 |> select(-utmX, -utmY)

All_Points_DS_2022 = All_Points_DS_2022 |> mutate(ID = str_c(tran, sta, sep = "-"))

All_Points_DS_2022 = All_Points_DS_2022 |> filter(surarea == "Kipahula")

DS_Points_GIS_Corrected = DS_Points_GIS_Corrected |> select(UTM_X, UTM_Y, ID)

All_Points_DS_2022 = left_join(All_Points_DS_2022, DS_Points_GIS_Corrected)


Species_Obs_DS <- All_Obs_DS %>%
  filter(ALPHACODE %in% species )

# get counts and combine datasets
# several points were counted twice during the 2022 survey; use group_by and slice_min to select the first count
CountData <- Species_Obs_DS %>%
  filter(DISTANCE <= w) %>%
  group_by(SAMPLINGNO) %>%
  tally() %>%
  rename(Count = n) %>%
  ungroup() %>%
  right_join(All_Points_DS_2022, by = c("SAMPLINGNO")) %>%
  select(Region.Label, SAMPLINGNO, surarea, Date, tran, sta, 
         X = UTM_X, Y = UTM_Y, Count) %>%
  mutate(Count = replace_na(Count, 0)) %>%
  mutate(nu = nu) %>%
  filter(Region.Label == 2022,
         surarea == "Kipahula") %>%
  group_by(tran, sta) %>%
  slice_min(SAMPLINGNO) %>%
  ungroup() %>%
  select(Region.Label, surarea, tran, sta, Date, Easting = X, Northing = Y, Count, nu) %>%
  arrange(Region.Label, tran, sta)
# 20240801 drop the single point from random transect 51 as the sample was outside the weather conditions; Lauren Smith pers comm
CountData <- CountData[!(CountData$tran==51009),]

