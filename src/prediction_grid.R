#Finish setting up prediction grid based on time period selected
Filt_points_ARU = Filt_points_ARU |> st_as_sf(coords = c("Easting","Northing"), remove = FALSE, crs = study_crs) 

#Filt_Obs_ARU = Filt_Obs_ARU |> st_as_sf(coords = c("Easting","Northing"), remove = FALSE, crs = study_crs) 

pred.sa <- pred.grid %>%
  st_centroid() %>%
  st_as_sf() %>%
  mutate(Easting = st_coordinates(.)[,1],
         Northing = st_coordinates(.)[,2],
         nu = 1,
         aru_nearest_dist = unlist(st_nn(., Filt_points_ARU,
                                         sparse = FALSE,
                                         k = 1, 
                                         returnDist = TRUE)$dist))


pred.sa_ARU = pred.sa |> 
  mutate(source = "Dens",
         y = 1)

pred.sa_Count = pred.sa |> 
  mutate(source = "Count",
         y =2 )

#%T>% pipe lets us print out intermediate results during this 
pred.compare = rbind(pred.sa_ARU, pred.sa_Count) %T>%
  str(.) %>%
  filter(aru_nearest_dist < 700) %T>%
  str(.) 

#Run prediction grid
pred.compare[, c("fit_comb", "se_comb")] <- predict.gam(DSM.integrated, 
                                                        newdata = pred.compare, 
                                                        se.fit=TRUE,
                                                        type="link") 


pred.compare[, c("fit_ind", "se_ind")] <- predict.gam(DSM.independant, 
                                                      newdata = pred.compare, 
                                                      se.fit=TRUE,
                                                      type="link")

#Confidence Intervals for Psi
#Couldn't figure out how to manually extract unfortunately, will be species specific
if(species == "HAAM"){
exp(-2.89796 - 0.2 )
exp(-2.89796  +c(-0.2, 0.2 ))
exp(-2.89796  +1.96*0.08111*c(-1,1))
exp(-2.89796  +1.96*0.08111*c(-1,1)) %>%round(2)
exp(-2.89796  +1.96*0.08111*c(-1,1)) %>%round(3)
exp(-2.89796  +1.96*0.08111*c(-1,0,1)) %>%round(3)


a =exp(-2.89796  +1.96*0.08111*c(-1,0,1)) %>%round(3)
#Expected number of individuals per 8 minutes for call density of 1
1/a
}


#Confidence Intervals for Psi
if(species == "MAAL"){
exp(-3.5753 - 0.2 )
exp(-3.5753  +c(-0.2, 0.2 ))
exp(-3.5753  +1.96*0.1489*c(-1,1))
exp(-3.5753  +1.96*0.1489*c(-1,1)) %>%round(2)
exp(-3.5753  +1.96*0.1489*c(-1,1)) %>%round(3)
exp(-3.5753  +1.96*0.1489*c(-1,0,1)) %>%round(3)


a =exp(-3.5753  +1.96*0.1489*c(-1,0,1)) %>%round(3)
}

pred.compare <- pred.compare %>%
  group_by(source) %>%
  mutate(fit_comb_scale = scale(fit_comb),
         fit_ind_scale = scale(fit_ind),
         se_comb_scale = se_comb/sd(fit_comb),
         se_ind_scale = se_ind/sd(fit_ind))

print(pred.compare |> 
  group_by(source) |>
  summarize(
    mean(se_ind_scale),
    sd(se_ind_scale),
    min(se_ind_scale),
    max(se_ind_scale)
  ))

print(paste("Mean SE Integrated Model =", mean(pred.compare$se_comb_scale)))
print(paste("SD of SE Integrated Model =", sd(pred.compare$se_comb_scale)))
print(paste("Min SE Integrated Model =", min(pred.compare$se_comb_scale)))
print(paste("Max SE Integrated Model =", max(pred.compare$se_comb_scale)))

label_names <- list(
  'Count'="Point Count",
  'Dens'="Passive Acoustic \nMonitoring"
)

custom_labeller <- function(variable,value){
  return(label_names[value])
}

#So going to need one long dataset with specification of which model is being used


compare_map <- ggplot(data = pred.compare,
                      aes(Easting, Northing))+
  facet_grid(~source, labeller = custom_labeller) +
  theme_bw() + 
  coord_equal() +
  geom_polygon(data = sa_boundary,  fill = NA, color ="black") +
  theme(
    axis.text.x=element_blank(),
    axis.text.y=element_blank(),
    axis.ticks=element_blank(),
    axis.title.x=element_blank(),
    axis.title.y=element_blank()) 

All_Points_DS_2022 = All_Points_DS_2022 |> rename(
  Easting = UTM_X, Northing = UTM_Y
)

All_Points_DS_2022 = All_Points_DS_2022 |> filter(
  surarea == "Kipahula"
)

compare_fit_indiv_map <- compare_map + 
  geom_tile(aes(fill = fit_ind_scale)) + 
  geom_point(data = Filt_Obs_ARU, size=2) +
  geom_point(data = All_Points_DS_2022, size =1, shape =2)+
  labs(fill='Scaled \nDensities') +
  scale_fill_gradient2(midpoint = 0) 

print(compare_fit_indiv_map)

if (save_figures == TRUE) {
  # Save the PNG file with the full path
  png(file = file.path(output_dir, paste0(species, "_Densities_Individual_Smoothers.png")),
      width = 9, height = 6, units = "in", res = 800, pointsize = 12)
  print(compare_fit_indiv_map)
  dev.off()
}

compare_se_ind_map <- compare_map +
  geom_tile(aes(fill = se_ind_scale)) +
  geom_point(data = Filt_Obs_ARU, size = 2) +
  geom_point(data = All_Points_DS_2022, size =1, shape =2)+
  labs(fill='Scaled SE') +
  scale_fill_viridis_c()

print(compare_se_ind_map )

if (save_figures == TRUE) {
  # Save the PNG file with the full path
  png(file = file.path(output_dir, paste0(species, "_SE_Individual_Smoothers.png")),
      width = 9, height = 6, units = "in", res = 800, pointsize = 12)
  print(compare_se_ind_map )
  dev.off()
}

compare_fit_comb_map <- compare_map + 
  facet_grid()+
  geom_tile(aes( fill = fit_comb_scale)) + 
  geom_point(data = Filt_Obs_ARU, size=2)+
  geom_point(data = All_Points_DS_2022, size =1, shape =2)+
  labs(fill='Scaled \nDensities') +
  scale_fill_gradient2(midpoint = 0)

print(compare_fit_comb_map)

if (save_figures == TRUE) {
  # Save the PNG file with the full path
  png(file = file.path(output_dir, paste0(species, "_Densities_Integrated_Smoothers.png")),
      width = 9, height = 6, units = "in", res = 800, pointsize = 12)
  print(compare_fit_comb_map)
  dev.off()
}



compare_se_comb_map <- compare_map +
  facet_grid()+
  geom_tile(aes(fill = se_comb_scale)) +
  geom_point(data = Filt_Obs_ARU, size = 2) +
  geom_point(data = All_Points_DS_2022, size =1, shape =2)+
  labs(fill='Scaled SE') +
  scale_fill_viridis_c()

print(compare_se_comb_map )

if (save_figures == TRUE) {
  # Save the PNG file with the full path
  png(file = file.path(output_dir, paste0(species, "_SE_Integrated_Smoothers.png")),
      width = 9, height = 6, units = "in", res = 800, pointsize = 12)
  print(compare_se_comb_map )
  dev.off()
}

compare_indiv_map <- compare_fit_indiv_map/compare_se_ind_map +
  patchwork::plot_layout(axes = "collect")

print(compare_indiv_map)

if (save_figures == TRUE) {
  # Save the PNG file with the full path
  png(file = file.path(output_dir, paste0(species, "_Compare_Densities_Individual_Smoothers.png")),
      width = 6, height = 6, units = "in", res = 800, pointsize = 12)
  print(compare_indiv_map)
  dev.off()
}

compare_comb_map <- compare_fit_comb_map + compare_se_comb_map +
  patchwork::plot_layout(axes = "collect")

print(compare_comb_map)

if (save_figures == TRUE) {
  # Save the PNG file with the full path
  png(file = file.path(output_dir, paste0(species, "_Compare_Densities_Integrated_Smoothers.png")),
      width = 6, height = 2.75, units = "in", res = 800, pointsize = 12)
  print(compare_comb_map)
  dev.off()
}

integrated_plots = compare_fit_comb_map / compare_se_comb_map
#6 plot figure----
#Create a 3x2 figure. Try to get onto same scale. 
#just make a long dataset, that will put everything onto the same
#legend scale

pred.compare_integrated = pred.compare

#Run prediction grid
pred.compare_integrated[, c("fit", "se")] <- predict.gam(DSM.integrated, 
                                                         newdata = pred.compare_integrated, 
                                                         se.fit=TRUE,
                                                         type="link") 

pred.compare_integrated = pred.compare_integrated |> mutate(model = "Integrated")

pred.compare_independant = pred.compare
pred.compare_independant[, c("fit", "se")] <- predict.gam(DSM.independant, 
                                                          newdata = pred.compare, 
                                                          se.fit=TRUE,
                                                          type="link")
pred.compare_independant = pred.compare_independant |> mutate(model = 
                                                                case_when(
                                                                  source == "Dens" ~ "Passive Acoustic Monitoring",
                                                                  source == "Count" ~ "Point Count"
                                                                ))

pred_compare_long = rbind(pred.compare_integrated, pred.compare_independant)

table(pred_compare_long$model)

pred_compare_long <- pred_compare_long %>%
  group_by(source) %>%
  mutate(fit_scale = scale(fit),
         se_scale = se/sd(se))


pred_compare_long$model = factor(pred_compare_long$model, 
                                 levels = c("Point Count",
                                            "Passive Acoustic Monitoring",
                                            "Integrated"))

compare_map_long <- ggplot(data = pred_compare_long,
                      aes(Easting, Northing)) +
  facet_grid(~model) +
  theme_bw() + 
  coord_equal() +
  geom_polygon(data = sa_boundary,  fill = NA, color ="black") +
  theme(
    axis.text.x=element_blank(),
    axis.text.y=element_blank(),
    axis.ticks=element_blank(),
    axis.title.x=element_blank(),
    axis.title.y=element_blank()) 


compare_fit_indiv_map_long <- compare_map_long + 
  geom_tile(aes(fill = fit_scale)) + 
  geom_point(data = Filt_Obs_ARU, size=2) +
  geom_point(data = All_Points_DS_2022, size =1, shape =2)+
  labs(fill='Scaled \nDensities') +
  scale_fill_gradient2(midpoint = 0) 

compare_se_ind_map_long <- compare_map_long +
  geom_tile(aes(fill = se_scale)) +
  geom_point(data = Filt_Obs_ARU, size = 2) +
  geom_point(data = All_Points_DS_2022, size =1, shape =2)+
  labs(fill='Scaled SE') +
  scale_fill_viridis_c()

compare_all <- compare_fit_indiv_map_long/compare_se_ind_map_long 

print(compare_all)

if (save_figures == TRUE) {
  # Save the PNG file with the full path
  png(file = file.path(output_dir, paste0(species, "_Compare_Densities_All.png")),
      width = 9, height = 7, units = "in", res = 800, pointsize = 12)
  print(compare_all)
  dev.off()
}

# combine integrated_smoothers panels into one graphic
# Save the _Compare_Densities_Integrated_Smoothers object to a file
# saveRDS(compare_comb_map, file = "HAAM_compare_comb_map.rds")
# Restore the object once the MAAL_Analysis report was run
#compare_comb_map_haam <- readRDS(file = "HAAM_compare_comb_map.rds")

png(file = file.path(output_dir, "HAAM_MAAL_Compare_Densities_Integrated_Smoothers.png"),
    width = 6, height = 4, units = "in", res = 800, pointsize = 12)
compare_comb_map_haam / compare_comb_map + plot_layout(nrow = 2, byrow = TRUE)
dev.off()
