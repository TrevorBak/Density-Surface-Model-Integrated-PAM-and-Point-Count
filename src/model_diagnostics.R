#For specifying saving figures to graphs folder
output_dir <- "graphs"

diag_df <- combined_df |>
  mutate(resid = residuals(DSM.integrated),
         fitted = fitted(DSM.integrated),
         source = ifelse(y[,2] == 1, "Dens", "Count"))

diag_qq <- ggplot(data = diag_df, aes(sample = resid)) + 
  geom_qq()+
  theme_minimal()+
  geom_abline(slope = 1,intercept = 0)+
  facet_wrap(~source, scales= "free_y")

print(diag_qq)

if (save_figures == TRUE) {
# Save the PNG file with the full path
png(file = file.path(output_dir, paste0(species, "_GAM_Integrated_QQPlot.png")),
    width = 9, height = 6, units = "in", res = 800, pointsize = 12)
  print(diag_qq)
  dev.off()
}


diag_hetero <- ggplot(data = diag_df,
                      aes(x = fitted, y= resid)) + 
  geom_point()+
  geom_hline(yintercept = 0, linetype=2)+
  facet_wrap(~source, scales= "free")

print(diag_hetero)


if (save_figures == TRUE) {
  # Save the PNG file with the full path
  png(file = file.path(output_dir, paste0(species, "_GAM_Integrated_ResidsVsFitted.png")),
      width = 9, height = 6, units = "in", res = 800, pointsize = 12)
  print(diag_hetero)
  dev.off()
}

#Redundant with second plot
# diag_spatial <- ggplot(data = diag_df, 
#                        aes(x = Easting, y= Northing, color = resid))+
#   geom_point(size=2)+
#   scale_color_gradient2(low="blue",high="red")+
#   facet_wrap(~source) +
#   theme_bw()
# 
# print(diag_spatial)


plot(bnd)

diag_df$Source = diag_df$source

diag_df = diag_df |>
  mutate(Source = case_when(
    Source == "Count" ~ "Point Count",
    Source == "Dens" ~ "Call Densities"
  ))


diag_df$Source = as.factor(diag_df$Source)

diag_df$Source = factor(diag_df$Source, levels = c("Point Count", "Call Densities"))
#df$region <- factor(df$region, levels=c('A', 'E', 'D', 'C', 'B'))


levels(diag_df$Source)

shape_manual = c(2, 19)

if (species == "MAAL"){
diag_spatial2 <- ggplot(data = diag_df, 
                        aes(x = Easting, y= Northing, color = resid, shape = Source, size=Source))+
  geom_point() +
  geom_sf(data=bnd$geometry, color = "black", fill = NA, inherit.aes = FALSE) +
  scale_color_gradient2(low="blue",high="red")+
  scale_shape_manual(values=shape_manual) +
  labs(color = "Residuals") +
  theme_bw() +
  theme(
        axis.text.x=element_blank(),
        axis.text.y=element_blank(),
        axis.ticks=element_blank(),
        axis.title.x=element_blank(),
        axis.title.y=element_blank()) 
}



if (species == "HAAM"){
  diag_spatial2 <- ggplot(data = diag_df, 
                          aes(x = Easting, y= Northing, color = resid, shape = Source, size=Source))+
    geom_point() +
    geom_sf(data=bnd$geometry, color = "black", fill = NA, inherit.aes = FALSE) +
    scale_color_gradient2(low="blue",high="red")+
    scale_shape_manual(values=shape_manual) + 
    theme_bw() +
    theme(legend.position = "none",
      axis.text.x=element_blank(),
      axis.text.y=element_blank(),
      axis.ticks=element_blank(),
      axis.title.x=element_blank(),
      axis.title.y=element_blank())
}

# p1 <- p0 +
#   geom_point(data=xy,aes(x=long,y=lat,colour = Dataset, shape = Dataset, size = Dataset)) + 
#   scale_color_manual(values=pt_colors) + 
#   scale_shape_manual(values=shapes) + 

#GGplot gives a warning about using size for a discrete variable which isn't relevant
suppressWarnings(print(diag_spatial2))

if (save_figures == TRUE) {
  # Save the PNG file with the full path
  png(file = file.path(output_dir, paste0(species, "_GAM_Integrated_Spatial_Resids.png")),
      width = 9, height = 6, units = "in", res = 800, pointsize = 12)
  suppressWarnings(print(diag_spatial2))
  dev.off()
}

if (save_figures == TRUE) {
  # Save the PNG file with the full path
  png(file = file.path(output_dir, paste0(species, "_GAM_Integrated_Model_Check.png")),
      width = 9, height = 6, units = "in", res = 800, pointsize = 12)
  par(mfrow = c(2,2))
  gam.check(DSM.integrated)
  dev.off()
  par(mfrow = c(1,1))
}
# 
# plot(DSM.integrated, scheme=2, shade = TRUE, select=1, asp = 1)
# 


# combine spatial_resids panels into one graphic
# Save the HAAM_GAM_Integrated_Spatial_Resids object to a file
#saveRDS(diag_spatial2, file = "HAAM_diag_spatial2.rds")
# Restore the object once the MAAL_Analysis report was run
#diag_spatial2_haam <- readRDS(file = "HAAM_diag_spatial2.rds")

 png(file = file.path(output_dir, "HAAM_MAAL_GAM_Integrated_Spatial_Resids.png"),
     width = 6, height = 2.75, units = "in", res = 800, pointsize = 12)
 diag_spatial2_haam + diag_spatial2 + plot_layout(nrow = 1, byrow = FALSE)
 dev.off()

# plot of estimated model terms
if (save_figures == TRUE) {
  # Save the PNG file with the full path
  png(file = file.path(output_dir, paste0(species, "_GAM_Integrated_Fit.png")),
    width = 6, height = 6, units = "in", res = 800, pointsize = 12)
  par(mfrow = c(2,2))
  plot(DSM.integrated, select=1, se=T, main=NA)
  plot(DSM.integrated, select=2, se=T, main=NA)
  plot(DSM.integrated, scheme=2, shade = TRUE, select=3, asp = 1)
  dev.off()
  par(mfrow = c(1,1))
}


# evaluate if correlation remains in the model fitted to the residuals
if (Run_model == TRUE){
  DSM.resids <- gam(resid ~ s(Easting, bs="tp", k = k_spatial) +
                      s(Northing, bs="tp", k = k_spatial) + 
                      ti(Easting, Northing, bs="tp", k = c(k_spatial, k_spatial)) +
                      source,
                    family = gaussian(link = "identity"),
                    select = TRUE,
                    method = "REML",
                    data = diag_df)
  summary(DSM.resids)
  
  # Combine species name and model name dynamically
  file_name <- paste0(species, "_DSM.resids.RData")
  
  output_folder = "diagnostics"
  # Full file path
  file_path <- file.path(output_folder, file_name)
  
  # Save the object
  save(DSM.resids, file = file_path)
  
  # Verify the file was saved
  print(paste("File saved to:", file_path))
}

par(mfrow = c(2,2))
gam.check(DSM.resids)
par(mfrow = c(1,1))

if (save_figures == TRUE) {
  # Save the PNG file with the full path
  png(file = file.path(output_dir, paste0(species, "_GAM_Model_Check_Fitted_Residuals.png")),
      width = 6, height = 6, units = "in", res = 800, pointsize = 12)
  par(mfrow = c(2,2), bty = "L")
  plot(DSM.resids, scheme=2, shade = TRUE, se = F, select=1, ylim = c(-0.002,0.002))
  plot(DSM.resids, scheme=2, shade = TRUE, se = F, select=2, ylim = c(-0.002,0.002))
  plot(DSM.resids, scheme=2, shade = TRUE, select=3, asp = 1)
  dev.off()
  par(mfrow = c(1,1))
}

plot(DSM.integrated)

par(mfrow = c(2,2))
plot(DSM.integrated, scheme=2, shade = TRUE, select=1, asp = 1)
plot(DSM.integrated, scheme=2, shade = TRUE, select=2, asp = 1)
plot(DSM.integrated, scheme=2, shade = TRUE, select=3, asp = 1)
par(mfrow = c(1,1))

