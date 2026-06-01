# Build the model integrated
if (Run_model == TRUE){
DSM.integrated <- gam(y ~ s(Easting, bs="tp", k = k_spatial) +
                        s(Northing, bs="tp", k = k_spatial) + 
                        ti(Easting, Northing, bs="tp", k = c(k_spatial, k_spatial)) +
                        source + 
                        offset(log(nu)),
                      family = gfam(list(tw, tw)),
                      select = TRUE,
                      method = "REML",
                      data = combined_df)
summary(DSM.integrated)
par(mfrow = c(2,2))
gam.check(DSM.integrated)
par(mfrow = c(1,1))

# Combine species name and model name dynamically
file_name <- paste0(species, "_DSM.integrated.RData")

output_folder = "models"
# Full file path
file_path <- file.path(output_folder, file_name)

# Save the object
save(DSM.integrated, file = file_path)

# Verify the file was saved
print(paste("File saved to:", file_path))
}


if (Run_model == FALSE){
  # Combine species name and model name dynamically
  file_name <- paste0(species, "_DSM.integrated.RData")
  
  output_folder = "models"
  # Full file path
  file_path <- file.path(output_folder, file_name)
  load(file_path)
}

