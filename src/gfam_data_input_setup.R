
#rename for clarity
ARU_DSM_Input = Filt_Obs_ARU
DS_DSM_Input = CountData

head(ARU_DSM_Input)
head(DS_DSM_Input)


ARU_DSM_Input.simple = ARU_DSM_Input |> select(
  callden, Easting, Northing
) |> add_column(
  family_id = 1
)

CountData.simple = CountData |> select(
  Count, Easting, Northing
)|> add_column(
  family_id = 2
)


##ARU data setup----

#Create empy df with correct list setup
y_matrix_ARU <- matrix(nrow = nrow(ARU_DSM_Input.simple), ncol = 2)
colnames(y_matrix_ARU) <- c("y", "fin")  # Assign column names to the matrix

Combined_df_ARU = data.frame(
  y = I(y_matrix_ARU)
)

Combined_df_ARU = cbind(Combined_df_ARU, ARU_DSM_Input.simple)

#Move response data into list
Combined_df_ARU$y[, "y"] <- Combined_df_ARU$callden
Combined_df_ARU$y[, "fin"] <- Combined_df_ARU$family_id

#cleanup
Combined_df_ARU = Combined_df_ARU |> select(
  -callden, -family_id
) |> add_column(nu = nu)

# 

##Count data setup----
#Need to make dfs being combined same # of rows

#combined_rowcount = nrow(Obs.aru.simple) + nrow(CountData.simple)
y_matrix_Count <- matrix(nrow = nrow(CountData.simple), ncol = 2)
colnames(y_matrix_Count) <- c("y", "fin")  # Assign column names to the matrix

Combined_df_Count = data.frame(
  y = I(y_matrix_Count)
)

Combined_df_Count = cbind(Combined_df_Count, CountData.simple)

#Move response data into list
Combined_df_Count$y[, "y"] <- Combined_df_Count$Count
Combined_df_Count$y[, "fin"] <- Combined_df_Count$family_id

#cleanup
Combined_df_Count = Combined_df_Count |> select(
  -Count, -family_id
) |> add_column(nu = nu)


combined_df = rbind(Combined_df_ARU, Combined_df_Count) |>
  mutate(source = ifelse(y[,2] == 1, "Dens", "Count"))

combined_df$source = as.factor(combined_df$source)
