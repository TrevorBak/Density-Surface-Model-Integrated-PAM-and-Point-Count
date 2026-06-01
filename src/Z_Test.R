#do zedd test in this script
#update table in latex
#update text with new numbers
#add text or tell rick to add text on zedd test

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

precision_results = data.frame(Model = c("Integrated",
                                         "Point Count",
                                         "Passive Acoustic Monitoring"))



precision_results = pred.compare |> 
  group_by(source) |>
  summarize(
    mean_se = mean(se_ind_scale),
    sd_se = sd(se_ind_scale),
    min_se = min(se_ind_scale),
    max_se = max(se_ind_scale))

precision_results = st_drop_geometry(precision_results)

prec_hold = data.frame(source = "Integrated",
                       mean_se = mean(pred.compare$se_comb_scale),
                       sd_se = sd(pred.compare$se_comb_scale),
                       min_se = min(pred.compare$se_comb_scale),
                       max_se = max(pred.compare$se_comb_scale))


precision_results = rbind(prec_hold, precision_results)

precision_results$z_test_comparison = c("", "Integrated - Point Count", 
                                        "Integrated - PAM")

precision_results$diff_precision = c("", "", "")

#Calculate integrated - point count with indexing
precision_results[2, 7] = precision_results[2, 2] - precision_results[1, 2]



#Calculate integrated - pam with indexing
precision_results[3, 7] = precision_results[3, 2] - precision_results[1, 2]



precision_results$SE_precision = c("", "", "")

#Calculate se precision with indexing for point count
precision_results[2, 8] = sqrt(precision_results[2, 3] ^2 + precision_results[1, 3] ^2)


#Calculate se precision with indexing for point count
precision_results[3, 8] = sqrt(precision_results[3, 3] ^2 + precision_results[1, 3] ^2)

precision_results$diff_precision <- as.numeric(precision_results$diff_precision)
precision_results$SE_precision   <- as.numeric(precision_results$SE_precision)

precision_results$z_statistic = c("", "", "")

precision_results[2, 9] = ifelse(precision_results[2,2] < precision_results[1,2],
                                 precision_results[2,7] / precision_results[2,8],
                                 -1*(precision_results[2,7] / precision_results[2,8]))


precision_results[3, 9] = ifelse(precision_results[3,2] < precision_results[1,2],
                                 precision_results[3,7] / precision_results[3,8],
                                 -1*(precision_results[3,7] / precision_results[3,8]))

precision_results$z_statistic   <- as.numeric(precision_results$z_statistic)
precision_results$p_value = c("", "", "")

precision_results[2,10] = 2 * (pnorm(precision_results[2, 9]))

precision_results[3,10] = 2 * (pnorm(precision_results[3, 9]))


write.csv(precision_results, file.path("results", paste0(species, "_Z_Test.csv")))








    