

rm(list=ls())

library(ProjectTemplate)

load.project()

#Variable Setting----

species = "MAAL"

#Truncation distance and detection probability from previous  analysis
w <- 37
# Detection probabilities, averages
dp <- 0.1979264
study_crs <- "+proj=utm +zone=4"

# nu = w^2*pi*p-hat, where w = truncation distance
nu <- w^2*pi*dp


#Running analysis only for this time period
month = c("March", "April", "May")
year = 2022

#Number of basis factors (wiggliness) to use in gam modeling
k_spatial <- 15

#Specify whether to save figures to graph folder
save_figures = T

#Note model outputs are saved after being run to save on the time it takes to model.
#Change this variable to true if want to rerun model e.g. data has changed, want to check reproducibility, etc.
#Otherwise previously ran model will be loaded.

Run_model = T

#Data Cleaning----

#Species specific cleaning of DS data and setup for setup for running with gam and gfam
source("src/ds_data_processing_species_specfic.R")

#Species specific cleaning of aru data and setup for setup for running with gam and gfam
source("src/aru_data_processing_species_specfic.R")

#Species specific setup of data in one dataframe to match how gfam requires data setup
source("src/gfam_data_input_setup.R")

#Model selection


#Mbest

#GAM Models----

#Run independent model - separate smoother functions for each data source
source("src/gam_independent_smoothers.R")

#Run integrated model - one smoother for both data sources combined
source("src/gam_integrated_smoothers.R")

AIC(DSM.integrated, DSM.independant)

#Model Diagnostics----
#Generates the following plots and saves to folder 'graphs' if save_figures = TRUE
#All figures are for integrated model
# 1. QQ Plot by data source
# 2. Residual vs fitted by data source
# 3. Spatial residuals by data source
# 4. GAM.check model diagnostics 

#Use arrows in plotting window to flip through or go to 'graphs'

#Also generates output for gam.check

source("src/model_diagnostics.R")

#Predictiong Grid----
#Runs the prediction grid and then plots a series of graphs to compare densities and SEs
#between the integrated versus independant model.
#Also outputs SEs for individual smoothers and integrated smoother for paper.
source("src/prediction_grid.R")

#Peform z test comparing se of individual smoothers to integrated
source("src/Z_Test.R")


