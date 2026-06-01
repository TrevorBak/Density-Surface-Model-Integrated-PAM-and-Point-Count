# Density-Surface-Model-Integrated-PAM-and-Point-Count

Organization of the project has been structured to follow ProjectTemplate: http://projecttemplate.net/index.html

#-#-#-#-#-#-#-#-#-#-#-#- Folder Metadata #-#-#-#-#-#-#-#-#-#-
<br>
<br>


config - configures aspects of how the function load.project() is run. List of libraries used is in this file.

data - all data for the project. 

diagnostics - model diagnostic files.

graphs - all figures from analyses.

models - models stored as rdata objects due to length of time to run.

munge - data preporocessing scripts executed when load.project() is run.

reports - location of species specific analysis driver scripts.

src - source files that are called from the driver script. 

<br>
<br>
#-#-#-#-#-#-#-#-#-#-#-#- Quick Guide #-#-#-#-#-#-#-#-#-#-
<br>
<br>

1) Open the Maui_DSM_repo.rproject folder in main directory. 

2) Navigate to reports folder, open species of interest (MAAL = Maui Alauahio, HAAM = Hawaii Amakihi)

3) Run each line of code. Note that fitting the integrated models can take some time. 

4) After running every line of code, navigate to results and graphs folder for model outputs. 

