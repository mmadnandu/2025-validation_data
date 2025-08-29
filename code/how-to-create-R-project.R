######################################################
#-----------------------------------------------------
#-----------------------------------------------------
# how to create a standardized R project folder
# Author: Md Mohiuddin Adnan
#-----------------------------------------------------
#-----------------------------------------------------
######################################################


# 1.--------------------------------------------------
# create .Rproj, R, .Rproj.user, .gitignore files
# install.packages("usethis")
library(usethis)
usethis::create_project("/projects/cshcd/kern24/s213735.Proton/Adnan/Project_2_Delirium_Screening_Algorithm/2025-validation_data")

# ----------------------------------------------------

# 2.--------------------------------------------------
# initiate renv for project specific environment
renv::init()
# ----------------------------------------------------


# 3.--------------------------------------------------
# create all relavent folders
usethis::use_directory("cronjobs")
usethis::use_directory("data")
usethis::use_directory("reports")
usethis::use_directory("results")
# ----------------------------------------------------

# 4.--------------------------------------------------
# git and github configuration
usethis::use_git()
# -------------(run in terminal)
usethis::use_github()
# usethis::create_github_token() # keep this token in .env file
# ----------------------------------------------------

# 5.--------------------------------------------------
# create README.md
usethis::use_readme_md()
# ----------------------------------------------------
