# Entry point for hosting ancestree as a web app.
#
# shinyapps.io / Posit Connect (package installed from GitHub):
#   remotes::install_github("Aaminvh/ancestree")
#   rsconnect::deployApp("deploy", appName = "ancestree")
#
# Shiny Server / Docker: copy this file into the app directory.
# Loaded explicitly so the hosting service installs them (they are only
# "Suggests" of the package).
library(shiny)
library(bslib)
library(DT)
library(readxl)
library(ancestree)

options(ancestree.mailto = Sys.getenv("ANCESTREE_MAILTO", ""))
ancestree::ancestree_app()
