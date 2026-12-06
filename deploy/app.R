# Entry point for hosting ancestree as a web app.
#
# shinyapps.io / Posit Connect (package installed from GitHub):
#   remotes::install_github("<your-github-user>/ancestree")
#   rsconnect::deployApp("deploy", appName = "ancestree")
#
# Shiny Server / Docker: copy this file into the app directory.
options(ancestree.mailto = Sys.getenv("ANCESTREE_MAILTO", ""))
ancestree::ancestree_app()
