rm(list = ls())

#packages <- c(
#  "shiny",
#  "shinyBS",
#  "bslib",
#  "MCMCpack",
#  "rhandsontable",
#  "shinyalert", 
#  "shinyWidgets",
#  "shinyjs",
#  "thematic"
#)

#for (pkg in packages) {
#  if (!requireNamespace(pkg, quietly = TRUE)) {
#    install.packages(pkg, repos = "https://cloud.r-project.org")
#  }
#  if (!library(pkg, character.only = TRUE, logical.return = TRUE)) {
#    stop(paste("Package could not be loaded:", pkg))
#  }
#}


library(shiny)
library(shinyBS)
library(bslib)
library(MCMCpack)
library(rhandsontable)
library(shinyWidgets)
library(shinyalert)
library(shinyjs)
library(thematic)

# Load all functions from R/ folder
invisible(lapply(list.files("R", pattern = "\\.R$", full.names = TRUE), source))

shinyApp(ui = ui, server = server)

