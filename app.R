rm(list = ls())

# Packages
library(shiny)
library(shinyBS)
library(bslib)
library(MCMCpack)
library(rhandsontable)
library(shinyalert)
library(shinyWidgets)
library(shinyjs)
library(thematic)

# Set working directory to the folder containing this app.R
setwd(dirname(rstudioapi::getSourceEditorContext()$path))
r_bestanden <- list.files("R", pattern = "\\\\.R$", full.names = TRUE)
invisible(lapply(r_bestanden, source))

shinyApp(ui = ui, server = server)
