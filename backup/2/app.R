# Setting Working Directory
#setwd("D:/Software/R/LDL_C/Shiny/Tool")

# Loading Libraries
library(shiny)
library(shinythemes)
library(readxl)
library(haven)      
library(ggplot2)
library(tidyverse)
library(cowplot)
library(ggalt)
library(ggpubr)
library(geomtextpath)
library(DT)
library(dplyr)
library(shinyBS)
library(shinyjs)

# Settings
options(shiny.maxRequestSize= 30 * 1024^2)    ## To increase the limit of upload file to 30 MB


shinyApp(ui=ui, server = server)





























