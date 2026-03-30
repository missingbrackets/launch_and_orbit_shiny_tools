# Set working directory to project root
setwd("T:/Actuarial/Pricing/Space/03_Pricing/05_Tools/Seradata Shiny Tools")
cat("Current working directory:", getwd(), "\n")

# Activate renv (if needed)
source("renv/activate.R")

# Auto-launch browser
options(shiny.launch.browser = TRUE)

# Load and run app
library(shiny)
runApp("02_Scripts/shiny launch data extract.R")
