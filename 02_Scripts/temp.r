library(DBI)
library(odbc)

library(dplyr)
library(lubridate)
library(janitor)
library(tidyr)
library(ggplot2)
library(scales)
library(shiny)
library(fidelistools)

con <- dbConnect(odbc(),
  Driver   = "ODBC Driver 17 for SQL Server",
  Server   = "Lon-sqlp-v005",
  Database = "SpaceTrax_Data",
  Trusted_Connection = "Yes"
)

sql <- "SELECT [Seradata Spacecraft ID], [Spacecraft Name], [Launch Date], [Bus Type], [Bus Family],
               [Bus Manufacturer], [Prime Manufacturer], [Is Active], [Inactive Date], [Design Life (days)],
               [Orbit Category], [Bus Manufacturer Country], [Number Of Humans Carried],
               [Underlying Cause], [Event Remarks]
        FROM [dbo].[tbl_SpaceCraft];"

SpaceCraft <- dbGetQuery(con, sql) %>%
  dplyr::filter(`Launch Date` < lubridate::today())

dbDisconnect(con)
