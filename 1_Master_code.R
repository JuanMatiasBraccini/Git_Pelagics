# Master code for running small and large pelagic analyses  ---------------
#note:

# Libraries ---------------
library(tidyverse)
library(readxl)
library(here)

# Set up paths  ---------------
handl_pelagic='M:/Fisheries Research/FinFish/Mackerel'
handl_out=file.path(handl_pelagic,'Outputs')

# Source functions ---------------
source(here("2_Auxiliary_functions.R"))

# Source data ---------------
Meta.data=fn_read_xlsx(path = file.path(handl_pelagic,'Large pelagic species details.xlsx'))

# Define global parameters ---------------
#Control meta data inspection
Show.metadata=FALSE


# Metadata ---------------
#Remove spaces in column names
Meta.data <- lapply(Meta.data, function(df) {
  names(df) <- make.names(names(df))
  df})

#Combine Biology headers
Meta.data[["Biology"]]=fn_clean.head(df=Meta.data[["Biology"]])

#Display meta data
if(Show.metadata)
{
  ps=fn.display.meta.data(Species=Meta.data$Species, Assessment=Meta.data$Assessment, Biology=Meta.data$Biology)
  ps$p1
  ggsave(file.path(handl_out,'Metadata','1.All species.tiff'),width = 5,height = 10,compression = "lzw")
  ps$p2
  ggsave(file.path(handl_out,'Metadata','2.Number of species by assessment type.tiff'),width = 6,height = 6,compression = "lzw")
  ps$p3
  ggsave(file.path(handl_out,'Metadata','3.Assessed species assessment level.tiff'),width = 6,height = 6,compression = "lzw")
  ps$p4
  ggsave(file.path(handl_out,'Metadata','4.Assessed species life history.tiff'),width = 10,height = 8,compression = "lzw")
  
}