##########################################################################
# Año Nuevo Pinniped Carcass Cameras #####################################
# Author: Frankie Gerraty (frankiegerraty@gmail.com; fgerraty@ucsc.edu) ##
##########################################################################
# Script 00: Console Prep ################################################
#-------------------------------------------------------------------------

# Load packages
packages <- c("tidyverse", "glmmTMB", "DHARMa", "overlap", "activity", "vegan",
              "emmeans", "sf", "rnaturalearth", "rnaturalearthdata", 
              "ggspatial", "ggthemes")

pacman::p_load(packages, character.only = TRUE); rm(packages)


