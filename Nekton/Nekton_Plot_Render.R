# This script runs Analyses for Nekton Species Richness
# .png outputs are created and zipped into "output/Figures/NektonFigures.zip"
# Nekton_SpeciesRichness_Report.pdf is rendered using Nekton_SpeciesRichness.Rmd
library(knitr)
library(readr)
library(dplyr)
library(data.table)
library(utils)
library(rstudioapi)
library(lubridate)
library(ggplot2)
library(scales)
library(tidyr)
library(gridExtra)
# library(ggpubr)
library(scales)
library(stringr)

# Gets directory of this script and sets it as the working directory
wd <- dirname(getActiveDocumentContext()$path)
setwd(wd)

# Create sample location maps? (for MA Report Generation & Atlas)
create_maps <- TRUE

source("../../seacar_data_location.R")

#Set output directory
out_dir <- "output"

#This script is designed to only determine species richness from the Nekton presence data
param_name <- "Presence/Absence"

#Loads data file with list on managed area names and corresponding area IDs and short names
MA_All <- SEACAR::ManagedAreas

# Load in figure captions
figureCaptions <- SEACAR::FigureCaptions

#Gets the files with the file names containing the desired parameter
file_in <- list.files(seacar_data_location, pattern="All_NEKTON", full=TRUE)

#Sets abbreviation or label to be used in file names
param_file <- "SpeciesRichness"

#Gets the specific file used and removes the directory names
file_short <- tail(str_split(file_in, "/")[[1]], 1)

# File Import ----
#Import data from nekton file
data <- fread(file_in, sep="|", na.strings="NULL")
# Apply Managed Area transformation - de-concatenate MA names
data <- setDT(SEACAR::clean_managed_areas(data, "ma"))
# Convert NA Managed Area to text-based NA for proper display in summary tables
data[is.na(data$ManagedAreaName), `:=` (ManagedAreaName = "NA")]

cat(paste("The data file used is:", file_short, sep="\n"))

# Filtering ----
# Filter data for the desired parameter
data <- data[ParameterName==param_name, ]
nekton <- copy(data)

if(param_name=="Presence/Absence"){
  parameter <- "Species Richness"
}
# Makes sure EffortCorrection is numeric value
data$EffortCorrection_100m2 <- as.numeric(data$EffortCorrection_100m2)

# Remove any data with missing EffortCorrection values
data <- data[!is.na(data$EffortCorrection_100m2),]

# Only keep data that has non-zero EffortCorrection values
data <- data[data$EffortCorrection_100m2!=0,]

# Remove any data with missing ResultValue entries
data <- data[!is.na(data$ResultValue),]

# Remove any values where SG2 is NULL
data <- data[!is.na(data$SpeciesGroup2)]

# What species / speciesgroups are included in each MA
species <- data %>% 
  filter(ResultValue==1) %>%
  group_by(ManagedAreaName, ProgramID, ProgramName, 
           SpeciesGroup1, SpeciesGroup2, CommonIdentifier) %>%
  reframe()
fwrite(species, paste0(out_dir,"/Nekton_", param_file, "_Species.csv"), sep=",")

# Create Species Richness values for groups of unique combinations of
# ManagedAreaName, ProgramID, ProgramName, ProgramLocationID, SampleDate,
# GearType, and GearSize_m.
data <- data %>%
  group_by(AreaID, ManagedAreaName, ProgramID, ProgramName, ProgramLocationID,
           SampleDate, SpeciesGroup2, GearType, GearSize_m) %>%
  filter(ResultValue==1) %>%
  reframe(ParameterName=parameter,
          Year=unique(Year), Month=unique(Month),
          N_Species = length(unique(CommonIdentifier)),
          EffortCorrection_100m2=as.numeric(unique(EffortCorrection_100m2)),
          SpeciesRichness=N_Species/unique(EffortCorrection_100m2),
          .groups = "keep")

# Writes this data that is used by the rest of the script to a text file
fwrite(data, paste0(out_dir,"/Nekton_", param_file, "_UsedData.txt"), sep="|")

# Makes sure SampleDate is being stored as a Date object
data$SampleDate <- as.Date(data$SampleDate)

# Creates a variable with the names of all the managed areas that contain
# species observations
nekton_MA_Include <- unique(data$ManagedAreaName[!is.na(data$N_Species)])

# Puts the managed areas in alphabetical order
nekton_MA_Include <- nekton_MA_Include[order(nekton_MA_Include)]

# Determines the number of managed areas used
n <- length(nekton_MA_Include)

# managed_area_stats ----
# Create summary statistics for each managed area based on Year and Month
# intervals, and each gear type and size.
MA_YM_Stats <- data %>%
  group_by(AreaID, ManagedAreaName, Year, Month, GearType, GearSize_m) %>%
  reframe(ParameterName=parameter,
          N_Data=length(na.omit(SpeciesRichness)),
          Min=min(SpeciesRichness),
          Max=max(SpeciesRichness),
          Median=median(SpeciesRichness),
          Mean=mean(SpeciesRichness),
          StandardDeviation=sd(SpeciesRichness),
          Programs=paste(sort(unique(ProgramName), decreasing=FALSE),
                         collapse=', '),
          ProgramIDs=paste(sort(unique(ProgramID), decreasing=FALSE),
                           collapse=', '))
# Puts the data in order based on ManagedAreaName, Year, Month, then GearSize
MA_YM_Stats <- as.data.table(MA_YM_Stats[order(MA_YM_Stats$ManagedAreaName,
                                               MA_YM_Stats$Year,
                                               MA_YM_Stats$Month,
                                               MA_YM_Stats$GearSize_m), ])
# Writes summary statistics to file
fwrite(MA_YM_Stats, paste0(out_dir,"/Nekton_", param_file,
                           "_MA_MMYY_Stats.txt"), sep="|")
# Removes variable storing data to improve computer memory
rm(MA_YM_Stats)

# Create summary statistics for each managed area based on Year intervals,
# and each gear type and size.
MA_Y_Stats <- data %>%
  group_by(AreaID, ManagedAreaName, Year, GearType, GearSize_m) %>%
  reframe(ParameterName=parameter,
          N_Data=length(na.omit(SpeciesRichness)),
          Min=min(SpeciesRichness),
          Max=max(SpeciesRichness),
          Median=median(SpeciesRichness),
          Mean=mean(SpeciesRichness),
          StandardDeviation=sd(SpeciesRichness),
          Programs=paste(sort(unique(ProgramName), decreasing=FALSE),
                         collapse=', '),
          ProgramIDs=paste(sort(unique(ProgramID), decreasing=FALSE),
                           collapse=', '))
# Puts the data in order based on ManagedAreaName, Year, then GearSize
MA_Y_Stats <- as.data.table(MA_Y_Stats[order(MA_Y_Stats$ManagedAreaName,
                                             MA_Y_Stats$Year,
                                             MA_Y_Stats$GearSize_m), ])
# Writes summary statistics to file
fwrite(MA_Y_Stats, paste0(out_dir,"/Nekton_", param_file,
                          "_MA_Yr_Stats.txt"), sep="|")

# Create summary statistics for each managed area based on Month intervals,
# and each gear type and size.
MA_M_Stats <- data %>%
  group_by(AreaID, ManagedAreaName, Month, GearType, GearSize_m) %>%
  reframe(ParameterName=parameter,
          N_Data=length(na.omit(SpeciesRichness)),
          Min=min(SpeciesRichness),
          Max=max(SpeciesRichness),
          Median=median(SpeciesRichness),
          Mean=mean(SpeciesRichness),
          StandardDeviation=sd(SpeciesRichness),
          Programs=paste(sort(unique(ProgramName), decreasing=FALSE),
                         collapse=', '),
          ProgramIDs=paste(sort(unique(ProgramID), decreasing=FALSE),
                           collapse=', '))
# Puts the data in order based on ManagedAreaName, Month, then GearSize
MA_M_Stats <- as.data.table(MA_M_Stats[order(MA_M_Stats$ManagedAreaName,
                                             MA_M_Stats$Month,
                                             MA_M_Stats$GearSize_m), ])
# Writes summary statistics to file
fwrite(MA_M_Stats, paste0(out_dir,"/Nekton_", param_file,
                          "_MA_Mo_Stats.txt"), sep="|")
# Removes variable storing data to improve computer memory
rm(MA_M_Stats)

# Create summary overall statistics for each managed area based each gear type
# and size.
MA_Ov_Stats <- data %>%
  group_by(AreaID, ManagedAreaName, GearType, GearSize_m) %>%
  reframe(ParameterName=parameter,
          N_Years=length(unique(na.omit(Year))),
          EarliestYear=min(Year),
          LatestYear=max(Year),
          N_Data=length(na.omit(SpeciesRichness)),
          Min=min(SpeciesRichness),
          Max=max(SpeciesRichness),
          Median=median(SpeciesRichness),
          Mean=mean(SpeciesRichness),
          StandardDeviation=sd(SpeciesRichness),
          Programs=paste(sort(unique(ProgramName), decreasing=FALSE),
                         collapse=', '),
          ProgramIDs=paste(sort(unique(ProgramID), decreasing=FALSE),
                           collapse=', '))
# Puts the data in order based on ManagedAreaName then GearSize
MA_Ov_Stats <- as.data.table(MA_Ov_Stats[order(MA_Ov_Stats$ManagedAreaName,
                                               MA_Ov_Stats$GearSize_m), ])
# Creates Year_MinRichness and Year_MaxRichness columns
MA_Ov_Stats$Year_MinRichness <- NA
MA_Ov_Stats$Year_MaxRichness <- NA

# Loops through each ManagedAreaName, GearType, and GearSize_m.
# determines what year the minimum and maximum species richness occurred
for(m in 1:nrow(MA_Ov_Stats)){
  # Stores ManagedAreaName, GearType, and GearSize_m for this row
  ma <- MA_Ov_Stats$ManagedAreaName[m]
  gear <- MA_Ov_Stats$GearType[m]
  size <- MA_Ov_Stats$GearSize_m[m]
  # Skips to next row if there are no data for this combination
  if(MA_Ov_Stats$N_Data[m]==0){
    next
  }
  # Gets subset of data from MA_Y_Stats (yearly summary stats) with this
  # combination of ManagedAreaName, GearType, and GearSize_m
  ds <- MA_Y_Stats[MA_Y_Stats$ManagedAreaName==ma &
                     MA_Y_Stats$GearType==gear &
                     MA_Y_Stats$GearSize_m==size,]
  # Gets the minimum and maximum Mean (yearly averages)
  min <- min(ds$Mean)
  max <- max(ds$Mean)
  #Determines what years those minimum and maximum values occured
  year_min <- ds$Year[ds$Mean==min]
  year_max <- ds$Year[ds$Mean==max]
  # Stores the occurrence years of the minimum and maximum into the overall
  # stats for this row
  MA_Ov_Stats$Year_MinRichness[m] <- year_min
  MA_Ov_Stats$Year_MaxRichness[m] <- year_max
}
# Replaces blank ProgramIDs with NA (missing values)
MA_Ov_Stats$ProgramIDs <- replace(MA_Ov_Stats$ProgramIDs,
                                  MA_Ov_Stats$ProgramIDs=="", NA)
MA_Ov_Stats$Programs <- replace(MA_Ov_Stats$Programs,
                                MA_Ov_Stats$Programs=="", NA)
# Write overall statistics to file
fwrite(MA_Ov_Stats, paste0(out_dir,"/Nekton_", param_file,
                           "_MA_Overall_Stats.txt"), sep="|")

# Save a copy for table description generation
nek_stats <- copy(MA_Ov_Stats)
# Removes entries from the overall statistics that do not have data.
# Based on presence or absence of EarliestYear
MA_Ov_Stats <- MA_Ov_Stats[!is.na(EarliestYear), ]

# SpeciesRichPlot ----

# Modified version of MA_Y_Stats which includes SG2
plot_data_all <- data %>%
  group_by(AreaID, ManagedAreaName, Year, GearType, GearSize_m, SpeciesGroup2) %>%
  reframe(ParameterName=parameter,
          N_Data=length(na.omit(SpeciesRichness)),
          Min=min(SpeciesRichness),
          Max=max(SpeciesRichness),
          Median=median(SpeciesRichness),
          Mean=mean(SpeciesRichness),
          StandardDeviation=sd(SpeciesRichness),
          Programs=paste(sort(unique(ProgramName), decreasing=FALSE),
                         collapse=', '),
          ProgramIDs=paste(sort(unique(ProgramID), decreasing=FALSE),
                           collapse=', ')) %>%
  as.data.table()

# Combine type and size into one label for plots
plot_data_all$GearType_Plot <- paste0(plot_data_all$GearType, " (",
                                      plot_data_all$GearSize_m, "m)")

plot_data_all$GearType_Plot <- factor(plot_data_all$GearType_Plot,
                                      levels = unique(plot_data_all$GearType_Plot))

# Color palette for SEACAR
color_palette <- SEACAR::seacar_palette1
# All unique SG2 groups
sg2 <- unique(plot_data_all$SpeciesGroup2)
# Create palette for all SG2 values so it is consistent across all MAs
sg2_palette <- color_palette[seq(1, length(sg2))]
# sg2_palette <- color_palette[seq(from = 1, to = length(color_palette), by = length(color_palette) / length(sg2))]
names(sg2_palette) <- sg2

sg_common <- c("Cephalopods", "Cartilaginous fishes", "Decapod crustaceans", 
               "Bony fishes", "Other Chordata", "Marine turtles")
names(sg_common) <- sg2

# Remove previous plots before rendering new plots
plot_files <- list.files("output/Figures", full=T)
file.remove(plot_files)

# remove_groups_df <- data.frame()
# Loop that cycles through each managed area with data
if(n==0){
  # Prints a statement if there are no managed areas with appropriate data
  print("There are no monitoring locations that qualify.")
} else {
  for (i in 1:n) {
    ma_i <- nekton_MA_Include[i]
    if(ma_i=="NA") next
    ma_abrev <- MA_All[ManagedAreaName==ma_i, Abbreviation]
    # Gets data for target managed area
    plot_data <- plot_data_all[ManagedAreaName==ma_i, ]
    
    # remove_groups <- plot_data %>% group_by(SpeciesGroup2) %>% 
    #   reframe(pct = (sum(N_Data) / sum(plot_data$N_Data))*100, MA=ma_i)
    
    # Filter values <1% occurrence
    remove_groups <- plot_data %>% 
      group_by(SpeciesGroup2) %>% 
      reframe(pct = (sum(N_Data) / sum(plot_data$N_Data))*100) %>%
      filter(pct<1) %>% pull(unique(SpeciesGroup2))
    plot_data <- plot_data %>% filter(!SpeciesGroup2 %in% remove_groups)
    
    # remove_groups_df <- bind_rows(remove_groups_df, remove_groups)
    
    # Determines most recent year with available data for managed area
    maxyr <- max(MA_Ov_Stats[ManagedAreaName==ma_i, LatestYear])
    # Determines earliest recent year with available data for managed area
    minyr <- min(MA_Ov_Stats[ManagedAreaName==ma_i, EarliestYear])
    # Determines how many years of data are present
    nyrs <- maxyr-minyr+1
    
    current_year <- as.integer(format(Sys.Date(), "%Y"))
    
    # Creates break intervals for plots based on number of years of data
    if(nyrs>=30){
      # Set breaks to every 10 years if more than 40 years of data
      brk <- 10
    } else if(nyrs>=10){
      # Set breaks to every 5 years if between 40 and 20 years of data
      brk <- 4
    } else if(nyrs>=4){
      # Set breaks to every year if between 8 and 4 years of data
      brk <- 2
    } else {
      # Ensure 5 years are included on axis
      total_ticks <- 5
      extra_years <- total_ticks - nyrs
      # Always add 1 year before the first year
      years_before <- min(1, extra_years)
      years_after <- extra_years - years_before
      # Adjust min and max year, without going beyond current year
      minyr <- minyr - years_before
      maxyr <- min(maxyr + years_after, current_year)
      # Re-check if we have enough years (in case maxyr hit current year)
      minyr <- max(minyr, maxyr - (total_ticks - 1))
      brk <- 1 
    }
    # Determine range of data values for the managed area
    y_range <- max(plot_data$Mean) - min(plot_data$Mean)
    
    # Determines lower bound of y-axis based on data range. Set based on
    # relation of data range to minimum value. Designed to set lower boundary
    # to be 10% of the data range below the minimum value
    y_min <- if(min(plot_data$Mean)-(0.1*y_range)<0){
      # If 10% of the data range below the minimum value is less than 0,
      # set as 0
      y_min <- 0
    } else {
      # Otherwise set minimum bound as 10% data range below minimum value
      y_min <- min(plot_data$Mean)-(0.1*y_range)
    }
    
    # Sets upper bound of y-axis to be 10% of the data range above the
    # maximum value.
    y_max <- max(plot_data$Mean)+(0.1*y_range)
    
    ## Legend labels - grab list of unique SG2 for this MA
    sp_list <- unique(plot_data$SpeciesGroup2)
    sp_list <- sp_list[order(match(sp_list, names(sg2_palette)))]
    # Create common name labels for legend display
    sp_labels <- sapply(sp_list, function(x){sg_common[[x]]})
    
    # Creates plot object using plot_data and grouping by the plot gear types.
    # Data is plotted as symbols with connected lines.
    p1 <- ggplot(data=plot_data, 
                 aes(fill = SpeciesGroup2, y=Mean, x=Year)) +
      geom_bar(position="stack", stat="identity") +
      facet_wrap(~GearType_Plot, 
                 nrow=2, ncol=1,
                 strip.position = "right",
                 scales = "free_y") +
      labs(title="Nekton Species Richness",
           subtitle=ma_i,
           x="Year", y=bquote('Annual average richness (species/100 '*~m^{2}*')')) +
      scale_fill_manual(name = "Species group",
                        values = subset(sg2_palette, names(sg2_palette) %in% 
                                          unique(plot_data$SpeciesGroup2)),
                        labels = sp_labels) +
      scale_x_continuous(limits = c(minyr-0.5, maxyr+0.5),
                         breaks = seq(minyr, maxyr, brk)) +
      SEACAR::SEACAR_plot_theme()
    # Sets file name of plot created
    outname <- paste0("Nekton_", param_file, "_", ma_abrev, ".png")
    # Saves plot as a png image
    ggsave(filename = paste0(out_dir, "/Figures/", outname),
           plot = p1,
           width = 8,
           height = 4,
           units = "in")
    # Creates a data table object to be shown underneath plots in report
    ResultTable <- MA_Ov_Stats[ManagedAreaName==ma_i, ]
    # Removes location, gear, and parameter information because it is in plot
    # labels
    ResultTable <- ResultTable[,-c("AreaID", "ManagedAreaName",
                                   "ProgramIDs", "Programs", "GearType_Plot",
                                   "ParameterName")]
    # Renames StandardDeviation to StDev to save horizontal space
    ResultTable <- ResultTable %>%
      rename("StDev"="StandardDeviation")
    # Converts all non-integer values to 2 decimal places for space
    ResultTable$Min <- round(ResultTable$Min, digits=2)
    ResultTable$Max <- round(ResultTable$Max, digits=2)
    ResultTable$Median <- round(ResultTable$Median, digits=2)
    ResultTable$Mean <- round(ResultTable$Mean, digits=2)
    ResultTable$StDev <- round(ResultTable$StDev, digits=2)
  }
}

#Gets list of all image files in output/Figures and creates zip directory
fig_list <- list.files(paste0(out_dir, "/Figures"), pattern=".png", full=FALSE)
setwd(paste0(out_dir, "/Figures"))
zip("NektonFigures", files=fig_list)
setwd(wd)

if(create_maps){
  analysis <- "ma"
  hab <- "Nekton"
  source("../AllHabitats_Maps.R", echo = T, chdir = T)
}

##### Generate Table Descriptions
# Empty table to store results
descriptionTable <- data.table()
# Loop through available managed areas
for(ma in unique(nek_stats$ManagedAreaName)){
  # Save description in excel workbook
  descriptionText <- SEACAR::generate_description(data = nek_stats[ManagedAreaName==ma, ], habitat = "Nekton")
  descriptionTable <- bind_rows(descriptionTable, descriptionText)
}

# Write .csv of text results
fwrite(descriptionTable, file = "output/nekton_tableDescriptions.csv")

#Renders Nekton_SpeciesRichness.Rmd and writes the report to a pdf and 
#document stored in output directory
file_out <-  paste0("Nekton_", param_file, "_Report")

for(file_type in c("PDF", "HTML")){
  descriptionColumn <- ifelse(file_type=="PDF", "DescriptionLatex", "DescriptionHTML")
  tableFormat <- ifelse(file_type=="PDF", "latex", "html")
  rmarkdown::render(input = "Nekton_SpeciesRichness.Rmd", 
                    output_format = paste0(tolower(file_type),"_document"),
                    output_file = paste0(file_out, ".", tolower(file_type)),
                    output_dir = out_dir,
                    clean=TRUE)  
}

#Removes unwanted files created in the rendering process
unlink(paste0(out_dir, "/", file_out, ".md"))
unlink(paste0(file_out, ".log"))
unlink(paste0(out_dir, "/", file_out, "_files"), recursive=TRUE)
