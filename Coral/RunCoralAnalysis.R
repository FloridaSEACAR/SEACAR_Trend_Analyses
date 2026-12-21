##### The purpose of this script is to perform Coral analysis at
##### both the ManagedAreaName and CoralRegion level

# Gets directory of this script and sets it as the working directory
setwd(this.path::here())

# Which analyses to run? `coral_region`, `ma`, or both
analyses <- c("coral_region", "ma")

# Create sample location maps? (for MA Report Generation & Atlas)
# Necessary for proper display within Coral_Reef_Report
create_maps <- TRUE

# Run coral analyses for both ManagedAreaName and CoralRegion
for(analysis in analyses){
  cat(glue("Performing analysis for {analysis}."))
  source("Coral_Plot_Render.R", echo = T, chdir = T)
  cat(glue("{analysis} analysis complete."))
}

# Render report
for(file_type in c("HTML", "PDF")){
  descriptionColumn <- ifelse(file_type=="PDF", "DescriptionLatex", "DescriptionHTML")
  tableFormat <- ifelse(file_type=="PDF", "latex", "simple")
  
  file_out <-  paste0("Coral_Reef_Report")
  
  rmarkdown::render(input = "Coral_Report.Rmd", 
                    output_format = paste0(tolower(file_type),"_document"),
                    output_file = paste0("Coral_Reef_Report.", tolower(file_type)),
                    output_dir = paste0("output/"),
                    clean=TRUE)
  #Removes unwanted files created in the rendering process
  unlink(paste0("output/", file_out, ".md"))
  unlink(paste0("output/", file_out, "_files"), recursive=TRUE)
  unlink(paste0("output/", file_out, ".log"))
}
