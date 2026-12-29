# SAV Filtering and subsetting
# Uses SAV.R from /MA Report Generation/ as a guide
library(scales)
library(colorspace)
library(brms)
library(broom.mixed)
library(tidybayes)
library(bayesplot)
library(sf)
library(gtable)
library(grid)
library(gridExtra)
library(nlme)
library(patchwork)
library(extrafont)
library(magick)
library(readr)
library(purrr)
library(stringr)
library(utils)
library(ggpubr)
library(mgcv)
library(tidygam)
library(ggspatial)

source("../../../../carto_key.R")

# Bring in pre-processed data from original SAV analysis
SAV4 <- readRDS("../../../SAV/output/SAV_DataUsed.rds")
# Merge SAV data with System and Type designations
SAV4 <- SAV4 %>% 
  filter(str_detect(ManagedAreaName, ma)) %>%
  st_as_sf(coords = c("OriginalLongitude","OriginalLatitude"), crs = 4326) %>%
  st_join(bbsap_polygon) %>% 
  filter(!is.na(System)) %>%
  as.data.table()

# Keep "St. Marks" designation for SAV instead of splitting into Aucilla & St. Marks
SAV4[System=="Aucilla", System := "St. Marks"]

# modified version of previous addfits_blacktrendlines function to create multi-plots
addfits_multiplots <- function(models, plot_i, param, aucol){
  for(n in 1:length(models)){
    model_name <- names(models[n])
    model <- models[[model_name]]
    # Check if any NA values have been dropped by the model
    model_vars <- all.vars(formula(model))
    
    sp <- unique(model$data[[aucol]])
    
    species_data <- SAV4[System == i & !is.na(eval(p)) & eval(as.name(aucol)) == sp, ]
    # species_data$predictions <- predict(model, level = 0)
    
    species_data$predictions <- NA
    valid_rows <- complete.cases(species_data[, ..model_vars])
    species_data$predictions[valid_rows] <- predict(model, newdata = species_data[valid_rows], level = 0)
    
    plot_i <- plot_i +
      geom_line(data = species_data,
                aes(x = relyear, y = predictions), color="#000099", linewidth=0.75, alpha=0.7, inherit.aes = FALSE)
  }
  
  # order_match <- ifelse(usenames=="common", "order(match(spp_common))", "order(match(spp))")
  
  if(usenames=="common"){
    plot_i <- plot_i +
      facet_wrap(~factor(modify_species_labels(eval(aucol), usenames),
                         levels = c("Total SAV",
                                    "Total seagrass",
                                    "Halophila spp.",
                                    "Halophila, unk.",
                                    "Johnson's seagrass",
                                    "Manatee grass",
                                    "Paddle grass",
                                    "Shoal grass",
                                    "Star grass",
                                    "Turtle grass",
                                    "Widgeon grass",
                                    "Attached algae",
                                    "Drift algae")),
                 ncol = 3, strip.position = "top")
  } else if(usenames=="scientific") {
    plot_i <- plot_i +
      facet_wrap(~factor(modify_species_labels(eval(aucol), usenames),
                         levels = c("Total SAV",
                                    "Total seagrass",
                                    "Halophila spp.",
                                    "Halophila, unk.",
                                    "Halophila johnsonii",
                                    "Syringodium filiforme",
                                    "Halophila decipiens",
                                    "Halodule wrightii",
                                    "Halophila engelmannii",
                                    "Thalassia testudinum",
                                    "Ruppia maritima",
                                    "Attached algae",
                                    "Drift algae")),
                 ncol = 3, strip.position = "top")
  }
  
  return(plot_i)
}

# declaring addfits function which plots Percent Cover models on a single plot
addfits <- function(models, plot_i, param) {
  # aucol determines whether analysisunit or analysisunit_halid is used
  aucol <- as.name(names(plot_i$data)[1])
  # empty data frame to fill with regression data
  regression_data <- data.frame()
  plot_data <- data.frame()
  
  for (i in seq_along(models)) {
    # finding model name, calling previously created model variable
    model_name <- names(models[i])
    model <- models[[i]]
    
    # selecting for Total SAV and Total Seagrass to apply aesthetic conditions later
    is_ToSa <- grepl("ToSa", model_name)
    is_ToSe <- grepl("ToSe", model_name)
    exclude <- c("AtAl")
    
    # declaring species & system of each model
    species <- unique(model$data[[aucol]])
    system_area <- unique(model$data$System)
    
    #extract p-value
    p_val <- summary(model)$tTab[2,5]
    
    # exclude Drift algae from model plots
    if(!grepl(paste(exclude, collapse='|'), model_name)) {
      
      linetypes <- "solid"
      size <- 1
      alpha <- 1
      #alpha <- if (p_val <= 0.05) 1 else 0.8
      
      # filter dataframe for system_area & species
      species_data <- SAV4 %>%
        filter(System == system_area,
               !is.na({{p}}),
               {{ aucol }} == species)
      
      # create predicted values variable for each model
      predicted_values <- predict(model, level = 0, newdata = species_data)
      
      # separate significant values
      significant <- if (p_val <=0.05) "Significant" else "Not significant"
      
      # Add predicted values to the regression_data dataframe, with species & relyear
      regression_data <- rbind(regression_data, data.frame(
        relyear = species_data$relyear,
        fit = predicted_values,
        species = unique(species_data[[aucol]]),
        significance = significant))
      
      # in case we separate Total SAV and Total seagrass and treat them differently
      #if (is_ToSa || is_ToSe) {} else {}
      # regression_data <- regression_data %>%
      #   filter(!species %in% c("Total SAV", "Total seagrass"))
      
      sig_options <- c("Significant", "Not significant")
      
      # Plot all other species
      plot_i <- plot_i +
        geom_line(data = regression_data,
                  aes(x = relyear, y = fit, color=species, linetype=factor(significance)),
                  linewidth=size, alpha=alpha, show.legend = TRUE, inherit.aes = FALSE) +
        # geom_bar(data = plot_dat, aes(x=relyear, y=npt), stat = "identity") +
        scale_linetype_manual(name="Trend significance (alpha = 0.05)",
                              limits = sig_options,
                              breaks = sig_options,
                              values = c("Significant" = "solid", "Not significant" = "dotdash"),
                              drop = FALSE) +
        # setting order of the legends, color first
        guides(color = guide_legend(order=1),
               linetype = guide_legend(order=2))
    }
  }
  
  # creating color scale so names line up correctly in legend
  species_list <- c("")
  
  for (l in plot_i[["layers"]]) {
    new_species <- unique(l$data$species[!l$data$species %in% species_list])
    if (length(new_species) > 0) {
      species_list <- append(species_list, new_species)
    }
  }
  
  # ordering species list to match spcols, with Total SAV & Total seagrass at bottom, otherwise alphabetical (Hal spp. at top)
  species_list <- species_list[order(match(species_list, names(spcols)))]
  
  # determining if scientific or common names
  species_labels <- modify_species_labels(species_list, usenames)
  
  plot_i <- plot_i + 
    scale_color_manual(values = subset(spcols, names(spcols) %in% species_list),
                       breaks = species_list,
                       labels = species_labels) +
    # setting order of the legends, color first
    guides(color = guide_legend(order=1),
           linetype = guide_legend(order=2))
  
  return(plot_i)
}

# function to modify species labels prior to plotting (sci vs common names)
# also replaces "Unidentified Halophila" with "Halophila, unk."
modify_species_labels <- function(species_list, usenames) {
  if(usenames == "scientific") {
    lab <- species_list
  } else {
    lab <- sapply(species_list, function(name) {
      match_idx <- match(name, spp)
      if (!is.na(match_idx)) {
        return(spp_common[match_idx])
      }
      return(name)
    })
  }
  lab <- str_replace_all(lab, "Unidentified Halophila", "Halophila, unk.")
  return(lab)
}

## Choose which analyses to run, default is both trend and barplots
Analyses <- c("BB_pct", "PC", "PA")

#Empty data.table to house names of any failed models generated below.
failedmods <- data.table(model = character(),
                         error = character())

###############################
### SAV Data Prep & Summary ###
###############################

#Create a table of the proportion of present SAV types by managed area and year
props_halid <- SAV4 %>% 
  filter(str_detect(analysisunit_halid, "Total|Drift|spp\\.", negate = TRUE), !is.na(PA)) %>% 
  group_by(System, analysisunit_halid, relyear, Year) %>% 
  summarize(n_P = sum(PA), ntot_PA = n(), prop_P = n_P/ntot_PA)

props <- SAV4 %>% 
  filter(str_detect(analysisunit, "Total|Drift|decipiens|engelmannii|johnsonii|Unidentified", negate = TRUE), !is.na(PA)) %>% 
  group_by(System, analysisunit, relyear, Year) %>% 
  summarize(n_P = sum(PA), ntot_PA = n(), prop_P = n_P/ntot_PA)

setDT(props_halid)
setDT(props)

for(s in unique(props_halid$System)){
  props_halid[System == s, `:=` (n_allsp_P = sum(n_P), sp_prop = n_P/sum(n_P), sp_pct = (n_P/sum(n_P)) * 100), by = c("relyear")]
}
for(s in unique(props$System)){
  props[System == s, `:=` (n_allsp_P = sum(n_P), sp_prop = n_P/sum(n_P), sp_pct = (n_P/sum(n_P)) * 100), by = c("relyear")]
}

setnames(props_halid, "analysisunit_halid", "analysisunit")
props2 <- distinct(rbind(props_halid, props))
setorder(props2, System, relyear, analysisunit)
props <- props2

spcollist <- c("#005396","#005396",
                        "#0088B1",
                        "#00ADAE",
                        "#65CCB3",
                        "#AEE4C1",
                        "#FDEBA8",
                        "#F8CD6D",
                        "#F5A800",
                        "#F17B00",
                        "#900667",
                        "#000099")
                        
spp <- c("Halophila spp.","Unidentified Halophila","Halophila johnsonii","Syringodium filiforme","Halophila decipiens","Halodule wrightii",
         "Halophila engelmannii","Thalassia testudinum","Ruppia maritima","Attached algae", "Total SAV", "Total seagrass")

spp_common <- c("Halophila spp.", "Unidentified Halophila", "Johnson's seagrass", "Manatee grass", "Paddle grass", 
                "Shoal grass", "Star grass", "Turtle grass", "Widgeon grass", "Attached algae", "Total SAV", "Total seagrass")

# Script now defaults to scientific throughout, will change labels
# in final steps when plots are created if "common" is chosen
# usenames <- "common" #alternative is "scientific"
usenames <- "common"

spcols <- SEACAR::seacar_palette1_sav # Use SEACAR package import for SAV species associations

props <- props[, analysisunit := factor(analysisunit, levels = c("Unidentified Halophila",
                                                                 "Halophila spp.",
                                                                 "Halophila johnsonii",
                                                                 "Syringodium filiforme",
                                                                 "Halophila decipiens",
                                                                 "Halodule wrightii",
                                                                 "Halophila engelmannii",
                                                                 "Thalassia testudinum",
                                                                 "Ruppia maritima",
                                                                 "Attached algae"))]

prcollist <- hcl.colors(n = length(unique(SAV4$ProgramID)), palette = "viridis")
# prcollist_a <- sequential_hcl(length(unique(SAV4$ProgramName)), palette = "YlOrRd")
# prcollist_b <- sequential_hcl(length(unique(SAV4$ProgramName)), palette = "YlGnBu", rev = TRUE)
# prcollist <- append(prcollist_a[which(seq(1, length(prcollist_a)) %% 2 == 0)], 
#                     prcollist_b[which(seq(1, length(prcollist_b)) %% 2 != 0)])
# prcollist <- rev(prcollist)
set.seed(4691)
progs <- sample(sort(unique(SAV4$ProgramName)))
prcols <- setNames(prcollist, progs)

parameters <- data.table(column = c(as.name("BB_pct"), as.name("PC"), as.name("PA")),
                         name = c("Median percent cover", "Visual percent cover", "Frequency of occurrence"),
                         type = c("BBpct", "PC", "PA"))

plot_theme <- SEACAR::SEACAR_plot_theme()

######################
#### START SCRIPT ####
######################

n <- 0
seed <- 352
set.seed(seed)

data_directory_sav <- list()

for(p in parameters$column){
  cat(paste0("\nStarting indicator: ", p, "\n"))
  
  #List managed areas with at least 5 years of data
  nyears <- SAV4[!is.na(eval(p)) & !is.na(analysisunit), ] %>% group_by(System, analysisunit) %>% summarize(type = paste0(p), nyr = length(unique(Year)))
  nyears2 <- SAV4[!is.na(eval(p)) & !is.na(analysisunit_halid), ] %>% group_by(System, analysisunit_halid) %>% summarize(type = paste0(p), nyr = length(unique(Year)))
  setDT(nyears2)
  setnames(nyears2, "analysisunit_halid", "analysisunit")
  nyears <- distinct(rbind(nyears, nyears2))
  sys_include <- unique(subset(nyears, nyears$nyr >= 5)$System)
  
  #For each system, make sure there are multiple levels of BB scores per species; remove ones that don't from further consideration.
  
  for(i in sys_include){
    
    ma_abrev <- gsub(" ", "_", i)
    
    cat(paste0("\nStarting system: ", i, "\n"))
    
    species <- subset(nyears, nyears$System == i & nyears$nyr >= 5 & analysisunit %in% c("Attached algae", "Drift algae", "Unidentified Halophila", 
                                                                                                  "Halophila johnsonii", "Syringodium filiforme", "Halophila decipiens", 
                                                                                                  "Halodule wrightii", "Halophila engelmannii", "Total seagrass", "Total SAV", 
                                                                                                  "Thalassia testudinum", "Ruppia maritima"))$analysisunit
    
    #Create data.tables to hold model results for managed area i----------------------------------------------------
    lmemodresults <- data.table(managed_area = character(),
                                species = character(),
                                filename = character(),
                                effect = character(),
                                group = character(),
                                term = character(),
                                estimate = numeric(),
                                std.error = numeric(),
                                df = numeric(),
                                statistic = numeric(),
                                p.value = numeric())
    
    
    #In case model doesn't converge on the first try, attempt each model up to 5 times before moving on
    for(j in species){
      
      cat(paste0("\n  Starting species: ", j, "\n"))
      
      if(paste0(p) %in% c("BB_pct", "PC") & ("BB_pct" %in% Analyses | "PC" %in% Analyses)){
        
        formula_j <- as.formula(paste0(p, " ~ relyear"))
        
        set.seed(seed + n)
        if(j %in% setdiff(unique(SAV4$analysisunit_halid), unique(SAV4$analysisunit))){
          model_j <- try(lme(formula_j,
                             random = list(SiteIdentifier = ~relyear),
                             control = list(msMaxIter = 1000, msMaxEval = 1000, sing.tol=1e-20),
                             na.action = na.omit, 
                             data = SAV4[System == i & !is.na(eval(p)) & analysisunit_halid == j, ]), 
                         silent = TRUE)
          n <- n + 1
          x <- 0
          
          while(class(model_j) == "try-error" & x < 5){
            if(x %% 25 == 0) print(paste0("    Model failed, starting attempt ", x, " of 5"))
            
            set.seed(seed + n)
            model_j <- try(lme(formula_j,
                               random = list(SiteIdentifier = ~relyear),
                               control = list(msMaxIter = 1000, msMaxEval = 1000, sing.tol=1e-20),
                               na.action = na.omit, 
                               data = SAV4[System == i & !is.na(eval(p)) & analysisunit_halid == j, ]),
                           silent = TRUE)
            n <- n + 1
            x <- x + 1
          }
        } else{
          model_j <- try(lme(formula_j,
                             random = list(SiteIdentifier = ~relyear),
                             control = list(msMaxIter = 1000, msMaxEval = 1000, sing.tol=1e-20),
                             na.action = na.omit, 
                             data = SAV4[System == i & !is.na(eval(p)) & analysisunit == j, ]), 
                         silent = TRUE)
          n <- n + 1
          x <- 0
          
          while(class(model_j) == "try-error" & x < 5){
            if(x %% 25 == 0) print(paste0("    Model failed, starting attempt ", x, " of 5"))
            
            set.seed(seed + n)
            model_j <- try(lme(formula_j,
                               random = list(SiteIdentifier = ~relyear),
                               control = list(msMaxIter = 1000, msMaxEval = 1000, sing.tol=1e-20),
                               na.action = na.omit, 
                               data = SAV4[System == i & !is.na(eval(p)) & analysisunit == j, ]),
                           silent = TRUE)
            n <- n + 1
            x <- x + 1
          }
        }
        
        short_model_name <- gsub('\\b(\\p{Lu}\\p{Ll})|.','\\1', str_to_title(j), perl = TRUE)
        
        #record lme model results------------------------------------------------------
        if(class(try(eval(model_j), silent = TRUE)) != "try-error"){
          # append only the successful models to data_directory_sav object
          data_directory_sav[["models"]][[ma_abrev]][[p]][[short_model_name]] <- model_j
          
          modj_i <- setDT(broom.mixed::tidy(eval(model_j)))
          modj_i[, `:=` (managed_area = i,
                         species = j,
                         filename = paste0("SAV_", parameters[column == p, type], "_", 
                                           ma_abrev, "_",
                                           short_model_name, ".rds"))]
          lmemodresults <- rbind(lmemodresults, modj_i)
          
        } else{
          # data_directory_sav[["models"]][[ma_abrev]][[p]][[short_model_name]] <- model_j
          
          failedmod <- data.table(model = paste0("SAV_", parameters[column == p, type], "_",
                                                 ma_abrev, "_",
                                                 short_model_name, ".rds"),
                                  error = model_j[1])
          
          failedmods <- rbind(failedmods, failedmod)
          
          modj_i <- data.table(managed_area = i,
                               species = j,
                               filename = paste0("SAV_", parameters[column == p, type], "_", 
                                                 ma_abrev, "_",
                                                 short_model_name, ".rds"),
                               effect = NA,
                               group = NA,
                               term = NA,
                               estimate = NA,
                               std.error = NA,
                               df = NA,
                               statistic = NA,
                               p.value = NA)
          lmemodresults <- rbind(lmemodresults, modj_i)
        }
      }
      
      #Indicator == "BB_all"------------------------------------------------------
      if(paste0(p) == "BB_all" & "BB_all" %in% Analyses) next
      
      #Indicator == "PO"--------------------------------------------------------
      if(paste0(p) == "PO" & "PO" %in% Analyses) next #Temporarily blocking the percent occurrence analyses because the binomial model doesn't seem to fit the data very well. Will probably have to figure something else out.
      
      #Indicator == "PA"------------------------------------------------------------
      if(paste0(p) == "PA" & "PA" %in% Analyses) next
      
    }
    
    ###### TREND PLOTS #####
    if(paste0(p) %in% c("BB_pct", "PC") & ("BB_pct" %in% Analyses | "PC" %in% Analyses)){
      #Summarize # points per category
      
      plotdat <- SAV4[System == i & !is.na(eval(p)), ] %>% group_by(analysisunit_halid, Year, relyear, eval(p)) %>% summarise(npt = n())
      setDT(plotdat)
      setnames(plotdat, "eval(p)", "data")
      aucol <- names(plotdat[,1])
      
      # declaring available models
      models <- data_directory_sav[["models"]][[ma_abrev]][[as.character(p)]]
      
      miny <- c()
      for(v in seq_along(models)){
        miny_v <- try(predict(eval(models[[v]]), level = 0), silent = TRUE)
        if(class(miny_v) == "try-error") next
        miny <- append(miny, min(miny_v))
      }
      miny <- ifelse(floor(min(miny)) < 0, floor(min(miny)), 0)
      
      # Scale x-axis data
      breaks_seq <- seq(from = min(plotdat$relyear),
                        to = max(plotdat$relyear),
                        by = 3)
      labels_seq <- seq(from = min(plotdat$Year),
                        to = max(plotdat$Year),
                        by = 3)
      
      # Exclude "No grass in Quadrat" from plots
      plotdat <- plotdat[!eval(as.name(aucol)) == "No grass in quadrat"]
      
      #create base plot of seagrass percent cover data over time for managed area i
      plot_i <- ggplot(data = droplevels(plotdat),
                       aes(x = relyear, y = data)) +
        labs(title = parameters[column == p, name], 
             subtitle = paste0(i, " - Big Bend Seagrasses AP"),
             x = "Year",
             y = parameters[column == p, name],
             color = "Species",
             linetype = "Trend significance (alpha = 0.05)") +
        SEACAR::SEACAR_plot_theme() +
        ylim(miny, 100) +
        scale_x_continuous(breaks = breaks_seq, labels = labels_seq) +
        scale_colour_manual(values = spcols)
      
      #create second base plot to feature scatter points and make facetted multi-plots
      plot_i_2 <- ggplot(data = droplevels(plotdat),
                         aes(x = relyear, y = data, fill = npt)) +
        geom_point(shape = 21, alpha = 0.9, color = "grey50") +
        geom_hline(yintercept = 0, color = "grey10", lwd = 0.5) +
        labs(title = parameters[column == p, name], 
             subtitle = paste0(i, " - ", "Big Bend Seagrasses AP"),
             x = "Year",
             y = parameters[column == p, name],
             fill = "Number of\nobservations") +
        SEACAR::SEACAR_plot_theme() +
        ylim(miny, 100) +
        scale_fill_continuous_sequential(palette = "YlGnBu") +
        scale_x_continuous(breaks = breaks_seq, labels = labels_seq)
      
      if(length(models) > 0){
        #make sure that no failed models slipped through
        classes <- lapply(models, function(x) class(eval(x)))
        models <- models[classes != "try-error"]
        
        # trendlines single plot (addfits function)
        plot_i <- addfits(models, plot_i, p)
        
        # trendlines multi-plot (addfits_blacktrendlines function)
        aucol <- as.name(names(plot_i_2$data)[1])
        
        # modify_species_labels changes scientific into common if needed
        # also replaces "Unidentified Halophila" with "Halophila, unk."
        plot_i_2 <- addfits_multiplots(models, plot_i_2, p, aucol)
      }
      
      #Save the single plot object as .rds
      saveRDS(plot_i, here::here(paste0("output/Figures/rds/SAV_", parameters[column == p, type], "_",
                                        paste0(str_sub(ma_abrev, 1, -1), "_trendplot.rds"))))
      
      #Save the multi plot object as .rds
      saveRDS(plot_i_2, here::here(paste0("output/Figures/rds/SAV_", parameters[column == p, type], "_",
                                          paste0(str_sub(ma_abrev, 1, -1), "_multiplot.rds"))))
      
      #Save the results table objects as .rds
      data_directory_sav[["lmeresults"]][[ma_abrev]][[p]] <- lmemodresults
      
      # saveRDS(lmemodresults, here::here(paste0("output/tables/SAV_", parameters[column == p, type], "_", 
      #                                          paste0(str_sub(ma_abrev, 1, -1), "_lmeresults.rds"))))
    }
    
    ###### BAR PLOTS ######
    if(paste0(p) == "PA" & "PA" %in% Analyses){
      
      bpdat <- props[System == i & !is.na(analysisunit) & analysisunit != "Halophila spp.", ]
      
      breaks <- c(seq(min(bpdat$Year), max(bpdat$Year), by = 2))
      
      sp_list <- unique(bpdat$analysisunit)
      sp_list <- sp_list[order(match(sp_list, names(spcols)))]
      
      # add color scale, determining if scientific or common names
      sp_labels <- modify_species_labels(sp_list, usenames)
      
      barplot_sp <- ggplot(data = bpdat, aes(x = Year, y = sp_pct, fill = analysisunit)) +
        geom_col(color = "grey20") +
        scale_x_continuous(breaks = breaks) +
        plot_theme +
        labs(title = parameters[column == p, name], 
             subtitle = paste0(i, " - ", "Big Bend Seagrasses AP"),
             fill = "Species",
             x = "Year",
             y = "Occurrence frequency (%)") +
        scale_color_manual(values = subset(spcols, names(spcols) %in% sp_list),
                           labels = sp_labels,
                           aesthetics = c("color", "fill"))
      
      saveRDS(barplot_sp, here::here(paste0("output/Figures/rds/SAV_", parameters[column == p, type], "_",
                                            ma_abrev, "_barplot_sp.rds")))
    }
    
    print(paste0("  Plot objects and results tables saved: ",
                 ma_abrev,
                 "_",
                 short_model_name))
  }
}

#Save failedmodslist-----------------------------------------------------
# saveRDS(failedmods, here::here("output/models/failedmodslist.rds"))

#Get rid of eval(p)'s from plot file mappings---------------------------------------
files <- list.files(here::here("output/Figures/rds")) #get file list

# Export .png plots for each plot type below
plot_types <- c("multiplot","trendplot","barplot")

for(plot_type in plot_types){
  file_subset <- str_subset(files, plot_type)
  
  if(plot_type %in% c("trendplot","multiplot")){
    file_subset <- str_subset(file_subset, "_BBpct_")
  }
  
  for(file in file_subset){
    plot <- readRDS(paste0("output/Figures/rds/", file))
    plot <- plot + SEACAR::SEACAR_plot_theme()
    # Set height for multiplots based on number of species
    if(plot_type=="multiplot"){
      n_species <- length(unique(plot$data$analysisunit))
      species <- unique(plot$data$analysisunit)
      if(n_species<4){
        h <- 4
      } else if(n_species<7){
        h <- 6
      } else {
        h <- 8
      }
    } else if(plot_type=="trendplot"){
      h <- 6
    } else {
      h <- 8
    }
    
    ggsave(plot = plot,
           filename = paste0("output/Figures/", str_split_1(file, ".rds")[1], ".png"),
           width = 8,
           height = h)
  }
}

# Begin trend table preparation
# Combine lme results into single file
lme_table <- lapply(names(data_directory_sav[["lmeresults"]]), FUN = function(x){
  data_directory_sav[["lmeresults"]][[x]][["BB_pct"]]
}) %>% bind_rows() 

#Keep only rows that are values with "fixed" in the effect column
lme_table <- lme_table[lme_table$effect=="fixed" & !is.na(lme_table$effect),]

#For each managed area and species, get the LME intercept, slope, and p values
lme_table <- lme_table %>%
  group_by(managed_area, species) %>%
  summarise(LME_Intercept = estimate[term == "(Intercept)"],
            LME_Slope = estimate[term == "relyear"],
            p = p.value[term == "relyear"], 
            .groups = "keep")

#Add statistical trend column to denote where p<=0.05 and whether LME_slope increase or decreasing
lme_table$TrendText <- ifelse(lme_table$p <= 0.05 & lme_table$LME_Slope > 0, "Increasing trend",
                                  ifelse(lme_table$p <= 0.05 & lme_table$LME_Slope <0, "Decreasing trend", "No detectable trend"))

#Change column names to better match other outputs
lme_table <- setnames(lme_table, c("managed_area", "species"), c("System", "Species"))

# round P-val, LME_slope and LME_intercept
lme_table$p <- round(lme_table$p,4)
lme_table$LME_Intercept <- round(lme_table$LME_Intercept,4)
lme_table$LME_Slope <- round(lme_table$LME_Slope,4)

# Generate BBpct_stats for sufficientdata etc. columns
stats <- SAV4 %>%
  group_by(System, analysisunit_halid) %>%
  summarize(ParameterName="Median percent cover (from BB scores)",
            N_Programs=length(unique(ProgramID)),
            Programs=paste(sort(unique(ProgramName), decreasing=FALSE),
                           collapse=', '),
            ProgramIDs=paste(sort(unique(ProgramID), decreasing=FALSE),
                             collapse=', '),
            N_Data=length(BB_pct[!is.na(BB_pct)]),
            N_Years=length(unique(Year[!is.na(Year) & !is.na(BB_pct)])),
            EarliestYear=min(Year[!is.na(BB_pct)]),
            LatestYear=max(Year[!is.na(BB_pct)]),
            SufficientData=ifelse(N_Data>0 & N_Years>=5, TRUE, FALSE))
# Rename AU column to species
setDT(stats)
setnames(stats, "analysisunit_halid", "Species")

# Merge data frames
stats <- merge.data.frame(stats, lme_table,
                          by=c("System","Species"), all=TRUE)
# Set order of dataframe
stats <- as.data.table(stats[order(stats$System, stats$Species), ])

# Impute NA values where necessary
stats$EarliestYear[stats$EarliestYear=="Inf"] <- NA
stats$LatestYear[stats$LatestYear=="-Inf"] <- NA

# Filling remaining values in TrendText column
stats[SufficientData==FALSE, TrendText := "Insufficient data"]
stats[SufficientData==TRUE & is.na(stats$LME_Slope), TrendText := "Model did not fit the available data"]

stats$years <- paste0(stats$EarliestYear," - ",stats$LatestYear)
stats$years[stats$SufficientData==FALSE] <- NA

# Convert to common names
stats$Species[stats$Species=="Thalassia testudinum"] <- "Turtle grass"
stats$Species[stats$Species=="Syringodium filiforme"] <- "Manatee grass"
stats$Species[stats$Species=="Halodule wrightii"] <- "Shoal grass"
stats$Species[stats$Species=="Ruppia maritima"] <- "Widgeon grass"
stats$Species[stats$Species=="Halophila engelmannii"] <- "Star grass"
stats$Species[stats$Species=="Halophila decipiens"] <- "Paddle grass"

# Change Unidentified Halophila to Halophila, unk.
stats[Species=="Unidentified Halophila", Species := "Halophila, unk."]

# Add TrendIcon column
stats <- stats %>%
  mutate(TrendIcon = case_when(
    str_detect(TrendText, "Decreasing") ~ -1,
    str_detect(TrendText, "Increasing") ~ 1,
    str_detect(TrendText, "No detectable trend") ~ 0,
    str_detect(TrendText, "Insufficient") ~ 2,
    str_detect(TrendText, "Model did not fit") ~ 3)) %>% as.data.table()

# Write output table to a pipe-delimited txt file
fwrite(stats, "output/tables/SAV_BBpct_LMEresults_All.txt", sep="|")

## SAV Map generation -----
# Function to generate various maps
make_map <- function(type="SAV", output="all", sys){
  if(type=="SAV"){
    data <- sav_map_df
    # Set order for display on map (N to S)
    data <- data[order(factor(data$System, levels=c("St. Marks",
                                                    "Aucilla",
                                                    "Keaton Beach",
                                                    "Steinhatchee",
                                                    "Cedar Key")))]
    
    # map output filepath
    map_out <- "output/maps/sav.png"
    
  } else if(type=="WQ"){
    data <- map_df
    # Set order for display on map (N to S)
    data <- data[order(factor(data$System, levels=c(c("St. Marks",
                                                      "Aucilla",
                                                      "Econfina",
                                                      "Keaton Beach",
                                                      "Steinhatchee",
                                                      "Horseshoe Beach",
                                                      "Suwannee",
                                                      "Cedar Key",
                                                      "Waccasassa"))))]
    
    # map output filepath
    map_out <- "output/maps/wq.png"
    typeMap_out <- "output/maps/wq_types.png"
    sysMap_out <- paste0("output/maps/",sys,"_map.png")
  }
  
  # Define palette
  pal <- colorFactor("plasma", levels = c("St. Marks",
                                          "Aucilla",
                                          "Econfina",
                                          "Keaton Beach",
                                          "Steinhatchee",
                                          "Horseshoe Beach",
                                          "Suwannee",
                                          "Cedar Key",
                                          "Waccasassa"))
  
  typePal <- colorFactor(c("#6FA1DD", "#964059"),
                         c("Estuary", "River"))
  
  # Calculate N_data for point sizes
  sys_data_info <- data %>%
    group_by(ProgramLocationID) %>%
    summarise(n_data = n()) %>%
    rename(ProgramLoc = ProgramLocationID)
  
  # Define radius
  rad <- ifelse(type=="SAV", sqrt(sys_data_info$n_data)/5, 3)
  
  data$System <- factor(data$System, levels = c("St. Marks",
                                                "Aucilla",
                                                "Econfina",
                                                "Keaton Beach",
                                                "Steinhatchee",
                                                "Horseshoe Beach",
                                                "Suwannee",
                                                "Cedar Key",
                                                "Waccasassa"))
  
  # Create leaflet map
  map <- leaflet(data, options = leafletOptions(zoomControl = FALSE)) %>%
    addTiles(
      urlTemplate = paste0("https://basemaps.cartocdn.com/rastertiles/light_nolabels/{z}/{x}/{y}.png?key=", carto_key),
      attribution = '&copy; <a href="https://openstreetmap.org">OpenStreetMap</a> contributors &copy; <a href="https://carto.com">CARTO</a>',
      group = "Positron by CartoDB"
    ) %>%
    addCircleMarkers(lat=~OriginalLatitude, lng=~OriginalLongitude, color=~pal(System), 
                     radius=rad, fillOpacity=0.3) %>%
    addLegend(pal=pal, values=~System, title="Watershed") %>% 
    addMiniMap(centerFixed = c(mean(data$OriginalLatitude),mean(data$OriginalLongitude)), 
               zoomLevelOffset = -6, 
               position = 'topleft', 
               tiles = paste0("https://basemaps.cartocdn.com/rastertiles/light_nolabels/{z}/{x}/{y}.png?key=", carto_key)) %>%
    addScaleBar(position = "bottomright",
                options = scaleBarOptions(metric=TRUE))
  
  if(type=="WQ"){
    # Create leaflet map with Type (Estuary vs River)
    map2 <- leaflet(data, options = leafletOptions(zoomControl = FALSE)) %>%
      addTiles(
        urlTemplate = paste0("https://basemaps.cartocdn.com/rastertiles/light_nolabels/{z}/{x}/{y}.png?key=", carto_key),
        attribution = '&copy; <a href="https://openstreetmap.org">OpenStreetMap</a> contributors &copy; <a href="https://carto.com">CARTO</a>',
        group = "Positron by CartoDB"
      ) %>%
      addCircleMarkers(lat=~OriginalLatitude, lng=~OriginalLongitude, color=~typePal(Type),
                       radius=rad, fillOpacity=0.3) %>%
      addLegend(pal=typePal, values=~Type, title="Watershed Type") %>% 
      addMiniMap(centerFixed = c(mean(data$OriginalLatitude),mean(data$OriginalLongitude)),  
                 zoomLevelOffset = -6, 
                 position = 'topleft', 
                 tiles = paste0("https://basemaps.cartocdn.com/rastertiles/light_nolabels/{z}/{x}/{y}.png?key=", carto_key)) %>%
      addScaleBar(position = "bottomright",
                  options = scaleBarOptions(metric=TRUE))
    
    # Create map for each system
    sys_map <- leaflet(data %>% filter(System==sys), options = leafletOptions(zoomControl = FALSE)) %>%
      addTiles(
        urlTemplate = paste0("https://basemaps.cartocdn.com/rastertiles/light_nolabels/{z}/{x}/{y}.png?key=", carto_key),
        attribution = '&copy; <a href="https://openstreetmap.org">OpenStreetMap</a> contributors &copy; <a href="https://carto.com">CARTO</a>',
        group = "Positron by CartoDB"
      ) %>%
      addCircleMarkers(lat=~OriginalLatitude, lng=~OriginalLongitude, color=~typePal(Type),
                       radius=rad, fillOpacity=0.3) %>%
      addLegend(pal=typePal, values=~Type, title="Watershed Type") %>% 
      addMiniMap(centerFixed = c(mean(data$OriginalLatitude),mean(data$OriginalLongitude)),  
                 zoomLevelOffset = -6, 
                 position = 'topleft', 
                 tiles = paste0("https://basemaps.cartocdn.com/rastertiles/light_nolabels/{z}/{x}/{y}.png?key=", carto_key)) %>%
      addScaleBar(position = "bottomright",
                  options = scaleBarOptions(metric=TRUE))
    
    # Save as .png
    mapshot(map2, file = typeMap_out, vwidth = 1200, vheight = 1080, remove_controls = NULL)
    mapshot(sys_map, file = sysMap_out, vwidth = 1200, vheight = 1080, remove_controls = NULL)
    
    # draw with ggplot
    p2 <- ggdraw() + draw_image(typeMap_out, scale = 1) +
      annotation_north_arrow(location = "bl", which_north = "true",
                             pad_x = unit(0.3, "in"), pad_y = unit(0.8, "in"),
                             style = north_arrow_fancy_orienteering)
    p3 <- ggdraw() + draw_image(sysMap_out, scale = 1) +
      annotation_north_arrow(location = "bl", which_north = "true",
                             pad_x = unit(0.3, "in"), pad_y = unit(0.8, "in"),
                             style = north_arrow_fancy_orienteering)
  }
  
  # save file as png
  mapshot(map, file = map_out, vwidth = 1200, vheight = 1080, remove_controls = NULL)
  
  # draw .png with ggplot
  p1 <- ggdraw() + draw_image(map_out, scale = 1) +
    annotation_north_arrow(location = "bl", which_north = "true",
                           pad_x = unit(0.3, "in"), pad_y = unit(0.8, "in"),
                           style = north_arrow_fancy_orienteering)
  
  if(output=="all"){
    return(p1)
  } else if(output=="wq_types"){
    return(p2)
  } else if(output=="sys_map"){
    return(p3)
  }
}

# Store results in sav_maps_list to call within report
sav_maps_list <- list()
# Define palette
pal <- colorFactor("plasma", unique(SAV4$ProgramID))
# Function to set radius / circle size by # of samples
calc_radius <- function(n){sqrt(n)}

# Generate maps to be displayed at beginning of report (All Systems maps)
sav_maps_list[["all_sys_map"]] <- make_map("WQ", "all", sys = "none")
sav_maps_list[["all_sys_type_map"]] <- make_map("WQ", "wq_types", sys = "none")
sav_maps_list[["all_sys_sav_map"]] <- make_map("SAV", "all", sys = "none")

for(sys in sys_include){
  # Grab number of samples at each site for each ProgramLocationID
  # Prog ID_559 contains Year within ProgramLocationID, extract from string
  data <- SAV4[System==sys, ] %>% rowwise() %>%
    group_by(ProgramLocationID) %>%
    reframe(n_data = n(),
            ProgramID = unique(ProgramID))
  # Create reference of Lat and Lon values for each ProgramLocationID
  locs <- sav_map_df %>% filter(System==sys) %>% rowwise() %>%
    group_by(ProgramLocationID) %>% reframe(
      OriginalLatitude = mean(OriginalLatitude),
      OriginalLongitude = mean(OriginalLongitude),
    )
  # Merge together
  data <- data %>% left_join(locs)
  # Define radius to display n_data
  rad <- calc_radius(data$n_data)
  
  # Map
  map <- leaflet(data, options = leafletOptions(zoomControl = FALSE)) %>% 
    addTiles(
      urlTemplate = paste0("https://basemaps.cartocdn.com/rastertiles/light_nolabels/{z}/{x}/{y}.png?key=", carto_key),
      attribution = '&copy; <a href="https://openstreetmap.org">OpenStreetMap</a> contributors &copy; <a href="https://carto.com">CARTO</a>',
      group = "Positron by CartoDB"
    ) %>%
    addCircleMarkers(lat = ~OriginalLatitude, lng = ~OriginalLongitude, fillColor=~pal(ProgramID),
                     weight=0.5, fillOpacity = 0.4, radius=rad,
                     color="black") %>%
    addLegend(pal=pal, values=~ProgramID, 
              labFormat=labelFormat(prefix="Program "), title="SEACAR ProgramID")
  
  # Add mini map and scale
  map2 <- map %>%
    addMiniMap(centerFixed = c(mean(data$OriginalLatitude),mean(data$OriginalLongitude)), 
               zoomLevelOffset = -6, 
               position = 'topleft', 
               tiles = paste0("https://basemaps.cartocdn.com/rastertiles/light_nolabels/{z}/{x}/{y}.png?key=", carto_key)) %>%
    addScaleBar(position = "bottomright",
                options = scaleBarOptions(metric=TRUE)) %>%
    SEACAR::addCircleLegend(title = "Number of samples",
                            range = data$n_data,
                            scaling_fun = calc_radius, fillColor = "#b3b3b3",
                            fillOpacity = 0.8,weight = 1,color = "#000000",
                            position = "topright")
  
  # Map output filepath
  map_out <- paste0("output/maps/SAV_",sys,".png")
  # Export map to png
  mapshot(map2, file = map_out, vwidth = 960, vheight = 864, remove_controls = NULL)
  # draw .png with ggplot
  p1 <- ggdraw() + draw_image(map_out, scale = 1) + 
    annotation_north_arrow(location = "bl", which_north = "true",
                           pad_x = unit(0.5, "in"), pad_y = unit(0.8, "in"),
                           style = north_arrow_fancy_orienteering)
  # Store static map objects
  sav_maps_list[["sav_sys_maps"]][[sys]] <- p1
}

for(sys in unique(wq_data$System)){
  # Maps for WQ parameters in each system
  sav_maps_list[["wq_sys_maps"]][[sys]] <- make_map("WQ", output = "sys_map", sys = sys)
}

# SAV LMEResults Table Function
# For use in report generation
sav_trend_table <- function(sys){
  table <- stats[System == sys, c("Species","TrendText","years","LME_Intercept","LME_Slope","p")]
  
  caption <- paste0("Percent Cover Trend Analysis for ", sys)
  
  table %>%
    kable(format="simple",caption=caption,
          col.names = c("*Species*","*Trend Significance* (0.05)","*Period of Record*","*LME_Intercept*","*LME_Slope*","*p*")) %>%
    kable_styling()
}
