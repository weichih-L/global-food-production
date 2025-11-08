rm(list=ls())
.libPaths("C:/Program Files/R/R-3.3.1/library")
.libPaths("C:/Users/weichihlin/Documents/R/win-library/3.3")
setwd("D:/websys/作物適栽度/global_case/")
# install.packages("fields")
# install.packages("ncdf4")
source("./code/src_function_ncdf4.R")
source("./code/function_ncToXYDayData.R")
source("./code/function_ncToXY_pH.R")
library(gstat)
library(sp)
library(shapefiles)
library(maptools)
library(raster)
library(plyr)

# config.isUseGDD = T
# config.EcoCrop_zone = './data/crop V20_GDD_V.csv'
config.isUseGDD = F
config.EcoCrop_zone = './data/crop V20.csv'

config.mask="./data/mask/land_frac.nc"
config.isUseIrrigate = T
config.irrigate_rainfallBase = "./data/pr_day/ssp245/pr_day_TaiESM1_ssp245_2010_2020.nc"
config.irrigate = "./data/EFxPER.csv"
if (config.isUseIrrigate){
  irrigate = read.csv(config.irrigate,stringsAsFactors=F)
  
  irrigate_rainfallBase <- fun_read_nc(config.irrigate_rainfallBase)
  mask  <- fun_read_nc(config.mask)
  output=fun_ncToXYDayData(irrigate_rainfallBase,"pr",mask)
  irrigate_rainfallBase = output[["pr"]]
}

rcps_climateChange = c(
  "ssp126"
  ,"ssp245"
  ,"ssp370"
  ,"ssp585"
)
dataToRun=list()
dataToRun[[1]] = list("year1"=2000,"year2"=2009
                      ,rcps =  c(
                        "historical"
                      ))
dataCount=1
for(year in seq(2010,2090,10)){
  dataCount=dataCount+1
  dataToRun[[dataCount]] = list("year1"=year,"year2"=year+10
                        ,rcps =  rcps_climateChange)
}


config.fileStudyAreaXY = './output/studyAreaXY.csv'
# config.ecoZone = './data/zone/EcoZonerasterized_savedWGS84.csv'
config.ecoZone = './data/studyAreaXY EZ_CZ SpatialJoin1.csv'
# config.ecoZoneStudyArea = './output/ecoZoneStudyArea.csv'

config.pH_fname="./data/ph_sub/Soil_pH.csv"
config.pHStudyArea = './output/Soil_pH.csv'


config.fileStudyAreaXY_country = './output/studyAreaXY_country.csv'

ecoZone_studyArea = read.csv(config.ecoZone,stringsAsFactors=F)

for (yearObj in dataToRun){
  config.year1 = yearObj$year1
  config.year2 = yearObj$year2
  rcps = yearObj$rcps
  
  for(rcp in rcps){
    
    config.pr_fname0="./data/pr_day/@RCP情境/pr_day_TaiESM1_@RCP情境_@起始年分_@結束年分.nc"
    config.tas_fname0="./data/tas_day/@RCP情境/tas_day_TaiESM1_@RCP情境_@起始年分_@結束年分.nc"
    
    config.pr_fname = gsub("@起始年分", config.year1, config.pr_fname0)
    config.pr_fname = gsub("@結束年分", config.year2, config.pr_fname)
    config.pr_fname = gsub("@RCP情境", rcp, config.pr_fname)
    
    config.tas_fname = gsub("@起始年分", config.year1, config.tas_fname0)
    config.tas_fname = gsub("@結束年分", config.year2, config.tas_fname)
    config.tas_fname = gsub("@RCP情境", rcp, config.tas_fname)
    
    config.prefix = paste0("./output/",config.year1,"_",config.year2,rcp,"/")
    dir.create(config.prefix)
    dir.create(paste0(config.prefix,"temp"))
    
    source("./code/rainfall_temp_toStudyArea.R")#create studyAreaXY.csv
    source("./code/pH_toStudyArea.R")
    # source("./code/ecoZone_toStudyArea.R")
    
    studyAreaXY_country = read.csv(config.fileStudyAreaXY_country,stringsAsFactors = F)
    
    ecoZoneKey = paste0(rcp,".",config.year1,".",config.year2)
    studyAreaXY_country_score = cbind(studyAreaXY_country
                                      ,ecoZone_studyArea[[ecoZoneKey]])
    nc = ncol(studyAreaXY_country_score)
    names(studyAreaXY_country_score)[nc]="climateZone"


    
    ecoCrop_zone=read.csv(config.EcoCrop_zone,stringsAsFactors=F)
    
    studyArea_rainfallData0=pr
    studyArea_avgTempData0=tas
    studyArea_pH0=pH_studyArea$pH
    
    # cropCodeList = paste0(1:nrow(ecoCrop_zone))
    cropList = c()
    for(tm_ecoCrop_zone in 1:nrow(ecoCrop_zone)){
      row=ecoCrop_zone[tm_ecoCrop_zone,]
      crop=paste0(row$Crops,"_",row$Species)
      cropList = c(cropList,crop)
      
      config.outputPrefix = paste0(config.prefix,"temp/",crop,"_",row$Species_type,"/")
      dir.create(config.outputPrefix)
      
      
      config.fileXYScoreStudyArea = paste0(config.outputPrefix,"studyAreaXY_scores",".csv")
      
      source('./code/load_scoreFunction.R')
      
      if (config.isUseGDD){
        source('./code/handle_studyArea_cropDay.R')
      }else{
        source('./code/handle_studyArea_cropDay_noGDD.R')
      }
      
      source('./code/handle_studyArea_scores.R')
    }
    
    
    #merge two same species with the maximum final_score
    cropList = unique(cropList)
    cropCodeList = paste0(unique(ecoCrop_zone$Species_code))
    folders = list.dirs(path = paste0(config.prefix,"temp/"))
    cropCount = 0
    for(crop in cropList){
      index_species = grep(paste0(config.prefix,"temp//",crop),folders)
      
      score_list = list()
      cropDay_list = list()
      rainfall_list = list()
      temperature_list = list()
      
      count=0
      for(index_s in index_species){
        count=count+1
        studyAreaXY_scores_path = paste0(folders[index_s],"/","studyAreaXY_scores.csv")
        score_list[[count]] = read.csv(studyAreaXY_scores_path)
        score_list[[count]]["bestSpeciesType"] = 1
        
        cropDay_list[[count]] = read.csv(paste0(folders[index_s],"/","studyArea_cropDays.csv"))
        rainfall_list[[count]] = read.csv(paste0(folders[index_s],"/","studyArea_rainfall.csv"))
        temperature_list[[count]] = read.csv(paste0(folders[index_s],"/","studyArea_temperature.csv"))
      }
      
      species_folder = paste0(config.prefix,crop,"/")
      dir.create(species_folder) 
      
      studyArea_score = score_list[[1]]
      studyArea_cropDay = cropDay_list[[1]]
      studyArea_rainfall = rainfall_list[[1]]
      studyArea_temperature = temperature_list[[1]]

      
      if (count >= 2){
        for(c in 2:count){
          studyArea_score_candidate = score_list[[c]]
          for(tm in 1:nrow(studyArea_score)){
            row = studyArea_score[tm,]
            row_candidate = studyArea_score_candidate[tm,]
            # if (row_candidate[["final"]] > row[["final"]]){
            #   studyArea_score[tm,] = row_candidate
            # }
            if (row_candidate[["final_FitEcoZone"]] > row[["final_FitEcoZone"]]){
              studyArea_score[tm,] = row_candidate
              studyArea_score[["bestSpeciesType"]][tm] = c 
              
              studyArea_cropDay[tm,] = cropDay_list[[c]][tm,]
              studyArea_rainfall[tm,] = rainfall_list[[c]][tm,]
              studyArea_temperature[tm,] = temperature_list[[c]][tm,]
             
            }
            
          }
        }
      }
      
      studyAreaXY_score_path = paste0(species_folder,"/","studyAreaXY_scores.csv")
      #studyAreaXY_score = cbind(studyAreaXY ,studyArea_score)
      #write.csv(studyAreaXY_score,studyAreaXY_score_path,row.names = F)
      write.csv(studyArea_score,studyAreaXY_score_path,row.names = F)
      
      write.csv(studyArea_cropDay,paste0(species_folder,"/","studyArea_cropDays.csv"),row.names = F)
      write.csv(studyArea_rainfall,paste0(species_folder,"/","studyArea_rainfall.csv"),row.names = F)
      write.csv(studyArea_temperature,paste0(species_folder,"/","studyArea_temperature.csv"),row.names = F)
      
      
      cropCount = cropCount+1
      # studyAreaXY_country_score =
      #   cbind(studyAreaXY_country_score, studyArea_score$final * studyArea_score$isFitItsEcoZone)
      studyAreaXY_country_score =
         cbind(studyAreaXY_country_score, studyArea_score[["final_FitEcoZone"]])
      names(studyAreaXY_country_score)[ncol(studyAreaXY_country_score)] = cropCodeList[cropCount]

    }
    

    source(paste0('./code/handle_groupBy.R'))
    

  }#for(rcp in rcps)
}#for (yearObj in dataToRun)







##calculate score - baseCase_score
# baseCase = list("year1"=2010,"year2"=2020
#              ,rcp = "ssp245")
# baseCase_prefix = paste0("./output/",baseCase$year1,"_",baseCase$year2, baseCase$rcp,"/")

baseCase = list("year1"=2010,"year2"=2020)

filesToDiff = c("studyAreaXY_scores"
                ,"studyArea_rainfall"
                ,"studyArea_temperature"
                # ,"studyArea_cropDays"
                )
for (crop in cropList){
  for (fileToDiff in filesToDiff){

    for (yearObj in dataToRun){
      config.year1 = yearObj$year1
      config.year2 = yearObj$year2
      rcps = yearObj$rcps
      
      for(rcp in rcps){
        if(rcp == "historical") next
        baseCase$rcp = rcp
        baseCase_prefix = paste0("./output/",baseCase$year1,"_",baseCase$year2, baseCase$rcp,"/")
        baseCase_studyArea_score = read.csv(paste0(baseCase_prefix, crop, "/", fileToDiff,".csv"))
        
        config.prefix = paste0("./output/",config.year1,"_",config.year2,rcp,"/")
        
        studyArea_score = read.csv(paste0(config.prefix, crop, "/", fileToDiff,".csv"))
        diff = studyArea_score - baseCase_studyArea_score
        diff[,c(1,2)] = studyArea_score[,c(1,2)]
        diff_path = paste0(config.prefix, crop, "/", fileToDiff, "_differentFrom",baseCase$year1,"_",baseCase$year2, baseCase$rcp,".csv")
        write.csv(diff, diff_path, row.names = F)
        
      }#rcp in rcps
    }#yearObj in dataToRun
    
  }
}

