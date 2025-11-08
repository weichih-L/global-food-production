#need R 4.3.0

# config.outputPath = "./GDD-rainfed/"


# install.packages("fields")
# install.packages("ncdf4")
# source("./code/src_function_ncdf4.R")
# source("./code/function_ncToXYDayData.R")
# source("./code/function_ncToXY_pH.R")

library(MASS)

# install.packages("MKinfer")
library(MKinfer)

# install.packages("ggplot2")
library(ggplot2)
# library(ggplot2)

# library(gstat)
# library(sp)
# library(shapefiles)
# library(maptools)
# library(raster)
# library(plyr)

config.isUseGDD = TRUE

# config.isUseGDD = F
# config.EcoCrop_zone = './data/crop V20.csv'

config.mask="./data/mask/land_frac.nc"
config.isUseIrrigate = T
config.irrigate_rainfallBase = "./data/pr_day/ssp245/pr_day_TaiESM1_ssp245_2010_2020.nc"
config.irrigate = "./data/EFxPER.csv"
# if (config.isUseIrrigate){
#   irrigate = read.csv(config.irrigate,stringsAsFactors=F)
#   
#   irrigate_rainfallBase <- fun_read_nc(config.irrigate_rainfallBase)
#   mask  <- fun_read_nc(config.mask)
#   output=fun_ncToXYDayData(irrigate_rainfallBase,"pr",mask)
#   irrigate_rainfallBase = output[["pr"]]
# }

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
for(year in c(2040,2090)){
  dataCount = dataCount+1
  dataToRun[[dataCount]] = list("year1" = year,"year2" = year + 10
                                ,rcps =  rcps_climateChange)
}


config.fileStudyAreaXY = paste0(config.outputPath,'studyAreaXY.csv')
# config.ecoZone = './data/zone/EcoZonerasterized_savedWGS84.csv'
config.ecoZone = './data/studyAreaXY EZ_CZ SpatialJoin1.csv'
# config.ecoZoneStudyArea =  paste0(config.outputPath,'ecoZoneStudyArea.csv')

config.pH_fname="./data/ph_sub/Soil_pH.csv"
config.pHStudyArea =  paste0(config.outputPath,'Soil_pH.csv')




ecoZone_studyArea = read.csv(config.ecoZone,stringsAsFactors=F)




cropList0 = c()
for(tm_ecoCrop_zone in 1:nrow(ecoCrop_zone)){
  row=ecoCrop_zone[tm_ecoCrop_zone,]
  crop=paste0(row$Crops)
  crop <- tolower(crop)
  cropList0 = c(cropList0,crop)
}
cropList0 = unique(cropList0)

# top15Contry_eachCrop =  read.csv("./data/top15Contry_eachCrop.csv",stringsAsFactors =F)
top15Contry_eachCrop = NULL
maxLen = 0
for (crop in cropList0){
  bool = top15Contry_eachCrop_area_production$Crop == crop
  
  if (config.isForAsia_mountain){
    bool = top15Contry_eachCrop_area_production$Crop == crop & top15Contry_eachCrop_area_production$Is_Asia == 1
  }
  
  country = top15Contry_eachCrop_area_production$C_Name[bool]
  
  # 更新最大長度
  maxLen = max(maxLen, length(country))
  
  # 將補齊為最大長度
  if (length(country) < maxLen) {
    country = c(country, rep("", maxLen - length(country)))
  }
  
  # 同時補齊現有的 top15Contry_eachCrop 欄位
  if (!is.null(top15Contry_eachCrop)) {
    for (i in 1:ncol(top15Contry_eachCrop)) {
      if (nrow(top15Contry_eachCrop) < maxLen) {
        top15Contry_eachCrop[, i] = c(top15Contry_eachCrop[, i], rep("", maxLen - nrow(top15Contry_eachCrop)))
      }
    }
  }
  
  if (is.null(top15Contry_eachCrop)) {
    top15Contry_eachCrop = data.frame(country, stringsAsFactors = FALSE)
  } else {
    top15Contry_eachCrop = cbind(top15Contry_eachCrop, country)
  }
}

top15Contry_eachCrop = as.data.frame(top15Contry_eachCrop)
names(top15Contry_eachCrop) = cropList0



##############
# for (yearObj in dataToRun){
#   config.year1 = yearObj$year1
#   config.year2 = yearObj$year2
#   rcps = yearObj$rcps
# 
#   for(rcp in rcps){
# 
#     config.pr_fname0="./data/pr_day/@RCP情境/pr_day_TaiESM1_@RCP情境_@起始年分_@結束年分.nc"
#     config.tas_fname0="./data/tas_day/@RCP情境/tas_day_TaiESM1_@RCP情境_@起始年分_@結束年分.nc"
#     
#     config.pr_fname = gsub("@起始年分", config.year1, config.pr_fname0)
#     config.pr_fname = gsub("@結束年分", config.year2, config.pr_fname)
#     config.pr_fname = gsub("@RCP情境", rcp, config.pr_fname)
#     
#     config.tas_fname = gsub("@起始年分", config.year1, config.tas_fname0)
#     config.tas_fname = gsub("@結束年分", config.year2, config.tas_fname)
#     config.tas_fname = gsub("@RCP情境", rcp, config.tas_fname)
# 
#     config.prefix = paste0(config.outputPath,config.year1,"_",config.year2,rcp,"/")
#     # dir.create(config.prefix)
#     # dir.create(paste0(config.prefix,"temp"))
# 
#     # source("./code/rainfall_temp_toStudyArea.R")#create studyAreaXY.csv
#     # source("./code/pH_toStudyArea.R")
# 
# 
#     studyAreaXY_country = read.csv(config.fileStudyAreaXY_country,stringsAsFactors = F)
# 
#     ecoZoneKey = paste0(rcp,".",config.year1,".",config.year2)
#     studyAreaXY_country_score = cbind(studyAreaXY_country
#                                       ,ecoZone_studyArea[[ecoZoneKey]])
#     nc = ncol(studyAreaXY_country_score)
#     names(studyAreaXY_country_score)[nc]="climateZone"
# 
# 
# 
# 
# 
# 
# 
#     # cropCodeList = paste0(1:nrow(ecoCrop_zone))
#     cropList = c()
#     for(tm_ecoCrop_zone in 1:nrow(ecoCrop_zone)){
#       row=ecoCrop_zone[tm_ecoCrop_zone,]
#       crop=paste0(row$Crops,"_",row$Species)
#       cropList = c(cropList,crop)
# 
#       # config.outputPrefix = paste0(config.prefix,"temp/",crop,"_",row$Species_type,"/")
#       # dir.create(config.outputPrefix)
#       #
#       #
#       # config.fileXYScoreStudyArea = paste0(config.outputPrefix,"studyAreaXY_scores",".csv")
#       #
#       # # source('./code/load_scoreFunction.R')
#       # #
#       # # if (config.isUseGDD){
#       # #   source('./code/handle_studyArea_cropDay.R')
#       # # }else{
#       # #   source('./code/handle_studyArea_cropDay_noGDD.R')
#       # # }
#       # #
#       # # source('./code/handle_studyArea_scores.R')
#     }
# 
# 
#     #merge two same species with the maximum final_score
#     cropList = unique(cropList)
#     cropCodeList = paste0(unique(ecoCrop_zone$Species_code))
#     cropCount = 0
# 
#     for(crop in cropList){
# 
#       species_folder = paste0(config.prefix,crop,"/")
# 
#       studyAreaXY_score_path = paste0(species_folder,"/","studyAreaXY_scores.csv")
# 
#       studyArea_score = read.csv(studyAreaXY_score_path)
#       # studyArea_cropDay = read.csv(paste0(species_folder,"/","studyArea_cropDays.csv"))
#       # studyArea_rainfall = read.csv(paste0(species_folder,"/","studyArea_rainfall.csv"))
#       # studyArea_temperature = read.csv(paste0(species_folder,"/","studyArea_temperature.csv"))
# 
# 
# 
#       cropCount = cropCount+1
#       # studyAreaXY_country_score =
#       #   cbind(studyAreaXY_country_score, studyArea_score$final * studyArea_score$isFitItsEcoZone)
#       studyAreaXY_country_score =
#         cbind(studyAreaXY_country_score, studyArea_score[["final_FitEcoZone"]])
#       names(studyAreaXY_country_score)[ncol(studyAreaXY_country_score)] = cropCodeList[cropCount]
# 
# 
# 
# 
#       #draw top 15 country
#       top15Contry = as.data.frame(top15Contry_eachCrop[,cropCount])
#       names(top15Contry) = "country"
# 
#       # Reorder factor levels
#       studyAreaXY_country_score$countryTop15 <- factor(studyAreaXY_country_score$COUNTRY,
#                                                        top15Contry$country)
# 
#       studyAreaXY_top15Country_score = subset(studyAreaXY_country_score
#                                               , !is.na(studyAreaXY_country_score$countryTop15))
#       ggplt <- ggplot(studyAreaXY_top15Country_score, aes(x=countryTop15, y=.data[[paste0(cropCount)]], fill=countryTop15)) +
#         geom_boxplot(outlier.colour="red", outlier.shape=16,
#                      outlier.size=1, notch=F) +
#        labs(title="",
#              x ="Country", y = paste0(gsub("_", "",crop)," Suitability")) +
#       theme(legend.position="none",text=element_text(size=12,  family="Times New Roman"))
#       
#       ggpltPath = paste0(species_folder,"/boxplot_top15Country.png")
#       # filePath = paste0("./AQ_monthReoprtFile/","test.png")
#       png(ggpltPath, width = 900, height = 250)
#       print(ggplt)
#       dev.off()
#     }
# 
# 
#     source(paste0('./code/handle_groupBy.R'))
# 
# 
#   }#for(rcp in rcps)
# }#for (yearObj in dataToRun)
# 
###########










##calculate score - baseCase_score
# baseCase = list("year1"=2010,"year2"=2020
#              ,rcp = "ssp245")
# baseCase_prefix = paste0(config.outputPath,baseCase$year1,"_",baseCase$year2, baseCase$rcp,"/")




#1. for crop change rate between future and history for each country 
#2. for t-test
studyAreaXY_country = read.csv(config.fileStudyAreaXY_country,stringsAsFactors = F)

baseCase = list("year1"=2000,"year2"=2009,"rcp"="historical")

cropList = c()
for(tm_ecoCrop_zone in 1:nrow(ecoCrop_zone)){
  row=ecoCrop_zone[tm_ecoCrop_zone,]
  crop=paste0(row$Crops,"_",row$Species)
  cropList = c(cropList,crop)
}
cropList = unique(cropList)

fileToDiff="COUNTRY_crop"

# #########
# for (yearObj in dataToRun){
#   config.year1 = yearObj$year1
#   config.year2 = yearObj$year2
#   rcps = yearObj$rcps
# 
#   for(rcp in rcps){
#     if(rcp == "historical") next
#     # baseCase$rcp = rcp
#     baseCase_prefix = paste0(config.outputPath,baseCase$year1,"_",baseCase$year2, baseCase$rcp,"/")
#     data_baseCase = read.csv(paste0(baseCase_prefix, "/", fileToDiff,".csv"))
# 
#     config.prefix = paste0(config.outputPath,config.year1,"_",config.year2,rcp,"/")
# 
#     data_toCompare = read.csv(paste0(config.prefix, "/", fileToDiff,".csv"))
# 
#     index = 0
#     for(crop in cropList){
# 
#       #1. for crop change rate between future and history for each country
#       diff = matrix(0,nrow(data_baseCase),1)
#       diff = as.data.frame(diff)
#       names(diff)[1]=c("country")
#       diff[["country"]] =  data_baseCase$COUNTRY
# 
#       index = index+1
#       diff[[paste0(crop,baseCase$year1)]] = data_baseCase[[paste0("suitability_mean_",index)]]
#       diff[[paste0(crop,config.year2)]] = data_toCompare[[paste0("suitability_mean_",index)]]
#       diff[[paste0(crop,"change")]] = diff[[paste0(crop,config.year2)]] - diff[[paste0(crop,baseCase$year1)]]
#       diff[[paste0(crop,"%")]] = 100*diff[[paste0(crop,"change")]]/diff[[paste0(crop,baseCase$year1)]]
#       diff[[paste0(crop,"%")]] = round(diff[[paste0(crop,"%")]],2)
# 
# 
#       top15Contry = as.data.frame(top15Contry_eachCrop[,index])
#       names(top15Contry) = "country"
# 
#       output = merge(x = top15Contry, y = diff, by = "country", all.x = TRUE)
#       output = output[rank(top15Contry$country),]
# 
#       output_path = paste0(config.prefix, "/", fileToDiff,crop, "_differentFrom",baseCase$year1,"_",baseCase$year2, baseCase$rcp,".csv")
#       write.csv(output, output_path, row.names = F)
# 
# 
# 
# 
# 
#       #2. for t-test
# 
#       #study area score baseCase
#       species_folder = paste0(baseCase_prefix,crop,"/")
#       studyAreaXY_score_path = paste0(species_folder,"/","studyAreaXY_scores.csv")
#       studyArea_score = read.csv(studyAreaXY_score_path)
# 
#       studyAreaXY_country_score_baseCase =
#         cbind(studyAreaXY_country, studyArea_score[["final_FitEcoZone"]])
#       names(studyAreaXY_country_score_baseCase)[ncol(studyAreaXY_country_score_baseCase)] = index
#       # Reorder factor levels
#       studyAreaXY_country_score_baseCase$countryTop15 <- factor(studyAreaXY_country_score_baseCase$COUNTRY,
#                                                                 top15Contry$country)
# 
#       studyAreaXY_top15Country_score_baseCase = subset(studyAreaXY_country_score_baseCase
#                                                        , !is.na(studyAreaXY_country_score_baseCase$countryTop15))
# 
# 
#       #study area score
#       species_folder = paste0(config.prefix,crop,"/")
#       studyAreaXY_score_path = paste0(species_folder,"/","studyAreaXY_scores.csv")
#       studyArea_score = read.csv(studyAreaXY_score_path)
# 
#       studyAreaXY_country_score =
#         cbind(studyAreaXY_country, studyArea_score[["final_FitEcoZone"]])
#       names(studyAreaXY_country_score)[ncol(studyAreaXY_country_score)] = index
#       # Reorder factor levels
#       studyAreaXY_country_score$countryTop15 <- factor(studyAreaXY_country_score$COUNTRY,
#                                                        top15Contry$country)
# 
#       studyAreaXY_top15Country_score = subset(studyAreaXY_country_score
#                                               , !is.na(studyAreaXY_country_score$countryTop15))
# 
# 
# 
#       tTest = as.data.frame(matrix(0,length(top15Contry$country),5))
#       names(tTest) = c("country","pvalue","is_significant"
#                        ,paste0("mean",baseCase$year1),paste0("mean",config.year2))
# 
#       index_country=0
#       for(country in top15Contry$country){
#         index_country=index_country+1
#         aa = studyAreaXY_top15Country_score_baseCase$countryTop15 == country
#         a = studyAreaXY_top15Country_score_baseCase[[paste0(index)]][aa]
#         bb = studyAreaXY_top15Country_score$countryTop15 == country
#         b = studyAreaXY_top15Country_score[[paste0(index)]][bb]
# 
#         # if (length(a)<10 || length(b)< 10 || sd(a)==0 || sd(b)==0){
#         if (length(a)< 10 || length(b)< 10 ){
#           tTest[index_country,]=c(country, paste0("data count is ",length(a),", not enough to test"), ""
#                                   , round(mean(a),3)
#                                   , round(mean(b),3))
#           next
#         }
#         
#         # zero_proportion_a <- sum(a == 0) / length(a)
#         # zero_proportion_b <- sum(b == 0) / length(b)
#         # if (zero_proportion_a > 0.8 || zero_proportion_b > 0.8 ){
#         #   tTest[index_country,]=c(country, paste0("too much zero data to test"), ""
#         #                           , round(mean(a),3)
#         #                           , round(mean(b),3))
#         #   next
#         # }
#         
#         if (sd(a)==0 || sd(b)==0){
#           tTest[index_country,]=c(country, "data without variation to test", ""
#                                   , round(mean(a),3)
#                                   , round(mean(b),3))
#           next
#         }
#         result = perm.t.test(a,b, alternative = "two.sided",
#                              paired = F, R = 99)
#         is_significant = result$p.value<0.05
#         tTest[index_country,]=c(country, result$p.value, is_significant
#                                 , round(result$estimate[1],3)
#                                 , round(result$estimate[2],3))
#       }
# 
#       output_path = paste0(config.prefix, "/",crop, "_t_test_with_",baseCase$year1,"_",baseCase$year2, baseCase$rcp,".csv")
#       write.csv(tTest, output_path, row.names = F)
# 
#       # print(output_path)
# 
# 
#     }#for(crop in cropList){
# 
# 
# 
#   }#rcp in rcps
# }#yearObj in dataToRun
# 
# 
# ############
# 





#1. for cumSum score until fit harvest area 2000
#2. use cut_off in 2000 as cut-off to find length(score in 2022 >= the cut-off) 
#   as the estimated-harvestArea in 2022
#3. for cumSum score until fit harvest area 2022
baseCase = list("year1"=2000,"year2"=2009,"rcp"="historical")

config.fileStudyAreaXY_croplandProp = paste0(config.outputPath,'studyAreaXY_croplandProp.csv')
studyArea_score_croplandProp = read.csv(config.fileStudyAreaXY_croplandProp)






rcps = rcps_climateChange

productionToRun=list()
productionToRun[[1]] = list("year1"=2010,"year2"=2020
                            ,"areaFieldName" = "area_2013"
                            ,"productionFieldName" = "production_2013")

productionToRun[[2]] = list("year1"=2020,"year2"=2030
                      ,"areaFieldName" = "area_2022"
                      ,"productionFieldName" = "production_2022")

productionToRun[[3]] = list("year1"=2030,"year2"=2040
                            ,"areaFieldName" = "area_2022"
                            ,"productionFieldName" = "production_2022")

productionToRun[[4]] = list("year1"=2040,"year2"=2050
                            ,"areaFieldName" = "area_2022"
                            ,"productionFieldName" = "production_2022")

productionToRun[[5]] = list("year1"=2050,"year2"=2060
                            ,"areaFieldName" = "area_2022"
                            ,"productionFieldName" = "production_2022")

productionToRun[[6]] = list("year1"=2060,"year2"=2070
                            ,"areaFieldName" = "area_2022"
                            ,"productionFieldName" = "production_2022")

productionToRun[[7]] = list("year1"=2070,"year2"=2080
                            ,"areaFieldName" = "area_2022"
                            ,"productionFieldName" = "production_2022")

productionToRun[[8]] = list("year1"=2080,"year2"=2090
                            ,"areaFieldName" = "area_2022"
                            ,"productionFieldName" = "production_2022")

productionToRun[[9]] = list("year1"=2090,"year2"=2100
                            ,"areaFieldName" = "area_2022"
                            ,"productionFieldName" = "production_2022")

climateZone_eachCountryProportion =  read.csv("./data/climateZone_counts_summary_6crops_0821.csv",stringsAsFactors =F)
climateZones = sort(unique(climateZone_eachCountryProportion$climateZone))
climateZones = 0:max(climateZones)

dict_country_rcp_climateZoneProp = list()
for(rowId in 1:nrow(climateZone_eachCountryProportion)){
  row = climateZone_eachCountryProportion[rowId,]
  country = trimws(row$Country)
  
  if (is.null(dict_country_rcp_climateZoneProp[[country]])){
    dict_country_rcp_climateZoneProp[[country]]= list()
    
    for(rcp in rcps_climateChange){
      for(year in seq(2010,2090,10)){
        rcp_year = paste0(rcp,"_",year)
        dict_country_rcp_climateZoneProp[[country]][[rcp_year]] = rep(0,length(climateZones))
      }
    }
  }
  
  climateZone = row$climateZone
  
  for(rcp in rcps_climateChange){
    for(year in seq(2010,2090,10)){
      rcp_year = paste0(rcp,"_",year)
      value = row[[rcp_year]]
      if (is.na(value)){
        value = 0
      }
      dict_country_rcp_climateZoneProp[[country]][[rcp_year]][climateZone+1] = value
    }
  }
}

# dict_country_rcp_climateZoneProp[["美國"]] = list()
# dict_country_rcp_climateZoneProp[["美國"]][["ssp126_2010"]] = c(0:18)






# config.year1 = 2020
# config.year2 = 2030
# areaFieldName = "area_2022"
# productionFieldName = "production_2022"

for(product in productionToRun){
  
  # product = productionToRun[[1]]
  # product = productionToRun[[2]]
  
  config.year1 = product$year1
  config.year2 = product$year2
  areaFieldName = product$areaFieldName
  productionFieldName = product$productionFieldName
  
  
  for(rcp in rcps){
    # rcp = "ssp126"
    
    if(rcp == "historical") next
    baseCase_prefix = paste0(config.outputPath,baseCase$year1,"_",baseCase$year2, baseCase$rcp,"/")
    
    config.prefix = paste0(config.outputPath,config.year1,"_",config.year2,rcp,"/")
    
    corr_crops = c()
    corr_pValue_crops = c()
    corr_cropAreas = c()
    corr_pValue_cropAreas = c()
    
    crops_suitability_toHarvestArea2000 = list()
    for(crop in cropList){
      crop_ = tolower(gsub("__" , "" , crop))
      crops_suitability_toHarvestArea2000[[crop_]] = "a"
    }
    studyAreaXY_top15Country_score_allCrops = studyAreaXY_country

    
    index = 0
    for(crop in cropList){
      index = index+1
      
      country_lastPeriod_area = c()
      country_lastPeriod_production = c()
      country_production_area_coef = c()
      
      #crop="Rice__"
      #index=1
      
      if (config.year1 != 2010){
        path0 = paste0(config.outputPath,"2010_2020",rcp, "/",crop, "_areaAdjustCoef_eachClimateZone_basedOn2010_2000",".csv")
        areaAdjustCoef_eachClimateZone = read.csv(path0, stringsAsFactors =F)
      }

      
      
      top15Contry = as.data.frame(top15Contry_eachCrop[,index])
      names(top15Contry) = "country"
      top15Contry = top15Contry[which(top15Contry[["country"]] != ""), , drop = FALSE]
      
      #for cumSum score until fit harvest area
      
      #study area score baseCase
      species_folder = paste0(baseCase_prefix,crop,"/")
      studyAreaXY_score_path = paste0(species_folder,"/","studyAreaXY_scores.csv")
      studyArea_score = read.csv(studyAreaXY_score_path)
      

      
      final_FitEcoZone = studyArea_score[["final_FitEcoZone"]] * studyArea_score_croplandProp[["croplandProp"]]
      # if (config.isConsider_p){
      #   
      #   final_FitEcoZone = studyArea_score[["final_FitEcoZone"]] * studyArea_score_croplandProp[["croplandProp"]] * 
      #     studyArea_score_P_15ppm[["MAJORITY"]]
      #   
      #   if(config.isForAsia_mountain){
      #     final_FitEcoZone = studyArea_score[["final_FitEcoZone"]] * studyArea_score_croplandProp[["croplandProp"]] *
      #       studyAreaXY_asia_mountain_P_15ppm[["MAJORITY"]] * studyAreaXY_asia_mountain_P_15ppm[["isAsia_mountain"]]
      #   }
      # }
      
      studyAreaXY_country_score_baseCase =
        cbind(studyAreaXY_country, final_FitEcoZone)
      names(studyAreaXY_country_score_baseCase)[ncol(studyAreaXY_country_score_baseCase)] = index
      # Reorder factor levels
      studyAreaXY_country_score_baseCase$countryTop15 <- factor(studyAreaXY_country_score_baseCase$COUNTRY,     
                                                                top15Contry$country)
      
      studyAreaXY_top15Country_score_baseCase = subset(studyAreaXY_country_score_baseCase
                                                       , !is.na(studyAreaXY_country_score_baseCase$countryTop15))
      
      
      #study area score
      species_folder = paste0(config.prefix,crop,"/")
      studyAreaXY_score_path = paste0(species_folder,"/","studyAreaXY_scores.csv")
      studyArea_score = read.csv(studyAreaXY_score_path)
      
      final_FitEcoZone = studyArea_score[["final_FitEcoZone"]] * studyArea_score_croplandProp[["croplandProp"]]
      if (config.isConsider_p){
        
        final_FitEcoZone = studyArea_score[["final_FitEcoZone"]] * studyArea_score_croplandProp[["croplandProp"]] * 
          studyArea_score_P_15ppm[["MAJORITY"]]
        
        if(config.isForAsia_mountain){
          final_FitEcoZone = studyArea_score[["final_FitEcoZone"]] * studyArea_score_croplandProp[["croplandProp"]] *
            studyAreaXY_asia_mountain_P_15ppm[["MAJORITY"]] * studyAreaXY_asia_mountain_P_15ppm[["isAsia_mountain"]]
        }
      }

      

      
      crop_ = tolower(gsub("__" , "" , crop))
      studyAreaXY_top15Country_score_allCrops[[crop_]] = final_FitEcoZone
      
    
      
      studyAreaXY_country_score =
        cbind(studyAreaXY_country, final_FitEcoZone)
      names(studyAreaXY_country_score)[ncol(studyAreaXY_country_score)] = index
      # Reorder factor levels
      studyAreaXY_country_score$countryTop15 <- factor(studyAreaXY_country_score$COUNTRY,     
                                                       top15Contry$country)
      
      studyAreaXY_top15Country_score = subset(studyAreaXY_country_score
                                              , !is.na(studyAreaXY_country_score$countryTop15))
      
      
      suitability_toHarvestArea2000 = as.data.frame(matrix(0,length(top15Contry$country),5))
      names(suitability_toHarvestArea2000) = c("country","suitability_toHarvestArea2000"
                                               ,"harvestArea_estimate","harvestArea_real"
                                               ,"suitability_all")
      
      # suitability_toHarvestArea2022 = as.data.frame(matrix(0,length(top15Contry$country),2))
      # names(suitability_toHarvestArea2022) = c("country","suitability_toHarvestArea2022")
      
      estimate_harvestArea = as.data.frame(matrix(0,length(top15Contry$country),7))
      names(estimate_harvestArea) = c("country"
                                      ,"harvestArea_estimate",product$areaFieldName
                                      ,"diff","diff_percent"
                                      ,"production_estimate",product$productionFieldName)
      
      areaAdjustCoef_eachCountry = c()
      productAdjustCoef_eachCountry = c()
      index_country=0
      for(country in top15Contry$country){
        if (country == "") next
        
        index_country=index_country+1
        
        #country="China"
        #index_country=4
        
        aa = studyAreaXY_top15Country_score_baseCase$countryTop15 == country
        a = studyAreaXY_top15Country_score_baseCase[[paste0(index)]][aa]
        bb = studyAreaXY_top15Country_score$countryTop15 == country
        b = studyAreaXY_top15Country_score[[paste0(index)]][bb]
        
        
        rowIndex = index_country + (index-1) * length(top15Contry$country)
        
        #1. for cumSum score until fit harvest area 2000
        cellArea = 125*100/0.01 #ha
        contry_harvestArea_baseCase = top15Contry_eachCrop_area_production$area_2000[rowIndex]
        contry_harvestArea_baseCase = as.numeric(contry_harvestArea_baseCase)/cellArea 
        scoreSort_base = rev(sort(a))
        scoreCumSum_base = cumsum(scoreSort_base)
        index_cumSum_biggerThanHarvestArea = which(scoreCumSum_base > contry_harvestArea_baseCase)
        
        if(length(index_cumSum_biggerThanHarvestArea) == 0){
          # cut_off = "cannot achieve"
          cut_off = 0
        }else if (config.cut_off_avg08){
          cut_off <- mean(scoreSort_base[1:index_cumSum_biggerThanHarvestArea[1]]) * 0.8
        }else{
          cut_off = scoreSort_base[index_cumSum_biggerThanHarvestArea[1]]
        }

        
        id_a = which(a >= cut_off)
        contry_harvestArea_estimate_baseCase = sum(a[id_a])
        #contry_harvestArea_estimate_baseCase = scoreCumSum_base[index_cumSum_biggerThanHarvestArea[1]]
        
        suitability_toHarvestArea2000[index_country,] =
          c(country
            , cut_off
            , contry_harvestArea_estimate_baseCase * cellArea
            , contry_harvestArea_baseCase * cellArea
            , paste(round(scoreSort_base,1), collapse = ",")
            )
        output_path0 = paste0(baseCase_prefix, "/",crop, "_suitability_toHarvestArea_",baseCase$year1,".csv")
        write.csv(suitability_toHarvestArea2000, output_path0, row.names = F)
        
        production_baseCase = as.numeric(top15Contry_eachCrop_area_production$production_2000[rowIndex])
        production_area_coef = production_baseCase / as.numeric(top15Contry_eachCrop_area_production$area_2000[rowIndex])
        
        
        #2. use cut_off in 2000  to find length(score in 2022 >= the cut-off) 
        #   as the estimated-harvestArea in 2022
        contry_harvestArea = top15Contry_eachCrop_area_production[[areaFieldName]][rowIndex] #contry_harvestArea 2022
        contry_harvestArea = as.numeric(contry_harvestArea)/cellArea 
        
        # contry_harvestArea_estimate = length(which(b>=cut_off))
        
        id_b = which(b>=cut_off)
        # if (length(id_b) == 0){
        #   id_b = which(b >= cut_off * 0.8)
        # }
        
        
        
        
        #參考"上個時期的實際面積"當作推估面積
        if (config.year1 == 2010){
          lastPeriod = "2000"
        }else if (config.year1 == 2020){
          lastPeriod = "2013"
        }
        else if (config.year1 > 2020){
          lastPeriod = "2022"
        }
        lastPeriod_area = paste0("area_",lastPeriod)
        contry_harvestArea_lastPeriod = top15Contry_eachCrop_area_production[[lastPeriod_area]][rowIndex]
        contry_harvestArea_lastPeriod = as.numeric(contry_harvestArea_lastPeriod)/cellArea 
        
        if (length(id_b) > 0 && sum(b[id_b]) > 0 ){
          contry_harvestArea_estimate = sum(b[id_b])
          
          contry_harvestArea_estimate = contry_harvestArea_lastPeriod * 0.5 + contry_harvestArea_estimate * 0.5
        }else {
          # contry_harvestArea_estimate = 0

          # print(country)
          # print(crop)
          # stop()
          
          contry_harvestArea_estimate = contry_harvestArea_lastPeriod
        }
        
        
        if (config.year1 != 2010){
          # #contry_harvestArea_estimate 乘上 各climateZone的areaAdjustCoef
          # 
          # areaAdjustCoef = areaAdjustCoef_eachClimateZone[["areaAdjustCoef"]] *
          #           dict_country_rcp_climateZoneProp[[country]][[paste0(rcp,"_",config.year1)]]
          # areaAdjustCoef = sum(areaAdjustCoef)
          # if (areaAdjustCoef < 0) {
          #   areaAdjustCoef = 1
          # }
          # contry_harvestArea_estimate = contry_harvestArea_estimate * areaAdjustCoef
        }
        
        
        diff_area = contry_harvestArea-contry_harvestArea_estimate
        
        
        if (config.year1 > 2020){##採用2013的收成量與面積推估production_area_coef
          production_baseCase = as.numeric(top15Contry_eachCrop_area_production$production_2013[rowIndex])
          production_area_coef = production_baseCase / as.numeric(top15Contry_eachCrop_area_production$area_2013[rowIndex])
        }
        
        production_estimate = production_area_coef * (contry_harvestArea_estimate * cellArea)
        production_real = top15Contry_eachCrop_area_production[[productionFieldName]][rowIndex]
        
        
        if (config.year1 != 2010){
          # #production_estimate 乘上 各climateZone的productAdjustCoef
          # 
          # productAdjustCoef = areaAdjustCoef_eachClimateZone[["productAdjustCoef"]] *
          #   dict_country_rcp_climateZoneProp[[country]][[paste0(rcp,"_",config.year1)]]
          # productAdjustCoef = sum(productAdjustCoef)
          # if (productAdjustCoef < 0) {
          #   productAdjustCoef = 1
          # }
          # production_estimate = production_estimate * productAdjustCoef
        }
        country_production_area_coef = c(country_production_area_coef, production_area_coef)
        country_lastPeriod_area = c(country_lastPeriod_area, contry_harvestArea_lastPeriod* cellArea)
        country_lastPeriod_production = c(country_lastPeriod_production
                                          , top15Contry_eachCrop_area_production[[paste0("production_",lastPeriod)]][rowIndex] )
        
        
        estimate_harvestArea[index_country,] =
          c(country
            , contry_harvestArea_estimate * cellArea
            , contry_harvestArea * cellArea
            , diff_area * cellArea
            , diff_area/contry_harvestArea*100
            , production_estimate
            , production_real)
        
        output_path0 = paste0(config.prefix , "/",crop, "_estimateHarvestArea_basedOnCutOff_in",baseCase$year1,".csv")
        write.csv(estimate_harvestArea, output_path0, row.names = F)
        
        
        
        #get areaAdjustCoef, productAdjustCoef
        if (config.year1 == 2010){
          areaAdjustCoef = contry_harvestArea/contry_harvestArea_estimate
          if (contry_harvestArea_estimate == 0){
            areaAdjustCoef = 0
          }
          if (is.na(areaAdjustCoef)){
            areaAdjustCoef = 0
          }
          areaAdjustCoef_eachCountry = c(areaAdjustCoef_eachCountry, areaAdjustCoef)
          
          
          productAdjustCoef = production_real/production_estimate
          if (is.nan(production_estimate) || production_estimate == 0){
            productAdjustCoef = 0
          }
          if (is.na(productAdjustCoef)){
            productAdjustCoef = 0
          }
          productAdjustCoef_eachCountry = c(productAdjustCoef_eachCountry, productAdjustCoef)
        }


        
        # #3. for cumSum score until fit harvest area 2022
        # scoreSort = rev(sort(b))
        # scoreCumSum = cumsum(scoreSort)
        # index_cumSum_biggerThanHarvestArea = which(scoreCumSum > contry_harvestArea)
        # 
        # if(length(index_cumSum_biggerThanHarvestArea) == 0){
        #   cut_off = "cannot achieve"
        # }else{
        #   cut_off = scoreSort_base[index_cumSum_biggerThanHarvestArea[1]]
        # }
        # 
        # suitability_toHarvestArea2022[index_country,] =
        #   c(country, cut_off)
        # output_path0 = paste0(config.prefix, "/",crop, "_suitability_toHarvestArea_2022",".csv")
        # write.csv(suitability_toHarvestArea2022, output_path0, row.names = F)
        
        
      }# for(country in top15Contry$country){
      
      crop_ = tolower(gsub("__" , "" , crop))
      crops_suitability_toHarvestArea2000[[crop_]] = 
        cbind(suitability_toHarvestArea2000[,1:2]
              ,country_lastPeriod_area
              ,country_lastPeriod_production
              ,country_production_area_coef)
      names(crops_suitability_toHarvestArea2000[[crop_]])[3] = lastPeriod_area
      names(crops_suitability_toHarvestArea2000[[crop_]])[4] = paste0("production_",lastPeriod)
      names(crops_suitability_toHarvestArea2000[[crop_]])[5] = "production_area_coef"
      
      
      if (config.year1 == 2010){
        #get areaAdjustCoef for each climateZone
        
        rcp_year = paste0(rcp,"_",config.year1)
        
        # A <- matrix(c(0.2, 0.5, 0.3, 0,   0,   0, # coeff. for first equation 0.2x + 0.5y + 0.3z = 1.5 
        #               0.3, 0,   0,   0.7, 0,   0,    
        #               0,   0.1, 0.6, 0,   0.3, 0  
        #           ), nrow = 3, byrow = TRUE)
        
        A <- c()
        index_country=0
        for(country in top15Contry$country){
          index_country=index_country+1
          
          # A = c(A, rep(0.1,length(climateZoneName)))#need to modify
          zoneCoefs = dict_country_rcp_climateZoneProp[[country]][[rcp_year]]
          if (length(zoneCoefs)==0){
            zoneCoefs = rep(1/length(climateZones),length(climateZones))
          }
          print(paste(country,length(zoneCoefs)))
          A = c(A, zoneCoefs)
        }
        A <- matrix(A, nrow = length(top15Contry$country), byrow = TRUE)
        areaAdjustCoef_eachClimateZone <- ginv(A) %*% areaAdjustCoef_eachCountry
        print(areaAdjustCoef_eachClimateZone)
        
        
        
        productAdjustCoef_eachClimateZone <- ginv(A) %*% productAdjustCoef_eachCountry
        print(productAdjustCoef_eachClimateZone)
        

        areaAdjustCoef_eachClimateZone = as.data.frame(cbind(climateZones, 
                                                             areaAdjustCoef_eachClimateZone,
                                                             productAdjustCoef_eachClimateZone))
        names(areaAdjustCoef_eachClimateZone) = c("climateZone","areaAdjustCoef","productAdjustCoef")
        areaAdjustCoef_eachClimateZone[["areaAdjustCoef"]] = as.numeric(areaAdjustCoef_eachClimateZone[["areaAdjustCoef"]])
        areaAdjustCoef_eachClimateZone[["productAdjustCoef"]] = as.numeric(areaAdjustCoef_eachClimateZone[["productAdjustCoef"]])
        write.csv(areaAdjustCoef_eachClimateZone
                  , paste0(config.prefix, "/",crop, "_areaAdjustCoef_eachClimateZone_basedOn2010_2000",".csv")
                  , row.names = F)
        
        
        areaAdjustCoef_estimate = A%*%areaAdjustCoef_eachClimateZone[["areaAdjustCoef"]]
        productAdjustCoef_estimate = A%*%areaAdjustCoef_eachClimateZone[["productAdjustCoef"]]
        areaAdjustCoef_error = as.data.frame(cbind(top15Contry$country
                                                   ,areaAdjustCoef_eachCountry
                                                   ,areaAdjustCoef_estimate
                                                   ,areaAdjustCoef_eachCountry - areaAdjustCoef_estimate
                                                   
                                                   ,productAdjustCoef_eachCountry
                                                   ,productAdjustCoef_estimate
                                                   ,productAdjustCoef_eachCountry - productAdjustCoef_estimate))
        
        names(areaAdjustCoef_error) = c("country"
                                        ,"areaAdjustCoef","areaAdjustCoef_estimate","error_areaAdjustCoef"
                                        ,"productAdjustCoef","productAdjustCoef_estimate","error_productAdjustCoef")
        write.csv(areaAdjustCoef_error
                  , paste0(config.prefix, "/",crop, "_areaAdjustCoef_error",".csv")
                  , row.names = F)
      }
      
      
      
      corr_result <- cor.test(as.numeric(estimate_harvestArea$harvestArea_estimate)
                              , as.numeric(estimate_harvestArea[[product$areaFieldName]]), method = "pearson")
      corr_cropAreas = c(corr_cropAreas, corr_result[["estimate"]][[1]])
      corr_pValue_cropAreas = c(corr_pValue_cropAreas, corr_result[["p.value"]])
      
      
      corr_result <- cor.test(as.numeric(estimate_harvestArea$production_estimate)
                         , as.numeric(estimate_harvestArea[[product$productionFieldName]]), method = "pearson")
      corr_crops = c(corr_crops, corr_result[["estimate"]][[1]])
      corr_pValue_crops = c(corr_pValue_crops, corr_result[["p.value"]])
      
      
    }#for(crop in cropList){
    
    corr_crops = as.data.frame(cbind(cropList,
                                     corr_cropAreas, 
                                     corr_pValue_cropAreas,
                                     corr_crops, 
                                     corr_pValue_crops))
    names(corr_crops) = c("crop","area_corr","area_p.value","production_corr","production_p.value")
    
    filePath_corr = paste0(config.prefix, "/", "corr_crop_production",".csv")
    if (file.exists(filePath_corr)){
      file.remove(filePath_corr)
    }
    
    if (config.year1 < 2029){
      #實際作物面積資料只到2022年
      write.csv(corr_crops
                , filePath_corr
                , row.names = F)
    }

    
    
    
    source("./code/area_combinedCrops.R")

    

    
  }#rcp in rcps
  
  
  
}#product in productionToRun






# 
# 
# ##### I. if equations > parameters
# # underdetermined system 3 equations, 6 parameters
# A <- matrix(c(0.2, 0.5, 0.3, 0,   0,   0, # coeff. for first equation 0.2x + 0.5y + 0.3z = 1.5 
#               0.3, 0,   0,   0.7, 0,   0,    
#               0,   0.1, 0.6, 0,   0.3, 0  
# ), nrow = 3, byrow = TRUE)
# 
# 
# b <- c(1.5, 1.8, 1.2)
# 
# 
# #1. Least Squares Method
# fit <- lm(b ~ A - 1) # "-1" means no intercept
# solution <- coef(fit)
# print(solution)
# 
# 
# #2. Minimum Norm Solution
# library(MASS)
# solution <- ginv(A) %*% b
# print(solution)
# 
# 
# 
# ##### II. if equations < parameters
# # overdetermined system 3 equations, 2 parameters
# A <- matrix(c(0.5, 0.5, # coeff. for first equation 0.5x + 0.5y = 1 
#               0.3, 0.7,
#               0.6, 0.4), nrow = 3, byrow = TRUE)
# 
# b <- c(1.0, 1.8, 2.1)
# 
# #1. Least Squares Method
# solution <- solve(t(A) %*% A) %*% t(A) %*% b
# print(solution)
# 
# 
# 
