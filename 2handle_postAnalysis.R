#need R 4.3.0
rm(list=ls())
.libPaths("C:/Program Files/R/R-4.3.0/library")
library(dplyr)
setwd("D:/websys/作物適栽度/global_case/")
outputPath_allCase=c("./GDD-rainfed/"
                     ,"./GDD-Rainfed+Irrigation/"
                     ,"./N-GDD-Rainfed/"
                     ,"./N-GDD-Rainfed+Irrigation/")

top15Contry_eachCrop_area_production =  read.csv("./data/top30Contry_eachCrop_area_production2.csv",stringsAsFactors =F)
config.EcoCrop_zone = './data/crop V20_GDD_V.csv'
ecoCrop_zone=read.csv(config.EcoCrop_zone,stringsAsFactors=F)

#累積suitability > 實際面積, suitability平均*0.8作為cutoff
config.cut_off_avg08 = F

config.isConsider_p = T
config.isForAsia_mountain = F

if (config.isConsider_p){
  
  config.fileStudyAreaXY_P_15ppm = paste0('./data/studyAreaXY_world_P_5ppm.csv')
  # config.fileStudyAreaXY_P_15ppm = paste0('./data/studyAreaXY_world_P_15ppm.csv')
  studyArea_score_P_15ppm = read.csv(config.fileStudyAreaXY_P_15ppm)
  
  if (config.isForAsia_mountain){
    
    top15Contry_eachCrop_area_production =  read.csv("./data/fao_Asia_07142025.csv",stringsAsFactors =F)
    config.fileStudyAreaXY_asia_mountain_P_15ppm = paste0('./data/studyAreaXY_asia_mountain_P_15ppm_mountainName.csv')
    studyAreaXY_asia_mountain_P_15ppm = read.csv(config.fileStudyAreaXY_asia_mountain_P_15ppm)
    asia_mountain_bound = !is.na(studyAreaXY_asia_mountain_P_15ppm[["P_15PPM_FORASIAMOUNTAIN"]])
    studyAreaXY_asia_mountain_P_15ppm[["isAsia_mountain"]] = 0
    studyAreaXY_asia_mountain_P_15ppm[["isAsia_mountain"]][asia_mountain_bound] = 1
    
    ecoCrop_zone = ecoCrop_zone[which(ecoCrop_zone$Crops=="Rice"),]#only consider 'Rice'
    
    #求每個 COUNTRY中 不同mountain_Path 占比 
    df = studyAreaXY_asia_mountain_P_15ppm
    # 移除缺少 COUNTRY 或 mountain_Path 的列
    df_filtered <- subset(df, isAsia_mountain==1 & !is.na(COUNTRY) & !is.na(mountain_Path))
    
    # 計算每個 COUNTRY 與 mountain_Path 的數量
    result <- df_filtered %>%
      group_by(COUNTRY, mountain_Path) %>%
      summarise(count = n(), .groups = "drop") %>%
      group_by(COUNTRY) %>%
      mutate(total = sum(count),
             percentage = count / total) %>%
      arrange(COUNTRY, desc(percentage))
    
    write.csv(result, "./1output_country_AsiaMountain_path_percentage.csv", row.names = FALSE)
    
  }
}




for(config.outputPath in outputPath_allCase){
  print(config.outputPath)
  
  config.fileStudyAreaXY_country =  paste0(config.outputPath,'studyAreaXY_country.csv')
  source("./code/postAnalysis.R")
}

