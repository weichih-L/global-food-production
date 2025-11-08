
studyArea_score = matrix(0,nrow(studyAreaXY),5)
studyArea_score = as.data.frame(studyArea_score)
names(studyArea_score)=c("tillering","rainfall","pH","final","isFitItsEcoZone")


studyArea_rainfall = matrix(0,nrow(studyAreaXY),1)
studyArea_temperature = matrix(0,nrow(studyAreaXY),1)
#get score
for(tm in 1:nrow(studyArea_avgTempData)){
  day1 = 1
  day2 = studyArea_day[["dayLength"]][tm]
  if (day2 < 0){
    next
  } 
  
  avgTemp = studyArea_avgTempData[tm,]
  
  temp = mean(as.numeric(avgTemp[day1:day2]),na.rm = T)
  score = TrapezoidScore(temp
                         ,row$temp_min
                         ,row$temp_optimal0
                         ,row$temp_optimal1
                         ,row$temp_max)
  studyArea_score[["tillering"]][tm] = score
  studyArea_temperature[tm] =  sum(as.numeric(avgTemp[day1:day2]),na.rm = T)
  
  #rain 1
  avgRainfall = studyArea_rainfallData[tm,]
  rainfall = mean(as.numeric(avgRainfall[day1:day2]),na.rm = T)
  score = TrapezoidScore(rainfall*(day2-day1+1),
                         row$rainfall_min,
                         row$rainfall_optimal0,
                         row$rainfall_optimal1,
                         row$rainfall_max)
  if (config.isUseIrrigate){
    irb = irrigate_rainfallBase[tm,]
    irb_avg = mean(as.numeric(irb[day1:day2]),na.rm = T)
    irrigate_score = rainfall/irb_avg * irrigate$EFxPERFInal[tm]
    if (irrigate_score < 0) irrigate_score = 0
    score = score + irrigate_score
    if (score > 1) score = 1
  }
  
  studyArea_score[["rainfall"]][tm] = score
  studyArea_rainfall[tm] =  sum(as.numeric(avgRainfall[day1:day2]),na.rm = T)
  
  pH = studyArea_pH[tm]
  if (is.na(pH)==F){
    score = TrapezoidScore(pH
                           ,0
                           ,row$soil_pH_min
                           ,row$soil_pH_max
                           ,14)
    studyArea_score[["pH"]][tm] = score
  }
  
}
studyArea_score[["final"]] = studyArea_score[["tillering"]]*
                            # studyArea_score[["growthQuality"]]*
                            studyArea_score[["rainfall"]]*
                            studyArea_score[["pH"]]

Envirionment_zones = strsplit(toString(row$Envirionment_zone),split="\n",fixed=T)[[1]]

for(Envirionment_zone in Envirionment_zones){
  Envirionment_zone = as.integer(Envirionment_zone)
  index_fitEcoZone = which(ecoZone_studyArea[[ecoZoneKey]] == Envirionment_zone)
  studyArea_score[["isFitItsEcoZone"]][index_fitEcoZone]=1
}

studyArea_score[["final_FitEcoZone"]] = studyArea_score[["final"]] * studyArea_score[["isFitItsEcoZone"]]

studyAreaXY_score = cbind(studyAreaXY ,studyArea_score)
write.csv(studyAreaXY_score,config.fileXYScoreStudyArea,row.names = F)

write.csv(cbind(studyAreaXY ,studyArea_rainfall),paste0(config.outputPrefix,"studyArea_rainfall.csv"),row.names = F)
write.csv(cbind(studyAreaXY ,studyArea_temperature),paste0(config.outputPrefix,"studyArea_temperature.csv"),row.names = F)

