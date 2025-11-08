dayShift = row$Crop_cycle0 #大豆播種適期：春作 1 月中旬~2 月中旬(2/15日)
GDD_target = row$Growing.Degree.Days..GDD.
shiftIndex=c(dayShift:365,1:(dayShift-1))
studyArea_rainfallData = studyArea_rainfallData0[,shiftIndex]
studyArea_avgTempData = studyArea_avgTempData0[,shiftIndex]
studyArea_pH = studyArea_pH0

studyArea_avgTempData_forGDD = studyArea_avgTempData
Temp_upper = 40
#GDD = Tupper-Tbase, when Tavg > Tupper
isTemp_bigThanUpper = studyArea_avgTempData_forGDD > Temp_upper
studyArea_avgTempData_forGDD[isTemp_bigThanUpper] = Temp_upper

#GDD = 0, when Tavg < Tbase
isTemp_lessThanBase = studyArea_avgTempData_forGDD < row$T.base
studyArea_avgTempData_forGDD[isTemp_lessThanBase] = row$T.base

GDD = studyArea_avgTempData_forGDD - row$T.base
AGDD = t(apply(GDD, 1, cumsum))
AGDD=as.data.frame(AGDD)

studyArea_day = matrix(-1,nrow(studyAreaXY),1)
studyArea_day = as.data.frame(studyArea_day)
names(studyArea_day)=c("dayLength")

#get day of "tillering1","tillering2","growthQuality1","growthQuality2"
for(tm in 1:nrow(studyAreaXY)){
  row_AGDD = AGDD[tm,]
  
  day_found = which(row_AGDD>=GDD_target)
  if (length(day_found)>0){
    day_found = min(day_found)
    studyArea_day[["dayLength"]][tm] = day_found
  }

}

outputFileName = paste0(config.outputPrefix,"studyArea_cropDays",".csv")
write.csv(cbind(studyAreaXY ,studyArea_day),outputFileName,row.names = F)


