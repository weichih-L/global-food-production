dayShift = row$Crop_cycle0 #大豆播種適期：春作 1 月中旬~2 月中旬(2/15日)
shiftIndex=c(dayShift:365,1:(dayShift-1))
studyArea_rainfallData = studyArea_rainfallData0[,shiftIndex]
studyArea_avgTempData = studyArea_avgTempData0[,shiftIndex]
studyArea_pH = studyArea_pH0


studyArea_day = matrix(-1,nrow(studyAreaXY),1)
studyArea_day = as.data.frame(studyArea_day)
names(studyArea_day)=c("dayLength")

#get day length of crop growing
for(tm in 1:nrow(studyAreaXY)){
  dayLength = row$Crop_cycle1 - row$Crop_cycle0
  if (dayLength < 0) {
    dayLength = dayLength + 365
  }
  studyArea_day[["dayLength"]][tm] = row$Crop_cycle1 - row$Crop_cycle0
}

outputFileName = paste0(config.outputPrefix,"studyArea_cropDays",".csv")
write.csv(studyArea_day,outputFileName,row.names = F)


