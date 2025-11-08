
# ecoZone=read.csv(config.ecoZone,stringsAsFactors=F)
# 
# ecoZone_studyArea=matrix(NA,nrow(studyAreaXY),4)
# 
# for(tm in 1:nrow(studyAreaXY)){
#   x=studyAreaXY$x[tm]
#   y=studyAreaXY$y[tm]
#   
#   h=(x-ecoZone$X)^2+(y-ecoZone$Y)^2
#   index=which.min(h)
#   
#   ecoZoneName=trim(ecoZone$GEnZname[index])
#   ecoZonCode=ecoZone$COUNT_GEnS[index]
#   ecoZone_studyArea[tm,]=c(x,y,ecoZoneName,ecoZonCode)
# }
# ecoZone_studyArea = as.data.frame(ecoZone_studyArea)
# names(ecoZone_studyArea)=c("x","y","ecoZone","ecoZoneCode")
# write.csv(ecoZone_studyArea,config.ecoZoneStudyArea,row.names = F)
