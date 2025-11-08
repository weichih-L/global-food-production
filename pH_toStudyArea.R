
pH=read.csv(config.pH_fname,stringsAsFactors=F)
pH$VALUE=pH$VALUE/10

pH_studyArea=matrix(NA,nrow(studyAreaXY),3)

for(tm in 1:nrow(studyAreaXY)){
  x=studyAreaXY$x[tm]
  y=studyAreaXY$y[tm]
  
  h=(x-pH$X)^2+(y-pH$Y)^2
  index=which.min(h)
  
  pH_studyArea[tm,]=c(x, y, pH$VALUE[index])
}
pH_studyArea = as.data.frame(pH_studyArea)
names(pH_studyArea)=c("x","y","pH")
write.csv(pH_studyArea,config.pHStudyArea,row.names = F)
