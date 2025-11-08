
mask    <- fun_read_nc(config.mask)
pr_day_nc  <- fun_read_nc( config.pr_fname )
tas_day_nc  <- fun_read_nc( config.tas_fname )

data=tas_day_nc
fieldName="tas"
output=fun_ncToXYDayData(data,fieldName,mask)
tas=output[[fieldName]]-273

studyAreaXY=output[["studyAreaXY"]]
studyAreaXY=as.data.frame(studyAreaXY)
names(studyAreaXY)=c("x","y")
index_xToFix = which(studyAreaXY$x>180)
studyAreaXY$x[index_xToFix] = studyAreaXY$x[index_xToFix]-360
write.csv(studyAreaXY,config.fileStudyAreaXY,row.names = F)

data=pr_day_nc
fieldName="pr"
output=fun_ncToXYDayData(data,fieldName,mask)
pr=output[[fieldName]]*86400

