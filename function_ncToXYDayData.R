fun_ncToXYDayData<- function(data,fieldName,mask) {
  dataZArray=data[[fieldName]]
  numData = length(which(mask$LANDFRAC_PFT>=1))
  studyAreaXY = matrix(0,numData,2)
  outputData = matrix(0,numData,365)
  dataCount=0
  numYear = round(length(data$time)/365, digits = 0)
  for(lonIndex in 1:nrow(dataZArray)){
    for(latIndex in 1:ncol(dataZArray)){
      maskValue = mask$LANDFRAC_PFT[lonIndex,latIndex]
      if (maskValue<1) next
      
      dataCount=dataCount+1
      studyAreaXY[dataCount,1]=data$lon[lonIndex]
      studyAreaXY[dataCount,2]=data$lat[latIndex]
      
      for(day in 1:length(data$time)){
        day2=day%%365
        cumValue = outputData[dataCount,day2] + dataZArray[lonIndex,latIndex,day]/numYear
        outputData[dataCount,day2] = cumValue
      }
    }
  }
  
  output = list()
  output[["studyAreaXY"]]=studyAreaXY
  output[[fieldName]]=outputData
  return (output)
}

