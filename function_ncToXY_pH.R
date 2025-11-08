function_ncToXY_pH<- function(data,fieldName,mask) {
  dataZArray=data[[fieldName]]
  numData = length(which(mask$LANDFRAC_PFT>=1))
  studyAreaXY = matrix(0,numData,2)
  outputData = matrix(0,numData,1)
  dataCount=0
  for(lonIndex in 1:nrow(dataZArray)){
    for(latIndex in 1:ncol(dataZArray)){
      maskValue = mask$LANDFRAC_PFT[lonIndex,latIndex]
      if (maskValue<1) next
      
      dataCount=dataCount+1
      studyAreaXY[dataCount,1]=data$lon[lonIndex]
      studyAreaXY[dataCount,2]=data$lat[latIndex]
      outputData[dataCount,1] = dataZArray[lonIndex,latIndex]
    }
  }
  
  output = list()
  output[["studyAreaXY"]]=studyAreaXY
  output[[fieldName]]=outputData
  return (output)
}

