#depends on cropCodeList
cropThreshold = 0.2
func_groupBy <- function(data, fieldGroupBy, callBack){
  lists = list()
  
  for(tm in 1:nrow(data)){
    row = data[tm,]
    fieldGroupBy_value = row[[fieldGroupBy]]
    fieldGroupBy_value = paste0(fieldGroupBy_value)
    if (fieldGroupBy_value==""){
      fieldGroupBy_value=" "
    }
    if (is.null(lists[[fieldGroupBy_value]])){
      lists[[fieldGroupBy_value]] = row
    }else{
      lists[[fieldGroupBy_value]] = rbind(lists[[fieldGroupBy_value]],row)
    }
  }
  
  output = NULL
  for(group in lists){
    if (is.null(output)){
      output = callBack(group, fieldGroupBy)
    }else{
      output = rbind(output, callBack(group, fieldGroupBy))
    }
  }
  return (output)
}

func_groupBy_callBack <- function(data, fieldGroupBy){
  firstRow = data[1,]
  outputList=list()
  
  outputList[[fieldGroupBy]] = firstRow[[fieldGroupBy]] 
  for(cropCode in cropCodeList){
    outputList[[paste0("suitability_mean_",cropCode)]] = round(mean(data[[cropCode]]), digits=3)
    outputList[[paste0("suitability_median_",cropCode)]] = round(median(data[[cropCode]]), digits=3)
    
    range = round(range(data[[cropCode]]), digits=3)
    outputList[[paste0("suitability_range_",cropCode)]] = paste0(range[1],"~",range[2])
    
    outputList[[paste0("suitability_std_",cropCode)]] = round(sd(data[[cropCode]]), digits=3)
    # index = which(data[[cropCode]] >= cropThreshold)
    # outputList[[cropCode]] = length(index)
    # outputList[[paste0("x_",cropCode)]] = round(mean(data[["X"]][index]), digits=3)
    # outputList[[paste0("y_",cropCode)]] = round(mean(data[["Y"]][index]), digits=3)
    # outputList[[paste0("minx_",cropCode)]] = round(min(data[["X"]][index]), digits=3)
    # outputList[[paste0("miny_",cropCode)]] = round(min(data[["Y"]][index]), digits=3)
    # outputList[[paste0("maxx_",cropCode)]] = round(max(data[["X"]][index]), digits=3)
    # outputList[[paste0("maxy_",cropCode)]] = round(max(data[["Y"]][index]), digits=3)
    }
  
  # #2 crops intersect
  # for(i in 1:(length(cropCodeList)-1)){
  #   for(j in (i+1):length(cropCodeList)){
  #     crop1 = cropCodeList[i]
  #     crop2 = cropCodeList[j]
  #     index = which(data[[crop1]] >= cropThreshold & data[[crop2]] >= cropThreshold)
  #     outputList[[paste0(crop1,"-",crop2)]] = length(index)
  #   }
  # }
  # 
  # #3 all crops
  # sum = 0
  # for(cropCode in cropCodeList){
  #   index = which(data[[cropCode]] >= cropThreshold)
  #   sum = sum + length(index)
  # }
  # outputList[["AllCrops"]] = sum
  # 
  
  df <- data.frame(matrix(unlist(outputList), ncol=length(outputList)),stringsAsFactors = F)
  names(df) = names(outputList)
  return (df)
}

#climateZone is from studyAreaXY EZ_CZ SpatialJoin1.csv
areaList=c("COUNTRY","CONTINENT","AEZ","climateZone")
for (area in areaList){
  country_crop_area = func_groupBy(studyAreaXY_country_score, area, func_groupBy_callBack)
  
  # country_crop_area[["AllCrops"]]=0
  # for(crop in cropCodeList){
  #   country_crop_area[["AllCrops"]] = 
  #     country_crop_area[["AllCrops"]] + as.numeric(country_crop_area[[crop]])
  # }
  write.csv(country_crop_area, paste0(config.prefix,area,"_crop.csv"),row.names = F)
}
