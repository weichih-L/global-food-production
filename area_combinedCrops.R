#求各作物交集面積
cropList_4Staple <- cropList[1:min(4, length(cropList))]
cropList_lowerCase = c()

list_contry_crops = list()
for(crop in cropList_4Staple){
  crop = tolower(gsub("__" , "" , crop))
  cropList_lowerCase = c(cropList_lowerCase, crop)
  
  top15Contry_eachCrop[[crop]]
  
  for(country in top15Contry_eachCrop[[crop]]){
    if (country == "") next
    if(is.null(list_contry_crops[[country]])){
      list_contry_crops[[country]] = c()
    }
    list_contry_crops[[country]] = c(list_contry_crops[[country]], crop)
  }
}


#各國各作物在lastPeriod的實際面積
list_contry_crop_lastPeriodArea = list()
for(crop in cropList_4Staple){
  crop = tolower(gsub("__" , "" , crop))
  
  dt_temp = crops_suitability_toHarvestArea2000[[crop]]
  for(tm in 1:nrow(dt_temp)){
    row = dt_temp[tm,]
    
    if(is.null(list_contry_crop_lastPeriodArea[[row$country]])){
      list_contry_crop_lastPeriodArea[[row$country]] = list()
    }
    list_contry_crop_lastPeriodArea[[row$country]][[crop]] = row[[3]]
  }
}

#各國各作物在lastPeriod的實際收成
list_contry_crop_lastPeriodProduction = list()
for(crop in cropList_4Staple){
  crop = tolower(gsub("__" , "" , crop))
  
  dt_temp = crops_suitability_toHarvestArea2000[[crop]]
  for(tm in 1:nrow(dt_temp)){
    row = dt_temp[tm,]
    
    if(is.null(list_contry_crop_lastPeriodProduction[[row$country]])){
      list_contry_crop_lastPeriodProduction[[row$country]] = list()
    }
    list_contry_crop_lastPeriodProduction[[row$country]][[crop]] = row[[4]]
  }
}

#各國各作物的production_area_coef
list_contry_crop_production_area_coef = list()
for(crop in cropList_4Staple){
  crop = tolower(gsub("__" , "" , crop))
  
  dt_temp = crops_suitability_toHarvestArea2000[[crop]]
  for(tm in 1:nrow(dt_temp)){
    row = dt_temp[tm,]
    
    if(is.null(list_contry_crop_production_area_coef[[row$country]])){
      list_contry_crop_production_area_coef[[row$country]] = list()
    }
    list_contry_crop_production_area_coef[[row$country]][[crop]] = row[[5]]
  }
}

# 
# col=1
# for(c1 in 1:length(cropList)){
#   if (c1+1 > length(cropList)){
#     break
#   }
#   for(c2 in (c1+1):length(cropList)){
#     crop1 = cropList[c1]
#     crop2 = cropList[c2]
#     crop1 = tolower(gsub("__" , "" , crop1))
#     crop2 = tolower(gsub("__" , "" , crop2))
#     col = col+1
#     names(dt_contry_crops)[col] = paste0(crop1,"_",crop2)
#   }
# }



##廣度優先搜尋（BFS）版本
# 預設空的欄位名稱 list
col_names <- c()

# queue: list of lists, where each element is a list with:
# - pos: current position (index of cropList_4Staple)
# - path: vector of crop names visited so far
queue <- list()

# 初始化 queue：每一個 crop 起點都放入 queue
for (p in 1:length(cropList_4Staple)) {
  queue[[length(queue) + 1]] <- list(pos = p, path = c())
}

# 開始 BFS
while (length(queue) > 0) {
  # 取出 queue 最前面
  current <- queue[[1]]
  queue <- queue[-1]
  
  pos <- current$pos
  current_crops <- current$path
  
  crop <- cropList_4Staple[pos]
  crop <- tolower(gsub("__", "", crop))
  current_crops <- c(current_crops, crop)
  joined_string <- paste(current_crops, collapse = "_")
  print(joined_string)
  
  # 收集欄位名稱
  col_names <- c(col_names, joined_string)
  
  # 推進到後面可能的 crop 組合
  if (pos + 1 <= length(cropList_4Staple)) {
    for (tm in (pos + 1):length(cropList_4Staple)) {
      queue[[length(queue) + 1]] <- list(pos = tm, path = current_crops)
    }
  }
}

##深度優先搜尋（DFS）列出所有從 cropList_4Staple 任一位置開始、依序組合的 crop 名稱組合
##預設空的欄位名稱 list
# col_names <- c()
# bt <- function(pos, current_crops){
#   if(pos > length(cropList_4Staple)){
#     return (0)
#   }
#   
#   crop = cropList_4Staple[pos]
#   crop = tolower(gsub("__" , "" , crop))
#   current_crops = c(current_crops, crop)
#   joined_string <- paste(current_crops, collapse = "_")
#   print(joined_string)
#   # 收集欄位名稱
#   col_names <<- c(col_names, joined_string)
#   
#   
#   #go through next parameter
#   if (pos+1 <= length(cropList_4Staple)){
#     for(tm in (pos+1):length(cropList_4Staple)){
#       bt(tm,current_crops)
#     }
#   }
#   
#   #current_crops <- current_crops[-length(current_crops)]
# }
# 
# 
# for(p in 1:length(cropList_4Staple)){
# 
#   bt(p,c())
# }



dt_contry_crops = matrix(NA,length(list_contry_crops),ncol = length(col_names)+1)
dt_contry_crops = as.data.frame(dt_contry_crops)
names(dt_contry_crops) = c("country",col_names)

dt_contry_dominateCrop = matrix(NA,length(list_contry_crops),ncol = length(col_names)+1)
dt_contry_dominateCrop = as.data.frame(dt_contry_dominateCrop)
names(dt_contry_dominateCrop) = c("country",col_names)


col=0
for(country in names(list_contry_crops)){
  crops = list_contry_crops[[country]]
  # if (length(crops) == 1){
  #   next
  # }
  col=col+1
  dt_contry_crops[col,1] = country
  dt_contry_dominateCrop[col,1] = country
  
  rid = which(studyAreaXY_top15Country_score_allCrops$COUNTRY == country)
  
  bt <- function(pos, current_crops){
    
    if(pos > length(crops)){
      return (0)
    }
    

    crop = crops[pos]
    crop = tolower(gsub("__" , "" , crop))
    current_crops[[crop]] = list()
    
    joined_string <- paste(names(current_crops), collapse = "_")
    # print(joined_string)

    rindex = which(crops_suitability_toHarvestArea2000[[crop]]$country == country)
    cutoff = crops_suitability_toHarvestArea2000[[crop]][rindex,]$suitability_toHarvestArea2000
    cutoff = as.numeric(cutoff)
    crop_score = studyAreaXY_top15Country_score_allCrops[[crop]][rid]
    
    current_crops[[crop]][["cutoff"]] = cutoff
    current_crops[[crop]][["crop_score"]] = crop_score
    
    
    # 初始化 logical vector
    mask <- rep(TRUE, length(current_crops[[names(current_crops)[1]]][["crop_score"]]))
    for (tm in 1:length(current_crops)) {
      crop = names(current_crops)[tm]
      score <- current_crops[[crop]][["crop_score"]]
      cutoff <- current_crops[[crop]][["cutoff"]]
      mask <- mask & (score >= cutoff)
    }
    rid2 <- which(mask)
    area = 0
    if (length(rid2) > 0){
      
      for(r in rid2){
        score = 99999999
        for (tm in 1:length(current_crops)) {
          crop = names(current_crops)[tm]
          crop_score <- current_crops[[crop]][["crop_score"]]
          score = min(score, crop_score[r])
        }
        area = area + score*cellArea
      }
      
      
      dominateCrop =  names(current_crops)[1]
      maxScore = -1
      for (tm in 1:length(current_crops)) {
        crop = names(current_crops)[tm]
        crop_score <- current_crops[[crop]][["crop_score"]]
        if (sum(crop_score[rid2]) > maxScore){
          dominateCrop = crop
          maxScore = sum(crop_score[rid2]) 
        }
      }
      
      dt_contry_dominateCrop[[joined_string]][col] <<- dominateCrop
      #print(paste(country,joined_string,dominateCrop))
    }
    
    dt_contry_crops[[joined_string]][col] <<- area
    if (area==0){
      dt_contry_dominateCrop[[joined_string]][col] <<- crops[pos]
    }
    
    #go through next parameter
    if (pos+1 <= length(crops)){
      for(tm in (pos+1):length(crops)){
        bt(tm,current_crops)
      }
    }
    
    #current_crops <- current_crops[-length(current_crops)]
  }
  
  
  for(p in 1:length(crops)){
    bt(p,list())
  }
  
  
  # for(c1 in 1:length(crops)){
  #   if (c1+1 > length(crops)){
  #     break
  #   }
  #   for(c2 in (c1+1):length(crops)){
  #     crop1 = crops[c1]
  #     crop2 = crops[c2]
  #     
  #     rindex1 = which(crops_suitability_toHarvestArea2000[[crop1]]$country == country)
  #     curoff1 = crops_suitability_toHarvestArea2000[[crop1]][rindex1,]$suitability_toHarvestArea2000
  #     curoff1 = as.numeric(curoff1)
  #     
  #     rindex2 = which(crops_suitability_toHarvestArea2000[[crop2]]$country == country)
  #     curoff2 = crops_suitability_toHarvestArea2000[[crop2]][rindex2,]$suitability_toHarvestArea2000
  #     curoff2 = as.numeric(curoff2)
  #     
  #     rid = which(studyAreaXY_top15Country_score_allCrops$COUNTRY == country)
  #     
  #     crop1_score = studyAreaXY_top15Country_score_allCrops[[crop1]][rid]
  #     crop2_score = studyAreaXY_top15Country_score_allCrops[[crop2]][rid]
  #     
  #     rid2 = which (crop1_score >= curoff1 & crop2_score >= curoff2)
  #     
  #     area = 0
  #     if (length(rid2) > 0){
  #       
  #       for(r in rid2){
  #         score = min(crop1_score[r],crop2_score[r])
  #         area = area + score*cellArea
  #       }
  #     }
  #     
  #     
  #     crop1_crop2 =  paste0(crop1,"_",crop2)
  #     dt_contry_crops[[crop1_crop2]][col] = area
  #     
  #   }
  # }
  
}

dt_contry_crops = dt_contry_crops[1:(col),]
# filePath = paste0(config.prefix, "/", "area_combinedCrops",".csv")
# write.csv(dt_contry_crops
#           , filePath
#           , row.names = F)


nCountry = nrow(dt_contry_crops)
combineCount = ncol(dt_contry_crops) - 1 
nCol_new = length(cropList_4Staple) + 4
  

dt_contry_combine_crops = matrix(NA, combineCount * nCountry , ncol = nCol_new)
dt_contry_combine_crops = as.data.frame(dt_contry_combine_crops)
names(dt_contry_combine_crops) = 
  c("country","combination","no.", paste0(cropList_lowerCase,"_history",lastPeriod),paste0("projectedArea_",config.year1))

row2_id = 0
for (tm in 1:nrow(dt_contry_crops)){
  row = dt_contry_crops[tm,]
  
  for (col_id in 2:ncol(dt_contry_crops)){
    combinedArea = row[col_id][[1]]
    combinedCrops = names(dt_contry_crops)[col_id]
    row2_id = row2_id + 1 
    row2 = dt_contry_combine_crops[row2_id,]
    row2$country = row$country
    row2$combination = combinedCrops
    row2$no.= paste0("CL",col_id-1)
    row2[[paste0("projectedArea_",config.year1)]] = combinedArea
    
    if (is.null(list_contry_crop_lastPeriodArea[[row$country]][[combinedCrops]]) == FALSE){
      
      row2[[paste0(combinedCrops,"_history",lastPeriod)]] = 
        list_contry_crop_lastPeriodArea[[row$country]][[combinedCrops]]
      
      row2[[paste0("projectedArea_",config.year1)]] = 
        0.5*combinedArea + 0.5*as.numeric(row2[[paste0(combinedCrops,"_history",lastPeriod)]])
      }
    
    
    
    dt_contry_combine_crops[row2_id,] = row2
  }

}

filePath = paste0(config.prefix, "/", "area_combinedCrops",".csv")

write.csv(dt_contry_combine_crops
          , filePath
          , row.names = F)






dt_contry_combineProduction_crops = dt_contry_combine_crops
names(dt_contry_combineProduction_crops) = 
  c("country","combination","no.", paste0(cropList_lowerCase,"_historyProduction",lastPeriod),paste0("projectedProduction_",config.year1))


row2_id = 0
for (tm in 1:nrow(dt_contry_crops)){
  row = dt_contry_dominateCrop[tm,]
  
  for (col_id in 2:ncol(dt_contry_crops)){
    row2_id = row2_id + 1 
    row2 = dt_contry_combine_crops[row2_id,]
    row3 = dt_contry_combineProduction_crops[row2_id,]

    dominateCrop = row[[row2$combination]]
    
    if (is.na(dominateCrop)){
      dt_contry_combineProduction_crops[row2_id,] = row3
      next
    }
    
    production_area_coef = 
      list_contry_crop_production_area_coef[[row2$country]][[dominateCrop]]
    
    row3[[paste0("projectedProduction_",config.year1)]] =
          paste0(dominateCrop,"=",row2[[paste0("projectedArea_",config.year1)]] * production_area_coef)
    
    if (is.null(list_contry_crop_lastPeriodProduction[[row2$country]][[row2$combination]]) == FALSE){
      row3[[paste0(row2$combination,"_historyProduction",lastPeriod)]] = 
        list_contry_crop_lastPeriodProduction[[row2$country]][[row2$combination]]
    }
    
    
    
    dt_contry_combineProduction_crops[row2_id,] = row3
  }
  
}

filePath = paste0(config.prefix, "/", "production_combinedCrops",".csv")

write.csv(dt_contry_combineProduction_crops
          , filePath
          , row.names = F)


