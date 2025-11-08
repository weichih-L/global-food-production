#need R 3.6.2
rm(list=ls())
.libPaths("C:/Program Files/R/R-3.6.2/library")
setwd("D:/websys/作物適栽度/global_case/")
# setwd("//tsclient/S/temp/")##不能包含中文

#install.packages("rgdal")
library(raster)
library(rgdal)

load("./code/ascMatrixToDataFrame.RData")

# r <- raster("hm.tif") ##不能包含中文
# r <- raster("c:/TW12LU1.tif")
r <- raster("./data/globalCropland_2000CE.tif")##不能包含中文

r_data_frame=as.data.frame(r[[names(r)]])#R version 3.XX
# r_data_frame=as.data.frame(r$data)#R version 2.15.3
r_data_frame=as.matrix(r_data_frame)
# hist(as.matrix(r_data_frame))
r_matrix=matrix(r_data_frame,r@ncols,r@nrows)

#視情況而定
r_matrix=r_matrix[,ncol(r_matrix):1]
r_matrix=t(r_matrix)
#minx,miny對應的數值=r_matrix[1,1]

# image(t(r_matrix),col=c('grey',rainbow(length(unique(r_matrix))-1)),asp=1)


xmin=r@extent[1]
xmax=r@extent[2]
ymin=r@extent[3]
ymax=r@extent[4]
cell_size=(xmax-xmin)/r@ncols
# coorData=ascMatrix_toDataFrame(r_matrix,cell_size,xmin,ymin)

# write.csv(coorData, file = "./output/globalCropland_2000CE.csv", row.names = FALSE)


studyAreaXY = read.csv("./output/studyAreaXY.csv")
studyAreaXY[["croplandProp"]] = NA
studyAreaXY_cellSize_x = 1.25
studyAreaXY_cellSize_y = 0.95

delta_x = studyAreaXY_cellSize_x/cell_size
delta_y = studyAreaXY_cellSize_y/cell_size

for(tm in 1:nrow(studyAreaXY)){
  x = studyAreaXY$x[tm]
  y = studyAreaXY$y[tm]
  
  col = (x-xmin)/(xmax-xmin)*r@ncols+1
  row = (y-ymin)/(ymax-ymin)*r@nrows+1
  
  row_start <- as.integer(max(1, row - delta_y/2))
  row_end <- as.integer(min(r@nrows, row + delta_y/2))
  col_start <- as.integer(max(1, col - delta_x/2))
  col_end <- as.integer(min(r@ncols, col + delta_x/2))
  
  
  studyAreaXY[["croplandProp"]][tm] = mean(r_matrix[row_start:row_end, col_start:col_end], na.rm = TRUE)
}

write.csv(studyAreaXY, file = "./output/studyAreaXY_croplandProp.csv", row.names = FALSE)

