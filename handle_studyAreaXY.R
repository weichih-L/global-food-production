

config.fileStudyAreaShp="./data/zone/GEnS_v2_REALM_single_part_rev.shp"
cellsize=1 

polygon2point<-function(file.name,cellsize){
  shpFile = readShapePoly(file.name)
  plot(shpFile)
  names(shpFile)
  #shpFile為spatialpolygonsdataframe
  #需要轉為spatialpolygons才能轉成raster檔
  #以下為spatialpolygonsdataframe轉spatialpolygons
  lps <- coordinates(shpFile)
  #plot(lps)
  ID <- cut(lps[,1], quantile(lps[,1]), include.lowest=TRUE)
  # ID=1
  reg4 <- unionSpatialPolygons(shpFile, ID)
  # #plot(reg4)
  
  #將polygon轉為raster
  #先將shape轉換為簡單的形式(要偵測其座標的範圍)
  shpTest <- read.shp(file.name)
  simpleShpFormat <- convert.to.simple(shpTest)
  boundcoor=simpleShpFormat[,2:3]#邊界的座標
  #plot(boundcoor,asp=1)
  xmn=min(boundcoor[,1])
  xmx=max(boundcoor[,1])
  ymn=min(boundcoor[,2])
  ymx=max(boundcoor[,2])
  ncol=ceiling((xmx-xmn)/cellsize)
  xmx=xmn+ncol*cellsize
  nrow=ceiling((ymx-ymn)/cellsize)
  ymx=ymn+nrow*cellsize
  r <- raster(ncol=ncol, nrow=nrow, xmn=xmn, xmx=xmx,
              ymn=ymn,ymx=ymx)
  r <- rasterize(reg4, r, fun="sum")
  #plot(r)
  #raster轉換為point
  p <- rasterToPoints(r)
  #plot_3D(p,add=F,category=8,theme="Dark2",pointsize=0.5,pch=15)
  
  
  #point上的shapefile編號只有4種
  #(spatialpolygonsdataframe轉spatialpolygons時損失掉)
  #所以需要將point overlay 到原本的shapfile檔 得到對應的ID
  p=as.data.frame(p)
  new_p=p
  coordinates(p) = ~x+y
  a=over(p,shpFile)
  
  
  #看overlay的結果
  new_p=cbind(new_p,a)
  new_p=new_p[,-3]#layer沒用
  new_p
}

new_p = polygon2point(config.fileStudyAreaShp,cellsize)

names(new_p)=tolower(names(new_p))
new_p = new_p[-which(is.na(new_p$grp)==T),]

# plot(new_p)
write.csv(new_p,config.fileStudyAreaXY,row.names = F)




