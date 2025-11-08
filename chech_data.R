#check pr and tas data and output the pdf plots 
# 
#
setwd("D:/websys/§@ª«¾A®â«×/global_case/data")
# install.packages("fields")
# install.packages("ncdf4")
fun_chech_plot <- function( 
                  tas_fname = c("tas_day_TaiESM1_historical_r1i1p1f1_gn_20100101-20141231.nc"),
                  pr_fname =  c("pr_day_TaiESM1_historical_r1i1p1f1_gn_20100101-20141231.nc"),
                  ph_fname =  c("S_PH_H2O_one_degree_zero.nc")
                  ) 
{
# tas_fname = c("tas_day_TaiESM1_historical_r1i1p1f1_gn_20100101-20141231.nc")
# pr_fname = c("pr_day_TaiESM1_historical_r1i1p1f1_gn_20100101-20141231.nc")
# ph_fname =  c("S_PH_H2O_one_degree_zero.nc")

# load the function 
source("./code/src_function_ncdf4.R")
mask    <- fun_read_nc("./mask/land_frac.nc")
pr_day  <- fun_read_nc( paste("./pr_day/", pr_fname, sep="") )
tas_day <- fun_read_nc(paste("./tas_day/", tas_fname, sep="") )
pH <- fun_read_nc(paste("./ph_sub/", ph_fname, sep="") )

str_n <- nchar(tas_fname)
library("fields")
pdf_fname = c( paste(substr(tas_fname,start=9, stop= (str_n-3)), ".pdf",sep=""))  
pdf(file= paste("./pdf_plot/", pdf_fname, sep="") , width = 12, height = 12 ) 
mask$LANDFRAC_PFT[mask$LANDFRAC_PFT < 0.5] <- 0
#
mask$LANDFRAC_PFT[mask$LANDFRAC_PFT >= 0.5] <- 1 
#
par(mfrow = c(3,1) , mai=c(0.5,0.1,0.5,0.1))
# plot precipitation 
image.plot( apply(pr_day$pr, 1:2, mean)*86400*365 * mask$LANDFRAC_PFT , zlim=c(0,3000), col=tim.colors(),
main="long-term mean annual precipitation (mm /yr)")   
mtext(text=pr_fname,side=3,line=-1, col="white")

# plot temperature 
image.plot( apply(tas_day$tas, 1:2, mean) * mask$LANDFRAC_PFT , zlim=c(270,310), col=tim.colors() ,
main="long-term mean temperature (K)" )
mtext(text=tas_fname,side=3,line=-1)

# plot pH
image.plot( pH$sub_soil_PH, zlim=c(3.4,10), col=tim.colors() ,
            main="soil pH" )
mtext(text=ph_fname,side=3,line=-1)

dev.off()



}

# get all tas files list 
tas_files <- list.files(path="./tas_day/", pattern="tas_day*" ) 
n_files <- length(tas_files) 
#
for (i in 16:n_files) {
#
tas_fname <- tas_files[i]
pr_fname <- paste("pr", substr(tas_fname,start=4,stop=nchar(tas_fname)), sep="") 
#  
print(tas_fname)
print(pr_fname)
#
#call function 
fun_chech_plot(pr_fname=pr_fname, tas_fname=tas_fname)
#
} 

  
