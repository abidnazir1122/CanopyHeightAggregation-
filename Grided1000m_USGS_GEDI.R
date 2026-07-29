library(sf)
#> Linking to GEOS 3.9.3, GDAL 3.5.2, PROJ 8.2.1; sf_use_s2() is TRUE
library(terra)
#> terra 1.6.33
# load the library exactextractr
library(exactextractr)

# wi_shape <- vect('D:/B2_US/USGS_Data_Files_S/Download_versions/Texas.shp')
# class(wi_shape)
# #> [1] "SpatVector"
# #> attr(,"package")
# #> [1] "terra"
# 
# wi_grid <- st_make_grid(wi_shape, square = T, cellsize = c(0.1 * 0.1, 0.1 * 0.1))
# class(wi_grid)
# plot(wi_grid)
# 
# plot(wi_shape, add = TRUE, col = "red")
# 
# wi_grid1 <- data.frame(wi_grid) 




################ Alabama #############

filename <- readShapeSpatial("E:/GEDI/A2_US/Grided/Final_Grids1000m/Alabama_Grid_1000m.shp")
proj4string(filename) <- CRS("+proj=longlat +datum=WGS84 +no_defs +ellps=WGS84 +towgs84=0,0,0")
lidar_chm <- raster(x ="E:/GEDI/A2_US/Alabama_new/Alabama_new.tif")
lidar_chm[lidar_chm < 1.01] <- NA
# crs(lidar_chm)
buf <- spTransform(filename, crs(lidar_chm))
# crs(buf)

################### another method for extracting relative height (from raster)  ##############

# Calculate data frame of quantiles ############
quantile_GEDI1 <- cbind(buf, exact_extract(lidar_chm, buf, fun='quantile', quantiles=c(0.50, 0.90, 0.95, 0.98, 0.99, 1.00)))
quantile_GEDI1 <- cbind(quantile_GEDI1, exact_extract(lidar_chm, quantile_GEDI1, fun= c('mean', 'stdev')))
lidar_chm <- raster(x ="E:/GEDI/B2_US/Alabama_new/chm_classified_Alabama_new.tif")
# crs(lidar_chm)
# plot(lidar_chm)
# plot(buf, add = TRUE)

#####///////// reclassify ///////////////
# create classification matrix
reclass_df_1_5 <- c(-Inf,2, 1,
                    2, Inf, 2)
# reshape the object into a matrix with columns and rows
reclass_1_5 <- matrix(reclass_df_1_5,
                      ncol = 3,
                      byrow = TRUE)

chm_classified_Alabama <- reclassify(lidar_chm,reclass_1_5)

final_alabama <- cbind(quantile_GEDI1, exact_extract(chm_classified_Alabama, quantile_GEDI1, fun = "frac"))

final_alabama <- subset(final_alabama, final_alabama$q98 > 0 & final_alabama$frac_2 >=0 )
final_alabama$dev <- final_alabama$mean_rh98 - final_alabama$q98

final_alabama$name <- final_alabama$PageName
final_alabama$name <- sub("^", "Alabama", final_alabama$name)



plot(final_alabama$mean_rh98, final_alabama$frac_2 )
final_alabama2 <- setNames(final_alabama, c("PageName", "PageNumber", "mean_rh98", "std_rh98" , "sum_Area_S" ,
                                            "Polygon_Co" , "Shape_Leng" , "Shape_Area", "mean_gedi_" ,"std_gedi_c" , 
                                            "sum_Area_1" , "Polygon__1" , "q50", "q90" , "q95", "q98", "q99", "q100","mean", "stdev",
                                            "frac_1" , "frac_2" , "dev", "name"  ))

shapefile(final_alabama2, filename='E:/GEDI/A2_US/Grided1/Final_Grids1000m/extract_grids1000m/Alabama_Grid_1000m_exct.shp', overwrite = TRUE)

write.table(final_alabama2,file='E:/GEDI/A2_US/Grided1/Final_Grids1000m/extract_grids1000m/Alabama_Grid_1000m_exct.csv',
            append=FALSE, sep= ",", row.names = FALSE,
            col.names=TRUE)








library(tidyr)
library(stringr)
################ Arizona #############

filename <- readShapeSpatial("E:/GEDI/A2_US/Grided/Final_Grids1000m/Arizona_Grid_1000m.shp")
proj4string(filename) <- CRS("+proj=longlat +datum=WGS84 +no_defs +ellps=WGS84 +towgs84=0,0,0")
lidar_chm <- raster(x ="E:/GEDI/A2_US/Arizona/Arizona.tif")
lidar_chm[lidar_chm < 1.01] <- NA
# crs(lidar_chm)
buf <- spTransform(filename, crs(lidar_chm))
# crs(buf)

################### another method for extracting relative height (from raster)  ##############

# Calculate data frame of quantiles ############
quantile_GEDI1 <- cbind(buf, exact_extract(lidar_chm, buf, fun='quantile', quantiles=c(0.50, 0.90, 0.95, 0.98, 0.99, 1.00)))
quantile_GEDI1 <- cbind(quantile_GEDI1, exact_extract(lidar_chm, quantile_GEDI1, fun= c('mean', 'stdev')))
lidar_chm <- raster(x ="E:/GEDI/B2_US/Arizona/chm_classified_Arizona.tif")
# crs(lidar_chm)
# plot(lidar_chm)
# plot(buf, add = TRUE)

#####///////// reclassify ///////////////
# create classification matrix
reclass_df_1_5 <- c(-Inf,2, 1,
                    2, Inf, 2)
# reshape the object into a matrix with columns and rows
reclass_1_5 <- matrix(reclass_df_1_5,
                      ncol = 3,
                      byrow = TRUE)

chm_classified_Arizona <- reclassify(lidar_chm,reclass_1_5)

final_Arizona <- cbind(quantile_GEDI1, exact_extract(chm_classified_Arizona, quantile_GEDI1, fun = "frac"))

final_Arizona <- subset(final_Arizona, final_Arizona$q98 > 0 & final_Arizona$frac_2 >=0 )
final_Arizona$dev <- final_Arizona$mean_rh98 - final_Arizona$q98

final_Arizona$name <- final_Arizona$PageName
final_Arizona$name <- sub("^", "Arizona", final_Arizona$name)

plot(final_Arizona$mean_rh98, final_Arizona$frac_2 )

shapefile(final_Arizona, filename='E:/GEDI/A2_US/Grided1/Final_Grids1000m/extract_grids1000m/Arizona_Grid_1000m_exct.shp', overwrite = TRUE)

write.table(final_Arizona,file='E:/GEDI/A2_US/Grided1/Final_Grids1000m/extract_grids1000m/Arizona_Grid_1000m_exct.csv',
            append=FALSE, sep= ",", row.names = FALSE,
            col.names=TRUE)










################ Arkansas #############

filename <- readShapeSpatial("E:/GEDI/A2_US/Grided/Final_Grids1000m/Arkansas_Grid_1000m.shp")
proj4string(filename) <- CRS("+proj=longlat +datum=WGS84 +no_defs +ellps=WGS84 +towgs84=0,0,0")
lidar_chm <- raster(x ="E:/GEDI/A2_US/Arkansas/Arkansas.tif")
lidar_chm[lidar_chm < 1.01] <- NA
# crs(lidar_chm)
buf <- spTransform(filename, crs(lidar_chm))
# crs(buf)

################### another method for extracting relative height (from raster)  ##############

# Calculate data frame of quantiles ############
quantile_GEDI1 <- cbind(buf, exact_extract(lidar_chm, buf, fun='quantile', quantiles=c(0.50, 0.90, 0.95, 0.98, 0.99, 1.00)))
quantile_GEDI1 <- cbind(quantile_GEDI1, exact_extract(lidar_chm, quantile_GEDI1, fun= c('mean', 'stdev')))
lidar_chm <- raster(x ="E:/GEDI/B2_US/Arkansas/chm_classified_Arkansas.tif")
# crs(lidar_chm)
# plot(lidar_chm)
# plot(buf, add = TRUE)

#####///////// reclassify ///////////////
# create classification matrix
reclass_df_1_5 <- c(-Inf,2, 1,
                    2, Inf, 2)
# reshape the object into a matrix with columns and rows
reclass_1_5 <- matrix(reclass_df_1_5,
                      ncol = 3,
                      byrow = TRUE)

chm_classified_Arkansas <- reclassify(lidar_chm,reclass_1_5)

final_Arkansas <- cbind(quantile_GEDI1, exact_extract(chm_classified_Arkansas, quantile_GEDI1, fun = "frac"))

final_Arkansas <- subset(final_Arkansas, final_Arkansas$q98 > 0 & final_Arkansas$frac_2 >=0 )
final_Arkansas$dev <- final_Arkansas$mean_rh98 - final_Arkansas$q98

final_Arkansas$name <- final_Arkansas$PageName
final_Arkansas$name <- sub("^", "Arkansas", final_Arkansas$name)

plot(final_Arkansas$mean_rh98, final_Arkansas$frac_2 )

shapefile(final_Arkansas, filename='E:/GEDI/A2_US/Grided1/Final_Grids1000m/extract_grids1000m/Arkansas_Grid_1000m_exct.shp', overwrite = TRUE)

write.table(final_Arkansas,file='E:/GEDI/A2_US/Grided1/Final_Grids1000m/extract_grids1000m/Arkansas_Grid_1000m_exct.csv',
            append=FALSE, sep= ",", row.names = FALSE,
            col.names=TRUE)








################ California #############

filename <- readShapeSpatial("E:/GEDI/A2_US/Grided/Final_Grids1000m/California_Grid_1000m.shp")
proj4string(filename) <- CRS("+proj=longlat +datum=WGS84 +no_defs +ellps=WGS84 +towgs84=0,0,0")
lidar_chm <- raster(x ="E:/GEDI/A2_US/California/California.tif")
lidar_chm[lidar_chm < 1.01] <- NA
# crs(lidar_chm)
buf <- spTransform(filename, crs(lidar_chm))
# crs(buf)

################### another method for extracting relative height (from raster)  ##############

# Calculate data frame of quantiles ############
quantile_GEDI1 <- cbind(buf, exact_extract(lidar_chm, buf, fun='quantile', quantiles=c(0.50, 0.90, 0.95, 0.98, 0.99, 1.00)))
quantile_GEDI1 <- cbind(quantile_GEDI1, exact_extract(lidar_chm, quantile_GEDI1, fun= c('mean', 'stdev')))
# lidar_chm <- raster(x ="E:/GEDI/B2_US/California/chm_classified_California.tif")
# crs(lidar_chm)
plot(chm_classified_California)
plot(buf, add = TRUE)

#####///////// reclassify ///////////////
# create classification matrix
reclass_df_1_5 <- c(-Inf,2, 1,
                    2, Inf, 2)
# reshape the object into a matrix with columns and rows
reclass_1_5 <- matrix(reclass_df_1_5,
                      ncol = 3,
                      byrow = TRUE)

chm_classified_California <- reclassify(lidar_chm,reclass_1_5)

# temp = "E:/GEDI/B2_US/California"
# writeRaster(chm_classified_California, filename=file.path(temp, "chm_classified_California.tif"),
#             format="GTiff", overwrite=TRUE)


final_California <- cbind(quantile_GEDI1, exact_extract(lidar_chm, quantile_GEDI1, fun = "frac"))

final_California <- subset(final_California, final_California$q98 > 0 & final_California$frac_2 >=0 )
final_California$dev <- final_California$mean_rh98 - final_California$q98
final_California <- subset(final_California, final_California$dev > -40 )
final_California$name <- final_California$PageName
final_California$name <- sub("^", "California", final_California$name)

plot(final_California$mean_rh98, final_California$frac_2 )

shapefile(final_California, filename='E:/GEDI/A2_US/Grided1/Final_Grids1000m/extract_grids1000m/California_Grid_1000m_exct.shp', overwrite = TRUE)

write.table(final_California,file='E:/GEDI/A2_US/Grided1/Final_Grids1000m/extract_grids1000m/California_Grid_1000m_exct.csv',
            append=FALSE, sep= ",", row.names = FALSE,
            col.names=TRUE)







################ Colorado #############

filename <- readShapeSpatial("E:/GEDI/A2_US/Grided/Final_Grids1000m/Colorado_Grid_1000m.shp")
proj4string(filename) <- CRS("+proj=longlat +datum=WGS84 +no_defs +ellps=WGS84 +towgs84=0,0,0")
lidar_chm <- raster(x ="E:/GEDI/A2_US/Colorado/Colorado.tif")
lidar_chm[lidar_chm < 1.01] <- NA
# crs(lidar_chm)
buf <- spTransform(filename, crs(lidar_chm))
# crs(buf)

################### another method for extracting relative height (from raster)  ##############

# Calculate data frame of quantiles ############
quantile_GEDI1 <- cbind(buf, exact_extract(lidar_chm, buf, fun='quantile', quantiles=c(0.50, 0.90, 0.95, 0.98, 0.99, 1.00)))
quantile_GEDI1 <- cbind(quantile_GEDI1, exact_extract(lidar_chm, quantile_GEDI1, fun= c('mean', 'stdev')))
lidar_chm <- raster(x ="E:/GEDI/B2_US/Colorado/chm_classified_Colorado.tif")
# crs(lidar_chm)
# plot(lidar_chm)
# plot(buf, add = TRUE)

#####///////// reclassify ///////////////
# create classification matrix
reclass_df_1_5 <- c(-Inf,2, 1,
                    2, Inf, 2)
# reshape the object into a matrix with columns and rows
reclass_1_5 <- matrix(reclass_df_1_5,
                      ncol = 3,
                      byrow = TRUE)

chm_classified_Colorado <- reclassify(lidar_chm,reclass_1_5)

final_Colorado <- cbind(quantile_GEDI1, exact_extract(chm_classified_Colorado, quantile_GEDI1, fun = "frac"))

final_Colorado <- subset(final_Colorado, final_Colorado$q98 > 0 & final_Colorado$frac_2 >=0 )
final_Colorado$dev <- final_Colorado$mean_rh98 - final_Colorado$q98

final_Colorado$name <- final_Colorado$PageName
final_Colorado$name <- sub("^", "Colorado", final_Colorado$name)
final_Colorado <- subset(final_Colorado, final_Colorado$dev > -40 )
plot(final_Colorado$mean_rh98, final_Colorado$frac_2 )

shapefile(final_Colorado, filename='E:/GEDI/A2_US/Grided1/Final_Grids1000m/extract_grids1000m/Colorado_Grid_1000m_exct.shp', overwrite = TRUE)

write.table(final_Colorado,file='E:/GEDI/A2_US/Grided1/Final_Grids1000m/extract_grids1000m/Colorado_Grid_1000m_exct.csv',
            append=FALSE, sep= ",", row.names = FALSE,
            col.names=TRUE)




################ Louisiana #############

filename <- readShapeSpatial("E:/GEDI/A2_US/Grided/Final_Grids1000m/Louisiana_Grid_1000m.shp")
proj4string(filename) <- CRS("+proj=longlat +datum=WGS84 +no_defs +ellps=WGS84 +towgs84=0,0,0")
lidar_chm <- raster(x ="E:/GEDI/A2_US/Lousiana/Loisiana.tif")
lidar_chm[lidar_chm < 1.01] <- NA
# crs(lidar_chm)
buf <- spTransform(filename, crs(lidar_chm))
# crs(buf)

################### another method for extracting relative height (from raster)  ##############

# Calculate data frame of quantiles ############
quantile_GEDI1 <- cbind(buf, exact_extract(lidar_chm, buf, fun='quantile', quantiles=c(0.50, 0.90, 0.95, 0.98, 0.99, 1.00)))
quantile_GEDI1 <- cbind(quantile_GEDI1, exact_extract(lidar_chm, quantile_GEDI1, fun= c('mean', 'stdev')))
lidar_chm <- raster(x ="E:/GEDI/B2_US/Louisiana/chm_classified_Loisiana.tif")
# crs(lidar_chm)
# plot(lidar_chm)
# plot(buf, add = TRUE)

#####///////// reclassify ///////////////
# create classification matrix
reclass_df_1_5 <- c(-Inf,2, 1,
                    2, Inf, 2)
# reshape the object into a matrix with columns and rows
reclass_1_5 <- matrix(reclass_df_1_5,
                      ncol = 3,
                      byrow = TRUE)

chm_classified_Louisiana <- reclassify(lidar_chm,reclass_1_5)

final_Louisiana <- cbind(quantile_GEDI1, exact_extract(chm_classified_Louisiana, quantile_GEDI1, fun = "frac"))

final_Louisiana <- subset(final_Louisiana, final_Louisiana$q98 > 0 & final_Louisiana$frac_2 >=0 )
final_Louisiana$dev <- final_Louisiana$mean_rh98 - final_Louisiana$q98

final_Louisiana$name <- final_Louisiana$PageName
final_Louisiana$name <- sub("^", "Louisiana", final_Louisiana$name)

plot(final_Louisiana$mean_rh98, final_Louisiana$frac_2 )

shapefile(final_Louisiana, filename='E:/GEDI/A2_US/Grided1/Final_Grids1000m/extract_grids1000m/Louisiana_Grid_1000m_exct.shp', overwrite = TRUE)

write.table(final_Louisiana,file='E:/GEDI/A2_US/Grided1/Final_Grids1000m/extract_grids1000m/Louisiana_Grid_1000m_exct.csv',
            append=FALSE, sep= ",", row.names = FALSE,
            col.names=TRUE)




################ Missouri #############

filename <- readShapeSpatial("E:/GEDI/A2_US/Grided/Final_Grids1000m/Missouri_Grid_1000m.shp")
proj4string(filename) <- CRS("+proj=longlat +datum=WGS84 +no_defs +ellps=WGS84 +towgs84=0,0,0")
lidar_chm <- raster(x ="E:/GEDI/A2_US/Missouri/Missori.tif")
lidar_chm[lidar_chm < 1.01] <- NA
# crs(lidar_chm)
buf <- spTransform(filename, crs(lidar_chm))
# crs(buf)

################### another method for extracting relative height (from raster)  ##############

# Calculate data frame of quantiles ############
quantile_GEDI1 <- cbind(buf, exact_extract(lidar_chm, buf, fun='quantile', quantiles=c(0.50, 0.90, 0.95, 0.98, 0.99, 1.00)))
quantile_GEDI1 <- cbind(quantile_GEDI1, exact_extract(lidar_chm, quantile_GEDI1, fun= c('mean', 'stdev')))
lidar_chm <- raster(x ="E:/GEDI/B2_US/Missouri/chm_classified_Missori.tif")
# crs(lidar_chm)
# plot(lidar_chm)
# plot(buf, add = TRUE)

#####///////// reclassify ///////////////
# create classification matrix
reclass_df_1_5 <- c(-Inf,2, 1,
                    2, Inf, 2)
# reshape the object into a matrix with columns and rows
reclass_1_5 <- matrix(reclass_df_1_5,
                      ncol = 3,
                      byrow = TRUE)

chm_classified_Missouri <- reclassify(lidar_chm,reclass_1_5)

final_Missouri <- cbind(quantile_GEDI1, exact_extract(chm_classified_Missouri, quantile_GEDI1, fun = "frac"))

final_Missouri <- subset(final_Missouri, final_Missouri$q98 > 0 & final_Missouri$frac_2 >=0 )
final_Missouri$dev <- final_Missouri$mean_rh98 - final_Missouri$q98

final_Missouri$name <- final_Missouri$PageName
final_Missouri$name <- sub("^", "Missouri", final_Missouri$name)


plot(final_Missouri$mean_rh98, final_Missouri$frac_2 )

shapefile(final_Missouri, filename='E:/GEDI/A2_US/Grided1/Final_Grids1000m/extract_grids1000m/Missouri_Grid_1000m_exct.shp', overwrite = TRUE)

write.table(final_Missouri,file='E:/GEDI/A2_US/Grided1/Final_Grids1000m/extract_grids1000m/Missouri_Grid_1000m_exct.csv',
            append=FALSE, sep= ",", row.names = FALSE,
            col.names=TRUE)





################ Montana #############

filename <- readShapeSpatial("E:/GEDI/A2_US/Grided/Final_Grids1000m/Montana_Grid_1000m.shp")
proj4string(filename) <- CRS("+proj=longlat +datum=WGS84 +no_defs +ellps=WGS84 +towgs84=0,0,0")
lidar_chm <- raster(x ="E:/GEDI/A2_US/Montana/Montana.tif")
lidar_chm[lidar_chm < 1.01] <- NA
# crs(lidar_chm)
buf <- spTransform(filename, crs(lidar_chm))
# crs(buf)

################### another method for extracting relative height (from raster)  ##############

# Calculate data frame of quantiles ############
quantile_GEDI1 <- cbind(buf, exact_extract(lidar_chm, buf, fun='quantile', quantiles=c(0.50, 0.90, 0.95, 0.98, 0.99, 1.00)))
quantile_GEDI1 <- cbind(quantile_GEDI1, exact_extract(lidar_chm, quantile_GEDI1, fun= c('mean', 'stdev')))
lidar_chm <- raster(x ="E:/GEDI/B2_US/Montana/chm_classified_Montana.tif")
# crs(lidar_chm)
# plot(lidar_chm)
# plot(buf, add = TRUE)

#####///////// reclassify ///////////////
# create classification matrix
reclass_df_1_5 <- c(-Inf,2, 1,
                    2, Inf, 2)
# reshape the object into a matrix with columns and rows
reclass_1_5 <- matrix(reclass_df_1_5,
                      ncol = 3,
                      byrow = TRUE)

chm_classified_Montana <- reclassify(lidar_chm,reclass_1_5)

final_Montana <- cbind(quantile_GEDI1, exact_extract(chm_classified_Montana, quantile_GEDI1, fun = "frac"))

final_Montana <- subset(final_Montana, final_Montana$q98 > 0 & final_Montana$frac_2 >=0 )
final_Montana$dev <- final_Montana$mean_rh98 - final_Montana$q98

final_Montana$name <- final_Montana$PageName
final_Montana$name <- sub("^", "Montana", final_Montana$name)



final_Montana <- setNames(final_Montana, c("PageName", "PageNumber", "mean_rh98", "std_rh98" , "sum_Area_S" ,
                                           "Polygon_Co" , "Shape_Leng" , "Shape_Area", "mean_gedi_" ,"std_gedi_c" , 
                                           "sum_Area_1" , "Polygon__1" , "q50", "q90" , "q95", "q98", "q99", "q100","mean", "stdev",
                                           "frac_1" , "frac_2" , "dev", "name"  ))

plot(final_Montana$mean_rh98, final_Montana$frac_2 )

shapefile(final_Montana, filename='E:/GEDI/A2_US/Grided1/Final_Grids1000m/extract_grids1000m/Montana_Grid_1000m_exct.shp', overwrite = TRUE)

write.table(final_Montana,file='E:/GEDI/A2_US/Grided1/Final_Grids1000m/extract_grids1000m/Montana_Grid_1000m_exct.csv',
            append=FALSE, sep= ",", row.names = FALSE,
            col.names=TRUE)




# 
# ################ NC_Tenessee #############
# 
# filename <- readShapeSpatial("E:/GEDI/A2_US/Grided/Final_Grids1000m/NC_tenessee_Grid_1000m.shp")
# proj4string(filename) <- CRS("+proj=longlat +datum=WGS84 +no_defs +ellps=WGS84 +towgs84=0,0,0")
# lidar_chm <- raster(x ="E:/GEDI/A2_US/NC_Tenessee/NC_tenessee_combine.tif")
# lidar_chm[lidar_chm < 1.01] <- NA
# # crs(lidar_chm)
# buf <- spTransform(filename, crs(lidar_chm))
# # crs(buf)
# 
# ################### another method for extracting relative height (from raster)  ##############
# 
# # Calculate data frame of quantiles ############
# quantile_GEDI1 <- cbind(buf, exact_extract(lidar_chm, buf, fun='quantile', quantiles=c(0.50, 0.90, 0.95, 0.98, 0.99, 1.00)))
# quantile_GEDI1 <- cbind(quantile_GEDI1, exact_extract(lidar_chm, quantile_GEDI1, fun= c('mean', 'stdev')))
# lidar_chm <- raster(x ="E:/GEDI/B2_US/NC/chm_classified_NC_tenessee.tif")
# # crs(lidar_chm)
# # plot(lidar_chm)
# # plot(buf, add = TRUE)
# 
# #####///////// reclassify ///////////////
# # create classification matrix
# reclass_df_1_5 <- c(-Inf,2, 1,
#                     2, Inf, 2)
# # reshape the object into a matrix with columns and rows
# reclass_1_5 <- matrix(reclass_df_1_5,
#                       ncol = 3,
#                       byrow = TRUE)
# 
# chm_classified_NC_Tenessee <- reclassify(lidar_chm,reclass_1_5)
# 
# final_NC_Tenessee <- cbind(quantile_GEDI1, exact_extract(chm_classified_NC_Tenessee, quantile_GEDI1, fun = "frac"))
# 
# final_NC_Tenessee <- subset(final_NC_Tenessee, final_NC_Tenessee$q98 > 0 & final_NC_Tenessee$frac_2 >=0 )
# final_NC_Tenessee$dev <- final_NC_Tenessee$mean_rh98 - final_NC_Tenessee$q98
# 
# final_NC_Tenessee$name <- final_NC_Tenessee$PageName
# final_NC_Tenessee$name <- sub("^", "NC_Tenessee", final_NC_Tenessee$name)
# 
# final_NC_Tenessee <- setNames(final_NC_Tenessee, c("PageName", "PageNumber", "mean_rh98", "std_rh98" , "sum_Area_S" ,
#                                                    "Polygon_Co" , "Shape_Leng" , "Shape_Area", "mean_gedi_" ,"std_gedi_c" , 
#                                                    "sum_Area_1" , "Polygon__1" , "q50", "q90" , "q95", "q98", "q99", "q100","mean", "stdev",
#                                                    "frac_1" , "frac_2" , "dev", "name"  ))
# 
# plot(final_NC_Tenessee$mean_rh98, final_NC_Tenessee$frac_2 )
# 
# shapefile(final_NC_Tenessee, filename='E:/GEDI/A2_US/Grided1/Final_Grids1000m/extract_grids1000m/NC_Tenessee_Grid_1000m_exct.shp', overwrite = TRUE)
# 
# write.table(final_NC_Tenessee,file='E:/GEDI/A2_US/Grided1/Final_Grids1000m/extract_grids1000m/NC_Tenessee_Grid_1000m_exct.csv',
#             append=FALSE, sep= ",", row.names = FALSE,
#             col.names=TRUE)
# 














################ NY #############

filename <- readShapeSpatial("E:/GEDI/A2_US/Grided/Final_Grids1000m/NY_Grid_1000m.shp")
proj4string(filename) <- CRS("+proj=longlat +datum=WGS84 +no_defs +ellps=WGS84 +towgs84=0,0,0")
lidar_chm <- raster(x ="E:/GEDI/A2_US/NY/NY_georef.tif")
lidar_chm[lidar_chm < 1.01] <- NA
# crs(lidar_chm)
buf <- spTransform(filename, crs(lidar_chm))
# crs(buf)

################### another method for extracting relative height (from raster)  ##############

# Calculate data frame of quantiles ############
quantile_GEDI1 <- cbind(buf, exact_extract(lidar_chm, buf, fun='quantile', quantiles=c(0.50, 0.90, 0.95, 0.98, 0.99, 1.00)))
quantile_GEDI1 <- cbind(quantile_GEDI1, exact_extract(lidar_chm, quantile_GEDI1, fun= c('mean', 'stdev')))
lidar_chm <- raster(x ="E:/GEDI/B2_US/NY1/chm_class_NY_proj.tif")
# crs(lidar_chm)
# plot(lidar_chm)
# plot(buf, add = TRUE)

#####///////// reclassify ///////////////
# create classification matrix
reclass_df_1_5 <- c(-Inf,3, 1,
                    3, Inf, 2)
# reshape the object into a matrix with columns and rows
reclass_1_5 <- matrix(reclass_df_1_5,
                      ncol = 3,
                      byrow = TRUE)

chm_classified_NY <- reclassify(lidar_chm,reclass_1_5)

final_NY <- cbind(quantile_GEDI1, exact_extract(chm_classified_NY, quantile_GEDI1, fun = "frac"))

final_NY <- subset(final_NY, final_NY$q98 > 0 & final_NY$frac_2 >=0 )
final_NY$dev <- final_NY$mean_rh98 - final_NY$q98

final_NY$name <- final_NY$PageName
final_NY$name <- sub("^", "NY", final_NY$name)

plot(final_NY$mean_rh98, final_NY$frac_2 )

shapefile(final_NY, filename='E:/GEDI/A2_US/Grided1/Final_Grids1000m/extract_grids1000m/NY_Grid_1000m_exct.shp', overwrite = TRUE)

write.table(final_NY,file='E:/GEDI/A2_US/Grided1/Final_Grids1000m/extract_grids1000m/NY_Grid_1000m_exct.csv',
            append=FALSE, sep= ",", row.names = FALSE,
            col.names=TRUE)







################ Oklahoma #############

filename <- readShapeSpatial("E:/GEDI/A2_US/Grided/Final_Grids1000m/Oklohama_Grid_1000m.shp")
proj4string(filename) <- CRS("+proj=longlat +datum=WGS84 +no_defs +ellps=WGS84 +towgs84=0,0,0")
lidar_chm <- raster(x ="E:/GEDI/A2_US/Oklahoma/Oklohama.tif")
lidar_chm[lidar_chm < 1.01] <- NA
# crs(lidar_chm)
buf <- spTransform(filename, crs(lidar_chm))
# crs(buf)

################### another method for extracting relative height (from raster)  ##############

# Calculate data frame of quantiles ############
quantile_GEDI1 <- cbind(buf, exact_extract(lidar_chm, buf, fun='quantile', quantiles=c(0.50, 0.90, 0.95, 0.98, 0.99, 1.00)))
quantile_GEDI1 <- cbind(quantile_GEDI1, exact_extract(lidar_chm, quantile_GEDI1, fun= c('mean', 'stdev')))
lidar_chm <- raster(x ="E:/GEDI/B2_US/Oklahoma/chm_classified_Oklahoma.tif")
# crs(lidar_chm)
# plot(lidar_chm)
# plot(buf, add = TRUE)

#####///////// reclassify ///////////////
# create classification matrix
reclass_df_1_5 <- c(-Inf,2, 1,
                    2, Inf, 2)
# reshape the object into a matrix with columns and rows
reclass_1_5 <- matrix(reclass_df_1_5,
                      ncol = 3,
                      byrow = TRUE)

chm_classified_Oklahoma <- reclassify(lidar_chm,reclass_1_5)

final_Oklahoma <- cbind(quantile_GEDI1, exact_extract(chm_classified_Oklahoma, quantile_GEDI1, fun = "frac"))

final_Oklahoma <- subset(final_Oklahoma, final_Oklahoma$q98 > 0 & final_Oklahoma$frac_2 >=0 )
final_Oklahoma$dev <- final_Oklahoma$mean_rh98 - final_Oklahoma$q98

final_Oklahoma$name <- final_Oklahoma$PageName
final_Oklahoma$name <- sub("^", "Oklahoma", final_Oklahoma$name)
final_Oklahoma <- subset(final_Oklahoma, final_Oklahoma$dev > -40 )
plot(final_Oklahoma$mean_rh98, final_Oklahoma$frac_2 )

shapefile(final_Oklahoma, filename='E:/GEDI/A2_US/Grided1/Final_Grids1000m/extract_grids1000m/Oklahoma_Grid_1000m_exct.shp', overwrite = TRUE)

write.table(final_Oklahoma,file='E:/GEDI/A2_US/Grided1/Final_Grids1000m/extract_grids1000m/Oklahoma_Grid_1000m_exct.csv',
            append=FALSE, sep= ",", row.names = FALSE,
            col.names=TRUE)





################ Oregon #############

filename <- readShapeSpatial("E:/GEDI/A2_US/Grided/Final_Grids1000m/Oregon_Grid_1000m.shp")
proj4string(filename) <- CRS("+proj=longlat +datum=WGS84 +no_defs +ellps=WGS84 +towgs84=0,0,0")
lidar_chm <- raster(x ="E:/GEDI/A2_US/Oregon/Oregon.tif")
lidar_chm[lidar_chm < 1.01] <- NA
# crs(lidar_chm)
buf <- spTransform(filename, crs(lidar_chm))
# crs(buf)

################### another method for extracting relative height (from raster)  ##############

# Calculate data frame of quantiles ############
quantile_GEDI1 <- cbind(buf, exact_extract(lidar_chm, buf, fun='quantile', quantiles=c(0.50, 0.90, 0.95, 0.98, 0.99, 1.00)))
quantile_GEDI1 <- cbind(quantile_GEDI1, exact_extract(lidar_chm, quantile_GEDI1, fun= c('mean', 'stdev')))
lidar_chm <- raster(x ="E:/GEDI/B2_US/Oregon/chm_classified_Oregon.tif")
# crs(lidar_chm)
# plot(lidar_chm)
# plot(buf, add = TRUE)

#####///////// reclassify ///////////////
# create classification matrix
reclass_df_1_5 <- c(-Inf,2, 1,
                    2, Inf, 2)
# reshape the object into a matrix with columns and rows
reclass_1_5 <- matrix(reclass_df_1_5,
                      ncol = 3,
                      byrow = TRUE)

chm_classified_Oregon <- reclassify(lidar_chm,reclass_1_5)

final_Oregon <- cbind(quantile_GEDI1, exact_extract(chm_classified_Oregon, quantile_GEDI1, fun = "frac"))

final_Oregon <- subset(final_Oregon, final_Oregon$q98 > 0 & final_Oregon$frac_2 >=0 )
final_Oregon$dev <- final_Oregon$mean_rh98 - final_Oregon$q98

final_Oregon$name <- final_Oregon$PageName
final_Oregon$name <- sub("^", "Oregon", final_Oregon$name)
final_Oregon <- subset(final_Oregon, final_Oregon$dev > -40 )
plot(final_Oregon$mean_rh98, final_Oregon$frac_2 )

shapefile(final_Oregon, filename='E:/GEDI/A2_US/Grided1/Final_Grids1000m/extract_grids1000m/Oregon_Grid_1000m_exct.shp', overwrite = TRUE)

write.table(final_Oregon,file='E:/GEDI/A2_US/Grided1/Final_Grids1000m/extract_grids1000m/Oregon_Grid_1000m_exct.csv',
            append=FALSE, sep= ",", row.names = FALSE,
            col.names=TRUE)


################ Penn #############

filename <- readShapeSpatial("E:/GEDI/A2_US/Grided/Final_Grids1000m/Penn_Grid_1000m.shp")
proj4string(filename) <- CRS("+proj=longlat +datum=WGS84 +no_defs +ellps=WGS84 +towgs84=0,0,0")
lidar_chm <- raster(x ="E:/GEDI/A2_US/Penn/Penn_new_georef.tif")
lidar_chm[lidar_chm < 1.01] <- NA
# crs(lidar_chm)
buf <- spTransform(filename, crs(lidar_chm))
# crs(buf)

################### another method for extracting relative height (from raster)  ##############

# Calculate data frame of quantiles ############
quantile_GEDI1 <- cbind(buf, exact_extract(lidar_chm, buf, fun='quantile', quantiles=c(0.50, 0.90, 0.95, 0.98, 0.99, 1.00)))
quantile_GEDI1 <- cbind(quantile_GEDI1, exact_extract(lidar_chm, quantile_GEDI1, fun= c('mean', 'stdev')))
lidar_chm <- raster(x ="E:/GEDI/B2_US/Penn/chm_classified_Penn_new.tif")
# crs(lidar_chm)
# plot(lidar_chm)
# plot(buf, add = TRUE)

#####///////// reclassify ///////////////
# create classification matrix
reclass_df_1_5 <- c(-Inf,2, 1,
                    2, Inf, 2)
# reshape the object into a matrix with columns and rows
reclass_1_5 <- matrix(reclass_df_1_5,
                      ncol = 3,
                      byrow = TRUE)

chm_classified_Penn <- reclassify(lidar_chm,reclass_1_5)

final_Penn <- cbind(quantile_GEDI1, exact_extract(chm_classified_Penn, quantile_GEDI1, fun = "frac"))

final_Penn <- subset(final_Penn, final_Penn$q98 > 0 & final_Penn$frac_2 >=0 )
final_Penn$dev <- final_Penn$mean_rh98 - final_Penn$q98

final_Penn$name <- final_Penn$PageName
final_Penn$name <- sub("^", "Penn", final_Penn$name)
final_Penn <- subset(final_Penn, final_Penn$dev > -40 )
plot(final_Penn$mean_rh98, final_Penn$frac_2 )

shapefile(final_Penn, filename='E:/GEDI/A2_US/Grided1/Final_Grids1000m/extract_grids1000m/Penn_Grid_1000m_exct.shp', overwrite = TRUE)

write.table(final_Penn,file='E:/GEDI/A2_US/Grided1/Final_Grids1000m/extract_grids1000m/Penn_Grid_1000m_exct.csv',
            append=FALSE, sep= ",", row.names = FALSE,
            col.names=TRUE)




################ South_Dakota #############

filename <- readShapeSpatial("E:/GEDI/A2_US/Grided/Final_Grids1000m/South_Dakota_Grid_1000m.shp")
proj4string(filename) <- CRS("+proj=longlat +datum=WGS84 +no_defs +ellps=WGS84 +towgs84=0,0,0")
lidar_chm <- raster(x ="E:/GEDI/A2_US/South_Dakota/South_Dakota.tif")
lidar_chm[lidar_chm < 1.01] <- NA
# crs(lidar_chm)
buf <- spTransform(filename, crs(lidar_chm))
# crs(buf)

################### another method for extracting relative height (from raster)  ##############

# Calculate data frame of quantiles ############
quantile_GEDI1 <- cbind(buf, exact_extract(lidar_chm, buf, fun='quantile', quantiles=c(0.50, 0.90, 0.95, 0.98, 0.99, 1.00)))
quantile_GEDI1 <- cbind(quantile_GEDI1, exact_extract(lidar_chm, quantile_GEDI1, fun= c('mean', 'stdev')))
lidar_chm <- raster(x ="E:/GEDI/B2_US/South_Dakota/chm_classified_South_Dakota.tif")
# crs(lidar_chm)
# plot(lidar_chm)
# plot(buf, add = TRUE)

#####///////// reclassify ///////////////
# create classification matrix
reclass_df_1_5 <- c(-Inf,2, 1,
                    2, Inf, 2)
# reshape the object into a matrix with columns and rows
reclass_1_5 <- matrix(reclass_df_1_5,
                      ncol = 3,
                      byrow = TRUE)

chm_classified_South_Dakota <- reclassify(lidar_chm,reclass_1_5)

final_South_Dakota <- cbind(quantile_GEDI1, exact_extract(chm_classified_South_Dakota, quantile_GEDI1, fun = "frac"))

final_South_Dakota <- subset(final_South_Dakota, final_South_Dakota$q98 > 0 & final_South_Dakota$frac_2 >=0 )
final_South_Dakota$dev <- final_South_Dakota$mean_rh98 - final_South_Dakota$q98

final_South_Dakota$name <- final_South_Dakota$PageName
final_South_Dakota$name <- sub("^", "South_Dakota", final_South_Dakota$name)
final_South_Dakota <- subset(final_South_Dakota, final_South_Dakota$dev > -40 )
plot(final_South_Dakota$mean_rh98, final_South_Dakota$frac_2 )

shapefile(final_South_Dakota, filename='E:/GEDI/A2_US/Grided1/Final_Grids1000m/extract_grids1000m/South_Dakota_Grid_1000m_exct.shp', overwrite = TRUE)

write.table(final_South_Dakota,file='E:/GEDI/A2_US/Grided1/Final_Grids1000m/extract_grids1000m/South_Dakota_Grid_1000m_exct.csv',
            append=FALSE, sep= ",", row.names = FALSE,
            col.names=TRUE)






################ Texas #############

filename <- readShapeSpatial("E:/GEDI/A2_US/Grided/Final_Grids1000m/Texas_Grid_1000m.shp")
proj4string(filename) <- CRS("+proj=longlat +datum=WGS84 +no_defs +ellps=WGS84 +towgs84=0,0,0")
lidar_chm <- raster(x ="E:/GEDI/A2_US/Texas/Texas.tif")
lidar_chm[lidar_chm < 1.01] <- NA
# crs(lidar_chm)
buf <- spTransform(filename, crs(lidar_chm))
# crs(buf)

################### another method for extracting relative height (from raster)  ##############

# Calculate data frame of quantiles ############
quantile_GEDI1 <- cbind(buf, exact_extract(lidar_chm, buf, fun='quantile', quantiles=c(0.50, 0.90, 0.95, 0.98, 0.99, 1.00)))
quantile_GEDI1 <- cbind(quantile_GEDI1, exact_extract(lidar_chm, quantile_GEDI1, fun= c('mean', 'stdev')))
lidar_chm <- raster(x ="E:/GEDI/B2_US/Texas/chm_classified_Texas.tif")
# crs(lidar_chm)
# plot(lidar_chm)
# plot(buf, add = TRUE)

#####///////// reclassify ///////////////
# create classification matrix
reclass_df_1_5 <- c(-Inf,2, 1,
                    2, Inf, 2)
# reshape the object into a matrix with columns and rows
reclass_1_5 <- matrix(reclass_df_1_5,
                      ncol = 3,
                      byrow = TRUE)

chm_classified_Texas <- reclassify(lidar_chm,reclass_1_5)

final_Texas <- cbind(quantile_GEDI1, exact_extract(chm_classified_Texas, quantile_GEDI1, fun = "frac"))

final_Texas <- subset(final_Texas, final_Texas$q98 > 0 & final_Texas$frac_2 >=0 )
final_Texas$dev <- final_Texas$mean_rh98 - final_Texas$q98

final_Texas$name <- final_Texas$PageName
final_Texas$name <- sub("^", "Texas", final_Texas$name)
final_Texas <- subset(final_Texas, final_Texas$dev > -40 )
plot(final_Texas$mean_rh98, final_Texas$frac_2 )

shapefile(final_Texas, filename='E:/GEDI/A2_US/Grided1/Final_Grids1000m/extract_grids1000m/Texas_Grid_1000m_exct.shp', overwrite = TRUE)

write.table(final_Texas,file='E:/GEDI/A2_US/Grided1/Final_Grids1000m/extract_grids1000m/Texas_Grid_1000m_exct.csv',
            append=FALSE, sep= ",", row.names = FALSE,
            col.names=TRUE)



################ Utah #############

filename <- readShapeSpatial("E:/GEDI/A2_US/Grided/Final_Grids1000m/Utah_Grid_1000m.shp")
proj4string(filename) <- CRS("+proj=longlat +datum=WGS84 +no_defs +ellps=WGS84 +towgs84=0,0,0")
lidar_chm <- raster(x ="E:/GEDI/A2_US/Utah/Utah1.tif")
lidar_chm[lidar_chm < 1.01] <- NA
# crs(lidar_chm)
buf <- spTransform(filename, crs(lidar_chm))
# crs(buf)

################### another method for extracting relative height (from raster)  ##############

# Calculate data frame of quantiles ############
quantile_GEDI1 <- cbind(buf, exact_extract(lidar_chm, buf, fun='quantile', quantiles=c(0.50, 0.90, 0.95, 0.98, 0.99, 1.00)))
quantile_GEDI1 <- cbind(quantile_GEDI1, exact_extract(lidar_chm, quantile_GEDI1, fun= c('mean', 'stdev')))
lidar_chm <- raster(x ="E:/GEDI/B2_US/Utah/chm_classified_Utah1.tif")
# crs(lidar_chm)
# plot(lidar_chm)
# plot(buf, add = TRUE)

#####///////// reclassify ///////////////
# create classification matrix
reclass_df_1_5 <- c(-Inf,2, 1,
                    2, Inf, 2)
# reshape the object into a matrix with columns and rows
reclass_1_5 <- matrix(reclass_df_1_5,
                      ncol = 3,
                      byrow = TRUE)

chm_classified_Utah <- reclassify(lidar_chm,reclass_1_5)

final_Utah <- cbind(quantile_GEDI1, exact_extract(chm_classified_Utah, quantile_GEDI1, fun = "frac"))

final_Utah <- subset(final_Utah, final_Utah$q98 > 0 & final_Utah$frac_2 >=0 )
final_Utah$dev <- final_Utah$mean_rh98 - final_Utah$q98

final_Utah$name <- final_Utah$PageName
final_Utah$name <- sub("^", "Utah", final_Utah$name)
final_Utah <- subset(final_Utah, final_Utah$dev > -40 )

final_Utah <- setNames(final_Utah, c("PageName", "PageNumber", "mean_rh98", "std_rh98" , "sum_Area_S" ,
                                     "Polygon_Co" , "Shape_Leng" , "Shape_Area", "mean_gedi_" ,"std_gedi_c" , 
                                     "sum_Area_1" , "Polygon__1" , "q50", "q90" , "q95", "q98", "q99", "q100","mean", "stdev",
                                     "frac_1" , "frac_2" , "dev", "name"  ))

plot(final_Utah$mean_rh98, final_Utah$frac_2 )

shapefile(final_Utah, filename='E:/GEDI/A2_US/Grided1/Final_Grids1000m/extract_grids1000m/Utah_Grid_1000m_exct.shp', overwrite = TRUE)

write.table(final_Utah,file='E:/GEDI/A2_US/Grided1/Final_Grids1000m/extract_grids1000m/Utah_Grid_1000m_exct.csv',
            append=FALSE, sep= ",", row.names = FALSE,
            col.names=TRUE)





################ WV #############

filename <- readShapeSpatial("E:/GEDI/A2_US/Grided/Final_Grids1000m/WV_Grid_1000m.shp")
proj4string(filename) <- CRS("+proj=longlat +datum=WGS84 +no_defs +ellps=WGS84 +towgs84=0,0,0")
lidar_chm <- raster(x ="E:/GEDI/A2_US/WV/WV_Georef_raster.tif")
lidar_chm[lidar_chm < 1.01] <- NA
# crs(lidar_chm)
buf <- spTransform(filename, crs(lidar_chm))
# crs(buf)

################### another method for extracting relative height (from raster)  ##############

# Calculate data frame of quantiles ############
quantile_GEDI1 <- cbind(buf, exact_extract(lidar_chm, buf, fun='quantile', quantiles=c(0.50, 0.90, 0.95, 0.98, 0.99, 1.00)))
quantile_GEDI1 <- cbind(quantile_GEDI1, exact_extract(lidar_chm, quantile_GEDI1, fun= c('mean', 'stdev')))
lidar_chm <- raster(x ="E:/GEDI/B2_US/WV/chm_classified_WV_proj.tif")
# crs(lidar_chm)
# plot(lidar_chm)
# plot(buf, add = TRUE)

#####///////// reclassify ///////////////
# create classification matrix
reclass_df_1_5 <- c(-Inf,2, 1,
                    2, Inf, 2)
# reshape the object into a matrix with columns and rows
reclass_1_5 <- matrix(reclass_df_1_5,
                      ncol = 3,
                      byrow = TRUE)

chm_classified_WV <- reclassify(lidar_chm,reclass_1_5)

final_WV <- cbind(quantile_GEDI1, exact_extract(chm_classified_WV, quantile_GEDI1, fun = "frac"))

final_WV <- subset(final_WV, final_WV$q98 > 0 & final_WV$frac_2 >=0 )
final_WV$dev <- final_WV$mean_rh98 - final_WV$q98

final_WV$name <- final_WV$PageName
final_WV$name <- sub("^", "WV", final_WV$name)
final_WV <- subset(final_WV, final_WV$dev > -40 )
plot(final_WV$mean_rh98, final_WV$frac_2 )

shapefile(final_WV, filename='E:/GEDI/A2_US/Grided1/Final_Grids1000m/extract_grids1000m/WV_Grid_1000m_exct.shp', overwrite = TRUE)

write.table(final_WV,file='E:/GEDI/A2_US/Grided1/Final_Grids1000m/extract_grids1000m/WV_Grid_1000m_exct.csv',
            append=FALSE, sep= ",", row.names = FALSE,
            col.names=TRUE)


final_alabama2<- read.csv("E:/GEDI/A2_US/Grided1/Final_Grids1000m/extract_grids1000m/Alabama_Grid_1000m_exct.csv")
final_Arizona<- read.csv("E:/GEDI/A2_US/Grided1/Final_Grids1000m/extract_grids1000m/Arizona_Grid_1000m_exct.csv")
final_Arkansas<- read.csv("E:/GEDI/A2_US/Grided1/Final_Grids1000m/extract_grids1000m/Arkansas_Grid_1000m_exct.csv")
filename81<- read.csv("E:/GEDI/A2_US/Grided1/Final_Grids1000m/extract_grids1000m/California_Grid_1000m_exct.csv")
filename82 = subset(filename81, select = c(1:20))
filename83 = subset(filename81, select = c(9838, 9839))
filename84 <- readShapeSpatial("E:/GEDI/A2_US/Grided/Final_Grids1000m/extract_grids1000m00mi.shp")


filename83 = subset(filename834 , select = c(9838, 9839))
final_Colorado<- read.csv("E:/GEDI/A2_US/Grided1/Final_Grids1000m/extract_grids1000m/Colorado_Grid_1000m_exct.csv")
final_Louisiana<- read.csv("E:/GEDI/A2_US/Grided1/Final_Grids1000m/extract_grids1000m/Louisiana_Grid_1000m_exct.csv")
final_Missouri<- read.csv("E:/GEDI/A2_US/Grided1/Final_Grids1000m/extract_grids1000m/Missouri_Grid_1000m_exct.csv")
final_Montana<- read.csv("E:/GEDI/A2_US/Grided1/Final_Grids1000m/extract_grids1000m/Montana_Grid_1000m_exct.csv")

# 

# 
# final_alabama2 <- setNames(final_alabama, c("PageName", "PageNumber", "mean_rh98", "std_rh98" , "sum_Area_S" ,
#                                             "Polygon_Co" , "Shape_Leng" , "Shape_Area", "mean_gedi_" ,"std_gedi_c" , 
#                                             "sum_Area_1" , "Polygon__1" , "q50", "q90" , "q95", "q98", "q99", "q100","mean", "stdev",
#                                             "frac_1" , "frac_2" , "dev", "name"  ))

final_alabama1 = data.frame(final_alabama2)
final_Arizona1 = data.frame(final_Arizona)
final_Arkansas1 = data.frame(final_Arkansas)
final_California1 = data.frame(final_California)
final_Colorado1 = data.frame(final_Colorado)
final_Louisiana1 = data.frame(final_Louisiana)
final_Missouri1 = data.frame(final_Missouri)
final_Montana1 = data.frame(final_Montana)
filename23 = subset(final_Montana1 , select = c(1:20))
filename33 = subset(final_Montana1 , select = c(1, 22:25))
filename43 = merge(filename23,filename33,by="PageName")
final_Montana1 <- setNames(filename43, c("PageName", "PageNumber", "mean_rh98", "std_rh98" , "sum_Area_S" ,
                                         "Polygon_Co" , "Shape_Leng" , "Shape_Area", "mean_gedi_" ,"std_gedi_c" ,
                                         "sum_Area_1" , "Polygon__1" , "q50", "q90" , "q95", "q98", "q99", "q100","mean", "stdev",
                                         "frac_1" , "frac_2" , "dev", "name"  ))
# final_NC_Tenessee1 = data.frame(final_NC_Tenessee)
final_NY1 = data.frame(final_NY)
final_Oklahoma1  = data.frame(final_Oklahoma)
final_Oregon1 = data.frame(final_Oregon)
final_Penn1 = data.frame(final_Penn)
final_South_Dakota1 = data.frame(final_South_Dakota)
final_Texas1 = data.frame(final_Texas)
final_Utah1 = data.frame(final_Utah)
final_WV1 = data.frame(final_WV)



newdf = rbind.data.frame(final_alabama1, final_Arizona1, final_Arkansas1 ,  final_Colorado1 , 
                         final_Louisiana1, final_Missouri1, final_Montana1 ,  final_NY1 , final_Oklahoma1 ,
                         final_Oregon1 , final_Penn1, final_South_Dakota1,  final_Texas1 ,final_Utah1, final_WV1 )

plot(newdf$mean_rh98, newdf$dev )

write.table(newdf,file='E:/GEDI/A2_US/Grided1/Final_Grids1000m/extract_grids1000m/All_sites_Grid_1000m_exct.csv',
            append=FALSE, sep= ",", row.names = FALSE,
            col.names=TRUE)




















newdf <- read.csv("E:/GEDI/A2_US/Grided/Final_Grids1000m/extract_grids1000m/All_sites_Grid_1000m_exct.csv")
newdf <- subset(newdf, newdf$dev > -20 )



try21 <- newdf #merge(a2, b2, by = "sht_nmb")


png(file="E:/GEDI/A2_US/Grided/Final_Grids1000m/extract_grids1000m/All_sites_Grid_1000m_exct.png", width=800, height=450, res = 120)
# Create a scatter plot with custom colors and a single legend
ggplot(data = try21, aes(x = frac_2, y = mean_rh98    , color = dev, alpha = dev)) +
  geom_point(shape=".", size = 0.00125) +
  ggtitle("                                   GEDI Height vs USGS Cover 1km") +
  labs(x = "USGS  Cover (fraction)", y = "GEDI  Height (m)") +
  scale_alpha_continuous(range = c(0.1, 1), guide = FALSE) +  # Disable alpha legend
  scale_color_gradient(low = "blue", high = "darkgreen", guide = guide_colorbar(title = "Deviation (m)")) +  # Customize color legend
  theme_minimal() 

# + guides(alpha = guide_legend(title = "Z-value")) + # Customize alpha legend
# geom_abline(color="Red") 
# +labs(color = "Density")
dev.off()

# ggplot(data = try21, aes(x = frac_2, y = mean_rh98)) +
#   geom_boxplot(alpha = 0)
# + geom_jitter(  color = dev, alpha = dev)


tags <- c("[0-5m)","[5-10)", "[10-15)", "[15-20)", "[20-25)", "[25-30)","[30-35)", "[35-40)","[40-45)", "[45-50m>)")

vgroup <- as_tibble(try21) %>% 
  mutate(tag = case_when(
    mean_rh98 >= 0  & mean_rh98 < 5  & frac_2 >= 0.0  & frac_2 < 0.10  ~ tags[1],
    # mean_rh98 >= 0  & mean_rh98 < 5  & frac_2 >= 0.10  & frac_2 < 0.20  ~ tags[1],
    mean_rh98 >= 5  & mean_rh98 < 10 & frac_2 >= 0.10 & frac_2 < 0.20  ~ tags[2],
    mean_rh98 >= 10 & mean_rh98 < 15 & frac_2 >= 0.20 & frac_2 < 0.30  ~ tags[3],
    mean_rh98 >= 15 & mean_rh98 < 20 & frac_2 >= 0.30 & frac_2 < 0.40  ~ tags[4],
    mean_rh98 >= 20 & mean_rh98 < 25 & frac_2 >= 0.40 & frac_2 < 0.50  ~ tags[5],
    mean_rh98 >= 25 & mean_rh98 < 30 & frac_2 >= 0.50 & frac_2 < 0.60  ~ tags[6],
    mean_rh98 >= 30 & mean_rh98 < 35 & frac_2 >= 0.60 & frac_2 < 0.70  ~ tags[7],
    mean_rh98 >= 35 & mean_rh98 < 40 & frac_2 >= 0.70 & frac_2 < 0.80  ~ tags[8],
    mean_rh98 >= 40 & mean_rh98 < 45 & frac_2 >= 0.80 & frac_2 < 0.90  ~ tags[9],
    mean_rh98 >= 45                              & frac_2 >= 0.90  ~ tags[10]
  ))


vgroup <- as_tibble(try21) %>% 
  mutate(tag = case_when(
    mean_rh98 >= 0  & mean_rh98 < 5    ~ tags[1],
    mean_rh98 >= 5  & mean_rh98 < 10   ~ tags[2],
    mean_rh98 >= 10 & mean_rh98 < 15   ~ tags[3],
    mean_rh98 >= 15 & mean_rh98 < 20   ~ tags[4],
    mean_rh98 >= 20 & mean_rh98 < 25   ~ tags[5],
    mean_rh98 >= 25 & mean_rh98 < 30   ~ tags[6],
    mean_rh98 >= 30 & mean_rh98 < 35   ~ tags[7],
    mean_rh98 >= 35 & mean_rh98 < 40   ~ tags[8],
    mean_rh98 >= 40 & mean_rh98 < 45   ~ tags[9],
    mean_rh98 >= 45               ~ tags[10]
  ))

summary(vgroup)

vgroup$tag <- factor(vgroup$tag,
                     levels = tags,
                     ordered = FALSE)
summary(vgroup$tag)

png(file="E:/GEDI/A2_US/Grided/Final_Grids1000m/extract_grids1000m/All_sites_Grid_1000m_exct2.png", width=800, height=450, res = 120)
ggplot(data = vgroup, mapping = aes(x=tag,y=frac_2)) + 
  geom_jitter(aes(color = dev)) +
  # geom_point(aes(color=mean_rh98)) +
  geom_boxplot(fill="bisque",color="black",alpha=0.3) + 
  ggtitle("                                   GEDI Height 1km") +
  labs(x='GEDI Height (m)', y = 'USGS Cover (fraction)') +
  scale_color_gradient(low="blue", high="red") +
  # guides(color=FALSE) +
  theme_minimal()

dev.off()

# shapefile(deer.spdf, filename='GEDI_L2A_Mora_raw.shp', overwrite = TRUE)

subset_try = subset(try21,try21$mean_rh98 >= 0  & try21$mean_rh98 < 5  & try21$frac_2 >= 0.0  & try21$frac_2 < 0.10 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
a = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 0  & try21$mean_rh98 < 5  & try21$frac_2 >= 0.10  & try21$frac_2 < 0.20 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
a2 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 0  & try21$mean_rh98 < 5  & try21$frac_2 >= 0.20  & try21$frac_2 < 0.30 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                              
a3 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 0  & try21$mean_rh98 < 5  & try21$frac_2 >= 0.30  & try21$frac_2 < 0.40 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                              
a4 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 0  & try21$mean_rh98 < 5  & try21$frac_2 >= 0.40  & try21$frac_2 < 0.50 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                              
a5 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 0  & try21$mean_rh98 < 5  & try21$frac_2 >= 0.50  & try21$frac_2 < 0.60 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
a6 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 0  & try21$mean_rh98 < 5  & try21$frac_2 >= 0.60  & try21$frac_2 < 0.70 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                              
a7 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 0  & try21$mean_rh98 < 5  & try21$frac_2 >= 0.70  & try21$frac_2 < 0.80 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                              
a8 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 0  & try21$mean_rh98 < 5  & try21$frac_2 >= 0.80  & try21$frac_2 < 0.90 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                              
a9 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 0  & try21$mean_rh98 < 5  & try21$frac_2 >= 0.90  & try21$frac_2 < 0.990 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                              
a10 = mae(subset_try$q98 , subset_try$mean_rh98)





subset_try = subset(try21,try21$mean_rh98 >= 5  & try21$mean_rh98 < 10  & try21$frac_2 >= 0.0  & try21$frac_2 < 0.10 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                              
b = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 5  & try21$mean_rh98 < 10  & try21$frac_2 >= 0.10  & try21$frac_2 < 0.20 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                              
b2 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 5  & try21$mean_rh98 < 10  & try21$frac_2 >= 0.20  & try21$frac_2 < 0.30 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                              
b3 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 5  & try21$mean_rh98 < 10  & try21$frac_2 >= 0.30  & try21$frac_2 < 0.40 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
b4 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 5  & try21$mean_rh98 < 10  & try21$frac_2 >= 0.40  & try21$frac_2 < 0.50 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
b5 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 5  & try21$mean_rh98 < 10  & try21$frac_2 >= 0.50  & try21$frac_2 < 0.60 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
b6 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 5  & try21$mean_rh98 < 10  & try21$frac_2 >= 0.60  & try21$frac_2 < 0.70 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
b7 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 5  & try21$mean_rh98 < 10  & try21$frac_2 >= 0.70  & try21$frac_2 < 0.80 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
b8 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 5  & try21$mean_rh98 < 10  & try21$frac_2 >= 0.80  & try21$frac_2 < 0.90 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
b9 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 5  & try21$mean_rh98 < 10  & try21$frac_2 >= 0.90  & try21$frac_2 < 0.990 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                              
b10 = mae(subset_try$q98 , subset_try$mean_rh98)




subset_try = subset(try21,try21$mean_rh98 >= 10  & try21$mean_rh98 < 15  & try21$frac_2 >= 0.0  & try21$frac_2 < 0.10 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
c = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 10  & try21$mean_rh98 < 15  & try21$frac_2 >= 0.10  & try21$frac_2 < 0.20 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
c2 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 10  & try21$mean_rh98 < 15  & try21$frac_2 >= 0.20  & try21$frac_2 < 0.30 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
c3 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 10  & try21$mean_rh98 < 15  & try21$frac_2 >= 0.30  & try21$frac_2 < 0.40 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                              
c4 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 10  & try21$mean_rh98 < 15  & try21$frac_2 >= 0.40  & try21$frac_2 < 0.50 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                              
c5 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 10  & try21$mean_rh98 < 15  & try21$frac_2 >= 0.50  & try21$frac_2 < 0.60 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
c6 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 10  & try21$mean_rh98 < 15  & try21$frac_2 >= 0.60  & try21$frac_2 < 0.70 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
c7 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 10  & try21$mean_rh98 < 15  & try21$frac_2 >= 0.70  & try21$frac_2 < 0.80 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
c8 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 10  & try21$mean_rh98 < 15  & try21$frac_2 >= 0.80  & try21$frac_2 < 0.90 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
c9 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 10  & try21$mean_rh98 < 15  & try21$frac_2 >= 0.90  & try21$frac_2 < 0.990 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
c10 = mae(subset_try$q98 , subset_try$mean_rh98)







subset_try = subset(try21,try21$mean_rh98 >= 15  & try21$mean_rh98 < 20  & try21$frac_2 >= 0.0  & try21$frac_2 < 0.10 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                              
d = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 15  & try21$mean_rh98 < 20  & try21$frac_2 >= 0.10  & try21$frac_2 < 0.20 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                              
d2 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 15  & try21$mean_rh98 < 20  & try21$frac_2 >= 0.20  & try21$frac_2 < 0.30 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                              
d3 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 15  & try21$mean_rh98 < 20  & try21$frac_2 >= 0.30  & try21$frac_2 < 0.40 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
d4 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 15  & try21$mean_rh98 < 20  & try21$frac_2 >= 0.40  & try21$frac_2 < 0.50 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
d5 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 15  & try21$mean_rh98 < 20  & try21$frac_2 >= 0.50  & try21$frac_2 < 0.60 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
d6 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 15  & try21$mean_rh98 < 20  & try21$frac_2 >= 0.60  & try21$frac_2 < 0.70 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                              
d7 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 15  & try21$mean_rh98 < 20  & try21$frac_2 >= 0.70  & try21$frac_2 < 0.80 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
d8 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 15  & try21$mean_rh98 < 20  & try21$frac_2 >= 0.80  & try21$frac_2 < 0.90 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
d9 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 15  & try21$mean_rh98 < 20  & try21$frac_2 >= 0.90  & try21$frac_2 < 0.990 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
d10 = mae(subset_try$q98 , subset_try$mean_rh98)







subset_try = subset(try21,try21$mean_rh98 >= 20  & try21$mean_rh98 < 25  & try21$frac_2 >= 0.0  & try21$frac_2 < 0.10 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
e = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 20  & try21$mean_rh98 < 25  & try21$frac_2 >= 0.10  & try21$frac_2 < 0.20 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
e2 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 20  & try21$mean_rh98 < 25  & try21$frac_2 >= 0.20  & try21$frac_2 < 0.30 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
e3 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 20  & try21$mean_rh98 < 25  & try21$frac_2 >= 0.30  & try21$frac_2 < 0.40 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
e4 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 20  & try21$mean_rh98 < 25  & try21$frac_2 >= 0.40  & try21$frac_2 < 0.50 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
e5 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 20  & try21$mean_rh98 < 25  & try21$frac_2 >= 0.50  & try21$frac_2 < 0.60 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
e6 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 20  & try21$mean_rh98 < 25  & try21$frac_2 >= 0.60  & try21$frac_2 < 0.70 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
e7 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 20  & try21$mean_rh98 < 25  & try21$frac_2 >= 0.70  & try21$frac_2 < 0.80 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
e8 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 20  & try21$mean_rh98 < 25  & try21$frac_2 >= 0.80  & try21$frac_2 < 0.90 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
e9 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 20  & try21$mean_rh98 < 25  & try21$frac_2 >= 0.90  & try21$frac_2 < 0.990 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
e10 = mae(subset_try$q98 , subset_try$mean_rh98)







subset_try = subset(try21,try21$mean_rh98 >= 25  & try21$mean_rh98 < 30  & try21$frac_2 >= 0.0  & try21$frac_2 < 0.10 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
f = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 25  & try21$mean_rh98 < 30  & try21$frac_2 >= 0.10  & try21$frac_2 < 0.20 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
f2 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 25  & try21$mean_rh98 < 30  & try21$frac_2 >= 0.20  & try21$frac_2 < 0.30 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
f3 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 25  & try21$mean_rh98 < 30  & try21$frac_2 >= 0.30  & try21$frac_2 < 0.40 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
f4 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 25  & try21$mean_rh98 < 30  & try21$frac_2 >= 0.40  & try21$frac_2 < 0.50 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
f5 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 25  & try21$mean_rh98 < 30  & try21$frac_2 >= 0.50  & try21$frac_2 < 0.60 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
f6 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 25  & try21$mean_rh98 < 30  & try21$frac_2 >= 0.60  & try21$frac_2 < 0.70 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
f7 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 25  & try21$mean_rh98 < 30  & try21$frac_2 >= 0.70  & try21$frac_2 < 0.80 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
f8 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 25  & try21$mean_rh98 < 30  & try21$frac_2 >= 0.80  & try21$frac_2 < 0.90 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
f9 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 25  & try21$mean_rh98 < 30  & try21$frac_2 >= 0.90  & try21$frac_2 < 0.990 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
f10 = mae(subset_try$q98 , subset_try$mean_rh98)







subset_try = subset(try21,try21$mean_rh98 >= 30  & try21$mean_rh98 < 35  & try21$frac_2 >= 0.0  & try21$frac_2 < 0.10 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                            
g = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 30  & try21$mean_rh98 < 35  & try21$frac_2 >= 0.10  & try21$frac_2 < 0.20 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                            
g2 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 30  & try21$mean_rh98 < 35  & try21$frac_2 >= 0.20  & try21$frac_2 < 0.30 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                            
g3 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 30  & try21$mean_rh98 < 35  & try21$frac_2 >= 0.30  & try21$frac_2 < 0.40 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
g4 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 30  & try21$mean_rh98 < 35  & try21$frac_2 >= 0.40  & try21$frac_2 < 0.50 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
g5 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 30  & try21$mean_rh98 < 35  & try21$frac_2 >= 0.50  & try21$frac_2 < 0.60 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
g6 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 30  & try21$mean_rh98 < 35  & try21$frac_2 >= 0.60  & try21$frac_2 < 0.70 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
g7 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 30  & try21$mean_rh98 < 35  & try21$frac_2 >= 0.70  & try21$frac_2 < 0.80 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
g8 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 30  & try21$mean_rh98 < 35  & try21$frac_2 >= 0.80  & try21$frac_2 < 0.90 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
g9 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 30  & try21$mean_rh98 < 35  & try21$frac_2 >= 0.90  & try21$frac_2 < 0.990 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
g10 = mae(subset_try$q98 , subset_try$mean_rh98)







subset_try = subset(try21,try21$mean_rh98 >= 35  & try21$mean_rh98 < 40  & try21$frac_2 >= 0.0  & try21$frac_2 < 0.10 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
h = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 35  & try21$mean_rh98 < 40  & try21$frac_2 >= 0.10  & try21$frac_2 < 0.20 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
h2 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 35  & try21$mean_rh98 < 40  & try21$frac_2 >= 0.20  & try21$frac_2 < 0.30 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
h3 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 35  & try21$mean_rh98 < 40  & try21$frac_2 >= 0.30  & try21$frac_2 < 0.40 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
h4 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 35  & try21$mean_rh98 < 40  & try21$frac_2 >= 0.40  & try21$frac_2 < 0.50 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
h5 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 35  & try21$mean_rh98 < 40  & try21$frac_2 >= 0.50  & try21$frac_2 < 0.60 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
h6 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 35  & try21$mean_rh98 < 40  & try21$frac_2 >= 0.60  & try21$frac_2 < 0.70 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
h7 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 35  & try21$mean_rh98 < 40  & try21$frac_2 >= 0.70  & try21$frac_2 < 0.80 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
h8 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 35  & try21$mean_rh98 < 40  & try21$frac_2 >= 0.80  & try21$frac_2 < 0.90 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
h9 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 35  & try21$mean_rh98 < 40  & try21$frac_2 >= 0.90  & try21$frac_2 < 0.990 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
h10 = mae(subset_try$q98 , subset_try$mean_rh98)







subset_try = subset(try21,try21$mean_rh98 >= 40  & try21$mean_rh98 < 45  & try21$frac_2 >= 0.0  & try21$frac_2 < 0.10 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                            
i = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 40  & try21$mean_rh98 < 45  & try21$frac_2 >= 0.10  & try21$frac_2 < 0.20 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
i2 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 40  & try21$mean_rh98 < 45  & try21$frac_2 >= 0.20  & try21$frac_2 < 0.30 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                            
i3 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 40  & try21$mean_rh98 < 45  & try21$frac_2 >= 0.30  & try21$frac_2 < 0.40 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                            
i4 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 40  & try21$mean_rh98 < 45  & try21$frac_2 >= 0.40  & try21$frac_2 < 0.50 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                            
i5 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 40  & try21$mean_rh98 < 45  & try21$frac_2 >= 0.50  & try21$frac_2 < 0.60 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                            
i6 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 40  & try21$mean_rh98 < 45  & try21$frac_2 >= 0.60  & try21$frac_2 < 0.70 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                            
i7 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 40  & try21$mean_rh98 < 45  & try21$frac_2 >= 0.70  & try21$frac_2 < 0.80 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                            
i8 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 40  & try21$mean_rh98 < 45  & try21$frac_2 >= 0.80  & try21$frac_2 < 0.90 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                            
i9 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 40  & try21$mean_rh98 < 45  & try21$frac_2 >= 0.90  & try21$frac_2 < 0.990 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                            
i10 = mae(subset_try$q98 , subset_try$mean_rh98)









subset_try = subset(try21,try21$mean_rh98 >= 45  & try21$mean_rh98 < 65  & try21$frac_2 >= 0.0  & try21$frac_2 < 0.10 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                             
j = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 45  & try21$mean_rh98 < 65  & try21$frac_2 >= 0.10  & try21$frac_2 < 0.20 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                            
j2 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 45  & try21$mean_rh98 < 65  & try21$frac_2 >= 0.20  & try21$frac_2 < 0.30 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                            
j3 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 45  & try21$mean_rh98 < 65  & try21$frac_2 >= 0.30  & try21$frac_2 < 0.40 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                            
j4 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 45  & try21$mean_rh98 < 65  & try21$frac_2 >= 0.40  & try21$frac_2 < 0.50 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                           
j5 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 45  & try21$mean_rh98 < 65  & try21$frac_2 >= 0.50  & try21$frac_2 < 0.60 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                            
j6 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 45  & try21$mean_rh98 < 65  & try21$frac_2 >= 0.60  & try21$frac_2 < 0.70 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                            
j7 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 45  & try21$mean_rh98 < 65  & try21$frac_2 >= 0.70  & try21$frac_2 < 0.80 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                            
j8 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 45  & try21$mean_rh98 < 65  & try21$frac_2 >= 0.80  & try21$frac_2 < 0.90 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                            
j9 = mae(subset_try$q98 , subset_try$mean_rh98)

subset_try = subset(try21,try21$mean_rh98 >= 45  & try21$mean_rh98 < 65  & try21$frac_2 >= 0.90  & try21$frac_2 < 0.990 )
#sqrt(mean((subset_try$q98 - subset_try$mean_rh98)^2))                            
j10 = mae(subset_try$q98 , subset_try$mean_rh98)



e1000m = mae(try21$q98 , try21$mean_rh98)



error_data_frame <- data.frame(name=c("c0_10","c10_20","c20_30", "c30_40", "c40_50", "c50_60", "c60_70", "c70_80", "c80_90", "c90_100"), 
                               h0_5=c(a, a2, a3, a4, a5, a6, a7, a8, a9, a10),
                               h5_10=c(b, b2, b3, b4, b5, b6, b7, b8, b9, b10),
                               h10_15=c(c, c2, c3, c4, c5, c6, c7, c8, c9, c10),
                               h15_20=c(d, d2, d3, d4, d5, d6, d7, d8, d9, d10),
                               h20_25=c(e, e2, e3, e4, e5, e6, e7, e8, e9, e10), 
                               h25_30=c(f, f2, f3, f4, f5, f6, f7, f8, f9, f10),
                               h30_35=c(g, g2, g3, g4, g5, g6, g7, g8, g9, g10),
                               h35_40=c(h, h2, h3, h4, h5, h6, h7, h8, h9, h10),
                               h40_45=c(i, i2, i3, i4, i5, i6, i7, i8, i9, i10),
                               h45_60=c(j, j2, j3, j4, j5, j6, j7, j8, j9, j10)
)
error_data_frame



write.table(error_data_frame,file='E:/GEDI/A2_US/Grided/Final_Grids1000m/extract_grids1000m/All_sites_Grid_1000m_exct_error.csv',
            append=FALSE, sep= ",", row.names = FALSE,
            col.names=TRUE)







