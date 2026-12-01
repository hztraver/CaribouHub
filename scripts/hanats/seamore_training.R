library(terra); library(dplyr)

## names of sites to process
site_names = c("amsummit2026", "brownscreek2025", "topoftheworld2025", "sixtymile2025", "butler2025", "twelvemile2025")
## clip off the surrounding NA values and weird edges 
valid_poly = vect("D:/MS1/data/seamore_training_fortymile/_valid_area/valid_area.shp")

## Make these the six consistent global classes across all sites
classes = data.frame(id = 1:6, cover = c("bare ground","lichen", "low veg", "shadow", "tall shrub", "forest"))


## Make consistent classes and factor levels between rasters
## add a forest class using the NA values within the valid_poly area

for(site_name in site_names){
  
  print(site_name)
  
  valid_site_area = terra::subset(valid_poly, valid_poly$Name == site_name)
  r_path = paste0("D:/MS1/data/seamore_training_fortymile/_unprocessed/", site_name, "_classified.tif")
  out_path = paste0("D:/MS1/data/seamore_training_fortymile/_processed/", site_name, "_reclass.tif")
  
  r = rast(r_path) 
  
  ## figure out how many unique classes at the site
  n_cats = minmax(r)
  n_cats = n_cats[2,1]
  
  ## if classes = 4, (1 = "lichen", 2 = "low veg", 3 = "shadow", 4 = "tall shrub")
  ## bare ground is missing so need to add 1 to each class integer first to align with global classes (i.e. 2 = lichen, 3 = low veg, etc...)
  if(n_cats == 4){
    
    r = r + 1
    
    ## assign the NA treed pixels a value of 6
    r[is.na(r)] <- 6
    ## now the values number 1-6 and hopefully align with the global classes
    ## reassign the levels 
    levels(r) <- classes
    
    ## if there are 5 classes we are not missing any and only need to add a value for forest = 6
  } else if(n_cats == 5){
    
    r[is.na(r)] <- 6
    levels(r) <- classes
  
    ## so apparently for twelvemile there is also water = 6, but just combine that class with shadow = 4
  } else {
    
    r[r == 6] <- 4
    r[is.na(r)] <- 6
    levels(r) <- classes
  }
  
  ## now crop the outside edges so we get rid of the NA pixels around the edges that are not reclassed as forest
  ## only actual treed pixels = 6 remain in the survey
  r = crop(r, valid_site_area, mask = T)
  writeRaster(r, filename = out_path, overwrite = T)
}

## upscale to 30 m for each class

for(site_name in site_names){
  
  print(site_name)
  r_path = paste0("D:/MS1/data/seamore_training_fortymile/_processed/", site_name, "_reclass.tif")
  
  ## get all the cover types
  r = rast(r_path)
  values = levels(r)[[1]]$cover
  
  ## scale to aggregate raster to 30 m 
  scale_factor = as.integer(30 / res(r)[1])
  
  r_all_pfts = rast()
  
  ## loop through each cover type 
  for(value in values){
    
    ## first classify raster as 1, 0 if the pixel is the desired cover type or anything else
    r_class = terra::ifel(r == value, 1, 0)
    
    ## get the proportion of the 30m pixel containing each class 
    r_30m = aggregate(r_class, fact = scale_factor, fun = "mean")
    names(r_30m) <- value
    
    ## stack with all the individual cover type layers
    r_all_pfts = c(r_all_pfts, r_30m)
  }
  
  out_name = paste0("D:/MS1/data/seamore_training_fortymile/30m_layers/",  site_name, "_30m.tif")
  writeRaster(r_all_pfts, filename = out_name, overwrite = T)
}

rast("D:/MS1/data/seamore_training_fortymile/30m_layers/twelvemile2025_30m.tif")
plot(rast("D:/MS1/data/seamore_training_fortymile/30m_layers/twelvemile2025_30m.tif"))
