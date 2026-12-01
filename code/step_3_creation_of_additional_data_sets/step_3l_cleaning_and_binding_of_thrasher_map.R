###################################################################################################################
################# STEP 3K: BINDING THRASHER 1923 MAP TO HEX DATA, AND BUILDING ANALYSIS READY   ###################
#################                        DATA SETS FOR ALL OUTCOMES, FOR THRASHER ROBUSTNESS    ###################
###################################################################################################################
library(sf)
library(rjson)

thrasher_italian=st_read("input_data/step_3_input_data/thrasher_1923_map/thrasher_1923_italian_areas.geojson") ##### DATA FROM THRASHER 1923
thrasher_map=read.csv("input_data/step_3_input_data/thrasher_1923_map/thrasher_1923_gang_symbols.csv") ##### DATA FROM THRASHER 1923
thrasher_map=st_as_sf(thrasher_map, coords = c("longitude", "latitude"), crs = 4326)


#mapping
load("intermediate_outputs/step_2_hexgrids/Chicago_hexgrid.rda")

thrasher_map=st_transform(thrasher_map, st_crs(Chicago_hexgrid))
thrasher_map=st_make_valid(thrasher_map)
Chicago_hexgrid=st_make_valid(Chicago_hexgrid)
Chicago_intersects=st_intersects(thrasher_map, Chicago_hexgrid)
Chicago_hexgrid$gang_presence_1923=ifelse(Chicago_hexgrid$hex_id %in% unique(unlist(Chicago_intersects)), 1, 0)
Chicago_intersects=st_intersects(thrasher_map[which(thrasher_map$in_italian_area==1),], Chicago_hexgrid)
Chicago_hexgrid$gang_presence_1923_italian_area=ifelse(Chicago_hexgrid$hex_id %in% unique(unlist(Chicago_intersects)), 1, 0)
Chicago_intersects=st_intersects(thrasher_map[which(thrasher_map$in_italian_area==0),], Chicago_hexgrid)
Chicago_hexgrid$gang_presence_1923_non_italian_area=ifelse(Chicago_hexgrid$hex_id %in% unique(unlist(Chicago_intersects)), 1, 0)
Chicago_hexgrid$gang_presence_1923_italian_and_non_italian=ifelse(Chicago_hexgrid$gang_presence_1923_italian_area==1 & Chicago_hexgrid$gang_presence_1923_non_italian_area==1, 1, 0)

thrasher_italian=st_transform(thrasher_italian, st_crs(Chicago_hexgrid))
thrasher_italian=st_make_valid(thrasher_italian)
Chicago_intersects=st_intersection(Chicago_hexgrid, thrasher_italian)
Chicago_intersects$area_intersected=as.numeric(st_area(Chicago_intersects))
Chicago_hexgrid$area=as.numeric(st_area(Chicago_hexgrid))
Chicago_hexgrid=st_drop_geometry(Chicago_hexgrid)
Chicago_intersects$hexgrid_area=as.numeric(Chicago_hexgrid[match(Chicago_intersects$hex_id, Chicago_hexgrid$hex_id), "area"])
Chicago_intersects=st_drop_geometry(Chicago_intersects)
Chicago_intersects$proportion_intersected=Chicago_intersects$area_intersected/Chicago_intersects$hexgrid_area
Chicago_intersects$above_half_in_italian_area=ifelse(Chicago_intersects$proportion_intersected>0.50,1,0)

Chicago_hexgrid$italian_neighborhood=ifelse(Chicago_hexgrid$hex_id %in% Chicago_intersects$hex_id, 1, 0)
Chicago_hexgrid$italian_neighborhood__more_than_50=ifelse(Chicago_hexgrid$hex_id %in% Chicago_intersects[which(Chicago_intersects$above_half_in_italian_area==1),"hex_id"], 1, 0)

load("analysis_data/combined_df.rda")
combined_df=combined_df[which(combined_df$city=="Chicago"),]
combined_df$gang_presence_1923=Chicago_intersects[match(combined_df$hex_id, Chicago_intersects$hex_id),"gang_presence_1923"]
combined_df$gang_presence_1923_italian_area=Chicago_intersects[match(combined_df$hex_id, Chicago_intersects$hex_id),"gang_presence_1923_italian_area"]
combined_df$gang_presence_1923_non_italian_area=Chicago_intersects[match(combined_df$hex_id, Chicago_intersects$hex_id),"gang_presence_1923_non_italian_area"]
combined_df$gang_presence_1923_italian_and_non_italian=Chicago_intersects[match(combined_df$hex_id, Chicago_intersects$hex_id),"gang_presence_1923_italian_and_non_italian"]
combined_df$thrasher_italian_neighborhood=Chicago_intersects[match(combined_df$hex_id, Chicago_intersects$hex_id),"italian_neighborhood"]
combined_df$thrasher_above_half_italian_neighborhood=Chicago_intersects[match(combined_df$hex_id, Chicago_intersects$hex_id),"above_half_in_italian_area"]
save(combined_df, file="analysis_data/combined_df_thrasher_add_on_Chicago.rda")

load("analysis_data/combined_df_redline.rda")
combined_df_redline=combined_df_redline[which(combined_df_redline$city=="Chicago"),]
combined_df_redline$gang_presence_1923=Chicago_intersects[match(combined_df_redline$hex_id, Chicago_intersects$hex_id),"gang_presence_1923"]
combined_df_redline$gang_presence_1923_italian_area=Chicago_intersects[match(combined_df_redline$hex_id, Chicago_intersects$hex_id),"gang_presence_1923_italian_area"]
combined_df_redline$gang_presence_1923_non_italian_area=Chicago_intersects[match(combined_df_redline$hex_id, Chicago_intersects$hex_id),"gang_presence_1923_non_italian_area"]
combined_df_redline$gang_presence_1923_italian_and_non_italian=Chicago_intersects[match(combined_df_redline$hex_id, Chicago_intersects$hex_id),"gang_presence_1923_italian_and_non_italian"]
combined_df_redline$thrasher_italian_neighborhood=Chicago_intersects[match(combined_df_redline$hex_id, Chicago_intersects$hex_id),"italian_neighborhood"]
combined_df_redline$thrasher_above_half_italian_neighborhood=Chicago_intersects[match(combined_df_redline$hex_id, Chicago_intersects$hex_id),"above_half_in_italian_area"]
save(combined_df_redline, file="analysis_data/combined_df_redline_thrasher_add_on_Chicago.rda")

load("analysis_data/combined_df_opportunity_insights.rda")
combined_df_oi=combined_df_oi[which(combined_df_oi$city=="Chicago"),]
combined_df_oi$gang_presence_1923=Chicago_intersects[match(combined_df_oi$hex_id, Chicago_intersects$hex_id),"gang_presence_1923"]
combined_df_oi$gang_presence_1923_italian_area=Chicago_intersects[match(combined_df_oi$hex_id, Chicago_intersects$hex_id),"gang_presence_1923_italian_area"]
combined_df_oi$gang_presence_1923_non_italian_area=Chicago_intersects[match(combined_df_oi$hex_id, Chicago_intersects$hex_id),"gang_presence_1923_non_italian_area"]
combined_df_oi$gang_presence_1923_italian_and_non_italian=Chicago_intersects[match(combined_df_oi$hex_id, Chicago_intersects$hex_id),"gang_presence_1923_italian_and_non_italian"]
combined_df_oi$thrasher_italian_neighborhood=Chicago_intersects[match(combined_df_oi$hex_id, Chicago_intersects$hex_id),"italian_neighborhood"]
combined_df_oi$thrasher_above_half_italian_neighborhood=Chicago_intersects[match(combined_df_oi$hex_id, Chicago_intersects$hex_id),"above_half_in_italian_area"]
save(combined_df_oi, file="analysis_data/combined_df_opportunity_insights_thrasher_add_on_Chicago.rda")

load("analysis_data/clean_geocoded_chicago_murders_with_neighbors.rda")
mat$gang_presence_1923=Chicago_intersects[match(mat$hex_id, Chicago_intersects$hex_id),"gang_presence_1923"]
mat$gang_presence_1923_italian_area=Chicago_intersects[match(mat$hex_id, Chicago_intersects$hex_id),"gang_presence_1923_italian_area"]
mat$gang_presence_1923_non_italian_area=Chicago_intersects[match(mat$hex_id, Chicago_intersects$hex_id),"gang_presence_1923_non_italian_area"]
mat$gang_presence_1923_italian_and_non_italian=Chicago_intersects[match(mat$hex_id, Chicago_intersects$hex_id),"gang_presence_1923_italian_and_non_italian"]
mat$thrasher_italian_neighborhood=Chicago_intersects[match(mat$hex_id, Chicago_intersects$hex_id),"italian_neighborhood"]
mat$thrasher_above_half_italian_neighborhood=Chicago_intersects[match(mat$hex_id, Chicago_intersects$hex_id),"above_half_in_italian_area"]
save(mat, file="analysis_data/chicago_homicide_data_with_thrasher_add_on.rda")
