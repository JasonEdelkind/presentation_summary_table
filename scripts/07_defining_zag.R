library(ggmap)
library(ggplot2)
library(lme4)
library(lmerTest)
library(lme4)
library(lubridate)

df<-read.csv("./data/telem.total.csv")
removal<-read.csv(".\\data\\removal.scout.csv")


df$month.day<-as.Date(df$Date, format="%Y-%m-%d")
df$month.day<-format(df$month.day,format="%m-%d")
df$month.day<-as.Date(df$month.day, format="%m-%d")

# remove observations outside of the breeding season (october 15 to april 15)
df<-df %>% dplyr::filter(df$month.day<=as.Date("2025-04-15",format="%Y-%m-%d") | df$month.day >=as.Date("2025-10-15",format="%Y-%m-%d")) #filtering to select points within the core removal area

#giving translocated individuals a new id and name
df$Snake_ID<-ifelse(df$Location=="T",paste(df$Snake_ID,"-T",sep=""),df$Snake_ID)
df$Snake_Name<-ifelse(df$Location=="T",paste(df$Snake_Name,"-T",sep=""),df$Snake_Name)

#fix or remove rows that are missing ids
df<-df %>% dplyr::filter(!(is.na(df$Snake_ID) & df$Snake_Sex=="Female"))
df<-df %>% dplyr::filter(!(is.na(df$Snake_ID) & df$Time== 1412))
df$Snake_Name<-ifelse(is.na(df$Snake_ID) & df$Time == 1200, "Mikey",df$Snake_Name)
df$Snake_ID<-ifelse(is.na(df$Snake_ID) & df$Time == 1200, "PYBI_73",df$Snake_ID)
df<-df %>% dplyr::filter(!(is.na(df$Snake_ID) & df$Time==1520))
df$Snake_Name<-ifelse(is.na(df$Snake_ID) & df$Time == 1328, "Nice",df$Snake_Name)
df$Snake_ID<-ifelse(is.na(df$Snake_ID) & df$Time == 1328, "PYBI_69",df$Snake_ID)

#remove rogue 1, rogue 2, and caesar
#df<-df %>% dplyr::filter(df$Snake_Name !="Rogue 1" & df$Snake_Name != "Rogue 2" & df$Snake_Name != "Caesar")

#filter removals to just scout method and females
removal<-removal %>% dplyr::filter(Method=="Scout" & Entity == "COSWFL") %>% dplyr::filter(Sex=="Female")

#fix missing year value
df$Date<-as.Date(df$Date, format = "%Y-%m-%d")
removal$Date<-as.Date(removal$Date, format = "%Y-%m-%d")
df$Year<-year(df$Date)

#fixing blank scout names in removal database
removal$Sentinel<-ifelse(removal$Additional_ID == "PYBI-114", "KJ", removal$Sentinel)
removal$Sentinel<-ifelse(removal$ID == "BP01-06MAR24", "Vlad", removal$Sentinel)
removal$Sentinel<-ifelse(removal$ID == "BP02-06MAR24", "Vlad", removal$Sentinel)
removal$ID<-ifelse(removal$ID == "BP01- 08MAR24", "BP01-08MAR24", removal$ID)
removal$Sentinel<-ifelse(removal$ID == "BP01-08MAR24", "Eddie", removal$Sentinel)
removal$Sentinel<-ifelse(removal$ID == "BP01-11MAR24", "Abe", removal$Sentinel)
removal$Sentinel<-ifelse(removal$ID == "BP01-12MAR24", "Ronin", removal$Sentinel)
removal$Sentinel<-ifelse(removal$ID == "BP01-02JAN25", "Pacino", removal$Sentinel)
removal$Sentinel<-ifelse(removal$Sentinel == "Bobby Rubino", "Bobby Jo", removal$Sentinel)
removal$Sentinel<-ifelse(removal$Sentinel == "Joey", "Bobby Jo", removal$Sentinel)
removal$Sentinel<-ifelse(removal$Sentinel == "Harriett", "Harriet", removal$Sentinel)
removal$Sentinel<-ifelse(removal$Sentinel == "Darryl McLovin", "McLovin", removal$Sentinel)
removal$Sentinel<-ifelse(removal$Sentinel == "Timmy", "Timmy T", removal$Sentinel)
removal$Sentinel<-ifelse(removal$Sentinel == "Cash", "Ca$h", removal$Sentinel)
removal$Sentinel<-ifelse(removal$Sentinel == "Jaegar", "Jaeger", removal$Sentinel)
removal$Sentinel<-ifelse(removal$Sentinel == "Dos Equis", "XX", removal$Sentinel)

#add custom ID-Year identification tag to telemetry and removal databases
names.ids<-df %>% dplyr::select(4,5) %>% unique()

#change column name to sentinel
colnames(names.ids)[2] <- 'Sentinel'

#merge removal df with id-year identification data
removal<-merge(removal, names.ids, by=intersect(names(removal), names(names.ids)), all.x=TRUE)

#remove unnecessary columns from dataframes
removal<-removal %>% dplyr::select(-2)
df<-df %>% dplyr::select(-1)

#fixing removal rows with incorrect years
removal$Year<-ifelse(removal$ID == "BP01-19JAN24" | removal$ID == "BP03-21FEB24",2024,removal$Year)

#add a season column for both the telemetry and removal dataframes
#define a function to identify the breeding season
season<-function(x){ifelse(
  x[['Date']] >= ymd(paste0(x[['Year']],"-01-01")) & 
    x[['Date']] <= ymd(paste0(x[['Year']],"-10-14")),
  paste(as.numeric(x[['Year']])-1,"-",x[['Year']],sep=""), 
  paste(x[['Year']],"-",as.numeric(x[['Year']])+1,sep=""))
}

#apply the function
df$season<-apply(df, 1, season)
removal$season<-apply(removal, 1, season)

# df$season<-NA
# df$season<-ifelse(df$Date>=as.Date("2012-10-15",format="%Y-%m-%d") & df$Date<=as.Date("2013-10-14",format="%Y-%m-%d"),"2012-2013",df$season)
# df$season<-ifelse(df$Date>=as.Date("2013-10-15",format="%Y-%m-%d") & df$Date<=as.Date("2014-10-14",format="%Y-%m-%d"),"2013-2014",df$season)
# df$season<-ifelse(df$Date>=as.Date("2014-10-15",format="%Y-%m-%d") & df$Date<=as.Date("2015-10-14",format="%Y-%m-%d"),"2014-2015",df$season)
# df$season<-ifelse(df$Date>=as.Date("2015-10-15",format="%Y-%m-%d") & df$Date<=as.Date("2016-10-14",format="%Y-%m-%d"),"2015-2016",df$season)
# df$season<-ifelse(df$Date>=as.Date("2016-10-15",format="%Y-%m-%d") & df$Date<=as.Date("2017-10-14",format="%Y-%m-%d"),"2016-2017",df$season)
# df$season<-ifelse(df$Date>=as.Date("2017-10-15",format="%Y-%m-%d") & df$Date<=as.Date("2018-10-14",format="%Y-%m-%d"),"2017-2018",df$season)
# df$season<-ifelse(df$Date>=as.Date("2018-10-15",format="%Y-%m-%d") & df$Date<=as.Date("2019-10-14",format="%Y-%m-%d"),"2018-2019",df$season)
# df$season<-ifelse(df$Date>=as.Date("2019-10-15",format="%Y-%m-%d") & df$Date<=as.Date("2020-10-14",format="%Y-%m-%d"),"2019-2020",df$season)
# df$season<-ifelse(df$Date>=as.Date("2020-10-15",format="%Y-%m-%d") & df$Date<=as.Date("2021-10-14",format="%Y-%m-%d"),"2020-2021",df$season)
# df$season<-ifelse(df$Date>=as.Date("2021-10-15",format="%Y-%m-%d") & df$Date<=as.Date("2022-10-14",format="%Y-%m-%d"),"2021-2022",df$season)
# df$season<-ifelse(df$Date>=as.Date("2022-10-15",format="%Y-%m-%d") & df$Date<=as.Date("2023-10-14",format="%Y-%m-%d"),"2022-2023",df$season)
# df$season<-ifelse(df$Date>=as.Date("2023-10-15",format="%Y-%m-%d") & df$Date<=as.Date("2024-10-14",format="%Y-%m-%d"),"2023-2024",df$season)
# df$season<-ifelse(df$Date>=as.Date("2024-10-15",format="%Y-%m-%d") & df$Date<=as.Date("2025-10-14",format="%Y-%m-%d"),"2024-2025",df$season)
# 
# removal$season<-NA
# removal$season<-ifelse(removal$Date>=as.Date("2012-10-15",format="%Y-%m-%d") & removal$Date<=as.Date("2013-10-14",format="%Y-%m-%d"),"2012-2013",removal$season)
# removal$season<-ifelse(removal$Date>=as.Date("2013-10-15",format="%Y-%m-%d") & removal$Date<=as.Date("2014-10-14",format="%Y-%m-%d"),"2013-2014",removal$season)
# removal$season<-ifelse(removal$Date>=as.Date("2014-10-15",format="%Y-%m-%d") & removal$Date<=as.Date("2015-10-14",format="%Y-%m-%d"),"2014-2015",removal$season)
# removal$season<-ifelse(removal$Date>=as.Date("2015-10-15",format="%Y-%m-%d") & removal$Date<=as.Date("2016-10-14",format="%Y-%m-%d"),"2015-2016",removal$season)
# removal$season<-ifelse(removal$Date>=as.Date("2016-10-15",format="%Y-%m-%d") & removal$Date<=as.Date("2017-10-14",format="%Y-%m-%d"),"2016-2017",removal$season)
# removal$season<-ifelse(removal$Date>=as.Date("2017-10-15",format="%Y-%m-%d") & removal$Date<=as.Date("2018-10-14",format="%Y-%m-%d"),"2017-2018",removal$season)
# removal$season<-ifelse(removal$Date>=as.Date("2018-10-15",format="%Y-%m-%d") & removal$Date<=as.Date("2019-10-14",format="%Y-%m-%d"),"2018-2019",removal$season)
# removal$season<-ifelse(removal$Date>=as.Date("2019-10-15",format="%Y-%m-%d") & removal$Date<=as.Date("2020-10-14",format="%Y-%m-%d"),"2019-2020",removal$season)
# removal$season<-ifelse(removal$Date>=as.Date("2020-10-15",format="%Y-%m-%d") & removal$Date<=as.Date("2021-10-14",format="%Y-%m-%d"),"2020-2021",removal$season)
# removal$season<-ifelse(removal$Date>=as.Date("2021-10-15",format="%Y-%m-%d") & removal$Date<=as.Date("2022-10-14",format="%Y-%m-%d"),"2021-2022",removal$season)
# removal$season<-ifelse(removal$Date>=as.Date("2022-10-15",format="%Y-%m-%d") & removal$Date<=as.Date("2023-10-14",format="%Y-%m-%d"),"2022-2023",removal$season)
# removal$season<-ifelse(removal$Date>=as.Date("2023-10-15",format="%Y-%m-%d") & removal$Date<=as.Date("2024-10-14",format="%Y-%m-%d"),"2023-2024",removal$season)
# removal$season<-ifelse(removal$Date>=as.Date("2024-10-15",format="%Y-%m-%d") & removal$Date<=as.Date("2025-10-14",format="%Y-%m-%d"),"2024-2025",removal$season)

#isolate unique id-years and calculate minimum distance traveled for that season
df<-df %>% dplyr::mutate(id_season = paste(df$Snake_ID, "_",df$season, sep=""))
removal<-removal %>% dplyr::mutate(id_season = paste(removal$Snake_ID, "_",removal$season,sep=""))
id.season<-unique(df$id_season)

#create a summary table of sample size
df.summ<-df %>% dplyr::group_by(id_season) %>% dplyr::summarise(n=dplyr::n())

#remove duplicate record
df<-df %>% dplyr::filter(!(df$id_season=="PYBI_96_2023-2024" & df$Date == as.Date("2024-01-26", format = "%Y-%m-%d")))
df<-df %>% dplyr::filter(!(df$id_season=="PYBI_98_2024-2025" & df$UTM_N == 1))
df<-df %>% dplyr::filter(!(df$id_season=="PYBI_23_2015-2016" & df$Date == as.Date("2016-03-11", format = "%Y-%m-%d")))

#fix incorrect dates
df$Date<-dplyr::if_else(df$id_season=="PYBI_89_2023-2024" & df$Date == as.Date("2024-01-25",format = "%Y-%m-%d"), as.Date("2024-02-22",format = "%Y-%m-%d"),df$Date)
df$Date<-dplyr::if_else(df$id_season=="PYBI_89_2023-2024" & df$Date == as.Date("2024-02-23",format = "%Y-%m-%d"), as.Date("2024-02-22",format = "%Y-%m-%d"),df$Date)

#fix duplicate time
df$Time<-dplyr::if_else(df$id_season=="PYBI_89_2023-2024" & df$Date == as.Date("2024-02-22",format = "%Y-%m-%d") & df$Location == "R",1600,df$Time)

#Adding leading zero to time values that are not 4 digits
df$Time<-as.integer(df$Time)
df<-df %>% 
  dplyr::mutate(Time=sprintf("%04d", df$Time))

#reformat date column
df$Date<-as.Date(df$Date, format = "%Y-%m-%d") #%b=  abbreviated month, %d=days as a number, %y= 2 digit year

#recreate timestamp column to reflect corrected dates
df$timestamp<-paste(df$Date,df$Time) %>% ymd_hm() 

#########################CALCULATE SPEED AND ANGLES###############################################################
library(adehabitatLT)

df.traj<- df %>% dplyr::select(c("Snake_ID","UTM_E","UTM_N","timestamp"))
colnames(df.traj)<-c("id","x","y","timestamp")
df.traj$timestamp <- as.POSIXct(df.traj$timestamp, format="%Y-%m-%d %H:%M:%S")

ids<-unique(df$Snake_ID)

dfs<-list()
for(i in 1:length(ids)){
  df.ind<-df.traj %>% dplyr::filter(df.traj$id == ids[i]) #first filter to isolate a single individual in a single season
  ltraj <- as.ltraj(xy = df.ind[, c("x", "y")], #create ltraj object
                    date = df.ind$timestamp,
                    id = df.ind$id,
                    typeII = TRUE)
  #ltraj_reg <- redisltraj(ltraj, u = 86400, type = "time") # Regularize to daily intervals (86400 seconds)
  traj_reg_df <- ld(ltraj)# convert to df
  traj_reg_df$step_length <- traj_reg_df$dist # Step length in meters (distance between fixes)
  traj_reg_df$turn_angle <- traj_reg_df$rel.angle # Turning angle in radians (change in direction between successive steps)
  traj_reg_df$turn_angle_deg <- traj_reg_df$turn_angle * (180 / pi)#  convert angle to degrees
  traj_reg_df$speed_mps <- traj_reg_df$step_length / traj_reg_df$dt # Speed (meters/second)
  traj_reg_df<-traj_reg_df %>% dplyr::mutate(speed_mph = speed_mps*2.23693629) #calculate speed in mph
  dfs[[i]]<-traj_reg_df
}

names(dfs)<-ids

#combine all dataframes into a single dataframe
traj_final<-dplyr::bind_rows(dfs, .id = "id")

#isolate relevant columns
traj_final<-traj_final %>% dplyr::select(c(1,2,3,6,7,10,11,14,16,18))

#arrange by id and date
traj_final<-traj_final %>% dplyr::arrange(id,date)

#create column for absolute value of turning angle
traj_final<-traj_final %>% dplyr::mutate(abs.angle = abs(turn_angle_deg))

####################################INCORPORATE FEMALE REMOVAL DATA################################################# 

library(lubridate)
library(geosphere)
library(sf)
library(dplyr)
library(ggplot2)


#set API
ggmap::register_google(key = "AIzaSyBeZDy6_OZBaN3ewQZxDmKgh8Xcq519IKQ")

#create basemap
base<-get_map(c(left=min(df$Long),bottom=min(df$Lat),right=max(df$Long),top=max(df$Lat)), source="google",maptype="satellite",zoom=11)
base<-ggmap(base)
base

#creating a copy of df to turn into an spdf dataframe
spdf.removals<-removal
spdf.telem<-df


coordinates(spdf.removals) <- ~Easting+Northing
proj4string(spdf.removals) <- CRS("+proj=utm +zone=17 +datum=WGS84")
spdf.removals <- st_as_sf(spdf.removals,coords = 40:41)
spdf.removals <- spdf.removals %>% 
  st_transform(crs = 4326)

coordinates(spdf.telem) <- ~UTM_E+UTM_N
proj4string(spdf.telem) <- CRS("+proj=utm +zone=17 +datum=WGS84")
spdf.telem <- st_as_sf(spdf.telem,coords = 40:41)
spdf.telem <- spdf.telem %>% 
  st_transform(crs = 4326)


# #plot data
# base+
#   #geom_sf(data = kml_boundary, aes(fill = Name),inherit.aes=FALSE,show.legend = FALSE)+
#   geom_sf(data = spdf.telem, aes(color=Snake_ID), show.legend = FALSE, size=2,  inherit.aes = FALSE)+
#   geom_sf(data = spdf.removals, aes(color="red"),color="red", show.legend = FALSE, size=2,  inherit.aes = FALSE)
#   
#reconvert to utms
spdf.telem <- spdf.telem %>% 
  st_transform(crs = 26917)
spdf.removals <- spdf.removals %>% 
  st_transform(crs = 26917)

# Convert timestamps to POSIXct
spdf.telem$timestamp <- as.POSIXct(spdf.telem$timestamp)
spdf.removals$timestamp <- as.POSIXct(spdf.removals$timestamp)


# Create the time window for each removal
spdf.removals <- spdf.removals %>%
  dplyr::mutate(start_time = timestamp - months(1),
         end_time   = timestamp + weeks(2))

#################################step 2########################################################
library(purrr)

# Define max distance in meters
max_dist <- 100

# For each removal point, filter tracking points that meet both conditions
results <- map_dfr(1:nrow(spdf.removals), function(i) {
  rem_pt <- spdf.removals[i, ]
  
  # Filter tracking points within the time window
  temp_tracking <- spdf.telem %>%
    filter(timestamp >= rem_pt$start_time & timestamp <= rem_pt$end_time)
  
  # Compute distances
  dists <- st_distance(temp_tracking, rem_pt)
  
  # Filter by distance
  temp_tracking[as.numeric(dists) <= max_dist, ] %>%
    dplyr::mutate(removal_id = rem_pt$ID)
})


#recreate id-season column
colnames(traj_final)[3]<-"timestamp" #rename timestamp column
traj_final$Year<-year(traj_final$timestamp) #recreate year column
traj_final$Date <- date(traj_final$timestamp) #recreate date column
season<-function(x){ifelse(         #recreate season column
  x[['Date']] >= ymd(paste0(x[['Year']],"-01-01")) & 
    x[['Date']] <= ymd(paste0(x[['Year']],"-10-14")),
  paste(as.numeric(x[['Year']])-1,"-",x[['Year']],sep=""), 
  paste(x[['Year']],"-",as.numeric(x[['Year']])+1,sep=""))
}
traj_final$season<-apply(traj_final, 1, season)#apply the function
traj_final<-traj_final %>% dplyr::mutate(id_season = paste(traj_final$id, "_",traj_final$season, sep="")) #recreate id_season identifier

#create a common identifier for the two dfs
traj_final<-traj_final %>% dplyr::mutate(identifier=paste(id_season,"-",Date,sep=""))
results<-results %>% dplyr::mutate(identifier=paste(id_season,"-",Date,sep=""))
traj_final<-traj_final %>% dplyr::select(!(c("id_season","Date")))
results<-results %>% dplyr::select(!(c("id_season","Date")))



traj_final$associate<-dplyr::if_else(traj_final$identifier %in% results$identifier,1,0)
traj_final$associate<-as.factor(traj_final$associate)

assoc<-traj_final %>% dplyr::filter(associate == 1)

ggplot(data=traj_final)+
  #geom_point(aes(y=speed_mph,x=abs.angle))+
  geom_point(data = assoc,aes(y=speed_mph,x=abs.angle),color="red")+
  geom_hline(yintercept = 3*sd(assoc$speed_mph,na.rm=T),color="green")+ #3 std dev
  geom_hline(yintercept = (0.0020104122 + (1.5* IQR(assoc$speed_mph,na.rm=T))),color="blue") #Q3+1.5 IQR


#isolate outlier speed points outside of Q3+1.5IQR to identify potential zag angle 
zags<-assoc %>% dplyr::filter(speed_mph >= (0.0020104122 + (1.5* IQR(assoc$speed_mph,na.rm=T))))


ggplot(data=zags)+
  geom_point(aes(y=speed_mph,x=abs.angle),color="red")+
  geom_vline(xintercept = (158.51025 + (1.5* IQR(zags$abs.angle,na.rm=T))),color="blue")+ #Q3+1.5 IQR
geom_vline(xintercept = (85.12787  - (1.5* IQR(zags$abs.angle,na.rm=T))),color="blue") #Q1-1.5 IQR



#isolate observations with angles >= 50
zags.angle<-assoc %>% dplyr::filter(abs.angle >= 50)


ggplot(data=zags.angle)+
  geom_point(aes(y=speed_mph,x=abs.angle),color="red")



################Plots of potential zags#################################################################

#isolating the removal point
results.speed<-results %>% dplyr::filter(results$identifier %in% zags$identifier)
removal.name<-results.speed[43,]
removal.sub<-removal %>% dplyr::filter(ID==removal.name$removal_id)

#creating an identifier column in the telemetry dataframe
df<-df %>% dplyr::mutate(identifier=paste(id_season,"-",Date,sep=""))

#isolating the telemetry point and its 2 previous points
df <- df %>%
  arrange(id_season, timestamp) %>%
  group_by(id_season) %>%
  mutate(row_num = row_number()) %>%
  ungroup()

# Get row numbers of matches
match_rows <- df %>%
  filter(identifier %in% removal.name$identifier)# %>%
  row_num<-match_rows %>% pull(row_num)
  ID<-match_rows %>% pull(id_season)

# Get the row numbers for the matched rows and the previous two
rows_to_keep <- unique(c(row_num, row_num - 1, row_num - 2, row_num - 3,row_num - 4))

# Filter the dataframe to keep only those rows, and ensure valid row numbers
telem.points <- df %>%
  dplyr::filter(id_season == ID) %>% 
  dplyr::filter(row_num %in% rows_to_keep)








# telem.points <- df %>%
#   group_by(id_season) %>%
#   arrange(id_season, timestamp) %>%  # replace 'timestamp' with your time column
#   dplyr::mutate(match = identifier %in% removal.name$identifier,
#          match_prev = lead(match, default = FALSE)) %>%
#   filter(match | match_prev) %>%
#   ungroup()
#telem.points<-df %>% dplyr::group_by(id_season) %>% dplyr::filter(identifier==removal.name$identifier)


#create basemap
base<-get_map(c(left=min(telem.points$Long),bottom=min(telem.points$Lat),right=max(telem.points$Long),top=max(telem.points$Lat)), source="google",maptype="satellite",zoom=16)
base<-ggmap(base)
base

base+
  #geom_point(data=removal.sub,aes(x=Long,y=Lat),color="pink")+
  geom_line(data=telem.points,aes(x=Long,y=Lat),color="cyan")







#########################################################################################################

points<-df %>% dplyr::filter(id_season == ID)

#create basemap
base<-get_map(c(left=min(points$Long),bottom=min(points$Lat),right=max(points$Long),top=max(points$Lat)), source="google",maptype="satellite",zoom=13)
base<-ggmap(base)
base

base+
  geom_line(data=points,aes(x=Long,y=Lat),color="cyan",linewidth=1)+
  geom_point(data=removal.sub,aes(x=Long,y=Lat),color="pink",size=3)
  

traj_final<-traj_final %>% dplyr::mutate(id_season = paste(traj_final$id, "_",traj_final$season, sep=""))
speeds<-traj_final %>% dplyr::filter(id_season == ID)
  
spdf.speeds<-speeds

#converting point data to spatial points dataframe
coordinates(spdf.speeds) <- ~x+y
proj4string(spdf.speeds) <- CRS("+proj=utm +zone=17 +datum=WGS84")
spdf.speeds <- st_as_sf(spdf.speeds,coords = 40:41)
spdf.speeds <- spdf.speeds %>% 
  st_transform(crs = 4326)  

spdf.speeds<-spdf.speeds %>% cbind(spdf.speeds, st_coordinates(spdf.speeds))

spdf.speeds<-as.data.frame(spdf.speeds)


colnames(spdf.speeds)[29]<-"Long"
colnames(spdf.speeds)[30]<-"Lat"


df<-df %>% dplyr::mutate(identifier=paste(id_season,"-",Date,sep=""))
zag.point<-df %>% dplyr::filter(identifier == removal.name$identifier)

base+
  geom_line(data=spdf.speeds,aes(x=Long,y=Lat,color=speed_mph),linewidth=2)+
  geom_point(data=zag.point,aes(x=Long,y=Lat),color="yellow",size=3)+
  geom_point(data=removal.sub,aes(x=Long,y=Lat),color="pink",size=3)
  
  

##########################converting speed and turn angle points to long lat####################################
spdf.traj<-traj_final

#converting point data to spatial points dataframe
coordinates(spdf.traj) <- ~x+y
proj4string(spdf.traj) <- CRS("+proj=utm +zone=17 +datum=WGS84")
spdf.traj <- st_as_sf(spdf.traj,coords = 40:41)
spdf.traj <- spdf.traj %>% 
  st_transform(crs = 4326)  

spdf.traj<-spdf.traj %>% cbind(spdf.traj, st_coordinates(spdf.traj))

spdf.traj<-as.data.frame(spdf.traj)


colnames(spdf.traj)[29]<-"Long"
colnames(spdf.traj)[30]<-"Lat"
###############################################################################################
#looping plots







results.speed<-results.speed %>% dplyr::mutate(id_season = paste(results.speed$Snake_ID, "_",results.speed$season, sep=""))
results.speed<-results.speed %>% dplyr::filter(!(identifier == "PYBI_19_2016-2017-2016-12-28"))
results.speed<-results.speed %>% dplyr::filter(!(identifier == "PYBI_21_2018-2019-2019-02-22"))
results.speed<-results.speed %>% dplyr::filter(!(identifier == "PYBI_83_2020-2021-2021-02-18"))



title<-paste(results.speed$id_season,"-",results.speed$removal_id,sep="")



for(i in 1:nrow(results.speed)){
#isolating the removal point
removal.name<-results.speed[i,]
removal.sub<-removal %>% dplyr::filter(ID==removal.name$removal_id)
ID<-removal.name %>% pull(id_season)

#isolating the telemetry point and its 2 previous points
# df <- df %>%
#   arrange(id_season, timestamp) %>%
#   group_by(id_season) %>%
#   mutate(row_num = row_number()) %>%
#   ungroup()

# Get row numbers of matches
# match_rows <- df %>%
#   filter(identifier %in% removal.name$identifier)# %>%
# row_num<-match_rows %>% pull(row_num)

points<-df %>% dplyr::filter(id_season == ID)

#create basemap
diff.x<-max(points$Long)-min(points$Long)
diff.y<-max(points$Lat)-min(points$Lat)
margin<-max(diff.x,diff.y)/2

base<-get_map(c(left=mean(points$Long)-margin,bottom=mean(points$Lat)-margin,right=mean(points$Long)+margin,top=mean(points$Lat)+margin), source="google",maptype="satellite",zoom=14)
base<-ggmap(base)

# base+
#   geom_line(data=points,aes(x=Long,y=Lat),color="cyan",linewidth=1)+
#   geom_point(data=removal.sub,aes(x=Long,y=Lat),color="pink",size=3)


# traj_final<-traj_final %>% dplyr::mutate(id_season = paste(traj_final$id, "_",traj_final$season, sep=""))



traj.filter<-spdf.traj %>% dplyr::filter(id_season == ID)

#df<-df %>% dplyr::mutate(identifier=paste(id_season,"-",Date,sep=""))
zag.point<-df %>% dplyr::filter(identifier == removal.name$identifier)


mypath <- file.path("C:","Users","jasone","OneDrive - Conservancy of Southwest Florida","R_projects","presentation_summary_table","images","speed_plots",paste(title[i],"_","speed", ".jpg", sep = ""))
#jpeg(file=mypath) 

traj.filter<-traj.filter %>% dplyr::arrange(timestamp)
plot<-base+
  geom_path(data=traj.filter,aes(x=Long,y=Lat,color=speed_mph),linewidth=2,arrow = arrow(type = "closed", length = unit(0.2, "cm")))+
  geom_point(data=zag.point,aes(x=Long,y=Lat),color="yellow",size=3)+
  geom_point(data=removal.sub,aes(x=Long,y=Lat),color="pink",size=3)
plot

#dev.off()
ggsave(plot,filename=mypath)
}


######################################linear models###################################################




















#traj_final$associate<-if_else(traj_final$identifier %in% zags.angle$identifier,1,0)

traj_final$associate<-as.numeric(traj_final$associate)
model.dat<-traj_final %>% dplyr::filter(!(is.na(traj_final$abs.angle)))



#scaling and centering variables
model.dat$abs.angle<-scale(model.dat$abs.angle,center=T,scale=T)
model.dat$speed_mph<-scale(model.dat$speed_mph,center=T,scale=T)

lme<-(lmer(associate ~ abs.angle + speed_mph + abs.angle:speed_mph + (1|id), data=model.dat))
summary(lme)
anova(lme)



res<-quantile(zags$abs.angle, probs = c(0,0.25,0.5,0.75,1),na.rm=T)
res
