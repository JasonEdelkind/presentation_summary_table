library(dplyr)
library(lubridate)
library(sf)
library(raster)
library(tibble)
library(adehabitatHR)
library(amt)
library(strex)
library(tidyr)
library(ggmap)
library(geosphere)
library(fossil)                                     # for earth.dist(...)
library(data.table)


#disable scientific notation
options(scipen=999)

#read in data
removal<-read.csv(".\\data\\removal.scout.csv") #removals
df<-read.csv("./data/telem.total.csv") #telemetry dataframe
summary<-read.csv("./data/summary_table_NOV.csv") #summary stats
#RBNERR_names<-read.csv("./data/RBNERR_names.csv")
kml_boundary <- sf::read_sf(".\\shapefiles\\removal_boundaryKML.kml") #for RBNERR


#filtering data to only include RBNERR individuals
#df<-df %>% dplyr::filter(df$Snake_Name %in% RBNERR_names$names) #filter the telemetry df to only include RBNERR points
ids<-unique(df$Snake_ID) #isolate RBNERR ids to filter the summary table
#removal<-removal %>% dplyr::filter(removal$Sentinel %in% RBNERR_names$names) #filter the removal df to only include RBNERR points
# summary<-summary %>% dplyr::filter(id_season != "PYBI_52_2024-2025" &
#                                                  id_season != "PYBI_52_2023-2024" &
#                                                  id_season != "PYBI_52_2022-2023" &
#                                                  id_season != "PYBI_52_2021-2022" &
#                                                  id_season != "PYBI_52_2020-2021" &
#                                                  id_season != "PYBI_52_2018-2019" &
#                                                  id_season != "PYBI_63_2023-2024") #remove id-seasons of snakes that crossed US41 and had removals outside of the study area.

#giving translocated individuals a new id and name
#df$Snake_ID<-ifelse(df$Location=="T",paste(df$Snake_ID,"-T",sep=""),df$Snake_ID)
#df$Snake_Name<-ifelse(df$Location=="T",paste(df$Snake_Name,"-T",sep=""),df$Snake_Name)

#fix or remove rows that are missing ids
df<-df %>% filter(!(is.na(df$Snake_ID) & df$Snake_Sex=="Female"))
df<-df %>% filter(!(is.na(df$Snake_ID) & df$Time== 1412))
df$Snake_Name<-ifelse(is.na(df$Snake_ID) & df$Time == 1200, "Mikey",df$Snake_Name)
df$Snake_ID<-ifelse(is.na(df$Snake_ID) & df$Time == 1200, "PYBI_73",df$Snake_ID)
df<-df %>% filter(!(is.na(df$Snake_ID) & df$Time==1520))
df$Snake_Name<-ifelse(is.na(df$Snake_ID) & df$Time == 1328, "Nice",df$Snake_Name)
df$Snake_ID<-ifelse(is.na(df$Snake_ID) & df$Time == 1328, "PYBI_69",df$Snake_ID)
df<-df %>% dplyr::filter(!(GlobalID_2 == "{8A6DB50F-646A-4F3E-AAD6-456F2A536860}")) #remove incorrect bobby jo point

#remove rogue 1, rogue 2, and caesar
#df<-df %>% filter(df$Snake_Name !="Rogue 1" & df$Snake_Name != "Rogue 2" & df$Snake_Name != "Caesar")

#filter removals to just scout method
removal<-removal %>% filter(Method=="Scout" & Entity == "COSWFL")

#fix missing year value
df$Date<-as.Date(df$Date, format = "%Y-%m-%d") #format date column
removal$Date<-as.Date(removal$Date, format = "%Y-%m-%d") #format date column
df$Year<-year(df$Date) #recreate year column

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
names.ids<-df %>% dplyr::select(4,5) %>% unique() #create a df pairing unique names with ids

#change column name to sentinel
colnames(names.ids)[2] <- 'Sentinel'

#merge removal df with id-year identification data
removal<-merge(removal, names.ids, by=intersect(names(removal), names(names.ids)), all.x=TRUE) #merge id-name df with removal df to add snake ids to removal df

#remove unnecessary columns from dataframes
removal<-removal %>% dplyr::select(-2)
#df<-df %>% dplyr::select(-1)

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

#create id-season columns and isolate unique id-seasons 
df<-df %>% mutate(id_season = paste(df$Snake_ID, "_",df$season, sep=""))
removal<-removal %>% mutate(id_season = paste(removal$Snake_ID, "_",removal$season,sep=""))
id.season<-unique(df$id_season)

#create a summary table of sample size
df.summ<-df %>% group_by(id_season) %>% summarise(n=n())

#remove duplicate record
df<-df %>% filter(!(df$id_season=="PYBI_96_2023-2024" & df$Date == as.Date("2024-01-26", format = "%Y-%m-%d")))
df<-df %>% filter(!(df$id_season=="PYBI_98_2024-2025" & df$UTM_N == 1))
df<-df %>% filter(!(df$id_season=="PYBI_23_2015-2016" & df$Date == as.Date("2016-03-11", format = "%Y-%m-%d")))

#fix incorrect dates
df$Date<-if_else(df$id_season=="PYBI_89_2023-2024" & df$Date == as.Date("2024-01-25",format = "%Y-%m-%d"), as.Date("2024-02-22",format = "%Y-%m-%d"),df$Date)
df$Date<-if_else(df$id_season=="PYBI_89_2023-2024" & df$Date == as.Date("2024-02-23",format = "%Y-%m-%d"), as.Date("2024-02-22",format = "%Y-%m-%d"),df$Date)

#fix duplicate time
df$Time<-if_else(df$id_season=="PYBI_89_2023-2024" & df$Date == as.Date("2024-02-22",format = "%Y-%m-%d") & df$Location == "R",1600,df$Time)

#Adding leading zero to time values that are not 4 digits
df$Time<-as.integer(df$Time)
df<-df %>% 
  mutate(Time=sprintf("%04d", df$Time))

#reformat date column
df$Date<-as.Date(df$Date, format = "%Y-%m-%d") #%b=  abbreviated month, %d=days as a number, %y= 2 digit year

#recreate timestamp column to reflect corrected dates
df$timestamp<-paste(df$Date,df$Time) %>% ymd_hm() 

#filter out rogue points
df<-df %>% filter(df$Status != "rogue")

#fix harriet sex point
df$Snake_Sex<- if_else(df$Snake_ID=="PYBI_55","Female",df$Snake_Sex)

#isolate male scouts
df<-df %>% filter(df$Snake_Sex == "Male")

## filter removal df to only include points within RBNERR

#change crs
kml_boundary<-st_transform(kml_boundary, crs = 4269)

#set API
ggmap::register_google(key = "AIzaSyBeZDy6_OZBaN3ewQZxDmKgh8Xcq519IKQ")

#create basemap
base<-get_map(c(left=min(df$Long),bottom=min(df$Lat),right=max(df$Long),top=max(df$Lat)), source="google",maptype="satellite",zoom=11)
base<-ggmap(base)
base

#creating a copy of df to turn into an spdf dataframe
spdf.removals<-removal

#converting point data to spatial points dataframe
coordinates(spdf.removals) <- ~Long+Lat
proj4string(spdf.removals) <- CRS("+proj=longlat +datum=NAD83")
spdf.removals <- st_as_sf(spdf.removals,coords = 40:41)
spdf.removals <- spdf.removals %>% 
  st_transform(crs = 4269)

#select only removal points within the polygon boundary
RBNERR_removals<-spdf.removals[which(st_intersects(kml_boundary, spdf.removals, sparse = FALSE)), ]
RBNERR_removals<-RBNERR_removals %>% arrange(Sentinel)

#plot data
base+
  geom_sf(data = kml_boundary, aes(fill = Name),inherit.aes=FALSE,show.legend = FALSE)+
  geom_sf(data = RBNERR_removals, aes(fill=Sentinel), show.legend = FALSE, size=2,  inherit.aes = FALSE)

RBNERR_removal_df<-as.data.frame(RBNERR_removals) #convert sf to df object

##filter telemetry df to only include RBNERR animals

#creating a copy of df to turn into an spdf dataframe
spdf.telem<-df

#converting point data to spatial points dataframe
coordinates(spdf.telem) <- ~Long+Lat
proj4string(spdf.telem) <- CRS("+proj=longlat +datum=NAD83")
spdf.telem <- st_as_sf(spdf.telem,coords = 40:41)
spdf.telem <- spdf.telem %>% 
  st_transform(crs = 4269)

#select only removal points within the polygon boundary
RBNERR_telem<-spdf.telem[which(st_intersects(kml_boundary, spdf.telem, sparse = FALSE)), ]
RBNERR_telem<-RBNERR_telem %>% arrange(Snake_Name)

#plot data
base+
  geom_sf(data = kml_boundary, aes(fill = Name),inherit.aes=FALSE,show.legend = FALSE)+
  geom_sf(data = RBNERR_telem, aes(fill=Snake_Name), show.legend = FALSE, size=2,  inherit.aes = FALSE)

RBNERR_telem_df<-as.data.frame(RBNERR_telem)

##create removal summary table and get removal stats
scout_removals<-RBNERR_removal_df %>% dplyr::filter(RBNERR_removal_df$Sentinel != "Sweet Pea" & #remove female snakes from removal df
                                                      RBNERR_removal_df$Sentinel != "Noosa" &
                                                      RBNERR_removal_df$Sentinel != "Paula" &
                                                      RBNERR_removal_df$Sentinel != "Sugar Pie" &
                                                      RBNERR_removal_df$Sentinel != "Valentina" &
                                                      RBNERR_removal_df$Sentinel != "Stella" &
                                                      RBNERR_removal_df$Sentinel != "Snowflake" &
                                                      RBNERR_removal_df$Sentinel != "Agatha" &
                                                      RBNERR_removal_df$Sentinel != "Jill" &
                                                      RBNERR_removal_df$Sentinel != "Joy" &
                                                      RBNERR_removal_df$Sentinel != "Orra" &
                                                      RBNERR_removal_df$Sentinel != "Uno" &
                                                      RBNERR_removal_df$Sentinel != "Pandora" &
                                                      RBNERR_removal_df$Sentinel != "Fiona" &
                                                      RBNERR_removal_df$Sentinel != "Tresa" &
                                                      RBNERR_removal_df$Sentinel != "Asha" &
                                                      RBNERR_removal_df$Sentinel != "Leia" &
                                                      RBNERR_removal_df$Sentinel != "Cuddles" &
                                                      RBNERR_removal_df$Sentinel != "Lulu" &
                                                      RBNERR_removal_df$Sentinel != "Willow" &
                                                      RBNERR_removal_df$Sentinel != "Quarantina" &
                                                      RBNERR_removal_df$Sentinel != "Harriet")

# test to see how many removals are from females
# removal_female<-removal %>% dplyr::filter(removal$Sentinel == "Sweet Pea" & #remove female snakes from removal df
#                                           removal$Sentinel == "Noosa" &
#                                           removal$Sentinel == "Paula" &
#                                           removal$Sentinel == "Sugar Pie" &
#                                           removal$Sentinel == "Valentina" &
#                                           removal$Sentinel == "Stella" &
#                                           removal$Sentinel == "Snowflake" &
#                                           removal$Sentinel == "Agatha" &
#                                           removal$Sentinel == "Jill" &
#                                           removal$Sentinel == "Joy" &
#                                           removal$Sentinel == "Orra" &
#                                           removal$Sentinel == "Uno" &
#                                           removal$Sentinel == "Pandora" &
#                                           removal$Sentinel == "Fiona" &
#                                           removal$Sentinel == "Tresa" &
#                                           removal$Sentinel == "Asha" &
#                                           removal$Sentinel == "Leia" &
#                                           removal$Sentinel == "Cuddles" &
#                                           removal$Sentinel == "Lulu" &
#                                           removal$Sentinel == "Willow" &
#                                           removal$Sentinel == "Quarantina" &
#                                           removal$Sentinel == "Harriet"
#)

#summary stats total
sum(scout_removals$Weight_kg,na.rm=T) #total mass kg
mean(scout_removals$Weight_kg,na.rm=T) #mean mass kg
#range(scout_removals$Weight_kg,na.rm=T) #range mass kg
mean(scout_removals$SVL_cm,na.rm=T) #mean svl cm
range(scout_removals$SVL_cm,na.rm=T) #range svl cm

#summary stats female removals
sum(scout_removals$Weight_kg[scout_removals$Sex == "Female"],na.rm=T)#total mass kg
mean(scout_removals$Weight_kg[scout_removals$Sex == "Female"],na.rm=T)#mean mass kg
range(scout_removals$Weight_kg[scout_removals$Sex == "Female"],na.rm=T)#range mass kg
mean(scout_removals$SVL_cm[scout_removals$Sex == "Female"],na.rm=T) #mean svl cm
range(scout_removals$SVL_cm[scout_removals$Sex == "Female"],na.rm=T) #range svl cm

#summary stats Male removals
sum(scout_removals$Weight_kg[scout_removals$Sex == "Male"],na.rm=T)#total mass kg
mean(scout_removals$Weight_kg[scout_removals$Sex == "Male"],na.rm=T)#mean mass kg
range(scout_removals$Weight_kg[scout_removals$Sex == "Male"],na.rm=T)#range mass kg
mean(scout_removals$SVL_cm[scout_removals$Sex == "Male"],na.rm=T) #mean svl cm
range(scout_removals$SVL_cm[scout_removals$Sex == "Male"],na.rm=T) #range svl cm

#number of removals by sex
scout_removals %>% dplyr::group_by(Sex) %>% dplyr::summarise(n=n())

#unique(summary.sum$scouts)

#summarizing removal data
removal.sum<-scout_removals %>% 
  dplyr::group_by(season) %>% 
  dplyr::summarise(#n=n_distinct(Sentinel)
    ,
    males = sum(Sex == "Male"),
    females = sum(Sex == "Female"),
    meanweight.male=mean(Weight_kg[Sex=="Male"],na.rm=T),
    meanweight.female=mean(Weight_kg[Sex=="Female"],na.rm=T))


#create a summary dataframe of just the male scouts tracked throughout the project
males_tracked<-RBNERR_telem_df %>% group_by(Snake_Name,Snake_ID) %>% summarise(n=n())
summary$Snake_ID2<-str_before_nth(summary$Snake_ID,"-",1) #remove T suffix
summary$Snake_ID2<-if_else(is.na(summary$Snake_ID2),summary$Snake_ID,summary$Snake_ID2) #add snake ids that didn't have suffix
scout_summary<-summary %>% dplyr::filter(summary$Snake_ID2 %in% males_tracked$Snake_ID) #filter summary table to only include male scouts from the RBNERR
scout_summary<-summary %>% dplyr::filter(summary$Snake_ID %in% males_tracked$Snake_ID) #remove translocated data

scout_summary<-scout_summary %>% dplyr::filter(id_season != "PYBI_52_2024-2025" &
                                                 id_season != "PYBI_52_2023-2024" &
                                                 id_season != "PYBI_52_2022-2023" &
                                                 id_season != "PYBI_52_2020-2021" &
                                                 id_season != "PYBI_52_2018-2019" &
                                                 id_season != "PYBI_17_2016-2017" &
                                                 id_season != "PYBI_63_2023-2024") #remove id-seasons of snakes that crossed US41 and had seasons outside of the study area.

#amend trap days of snakes who crossed RBNERR boundary mid season
scout_summary$trapdays.corrected.breeding.season <- if_else(scout_summary$id_season == "PYBI_52_2021-2022",scout_summary$trapdays.corrected.breeding.season-118,scout_summary$trapdays.corrected.breeding.season)
scout_summary$trapdays.corrected.breeding.season <- if_else(scout_summary$id_season == "PYBI_52_2019-2020",scout_summary$trapdays.corrected.breeding.season-36,scout_summary$trapdays.corrected.breeding.season)


#summarise scout searches, number of scouts, and trap days per season
scout_summary$search<-as.numeric(scout_summary$search) #change character to factor
stat.sum<-scout_summary %>% 
  dplyr::group_by(season) %>% 
  dplyr::summarise(scouts=n_distinct(Snake_ID2),
                   trapdays=sum(trapdays.corrected.breeding.season,na.rm=T),
                   total.searches=sum(search,na.rm=T),
                   #total.males=sum(males,na.rm=T),
                   #total.females=sum(females,na.rm=T),
                   #total.removals=sum(pythons.removed,na.rm=T)# DON'T USE SUMMARY REMOVALS FOR SECTOR REMOVAL STATS, MIGHT INCLUDE REMOVAL DATA FOR SNAKES THAT HAD REMOVAL POINTS OUTSIDE SECTOR BOUNDARIES
  )

#calculating breeding season relocations
RBNERR_telem_df$month.day<-as.Date(RBNERR_telem_df$Date, format="%Y-%m-%d") #create a date column of the month and day
RBNERR_telem_df$month.day<-format(RBNERR_telem_df$month.day,format="%m-%d") #format column
RBNERR_telem_df$month.day<-as.Date(RBNERR_telem_df$month.day, format="%m-%d") #reformat column
RBNERR_telem_df<-RBNERR_telem_df %>% dplyr::filter(RBNERR_telem_df$month.day<=as.Date("2025-04-15",format="%Y-%m-%d") | RBNERR_telem_df$month.day >=as.Date("2025-10-15",format="%Y-%m-%d")) #filtering to select points within the breeding season

breeding.season.summ<-RBNERR_telem_df %>% 
  dplyr::group_by(id_season) %>% 
  mutate(n=n()) %>% 
  summarise(n=mean(n),season=season) 
breeding.season.summ<-unique(breeding.season.summ)%>% 
  group_by(season) %>% 
  summarise(n=mean(n))


# changes over time by tracked years (overlap, python removals)

changes.over.time<-scout_summary %>% 
  dplyr::mutate(total.snakes=males+females) %>% 
  dplyr::group_by(tracked_years) %>% 
  dplyr::summarise(mean.overlap = mean(overlap,na.rm=T),
                   mean.snake.removals = mean(total.snakes),
                   n=n())

# changes over time by season (overlap, python removals)
changes.over.time<-scout_summary %>% 
  dplyr::mutate(total.snakes=males+females) %>% 
  dplyr::group_by(season) %>% 
  dplyr::summarise(total.searches=sum(search,na.rm=T),
                   total.snake.removals = sum(total.snakes),
                   n=n())



scout_summary$season<-as.factor(scout_summary$season)
data<-scout_summary %>% dplyr::filter(!(is.na(overlap)))
data<-data %>% mutate(log.overlap = log(overlap),
                      log.overlapA = log(overlap.coreA),
                      log.overlapB = log(overlap.coreB))


data<-data %>% dplyr::filter(!(log.overlap == "-Inf"))

library(lmerTest)
library(lme4)

model<-glmer(log.overlap~tracked_years + (1|Snake_ID),family = binomial(link = "logit"),data=data)
summary(model)



ggplot(stat.sum,aes(x=season,y=(total.removals/total.searches),group=1))+
  geom_point()+
  geom_line()+
  geom_smooth(method="lm",se=FALSE)
