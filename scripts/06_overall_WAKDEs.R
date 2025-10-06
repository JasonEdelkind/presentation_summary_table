library(dplyr)
library(ctmm)
library(lubridate)
# 
# removal<-read.csv(".\\data\\40k_removal.all.csv")
# 
# removal<-removal %>% dplyr::filter(Method=="Scout")
# 
# removal$Time<-as.integer(removal$Time)
# removal<-removal %>% 
#   mutate(Time=sprintf("%04d", removal$Time))
# 
# #fixing incorrect utm N
# removal$Northing<-ifelse(removal$Northing==2822503,2882503,removal$Northing)
# 
# 
# removal$datetime <- as.POSIXct(paste(removal$Date, removal$Time), format="%Y-%m-%d %H%M")
# removal$adjusted_datetime <- removal$datetime
# 
# # Create a grouping variable for Date-Time combinations
# removal$group <- paste(removal$Date, removal$Time)
# 
# # Within each group, assign a rank (0-based) to count repeated occurrences
# removal$dup_index <- ave(removal$group, removal$group, FUN = function(x) seq_along(x) - 1)
# 
# removal$dup_index<-as.numeric(removal$dup_index)
# removal$Time<-as.numeric(removal$Time)
# 
# # Add 2 hours for each duplicate occurrence (in seconds: 2 hours = 7200 seconds)
# removal$adjusted_datetime <- removal$Time + removal$dup_index * 1
# 
# 
# #arrange data
# removal<-removal %>% dplyr::arrange(Date,adjusted_datetime)
# plot(removal$Easting,removal$Northing)
#disable scientific notation
options(scipen=999)

removal<-read.csv(".\\data\\removal.scout.csv")
df<-read.csv("./data/telem.total.csv")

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

#create a summary dataframe of just the male scouts tracked throughout the project
males_tracked<-df %>% group_by(Snake_Name,Snake_ID) %>% summarise(n=n())

#fix duplicate date times
df$datetime <- as.POSIXct(paste(df$Date, df$Time), format="%Y-%m-%d %H%M")
df$adjusted_datetime <- df$datetime
# 
# # Create a grouping variable for Date-Time combinations
df$group <- paste(df$Date, df$Time)
# 
# # Within each group, assign a rank (0-based) to count repeated occurrences
df$dup_index <- ave(df$group, df$group, FUN = function(x) seq_along(x) - 1)
# 
df$dup_index<-as.numeric(df$dup_index)
df$Time<-as.numeric(df$Time)
# 
# # Add 2 hours for each duplicate occurrence (in seconds: 2 hours = 7200 seconds)
df$adjusted_datetime <- df$Time + df$dup_index * 1


#selecting relevant columns
telem.obj<-df[c("Snake_ID","Year","Date","Time","UTM_E","UTM_N","Snake_Sex")]

#Renaming columns
colnames(telem.obj)[1] <- 'id'
colnames(telem.obj)[2] <- 'year'
colnames(telem.obj)[3] <- 'date'
colnames(telem.obj)[4] <- 'time'
colnames(telem.obj)[5] <- 'UTM.E'
colnames(telem.obj)[6] <- 'UTM.N'
colnames(telem.obj)[7] <- 'sex'

#group under single ID
telem.obj$id<-"Jerry"

#reformat date column
telem.obj$date<-as.Date(telem.obj$date, format = "%Y-%m-%d") #%b=  abbreviated month, %d=days as a number, %y= 2 digit year

telem.obj$time<-as.integer(telem.obj$time)
telem.obj<-telem.obj %>% 
  mutate(time=sprintf("%04d", telem.obj$time))

telem.obj$time<-ifelse(telem.obj$time==10370,1037,telem.obj$time)
telem.obj$time<-ifelse(telem.obj$time==2231 & telem.obj$UTM.E==441925,2230,telem.obj$time)
telem.obj$time<-ifelse(telem.obj$time==2230 & telem.obj$UTM.E==441904,2229,telem.obj$time)

#create timestamp
telem.obj$timestamp <- paste(telem.obj$date, telem.obj$time) %>% ymd_hm() 

#Adding a UTM Zone Column
telem.obj<-telem.obj %>% 
  mutate(UTM.zone="17 +datum=NAD27")

# telem.obj$month.day<-as.Date(telem.obj$date, format="%Y-%m-%d")
# telem.obj$month.day<-format(telem.obj$month.day,format="%m-%d")
# telem.obj$month.day<-as.Date(telem.obj$month.day, format="%m-%d")

# #identify the sample size
# telem.obj<-telem.obj %>% group_by(id) %>% mutate(n=n())
# 
# #filter data to only include points with x observations
# telem.obj<-telem.obj %>% filter(n>10)
# 
# split_data<-telem.obj %>% 
#   arrange(id) %>% 
#   dplyr::group_split(id) 
# 
# #create a list of names
# telem.obj<-telem.obj %>% arrange(id)
# names<-unique(telem.obj$id)
# 
# #assigning names to split data
# names(split_data)<-names


telem.obj<-telem.obj %>% dplyr::arrange(date,time)

telem<-as.telemetry(telem.obj, timeformat="auto",timezone="UTC", timeout=Inf,datum="NAD27",
             na.rm="row",mark.rm=FALSE,keep=FALSE,drop=TRUE)

SVF <- variogram(telem)
GUESS<-ctmm.guess(telem,interactive=FALSE)
FIT<-ctmm.select(telem, GUESS, trace=3, verbose=TRUE)
WAKDE <- akde(telem,FIT[1],weights=TRUE,dt.plot=FALSE) 
summary<-summary(WAKDE,units=FALSE)
WAKDE_value<-(summary[[2]][[2]])/2589988.11  #WAKDE values in sq miles

mypath <- file.path("C:","Users","jasone","OneDrive - Conservancy of Southwest Florida","R_projects","presentation_summary_table","images","total_plots",paste("male_scout_WAKDE", ".jpg", sep = ""))
jpeg(file=mypath) 
plot(telem,WAKDE, main = "scout_WAKDE")
dev.off()




setwd(".\\images\\shapefiles")
writeVector(WAKDE,filename = "scout_WAKDE",filetype="ESRI Shapefile",convex=FALSE,level.UD=0.95,level=0.95,overwrite=TRUE)
setwd("..\\")
setwd("..\\")



n_distinct(df$id_season)
ids<-unique(df$id_season)

write.csv(ids,file="./data/scout_paper_ids.csv")







