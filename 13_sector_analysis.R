df.nov <- read.csv("./data/RBNERR/df.nov.csv")
removal.nov <- read.csv("./data/RBNERR/removal.nov.csv")
scout_summary.nov  <- read.csv("./data/RBNERR/scout_summary.nov.csv")

#filter telemetry data to olnly include points west of collier blvd
df.nov.W <- df.nov %>% dplyr::filter(lon <= -81.699)
df.nov.W <- df.nov.W %>% dplyr::filter(Snake_ID != "PYBI_44"&
                                       Snake_ID != "PYBI_42"&
                                       Snake_ID != "PYBI_24"&
                                       Snake_ID != "PYBI_01")
plot(df.nov$UTM_E,df.nov$UTM_N)

library(ggmap)



ggmap::register_google(key = "AIzaSyBeZDy6_OZBaN3ewQZxDmKgh8Xcq519IKQ")


base<-get_map(c(left=min(df.nov$lon),
                bottom=min(df.nov$lat),
                right=max(df.nov$lon),
                top=max(df.nov$lat)),
              source="google",maptype="satellite",zoom=12)
base<-ggmap(base)

base + 
  geom_point(data=df.nov.W, aes(x=lon,y=lat,color=Snake_ID))+
  labs(x="Longitude",y="Latitude")+
  theme(legend.position = "none")  # Removes the legend



library(ctmm)

df.nov.W<-df.nov.W %>% arrange(season,Date,Time)

#selecting relevant columns
telem.obj<-df.nov.W[c("season","Year","Date","Time","UTM_E","UTM_N","Snake_Sex")]

#Renaming columns
colnames(telem.obj)[1] <- 'id'
colnames(telem.obj)[2] <- 'year'
colnames(telem.obj)[3] <- 'date'
colnames(telem.obj)[4] <- 'time'
colnames(telem.obj)[5] <- 'UTM.E'
colnames(telem.obj)[6] <- 'UTM.N'
colnames(telem.obj)[7] <- 'sex'

#add leading zeroes to time column
telem.obj$time<-as.integer(telem.obj$time)
telem.obj<-telem.obj %>% 
  mutate(time=sprintf("%04d", telem.obj$time))

#reformat date column
telem.obj$date<-as.Date(telem.obj$date, format = "%Y-%m-%d") #%b=  abbreviated month, %d=days as a number, %y= 2 digit year

#create timestamp
telem.obj$timestamp <- paste(telem.obj$date, telem.obj$time) %>% ymd_hm() 

#Adding a UTM Zone Column
telem.obj<-telem.obj %>% 
  mutate(UTM.zone="17") #+datum=NAD27


#identify the sample size
telem.obj<-telem.obj %>% group_by(id) %>% mutate(n=n())

split_data<-telem.obj %>% 
  arrange(id) %>% 
  dplyr::group_split(id) 

#create a list of names
telem.obj<-telem.obj %>% arrange(id)
names<-unique(telem.obj$id)

#assigning names to split data
names(split_data)<-names

#Writing a function to make telemetry objects
Telemetry <- function(x){ 
  as.telemetry(x, timeformat="auto",timezone="UTC", timeout=Inf,datum="NAD27",
               na.rm="row",mark.rm=FALSE,keep=FALSE,drop=TRUE)}

#Applying the telemetry function to the lists of tracking data
Tdata<-lapply(split_data,Telemetry)

#applying the right projection to each list of telemetry objects
projection(Tdata)<- "+proj=utm +zone=17 +datum=NAD27 +units=m +no_defs"


GUESS<-lapply(Tdata,interactive=FALSE,ctmm.guess)#This function plots a variogram object overlayed with a continuous-time movement model guesstimated from the variogram's shape 


#Calculate best utilization distributions via AICc selection
FIT <- lapply(seq_along(Tdata), \(i) ctmm.select(Tdata[[i]],GUESS[[i]],trace=3,verbose=TRUE))

#Loop to calculate WAKDEs
WAKDE <- function(x,y) {
  WAKDE <- list()
  #FIT<-list()
  for (i in 1:length(x)) {  
    print(i)
    dt <- min(diff(x[[i]]$t))
    WAKDE[[i]] <- akde(x[[i]],y[[i]][1],weights=TRUE,dt.plot=FALSE, grid=list(dr=6,align.to.origin=TRUE))  }
  return(WAKDE)
}
gc()

#Applying the WAKDE function to the list of telemetry objects
WAKDE<-lapply(length(Tdata), function(i) WAKDE(Tdata,FIT))


#adding names 
for (i in 1:length(WAKDE)) {    
  names(WAKDE[[i]])<-names(Tdata)
}


#Function to create a list of all WAKDE values
WAKDE_values <- function(x, date) {
  WAKDE_values<-list()
  for (i in 1:length(x)) {  
    print(i)
    summary<-summary(x[[i]],units=FALSE)
    WAKDE_values[[i]]<-(summary[[2]][[2]])/1000000  #WAKDE values in sq km
  }
  return(WAKDE_values)
}

#Applying the function to the list of dataframes
WAKDE_Est<-lapply(seq_along(WAKDE), function(i) WAKDE_values(WAKDE[[1]]))

#adding names 
for (i in 1:length(WAKDE)) {    
  names(WAKDE_Est[[i]])<-names(Tdata)
}

options(scipen= 999)
#Convert list of home range estimates into dataframes
WAKDE_Est<-as.data.frame(WAKDE_Est) #convert list into dataframe
WAKDE_Est<-t(WAKDE_Est) #Transpose dataframe
WAKDE_Est<-as.data.frame(WAKDE_Est) #reconvert back to dataframe
WAKDE_Est <- tibble::rownames_to_column(WAKDE_Est, "ID-Year") #turn rownames (ID-Year) into column
colnames(WAKDE_Est)[2] <- 'WAKDE' #Assign name to home range estimates column

#clean up season column
WAKDE_Est$season<- str_after_first(WAKDE_Est$`ID-Year`,"X") #keep everything after the X
WAKDE_Est<-WAKDE_Est[,c(3,2)]

#replace all periods in the year column with -
WAKDE_Est$season <- gsub('[.]', '-', WAKDE_Est$season)

#Save WAKDE plots
WAKDE_save <- function(x,y) {
  for (i in 1:length(x)) {  
    mypath <- file.path("C:","Users","jasone","OneDrive - Conservancy of Southwest Florida","R_projects","presentation_summary_table","images","HR_plots",paste(names(x[i]),"_","WAKDE", ".jpg", sep = ""))
    jpeg(file=mypath) 
    plot(y[i],x[i], main = paste(names(x[i]),"_","WAKDE",sep=""))
    dev.off()
  }}

#Apply function to save WAKDE plots
lapply(seq_along(WAKDE), function(i) WAKDE_save(WAKDE[[1]],Tdata))


#Apply function to save WAKDE shapefiles
setwd(".\\images\\shapefiles")
shapefile<-function(x){
  for(i in 1:length(x)){
    writeVector(x[[i]],filename = paste(names(x[i]),"_","WAKDE", sep = ""),filetype="ESRI Shapefile",convex=FALSE,level.UD=0.95,level=0.95,overwrite=TRUE)
  }}

#applying the function to calculate shapefiles
lapply(seq_along(WAKDE), function(i) shapefile(WAKDE[[1]]))

#reset working directory
setwd("..\\")
setwd("..\\")




#isolate relevant rows
telemetry.mcp<-df.nov.W
telemetry.mcp <- telemetry.mcp[, c("season","id_season", "lon", "lat","Date","Time")]

# Define long/lat columns
coordinates(telemetry.mcp) <- c("lon", "lat")

# Set the coordinate reference system (CRS)
proj4string(telemetry.mcp) <- CRS("+init=epsg:4326")

# Project data to utms
telemetry.mcp <- spTransform(telemetry.mcp,
                             CRS("+proj=utm +zone=17 +datum=NAD83 +units=m +no_defs"))

#convert to df
telemetry.mcp<-data.frame(telemetry.mcp)

#create track object
season.names<-unique(telemetry.mcp$season)
track_obj<-list()
for(i in 1:length(season.names)){
  telem.ind<-telemetry.mcp %>% filter(telemetry.mcp$season == season.names[i]) #first filter to isolate a single individual in a single season
  track_obj[[i]]<-track(telem.ind,x=telem.ind$coords.x1,y=telem.ind$coords.x2,t=telem.ind$timestamp,crs=NA_crs_,
                        order_by_ts=TRUE,check_duplicates=FALSE,all_cols=FALSE,verbose=FALSE)
}

MCP_100<-list()
MCP<-list()
for(i in 1:length(track_obj)){
  MCP[[i]]<-hr_mcp(track_obj[[i]],levels=1)
  area<-hr_area(MCP[[i]])
  MCP_100[[i]]<-as.numeric((area[[3]])* 0.0000003861) #area in sq mi
}

#assign names
names(MCP)<-season.names
names(MCP_100)<-season.names
names(track_obj)<-season.names

#converting MCP list to df
MCP_100<-as.data.frame(MCP_100) #convert list to df
MCP_100<-t(MCP_100) #transpose df
MCP_100<-as.data.frame(MCP_100) #reconvert back to df
MCP_100<-tibble::rownames_to_column(MCP_100,"season") #turn row names into column
colnames(MCP_100)[1]<-"season" #assign name to columns
colnames(MCP_100)[2]<-"MCP_100_sqmi" #assign name to columns

MCP_100$season<- str_after_first(MCP_100$season,"X") #keep everything after the X
MCP_100$season <- gsub('[.]', '-', MCP_100$season) #replace period with hyphen

#convert to sq km
MCP_100$MCP_100_sqkm <- (MCP_100$MCP_100_sqmi*2.58998811)

#select relevant columns
MCP_100 <- MCP_100 %>% dplyr::select(c(1,3))

#filter summary table by new telemetry df
scout_summary.nov <- scout_summary.nov %>% dplyr::filter(scout_summary.nov$id_season %in% df.nov.W$id_season)

#filter summary dataframe according to sample size
scout_summary.nov <- scout_summary.nov %>% dplyr::filter(sample.size >= 4)

#create the summary table
season.summ <- scout_summary.nov %>% 
  group_by(season) %>% 
  dplyr::summarise(scouts=n(),
                   females.removed = sum(females, na.rm = T),
                   males.removed = sum(males, na.rm = T),
                   total.searches = sum(search, na.rm = T),
                   total.min.dist.mi = sum(min.dist.mi.corrected, na.rm = T),
                   total.trap.days = sum (trapdays.corrected.breeding.season, na.rm = T)
                   )



#merge WAKDE and MCP data to summary df
season.summ <- merge(season.summ, WAKDE_Est, by=intersect(names(season.summ), names(WAKDE_Est)), all.x=TRUE)
season.summ <- merge(season.summ, MCP_100, by=intersect(names(season.summ), names(MCP_100)), all.x=TRUE)

season.summ <- season.summ %>% mutate_if(is.numeric, round, digits=1) #round all numbers to a single decimal place

#create the flextable
ft1 <- flextable(season.summ)
ft1 <- set_caption(ft1, caption = "Rookery Bay West Sector (Nov.15 - Apr.15)")
ft1 <- set_header_labels(ft1,
                         season = "Season",
                         scouts = "Number of Scouts",
                         females.removed = "Females Removed",
                         males.removed = "Males Removed",
                         total.searches = "Total Searches",
                         total.min.dist.mi = "Total Minimum Distance Traveled (mi)",
                         total.trap.days = "Total Trap Days",
                         WAKDE_sqkm = "wAKDE (sqkm)",
                         MCP_100_sqkm = "MCP (sqkm)")
ft1
save_as_docx(ft1, path = "./images/RBNERR_west.docx")


#simple plots
ggplot(data=season.summ, aes(x=season,y=season.summ[,2],group=1))+
  geom_point()+
  geom_line()+
  geom_smooth(method="lm",se=FALSE)+
  theme_bw()+
  labs(x="Season",y=colnames(season.summ)[2])

ggplot(data=season.summ, aes(x=season,y=season.summ[,3],group=1))+
  geom_point()+
  geom_line()+
  geom_smooth(method="lm",se=FALSE)+
  theme_bw()+
  labs(x="Season",y=colnames(season.summ)[3])

ggplot(data=season.summ, aes(x=season,y=season.summ[,4],group=1))+
  geom_point()+
  geom_line()+
  geom_smooth(method="lm",se=FALSE)+
  theme_bw()+
  labs(x="Season",y=colnames(season.summ)[4])

ggplot(data=season.summ, aes(x=season,y=season.summ[,5],group=1))+
  geom_point()+
  geom_line()+
  geom_smooth(method="lm",se=FALSE)+
  theme_bw()+
  labs(x="Season",y=colnames(season.summ)[5])

ggplot(data=season.summ, aes(x=season,y=season.summ[,6],group=1))+
  geom_point()+  
  geom_line()+
  geom_smooth(method="lm",se=FALSE)+
  theme_bw()+
  labs(x="Season",y=colnames(season.summ)[6])

ggplot(data=season.summ, aes(x=season,y=season.summ[,7],group=1))+
  geom_point()+
  geom_line()+
  geom_smooth(method="lm",se=FALSE)+
  theme_bw()+
  labs(x="Season",y=colnames(season.summ)[7])

ggplot(data=season.summ, aes(x=season,y=season.summ[,8],group=1))+
  geom_point()+
  geom_line()+
  geom_smooth(method="lm",se=FALSE)+
  theme_bw()+
  labs(x="Season",y=colnames(season.summ)[8])

ggplot(data=season.summ, aes(x=season,y=season.summ[,9],group=1))+
  geom_point()+
  geom_line()+
  geom_smooth(method="lm",se=FALSE)+
  theme_bw()+
  labs(x="Season",y=colnames(season.summ)[9])

#plots of coefficients
ggplot(data=season.summ, aes(x=season,y=season.summ[,5]/season.summ[,2],group=1))+
  geom_point()+
  geom_line()+
  geom_smooth(method="lm",se=FALSE)+
  theme_bw()+
  labs(x="Season",y="Searches per Scout")











season.summ$females.per.trapdays <- season.summ$females.removed/season.summ$total.trap.days
season.summ$season.number <- c(1:13)

summary(lm(1/females.per.trapdays~season.number, data = season.summ[3:13,], group=1))

# y = -0.00001004x + 0.00829720 equation for females per trapday
# y =  0.2821x + 125.1137 equation for trapdays per female

#finding midpoint
#((3+13)/2) = 8
#((((0.2821*3) + 125.1137)+((0.2821*13) + 125.1137))/2) = 127.3705

#midpoint = 8, 127.3705







ggplot()+
  geom_point(data=season.summ[3:13,], aes(x=season.number,y=1/females.per.trapdays,group=1))+
  geom_line(data=season.summ[3:13,], aes(x=season.number,y=1/females.per.trapdays,group=1))+
  geom_smooth(data=season.summ[3:13,], aes(x=season.number,y=1/females.per.trapdays,group=1), method="lm",se=FALSE)+
  theme_bw()+
  geom_hline(yintercept=127.3705,color="red")+ #plot midpoint line
  labs(x="Season",y="Trap days per Female Removal")

# given a trnedline equation of y=0.0001439x +  0.0068087 and using the midpoint of (7.5, 0.00788795) we get a rough 
# estimate of 0.00788795 females removed per trapday, which equates to 127.3705 females per trapday  using the formula 
# y = 0.2821x + 125.1137 and a midpoint of 8, 127.305. This means that for every female removed, a research team would
# need to achieve roughly 128 trapdays. A breeding season of November 15 to April 15 contains 152 days.



### calculating trap days per female using seasonal and individual removal stats

summary(lm(females~trapdays.corrected.breeding.season,data=scout_summary.nov))

# Y = 0.009995X + -0.196842 
# using this formula, we can estimate that one female python removal requires roughly 120 trap days 



ggplot(scout_summary.nov, aes(x=trapdays.corrected.breeding.season, y=females))+
  geom_point()+
  geom_smooth(method="lm")

summary(lm(females.removed~total.trap.days,data=season.summ[3:13,]))

# Y = 0.007459x + 1.970104
# using this formula, we can estimate that one female python removal requires roughly 130 trap days

ggplot(season.summ[3:13,],aes(y=females.removed, x=total.trap.days))+
  geom_point()+
  geom_smooth(method="lm")


#this is the end of the script
