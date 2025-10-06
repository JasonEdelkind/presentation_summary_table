library(bcpa)
library(lubridate)

#example data
data(Simp)
head(Simp)
plot(Simp)

#creating a track object from your own data
X <- cumsum(arima.sim(n=100, model=list(ar=0.8)))
Y <- cumsum(arima.sim(n=100, model=list(ar=0.8)))
Time <- 1:100
mytrack <- MakeTrack(X,Y,Time)
plot(mytrack)

#calculate step length and turning angles

df <- df %>%
  dplyr::arrange(id_season,timestamp) %>% 
  mutate(date = as.Date(timestamp)) %>%  # Strip time if it's there
  group_by(id_season) %>%
  mutate(day = as.integer(date - min(date))) %>%  # Days since first date
  ungroup()



VT<-df %>% dplyr::select(c("timestamp","Long","Lat","id_season"))
colnames(VT)<-c("Time","X","Y","id_season")
VT<-VT %>% dplyr::group_by(id_season) %>% GetVT(VT)
Simp.VT <- 
head(Simp.VT)

#identifying a change point
par(bty="l")
mu1 <- 5; mu2 <- 3
sigma1 <- 2; sigma2 <- 1
rho1 <- 0.5; rho2 <- 0.5
SimTS <- function(n, mu, rho, sigma){
  X.standard <- arima.sim(n, model=list(ar = rho))
  X.standard/sd(X.standard)*sigma + mu
}
# create time series with break at 500
t.full <- 1:1000
t.break <- 500
x.full <- c(SimTS(t.break, mu1, rho1, sigma1),
            SimTS(max(t.full)-t.break+1, mu2, rho2, sigma2))
# subsample 100 observations and estimate
keep <- sort(sample(1:length(x.full), 100))
x <- x.full[keep]
t <- t.full[keep]
(BB <- GetBestBreak(x,t, tau=FALSE))

plot(t,x, type="l")
abline(v = 500, col=2, lwd=2, lty=2); abline(v = BB[2], col=2, lwd=2, lty=3)
legend("topright", legend=c("true break", "estimated break"), col=2, lwd=2, lty=2:3)

GetModels(x,t,BB[1], tau=FALSE)
