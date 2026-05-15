library(segmented)
library(tidyverse)
#Make creativity a cumulative sum over time first in your real data

time <- 1:200 #fake time; use real time
fluency <- log((1:200)+1)*4 #fake data; use real data

originality <- exp(.01*(1:200)) + 1



plot(time, originality)
o<-lm(originality~1)
timeRev<- -time
o2<-segmented(o,seg.Z=~timeRev,psi=list(timeRev=c(-25,-150)))
summary(o2)
slope(o2)
lines(time,fitted(o2),col="blue",lwd=3.0)

(xCoords <- as.vector(rev(o2$psi[,2]*-1))) #you have to multiply by -1 here to get it back to your time
#psi2.timeRev = TIME when it slows down, psi1.timeRev = TIME when it plateaus 

(yCoords <- as.vector(rev(predict(o2, newdata=data.frame(timeRev=o2$psi[,2]))))) #psi2.timeRev = FLUENCY when it slows down, psi1.timeRev = FLUENCY when it plateaus 

plot(time, fluency)
o3<-lm(fluency~1)
timeRev<- -time
o4<-segmented(o3,seg.Z=~timeRev,psi=list(timeRev=c(-25,-150)))
summary(o4)
slope(o4)
lines(time,fitted(o4),col="blue",lwd=3.0)

(xCoords <- as.vector(rev(o4$psi[,2]*-1))) #you have to multiply by -1 here to get it back to your time
#psi2.timeRev = TIME when it slows down, psi1.timeRev = TIME when it plateaus 

(yCoords <- as.vector(rev(predict(o4, newdata=data.frame(timeRev=o2$psi[,2]))))) #psi2.timeRev = FLUENCY when it slows down, psi1.timeRev = FLUENCY when it plateaus 


#####
keepers <- seq(1,length(fluency), 3)
equalers <- seq(2,length(fluency), 2)
fluency[keepers] ->  fluency[equalers]
fluency.new <- fluency[keepers]
plot(time.new,fluency.new)

test = c(1,2,3,4,5) %>% as.data.frame()
rbind(test, test[rep(1, 5), ])
rep(test,7)

o<-lm(fluency.new~1)
timeRev<- -time.new
o2<-segmented(o,seg.Z=~timeRev, psi=list(timeRev=c(-9, -10)))
slope(o2)
lines(time.new,fitted(o2),col="blue")

summary(lm(fluency~time))






#####
####OLD STUFF
#####
summary(o <- lm(creativity ~ 1))
summary(fit <- lm(creativity ~ time))
summary(fit2 <- lm(creativity ~ log(time))) #NOTE: REMOVE THE +1 FROM YOUR DATA
summary(fit3 <- lm(creativity ~ poly(time,2)))

plot(creativity ~ time)
lines(time,fitted(fit),col="blue")
lines(time,fitted(fit2),col="red")
lines(time,fitted(fit3),col="green")



fit_seg <- segmented(fit, seg.Z = ~time, npsi = 2)
fit_seg2 <- segmented(fit2, seg.Z = ~time, npsi = 1)
fit_seg3 <- segmented(fit3, seg.Z = ~time, npsi = 1)
summary(fit_seg)
summary(fit_seg2)
summary(fit_seg3)

predict(fit_seg, newdata=data.frame(time=fit_seg$psi[2]))#Cd with a linear model
predict(fit_seg, newdata=data.frame(time=fit_seg2$psi[2]))#Cd with a log model
predict(fit_seg, newdata=data.frame(time=fit_seg3$psi[2]))#Cd with a quadratic model

creativity[length(creativity)] #Cp, model-invariant (from the data)

plot(creativity ~ time)
lines(time,fitted(fit_seg),col="blue")
lines(time,fitted(fit_seg2),col="red")
lines(time,fitted(fit_seg2),col="green")

time2 <- -time
o2<-segmented(fit,seg.Z=~time,psi=list(time=80))

plot(creativity ~ time)
lines(time,fitted(o2),col="blue")

