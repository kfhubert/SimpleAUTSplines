#Getting charts
#Adjusted Code from Austin Eubanks
#Code by Kent Hubert
library(tidyverse)
library(segmented)
getwd()
setwd("C:/Users/Kent/Downloads")

tf <- read.csv("AUT_105.csv")
tf <- tf %>% select(participant, ï..Item, resp_AUT, start_type_AUT, submit_resp_AUT)
tf <- tf %>% 
    drop_na(resp_AUT)
tf <- tf %>% rename(Item = ï..Item)
tf <- tf %>% mutate(submit_aut.round = round(submit_resp_AUT))
tf %>% glimpse

#pull out array of fluency for both items just by item (NOT FOR PARTICIPANT)
tf %>% group_by(Item) %>% count %>% pull(n)
tf <- tf[!(tf$resp_AUT == " " | tf$resp_AUT == "  " |  tf$resp_AUT == ""), ]

pnum <- tf %>% select(participant) %>% distinct() %>% pull

marble <- tf %>% filter(Item == "marble")
balloon <- tf %>% filter(Item == "balloon")


length(pnum)

#will have to adject when I add all participants!!!!
marble_tbl <- tibble(participant = rep(pnum, 600),
       time = 1:600,
       item = "marble", 
       count = 0)
balloon_tbl <- tibble(participant = rep(pnum, 600),
                      time = 1:600,
                      item = "balloon", 
                      count = 0)

for (row in 1:max(row(marble))){
    
    val <- marble[row, 6]

    marble_tbl[marble_tbl$time >= val, 4] <- row 

    }


for (row in 1:max(row(balloon))){
    
    val <- balloon[row, 6]
    
    balloon_tbl[balloon_tbl$time >= val, 4] <- row 
    
}

plot(balloon_tbl$time, balloon_tbl$count)
#putting both together
whole_tbl <- bind_rows(marble_tbl, balloon_tbl)


whole_tbl %>% 
    ggplot(aes(x = time, y = count))+
    geom_point()+
    facet_wrap(~item)

#####
#Segmented stuff
time <-  balloon_tbl$time
count <- balloon_tbl$count
plot(time, count)
o<-lm(count~1)
timeRev<- -time
o2<-segmented(o,seg.Z=~timeRev,psi=list(timeRev=c(-100,-300)))
slope(o2)
lines(balloon_tbl$time,fitted(o2),col="blue", lwd = 2)

(xCoords <- as.vector(rev(o2$psi[,2]*-1))) #you have to multiply by -1 here to get it back to your time
#psi2.timeRev = TIME when it slows down, psi1.timeRev = TIME when it plateaus 

(yCoords <- as.vector(rev(predict(o2, newdata=data.frame(timeRev=o2$psi[,2]))))) #psi2.timeRev = FLUENCY when it slows down, psi1.timeRev = FLUENCY when it plateaus 

