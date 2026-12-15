############################################

###           GOOGLE ANALYTICS            ###

############################################

###install.packages()

rm(list = ls())

library(tidyverse)
library (jsonlite)
library(scales)
library(lubridate)
library(gridExtra)
library(ggrepel)
library(repr)
library(ggplot2)


#####
getwd()
train =  read.csv("C:/Users/DELL/OneDrive/ドキュメント/Desktop/DATA 104 R Programming/train.csv/train.csv")

test =  read.csv("C:/Users/DELL/OneDrive/ドキュメント/Desktop/DATA 104 R Programming/test.csv/test.csv")

head(train)
View(train)


### jsons columns are device, geonetwork, totals, trafficSource


tr_device  = paste("[",paste(train$device, collapse = ","),"]") %>%fromJSON(flatten = T)
tr_geoNetwork  = paste("[",paste(train$geoNetwork, collapse = ","),"]") %>%fromJSON(flatten = T)
tr_totals  = paste("[",paste(train$totals, collapse = ","),"]") %>%fromJSON(flatten = T)
tr_trafficSource  = paste("[",paste(train$trafficSource, collapse = ","),"]") %>%fromJSON(flatten = T)

te_device  = paste("[",paste(test$device, collapse = ","),"]") %>%fromJSON(flatten = T)
te_geoNetwork  = paste("[",paste(test$geoNetwork, collapse = ","),"]") %>%fromJSON(flatten = T)
te_totals  = paste("[",paste(test$totals, collapse = ","),"]") %>%fromJSON(flatten = T)
te_trafficSource  = paste("[",paste(test$trafficSource, collapse = ","),"]") %>%fromJSON(flatten = T)


#### Combine  Train
train = train%>% cbind(tr_device,tr_geoNetwork,tr_totals,tr_trafficSource)%>%
  select(-device, -geoNetwork, -totals, -trafficSource)

#### Combine Test
test = test%>% cbind(te_device,te_geoNetwork,te_totals,te_trafficSource)%>%
  select(-device, -geoNetwork, -totals, -trafficSource)
### remove unwanted file


rm(tr_device,tr_geoNetwork,tr_totals,tr_trafficSource)

rm(te_device,te_geoNetwork,te_totals,te_trafficSource)


#### conevrting character data into factor 

factorVars = c("channelGrouping","browser","operatingSystem","deviceCategory","country")

train[, factorVars] = lapply(train[, factorVars], as.factor)
test[, factorVars] = lapply(test[, factorVars], as.factor)

### convert the date into format

train$date = ymd(train$date)
test$date = ymd(test$date)

#### Converting char into numerical data
numVars = c("visits","hits","bounces","pageviews","newVisits")

train[, numVars] = lapply(train[,numVars], as.integer)
train$transactionRevenue = as.numeric(train$transactionRevenue)
test[, numVars] = lapply(test[,numVars], as.integer)

#### Converting visist start time to posixct wrt 1970...

train$visitStartTime = as.POSIXct(train$visitStartTime,tz = "UTC", origin = "1970-01-01")
test$visitStartTime = as.POSIXct(test$visitStartTime,tz = "UTC", origin = "1970-01-01")
##############

#####EDA

glimpse(train)

n_distinct(train$sessionId)

train%>% count(sessionId)%>% filter(n==2) %>% summarise(sum(n))


dim(test)

setdiff(names(train),names(test))

#### Missisng data
summary(train)

options(repr.plot.height = 5)
NAcol = which(colSums(is.na(train))>0)
NAcount = sort(colSums(sapply(train[NAcol], is.na)), decreasing = T)
NADF = data.frame(variable = names(NAcount), missing = NAcount)
NADF$PctMissing = round((NADF$missing/nrow(train)*100),1)
NADF %>% ggplot(aes(x= reorder(variable, PctMissing), y = PctMissing))+
  geom_bar(stat="identity", fill = "yellow")+coord_flip(y =c(0,110))+
  labs(x= "", y = "Percentage Missing")+
  geom_text(aes(label =paste0(NADF$PctMissing, "%"), hjust = 0.01))

#### for transactionrevenue which variable is more important

### misssing transaction = 0 

train$transactionRevenue[is.na(train$transactionRevenue)]= 0

y = train$transactionRevenue
train$transactionRevenue=train$transactionRevenue/1000000

train%>%
  filter(transactionRevenue>0)%>%
  summarize("number of transaction" = n(), "total revenues train set" = sum(transactionRevenue) )

range(train%>%select(transactionRevenue)%>% filter(transactionRevenue !=0))


options(regr.plot.height = 4)
train%>% filter(transactionRevenue>0 & transactionRevenue<1000)%>%
  ggplot(aes(x = transactionRevenue))+geom_histogram(fill = "blue", binwidth = 10)

range(train$date)
range(test$date)


options(repr.plot.height = 6)
d1 = train%>%group_by(date)%>%summarise(dailySessions = n())%>%
  ggplot(aes(x = date , y = dailySessions))+geom_line(col = "blue")
d2 = train%>% group_by(date)%>%summarise(dailyRevenue = sum(transactionRevenue))%>%
  ggplot(aes(x= date, y = dailyRevenue))+geom_line(col= "blue")

grid.arrange(d1,d2)


#### Sessions , Revenue by workday

train$weekday = wday(train$date, label = T)
test$weekday = wday(test$date, label = T)
str(train$weekday)

plotSessions = function(dataframe, factorVariable, topN= 10){
  var_col = enquo(factorVariable)
  dataframe%>%count(!!var_col)%>%top_n(topN, wt = n)%>%
    ggplot(aes_(x= var_col, y=~n, fill= var_col))+geom_bar(stat = "identity")
}

plotRevenue = function(dataframe, factorVariable, topN = 10){
  var_col = enquo(factorVariable)
  dataframe%>%group_by(!!var_col)%>% summarise(rev = sum(transactionRevenue))%>%
    filter(rev>0)%>%top_n(topN, wt = rev)%>% ungroup()%>%
    ggplot(aes_(x= var_col, y =~rev, fill = var_col))+geom_bar(stat ="identity")
}

options(repr.plot.height = 6)
w1 = plotSessions(train, weekday)
w2 = plotRevenue(train, weekday)
grid.arrange(w1,w2)


train$month = month(train$date,label = T)
test$month = month(test$date,label = T)

options(repr.plot.height = 6)
m1 = plotSessions(train, month,12)
m2 = plotRevenue(train, month, 12)
grid.arrange(m1,m2)


### channel grouping and sources, medium 

options(repr.plot.height = 8)

sessionOrder = train%>%count(channelGrouping)%>%top_n(10,wt = n)%>% arrange(desc(n))
sessionOrder = sessionOrder$channelGrouping

c1 = plotSessions(train, channelGrouping)
c2 = plotRevenue(train, channelGrouping)

grid.arrange(c1,c2)


options(repr.plot.height = 5)
d1 = plotSessions(train, deviceCategory)
d2 = plotRevenue(train, deviceCategory)

grid.arrange(d1,d2)