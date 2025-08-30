#Loading the package
library(tidyverse)
#Importing the dataset
bike <- read_csv("day.csv",show_col_types=FALSE )
#Converting the dataframe into tibble
bike.tibble <- as_tibble(bike)
bike.tibble
#Dimension of the dataset
dim(bike.tibble)
#Displaying the column names
names(bike.tibble)
#Viewing the summary and structure of the dataset
str(bike.tibble)
summary(bike.tibble)
#Checking the summary of numerical variables
summary(bike$temp)
summary(bike$atemp)
summary(bike$hum)
summary(bike$windspeed)
summary(bike$cnt)
#Converting categorical variables into factors
#Season
bike.tibble$season <- factor(format(bike.tibble$season, format="%A"),
                             levels = c("1","2","3","4"), labels = c("Winter","Spring","Summer","Fall"))
table(bike.tibble$season)
#Year
bike.tibble$yr <- factor(format(bike.tibble$yr, format="%A"),
                         levels = c("0", "1") , labels = c("2011","2012"))
table(bike.tibble$yr)
#Holiday 
bike.tibble$holiday <- factor(format(bike.tibble$holiday, format="%A"),
                              levels = c("0", "1") , labels = c("Working Day","Holiday"))
table(bike.tibble$holiday)
#Month
bike.tibble$mnth <- factor(format(bike.tibble$mnth, format="%A"),
                              levels = c("1", "2","3","4","5","6","7","8","9","10","11","12") , labels = c("Jan","Feb","March","April","May","June","July","Aug","Sept","Oct","Nov","Dec"))
table(bike.tibble$mnth)


bike.tibble$mnth
bike.tibble$mnth <- factor(format(bike.tibble$mnth,format="%A"),
                           levels =c("1","2","3","4","5","6","7","8","9","10","11","12"),labels = c("Jan","Feb","March","April","May","June","July","August","September","October","November","December") )


bike.tibble$mnth <- factor(format(bike.tibble$mnth, format="%A"),
                           levels = c("1", "2","3","4","5","6","7","8","9","10","11","12") ,
                           labels = c("Jan","Feb","March","April","May","June","July","Aug","Sept","Oct","Nov","Dec"))
table(bike.tibble$mnth)

##Barchart for categorical variables 
#Season
ggplot(bike.tibble)+
  aes(x=season,fill=season)+
  geom_bar()
#Season group by year
ggplot(bike.tibble)+
  aes(x=season,fill=yr)+
  geom_bar(position = "dodge")
#Month
ggplot(bike.tibble)+
  aes(x=mnth,fill=mnth)+
  geom_bar()
#month group by year
ggplot(bike.tibble)+
  aes(x=mnth,fill=yr)+
  geom_bar(position = "dodge")

##Scatterplot to visualize relationship between numerical variables
#cnt vs temp
plot <- ggplot(bike.tibble)+
  aes(x=temp,y=cnt)+
  geom_smooth(method=lm)+
  geom_point()
plot
#cnt vs atemp
plot <- ggplot(bike.tibble)+
  aes(x=atemp,y=cnt)+
  geom_smooth(method=lm)+
  geom_point()
plot
#cnt vs windspeed
plot <- ggplot(bike.tibble)+
  aes(x=windspeed,y=cnt)+
  geom_smooth(method=lm)+
  geom_point()
plot
#cnt vs hum
plot <- ggplot(bike.tibble)+
  aes(x=hum,y=cnt)+
  geom_smooth(method=lm)+
  geom_point()
plot

##Regression Analysis
#temp.cnt(Linear regression)
cnt.temp <- lm(cnt~temp, data=bike.tibble)
summary(cnt.temp)

cnt.atemp <- lm(cnt~atemp, data=bike.tibble)
summary(cnt.atemp)

#For multiple regression 
cnt.atemp.temp <- lm(cnt ~ atemp+ temp, data=bike.tibble)
summary(cnt.atemp.temp)
##Adding more numerical variables
cnt.atemp.temp.windspeed <- lm(cnt ~ atemp+ temp + windspeed, data=bike.tibble)
summary(cnt.atemp.temp.windspeed)

cnt.atemp.temp.windspeed.hum <- lm(cnt ~ atemp+ temp + windspeed + hum, data=bike.tibble)
summary(cnt.atemp.temp.windspeed.hum)

##boxplot
ggplot(bike.tibble)+
  aes(x=yr,y=casual,fill = yr)+
  geom_boxplot()

ggplot(bike.tibble)+
  aes(x=yr,y=registered,fill = yr)+
  geom_boxplot()

ggplot(bike.tibble)+
  aes(x=season,y=casual,fill = season)+
  geom_boxplot()


