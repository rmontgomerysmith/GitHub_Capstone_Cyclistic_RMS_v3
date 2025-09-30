# Coursera Data Analytics, Capstone Project
# Following Coursera's case study instructions for RStudio

# ============================================================================
### Install and load packages
# ============================================================================

install.packages("tidyverse")
install.packages("rmarkdown")
install.packages("imager")
install.packages("Rtools")
library(tidyverse)
library(conflicted)
library(lubridate)
library(dplyr)

install.packages("Rtools4")
library(Rtools)

# Per instructions, set dplyr::filter and dplyr::lag as the default choices
conflict_prefer("filter", "dplyr")
conflict_prefer("lag", "dplyr")

library(rmarkdown)
library(imager)
library(ggplot2)
library(ggmap)
ggmap::register_google("AIzaSyBgO0TXB4Nqndzb_yo0-6dMr60DaIo-PN4")

# ===========================================================================
### Import data
# ===========================================================================

# Collecting data from https://divvy-tripdata.s3.amazonaws.com/index.html

# Collecting 12 months starting February 2023 ending January 2024

# Importing to RStudio
tripdata_m02_2023 <- read_csv("2023_02_tripdata.csv")
tripdata_m03_2023 <- read_csv("2023_03_tripdata.csv")
tripdata_m04_2023 <- read_csv("2023_04_tripdata.csv")
tripdata_m05_2023 <- read_csv("2023_05_tripdata.csv")
tripdata_m06_2023 <- read_csv("2023_06_tripdata.csv")
tripdata_m07_2023 <- read_csv("2023_07_tripdata.csv")
tripdata_m08_2023 <- read_csv("2023_08_tripdata.csv")
tripdata_m09_2023 <- read_csv("2023_09_tripdata.csv")
tripdata_m10_2023 <- read_csv("2023_10_tripdata.csv")
tripdata_m11_2023 <- read_csv("2023_11_tripdata.csv")
tripdata_m12_2023 <- read_csv("2023_12_tripdata.csv")
tripdata_m01_2024 <- read_csv("2024_01_tripdata.csv")


## Observations - all files returned the below notification

# ── Column specification ───────────────────────────────────────────────────────────────────────
# Delimiter: ","
# chr  (7): ride_id, rideable_type, start_station_name, start_station_id, end_station_name, e...
# dbl  (4): start_lat, start_lng, end_lat, end_lng
# dttm (2): started_at, ended_at

# all have 13 columns/variables

## After importing, View, glimpse and describe potential problems with data 

# =========== Feb 2023
glimpse(tripdata_m02_2023) # dimensions 190,445 x 13
View(tripdata_m02_2023) # Station IDs are not consistent
trip_data_m02_2023 %>% 
  count(sum(n_distinct(start_station_name))) # 974 start_station_name values

table(tripdata_m02_2023$rideable_type)
# classic_bike   docked_bike electric_bike 
# 89888          2195         98362

# ============= March 2023
glimpse(tripdata_m03_2023) # dimensions 258,678 x 13
View(tripdata_m03_2023) # Station IDs are not consistent

tripdata_m03_2023 %>% 
  count(sum(n_distinct(start_station_name))) # 989 start_station_name values

table(tripdata_m03_2023$rideable_type)
# classic_bike   docked_bike electric_bike 
# 107083          3020        148575 

# ================ April 2023
glimpse(tripdata_m04_2023) # dimensions 426,590 x 13
View(tripdata_m04_2023) # missing station names or station IDs; lng and lat are 2 decimal places

tripdata_m04_2023 %>% 
  count(sum(n_distinct(start_station_name))) # 1070 start_station_name values

table(tripdata_m04_2023$rideable_type)
# classic_bike   docked_bike electric_bike 
# 169738          8887        247965

# =============== May 2023
glimpse(tripdata_m05_2023) # dimensions 604,827 x 13
View(tripdata_m05_2023) # missing station names and IDs

tripdata_m05_2023 %>% 
  count(sum(n_distinct(start_station_name))) # 1288 start_station_name values

table(tripdata_m05_2023$rideable_type)
#  classic_bike   docked_bike electric_bike 
# 269895         13092        321840

# ====================== June 2023
glimpse(tripdata_m06_2023) # dimensions 719,618 x 13
View(tripdata_m06_2023) # missing station names and IDs; lng and lat are 2 decimal places

tripdata_m06_2023 %>% 
  count(sum(n_distinct(start_station_name))) # 1273 start_station_name values

table(tripdata_m06_2023$rideable_type)
# classic_bike   docked_bike electric_bike 
# 313546         14974        391098

# ================= July 2023
glimpse(tripdata_m07_2023) # dimensions 767,650 x 13
View(tripdata_m07_2023) # inconsistent station IDs

tripdata_m07_2023 %>% 
  count(sum(n_distinct(start_station_name))) # 1254 start_station_name values

table(tripdata_m07_2023$rideable_type)
# classic_bike   docked_bike electric_bike 
# 362130         18424        387096

# ================== Aug 2023
glimpse(tripdata_m08_2023) # dimensions 771,693 x 13
View(tripdata_m08_2023) # different types of rideable_type

tripdata_m08_2023 %>% 
  count(sum(n_distinct(start_station_name))) # 1269 start_station_name values

table(tripdata_m08_2023$rideable_type)
# classic_bike   docked_bike electric_bike 
# 362130         18424        387096

# =================== Sept 2023
glimpse(tripdata_m09_2023) # dimensions 666,371 x 13
View(tripdata_m09_2023) # different types of rideable_type

tripdata_m09_2023 %>% 
  count(sum(n_distinct(start_station_name))) # 1269 start_station_name values

table(tripdata_m09_2023$rideable_type)
#  classic_bike electric_bike 
# 347372        318999
# *No record of docked bikes this month*

# ================ October 2023
glimpse(tripdata_m10_2023) # dimensions 537,113 x 13
View(tripdata_m10_2023) # inconsistent station IDs

tripdata_m10_2023 %>% 
  count(sum(n_distinct(start_station_name))) # 1190 start_station_name values

table(tripdata_m10_2023$rideable_type)
#  classic_bike electric_bike 
# 268363        268750
# *No record of docked bikes this month*

# ================ Nov 2023
glimpse(tripdata_m11_2023) # dimensions 362,518 x 13
View(tripdata_m11_2023) # inconsistent station IDs

tripdata_m11_2023 %>% 
  count(sum(n_distinct(start_station_name))) # 1141 start_station_name values

table(tripdata_m11_2023$rideable_type)
#  classic_bike electric_bike 
# 176157        186361
# *No record of docked bikes this month*

# ============== Dec 2023
glimpse(tripdata_m12_2023) # dimensions 244,073 x 13
View(tripdata_m12_2023) # missing station names, IDs, and the lat and lng are specific only to 2 decimals

tripdata_m12_2023 %>% 
  count(sum(n_distinct(start_station_name))) # 1101 start_station_name values

table(tripdata_m12_2023$rideable_type)
# classic_bike electric_bike 
# 104584        119489

# =============== Jan 2024
glimpse(tripdata_m01_2024) # dimensions 144,873 x 13
View(tripdata_m01_2024) # inconsistent station IDs

tripdata_m01_2024 %>% 
  count(sum(n_distinct(start_station_name))) # 1000 start_station_name values

table(tripdata_m01_2024$rideable_type)
#  classic_bike electric_bike 
# 76525         68348


# observations
sum(190445 + 258678+ 426590 + 604827 + 719618 +
      767650 + 771693 + 666371 + 537113 + 362518 + 224073 + 144873) # sum is 5674449

## More observations:
# there are multiple values for rideable_type
# not all months include docked_bike for rideable_type
# station IDs have varying numbers of characters
# longitude and latitude numbers for some files only go to 2 decimal places
# sum of observations is 5,674,449
# more stat_station_names than in introductory info for project

# ===========================================================================
###  Clean and Combine Data to Prepare for Analysis
# ===========================================================================

## Convert ride_id and rideable_type to character so that they can stack correctly
tripdata_m02_2023 <- mutate(tripdata_m02_2023, ride_id = as.character(ride_id)
                            ,rideable_type = as.character(rideable_type))
tripdata_m03_2023 <- mutate(tripdata_m03_2023, ride_id = as.character(ride_id)
                            ,rideable_type = as.character(rideable_type))
tripdata_m04_2023 <- mutate(tripdata_m04_2023, ride_id = as.character(ride_id)
                            ,rideable_type = as.character(rideable_type))
tripdata_m05_2023 <- mutate(tripdata_m05_2023, ride_id = as.character(ride_id)
                            ,rideable_type = as.character(rideable_type))
tripdata_m06_2023 <- mutate(tripdata_m06_2023, ride_id = as.character(ride_id)
                            ,rideable_type = as.character(rideable_type))
tripdata_m07_2023 <- mutate(tripdata_m07_2023, ride_id = as.character(ride_id)
                            ,rideable_type = as.character(rideable_type))
tripdata_m08_2023 <- mutate(tripdata_m08_2023, ride_id = as.character(ride_id)
                            ,rideable_type = as.character(rideable_type))
tripdata_m09_2023 <- mutate(tripdata_m09_2023, ride_id = as.character(ride_id)
                            ,rideable_type = as.character(rideable_type))
tripdata_m10_2023 <- mutate(tripdata_m10_2023, ride_id = as.character(ride_id)
                            ,rideable_type = as.character(rideable_type))
tripdata_m11_2023 <- mutate(tripdata_m11_2023, ride_id = as.character(ride_id)
                            ,rideable_type = as.character(rideable_type))
tripdata_m12_2023 <- mutate(tripdata_m12_2023, ride_id = as.character(ride_id)
                            ,rideable_type = as.character(rideable_type))
tripdata_m01_2024 <- mutate(tripdata_m01_2024, ride_id = as.character(ride_id)
                            ,rideable_type = as.character(rideable_type))

## Stack individual month's data frames into one big data frame
all_trips <- bind_rows(tripdata_m02_2023
                       , tripdata_m03_2023
                       , tripdata_m04_2023
                       , tripdata_m05_2023
                       , tripdata_m06_2023
                       , tripdata_m07_2023
                       , tripdata_m08_2023
                       , tripdata_m09_2023
                       , tripdata_m10_2023
                       , tripdata_m11_2023
                       , tripdata_m12_2023
                       , tripdata_m01_2024)

## Remove lat, long, as this data was dropped (beginning in 2020 per course instructions)
all_trips_v1 <- all_trips %>%
  select(-c(start_lat, start_lng, end_lat, end_lng))

# ===========================================================================
### Clean up and Add data to prepare for analysis
# ===========================================================================

# Inspect the new table that has been created

# 1. See list of column names
colnames(all_trips_v1)
# [1] "ride_id"            "rideable_type"      "started_at"         "ended_at"          
# [5] "start_station_name" "start_station_id"   "end_station_name"   "end_station_id"    
# [9] "member_casual" 

# 2. How many rows are in data frame? 5,674,449
nrow(all_trips_v1)

# 3. Dimensions of data frame? 5764449 x 9
dim(all_trips_v1) 

# 4. See the first 6 rows of data frame. Also tail(all_trips_v1)
head(all_trips_v1) 
tail(all_trips_v1)

# 5. See list of columns and data types (numeric, character, etc)
str(all_trips_v1) 

# 6. Statistical summary of data. Mainly for numerics
summary(all_trips_v1) 

#========================================================================
# There are a few problems we will need to fix:
#========================================================================

# (Problem 1) In the "member_casual" column, there are two names for members ("member" and
# "Subscriber") and two names for casual riders ("Customer" and "casual"). We will need to
# consolidate that from four to two labels.

# Begin by seeing how many observations fall under each usertype
table(all_trips_v1$member_casual) # only casual (2043631) and member (3630818) appear
sum(2043631 + 3630818) # total 5674449 matches total observations

# (Problem 2) The data can only be aggregated at the ride-level, which is too granular. We will want to
# add some additional columns of data -- such as day, month, year -- that provide additional
# opportunities to aggregate the data.

# Add columns that list the date, month, day, and year of each ride
# This will allow us to aggregate ride data for each month, day, or year ... before completing
# these operations we could only aggregate at the ride level
# https://www.statmethods.net/input/dates.html more on date formats in R found at that link
all_trips_v1$date <- as.Date(all_trips_v1$started_at) #The default format is yyyy-mm-dd
all_trips_v1$month <- format(as.Date(all_trips_v1$date), "%m")
all_trips_v1$day <- format(as.Date(all_trips_v1$date), "%d")
all_trips_v1$year <- format(as.Date(all_trips_v1$date), "%Y")
all_trips_v1$day_of_week <- format(as.Date(all_trips_v1$date), "%A")

# (Problem 3) We will want to add a calculated field for length of ride since the 2020Q1 data did not have
# the "tripduration" column. We will add "ride_length" to the entire dataframe for consistency.

# Add a "ride_length" calculation to all_trips_v1 (in seconds)
# https://stat.ethz.ch/R-manual/R-devel/library/base/html/difftime.html

all_trips_v1$ride_length <- difftime(all_trips_v1$ended_at,all_trips_v1$started_at)
# Inspect the structure of the columns
str(all_trips_v1)

# (Problem 4) There are some rides where ride_length shows up as negative, including several hundred
# rides where Divvy took bikes out of circulation for Quality Control reasons. We will want to
# delete these rides.

# Convert "ride_length" from Factor to numeric so we can run calculations on the data
is.factor(all_trips_v1$ride_length) # FALSE

all_trips_v1$ride_length <- as.numeric(as.character(all_trips_v1$ride_length))

is.numeric(all_trips_v1$ride_length) # TRUE

# Remove "bad" data
# The dataframe includes a few hundred entries when bikes were taken out of docks and
# checked for quality by Divvy or ride_length was negative
# We will create a new version of the dataframe (v2) since data is being removed
# https://www.datasciencemadesimple.com/delete-or-drop-rows-in-r-with-conditions-2/

all_trips_v2 <- all_trips_v1[!(all_trips_v1$start_station_name == "HQ QR" | all_trips_v1$ride_length<0),]

# =====================================
# STEP 4: CONDUCT DESCRIPTIVE ANALYSIS
# =====================================
# Descriptive analysis on ride_length (all figures in seconds)
mean(all_trips_v2$ride_length) #straight average (total ride length / rides)
median(all_trips_v2$ride_length) #midpoint number in the ascending array of ride lengths
max(all_trips_v2$ride_length) #longest ride
min(all_trips_v2$ride_length) #shortest ride

# some of the above return NA 
summary(all_trips_v2$ride_length)
#   Min. 1st Qu.  Median    Mean 3rd Qu.    Max.    NA's 
#      0     334     584    1161    1042 5909344  868001
# lots of NA's; should I remove?
(868001 / 5674449) # 0.152966 or 15% of entries

# Which columns have NA?
colnames(all_trips_v2)[colSums(is.na(all_trips_v2)) > 0]
# All 13 columns have at least one value of NA
# I say remove all NA since I can't do any mathematical operations with NA
all_trips_v3 <- na.omit(all_trips_v2)
glimpse(all_trips_v3) # dims 4297280 x 15
(5674449 - 4297280) # removed 1,377,169 entries

all_trips_v3 %>% 
  count(sum(n_distinct(start_station_name))) # 1541 start_station_name values x 4297280

mean(all_trips_v3$ride_length) # 961.4831
median(all_trips_v3$ride_length) # 590
max(all_trips_v3$ride_length) # 728178
min(all_trips_v3$ride_length) # 0

table(all_trips_v3$day_of_week)
# Sunday is least active day 
# Sunday    Monday   Tuesday Wednesday  Thursday    Friday  Saturday 
# 554501    558710    619492    636102    651267    622069    655139 

table(all_trips_v3$day_of_week, all_trips_v3$member_casual)
#           # casual member
# Sunday    # 251675 302826
# Monday    # 174076 384634
# Tuesday   # 178942 440550
# Wednesday # 181959 454143
# Thursday  # 198472 452795
# Friday    # 226513 395556
# Saturday  # 308292 346847

summary(all_trips_v3)

#====== Compare rides of each type of user 
aggregate(all_trips_v3$ride_length ~ all_trips_v3$member_casual, FUN = mean)
# casual mean = 1380.5787, member mean = 732.1295
1380.5787 / 60 # divide the mean time in 60 seconds to get minutes = 23.00964 mins
732.1295 / 60 # 12.20216 avg minutes for members

aggregate(all_trips_v3$ride_length ~ all_trips_v3$member_casual, FUN = median)
# casual median = 767, member median = 518
767 / 60 # 12.7833
518 / 60 #  8.6333

aggregate(all_trips_v3$ride_length ~ all_trips_v3$member_casual, FUN = max)
# casual max = 728178, member max = 89850

aggregate(all_trips_v3$ride_length ~ all_trips_v3$member_casual, FUN = min)
# casual min = 0, member min = 0

## See the average ride time by each day for members vs casual users
aggregate(all_trips_v3$ride_length ~ all_trips_v3$member_casual + all_trips_v3$day_of_week,
          FUN = mean)
# casual                   Sunday                1596.9738
# member                   Sunday                 819.6140
# casual                   Monday                1357.8542
# member                   Monday                 697.2265
# casual                  Tuesday                1238.5115
# member                  Tuesday                 705.5671
# casual                Wednesday                1180.9315
# member                Wednesday                 702.0763
# casual                 Thursday                1203.0622
# member                 Thursday                 699.1167
# casual                   Friday                1343.6595
# member                   Friday                 725.2013
# casual                 Saturday                1558.4578
# member                 Saturday                 818.5402

# member average ride time for M-F
(697.2265 + 705.5671 + 702.0763 + 699.1167 + 725.2013)/5
## 705.8376 seconds
705.8376/60
## 11.76396 minutes
# casual average ride time for M-F
(1357.8542 + 1238.5115 + 1180.9315 + 1203.0622 + 1343.6595)/5
## 1264.804 seconds
1264.804/60
## 21.08007 minutes

# Member Sunday 819.6140, followed by Saturday 818.5402
(819.614 + 818.5402)/2
## 819.0771 seconds average
819.0771/60
## 13.65 minutes

# Casual Sunday 1596.9738 longest day, followed by Saturday at 1558.4578
(1596.9738 + 1558.4578)/2
## 1577.716 seconds average
1577.716/60
## 26.29527

# both groups rode the longest duration on the weekends

## Notice that the days of the week are out of order. Let's fix that.
all_trips_v3$day_of_week <- ordered(all_trips_v3$day_of_week, levels=c("Sunday", "Monday",
                                                                       "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday"))
# run again
aggregate(all_trips_v3$ride_length ~ all_trips_v3$member_casual + all_trips_v3$day_of_week,
          FUN = mean)
# Days are fixed

# === For visual 4, or another visual === ride length per month
aggregate(all_trips_v3$ride_length ~ all_trips_v3$member_casual + all_trips_v3$month,
          FUN = mean)


## analyze ridership data by type and weekday
all_trips_v3 %>%
  mutate(weekday = wday(started_at, label = TRUE)) %>% #creates weekday field using wday()
  group_by(member_casual, weekday) %>% #  by usertype and weekday
  summarise(number_of_rides = n() #calculates the number of rides and average duration
            ,average_duration = mean(ride_length)) %>% # calculates the average duration
  arrange(member_casual, weekday) # sorts

# ======================================================
## Visualizations 
# ======================================================

## ====== (1) Pie chart.  

# the pie chart is only to show a breakdown of total rides by member_casual status
# Find total number of rides, and then number of rides by member_casual status
# all_trips_v3 has 4,297,280 observations

n_distinct(all_trips_v3$member_casual)
table(all_trips_v3$member_casual)
# casual = 1519929, member = 2777351
sum(1519929 + 2777351) # sum is 4,297,280; matches above

# casual = 1519929, member = 2777351

1519929 / 4297280 # = 0.3536956
2777351 / 4297280 # = 0.6463044
.3547 + .6463 # = 1.00


## === code for pie chart

slices <- c(.3547, .6463)
lbls <- c("Casual", "Member")
pct <- round(slices/sum(slices)*100)
lbls <- paste(lbls, pct)
lbls <- paste(lbls, "%", sep=" ")
pie(slices, labels = lbls, col=c("purple", "orange"), 
    main = "A Breakdown of ~4.3M Cyclistic Rides by Category")

# needs subtitle and caption; or total rides info in the middle like a doughnut
# Casual riders made 1,519,929 rides last year, which was 35.47% of all Cyclistic rides.
# In contrast, Members made 2,777,351 rides last year, or 64.63.
# Every time a Casual rider uses a Cyclistic bike, there may be an opportunity to convert.


## ====== (2) Let's visualize the number of rides by rider type

all_trips_v3 %>%
  mutate(weekday = wday(started_at, label = TRUE)) %>%
  group_by(member_casual, weekday) %>%
  summarise(number_of_rides = n()
            ,average_duration = mean(ride_length)) %>%
  arrange(member_casual, weekday) %>%
  ggplot(aes(x = weekday, y = number_of_rides, fill = member_casual)) +
  geom_col(position = "dodge") +
  scale_y_continuous(name = "Number of Rides", breaks = seq(50000, 500000, by = 100000)) +
  scale_fill_manual(values = c("purple", "orange")) +
  labs(x = "Day of the Week",
       title="Number of Rides per Day by User: Casual vs. Member", 
       subtitle="Casual ridership increases on weekends. Members ride more during the week."
       , caption="Source: https://divvy-tripdata.s3.amazonaws.com/index.html") 


## ====== (3) Let's create a visualization for average duration

all_trips_v3 %>%
  mutate(weekday = wday(started_at, label = TRUE)) %>%
  group_by(member_casual, weekday) %>%
  summarise(number_of_rides = n()
            ,average_duration = mean(ride_length / 60)) %>%
  arrange(member_casual, weekday) %>%
  ggplot(aes(x = weekday, y = average_duration, fill = member_casual)) +
  geom_col(position = "dodge") +
  scale_y_continuous(name = "Average Ride Length in minutes", breaks = seq(5, 30, by = 5)) +
  scale_fill_manual(values = c("purple", "orange")) +
  labs(x = "Day of the Week",
       title="Average Ride Duration per Day by User: Casual vs. Member", 
       subtitle="Casual riders tend to ride for longer durations"
       , caption="Source: https://divvy-tripdata.s3.amazonaws.com/index.html")

## ====== (4) Visual for number of rides by month

# DECEMBER 1
# average temperatures for Chicago in 2023 - 2024
# make a chart/visual
# source https://www.bing.com/search?q=average+temperature+in+chicago+illinois+in+2023+by+month
# &qs=GS&pq=average+temperature+in+chicago+illinois+in+2023&sk=GS1&sc=10-47&cvid=9C95EE8EB9BB42FF8B242210C7988882&FORM=QBRE&sp=2&lq=0

# new df with attractions

#new df with temps
chi_avg_temp_v4 <- data.frame(
  Month = c("1", "2", "3", "4", "5", "6", "7",
                 "8", "9", "10", "11", "12"),
  month.name = c("February 2023", "March 2023", "April 2023", "May 2023", 
                 "June 2023", "July 2023", "August 2023", "September 2023",
                 "October 2023", "November 2023", "December 2023", "January 2024"),
  avg_high_temp = c(35, 47, 59, 70, 80, 84, 82, 76, 63, 50, 37, 32),
  avg_low_temp = c(19, 29, 39, 50, 60, 64, 63, 56, 44, 33, 22, 17 ))



# December 6
attach(chi_avg_temp_v3)
plot(Month, avg_high_temp, main="Average High Temperature in Chicago from 02/2023 to 01/2024",
     xlab="Month", ylab="Avg. High Temp", pch=19) # something to work with

# December 13
attach(chi_avg_temp_v4)
plot(Month, avg_high_temp, type = "l", col = "red", 
     main="Average High Temperatures in Chicago from 02.2023 to 01.2024",
     xlim = c(1, 12),
     xlab="Month, starting 02.2023 and ending 01.2024", ylab="Avg. High Temp", pch=19) +
  text(x = 3, y = 65,"59F, April 2023" ) +
  text(x = 9, y = 68, "60F, October 2023") +
  points(Month, avg_high_temp,          # Coordinates
            pch = 21,      # Symbol
            cex = 2,       # Size of the symbol
            bg = "purple",  # Background color of the symbol
            col = "orange",  # Border color of the symbol
            lwd = 3)

# https://r-coder.com/line-graph-r/#:~:text=A%20line%20chart%20can%20be%20created%20in%20base%20R%20with
  


ggplot(data=chi_avg_temp) +
  geom_bar(mapping=aes(x=Month_Year))

ggplot(chi_avg_temp_v2, aes(x=Month_Year, y=Avg_Temp_in_F, fill = High_Low_in_F))+ 
  geom_point() +       
  geom_smooth(method="loess") # No

ggplot(data=chi_avg_temp_v2)+
  geom_bar(mapping=aes(x=Month_Year))+
  facet_wrap(~High_Low_in_F)


# DECEMBER 2
chi_avg_temp_v2 <- data.frame(
  Month_Year = c("February 2023", "February 2023", "March 2023", "March 2023", "April 2023", "April 2023",
                "May 2023", "May 2023", "June 2023", "June 2023", "July 2023", "July 2023", "August 2023",
                 "August 2023", "September 2023", "September 2023", "October 2023", "October 2023", 
                 "November 2023", "November 2023", "December 2023", "December 2023", "January 2024", "January 2024"),
  High_Low_in_F = c("High", "Low", "High", "Low", "High", "Low", "High", "Low", "High", "Low", "High", "Low",
                        "High", "Low", "High", "Low", "High", "Low", "High", "Low", "High", "Low", "High", "Low"),
  Avg_Temp_in_F = c(35, 19, 47, 29, 59, 39, 70, 50, 80, 60, 84, 64, 82, 63, 76, 56, 63, 44, 50, 33, 37, 22, 32, 17))
  

# 35, 19, 47, 29, 59, 39, 70, 50, 80, 60, 84, 64, 82, 63, 76, 56, 63, 44, 50, 33, 37, 22, 32, 17

# must relabel months first
all_trips_months_v1 <- all_trips_months
all_trips_months_v1$month <- format(as.Date(all_trips_months_v1$date), "%b/%Y")
View(all_trips_months_v1)

table(all_trips_months_v1$month)

all_trips_months_v1$month <- ordered(all_trips_months_v1$month, 
                                     levels=c("Feb/2023", "Mar/2023", "Apr/2023", "May/2023", "Jun/2023", "Jul/2023"
                                              , "Aug/2023", "Sep/2023", "Oct/2023", "Nov/2023", "Dec/2023", "Jan/2024"))

table(all_trips_months_v1$month)

table(all_trips_v1$month, all_trips_v1$member_casual)
# casual member
# 01  24460 120413
# 02  43016 147429
# 03  62201 196477
# 04 147285 279305
# 05 234181 370646
# 06 301230 418388
# 07 331358 436292
# 08 311130 460563
# 09 261635 404736
# 10 177071 360042
# 11  98392 264126
# 12  51672 172401

#### 2025.03.02 MARCH
table(all_trips_v3$month, all_trips_v3$member_casual)
# casual member
# 01  17713  96094
# 02  32776 116784
# 03  46792 153655
# 04 110537 213657
# 05 177037 286185
# 06 219803 314962
# 07 245357 328663
# 08 233892 351061
# 09 196962 309670
# 10 130297 273478
# 11  72077 202689
# 12  36686 130453

# Total Member rides = 2,777,351
(96094 + 116784 + 153655 + 213657 + 286185 + 314962 + 328663 + 351061 + 309670 + 273478 +
  202689 + 130453)
# Member Rides April 2023 through October 2023 = 2,077,676
(213657 + 286185 + 314962 + 328663 + 351061 + 309670 + 273478)
# % of total Member rides April - October = 0.7480783
(2077676/2777351)
# 2,777,351 - 2,077,676 = 699,675 rides November - March
# 699675/2777351 = 25.19%

# Total Casual rides = 1,519,929
(17713 + 32776 + 46792 + 110537 + 177037 + 219803 + 245357 + 233892 + 196962 + 130297 + 
    72077 + 36686)
# Casual rides April 2023 through October 2023 = 1,313,885
(110537 + 177037 + 219803 + 245357 + 233892 + 196962 + 130297)
# % of total Casual rides April - October = 0.8644384
(1313885/1519929)
# 1519929 - 1313885 = 206,044 rides November - March
# 206044/1519929 = 13.56%


# reassign desired values
a <- all_trips_months_v1 %>% 
  mutate(month = recode(month
                        , "Feb/2023" = "02.2023"
                        , "Mar/2023" = "03.2023"
                        , "Apr/2023" = "04.2023"
                        , "May/2023" = "05.2023"
                        , "Jun/2023" = "06.2023"
                        , "Jul/2023" = "07.2023"
                        , "Aug/2023" = "08.2023"
                        , "Sep/2023" = "09.2023"
                        , "Oct/2023" = "10.2023"
                        , "Nov/2023" = "11.2023"
                        , "Dec/2023" = "12.2023"
                        , "Jan/2024" = "01.2024"))

glimpse(a)
table(a$month, a$member_casual)

## === Visual 4: rides per month

a %>%
  mutate(weekday = wday(started_at, label = TRUE)) %>%
  group_by(member_casual, month) %>%
  summarise(number_of_rides = n()
            ,average_duration = mean(ride_length)) %>%
  arrange(member_casual, month) %>%
  ggplot(aes(x = month, y = number_of_rides, fill = member_casual)) +
  geom_col(position = "dodge") +
  scale_y_continuous(name = "Number of Rides per Month", breaks = seq(50000, 500000, by = 100000)) +
  scale_fill_manual(values = c("purple", "orange")) +
  labs(x = "Month",
       title="Which months were most popular for Cyclistic riders?", 
       subtitle="The warmer months had the most activity. Ridership dropped in the colder months."
       , caption="Source: https://divvy-tripdata.s3.amazonaws.com/index.html") +
  theme(axis.text.x = element_text(angle = 45, vjust = 0.5, hjust = 0.25))

# April through October saw an increase in all rides. 
# Member rides April - October 
#### 279305 + 370646 + 418388 + 436292 + 460563 + 404736 + 360042 = 2,729,972
279305 + 370646 + 418388 + 436292 + 460563 + 404736 + 360042
# Casual ridership was over a 100,000 rides in each of these months
# The 5 months including February 2023 , March 2023, # November 2023, December 2023, and January 2024 was below 100,000.
# January 2024 was the month with the lowest rides for both types of riders


## ====== (5) Average Ride duration by per month by user

# create one for peak season; compare months
# average ride length by month
# fix axes labels, add title, reorder months - January 2024 needs to go last
# we moved days around earlier; we need to move months around because of January 2024
all_trips_months <- all_trips_v3

all_trips_months$month <- ordered(all_trips_months$month, 
                                  levels=c("02", "03", "04", "05", "06", "07"
                                           , "08", "09", "10", "11", "12", "01"))
# solid moves

all_trips_months %>%
  group_by(member_casual, month) %>%
  summarise(number_of_rides = n()
            ,average_duration = mean(ride_length / 60)) %>%
  arrange(member_casual, month) %>%
  ggplot(aes(x = month, y = average_duration, fill = member_casual)) +
  geom_col(position = "dodge") +
  scale_y_continuous(name = "Average Ride Duration (minutes)") +
  scale_fill_manual(values = c("purple", "orange")) +
  labs(x = "Feb. 2023 through Jan. 2024",
       title="Which months did Cyclistic users ride for the longest amount of time?", 
       subtitle="Ride duration increased April through October."
       , caption="Source: https://divvy-tripdata.s3.amazonaws.com/index.html")

# What is the avg ride duration per month?
# Members tend to use the bikes for the same amount of time

#=================================================
# STEP 5: EXPORT SUMMARY FILE FOR FURTHER ANALYSIS
#=================================================
# Create a csv file that we will visualize in Excel, Tableau, or my presentation software
# N.B.: This file location is for a Mac. If you are working on a PC, change the file location
# accordingly (most likely "C:\Users\YOUR_USERNAME\Desktop\...") to export the data. You can
# read more here: https://datatofish.com/export-dataframe-to-csv-in-r/
counts <- aggregate(all_trips_v3$ride_length ~ all_trips_v3$member_casual +
                      all_trips_v3$day_of_week, FUN = mean)

View(counts)
write.csv(counts, file = 'avg_ride_length.csv')


# =======================================================
# Additional Visuals - Maps of frequent starting stations
# =======================================================

#======== Popular Starting Stations for Casual Riders, and Chicago Attractions

## == Frequency of Casual start_station_name, start_lat, start_lng
casual_lat_lng <- casual %>% 
  select(c(start_station_name, start_lat, start_lng)) # 1519690 x 3

casual_lat_lng_z <- na.omit(casual_lat_lng) # observations didn't change 1519690 x 3

casual_lat_lng_a <- casual_lat_lng %>%
  group_by(start_station_name) %>% 
  count(start_station_name) # in alphabetical order

casual_lat_lng %>%
  group_by(start_station_name) %>% 
  count(start_station_name, sort = TRUE) # in descending order

View(casual_lat_lng)

aggregate(casual_lat_lng$start_lat ~ casual_lat_lng$start_station_name, FUN = mean) # good info
# in alphabetical order

### == inner_join <- inner_join(df1, df2, by = "common_column")

## df1 frequency of starts
casual_lat_lng_a <- casual_lat_lng %>%
  group_by(start_station_name) %>% 
  count(start_station_name) # in alphabetical order
# change column names
colnames(casual_lat_lng_a)[2] <- 'frequency'

## df2 average latitude
casual_lat_lng_b <- aggregate(casual_lat_lng$start_lat ~ casual_lat_lng$start_station_name, FUN = mean)
# change column names
colnames(casual_lat_lng_b)[1] <- 'start_station_name'
colnames(casual_lat_lng_b)[2] <- 'start_lat'

cll_ab <- inner_join(casual_lat_lng_a, casual_lat_lng_b, by = "start_station_name")
View(cll_ab)

## df3 average longitude
casual_lat_lng_c <- aggregate(casual_lat_lng$start_lng ~ casual_lat_lng$start_station_name, FUN = mean)
colnames(casual_lat_lng_c)[1] <- 'start_station_name'
colnames(casual_lat_lng_c)[2] <- 'start_lng'

cll_abc <- inner_join(cll_ab, casual_lat_lng_c, by = "start_station_name") # 1471 x 4

## sort by frequency

cll_abc_1 <- cll_abc[order(cll_abc$frequency, decreasing = TRUE),] # not sorting, has NA
cll_abc_z <- na.omit(cll_abc_1) # 1471 x 4
cll_abc_2 <- cll_abc_z[order(cll_abc_z$frequency, decreasing = TRUE),] # sorting
 
# = Top 25 starting stations for Casual riders
cll_abc_top_25 <- head(cll_abc_2, 25)

# RMarkdown Table for top 10 starting stations - most freq casual start station (mfcss)

mfcss <- data.frame(
  Start_Station = c("Streeter Dr & Grand Ave", "DuSable Lake Shore Dr & Monroe St", 
                    "Michigan Ave & Oak St", "Millenium Park", 
                    "DuSable Lake Shore Dr & North Blvd", "Shedd Aquarium", 
                    "Theater on the Lake", "Dusable Harbor",
                    "Adler Planetarium", "Montrose Harbor"),
  Frequency = c("43,209", "28,599", "21,060", "18,769", "18,760", 
                "16,774", "15,049", "14,515", "11.278", "10,901"),
  Latitude = c(41.89228, 41.88098, 41.90097, 41.88107, 41.91173, 
               41.86724, 41.92625, 41.88697, 41.86610, 41.96396),
  Longitude = c(-87.61206, -87.61677, -87.62376, -87.62410, -87.62682, 
                -87.61542, -87.63088, -87.61282, -87.60729, -87.63820)
)

# RMarkdown Table for top 6 casual starting stations - (mfcss_6)

mfcss_6 <- data.frame(
  Start_Station = c("Streeter Dr & Grand Ave", "DuSable Lake Shore Dr & Monroe St", 
                    "Michigan Ave & Oak St", "Millenium Park", 
                    "DuSable Lake Shore Dr & North Blvd", "Shedd Aquarium"),
  Frequency = c("43,209", "28,599", "21,060", "18,769", "18,760", 
                "16,774"),
  Latitude = c(41.89228, 41.88098, 41.90097, 41.88107, 41.91173, 
               41.86724),
  Longitude = c(-87.61206, -87.61677, -87.62376, -87.62410, -87.62682, 
                -87.61542)
)


# == Get map of Chicago; Vizzie for top 25 start_stations for Casual riders
c_map_2 <- get_map(location = "chicago", zoom = 12)
c_map_3 <- get_map(location = "chicago", zoom = 13)
c_map_4 <- get_map(location = "chicago", zoom = 14)

# error on c_map_5 and c_map_1 because the Google maps Platform server rejected my request
c_map_5 <- get_map(location = "chicago", bbox = c(left = -87.625 - 0.125,
                                                   right = -87.625 + 0.125,
                                                   bottom = 41.875 - 0.10,
                                                   top = 41.875 + 0.10), 
                                          zoom = 15)
c_map_1 <- get_map(location = "chicago", zoom = 11)

## You must enable Billing on the Google Cloud Project at https://console.cloud.google.com/project/_/billing/enable 
## Learn more at https://developers.google.com/maps/gmp-get-started

# use what we got

# Plot with top 25 starting stations

ggmap(c_map_3) +
  geom_point(data = cll_abc_top_25, aes(x = start_lng, y = start_lat), color = "black", 
             shape = 1, size = 4) +
  labs(x = "Longitude", y = "Latitude", 
       title="Where Are the Popular Starting Stations for Casual Riders?", 
       subtitle="Near parks, attractions, and the waterfront"
       , caption="Sources: https://divvy-tripdata.s3.amazonaws.com/index.html, https://mapsplatform.google.com") 

# Plot with top 10 casual starting stations

ggmap(c_map_2) +
  geom_point(data = mfcss, aes(x = Longitude, y = Latitude), color = "black", 
             shape = 1, size = 4) +
  labs(x = "Longitude", y = "Latitude", 
       title="10 Most Frequented Starting Stations for Casual Riders", 
       , caption="Sources: https://divvy-tripdata.s3.amazonaws.com/index.html, https://mapsplatform.google.com"
) 

# Plot with Top 6 casual starting stations
ggmap(c_map_3) +
  geom_point(data = mfcss_6, aes(x = Longitude, y = Latitude), color = "black", 
             shape = 1, size = 4) +
  labs(x = "Longitude", y = "Latitude", 
       title="6 Most Frequented Starting Stations for Casual Riders", 
       , caption="Sources: https://divvy-tripdata.s3.amazonaws.com/index.html, https://mapsplatform.google.com"
  )

ggmap(c_map_3) +
  geom_point(data = mfcss_6, aes(x = Longitude, y = Latitude), color = "purple", 
             shape = 1, size = 1) +
  labs(x = "Longitude", y = "Latitude", 
       title="6 Most Frequented Starting Stations for Casual Riders") +
  annotate("text", x = -87.61206, y = 41.89228, label = "43,209", color = "black") +
  annotate("text", x = -87.61677, y = 41.88098, label = "28,599", color = "darkblue") +
  annotate("text", x = -87.62376, y = 41.90097, label = "21,060", color = "darkblue") +
  annotate("text", x = -87.62410, y = 41.88107, label = "18,769", color = "darkgreen") +
  annotate("text", x = -87.62682, y = 41.91173, label = "18,760", color = "darkgreen") +
  annotate("text", x = -87.61542, y = 41.86724, label = "16,774", color = "darkgreen") 


# With numbers as locations
ggmap(c_map_3) +
  geom_point(data = mfcss_6, aes(x = Longitude, y = Latitude), color = "purple", 
             shape = 1, size = 1) +
  labs(x = "Longitude", y = "Latitude", 
       title="6 Most Frequented Starting Stations for Casual Riders") +
  annotate("text", x = -87.61206, y = 41.89228, label = "1", color = "darkblue", size = 8) +
  annotate("text", x = -87.61677, y = 41.88098, label = "2", color = "darkblue", size = 8) +
  annotate("text", x = -87.62376, y = 41.90097, label = "3", color = "darkblue", size = 8) +
  annotate("text", x = -87.62410, y = 41.88107, label = "4", color = "darkblue", size = 8) +
  annotate("text", x = -87.62682, y = 41.91173, label = "5", color = "darkblue", size = 8) +
  annotate("text", x = -87.61542, y = 41.86724, label = "6", color = "darkblue", size = 8)


# Places of Interest/"Attractions"
# Art Institute of Chicago, Cloud Gate, Grant Park, Lincoln Park Zoo, Navy Pier, Millennium Park
# Art Institute of Chicago: lat = 41.879547; lng = -87.623856
# Cloud Gate: lat = 41.882629; lng = -87.623474
# Wrigley Field: lat = 41.948463; lng = -87.655800
# Shedd Aquarium: lat = 41.867029; lng = -87.613439
# Adler Planetarium: lat = 41.866333; lng = -87.606783
# Millennium Park: lat = 41.882702; lng = -87.619392
# Theater on the Lake: lat = 41.881832; lng = -87.623177
# Grant Park: lat = 41.876465; lng = -87.621887
# Lincoln Park Zoo: lat = 41.925709; lng = -87.633636
# Navy Pier: lat = 41.892654; lng = -87.610168
# Skydeck: lat = 41.878838; lng = -87.636040

# new df with attractions
pop_chi_attr <- data.frame(
  Attraction = c("Art Institute of Chicago", "Cloud Gate", "Wrigley Field", 
                 "Shedd Aquarium", "Adler Planetarium", "Millennium Park", "Theater on the Lake",
                 "Grant Park", "Lincoln Park Zoo", "Navy Pier", "Skydeck"),
  Latitude = c(41.879547, 41.882629, 41.948463, 41.867029, 41.866333, 41.882702, 41.881832,
               41.876465, 41.925709, 41.892654, 41.878838),
  Longitude = c(-87.623856, -87.623474, -87.655800, -87.613439, -87.606783, -87.619392, -87.623177, 
                -87.621887, -87.633636, -87.610168, -87.636040)
)

## MARCH 2025.03.12
# for table
library(knitr)
library(xtable)

## MARCH 2025.03.16 
xtable(pop_chi_attr, caption = NULL, label = "Popular Attractions Near Cyclistic Start Stations"
       , align = "4", digits = NULL,
       display = NULL, auto = FALSE)

# {'''r echo = FALSE, results = 'asis'}
# library(knitr)
# kable (df[1:5, ], caption = "A knitr table")

table(pop_chi_attr)

# For rmarkdown
# {'''r echo = FALSE, results = 'asis'}
# library(knitr)
# kable (pop_chi_attr[1:7, ], caption = "Popular Chicago Attractions")

## == Viz with popular attractions to pair with Casual start_station
ggmap(c_map_3) +
  geom_point(data = pop_chi_attr, aes(x = Longitude, y = Latitude), color = "red", 
             shape = 17, size = 3) +
  labs(x = "Longitude", y = "Latitude", 
       title="Popular Chicago Attactions"
       , caption="Sources: https://wwww.tripadvisor.com, https://www.latlong.net/, 
       https://mapsplatform.google.com") 

## for all the marbles? lol
ggmap(c_map_3) +
  geom_point(data = pop_chi_attr, aes(x = Longitude, y = Latitude), color = "red", 
             shape = 17, size = 3) +
  geom_point(data = cll_abc_top_25, aes(x = start_lng, y = start_lat), color = "black", 
             shape = 1, size = 4) +
  labs(x = "Longitude", y = "Latitude", 
       title="Where Are the Popular Starting Stations for Casual Riders?", 
       subtitle="Near parks, attractions, and the waterfront"
       , caption="Sources: https://divvy-tripdata.s3.amazonaws.com/index.html, https://mapsplatform.google.com") 

# need a legend for above
# combine df's?

pop_chi_attr_1 <- data.frame(
  Name = c("Art Institute of Chicago", "Cloud Gate", "Wrigley Field", 
                 "Shedd Aquarium", "Adler Planetarium", "Millennium Park", "Theater on the Lake",
                 "Grant Park", "Lincoln Park Zoo", "Navy Pier", "Skydeck"),
  Frequency = c(0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0),
  Latitude = c(41.879547, 41.882629, 41.948463, 41.867029, 41.866333, 41.882702, 41.881832,
               41.876465, 41.925709, 41.892654, 41.878838),
  Longitude = c(-87.623856, -87.623474, -87.655800, -87.613439, -87.606783, -87.619392, -87.623177, 
                -87.621887, -87.633636, -87.610168, -87.636040),
  Group = c("Attraction", "Attraction", "Attraction", "Attraction", "Attraction", "Attraction",
            "Attraction" , "Attraction" ,"Attraction" , "Attraction", "Attraction")
)

## === add "Group" column and change column names before binding
cll_abc_top_25_v1 <- mutate(cll_abc_top_25, Group = "Casual Starting Station")
colnames(cll_abc_top_25_v1)[1] <- 'Name'
colnames(cll_abc_top_25_v1)[2] <- 'Frequency'
colnames(cll_abc_top_25_v1)[3] <- 'Latitude'
colnames(cll_abc_top_25_v1)[4] <- 'Longitude'


## === bind rows now that all columns have same name

cas_map_att_ssn <- bind_rows(pop_chi_attr_1, cll_abc_top_25_v1) # SOLID


# == # == this viz with proximity of attractions to Casual Start Stations
ggmap(c_map_3) +
  geom_point(data = cas_map_att_ssn, aes(x = Longitude, y = Latitude, colour=Group, 
              shape=Group),  
             shape = 17, size = 3) + 
  labs(x = "Longitude", y = "Latitude",
    title="Proximity of Attractions to Popular Casual Start Stations") # worked

#======= Final Visual for overlapping Casual Start Stations and Chicago Attractions===
ggmap(c_map_3) + 
  geom_point(data = pop_chi_attr_1, aes(x = Longitude, y = Latitude,
            fill = 'Attraction'), color = "black", 
            shape = 10, size = 4) +
  geom_point(data = cll_abc_top_25_v1, aes(x = Longitude, y = Latitude,
            fill = 'Casual Starting Station'), color = "purple", 
            shape = 17, size = 3) +
  labs(x = "Longitude", y = "Latitude", 
       title="Where Are the Most Popular Casual Starting Stations?", 
       subtitle="Sometimes near Chicago attractions, parks, and the waterfront.", 
       caption="Map source: https://mapsplatform.google.com")


#======== Popular Starting Stations for Members; Chicago Public Transportation

## == Member start_station_name frequency, start_lat, start_lng

member_lat_lng <- member %>% 
  select(c(start_station_name, start_lat, start_lng))  

member_lat_lng_a <- member_lat_lng %>%
  group_by(start_station_name) %>% 
  count(start_station_name) # in alphabetical order


aggregate(member_lat_lng$start_lat ~ member_lat_lng$start_station_name, FUN = mean) # good info
# in alphabetical order

### == inner_join <- inner_join(df1, df2, by = "common_column")
## df1 frequency of starts
member_lat_lng_a <- member_lat_lng %>%
  group_by(start_station_name) %>% 
  count(start_station_name) # in alphabetical order
# change column names
colnames(member_lat_lng_a)[2] <- 'frequency'

## df2 average latitude
member_lat_lng_b <- aggregate(member_lat_lng$start_lat ~ member_lat_lng$start_station_name, FUN = mean)
# change column names
colnames(member_lat_lng_b)[1] <- 'start_station_name'
colnames(member_lat_lng_b)[2] <- 'start_lat'

mll_ab <- inner_join(member_lat_lng_a, member_lat_lng_b, by = "start_station_name")
View(mll_ab)

## df3 average longitude
member_lat_lng_c <- aggregate(member_lat_lng$start_lng ~ member_lat_lng$start_station_name, FUN = mean)
colnames(member_lat_lng_c)[1] <- 'start_station_name'
colnames(member_lat_lng_c)[2] <- 'start_lng'

mll_abc <- inner_join(mll_ab, member_lat_lng_c, by = "start_station_name")

mll_abc_1 <- mll_abc[order(mll_abc$frequency, decreasing = TRUE),] # worked

mll_abc_top_25 <- head(mll_abc_1, 25)

head(mll_abc_top_25_v1)

## RMarkdown Table for top 10 member starting stations - most freq member start station (mfmss)

mfmss <- data.frame(
  Site = c("1", "2", "3", "4", "5", "6", "7", "8", "9", "10"),
  Start_Station = c("Clinton St & Washington Blvd", "Kingsbury St & Kinzie St", 
                    "Clark St & Elm St", "Clinton St & Madison St", 
                    "Wells St & Concord Ln", "Wells St & Elm St", 
                    "University Ave & 57th St", "Loomis St & Lexington St",
                    "Broadway & Barry Ave", "State St & Chicago Ave"),
  Frequency = c("24,239", "24,210", "22,823", "19,249", "19,011", 
                "18,389", "17,475", "17,462", "16,676", "16,264"),
  Latitude = c(41.88339, 41.88918, 41.90293, 41.88259, 41.91209, 
               41.90318, 41.79148, 41.87223, 41.93760, 41.89662),
  Longitude = c(-87.64124, -87.63851, -87.63138, -87.64121, -87.63472, 
                -87.63443, -87.59988, -87.66137, -87.64410, -87.62862)
)

mfmss_a <- head(mll_abc_1, 10)
mfmss_z <- tail(mll_abc_1, 1000)

## RMarkdown Table, Top 6 member starting stations (mfmss_6)
mfmss_6 <- data.frame(
  Site = c("1", "2", "3", "4", "5", "6"),
  Start_Station = c("Clinton St & Washington Blvd", "Kingsbury St & Kinzie St", 
                    "Clark St & Elm St", "Clinton St & Madison St", 
                    "Wells St & Concord Ln", "Wells St & Elm St"),
  Frequency = c("24,239", "24,210", "22,823", "19,249", "19,011", 
                "18,389"),
  Latitude = c(41.88339, 41.88918, 41.90293, 41.88259, 41.91209, 
               41.90318),
  Longitude = c(-87.64124, -87.63851, -87.63138, -87.64121, -87.63472, 
                -87.63443)
)

## Vizzie for most frequent start_stations for Members
ggmap(c_map_3) +
  geom_point(data = mll_abc_top_25, aes(x = start_lng, y = start_lat), color = "black", 
             shape = 1, size = 4) +
  labs(x = "Longitude", y = "Latitude", 
       title="Where do Annual Members Start from the Most?", 
       subtitle="Near River North and ..."
       , caption="Sources: https://divvy-tripdata.s3.amazonaws.com/index.html, https://mapsplatform.google.com") 

## Top 10 most frequent member starting stations (mfmss), 2025.03.19
ggmap(c_map_3) +
  geom_point(data = mfmss, aes(x = Longitude, y = Latitude), color = "black", 
             shape = 1, size = 1) +
  labs(x = "Longitude", y = "Latitude", 
       title="10 Most Frequent Member Starting Stations") +
  annotate("text", x = -87.64124, y = 41.88339, label = "1", color = "darkblue", size = 8) +
  annotate("text", x = -87.63851, y = 41.88918, label = "2", color = "darkblue", size = 8) +
  annotate("text", x = -87.63138, y = 41.90293, label = "3", color = "darkblue", size = 8) +
  annotate("text", x = -87.64121, y = 41.88259, label = "4", color = "darkblue", size = 8) +
  annotate("text", x = -87.63472, y = 41.91209, label = "5", color = "darkblue", size = 8) +
  annotate("text", x = -87.63443, y = 41.90318, label = "6", color = "darkblue", size = 8) +
  annotate("text", x = -87.59988, y = 41.79148, label = "7", color = "darkblue", size = 8) +
  annotate("text", x = -87.66137, y = 41.87223, label = "8", color = "darkblue", size = 8) +
  annotate("text", x = -87.64410, y = 41.93760, label = "9", color = "darkblue", size = 8) +
  annotate("text", x = -87.62862, y = 41.89662, label = "10", color = "darkblue", size = 8) 

## Top 6 most frequent member starting stations (mfmss_6), 2025.03.19
ggmap(c_map_3) +
  geom_point(data = mfmss_6, aes(x = Longitude, y = Latitude), color = "black", 
             shape = 1, size = 1) +
  labs(x = "Longitude", y = "Latitude", 
       title="Top 6 Member Starting Stations") +
  annotate("text", x = -87.64124, y = 41.88339, label = "1", color = "darkblue", size = 8) +
  annotate("text", x = -87.63851, y = 41.88918, label = "2", color = "darkblue", size = 8) +
  annotate("text", x = -87.63138, y = 41.90293, label = "3", color = "darkblue", size = 8) +
  annotate("text", x = -87.64121, y = 41.88259, label = "4", color = "darkblue", size = 8) +
  annotate("text", x = -87.63472, y = 41.91209, label = "5", color = "darkblue", size = 8) +
  annotate("text", x = -87.63443, y = 41.90318, label = "6", color = "darkblue", size = 8)
  
# Various transportation locations in River North District (Brown and Purple Lines of Subway)
# Ogilvie Transportation Center lat = 41.88269; lng = -87.64029
# Chicago Union Station lat = 41.8786; lng = -87.6403
# LaSalle Street Train Station lat = 41.8755; lng = -87.6324
# Chicago Subway Station (Blue Line) lat = 41.896075; lng = -87.655214
# Merchandise Mart Subway Station lat = 41.888675; lng = -87.633966
# Grand Station lat = 41.891665; lng = -87.628021
# Clark/Division Station lat = 41.90392; lng = -87.631412

# 24239 + 19249 = 43488

pub_transit_chi <- data.frame(
  Name = c("Ogilvie Transportation Center", "Chicago Union Station",  
           "LaSalle Street Train Station", "Chicago Subway Station (Blue Line)", 
           "Merchandise Mart Subway Station", "Grand Station",
           "Clark/Division Station"),
  Frequency = c(0, 0, 0, 0, 0, 0, 0),
  Latitude = c(41.88269, 41.8786, 41.8755, 41.896075, 41.888675, 41.891665, 41.90392),
  Longitude = c(-87.64029, -87.6403, -87.6324, -87.655214, -87.633966, -87.628021,-87.631412),
  Group = c("Public Transportation", "Public Transportation", "Public Transportation",
            "Public Transportation", "Public Transportation", "Public Transportation",
            "Public Transportation")
)

kable(pub_transit_chi, caption = "Public Trabsportaion Coordinates")

# Too many columns, so condense above to:
coords_pub_transit_chi <- data.frame(
  Name = c("Ogilvie Transportation Center", "Chicago Union Station", 
           "LaSalle Street Train Station", "Chicago Subway Station (Blue Line)", 
           "Merchandise Mart Subway Station", "Grand Station",
           "Clark/Division Station"),
  Latitude = c(41.88269, 41.8786, 41.8755, 41.896075, 41.888675, 41.891665, 41.90392),
  Longitude = c(-87.64029, -87.6403, -87.6324, -87.655214, -87.633966, -87.628021,-87.631412),
)

# test - had problems condensing
pub_transit_chi_test <- data.frame(
  Name = c("Ogilvie Transportation Center", "Chicago Union Station",  
           "LaSalle Street Train Station", "Chicago Subway Station (Blue Line)", 
           "Merchandise Mart Subway Station", "Grand Station",
           "Clark/Division Station"),
  Frequency = c(0, 0, 0, 0, 0, 0, 0),
  Latitude = c(41.88269, 41.8786, 41.8755, 41.896075, 41.888675, 41.891665, 41.90392),
  Longitude = c(-87.64029, -87.6403, -87.6324, -87.655214, -87.633966, -87.628021,-87.631412),
  Group = c("Public Transportation", "Public Transportation", "Public Transportation",
            "Public Transportation", "Public Transportation", "Public Transportation",
            "Public Transportation")
)
# above works fine; encountered problems eliminating Frequency and Group when condensing

### 2025.03.19 new data frame for visual - not sure how this fits in with work below
sub_station_chic <- data.frame(
  Site = c("A", "B", "C", "D", "E", "F", "G"),
  Station = c("Ogilvie Transportation Center", "Chicago Union Station",  
              "LaSalle Street Train Station", "Chicago Subway Station (Blue Line)", 
              "Merchandise Mart Subway Station", "Grand Station",
              "Clark/Division Station"),
  Latitude = c(41.88269, 41.8786, 41.8755, 41.896075, 41.888675, 41.891665, 41.90392),
  Longitude = c(-87.64029, -87.6403, -87.6324, -87.655214, -87.633966, -87.628021,-87.631412)
)

### visual of just subway stations
ggmap(c_map_3) +
  geom_point(data = sub_station_chic, aes(x = Longitude, y = Latitude), color = "black", 
             shape = 1, size = 1) +
  labs(x = "Longitude", y = "Latitude", 
       title="Chicago River North Area Subway Stations") +
  annotate("text", x = -87.64029, y = 41.88269, label = "A", color = "darkblue", size = 8) +
  annotate("text", x = -87.6403, y = 41.8786, label = "B", color = "darkblue", size = 8) +
  annotate("text", x = -87.6324, y = 41.8755, label = "C", color = "darkblue", size = 8) +
  annotate("text", x = -87.655214, y = 41.896075, label = "D", color = "darkblue", size = 8) +
  annotate("text", x = -87.633966, y = 41.888675, label = "E", color = "darkblue", size = 8) +
  annotate("text", x = -87.628021, y = 41.891665, label = "F", color = "darkblue", size = 8) +
  annotate("text", x = -87.631412, y = 41.90392, label = "G", color = "darkblue", size = 8
) 


#==# Change column names of mll_abc_top_25, and add "Group"
mll_abc_top_25_v1 <- mutate(mll_abc_top_25, Group = "Member Starting Station")
colnames(mll_abc_top_25_v1)[1] <- 'Name'
colnames(mll_abc_top_25_v1)[2] <- 'Frequency'
colnames(mll_abc_top_25_v1)[3] <- 'Latitude'
colnames(mll_abc_top_25_v1)[4] <- 'Longitude'

#==# bind
mem_map_ptr_ssn <- bind_rows(pub_transit_chi, mll_abc_top_25_v1) # SOLID

## Vizzie for most frequent start_stations for Members with Public transportation
ggmap(c_map_3) +
  geom_point(data = pub_transit_chi, aes(x = Longitude, y = Latitude, color = "Public Transportation"), color = "red", 
             shape = 17, size = 3) +
  geom_point(data = mll_abc_top_25_v1, aes(x = Longitude, y = Latitude, color = "Member Starting Station"), color = "black", 
             shape = 1, size = 4) +
  labs(x = "Longitude", y = "Latitude", 
       title="Where are Popular Member Starting Stations?", 
       subtitle="Potentially Near Public Transportation", 
       caption="Sources: https://divvy-tripdata.s3.amazonaws.com/index.html, 
       https://mapsplatform.google.com")  # legend not working

ggmap(c_map_3) + 
  geom_point(data = pub_transit_chi, aes(x = Longitude, y = Latitude,
          color = 'Public Transportation', shape = 'Public Transportation', fill = 'Public Transportation')) +
  geom_point(data = mll_abc_top_25_v1, aes(x = Longitude, y = Latitude,
          color = 'Member Starting Station', shape = 'Member Starting Station', fill = 'Member Starting Station')) +
  xlab("Longitude") + 
  ylab("Latitude") # we're getting somewhere; has legends

ggmap(c_map_3) + 
  geom_point(data = pub_transit_chi, aes(x = Longitude, y = Latitude,
             fill = 'Public Transportation'), color = "red", 
             shape = 17, size = 3) +
  geom_point(data = mll_abc_top_25_v1, aes(x = Longitude, y = Latitude,
            fill = 'Member Starting Station'), color = "black", 
            shape = 1, size = 4) +
  xlab("Longitude") + 
  ylab("Latitude") # fill!!!!! Can we rename 'fill'?

##========= Map overlapping Member start stations and Chicago Pub Transport ====
ggmap(c_map_3) + 
  geom_point(data = pub_transit_chi, aes(x = Longitude, y = Latitude,
             fill = 'Public Transportation'), color = "black", 
             shape = 8, size = 4) +
  geom_point(data = mll_abc_top_25_v1, aes(x = Longitude, y = Latitude,
             fill = 'Member Starting Station'), color = "orange", 
             shape = 17, size = 3) +
labs(x = "Longitude", y = "Latitude", 
     title="Where are the Popular Member Starting Stations?", 
     subtitle="Sometimes Near Public Transportation stops.", 
     caption="Map source: https://mapsplatform.google.com")