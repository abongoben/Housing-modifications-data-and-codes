# r_code_SM.R
#
# by Stefan Mendt
#
# project: housing modification
#
# update: 11.02.2025
#
#
#
rm(list=ls(all=TRUE)) # clear workspace

# load r packages
library(readr) # read and unpack csv/zip file
library(weathermetrics) # heat index calculation
library(ggplot2); library(cowplot) # figure
library(pastecs) # descriptive statistic
library(afex); library(emmeans) # mixed-affect model



# set path to project folder TempRH_data_code
project_path <- "/manuscript/TempRH_data_code"

# load data
indoor <- as.data.frame(read_csv(paste0(project_path, "/data/TempRH_data.csv")))

# load functions
source(paste0(project_path, "/r_codes/functions_SM.R"))






# 01 --- prepare data set ####
# correct column types and add data columns
indoor$HeatIndex <- heat.index(t = indoor$Temperature, rh = indoor$RH,
                               temperature.metric = "celsius", output.metric = "celsius", round = 1)


indoor$Date <- as.POSIXct(indoor$Date, format = "%d/%m/%Y", tz =  "UTC")
indoor$DateTime <- as.POSIXct(indoor$Date, format = "%d/%m/%Y") + indoor$Time
indoor$HoursOfDay <- as.numeric(format(indoor$DateTime, format = "%H"))



indoor <- indoor[, c("structure_id", "DateTime", "HoursOfDay", 
                     "Allocation", "Period",
                     "Temperature", "RH", "HeatIndex")]
colnames(indoor)[1] <- "Structure_id"



# delete incomplete cases/rows (cases/rows with NAs)
indoor <- indoor[ which( !(is.na(indoor$"Temperature"))),]



# split indoor by Structure_id and sort rows by DateTime
indoor.indi  <- lapply(split(indoor, indoor$Structure_id), function(x){
    x[order(x$DateTime), ]
})  


# check period of data collection for each structure_id
do.call(rbind, lapply(indoor.indi, function(x){ 
    
    collection.start <- range(x$DateTime)[1]
    collection.end <- range(x$DateTime)[2]
    numOfDataPoints <- nrow(x)
    
    data.frame(Collection.start = collection.start, 
               Collection.end = collection.end,
               NumOfDataPoints = numOfDataPoints)
})
)

head(indoor.indi$`V884/0154/A`)
indoor.indi$`V884/0154/A` <- indoor.indi$`V884/0154/A`[-c(1:2), ]




# 02 --- create 24h data subsets ####
# 02 - 24h day

# check for equal sample rate and return the days with complete data
period_24.data <- func_getCompleteDay(indoor.indi, 0, 24, "Day")


period_24.data.mean <- lapply(period_24.data, function(x){
    period <- lapply(x, function(x){
        data.frame(Structure_id = x[1, "Structure_id"],
                   Date = as.Date(x[1, "DateTime"]),
                   Period = x[1, "Period"],
                   Allocation = x[1, "Allocation"],
                   Temperature = mean(x$"Temperature"),
                   RH = mean(x$"RH"),
                   HeatIndex = mean(x$"HeatIndex"))
    })
    do.call(rbind, period)
})
period_24.data.mean <- do.call(rbind, period_24.data.mean)


period_24.data.mean$Allocation <- as.factor(period_24.data.mean$Allocation)
period_24.data.mean$Period <- factor(period_24.data.mean$Period, c("Pre_modification", "Post_modification"))
rownames(period_24.data.mean) <- NULL


period_24.set <- period_24.data.mean[,c(2, 1, 3:7)]
colnames(period_24.set) <- c("Date", "Structure_id", "Period", "Allocation", "Temperature", "RH", "HeatIndex")


func.visualizeCompleteness(period_24.set, "Control")
func.visualizeCompleteness(period_24.set, "Cool Roof")
func.visualizeCompleteness(period_24.set, "Cross Ventilation")
func.visualizeCompleteness(period_24.set, "Mat Ceiling")



# 02 - 24h day pre
# select structure_ids with sufficient data completeness
set.24h_pre <-  subset(period_24.set, period_24.set$Period == "Pre_modification")
set.24h_pre <- subset(set.24h_pre, set.24h_pre$Date>=as.Date("2023-03-24") & set.24h_pre$Date <= as.Date("2023-03-27"))

pre.cl <- c("V884/0154/C", "V884/0132/B", "V884/0130/C", "V884/0031/C", "V884/0018/C", "V884/0011/C", "V884/0010/A")
pre.cr <- c("V884/0003/B", "V884/0004/A", "V884/0008/E", "V884/0016/A", "V884/0017/A", "V884/0021/A", "V884/0037/E")
pre.cv <- c("V884/0006/A", "V884/0009/A", "V884/0014/A")
pre.mc <- c("V884/0002/A", "V884/0005/D", "V884/0029/B", "V884/0133/A")

set.24h_pre <- set.24h_pre[ grepl(paste(c(pre.cl, pre.cr, pre.cv, pre.mc), collapse = "|"), 
                                  set.24h_pre$Structure_id), ]

set.24h_pre1 <- set.24h_pre; set.24h_pre2 <- set.24h_pre
set.24h_pre1$Time <- "pre"
set.24h_pre2$Time <- as.character(set.24h_pre$Date)



# 02 - 24h day post
# select structure_ids with sufficient data completeness
set.24h_post <- subset(period_24.set, period_24.set$Period == "Post_modification")
post.cl <- c("V884/0154/C", "V884/0132/B", "V884/0130/C", "V884/0067/A",  "V884/0058/C", "V884/0044/A", "V884/0031/C", "V884/0018/C", "V884/0011/C", "V884/0010/A")
post.cr <- c("V883/0074/A", "V884/0003/B", "V884/0004/A", "V884/0008/E", "V884/0016/A", "V884/0017/A", "V884/0021/A", "V884/0037/E", "V884/0130/A", "V884/0134/A")
post.cv <- c("V884/0006/A", "V884/0008/N", "V884/0009/A", "V884/0014/A", "V884/0042/C", "V884/0064/C", "V884/0066/A", "V884/0090/A", "V884/0155/C")
post.mc <- c("V884/0002/A", "V884/0005/D", "V884/0007/B", "V884/0029/B", "V884/0036/B", "V884/0073/A", "V884/0133/A", "V884/0621/A")

set.24h_post <- set.24h_post[ grepl(paste(c(post.cl, post.cr, post.cv, post.mc), collapse = "|"), 
                                    set.24h_post$Structure_id), ]

period1 <- which(set.24h_post$Date >= as.Date("2023-05-01") & set.24h_post$Date <= as.Date("2023-05-07"))
period2 <- which(set.24h_post$Date >= as.Date("2023-05-08") & set.24h_post$Date <= as.Date("2023-05-14"))
period3 <- which(set.24h_post$Date >= as.Date("2023-05-15") & set.24h_post$Date <= as.Date("2023-05-21"))
period4 <- which(set.24h_post$Date >= as.Date("2023-05-22") & set.24h_post$Date <= as.Date("2023-05-28"))

set.24h_post <- set.24h_post[c(period1, period2, period3, period4), ]

set.24h_post$Time <- c( rep("Week.01", length(period1)), rep("Week.02", length(period2)), 
                        rep("Week.03", length(period3)), rep("Week.04", length(period4))
)

set.24h_post$Time <- as.factor(set.24h_post$Time)
set.24h_post$Structure_id <- as.factor(set.24h_post$Structure_id)


set.24h_post1 <- do.call(rbind,
                         lapply(split(set.24h_post, set.24h_post$Time), function(x){
                             do.call(rbind, lapply(split(x, x$Structure_id), function(x){
                                 data.frame(Time = x$Time[1],
                                            Structure_id = x$Structure_id[1],
                                            Allocation = x$Allocation[1],
                                            Temperature = round(stat.desc(x$Temperature)["mean"] ,1),
                                            RH = round(stat.desc(x$RH)["mean"] ,1),
                                            HeatIndex = round(stat.desc(x$HeatIndex)["mean"] ,1)
                                 )
                             }))
                             
                         })
)
set.24h_post1


# 02 --- descriptive statistic ####

# 24h day descriptive statistic
func.descriptiveStatistic(set.24h_pre1)
func.descriptiveStatistic(set.24h_post)



# 02 --- inferential statistic ####

# 24h pre inferential statistic
mem.data <- set.24h_pre2

# 24h pre - temperature
lme.model <- mixed(Temperature ~ Time * Allocation + (1 | Structure_id),
                   data = mem.data) 
lme.model

residuals <- residuals(summary(lme.model))
shapiro.test(residuals)
ggqqplot(residuals)

lme.model.emm <- emmeans(lme.model,  ~ Time * Allocation)
emm.plot <- as.data.frame(lme.model.emm); emm.plot
pairs(lme.model.emm, simple = "Allocation", adjust = "hochberg")


# 24h pre - relative humidity
lme.model <- mixed(RH ~ Time * Allocation + (1 | Structure_id),
                   data = mem.data) 
lme.model

residuals <- residuals(summary(lme.model))
shapiro.test(residuals)
ggqqplot(residuals)

lme.model.emm <- emmeans(lme.model,  ~ Time * Allocation)
emm.plot <- as.data.frame(lme.model.emm); emm.plot
pairs(lme.model.emm, simple = "Allocation", adjust = "hochberg")


# 24h pre - heat index 
lme.model <- mixed(HeatIndex ~ Time * Allocation + (1 | Structure_id),
                   data = mem.data) 
lme.model

residuals <- residuals(summary(lme.model))
shapiro.test(residuals)
ggqqplot(residuals)

lme.model.emm <- emmeans(lme.model,  ~ Time * Allocation)
emm.plot <- as.data.frame(lme.model.emm); emm.plot
pairs(lme.model.emm, simple = "Allocation", adjust = "hochberg")




# 24h post inferential statistic
mem.data <- set.24h_post1

# 24h post - temperature
lme.model <- mixed(Temperature ~ Time * Allocation + (1 | Structure_id),
                   data = mem.data) 
lme.model

residuals <- residuals(summary(lme.model))
shapiro.test(residuals)
ggqqplot(residuals)

lme.model.emm <- emmeans(lme.model,  ~ Time * Allocation)
emm.plot <- as.data.frame(lme.model.emm); emm.plot
pairs(lme.model.emm, simple = "Allocation", adjust = "hochberg")


# 24h post - relative humidity
lme.model <- mixed(RH ~ Time * Allocation + (1 | Structure_id),
                   data = mem.data) 
lme.model

residuals <- residuals(summary(lme.model))
shapiro.test(residuals)
ggqqplot(residuals)

lme.model.emm <- emmeans(lme.model,  ~ Time * Allocation)
emm.plot <- as.data.frame(lme.model.emm); emm.plot
pairs(lme.model.emm, simple = "Allocation", adjust = "hochberg")


# 24h post - heat index 
lme.model <- mixed(HeatIndex ~ Time * Allocation + (1 | Structure_id),
                   data = mem.data) 
lme.model

residuals <- residuals(summary(lme.model))
shapiro.test(residuals)
ggqqplot(residuals)

lme.model.emm <- emmeans(lme.model,  ~ Time * Allocation)
emm.plot <- as.data.frame(lme.model.emm); emm.plot
pairs(lme.model.emm, simple = "Allocation", adjust = "hochberg")








# 03 --- create day data subsets ####
# 03 - 12h day

# check for equal sample rate and return the days with complete data
period_day.data <- func_getCompleteDay(indoor.indi, 7, 19, "Day")


period_day.data.mean <- lapply(period_day.data, function(x){
    period <- lapply(x, function(x){
        data.frame(Structure_id = x[1, "Structure_id"],
                   Date = as.Date(x[1, "DateTime"]),
                   Period = x[1, "Period"],
                   Allocation = x[1, "Allocation"],
                   Temperature = mean(x$"Temperature"),
                   RH = mean(x$"RH"),
                   HeatIndex = mean(x$"HeatIndex"))
    })
    do.call(rbind, period)
})
period_day.data.mean <- do.call(rbind, period_day.data.mean)


period_day.data.mean$Allocation <- as.factor(period_day.data.mean$Allocation)
period_day.data.mean$Period <- factor(period_day.data.mean$Period, c("Pre_modification", "Post_modification"))
rownames(period_day.data.mean) <- NULL


period_day.set <- period_day.data.mean[,c(2, 1, 3:7)]
colnames(period_day.set) <- c("Date", "Structure_id", "Period", "Allocation", "Temperature", "RH", "HeatIndex")


func.visualizeCompleteness(period_day.set, "Control")
func.visualizeCompleteness(period_day.set, "Cool Roof")
func.visualizeCompleteness(period_day.set, "Cross Ventilation")
func.visualizeCompleteness(period_day.set, "Mat Ceiling")



# day pre data 
# select structure_ids with sufficient data completeness
set.day_pre <-  subset(period_day.set, period_day.set$Period == "Pre_modification")
set.day_pre <- subset(set.day_pre, set.day_pre$Date>=as.Date("2023-03-24") & set.day_pre$Date <= as.Date("2023-03-27"))

pre.cl <- c("V884/0154/C", "V884/0132/B", "V884/0130/C", "V884/0031/C", "V884/0018/C", "V884/0011/C", "V884/0010/A")
pre.cr <- c("V884/0003/B", "V884/0004/A", "V884/0008/E", "V884/0016/A", "V884/0017/A", "V884/0021/A", "V884/0037/E")
pre.cv <- c("V884/0006/A", "V884/0009/A", "V884/0014/A")
pre.mc <- c("V884/0002/A", "V884/0005/D", "V884/0029/B", "V884/0133/A")

set.day_pre <- set.day_pre[ grepl(paste(c(pre.cl, pre.cr, pre.cv, pre.mc), collapse = "|"), 
                                  set.day_pre$Structure_id), ]

set.day_pre1 <- set.day_pre; set.day_pre2 <- set.day_pre
set.day_pre1$Time <- "pre"
set.day_pre2$Time <- as.character(set.day_pre$Date)



# day post data
# select structure_ids with sufficient data completeness
set.day_post <- subset(period_day.set, period_day.set$Period == "Post_modification")
post.cl <- c("V884/0154/C", "V884/0132/B", "V884/0130/C", "V884/0067/A",  "V884/0058/C", "V884/0044/A", "V884/0031/C", "V884/0018/C", "V884/0011/C", "V884/0010/A")
post.cr <- c("V883/0074/A", "V884/0003/B", "V884/0004/A", "V884/0008/E", "V884/0016/A", "V884/0017/A", "V884/0021/A", "V884/0037/E", "V884/0130/A", "V884/0134/A")
post.cv <- c("V884/0006/A", "V884/0008/N", "V884/0009/A", "V884/0014/A", "V884/0042/C", "V884/0064/C", "V884/0066/A", "V884/0090/A", "V884/0155/C")
post.mc <- c("V884/0002/A", "V884/0005/D", "V884/0007/B", "V884/0029/B", "V884/0036/B", "V884/0073/A", "V884/0133/A", "V884/0621/A")

set.day_post <- set.day_post[ grepl(paste(c(post.cl, post.cr, post.cv, post.mc), collapse = "|"), 
                                    set.day_post$Structure_id), ]

period1 <- which(set.day_post$Date >= as.Date("2023-05-01") & set.day_post$Date <= as.Date("2023-05-07"))
period2 <- which(set.day_post$Date >= as.Date("2023-05-08") & set.day_post$Date <= as.Date("2023-05-14"))
period3 <- which(set.day_post$Date >= as.Date("2023-05-15") & set.day_post$Date <= as.Date("2023-05-21"))
period4 <- which(set.day_post$Date >= as.Date("2023-05-22") & set.day_post$Date <= as.Date("2023-05-28"))

set.day_post <- set.day_post[c(period1, period2, period3, period4), ]

set.day_post$Time <- c( rep("Week.01", length(period1)), rep("Week.02", length(period2)), 
                        rep("Week.03", length(period3)), rep("Week.04", length(period4))
)

set.day_post$Time <- as.factor(set.day_post$Time)
set.day_post$Structure_id <- as.factor(set.day_post$Structure_id)


set.day_post1 <- do.call(rbind,
                         lapply(split(set.day_post, set.day_post$Time), function(x){
                             do.call(rbind, lapply(split(x, x$Structure_id), function(x){
                                 data.frame(Time = x$Time[1],
                                            Structure_id = x$Structure_id[1],
                                            Allocation = x$Allocation[1],
                                            Temperature = round(stat.desc(x$Temperature)["mean"] ,1),
                                            RH = round(stat.desc(x$RH)["mean"] ,1),
                                            HeatIndex = round(stat.desc(x$HeatIndex)["mean"] ,1)
                                 )
                             }))
                             
                         })
)
set.day_post1






# 03 --- descriptive statistic ####

# day descriptive statistic
func.descriptiveStatistic(set.day_pre1)
func.descriptiveStatistic(set.day_post)



# day pre inferential statistic
mem.data <- set.day_pre2


# day pre - temperature
lme.model <- mixed(Temperature ~ Time * Allocation + (1 | Structure_id),
                   data = mem.data) 
lme.model

residuals <- residuals(summary(lme.model))
shapiro.test(residuals)
ggqqplot(residuals)

lme.model.emm <- emmeans(lme.model,  ~ Time * Allocation)
emm.plot <- as.data.frame(lme.model.emm); emm.plot
pairs(lme.model.emm, simple = "Allocation", adjust = "hochberg")


# day pre - relative humidity
lme.model <- mixed(RH ~ Time * Allocation + (1 | Structure_id),
                   data = mem.data) 
lme.model

residuals <- residuals(summary(lme.model))
shapiro.test(residuals)
ggqqplot(residuals)

lme.model.emm <- emmeans(lme.model,  ~ Time * Allocation)
emm.plot <- as.data.frame(lme.model.emm); emm.plot
pairs(lme.model.emm, simple = "Allocation", adjust = "hochberg")


# day pre - heat index 
lme.model <- mixed(HeatIndex ~ Time * Allocation + (1 | Structure_id),
                   data = mem.data) 
lme.model

residuals <- residuals(summary(lme.model))
shapiro.test(residuals)
ggqqplot(residuals)

lme.model.emm <- emmeans(lme.model,  ~ Time * Allocation)
emm.plot <- as.data.frame(lme.model.emm); emm.plot
pairs(lme.model.emm, simple = "Allocation", adjust = "hochberg")



# 03 --- inferential statistic ####
# day post inferential statistic

mem.data <- set.day_post1


# day post - temperature
lme.model <- mixed(Temperature ~ Time * Allocation + (1 | Structure_id),
                   data = mem.data) 
lme.model

residuals <- residuals(summary(lme.model))
shapiro.test(residuals)
ggqqplot(residuals)

lme.model.emm <- emmeans(lme.model,  ~ Time * Allocation)
emm.plot <- as.data.frame(lme.model.emm); emm.plot
pairs(lme.model.emm, simple = "Allocation", adjust = "hochberg")


# day post - relative humidity
lme.model <- mixed(RH ~ Time * Allocation + (1 | Structure_id),
                   data = mem.data) 
lme.model

residuals <- residuals(summary(lme.model))
shapiro.test(residuals)
ggqqplot(residuals)

lme.model.emm <- emmeans(lme.model,  ~ Time * Allocation)
emm.plot <- as.data.frame(lme.model.emm); emm.plot
pairs(lme.model.emm, simple = "Allocation", adjust = "hochberg")


# day post - heat index 
lme.model <- mixed(HeatIndex ~ Time * Allocation + (1 | Structure_id),
                   data = mem.data) 
lme.model

residuals <- residuals(summary(lme.model))
shapiro.test(residuals)
ggqqplot(residuals)

lme.model.emm <- emmeans(lme.model,  ~ Time * Allocation)
emm.plot <- as.data.frame(lme.model.emm); emm.plot
pairs(lme.model.emm, simple = "Allocation", adjust = "hochberg")









# 04 --- create night data subsets ####
# 04 - 12h night

# check for equal sample rate and return the days with complete data
period_night.data <- func_getCompleteDay(indoor.indi, 7, 19, "Night")


period_night.data.mean <- lapply(period_night.data, function(x){
    period <- lapply(x, function(x){
        data.frame(Structure_id = x[1, "Structure_id"],
                   Date = as.Date(x[1, "DateTime"]),
                   Period = x[1, "Period"],
                   Allocation = x[1, "Allocation"],
                   Temperature = mean(x$"Temperature"),
                   RH = mean(x$"RH"),
                   HeatIndex = mean(x$"HeatIndex"))
    })
    do.call(rbind, period)
})
period_night.data.mean <- do.call(rbind, period_night.data.mean)


period_night.data.mean$Allocation <- as.factor(period_night.data.mean$Allocation)
period_night.data.mean$Period <- factor(period_night.data.mean$Period, c("Pre_modification", "Post_modification"))
rownames(period_night.data.mean) <- NULL


period_night.set <- period_night.data.mean[,c(2, 1, 3:7)]
colnames(period_night.set) <- c("Date", "Structure_id", "Period", "Allocation", "Temperature", "RH", "HeatIndex")


func.visualizeCompleteness(period_night.set, "Control")
func.visualizeCompleteness(period_night.set, "Cool Roof")
func.visualizeCompleteness(period_night.set, "Cross Ventilation")
func.visualizeCompleteness(period_night.set, "Mat Ceiling")



# night pre data 
# select structure_ids with sufficient data completeness
set.night_pre <-  subset(period_night.set, period_night.set$Period == "Pre_modification")
set.night_pre <- subset(set.night_pre, set.night_pre$Date>=as.Date("2023-03-24") & set.night_pre$Date <= as.Date("2023-03-27"))

pre.cl <- c("V884/0154/C", "V884/0132/B", "V884/0130/C", "V884/0031/C", "V884/0018/C", "V884/0011/C", "V884/0010/A")
pre.cr <- c("V884/0003/B", "V884/0004/A", "V884/0008/E", "V884/0016/A", "V884/0017/A", "V884/0021/A", "V884/0037/E")
pre.cv <- c("V884/0006/A", "V884/0009/A", "V884/0014/A")
pre.mc <- c("V884/0002/A", "V884/0005/D", "V884/0029/B", "V884/0133/A")

set.night_pre <- set.night_pre[ grepl(paste(c(pre.cl, pre.cr, pre.cv, pre.mc), collapse = "|"), 
                                      set.night_pre$Structure_id), ]


set.night_pre1 <- set.night_pre; set.night_pre2 <- set.night_pre
set.night_pre1$Time <- "pre"
set.night_pre2$Time <- as.character(set.night_pre$Date)


# day post data
# select structure_ids with sufficient data completeness
set.night_post <- subset(period_night.set, period_night.set$Period == "Post_modification")
post.cl <- c("V884/0154/C", "V884/0132/B", "V884/0130/C", "V884/0067/A",  "V884/0058/C", "V884/0044/A", "V884/0031/C", "V884/0018/C", "V884/0011/C", "V884/0010/A")
post.cr <- c("V883/0074/A", "V884/0003/B", "V884/0004/A", "V884/0008/E", "V884/0016/A", "V884/0017/A", "V884/0021/A", "V884/0037/E", "V884/0130/A", "V884/0134/A")
post.cv <- c("V884/0006/A", "V884/0008/N", "V884/0009/A", "V884/0014/A", "V884/0042/C", "V884/0064/C", "V884/0066/A", "V884/0090/A", "V884/0155/C")
post.mc <- c("V884/0002/A", "V884/0005/D", "V884/0007/B", "V884/0029/B", "V884/0036/B", "V884/0073/A", "V884/0133/A", "V884/0621/A")

set.night_post <- set.night_post[ grepl(paste(c(post.cl, post.cr, post.cv, post.mc), collapse = "|"), 
                                      set.night_post$Structure_id), ]

period1 <- which(set.night_post$Date >= as.Date("2023-05-01") & set.night_post$Date <= as.Date("2023-05-07"))
period2 <- which(set.night_post$Date >= as.Date("2023-05-08") & set.night_post$Date <= as.Date("2023-05-14"))
period3 <- which(set.night_post$Date >= as.Date("2023-05-15") & set.night_post$Date <= as.Date("2023-05-21"))
period4 <- which(set.night_post$Date >= as.Date("2023-05-22") & set.night_post$Date <= as.Date("2023-05-28"))

set.night_post <- set.night_post[c(period1, period2, period3, period4), ]

set.night_post$Time <- c( rep("Week.01", length(period1)), rep("Week.02", length(period2)), 
                        rep("Week.03", length(period3)), rep("Week.04", length(period4))
)

set.night_post$Time <- as.factor(set.night_post$Time)
set.night_post$Structure_id <- as.factor(set.night_post$Structure_id)


set.night_post1 <- do.call(rbind,
                         lapply(split(set.night_post, set.night_post$Time), function(x){
                             do.call(rbind, lapply(split(x, x$Structure_id), function(x){
                                 data.frame(Time = x$Time[1],
                                            Structure_id = x$Structure_id[1],
                                            Allocation = x$Allocation[1],
                                            Temperature = round(stat.desc(x$Temperature)["mean"] ,1),
                                            RH = round(stat.desc(x$RH)["mean"] ,1),
                                            HeatIndex = round(stat.desc(x$HeatIndex)["mean"] ,1)
                                 )
                             }))
                             
                         })
)
set.night_post1






# 04 --- descriptive statistic ####

# night descriptive statistic

func.descriptiveStatistic(set.night_pre1)
func.descriptiveStatistic(set.night_post)


# 04 --- inferential statistic ####

# night pre 
mem.data <- set.night_pre2

# night pre - temperature
lme.model <- mixed(Temperature ~ Time * Allocation + (1 | Structure_id),
                   data = mem.data) 
lme.model

residuals <- residuals(summary(lme.model))
shapiro.test(residuals)
ggqqplot(residuals)

lme.model.emm <- emmeans(lme.model,  ~ Time * Allocation)
emm.plot <- as.data.frame(lme.model.emm); emm.plot
pairs(lme.model.emm, simple = "Allocation", adjust = "hochberg")


# night pre - relative humidity
lme.model <- mixed(RH ~ Time * Allocation + (1 | Structure_id),
                   data = mem.data) 
lme.model

residuals <- residuals(summary(lme.model))
shapiro.test(residuals)
ggqqplot(residuals)

lme.model.emm <- emmeans(lme.model,  ~ Time * Allocation)
emm.plot <- as.data.frame(lme.model.emm); emm.plot
pairs(lme.model.emm, simple = "Allocation", adjust = "hochberg")


# night pre - heat index 
lme.model <- mixed(HeatIndex ~ Time * Allocation + (1 | Structure_id),
                   data = mem.data) 
lme.model

residuals <- residuals(summary(lme.model))
shapiro.test(residuals)
ggqqplot(residuals)

lme.model.emm <- emmeans(lme.model,  ~ Time * Allocation)
emm.plot <- as.data.frame(lme.model.emm); emm.plot
pairs(lme.model.emm, simple = "Allocation", adjust = "hochberg")


# night post inferential statistic 

mem.data <- set.night_post1

# night post - temperature
lme.model <- mixed(Temperature ~ Time * Allocation + (1 | Structure_id),
                   data = mem.data) 
lme.model

residuals <- residuals(summary(lme.model))
shapiro.test(residuals)
ggqqplot(residuals)

lme.model.emm <- emmeans(lme.model,  ~ Time * Allocation)
emm.plot <- as.data.frame(lme.model.emm); emm.plot
pairs(lme.model.emm, simple = "Allocation", adjust = "hochberg")


# night post - relative humidity
lme.model <- mixed(RH ~ Time * Allocation + (1 | Structure_id),
                   data = mem.data) 
lme.model

residuals <- residuals(summary(lme.model))
shapiro.test(residuals)
ggqqplot(residuals)

lme.model.emm <- emmeans(lme.model,  ~ Time * Allocation)
emm.plot <- as.data.frame(lme.model.emm); emm.plot
pairs(lme.model.emm, simple = "Allocation", adjust = "hochberg")


# night post - heat index 
lme.model <- mixed(HeatIndex ~ Time * Allocation + (1 | Structure_id),
                   data = mem.data) 
lme.model

residuals <- residuals(summary(lme.model))
shapiro.test(residuals)
ggqqplot(residuals)

lme.model.emm <- emmeans(lme.model,  ~ Time * Allocation)
emm.plot <- as.data.frame(lme.model.emm); emm.plot
pairs(lme.model.emm, simple = "Allocation", adjust = "hochberg")





# 05 --- figure ####

# day data - May
set.day_post <- subset(period_day.set, period_day.set$Period == "Post_modification")
post.cl <- c("V884/0154/C", "V884/0132/B", "V884/0130/C", "V884/0067/A",  "V884/0058/C", "V884/0044/A", "V884/0031/C", "V884/0018/C", "V884/0011/C", "V884/0010/A")
post.cr <- c("V883/0074/A", "V884/0003/B", "V884/0004/A", "V884/0008/E", "V884/0016/A", "V884/0017/A", "V884/0021/A", "V884/0037/E", "V884/0130/A", "V884/0134/A")
post.cv <- c("V884/0006/A", "V884/0008/N", "V884/0009/A", "V884/0014/A", "V884/0042/C", "V884/0064/C", "V884/0066/A", "V884/0090/A", "V884/0155/C")
post.mc <- c("V884/0002/A", "V884/0005/D", "V884/0007/B", "V884/0029/B", "V884/0036/B", "V884/0073/A", "V884/0133/A", "V884/0621/A")

set.day_post <- set.day_post[ grepl(paste(c(post.cl, post.cr, post.cv, post.mc), collapse = "|"), 
                                    set.day_post$Structure_id), ]


set_post.day.plot <- do.call(rbind,
                             lapply(split(set.day_post, set.day_post$Date), function(x){
                                 do.call(rbind, lapply(split(x, x$Allocation), function(x){
                                     data.frame(Date = x$Date[1],
                                                Allocation = x$Allocation[1],
                                                Temperature.M = stat.desc(x$Temperature)["mean"],
                                                Temperature.SE = stat.desc(x$Temperature)["SE.mean"],
                                                Temperature.CI = stat.desc(x$Temperature)["CI.mean.0.95"],
                                                Temperature.LB = stat.desc(x$Temperature)["mean"] - stat.desc(x$Temperature)["CI.mean.0.95"],
                                                Temperature.UB = stat.desc(x$Temperature)["mean"] + stat.desc(x$Temperature)["CI.mean.0.95"],
                                                RH.M = stat.desc(x$RH)["mean"],
                                                RH.SE = stat.desc(x$RH)["SE.mean"],
                                                RH.CI = stat.desc(x$RH)["CI.mean.0.95"],
                                                RH.LB = stat.desc(x$RH)["mean"] - stat.desc(x$RH)["CI.mean.0.95"],
                                                RH.UB = stat.desc(x$RH)["mean"] + stat.desc(x$RH)["CI.mean.0.95"],
                                                HeatIndex.M = stat.desc(x$HeatIndex)["mean"],
                                                HeatIndex.SE = stat.desc(x$HeatIndex)["SE.mean"],
                                                HeatIndex.CI = stat.desc(x$HeatIndex)["CI.mean.0.95"],
                                                HeatIndex.LB = stat.desc(x$HeatIndex)["mean"] - stat.desc(x$HeatIndex)["CI.mean.0.95"],
                                                HeatIndex.UB = stat.desc(x$HeatIndex)["mean"] + stat.desc(x$HeatIndex)["CI.mean.0.95"]
                                     )
                                 }))
                                 
                             })
)

library(lubridate)
set_post.day.plot$Date2 <- as.character(yday(set_post.day.plot$Date))

length(unique(set_post.day.plot$Date2))
set_post.day.plot <- subset(set_post.day.plot, set_post.day.plot$Date<= "2023-05-31")

# Heat Index 
my.x.change <- 20
p.HI.day.post <- ggplot(set_post.day.plot,
                        aes(x = Date2, y = HeatIndex.M, color = Allocation, fill = Allocation, group = Allocation)) +
    geom_ribbon(data = set_post.day.plot, aes( ymin = HeatIndex.M - HeatIndex.CI, ymax = HeatIndex.M + HeatIndex.CI), 
                alpha=0.2, linetype = "solid", linewidth = 0.1) + 
    geom_point( shape = 21) +
    geom_line() +
    #
    xlab("Time (Days)") +
    ylab("Heat index (°C)") +
    ggtitle("") +
    labs( fill = "", colour = "", labels = "") +
    scale_color_manual(breaks = c("Control", "Cool Roof", "Cross Ventilation", "Mat Ceiling"),
                       values = c("#000000", "#E69F00", "#0072B2", "#CC79A7"),
                       labels = c("Control", "Cool Roof", "Cross Ventilation", "Mat Ceiling")) +
    scale_fill_manual(breaks = c("Control", "Cool Roof", "Cross Ventilation", "Mat Ceiling"),
                      values = c("#000000", "#E69F00", "#0072B2", "#CC79A7"),
                      labels = c("Control", "Cool Roof", "Cross Ventilation", "Mat Ceiling")) +
    theme_classic2()+
    theme(legend.position="bottom",
          legend.justification = "center",
          legend.key.size = unit(4, "pt"),
          legend.key.spacing.x = unit(12, "pt")) +
    coord_cartesian(ylim = c(my.x.change, 34), xlim = c(1,32), expand = TRUE, clip = "off") +
    scale_y_continuous(breaks = seq(my.x.change, 34, by = 2)) + 
    scale_x_discrete(breaks = c("121", "128", "136", "144", "151", "152"),
                     labels = c("May 1", "May 8", "May 16", "May 24", "May 31", ""))

p.HI.day.post



# Temperature
my.x.change <- 20
p.Temp.day.post <- ggplot(set_post.day.plot,
                          aes(x = Date2, y = Temperature.M, color = Allocation, fill = Allocation, group = Allocation)) +
    geom_ribbon(data = set_post.day.plot, aes( ymin = Temperature.M - Temperature.CI, ymax = Temperature.M + Temperature.CI), 
                alpha=0.2, linetype = "solid", linewidth = 0.1) + 
    geom_point( shape = 21) +
    geom_line() +
    #
    xlab("Time (Days)") +
    ylab("Temperature (°C)") +
    ggtitle("") +
    labs( fill = "", colour = "", labels = "") +
    scale_color_manual(breaks = c("Control", "Cool Roof", "Cross Ventilation", "Mat Ceiling"),
                       values = c("#000000", "#E69F00", "#0072B2", "#CC79A7"),
                       labels = c("Control", "Cool Roof", "Cross Ventilation", "Mat Ceiling")) +
    scale_fill_manual(breaks = c("Control", "Cool Roof", "Cross Ventilation", "Mat Ceiling"),
                      values = c("#000000", "#E69F00", "#0072B2", "#CC79A7"),
                      labels = c("Control", "Cool Roof", "Cross Ventilation", "Mat Ceiling")) +
    theme_classic2()+
    theme(legend.position="bottom",
          legend.justification = "center",
          legend.key.size = unit(4, "pt"),
          legend.key.spacing.x = unit(12, "pt")) +
    coord_cartesian(ylim = c(my.x.change,32), xlim = c(1,32), expand = TRUE, clip = "off") +
    scale_y_continuous(breaks = seq(my.x.change, 32, by = 2)) + 
    scale_x_discrete(breaks = c("121", "128", "136", "144", "151", "152"),
                     labels = c("May 1", "May 8", "May 16", "May 24", "May 31", ""))


p.Temp.day.post



# Relative Humidity
my.x.change <- 40
p.RH.day.post <- ggplot(set_post.day.plot,
                        aes(x = Date2, y = RH.M, color = Allocation, fill = Allocation, group = Allocation)) +
    geom_ribbon(data = set_post.day.plot, aes( ymin = RH.M - RH.CI, ymax = RH.M + RH.CI), 
                alpha=0.2, linetype = "solid", linewidth = 0.1) + 
    geom_point(shape = 21) +
    geom_line() +
    #
    xlab("Time (Days)") +
    ylab("Relative humidity (%)") +
    ggtitle("") +
    labs( fill = "", colour = "", labels = "") +
    scale_color_manual(breaks = c("Control", "Cool Roof", "Cross Ventilation", "Mat Ceiling"),
                       values = c("#000000", "#E69F00", "#0072B2", "#CC79A7"),
                       labels = c("Control", "Cool Roof", "Cross Ventilation", "Mat Ceiling")) +
    scale_fill_manual(breaks = c("Control", "Cool Roof", "Cross Ventilation", "Mat Ceiling"),
                      values = c("#000000", "#E69F00", "#0072B2", "#CC79A7"),
                      labels = c("Control", "Cool Roof", "Cross Ventilation", "Mat Ceiling")) +
    theme_classic2()+
    theme(legend.position="bottom",
          legend.justification = "center",
          legend.key.size = unit(4, "pt"),
          legend.key.spacing.x = unit(12, "pt")) +
    coord_cartesian(ylim = c(my.x.change, 90), xlim = c(1,32), expand = TRUE, clip = "off") +
    scale_y_continuous(breaks = seq(my.x.change, 90, by = 10)) +
    scale_x_discrete(breaks = c("121", "128", "136", "144", "151", "152"),
                     labels = c("May 1", "May 8", "May 16", "May 24", "May 31", "")) +
    geom_rect(xmin = 1, xmax = 41, ymin = 20, ymax = my.x.change-2.72, color = "white", fill = "white")


p.RH.day.post



# night data - May
set.night_post <- subset(period_night.set, period_night.set$Period == "Post_modification")
post.cl <- c("V884/0154/C", "V884/0132/B", "V884/0130/C", "V884/0067/A",  "V884/0058/C", "V884/0044/A", "V884/0031/C", "V884/0018/C", "V884/0011/C", "V884/0010/A")
post.cr <- c("V883/0074/A", "V884/0003/B", "V884/0004/A", "V884/0008/E", "V884/0016/A", "V884/0017/A", "V884/0021/A", "V884/0037/E", "V884/0130/A", "V884/0134/A")
post.cv <- c("V884/0006/A", "V884/0008/N", "V884/0009/A", "V884/0014/A", "V884/0042/C", "V884/0064/C", "V884/0066/A", "V884/0090/A", "V884/0155/C")
post.mc <- c("V884/0002/A", "V884/0005/D", "V884/0007/B", "V884/0029/B", "V884/0036/B", "V884/0073/A", "V884/0133/A", "V884/0621/A")

set.night_post <- set.night_post[ grepl(paste(c(post.cl, post.cr, post.cv, post.mc), collapse = "|"), 
                                        set.night_post$Structure_id), ]


set_post.night.plot <- do.call(rbind,
                               lapply(split(set.night_post, set.night_post$Date), function(x){
                                   do.call(rbind, lapply(split(x, x$Allocation), function(x){
                                       data.frame(Date = x$Date[1],
                                                  Allocation = x$Allocation[1],
                                                  Temperature.M = stat.desc(x$Temperature)["mean"],
                                                  Temperature.SE = stat.desc(x$Temperature)["SE.mean"],
                                                  Temperature.CI = stat.desc(x$Temperature)["CI.mean.0.95"],
                                                  Temperature.LB = stat.desc(x$Temperature)["mean"] - stat.desc(x$Temperature)["CI.mean.0.95"],
                                                  Temperature.UB = stat.desc(x$Temperature)["mean"] + stat.desc(x$Temperature)["CI.mean.0.95"],
                                                  RH.M = stat.desc(x$RH)["mean"],
                                                  RH.SE = stat.desc(x$RH)["SE.mean"],
                                                  RH.CI = stat.desc(x$RH)["CI.mean.0.95"],
                                                  RH.LB = stat.desc(x$RH)["mean"] - stat.desc(x$RH)["CI.mean.0.95"],
                                                  RH.UB = stat.desc(x$RH)["mean"] + stat.desc(x$RH)["CI.mean.0.95"],
                                                  HeatIndex.M = stat.desc(x$HeatIndex)["mean"],
                                                  HeatIndex.SE = stat.desc(x$HeatIndex)["SE.mean"],
                                                  HeatIndex.CI = stat.desc(x$HeatIndex)["CI.mean.0.95"],
                                                  HeatIndex.LB = stat.desc(x$HeatIndex)["mean"] - stat.desc(x$HeatIndex)["CI.mean.0.95"],
                                                  HeatIndex.UB = stat.desc(x$HeatIndex)["mean"] + stat.desc(x$HeatIndex)["CI.mean.0.95"]
                                       )
                                   }))
                                   
                               })
)

set_post.night.plot$Date2 <- as.character(yday(set_post.night.plot$Date))

set_post.night.plot <- subset(set_post.night.plot, set_post.night.plot$Date<= "2023-05-31")

# Heat Index 
my.x.change <- 20
p.HI.night.post <- ggplot(set_post.night.plot,
                          aes(x = Date2, y = HeatIndex.M, color = Allocation, fill = Allocation, group = Allocation)) +
    geom_ribbon(data = set_post.night.plot, aes( ymin = HeatIndex.M - HeatIndex.CI, ymax = HeatIndex.M + HeatIndex.CI), 
                alpha=0.2, linetype = "solid", linewidth = 0.1) + 
    geom_point( shape = 21) +
    geom_line() +
    #
    xlab("Time (Days)") +
    ylab("Heat index (°C)") +
    ggtitle("") +
    labs( fill = "", colour = "", labels = "") +
    scale_color_manual(breaks = c("Control", "Cool Roof", "Cross Ventilation", "Mat Ceiling"),
                       values = c("#000000", "#E69F00", "#0072B2", "#CC79A7"),
                       labels = c("Control", "Cool Roof", "Cross Ventilation", "Mat Ceiling")) +
    scale_fill_manual(breaks = c("Control", "Cool Roof", "Cross Ventilation", "Mat Ceiling"),
                      values = c("#000000", "#E69F00", "#0072B2", "#CC79A7"),
                      labels = c("Control", "Cool Roof", "Cross Ventilation", "Mat Ceiling")) +
    theme_classic2()+
    theme(legend.position="bottom",
          legend.justification = "center",
          legend.key.size = unit(4, "pt"),
          legend.key.spacing.x = unit(12, "pt")) +
    coord_cartesian(ylim = c(my.x.change, 34), xlim = c(1,32), expand = TRUE, clip = "off") +
    scale_y_continuous(breaks = seq(my.x.change, 34, by = 2)) + 
    scale_x_discrete(breaks = c("121", "128", "136", "144", "151", "152"),
                     labels = c("May 1", "May 8", "May 16", "May 24", "May 31", ""))

p.HI.night.post



# Temperature
my.x.change <- 20
p.Temp.night.post <- ggplot(set_post.night.plot,
                            aes(x = Date2, y = Temperature.M, color = Allocation, fill = Allocation, group = Allocation)) +
    geom_ribbon(data = set_post.night.plot, aes( ymin = Temperature.M - Temperature.CI, ymax = Temperature.M + Temperature.CI), 
                alpha=0.2, linetype = "solid", linewidth = 0.1) + 
    geom_point( shape = 21) +
    geom_line() +
    #
    xlab("Time (Days)") +
    ylab("Temperature (°C)") +
    ggtitle("") +
    labs( fill = "", colour = "", labels = "") +
    scale_color_manual(breaks = c("Control", "Cool Roof", "Cross Ventilation", "Mat Ceiling"),
                       values = c("#000000", "#E69F00", "#0072B2", "#CC79A7"),
                       labels = c("Control", "Cool Roof", "Cross Ventilation", "Mat Ceiling")) +
    scale_fill_manual(breaks = c("Control", "Cool Roof", "Cross Ventilation", "Mat Ceiling"),
                      values = c("#000000", "#E69F00", "#0072B2", "#CC79A7"),
                      labels = c("Control", "Cool Roof", "Cross Ventilation", "Mat Ceiling")) +
    theme_classic2()+
    theme(legend.position="bottom",
          legend.justification = "center",
          legend.key.size = unit(4, "pt"),
          legend.key.spacing.x = unit(12, "pt")) +
    coord_cartesian(ylim = c(my.x.change,32), xlim = c(1,32), expand = TRUE, clip = "off") +
    scale_y_continuous(breaks = seq(my.x.change, 32, by = 2)) + 
    scale_x_discrete(breaks = c("121", "128", "136", "144", "151", "152"),
                     labels = c("May 1", "May 8", "May 16", "May 24", "May 31", ""))

p.Temp.night.post



# Relative Humidity
my.x.change <- 40
p.RH.night.post <- ggplot(set_post.night.plot,
                          aes(x = Date2, y = RH.M, color = Allocation, fill = Allocation, group = Allocation)) +
    geom_ribbon(data = set_post.night.plot, aes( ymin = RH.M - RH.CI, ymax = RH.M + RH.CI), 
                alpha=0.2, linetype = "solid", linewidth = 0.1) + 
    geom_point(shape = 21) +
    geom_line() +
    #
    xlab("Time (Days)") +
    ylab("Relative humidity (%)") +
    ggtitle("") +
    labs( fill = "", colour = "", labels = "") +
    scale_color_manual(breaks = c("Control", "Cool Roof", "Cross Ventilation", "Mat Ceiling"),
                       values = c("#000000", "#E69F00", "#0072B2", "#CC79A7"),
                       labels = c("Control", "Cool Roof", "Cross Ventilation", "Mat Ceiling")) +
    scale_fill_manual(breaks = c("Control", "Cool Roof", "Cross Ventilation", "Mat Ceiling"),
                      values = c("#000000", "#E69F00", "#0072B2", "#CC79A7"),
                      labels = c("Control", "Cool Roof", "Cross Ventilation", "Mat Ceiling")) +
    theme_classic2()+
    theme(legend.position="bottom",
          legend.justification = "center",
          legend.key.size = unit(4, "pt"),
          legend.key.spacing.x = unit(12, "pt")) +
    coord_cartesian(ylim = c(my.x.change, 90), xlim = c(1,32), expand = TRUE, clip = "off") +
    scale_y_continuous(breaks = seq(my.x.change, 90, by = 10)) +
    scale_x_discrete(breaks = c("121", "128", "136", "144", "151"),
                     labels = c("May 1", "May 8", "May 16", "May 24", "May 31")) +
    geom_rect(xmin = 1, xmax = 41, ymin = 20, ymax = my.x.change-2.72, color = "white", fill = "white")


p.RH.night.post



# 05 --- figure, combine day and night ####


get_legend <- function(plot, legend = NULL) {
    # adopted from https://github.com/wilkelab/cowplot/issues/202
    # solution by tenbrand on Mar 6, 2024 
    
    gt <- ggplotGrob(plot)
    
    pattern <- "guide-box"
    if (!is.null(legend)) {
        pattern <- paste0(pattern, "-", legend)
    }
    
    indices <- grep(pattern, gt$layout$name)
    
    not_empty <- !vapply(
        gt$grobs[indices], 
        inherits, what = "zeroGrob", 
        FUN.VALUE = logical(1)
    )
    indices <- indices[not_empty]
    
    if (length(indices) > 0) {
        return(gt$grobs[[indices[1]]])
    }
    return(NULL)
}


legend.post <- get_legend(p.HI.day.post + guides(color = guide_legend(nrow = 1)) + 
                              theme(legend.position = "bottom"))


fig.3x2.post <- plot_grid(p.HI.day.post + theme(legend.position="none"), p.HI.night.post + theme(legend.position="none"), 
                          p.Temp.day.post + theme(legend.position="none"), p.Temp.night.post + theme(legend.position="none"),
                          p.RH.day.post + theme(legend.position="none"), p.RH.night.post + theme(legend.position="none"),
                          labels=c("A","B","C", "D", "E", "F"),
                          ncol=2,
                          nrow=3)

fig.3x2.legend.post <- plot_grid(legend.post, fig.3x2.post, ncol = 1, rel_heights = c(.02, 1))
fig.3x2.legend.post

ggsave(fig.3x2.legend.post, file = paste0(project_path, "/outputs/paper.fig.3x2dayNight.pdf"),
       width = 18, height = 24, dpi = 300, units = "cm", device = "pdf")



