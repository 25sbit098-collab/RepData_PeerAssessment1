---
title: "Reproducible Research: Peer Assessment 1"
output:
  html_document:
    keep_md: true
---


```r
knitr::opts_chunk$set(echo = TRUE)
library(ggplot2)
activity <- read.csv("activity.csv")
activity$date <- as.Date(activity$date)
str(activity)
```

```
## 'data.frame':	17568 obs. of  3 variables:
##  $ steps   : int  NA NA NA NA NA NA NA NA NA NA ...
##  $ date    : Date, format: "2012-10-01" "2012-10-01" ...
##  $ interval: int  0 5 10 15 20 25 30 35 40 45 ...
```

```r
head(activity)
```

```
##   steps       date interval
## 1    NA 2012-10-01        0
## 2    NA 2012-10-01        5
## 3    NA 2012-10-01       10
## 4    NA 2012-10-01       15
## 5    NA 2012-10-01       20
## 6    NA 2012-10-01       25
```

```r
summary(activity)
```

```
##      steps             date               interval     
##  Min.   :  0.00   Min.   :2012-10-01   Min.   :   0.0  
##  1st Qu.:  0.00   1st Qu.:2012-10-16   1st Qu.: 588.8  
##  Median :  0.00   Median :2012-10-31   Median :1177.5  
##  Mean   : 37.38   Mean   :2012-10-31   Mean   :1177.5  
##  3rd Qu.: 12.00   3rd Qu.:2012-11-15   3rd Qu.:1766.2  
##  Max.   :806.00   Max.   :2012-11-30   Max.   :2355.0  
##  NA's   :2304
```

```r
steps_per_day <- aggregate(steps ~ date, data = activity, sum, na.rm = TRUE)

hist(steps_per_day$steps,
     main = "Histogram of Total Steps per Day",
     xlab = "Total steps per day",
     col = "lightblue",
     breaks = 20)
```

![](PA1_template_files/figure-html/setup-1.png)<!-- -->

```r
mean_steps <- mean(steps_per_day$steps)
median_steps <- median(steps_per_day$steps)
mean_steps
```

```
## [1] 10766.19
```

```r
median_steps
```

```
## [1] 10765
```

```r
avg_interval <- aggregate(steps ~ interval, data = activity, mean, na.rm = TRUE)

plot(avg_interval$interval, avg_interval$steps, type = "l",
     main = "Average Number of Steps per 5-minute Interval",
     xlab = "5-minute interval",
     ylab = "Average steps")
```

![](PA1_template_files/figure-html/setup-2.png)<!-- -->

```r
max_interval <- avg_interval$interval[which.max(avg_interval$steps)]
max_interval
```

```
## [1] 835
```

```r
total_missing <- sum(is.na(activity$steps))
total_missing
```

```
## [1] 2304
```

```r
interval_mean <- tapply(activity$steps, activity$interval, mean, na.rm = TRUE)

activity_filled <- activity
na_idx <- is.na(activity_filled$steps)
activity_filled$steps[na_idx] <- interval_mean[as.character(activity_filled$interval[na_idx])]

sum(is.na(activity_filled$steps))
```

```
## [1] 0
```

```r
steps_per_day_filled <- aggregate(steps ~ date, data = activity_filled, sum)

hist(steps_per_day_filled$steps,
     main = "Histogram of Total Steps per Day (After Imputation)",
     xlab = "Total steps per day",
     col = "lightgreen",
     breaks = 20)
```

![](PA1_template_files/figure-html/setup-3.png)<!-- -->

```r
mean_filled <- mean(steps_per_day_filled$steps)
median_filled <- median(steps_per_day_filled$steps)
mean_filled
```

```
## [1] 10766.19
```

```r
median_filled
```

```
## [1] 10766.19
```

```r
activity_filled$day <- weekdays(activity_filled$date)
activity_filled$daytype <- ifelse(activity_filled$day %in% c("Saturday", "Sunday"),
                                  "weekend", "weekday")
activity_filled$daytype <- as.factor(activity_filled$daytype)

avg_daytype <- aggregate(steps ~ interval + daytype, data = activity_filled, mean)

library(lattice)
xyplot(steps ~ interval | daytype, data = avg_daytype,
       type = "l", layout = c(1, 2),
       xlab = "Interval", ylab = "Average steps",
       main = "Average Steps: Weekday vs Weekend")
```

![](PA1_template_files/figure-html/setup-4.png)<!-- -->
