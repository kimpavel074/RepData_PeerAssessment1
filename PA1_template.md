---
title: "Reproducible Research: Peer Assessment 1"
output:
  html_document:
    keep_md: true
---


``` r
library(knitr)
opts_chunk$set(echo = TRUE, fig.path = "figure/")
```

## Loading and preprocessing the data

The data is read from `activity.csv` (unzip `activity.zip` first if needed). The `date` column is converted to the `Date` class.


``` r
if (!file.exists("activity.csv")) unzip("activity.zip")
activity <- read.csv("activity.csv", stringsAsFactors = FALSE)
activity$date <- as.Date(activity$date, format = "%Y-%m-%d")
str(activity)
```

```
## 'data.frame':	17568 obs. of  3 variables:
##  $ steps   : int  NA NA NA NA NA NA NA NA NA NA ...
##  $ date    : Date, format: "2012-10-01" ...
##  $ interval: int  0 5 10 15 20 25 30 35 40 45 ...
```

``` r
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
##  NAs    :2304
```

## What is mean total number of steps taken per day?

Missing values are ignored in this part.


``` r
daily_total <- tapply(activity$steps, activity$date, sum, na.rm = TRUE)
head(daily_total)
```

```
## 2012-10-01 2012-10-02 2012-10-03 2012-10-04 2012-10-05 2012-10-06 
##          0        126      11352      12116      13294      15420
```

Histogram of the total number of steps taken each day:


``` r
hist(daily_total,
     breaks = 10,
     col = "steelblue",
     main = "Total number of steps taken per day",
     xlab = "Steps per day")
```

![](figure/histogram1-1.png)<!-- -->

Mean and median of the total number of steps taken per day:


``` r
mean_steps1   <- mean(daily_total)
median_steps1 <- median(daily_total)
mean_steps1
```

```
## [1] 9354.23
```

``` r
median_steps1
```

```
## [1] 10395
```

The mean is **9,354.23** steps and the median is **10,395** steps per day. (Days that consist only of `NA` count as 0 here, which pulls both values down.)

## What is the average daily activity pattern?


``` r
interval_mean <- aggregate(steps ~ interval, data = activity, FUN = mean, na.rm = TRUE)

plot(interval_mean$interval, interval_mean$steps,
     type = "l",
     col = "steelblue",
     main = "Average daily activity pattern",
     xlab = "5-minute interval",
     ylab = "Average number of steps")
```

![](figure/dailypattern-1.png)<!-- -->

The 5-minute interval that contains the maximum average number of steps:


``` r
max_row <- interval_mean[which.max(interval_mean$steps), ]
max_row
```

```
##     interval    steps
## 104      835 206.1698
```

Interval **835** has the highest average, about **206.2** steps.

## Imputing missing values

Total number of rows with missing values:


``` r
sum(is.na(activity$steps))
```

```
## [1] 2304
```

**Strategy:** every missing value is replaced with the mean of the corresponding 5-minute interval, computed across all days (the `interval_mean` table above).


``` r
activity_filled <- activity
na_idx <- is.na(activity_filled$steps)
activity_filled$steps[na_idx] <-
  interval_mean$steps[match(activity_filled$interval[na_idx], interval_mean$interval)]

sum(is.na(activity_filled$steps))   # should be 0
```

```
## [1] 0
```

Histogram of the total number of steps per day after imputation:


``` r
daily_total2 <- tapply(activity_filled$steps, activity_filled$date, sum)

hist(daily_total2,
     breaks = 10,
     col = "darkorange",
     main = "Total number of steps taken per day (after imputation)",
     xlab = "Steps per day")
```

![](figure/histogram2-1.png)<!-- -->


``` r
mean_steps2   <- mean(daily_total2)
median_steps2 <- median(daily_total2)

data.frame(
  version = c("Ignoring NA", "Imputed"),
  mean    = c(mean_steps1, mean_steps2),
  median  = c(median_steps1, median_steps2)
)
```

```
##       version     mean   median
## 1 Ignoring NA  9354.23 10395.00
## 2     Imputed 10766.19 10766.19
```

After imputation the mean is **10,766.19** and the median is **10,766.19**.

**Do these values differ from the first part? What is the impact of imputing?**
Yes, they differ. In the first part, days that were entirely `NA` were counted as 0 steps, which created an artificial spike in the lowest histogram bin and lowered the mean and median. Because the missing data come in whole days, filling them with the interval means turns those days into "average" days, so the histogram becomes more concentrated around the centre, and the mean and median rise and become (nearly) equal. The imputation therefore increases the estimates of the total daily number of steps.

## Are there differences in activity patterns between weekdays and weekends?

A new factor variable `day_type` is created (using `POSIXlt$wday`, which does not depend on the system language).


``` r
wday <- as.POSIXlt(activity_filled$date)$wday      # 0 = Sunday, 6 = Saturday
activity_filled$day_type <- factor(ifelse(wday %in% c(0, 6), "weekend", "weekday"),
                                   levels = c("weekday", "weekend"))
table(activity_filled$day_type)
```

```
## 
## weekday weekend 
##   12960    4608
```

Panel plot of the average number of steps per interval, for weekdays and weekends:


``` r
library(lattice)

pattern <- aggregate(steps ~ interval + day_type, data = activity_filled, FUN = mean)

xyplot(steps ~ interval | day_type, data = pattern,
       type = "l",
       layout = c(1, 2),
       xlab = "Interval",
       ylab = "Number of steps")
```

![](figure/panelplot-1.png)<!-- -->

Weekday activity peaks sharply in the morning (around interval 835) and stays low for the rest of the day, while weekend activity is spread more evenly through the day with generally higher levels in the afternoon and evening.
