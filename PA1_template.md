---
title: "Reproducible Research: Peer Assessment 1"
output:
  html_document:
    keep_md: true
---



## Loading and preprocessing the data


```r
activity <- read.csv("activity.csv", stringsAsFactors = FALSE)
activity$date <- as.Date(activity$date, format = "%Y-%m-%d")
str(activity)
```

```
## 'data.frame':	17568 obs. of  3 variables:
##  $ steps   : int  NA NA NA NA NA NA NA NA NA NA ...
##  $ date    : Date, format: "2012-10-01" "2012-10-01" ...
##  $ interval: int  0 5 10 15 20 25 30 35 40 45 ...
```

## What is mean total number of steps taken per day?


```r
daily <- aggregate(steps ~ date, data = activity, FUN = sum, na.rm = TRUE)
hist(daily$steps, breaks = 20, col = "steelblue",
     main = "Total steps per day (NAs ignored)",
     xlab = "Steps per day")
```

![](PA1_template_files/figure-html/daily_total-1.png)<!-- -->

```r
mean_steps   <- mean(daily$steps)
median_steps <- median(daily$steps)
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

The mean total number of steps per day is **10766.19** and the median is **10765**.

## What is the average daily activity pattern?


```r
pattern <- aggregate(steps ~ interval, data = activity, FUN = mean, na.rm = TRUE)
plot(pattern$interval, pattern$steps, type = "l", col = "darkgreen",
     main = "Average steps per 5-minute interval",
     xlab = "5-minute interval", ylab = "Average steps")
```

![](PA1_template_files/figure-html/pattern-1.png)<!-- -->

```r
max_row <- pattern[which.max(pattern$steps), ]
max_row
```

```
##     interval    steps
## 104      835 206.1698
```

The interval with the highest average number of steps is **835** (about 206.2 steps).

## Imputing missing values


```r
sum(is.na(activity$steps))
```

```
## [1] 2304
```

There are **2304** rows with missing values.

**Strategy:** each missing value is replaced by the mean number of steps for that same 5-minute interval, averaged across all days.


```r
imputed <- activity
na_idx <- is.na(imputed$steps)
imputed$steps[na_idx] <- pattern$steps[match(imputed$interval[na_idx], pattern$interval)]
sum(is.na(imputed$steps))
```

```
## [1] 0
```


```r
daily_imp <- aggregate(steps ~ date, data = imputed, FUN = sum)
hist(daily_imp$steps, breaks = 20, col = "tomato",
     main = "Total steps per day (NAs imputed)",
     xlab = "Steps per day")
```

![](PA1_template_files/figure-html/daily_total_imputed-1.png)<!-- -->

```r
mean_imp   <- mean(daily_imp$steps)
median_imp <- median(daily_imp$steps)
mean_imp
```

```
## [1] 10766.19
```

```r
median_imp
```

```
## [1] 10766.19
```

After imputation the mean is **10766.19** and the median is **10766.19**, compared with 10766.19 and 10765 before.

The mean is unchanged, because whole days were missing and each was filled with the average daily pattern. The median moves slightly towards the mean. Imputing adds several days with a total equal to the mean, so the histogram's central bar grows taller, and total daily steps summed over the whole dataset increase.

## Are there differences in activity patterns between weekdays and weekends?


```r
day <- weekdays(imputed$date)
imputed$daytype <- factor(ifelse(day %in% c("Saturday", "Sunday"), "weekend", "weekday"),
                          levels = c("weekday", "weekend"))
table(imputed$daytype)
```

```
## 
## weekday weekend 
##   12960    4608
```


```r
library(lattice)
pattern_dt <- aggregate(steps ~ interval + daytype, data = imputed, FUN = mean)
xyplot(steps ~ interval | daytype, data = pattern_dt, type = "l",
       layout = c(1, 2), xlab = "Interval", ylab = "Number of steps")
```

![](PA1_template_files/figure-html/panel_plot-1.png)<!-- -->

On weekdays activity peaks sharply in the early morning and is lower through the day. On weekends activity starts later and is spread more evenly across the day, with higher levels in the afternoon and evening.
