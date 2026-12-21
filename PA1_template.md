---
title: "Reproducible Research: Peer Assessment 1"
output: html_document
---

## Loading and preprocessing the data

```r
activity <- read.csv("activity.csv")
activity$date <- as.Date(activity$date, "%Y-%m-%d")
```
## Total steps per day

```r
total_steps <- aggregate(steps ~ date, data = activity, sum, na.rm = TRUE)
hist(total_steps$steps, main = "Total Steps per Day", xlab = "Steps", col = "skyblue")
```

![plot of chunk unnamed-chunk-2](figure/unnamed-chunk-2-1.png)

```r
mean(total_steps$steps)
```

```
## [1] 10766.19
```

```r
median(total_steps$steps)
```

```
## [1] 10765
```
## Average daily activity pattern

```r
avg_interval <- aggregate(steps ~ interval, data = activity, mean, na.rm = TRUE)
plot(avg_interval$interval, avg_interval$steps, type = "l", main = "Average Daily Activity Pattern", xlab = "5-minute Interval", ylab = "Average Steps", col = "blue")
```

![plot of chunk unnamed-chunk-3](figure/unnamed-chunk-3-1.png)

```r
avg_interval[which.max(avg_interval$steps), ]
```

```
##     interval    steps
## 104      835 206.1698
```
## Imputing missing values

```r
sum(is.na(activity$steps))
```

```
## [1] 2304
```

```r
activity_filled <- activity
for (i in 1:nrow(activity_filled)) { if (is.na(activity_filled$steps[i])) { activity_filled$steps[i] <- avg_interval$steps[avg_interval$interval == activity_filled$interval[i]] } }
total_steps_filled <- aggregate(steps ~ date, data = activity_filled, sum)
hist(total_steps_filled$steps, main = "Total Steps per Day (Imputed)", xlab = "Steps", col = "lightgreen")
```

![plot of chunk unnamed-chunk-4](figure/unnamed-chunk-4-1.png)

```r
mean(total_steps_filled$steps)
```

```
## [1] 10766.19
```

```r
median(total_steps_filled$steps)
```

```
## [1] 10766.19
```
## Weekdays vs Weekends

```r
activity_filled$day_type <- as.factor(ifelse(weekdays(activity_filled$date) %in% c("Saturday", "Sunday"), "weekend", "weekday"))
avg_day_type <- aggregate(steps ~ interval + day_type, data = activity_filled, mean)
library(lattice)
xyplot(steps ~ interval | day_type, data = avg_day_type, type = "l", layout = c(1, 2), xlab = "Interval", ylab = "Number of steps", main = "Weekday vs Weekend Activity")
```

![plot of chunk unnamed-chunk-5](figure/unnamed-chunk-5-1.png)
