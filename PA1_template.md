# Activity Monitoring Data Analysis

## Introduction

This report analyzes personal activity-monitoring data collected in 5-minute intervals during October and November 2012.

## Loading and preprocessing the data

```r
activity <- read.csv("activity.csv", stringsAsFactors = FALSE)
activity$date <- as.Date(activity$date, format = "%Y-%m-%d")
```

The dataset contains **17,568 observations**.

## Mean total number of steps taken per day

```r
daily.steps <- aggregate(steps ~ date, data = activity, FUN = sum, na.rm = TRUE)
all.missing.days <- tapply(activity$steps, activity$date, function(x) all(is.na(x)))
daily.steps <- daily.steps[!all.missing.days[as.character(daily.steps$date)], ]
mean(daily.steps$steps)
median(daily.steps$steps)
```

![Histogram of daily steps](figure/daily_steps_histogram.png)

The mean total number of steps per day is **10766.19**, and the median is **10765**.

## Average daily activity pattern

```r
interval.means <- aggregate(steps ~ interval, data = activity, FUN = mean, na.rm = TRUE)
plot(interval.means$interval, interval.means$steps, type = "l")
interval.means$interval[which.max(interval.means$steps)]
```

![Average daily activity pattern](figure/average_daily_pattern.png)

The interval with the maximum average number of steps is **835**, averaging **206.17 steps**.

## Imputing missing values

```r
total.missing <- sum(is.na(activity$steps))
interval.lookup <- tapply(activity$steps, activity$interval, mean, na.rm = TRUE)
activity.imputed <- activity
missing.rows <- is.na(activity.imputed$steps)
activity.imputed$steps[missing.rows] <- interval.lookup[
  as.character(activity.imputed$interval[missing.rows])
]
```

The dataset contains **2304 missing observations**. They were replaced with the mean for the corresponding 5-minute interval.

![Histogram after imputation](figure/imputed_daily_steps_histogram.png)

After imputation, the mean is **10766.19** and the median is **10766.19** steps per day.

## Weekdays versus weekends

```r
activity.imputed$daytype <- ifelse(
  weekdays(activity.imputed$date) %in% c("Saturday", "Sunday"),
  "weekend",
  "weekday"
)
activity.imputed$daytype <- factor(activity.imputed$daytype)
daytype.means <- aggregate(steps ~ interval + daytype, activity.imputed, mean)
library(lattice)
xyplot(steps ~ interval | daytype, data = daytype.means,
       layout = c(1, 2), type = "l")
```

![Weekday and weekend activity pattern](figure/weekday_weekend_panel.png)

Weekday activity has a pronounced morning peak, while weekend activity begins later and is distributed more evenly throughout the day.

## Conclusion

The analysis shows a mean of **10766.19 daily steps** before imputation and identifies interval **835** as the most active. Interval-based imputation preserves the daily activity pattern and allows a complete weekday/weekend comparison.
