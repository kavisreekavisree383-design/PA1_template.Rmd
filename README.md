---
title: "Reproducible Research: Peer Assessment 1"
author: "KAVI SREE S"
date: "2026-12-23"
output:
  html_document:
    keep_md: true
---

## Loading and preprocessing the data

```{r, echo=TRUE}
activity <- read.csv("activity.csv")
activity$date <- as.Date(activity$date)
head(activity)
library(dplyr)
steps_per_day <- activity %>%
  filter(!is.na(steps)) %>%
  group_by(date) %>%
  summarise(total_steps = sum(steps))

hist(steps_per_day$total_steps,
     main = "Histogram of Total Steps per Day",
     xlab = "Total Steps per Day",
     col = "lightblue")

mean_steps <- mean(steps_per_day$total_steps)
median_steps <- median(steps_per_day$total_steps)
mean_steps
median_steps
avg_interval <- activity %>%
  filter(!is.na(steps)) %>%
  group_by(interval) %>%
  summarise(avg_steps = mean(steps))

plot(avg_interval$interval, avg_interval$avg_steps, type = "l",
     main = "Average Daily Activity Pattern",
     xlab = "5-minute Interval", ylab = "Average Steps")

max_interval <- avg_interval[which.max(avg_interval$avg_steps), ]
max_interval
total_na <- sum(is.na(activity$steps))
total_na

activity_filled <- activity
for (i in 1:nrow(activity_filled)) {
  if (is.na(activity_filled$steps[i])) {
    activity_filled$steps[i] <- avg_interval$avg_steps[avg_interval$interval == activity_filled$interval[i]]
  }
}
sum(is.na(activity_filled$steps))

steps_per_day_filled <- activity_filled %>%
  group_by(date) %>%
  summarise(total_steps = sum(steps))

hist(steps_per_day_filled$total_steps,
     main = "Histogram After Imputing Missing Values",
     xlab = "Total Steps per Day",
     col = "lightgreen")

mean(steps_per_day_filled$total_steps)
median(steps_per_day_filled$total_steps)
activity_filled$day_type <- ifelse(weekdays(activity_filled$date) %in% c("Saturday", "Sunday"), "weekend", "weekday")
activity_filled$day_type <- as.factor(activity_filled$day_type)

avg_daytype <- activity_filled %>%
  group_by(interval, day_type) %>%
  summarise(avg_steps = mean(steps))

library(lattice)
xyplot(avg_steps ~ interval | day_type, data = avg_daytype,
       type = "l", layout = c(1, 2),
       main = "Average Steps: Weekday vs Weekend",
       xlab = "Interval", ylab = "Average Steps")
