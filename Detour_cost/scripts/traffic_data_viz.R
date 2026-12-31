# Traffic Analysis
# Author: E MacLean
# Date Created: Dec 30, 2026
# Modified: None
################
#Purpose of this script is to visualize the traffic data we have

#load libraries
library(ggplot2)
library(here)
library(tidyverse)

#load data
traffic_og <- read_csv(here("traffic_study_data",
                         "traffic_data.csv"))

#making a scatterplot to understand peak use periods of the bridge

#northbound plot, not showing any counts that equal zero
peak_use_nb <- ggplot(subset(traffic_og, direction == "nb" & count != 0),
                             (aes(time, count, color = date))) +
  geom_point() +
  theme_bw()
peak_use_nb
#southbound plot, not showing any counts that equal zero
peak_use_sb <- ggplot(subset(traffic_og, direction == "sb" & count != 0),
                      (aes(time, count, color = date))) +
  geom_point() +
  theme_bw()
peak_use_sb

#histogram
#northbound
hist_nb <- ggplot(subset(traffic_og, direction == "nb"), 
                  aes(x = as.numeric(time) / 3600, weight = count)) +
  geom_histogram(binwidth = 1, boundary = 0, closed = "left", color = "white") +
  stat_bin(binwidth = 1, boundary = 0, closed = "left",
           geom = "text", aes(label = after_stat(count)), vjust = -0.5) +
  labs(x = "hour of day", y = "total count") +
  ggtitle("northbound traffic counts, all days") +
  theme_bw()
hist_nb
#southbound
hist_sb <- ggplot(subset(traffic_og, direction == "sb"), 
                  aes(x = as.numeric(time) / 3600, weight = count)) +
  geom_histogram(binwidth = 1, boundary = 0, closed = "left", color = "white") +
  stat_bin(binwidth = 1, boundary = 0, closed = "left",
           geom = "text", aes(label = after_stat(count)), vjust = -0.5) +
  labs(x = "hour of day", y = "total count") +
  ggtitle("southbound traffic counts, all days") +
  theme_bw()
hist_sb


















