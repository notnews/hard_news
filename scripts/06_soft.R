#####################################################################################
##
##    File Name:        03_soft.R
##    Date:             2020-03-22
##    Author:           Daniel Weitzel
##    Email:            daniel.weitzel@utexas.edu
##    Purpose:          Hard/soft news analysis of the F8 data
##    Date Used:        2020-03-22
##    Data Used:        sample_coded_1000.zip
##    Output File:      (none)
##    Data Output:      
##    Data Webpage:     (none)
##    Log File:         (none)
##    Notes:            
##
#####################################################################################

## Libraries 
library("tidyverse")
library("scales")
library("wesanderson")
library("ggrepel")

## Load the data
source("scripts/network_sample.R")

############################################################################################
## Majority Coding 
df_f8_soft <-
  with(df_f8, annual_shares(year, news_majority, c("hard", "soft"))) %>%
  rename(news_majority = label, prob_news = share) %>%
  mutate(label = if_else(year == max(year), news_majority, NA_character_))

## Table of soft news per year 

df_f8_soft %>% 
  filter(news_majority == "soft") %>% 
  unique() %>% 
  head(n=20)

df_f8_soft %>% 
  filter(news_majority == "soft") %>% 
  unique() %>% 
  tail(n=20)


## Plotting the proportion of hard and soft news over time 
df_f8_soft %>% 
  ggplot(aes(x = year, y = prob_news, group = news_majority, color = news_majority)) + 
  geom_line(aes(color = news_majority), linewidth = 1) +
  scale_color_manual(values = wes_palette("IsleofDogs1")) +
  scale_x_continuous(breaks= pretty_breaks(n = 10)) +
  scale_y_continuous(breaks= pretty_breaks(n = 10)) +
  theme_minimal(base_size = 20) + 
  theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "none") +
  labs(y= "Proportion of News", x = "Year", color = "News Type") + 
  geom_text_repel(aes(label = label), nudge_x = 1, direction = "both", na.rm = TRUE, size = 7)
ggsave("figs/fig_prob_news_all.pdf", width = 13.92, height = 9.58)
ggsave("figs/fig_prob_news_all.png", width = 13.92, height = 9.58)
ggsave("figs/fig_prob_news_all.jpeg", width = 13.92, height = 9.58)

## Proportion of soft news by channel, generation of the data set for graphs and models
df_f8_soft_channel <-
  df_f8 %>% 
  group_by(year, channel) %>%
  summarise(prob_news = sum(news_majority == "soft", na.rm = TRUE) / n(), .groups = "drop")

stopifnot(
  nrow(df_f8_soft_channel) == 156,
  sum(df_f8_soft_channel$prob_news == 0) == 26,
  with(subset(df_f8_soft, year == 1968 & news_majority == "soft"), identical(prob_news, 4 / 45))
)

## Graph 
df_f8_soft_channel  %>% 
  ggplot(aes(x = year, y = prob_news)) + 
  geom_line(aes(color = channel), linewidth = 1) +
  scale_x_continuous(breaks= pretty_breaks()) + ylim(0,1) +
  theme_minimal(base_size = 20) + 
  scale_color_manual(values = wes_palette("IsleofDogs1")) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(y= "Proportion of Soft News", x = "Year", color = "Channel")
ggsave("figs/fig_prob_soft_channel.pdf", width = 13.92, height = 9.58)
ggsave("figs/fig_prob_soft_channel.png", width = 13.92, height = 9.58)

############################################################################################
## Unanimous coding 
## Same as above but instead of majority coding we are using unanimous coding results 
df_f8_soft <-
  with(df_f8, annual_shares(year, news, c("hard", "soft"))) %>%
  rename(news = label, prob_news = share) %>%
  mutate(label = if_else(year == max(year), news, NA_character_))

## Table of soft news per year 
df_f8_soft %>% 
  filter(news == "soft") %>% 
  unique() %>% 
  head(n=20)

df_f8_soft %>% 
  filter(news == "soft") %>% 
  unique() %>% 
  tail(n=20)

## Plotting the proportion of hard and soft news over time 
df_f8_soft %>% 
  ggplot(aes(x = year, y = prob_news, group = news, color=news)) + 
  geom_line(aes(color = news), linewidth = 1) +
  scale_color_manual(values = wes_palette("IsleofDogs1")) +
  scale_x_continuous(breaks= pretty_breaks(n = 10)) +
  scale_y_continuous(breaks= pretty_breaks(n = 10)) +
  theme_minimal(base_size = 20) + 
  theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "none") +
  labs(y= "Proportion of News", x = "Year", color = "News Type") + 
  geom_text_repel(aes(label = label), nudge_x = 1, direction = "both", na.rm = TRUE, size = 7)
ggsave(filename = file.path("figs","fig_prob_news_all_unanimous.pdf"), width = 13.92, height = 9.58)                        

## Proportion of soft news by channel, generation of the data set for graphs and models
df_f8_soft_channel <-
  df_f8 %>% 
  group_by(year, channel) %>%
  summarise(prob_news = sum(news == "soft", na.rm = TRUE) / n(), .groups = "drop")

## Graph 
df_f8_soft_channel  %>% 
  ggplot(aes(x = year, y = prob_news)) + 
  geom_line(aes(color = channel), linewidth = 1) +
  scale_x_continuous(breaks= pretty_breaks()) + ylim(0,1) +
  theme_minimal(base_size = 20) + 
  scale_color_manual(values = wes_palette("IsleofDogs1")) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(y= "Proportion of Soft News", x = "Year", color = "Channel")
ggsave(filename = file.path("figs","fig_prob_soft_channel_unanimous.pdf"), width = 13.92, height = 9.58)                        



