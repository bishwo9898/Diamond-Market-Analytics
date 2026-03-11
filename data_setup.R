library(tidyverse)
library(ggplot2)

data(diamonds)

glimpse(diamonds)


head(diamonds)

diamonds_summary <- diamonds %>%
  group_by(cut) %>%
  summarise(
    avg_price = mean(price),
    avg_carat = mean(carat),
    count = n()
  )

diamonds_summary

ggplot(diamonds_summary, aes(x = cut, y = avg_price)) +
  geom_col()

