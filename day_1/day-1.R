library(here)
library(tidyverse)

file = here("day_1","input.txt")
ids <- read.delim(file)

counts <- ids %>% 
  group_by(ids) %>% 
  summarise(N=n()) %>% 
  arrange(desc(N))
  
top_three <- counts %>% slice_head(n= 3)
bot_three <- counts %>% slice_tail(n= 3)

prod(top_three$ids)
prod(bot_three$ids)