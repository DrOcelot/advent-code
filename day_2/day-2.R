library(here)
library(tidyverse)

file = here("day_2","input.txt")
program <- readLines(file)

#turn column into a numeric next position modulo 6 based then calculate distance
prog_vec <- as.data.frame(str_split_1(program, ""), col.names = c("current_pos"))
prog_vec <- prog_vec %>% 
  rename(current_pos = `str_split_1(program, "")`) %>% 
  add_row(current_pos="r", .before = 1) %>% 
  mutate(
    current_pos = current_pos %>% 
      recode_values(
        "r" ~ 0,
        "o" ~ 1,
        "y" ~ 2,
        "g" ~ 3,
        "b" ~ 4,
        "v" ~ 5,
      ),
    distance = ((lead(current_pos)-current_pos)%%6), 
    distance = if_else(distance == 0.0, 6.0, distance)
  ) 
total <- na.omit(prog_vec$distance) %>% reduce(`+`)
print(total)

#same as before but order rvbgyo first
max_vec <- as.data.frame(str_split_1(program, ""), col.names = c("current_pos"))
max_vec <- max_vec %>% 
  rename(current_pos = `str_split_1(program, "")`) %>% 
  add_row(current_pos="r", .before = 1) %>% 
  arrange(factor(current_pos, levels = c("r","v","b","g","y","o"))) %>% 
  mutate(
    current_pos = current_pos %>% 
      recode_values(
        "r" ~ 0,
        "o" ~ 1,
        "y" ~ 2,
        "g" ~ 3,
        "b" ~ 4,
        "v" ~ 5,
      ),
    distance = ((lead(current_pos)-current_pos)%%6),
    distance = if_else(distance == 0.0, 6.0, distance)
  ) 
total <- na.omit(max_vec$distance) %>% reduce(`+`)
print(total)