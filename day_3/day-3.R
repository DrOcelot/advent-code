library(here)
library(tidyverse)

file = here("day_3","input.txt")
trees <- str_split_1(
  gsub("\n","",readChar(file, nchars = (141*142))), #newlines count as a character hence 141*142
  ""
) 
forest <- matrix(as.integer(trees=="#") ,nrow = 141, ncol = 141, byrow = TRUE)

#--------- TASK 1 ----------
count_squares <- function(copse){
  square_count <- 0
  for (rows in 2:nrow(copse)) {
    #find each tree in col and check if that tree pair square has trees in all corners
    if(copse[rows,1]){
      if(copse[1,rows] & copse[rows,rows]){
        square_count <- square_count +1
      }
    }    
  }
  return(square_count)
}
total_squares <- 0
#loop through each element of the matrix searching for a tree
for (rows in 1:nrow(forest)) {
  for (cols in 1:ncol(forest)) {
    #if there is a tree then create a copse (a square sub matrix from that tree to the r/b edge)
    if(forest[rows, cols]){
      if(nrow(forest)-rows >= ncol(forest)-cols){
        dim <- ncol(forest)-cols
      }else{
        dim <- nrow(forest)-rows
      }
      if(dim >= 1){
        copse <- forest[rows:(rows+dim),cols:(cols+dim)]
        total_squares <- total_squares + count_squares(copse)
      }
    }
  }
}

print(total_squares)