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

#----------TASK 2--------

total_rotations <- 0
for(square in 2:nrow(forest)){ #nrow(forest)
  for(pos in 1:(square-1)){
    #initialise a square matrix of shape squareXsquare
    tree_pattern <- matrix(0L, nrow = square, ncol = square)
    #initialise a vector with the smae length as the squares edge then assign a 1 at a single position
    pattern_edge = integer(square)
    pattern_edge[pos] = 1L
    #assign the top and right of the matrix that pattern OR-wise
    tree_pattern[1,] <- (tree_pattern[1,] | pattern_edge)
    tree_pattern[,square] <- (tree_pattern[,square] | pattern_edge)
    #reverse the pattern then assign the left and bottom of the matrix the reversed pattern OR-wise
    reversed_edge = rev(pattern_edge)
    tree_pattern[square,] <- (tree_pattern[square,] | reversed_edge)
    tree_pattern[,1] <- (tree_pattern[,1] | reversed_edge)
    #print(tree_pattern)

    #check for tree pattern in the forest.
    for (rows in 1:(nrow(forest) - square + 1)) { #nrow(forest) - square + 1
      for (cols in 1:(ncol(forest) - square + 1)) { #ncol(forest) - square + 1
        copse <- forest[rows:(rows+nrow(tree_pattern)-1),cols:(cols+ncol(tree_pattern)-1)]
        if(identical(tree_pattern,(tree_pattern * copse))){
          total_rotations <- total_rotations+1
        }
      }
    }
  }
}

print(total_rotations)

# There is almost certainly a less processor intensive way of doing this
# but I am hungry and need to make dinner

