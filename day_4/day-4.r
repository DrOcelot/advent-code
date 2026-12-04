library(here)
library(tidyverse)
library(gtools)

file = here("day_4","input.txt")
barcodes <- data.frame(readLines(file)) %>% rename(barcode = 1)

print(max(nchar(barcodes$barcode)))

#----------TASK1--------

#a function to check if the sequence works
seq_works <- function(barcode, opp_sec){
  # barcode and sequence lengths
  l_bar <- nchar(barcode)
  l_opp_sec <- nchar(opp_sec)
  # append sequence to itself until it is >= barcode length
  while(nchar(opp_sec) < l_bar){    
    opp_sec <- paste(opp_sec,opp_sec,sep="")  
  }
  # trim to barcode length
  opp_sec <- substring(opp_sec, 1, l_bar)
  # test the sequence againt the barcode returning flase if it doesn't work 
  # and returning the sequence length if it does
  for(pos in 1:l_bar){
    if(substring(barcode,pos,pos)=="?"){
      #move on to next iteration of the loop
    }else if(substring(barcode,pos,pos)!=substring(opp_sec,pos,pos)){
      return(FALSE)
    }
  }
  return(l_opp_sec)
}

# using the unique characters in the barcode that aren't ?s 
# test increasingly long sequences generated
seq_gen_and_test <- function(barcode){
  unique_lets <- unique(strsplit(gsub("\\?", "", barcode), "")[[1]])
  if(length(unique_lets) == 0){
    return(seq_works(barcode, "r"))
  } else{
    # interatively generate longer and longer test sequences until one works
    # when it does return the length of the test sequence
    # first try all orders of the unique letters occuring just once.
    ull <- length(unique_lets)
    for(l in ull:nchar(barcode)){
      u_perms <- permutations(
          n=ull, r=l, v= unique_lets, set = TRUE, repeats.allowed = TRUE
        ) %>% apply(1, paste, collapse = "")
      for(test_seq in u_perms){
        if(seq_l <- seq_works(barcode, test_seq)){
          return(seq_l)
        }
      }
    }
  }
}

#go through each barcode and sum up all the sequence lengths

#barcodes <- barcodes %>% 
  #rowwise() %>% 
  #mutate(seq_length = seq_gen_and_test(barcode))
  
sum_of_seq_l <- sum(barcodes$seq_length)
sum_of_seq_l

#----------- TASK 2 -----------
mega_code <- paste(barcodes$barcode, collapse = "")
sub_codes <- stringr::str_extract_all(mega_code, "(?<=\\?)[^?]+(?=\\?)")[[1]] %>% 
  unique() %>% 
  order(nchar(sub_codes), sub_codes)



