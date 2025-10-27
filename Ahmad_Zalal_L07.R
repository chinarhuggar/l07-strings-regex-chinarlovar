# L07: strings ----
# Stat 301-1

# load packages ----
library(tidyverse)
library(babynames)

# Exercises ----

## Ex 1 ----


## Ex 5: 
str_length("Anna") 

#even 
# length("Anna")/2 = 2
str_sub("Anna", start = 2, end = 3) 
#odd
#length(ava)/2 = 1.5
str_sub("Ava", start = 2, end = 2) 
#length(abcde)/2 = 2.5
str_sub("Ava", start = 3, end = 3) 


# option 1  
# if_else 

babynames |> 
  mutate(
    name_len = str_length(name),
    mid_letter = if_else(
      name_len %% 2 == 0,
      str_sub(name, start = name_len/2, end = name_len/2 + 1),
      str_sub(name, start = ceiling(name_len/2), end = ceiling(name_len/2)
              )
      )
    ) 

#option 2  

babynames |> 
  mutate(
    name_len = str_length(name),
    mid_letter = if_else(
      name_len %% 2 == 0,
      str_sub(name, 
              start = name_len/2, 
              end = name_len/2 + 1),
      str_sub(name, 
              start = ceiling(name_len/2), 
              end = ceiling(name_len/2))
      ),
      alt_solution = str_sub(name, 
                        start = ceiling(name_len/2),
                        end = floor(name_len/2) + 1)
                        )

#Ex 8: 

phone1 <- "(987)654-3210" 
phone2 <- "987-654-3210" 
phone3 <- "9876543210" 

bad_num <- "7654321"

expr <- "[\\(]*[0-9]{3}"

str_view(phone1, pattern = expr)
str_view(phone2, pattern = expr)
str_view(phone3, pattern = expr)


#match the entire string, first working ex entire string should be blue i.e. all phone1,2,3, breaks where partial matches, and bad num doesn't even show 





