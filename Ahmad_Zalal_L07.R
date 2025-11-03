# L07: strings ----
# Stat 301-1

# load packages ----
library(tidyverse)
library(babynames)
library(stringr) 

#notes 
data(starwars)

# Exercises ----

## Ex 1 ----

string1 <- "He said \"That's amazing!\""

string2 <- "\\a\\b\\c\\d"

string3 <- "\\\\\\\\\\\\"

# Ex 2: 

It seems str_c will fail if it has any NA values or if the lengths of arguments arent
compatible


# for str_c(letters[1:2], letters[1:3]), i get an error because str_c() requires compatible lengths.


As for paste0, it will work even with an NA argument or incompatible argument lengths.

paste0("hi ", NA) 
paste0(letters[1:2], letters[1:3])


# Ex 3: 

paste():

#| echo: FALSE

paste("1st", "2nd", "3rd", sep = ", ")

paste0():


paste0("1st", "2nd", "3rd", sep = ", ")

recreating paste() with str_c()

str_c("I", "love", "books", sep = " ")

# Ex 4: 

greek <- c("This is the Greek letter Zeta: \u03b6. It is the sixth letter of the Greek alphabet.")

greek |> 
  knitr::kable()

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
#Ex 6: 

my_string <- "R Programming is Fun!"
vowel_count <- str_count(my_string, "[aeiouAEIOU]")
print(paste("Number of vowels:", vowel_count))

babynames |>
  mutate(
    vowel_count = str_count(name, "[aeiouAEIOU]")
  )

# Ex 7: 

new_str_to_lower <- function(x) {
  upper_case <- LETTERS
  lower_case <- letters
  changed <- setNames(lower_case, upper_case)
  
  str_replace_all(x, changed) 
}

new_str_to_lower("I LOVE CODING SOMETIMES") 
new_str_to_lower("I LOVE LISTENING TO LORDE, BON IVER, AND BJORK!") 

#Ex 8: 

phone1 <- "(987)654-3210" 
phone2 <- "987-654-3210" 
phone3 <- "9876543210" 

bad_num <- "7654321"

expr <- "^(\\([0-9]{3}\\)[0-9]{3}-[0-9]{4}|[0-9]{3}-[0-9]{3}-[0-9]{4}|[0-9]{10})$"

str_view(phone1, pattern = expr)
str_view(phone2, pattern = expr)
str_view(phone3, pattern = expr)
str_view(bad_num, pattern = expr)

#match the entire string, first working ex entire string should be blue i.e. all phone1,2,3, breaks where partial matches, and bad num doesn't even show 


# "'\ 

str_view('"\'\\', pattern = c('"\'\\\\'))

#regex symbols need \\ to escape in pattern 
# non regex symbols only need \
str_view('"$^$"', )

 # Ex 9: 

txt1 <- "\"'\\"
txt2 <- "\"$^$\""

str_view(txt1)
str_view(txt2) 

# Ex 10: 

# Ex 11: 

data(words)
words <- words |> 
  as_tibble() |> 
  rename(word = value)
## f. Contain a vowel-consonant pair. 

words |> 
  filter(str_detect(word, "[aeiou][^aeiou]"))

# h. Only consist of repeated vowel-consonant pairs.
# let's look for two consonants or two vowels in row. 
# those are all that cases that do NOT satisfy vowel-consonant pairs

words |> 
  filter(!str_detect(word, "[^aeiou][^aeiou] | [aeiou][aeiou] ")) 

# does starting with consonant count as vowel-consonant? 
# filter out starting with consonant 

words |> 
  filter(!str_detect(word, "[^aeiou][^aeiou] | [aeiou][aeiou] ")) 

words[str_detect(words, "^([aeiou][^aeiou])+$)"]


A)

str_subset(words, "^y")

B) 

str_subset(words, "^[^y]")

C)

str_subset(words, "x$")


D)

str_subset(words, "^[A-Za-z]{3}$")


E) 

str_subset(words, "^[A-Za-z]{7,}$")


F) 


data(words)
words <- words |> 
  as_tibble() |> 
  rename(word = value)

str_subset(words$word, "[aeiou][^aeiou]") |> 
  knitr::kable()



G) 

data(words)
words <- words |> 
  as_tibble() |> 
  rename(word = value)

str_subset(words, "([aeiou][^aeiou]){2,}") |> 
  knitr::kable()



H) 

data(words)
word <- words |> 
  as_tibble() |> 
  rename(word = value) 

str_subset(words, "^([aeiou][^aeiou])+$") |>
  knitr::kable()

# Ex 13: 

A *single*)

#| echo: FALSE

str_subset(words, "^x|x$")


A *multiple*)


words[str_detect(words, "^x") | str_detect(words, "x$")]


B *single*)


str_subset(words, "^[aeiou].*[^aeiou]$")



B *multiple*)


words[str_detect(words, "^[aeiou]") & str_detect(words, "[^aeiou]$")]


Since both codes returned a "character(0)" we know that no words in the words dataframe contain at least one of each different vowel.

C *single*)

str_subset(words, "(?=.*a)(?=.*e)(?=.*i)(?=.*o)(?=.*u)")



C *multiple*)

words[str_detect(words, "a") & str_detect(words, "e") & 
        str_detect(words, "i") & str_detect(words, "o") & 
        str_detect(words, "u")] 

# Ex 14: 


words <- c("believe", "ceiling", "receive", "science", "weird", "their", "ancient")

# "ie" not after "c" so it follows the rule
str_view(words, "(?<!c)ie")

# "ei" after "c" so it follows the rule
str_view(words, "cei")

# "ie" after "c" or "ei" not after "c" which breaks the rule
str_view(words, "cie|(?<!c)ei") 

# Study  

tinder_profile |>
  summarise(
    users_w_school = sum(!is.na(schools) & schools != ""),
    users_w_job = sum(!is.na(jobs) & jobs != "")
  )
 
# Grad Challenge 

tinder_grad <- tinder_profile |>
  mutate(
    school_name = str_extract(schools, '(?<="name":")[^"]+'),
    job_title = str_extract(jobs, '(?<="title":")[^"]+')
  ) 

tinder_grad |> 
  select(ID, school_name, job_title)
