# Script for data wrangling and descriptive stats of Cinxia seminar schedule 2023-2025

# Open R project in main folder


# Load packages & set up R environment ####
#---------------------------------------------------------------
library(tidyverse)
library(data.table)
library(readxl)

library(cowplot)
theme_set(theme_cowplot()) # white background instead of grey -> don't load if want grey grid



# Load & clean data ####
#---------------------------------------------------------------

# Extract sheet names
sheets <- excel_sheets("data/20251126_Cinxia Lab seminars.xlsx")
sheets


# Look at meeting schedules
sheets_schedule <- sheets[grepl("meetings", tolower(sheets))]
sheets_schedule


# Read in and clean schedule data
d_seminar <- lapply(sheets_schedule, function(X){ # for each schedule:
  
  # Read in sheet
  schedule <- read_xlsx(path = "data/20251126_Cinxia Lab seminars.xlsx", sheet = X, skip = 2)
  
  # Older sheets have spring and fall next to each other, clean up:
  if( length(colnames(schedule)[grepl("\\w+...\\d+", colnames(schedule))]) > 0 ){ 
    
    # clean column names
    clean_colnames <- colnames(schedule)
    clean_colnames[grepl("\\w+...\\d+", clean_colnames)] <- gsub("(\\w+)...\\d+", "\\1", clean_colnames[grepl("\\w+...\\d+", clean_colnames)])
    colnames(schedule) <- clean_colnames
    
    # restructure to long tidy format
    schedule <- schedule %>% 
      pivot_longer(cols = everything(), names_to = c(".value"), names_pattern = "(.+)")
    
    # remove empty rows and repeated column names
    schedule <- filter(schedule, !is.na(Date) & Date != "Date") 
    
    # remove empty columns
    schedule <- schedule[, colSums(!is.na(schedule)) > 0] 
  }
  
  colnames(schedule) <- tolower(colnames(schedule))
  schedule$year <- gsub("(\\d+) \\w+", "\\1", X)
  
  return(schedule)
})
lapply(d_seminar, head)                    


# --- Ideas for more data cleaning ---
# > clean up dates to have same format across years
# > Fix columns without columns names but that do have some non empty rows
# > check for typos in people's names
# > ...


# Descriptive stats ####
#---------------------------------------------------------------

# Q1: How often did X host the Cinxia meeting?
d_host <- lapply(d_seminar, function(X) select(X, year, date, host, topic)) %>% data.table::rbindlist()
head(d_host)

X <- "Arthur" # fill in person you are interested in

d_host$ind_host <- grepl(tolower(X), tolower(d_host$host)) # returns TRUE for rows where X was host
d_ind <- aggregate(ind_host ~ year, d_host, sum) # TRUE = 1, FALSE = 0
d_ind$year_num <- gsub("(\\d{4})\\d{4}", "\\1", d_ind$year) %>% as.integer()

# -- Plot pattern over time
ggplot(data = d_ind, aes(x = year_num, y = ind_host)) +
  geom_hline(yintercept = 0, linetype = "dashed", size = 1, col = "grey") +
  geom_point(size = 4) + 
  geom_line() +
  labs(y = paste0("# meetings hosted by ", X)) +
  theme(axis.text = element_text(size = 14), axis.title.x = element_blank(), axis.title.y = element_text(size = 18))


# Q2: How often did everyone host the Cinxia meeting?
# [add your code]


# Q3: How many meeting per year?
# [add your code]

d_host %>% 
  drop_na(host, date, topic) %>% 
  mutate(
    date = tolower(date), 
    year_num = gsub("(\\d{4})\\d{4}", "\\1", year) %>% as.integer()
  ) %>% 
  filter(str_detect(date, "holiday", negate = T)) %>% 
  group_by(year_num) %>% 
  summarise(n = n()) %>% 
  ungroup() %>% 
  ggplot(aes(x = year_num, y = n)) +
  geom_col(fill = "#ff7200", color = "grey20") +
  labs(y = "# Cinxia meetings per year") +
  theme(axis.text = element_text(size = 14), axis.title.x = element_blank(), axis.title.y = element_text(size = 18))



# Q3: ...?
# [add your code]

