
library(jsonlite)
library(httr)
library(stringr)   
library(tidyverse)
library(dplyr)
library(reticulate)

all_info <- readRDS("pages_info.rds")
df<- read_csv("corpus_2025.csv")


# Function to extract countries from admin_countries
extract_admin_countries <- function(admin_string) {
  if(is.na(admin_string) || admin_string == "" || admin_string == "[]") {
    return(character(0))
  }
  
  tryCatch({
    # Parse the JSON
    parsed <- fromJSON(admin_string, simplifyVector = TRUE)
    
    # Extract country names
    if(is.data.frame(parsed) && "country" %in% names(parsed)) {
      return(parsed$country)
    } else if(is.list(parsed) && !is.null(parsed$country)) {
      return(parsed$country)
    } else if(is.character(parsed)) {
      return(parsed)
    } else {
      return(character(0))
    }
  }, error = function(e) {
    countries <- str_extract_all(admin_string, '"country":"([^"]+)"')[[1]]
    if(length(countries) > 0) {
      return(str_replace(countries, '"country":"|"', ""))
    }
    return(character(0))
  })
}


# Create a dataframe with all country associations per node
all_info_countries <- all_info %>%
  select(name, location.country, page_transparency.admin_countries) %>%
  rowwise() %>%
  mutate(
    all_countries = list({
      # Get countries from direct country column
      direct <- if(!is.na(location.country) && location.country != "") {
        trimws(strsplit(as.character(location.country), ",")[[1]])
      } else {
        character(0)
      }
      
      # Get countries from admin_countries
      admin <- extract_admin_countries(page_transparency.admin_countries)
      
      # Combine and return unique countries
      unique(c(direct, admin))
    })
  ) %>%
  ungroup() %>%
  
  # Remove rows with no country information
  filter(lengths(all_countries) > 0)

#create factor variable

all_info_countries <- all_info_countries %>%
  mutate(
    countries_factor = as.factor(sapply(all_countries, function(x) {
      if(is.null(x) || length(x) == 0) {
        NA_character_
      } else if(length(x) == 1) {
        x[[1]]
      } else {
        "international"
      }
    }))
  )


#add info on countries to the page df
all_info_f <- merge(all_info, all_info_countries)
names(all_info_f)

#filter out redundant information
drop <- c("page_transparency.admin_countries","location.country",'location.city','location.country_code','location.region','location.state','location.zip', 'location.street','page_transparency.page_merges')
all_info_f <- all_info_f[,!(names(all_info_f)%in%drop)]


#save page info
saveRDS(all_info_f, "pages_info.rds")



#create variables for post df
df$suface_public_df <- FALSE
df$surface_follower_count <- 0
df$owner_public_df <- FALSE
df$owner_follower_count <- 0

#identify ids
ids <- unique(all_info_f$id)
df$surface.id <- as.character(df$surface.id)

#match page-level info to post-level df
for (id in ids){
  df$surface_follower_count<- as.numeric(df$surface_follower_count)
  all_info_f$follower_count <- as.numeric(all_info_f$follower_count)
  df$owner_follower_count<- as.numeric(df$owner_follower_count)  
  
  #identify downloadable subset by follower count
  df$surface_follower_count[df$surface.id==id] <- all_info_f$follower_count[all_info_f$id == id]
  df$surface_public_df[df$surface.id==id] <- ifelse(all_info_f$follower_count[all_info_f$id == id]<15000, FALSE, TRUE)
  
  df$owner_follower_count[df$post_owner.id==id] <- all_info_f$follower_count[all_info_f$id == id]
  df$owner_public_df[df$post_owner.id==id] <- ifelse(all_info_f$follower_count[all_info_f$id == id] <15000, FALSE, TRUE)
}



#save
write_csv(df, "corpus_2025.csv")

