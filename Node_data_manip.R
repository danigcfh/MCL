library(plotly)
library(fbrir)
cran = CRAN$new()
cran$InstallPackages(c("igraph", "ggplot2", "dplyr", "viridis") )
library(igraph)
library(ggplot2)
library(dplyr)
library(viridis)

#import data
edges <- readRDS("Anon_edge_table.rds")
node_metrics <- readRDS("Anon_node_metrics.rds")
node_metrics <- node_metrics %>% distinct()

pages <- readRDS("pages_info.rds")
pages <- pages %>% distinct()


#mutate df with extra info
node_metrics <- node_metrics %>% mutate(node = as.character(node),
                                        label = node,
                                        countries = NA, 
                                        description = NA,
                                        follower_count = NA
)


#add page level info to nodes based on MLC id

ids <- pages$id
pages$id <- as.numeric(pages$id)
node_metrics$node <- as.numeric(node_metrics$node)

for(i in 1:nrow(pages)){
  page <- pages[i,]
  followers <- as.numeric(page$follower_count)
  id <- as.numeric(page$id)
  if(length(followers) >1){print(page$id)
    next}
  if(id %in% unique(node_metrics$node)){
    #add appropriate level of information based on wether it's the downloadable subset or not 
    if(followers > 15000){
      node_metrics$label[node_metrics$node==id] <- ifelse(!is.na(page$name), page$name, node_metrics$node)
      node_metrics$countries[node_metrics$node==id] <- page$all_countries
      node_metrics$description[node_metrics$node==id] <- page$description
      node_metrics$follower_count[node_metrics$node==id] <- page$follower_count
    }
    if(followers < 15000){
      node_metrics$label[node_metrics$node==id] <- ifelse(!is.na(page$id), page$id, node_metrics$node)
      node_metrics$countries[node_metrics$node==id] <- page$all_countries
      node_metrics$description[node_metrics$node==id] <- NA
      node_metrics$follower_count[node_metrics$node==id] <- "<15k"
    }
  }
}
node_metrics$node <- as.character(node_metrics$node)

# Create a data frame with row indices and corresponding countries 
# Information added based on page names provided through the API 
updates <- data.frame(
  row = c(3, 5, 11, 27, 30,
          31, 34, 35, 53, 57,
          58, 60, 68, 81, 92,
          94,97, 109, 114, 117,
          130,178, 187, 192, 193,
          242,251, 252, 253, 254,
          256,269, 273, 274, 279,
          295, 305, 317, 320, 336,
          339, 342, 343
  ),
  country = c("Mexico", "Argentina", "Argentina", "Argentina", "Peru",
              "Peru","Peru","Peru", "Mexico","Mexico",
              "Mexico", "Mexico","Mexico","Mexico","Argentina",
              "Colombia", "Argentina", "Argentina","Argentina","Argentina",
              "Mexico", "Costa Rica","Colombia", "Argentina", "Costa Rica",
              "Mexico", "Bolivia","Ecuador", "Ecuador", "Costa Rica",
              "Ecuador","Mexico","Mexico", "Mexico", "Mexico",
              "Paraguay","Mexico", "Argentina","Mexico", "Colombia",
              "Colombia", "Bolivia", "Colombia"
  ),
  stringsAsFactors = FALSE
)

# Loop through each update
for(i in 1:nrow(updates)) {
  row_num <- updates$row[i]
  new_country <- updates$country[i]
  
  node_metrics$countries[[row_num]] <- unique(na.omit(c(
    node_metrics$countries[[row_num]], 
    new_country)
  ))
}

#add country as factor variable
node_metrics <- node_metrics %>%
  mutate(
    countries_factor = as.factor(sapply(countries, function(x) {
      if(is.null(x) || length(x) == 0) {
        NA_character_
      } else if(length(x) == 1) {
        x[[1]]
      } else {
        "international"
      }
    }))
  )


saveRDS(node_metrics, "Anon_node_metrics.rds")


