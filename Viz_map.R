library(plotly)
library(fbrir)
cran = CRAN$new()
cran$InstallPackages(c("igraph", "ggplot2", "dplyr", "viridis") )
library(igraph)
library(ggplot2)
library(dplyr)
library(viridis)

edges <- readRDS("Anon_edge_table.rds")
node_metrics <- readRDS("Anon_node_metrics.rds")
node_metrics <- node_metrics %>% distinct()

pages <- readRDS("pages_info.rds")
pages <- pages %>% distinct()

#create graph

g <- graph_from_data_frame(edges[, c("Source", "Target")], directed = TRUE)



# Verify network metrics
verification <- data.frame(
  nodes = vcount(g),
  edges = ecount(g),
  density = edge_density(g),
  diameter = diameter(g, directed = FALSE),
  avg_path_length = mean_distance(g, directed = FALSE),
  transitivity = transitivity(g, type = "global"),
  components = components(g)$no,
  giant_component_size = max(components(g)$csize)
)

print("=== NETWORK GLOBAL METRICS ===")
print(verification)


edges$Source <- as.character(edges$Source) 
edges$Target <- as.character(edges$Target) 

temp_g <- graph_from_data_frame(edges[, c("Source", "Target")], directed = TRUE)

set.seed(123)
layout_coords <- layout_with_fr(temp_g)

#  Add coordinates 
node_metrics$x <- layout_coords[, 1]
node_metrics$y <- layout_coords[, 2]

edges_for_plot <- edges %>%
  left_join(node_metrics %>% select(node, x, y), by = c("Source" = "node")) %>%
  rename(x_from = x, y_from = y) %>%
  left_join(node_metrics %>% select(node, x, y), by = c("Target" = "node")) %>%
  rename(x_to = x, y_to = y)

# plot with color as community
ggplot() +
  # Edges
  geom_segment(data = edges_for_plot,
               aes(x = x_from, y = y_from, xend = x_to, yend = y_to),
               color = "grey80", linewidth = 0.1, alpha = 0.3) +
  # Nodes 
  geom_point(data = node_metrics,
             aes(x = x, y = y, 
                 color = as.factor(community),  
                 size = total_degree),  
             alpha = 0.8) +
  scale_color_viridis_d(option = "turbo", begin = 0, end =1) +
  scale_size_continuous(range = c(2, 8)) +
  theme_void() +
  labs(title = "Network Visualization",
       color = "Community", size = "Degree")

edges$Source <- as.character(edges$Source) 
edges$Target <- as.character(edges$Target) 

temp_g <- graph_from_data_frame(edges[, c("Source", "Target")], directed = TRUE)

set.seed(123)
layout_coords <- layout_with_fr(temp_g)

#  Add coordinates 
node_metrics$x <- layout_coords[, 1]
node_metrics$y <- layout_coords[, 2]

edges_for_plot <- edges %>%
  left_join(node_metrics %>% select(node, x, y), by = c("Source" = "node")) %>%
  rename(x_from = x, y_from = y) %>%
  left_join(node_metrics %>% select(node, x, y), by = c("Target" = "node")) %>%
  rename(x_to = x, y_to = y)

# plot with color as country
ggplot() +
  # Edges
  geom_segment(data = edges_for_plot,
               aes(x = x_from, y = y_from, xend = x_to, yend = y_to),
               color = "grey80", linewidth = 0.1, alpha = 0.3) +
  # Nodes 
  geom_point(data = node_metrics,
             aes(x = x, y = y, 
                 color = as.factor(countries_factor),  
                 size = total_degree),  
             alpha = 0.8) +
  scale_color_viridis_d(option = "turbo", begin = 0, end =1) +
  scale_size_continuous(range = c(2, 8)) +
  theme_void() +
  labs(title = "Network Visualization",
       color = "Country", size = "Degree")



# Create custom tooltip text with relevant information
node_metrics$hover_text <- with(node_metrics, 
                                paste(
                                  "<b>Node:</b>", label,
                                  "<b>Followers:</b>", follower_count,
                                  "<b>Country:</b>", countries,
                                  "<br><b>Community:</b>", community,
                                  "<br><b>Role:</b>", role,
                                  "<br><b>Indegree:</b>", indegree,
                                  "<br><b>Outdegree:</b>", outdegree,
                                  "<br><b>Total Degree:</b>", total_degree,
                                  "<br><b>Betweenness:</b>", round(betweenness, 2)
                                )
)

#plot with color as community
p <- ggplot() +
  geom_segment(data = edges_for_plot,
               aes(x = x_from, y = y_from, xend = x_to, yend = y_to),
               color = "grey80", linewidth = 0.1, alpha = 0.3) +
  geom_point(data = node_metrics,
             aes(x = x, y = y, 
                 color = as.factor(community),
                 size = total_degree,
                 text = hover_text),  
             alpha = 0.8) +
  scale_color_viridis_d(option = "turbo", begin = 0, end =1) +
  scale_size_continuous(range = c(2, 8)) +
  theme_void() +
  labs(title = "Interactive Network - Hover over nodes",
       color = "Community", size = "Degree")

# Convert to interactive plotly
ggplotly(p, tooltip = "text")



# Create custom tooltip text with relevant information
node_metrics$hover_text <- with(node_metrics, 
                                paste(
                                  "<b>Node:</b>", label,
                                  "<b>Followers:</b>", follower_count,
                                  "<b>Country:</b>", countries,
                                  "<br><b>Community:</b>", community,
                                  "<br><b>Role:</b>", role)
)


# plot with color as country
p <- ggplot() +
  geom_segment(data = edges_for_plot,
               aes(x = x_from, y = y_from, xend = x_to, yend = y_to),
               color = "grey80", linewidth = 0.1, alpha = 0.3) +
  geom_point(data = node_metrics,
             aes(x = x, y = y, 
                 color = as.factor(countries_factor),
                 size = total_degree,
                 text = hover_text),  
             alpha = 0.8) +
  scale_color_viridis_d(option = "turbo", begin = 0, end =1) +
  scale_size_continuous(range = c(2, 8)) +
  theme_void() +
  labs(title = "Interactive Network - Hover over nodes",
       color = "Country", size = "Degree")

# Convert to interactive plotly
ggplotly(p, tooltip = "text")

