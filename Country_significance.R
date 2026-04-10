library(httr)
library(stringr)   
library(tidyverse)
library(dplyr)
library(ggplot2)


node_metrics <- readRDS("node_metrics.rds")


#convert to contingency table
contingency <- table(node_metrics$countries_factor, node_metrics$community)

contingency_clean <- contingency[rowSums(contingency) > 0, colSums(contingency) > 0]


#run test
fisher_result <- fisher.test(contingency, 
                             simulate.p.value = TRUE, 
                             B = 10000)
print(fisher_result)


row_margins <- margin.table(contingency, 1)
col_margins <- margin.table(contingency, 2)
n <- sum(contingency)
expected <- outer(row_margins, col_margins) / n

# Calculate Pearson residuals
residuals <- (contingency - expected) / sqrt(expected)

# Calculate standardized residuals 
std_residuals <- residuals / sqrt((1 - row_margins/n) %*% t(1 - col_margins/n))

# Convert to data frame 
residual_df <- as.data.frame(as.table(std_residuals))
names(residual_df) <- c("Country", "Community", "StdResidual")

# Add significance (|residual| > 2 indicates significant association at approx p < 0.05)
residual_df$Significant <- abs(residual_df$StdResidual) > 2
residual_df$Stars <- cut(residual_df$StdResidual,
                         breaks = c(-Inf, -3, -2, 2, 3, Inf),
                         labels = c("---", "--", "ns", "++", "+++"))


#Apply FDR correction
pvals <- 2 * pnorm(-abs(std_residuals))
pvals_adj <- p.adjust(pvals, method = "BH")
residual_df$pvals_adj <- as.vector(pvals_adj)
residual_df$Significant_adj <- residual_df$pvals_adj < 0.05
residual_df$Stars_adj <- cut(residual_df$pvals_adj,
                             breaks = c(-Inf, 0.001, 0.01, 0.05, Inf),
                             labels = c("0.001", "0.01", "0.05", "ns"))

# View most significant positive associations
residual_df %>%
  filter(Significant, StdResidual > 0) %>%
  arrange(desc(StdResidual)) %>%
  head(10)

# View most significant negative associations (under-representation)
residual_df %>%
  filter(Significant, StdResidual < 0) %>%
  arrange(StdResidual) %>%
  head(10)


residual_df$Direction <- ifelse(residual_df$std_residuals > 0,
                                "overrepresented",
                                "underrepresented")

# Create a heatmap of standardized residuals
residual_df %>%
  mutate(
    Country = as.character(Country),
    Community = as.character(Community),
    ResidualCat = cut(StdResidual, 
                      breaks = c(-Inf, -3, -2, 2, 3, Inf),
                      labels = c("Strong negative", "Moderate negative", 
                                 "Not significant", "Moderate positive", "Strong positive"))
  ) %>%
  ggplot(aes(x = Community, y = Country, fill = ResidualCat)) +
  geom_tile(color = "white") +
  scale_fill_manual(values = c("Strong negative" = "darkred",
                               "Moderate negative" = "lightcoral",
                               "Not significant" = "white",
                               "Moderate positive" = "lightblue",
                               "Strong positive" = "darkblue")) +
  labs(title = "Country-Community Associations",
       subtitle = "Red = Under-represented, Blue = Over-represented",
       fill = "Association") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


# Create a heatmap of standardized residuals after B&H ajustment 
residual_df %>%
  mutate(
    Country = as.character(Country),
    Community = as.character(Community),
    Stars_adj = as.character(Stars_adj)
  ) %>%
  ggplot(aes(x = Community, y = Country, fill = Stars_adj)) +
  geom_tile(color = "white") +
  scale_fill_manual(values = c("0.001" = "darkred",
                               "0.01" = "lightcoral",
                               "0.05" = "pink",
                               "ns" = "grey")) +
  labs(title = "Country-Community Associations",
       subtitle = "Red = Under-represented, Blue = Over-represented",
       fill = "Association") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

table(as.character(residual_df$pvals_adj))

