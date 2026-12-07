library(igraph)
library(Matrix)

# Ensure working directory is the project root so relative paths resolve properly
if (!file.exists("git_web_ml/musae_git_edges.csv") && file.exists("../git_web_ml/musae_git_edges.csv")) {
  setwd("..")
}

# Create output directory if it does not already exist
output_dir <- "output"
if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}

# Helper to safely save base, igraph, and lattice/Matrix plots as PNG files inside output/
save_png <- function(filename, plot_fn, width = 1000, height = 750, res = 120) {
  out_path <- file.path(output_dir, filename)
  png(filename = out_path, width = width, height = height, res = res)
  on.exit(dev.off(), add = TRUE)
  plot_fn()
}

#Import dataset
edge_data <- read.csv("git_web_ml/musae_git_edges.csv")

#Create and verify network
head(edge_data)

g <- graph_from_data_frame(
  edge_data,
  directed = FALSE
)

vcount(g) #Number of nodes 
ecount(g) #Number of edges
is_directed(g) 
is_connected(g)
################################################################################
#Node Degree
node_degree <- degree(g)
head(node_degree)
################################################################################
#Average Degree
average_degree <- mean(node_degree)
average_degree  
################################################################################
min(node_degree)
max(node_degree)
median(node_degree)
summary(node_degree)

degree_quantiles <- as.numeric(quantile(node_degree, probs = c(0, 0.25, 0.5, 0.75, 1)))
network_degree_summary <- data.frame(
  Metric = c(
    "Total_Nodes",
    "Total_Edges",
    "Is_Directed",
    "Is_Connected",
    "Min_Degree",
    "Q1_Degree",
    "Median_Degree",
    "Mean_Degree",
    "Q3_Degree",
    "Max_Degree",
    "SD_Degree"
  ),
  Value = c(
    as.character(vcount(g)),
    as.character(ecount(g)),
    as.character(is_directed(g)),
    as.character(is_connected(g)),
    as.character(degree_quantiles[1]),
    as.character(degree_quantiles[2]),
    as.character(degree_quantiles[3]),
    as.character(average_degree),
    as.character(degree_quantiles[4]),
    as.character(degree_quantiles[5]),
    as.character(sd(node_degree))
  ),
  Unit = c(
    "nodes",
    "edges",
    "logical",
    "logical",
    "edges_per_node",
    "edges_per_node",
    "edges_per_node",
    "edges_per_node",
    "edges_per_node",
    "edges_per_node",
    "edges_per_node"
  ),
  stringsAsFactors = FALSE
)

write.csv(
  network_degree_summary,
  file.path(output_dir, "network_degree_summary.csv"),
  row.names = FALSE
)

#Degree distribution
save_png("degree_histogram.png", function() {
  hist(
    node_degree,
    breaks = 50,
    col = "steelblue",
    main = "GitHub Network Degree Distribution",
    xlab = "Node Degree",
    ylab = "Number of Developers"
  )
})

#Special Graphs — Theoretical Examples

complete_g <- make_full_graph(6)# Complete graph

star_g <- make_star(6, mode = "undirected") # Star graph

ring_g <- make_ring(6) # Ring graph

path_g <- make_ring(6, circular = FALSE) # Path graph

empty_g <- make_empty_graph(6, directed = FALSE) # Empty graph

bipartite_g <- make_full_bipartite_graph(3, 3) # Complete bipartite graph

save_png("special_graphs_comparison.png", function() {
  par(mfrow = c(2, 3))

  plot(complete_g, main = "Complete Graph")
  plot(star_g, main = "Star Graph")
  plot(ring_g, main = "Ring Graph")
  plot(path_g, main = "Path Graph")
  plot(empty_g, main = "Empty Graph")
  plot(bipartite_g, main = "Bipartite Graph")

  par(mfrow = c(1, 1))
}, width = 1200, height = 800)

graphs <- list(
  Complete = complete_g,
  Star = star_g,
  Ring = ring_g,
  Path = path_g,
  Empty = empty_g,
  Bipartite = bipartite_g
)

comparison <- data.frame(
  Graph = names(graphs),
  Nodes = sapply(graphs, vcount),
  Edges = sapply(graphs, ecount),
  Average_Degree = sapply(
    graphs, function(x) mean(degree(x))
  ),
  Density = sapply(graphs, edge_density),
  Connected = sapply(graphs, is_connected)
)

print(comparison)
write.csv(
  comparison,
  file.path(output_dir, "special_graphs_comparison.csv"),
  row.names = FALSE
)
################################################################################
# Special Graphs - Actual GitHub Dataset

is_simple(g)
is_directed(g)
is_connected(g)
is_bipartite(g)

edge_density(g) == 1 #Complete?

ecount(g) == 0  #Empty?

path_nodes <- shortest_paths(
  g, from = "0", to = "1"
)$vpath[[1]]

real_path <- induced_subgraph(g, path_nodes)

save_png("actual_github_shortest_path.png", function() {
  plot(real_path, main = "Actual GitHub Path Graph")
})

triangle_nodes <- cliques(g, min = 3, max = 3)
real_complete <- induced_subgraph(
  g, triangle_nodes[[1]]
)
save_png("actual_github_triangle.png", function() {
  plot(real_complete, main = "Actual GitHub Complete Graph")
})
################################################################################
# Connectivity Analysis

comp <- components(g)
is_connected(g)
comp$no  #Number of connected components
comp$csize  #Number of nodes in each component

distances(g, v = "0", to = "1")
sp <- shortest_paths(g, from = "0", to = "1") #Shortest Path
sp$vpath 

avg_path <- mean_distance(g, directed = FALSE) #Average Path Length
avg_path

network_diameter <- diameter(g, directed = FALSE) #Network Diameter
network_diameter


network_bridges <- bridges(g) #Bridges
length(network_bridges)

critical_nodes <- articulation_points(g) #Articulation Points
length(critical_nodes)
################################################################################
#Matrix Representation

adj_matrix <- as_adjacency_matrix(
  g,
  sparse = TRUE
)

dim(adj_matrix)

as.matrix(adj_matrix[1:10, 1:10]) #A small Part of the matrix

isSymmetric(adj_matrix) #Check symmetry

sum(diag(adj_matrix)) #Check diagonal

sum(adj_matrix) #Count connections

sum(adj_matrix) / 2 #Calculate number of edges

# Calculate node degree using the adjacency matrix
matrix_degree <- Matrix::rowSums(adj_matrix)

head(matrix_degree)

mean(matrix_degree)

# Compare with the original node degree
all(matrix_degree == node_degree)

mean(matrix_degree)

all(matrix_degree == node_degree)

save_png("adjacency_matrix_full.png", function() {
  print(image(
    adj_matrix,
    main = "GitHub Network Adjacency Matrix"
  ))
})

# Adjacency matrix of the 50 most connected developers

top_nodes <- names(
  sort(node_degree, decreasing = TRUE)
)[1:50]

save_png("adjacency_matrix_top50.png", function() {
  print(image(
    adj_matrix[top_nodes, top_nodes],
    main = "Adjacency Matrix of Top 50 Developers"
  ))
})
################################################################################
# Graph Representation

edge_list <- as_edgelist(g, names = TRUE)

head(edge_list, 10)

dim(edge_list)

# Adjacency List
adj_list <- as_adj_list(g)

head(adj_list)

length(adj_list)

# Neighbors of developer 0
as_ids(neighbors(g, "0"))

# Neighbors of developer 1
as_ids(neighbors(g, "1"))

# Number of neighbors
length(neighbors(g, "0"))
length(neighbors(g, "1"))

# Verify number of edges
nrow(edge_list) == ecount(g)

# Verify number of nodes
length(adj_list) == vcount(g)

# Verify node degrees
all(lengths(adj_list) == node_degree)

# Total adjacency list entries

adj_list_total_entries <- sum(lengths(adj_list))
cat("Total adjacency list entries:", adj_list_total_entries, "\n")

dist_0_1 <- as.numeric(distances(g, v = "0", to = "1"))
adj_nonzero_sum <- sum(adj_matrix)

connectivity_summary <- data.frame(
  Metric = c(
    "Is_Simple",
    "Is_Directed",
    "Is_Connected",
    "Is_Bipartite",
    "Is_Complete",
    "Is_Empty",
    "Number_of_Components",
    "Largest_Component_Nodes",
    "Smallest_Component_Nodes",
    "Shortest_Path_0_to_1_Hops",
    "Average_Path_Length",
    "Network_Diameter",
    "Number_of_Bridges",
    "Number_of_Articulation_Points",
    "Adjacency_Matrix_Is_Symmetric",
    "Adjacency_Matrix_Diagonal_Sum",
    "Adjacency_Matrix_Nonzero_Entries",
    "Adjacency_Matrix_Implied_Edges",
    "Adjacency_List_Total_Entries"
  ),
  Value = c(
    as.character(is_simple(g)),
    as.character(is_directed(g)),
    as.character(is_connected(g)),
    as.character(is_bipartite(g)),
    as.character(edge_density(g) == 1),
    as.character(ecount(g) == 0),
    as.character(comp$no),
    as.character(max(comp$csize)),
    as.character(min(comp$csize)),
    as.character(dist_0_1),
    as.character(avg_path),
    as.character(network_diameter),
    as.character(length(network_bridges)),
    as.character(length(critical_nodes)),
    as.character(isSymmetric(adj_matrix)),
    as.character(sum(diag(adj_matrix))),
    as.character(adj_nonzero_sum),
    as.character(adj_nonzero_sum / 2),
    as.character(adj_list_total_entries)
  ),
  Unit = c(
    "logical",
    "logical",
    "logical",
    "logical",
    "logical",
    "logical",
    "components",
    "nodes",
    "nodes",
    "edges",
    "edges",
    "edges",
    "edges",
    "nodes",
    "logical",
    "entries",
    "entries",
    "edges",
    "entries"
  ),
  stringsAsFactors = FALSE
)

write.csv(
  connectivity_summary,
  file.path(output_dir, "connectivity_summary.csv"),
  row.names = FALSE
)

################################################################################
# Quantifying Social Structure

# Network Density
network_density <- edge_density(g)

network_density

network_density * 100

# Global Clustering Coefficient
global_clustering <- transitivity(
  g,
  type = "global"
)

global_clustering

# Local Clustering Coefficient
local_clustering <- transitivity(
  g,
  type = "local",
  isolates = "zero"
)

head(local_clustering)

# Average Local Clustering
average_clustering <- mean(local_clustering)

average_clustering

save_png("local_clustering_histogram.png", function() {
  hist(
    local_clustering,
    breaks = 30,
    col = "steelblue",
    main = "Clustering Coefficient Distribution",
    xlab = "Local Clustering Coefficient",
    ylab = "Number of Developers"
  )
})

# Number of triangles per developer
node_triangles <- count_triangles(g)

head(node_triangles)

# Total number of unique triangles
total_triangles <- sum(node_triangles) / 3

total_triangles

# Degree Assortativity
degree_assortativity <- assortativity_degree(g, directed = FALSE)

degree_assortativity

# Social Structure Summary

social_structure <- data.frame(
  Density = network_density,
  Density_Percent = network_density * 100,
  Global_Clustering = global_clustering,
  Average_Local_Clustering = average_clustering,
  Total_Triangles = total_triangles,
  Degree_Assortativity = degree_assortativity
)

print(social_structure)

write.csv(
  social_structure,
  file.path(output_dir, "social_structure_summary.csv"),
  row.names = FALSE
)



################################################################################
# TASK 2: CENTRALITY MEASURES
################################################################################

# 1. Degree Centrality

degree_centrality <- degree(g) / (vcount(g) - 1)

head(degree_centrality)

################################################################################
# 2. Betweenness Centrality

betweenness_centrality <- betweenness(
  g,
  directed = FALSE,
  normalized = TRUE
)

head(betweenness_centrality)

################################################################################
# 3. Closeness Centrality

closeness_centrality <- closeness(
  g,
  mode = "all",
  normalized = TRUE
)

# Replace undefined values, if any
closeness_centrality[!is.finite(closeness_centrality)] <- 0

head(closeness_centrality)

################################################################################
# 4. PageRank Centrality

pagerank_centrality <- page_rank(
  g,
  directed = FALSE
)$vector

head(pagerank_centrality)

################################################################################
# 5. Eigenvector Centrality

eigenvector_centrality <- eigen_centrality(
  g,
  directed = FALSE,
  scale = TRUE
)$vector

head(eigenvector_centrality)

################################################################################
# Combine All Centrality Measures

centrality_results <- data.frame(
  Developer = V(g)$name,
  Degree = degree(g),
  Degree_Centrality = degree_centrality,
  Betweenness = betweenness_centrality,
  Closeness = closeness_centrality,
  PageRank = pagerank_centrality,
  Eigenvector = eigenvector_centrality
)

head(centrality_results)

################################################################################
# Top 10 Developers Based on Each Measure

# Top 10 Degree
top_degree <- centrality_results[
  order(-centrality_results$Degree_Centrality), 
][1:10, ]

print(top_degree)

# Top 10 Betweenness
top_betweenness <- centrality_results[
  order(-centrality_results$Betweenness),
][1:10, ]

print(top_betweenness)

# Top 10 Closeness
top_closeness <- centrality_results[
  order(-centrality_results$Closeness),
][1:10, ]

print(top_closeness)

# Top 10 PageRank
top_pagerank <- centrality_results[
  order(-centrality_results$PageRank),
][1:10, ]

print(top_pagerank)

# Top 10 Eigenvector
top_eigenvector <- centrality_results[
  order(-centrality_results$Eigenvector),
][1:10, ]

print(top_eigenvector)

top10_centrality_developers <- rbind(
  data.frame(Ranked_By = "Degree_Centrality", Rank = 1:10, top_degree),
  data.frame(Ranked_By = "Betweenness", Rank = 1:10, top_betweenness),
  data.frame(Ranked_By = "Closeness", Rank = 1:10, top_closeness),
  data.frame(Ranked_By = "PageRank", Rank = 1:10, top_pagerank),
  data.frame(Ranked_By = "Eigenvector", Rank = 1:10, top_eigenvector)
)

write.csv(
  top10_centrality_developers,
  file.path(output_dir, "top10_centrality_developers.csv"),
  row.names = FALSE
)

################################################################################
# Summary Statistics

summary(centrality_results)

centrality_cols <- c(
  "Degree",
  "Degree_Centrality",
  "Betweenness",
  "Closeness",
  "PageRank",
  "Eigenvector"
)

centrality_summary_stats <- do.call(rbind, lapply(centrality_cols, function(col_name) {
  vals <- centrality_results[[col_name]]
  qs <- as.numeric(quantile(vals, probs = c(0, 0.25, 0.5, 0.75, 1), na.rm = TRUE))
  data.frame(
    Measure = col_name,
    Min = qs[1],
    Q1 = qs[2],
    Median = qs[3],
    Mean = mean(vals, na.rm = TRUE),
    Q3 = qs[4],
    Max = qs[5],
    SD = sd(vals, na.rm = TRUE),
    stringsAsFactors = FALSE
  )
}))

write.csv(
  centrality_summary_stats,
  file.path(output_dir, "centrality_summary_statistics.csv"),
  row.names = FALSE
)

################################################################################
# Visualize Centrality Distributions

save_png("centrality_histograms.png", function() {
  par(mfrow = c(2, 2))

  hist(
    degree_centrality,
    breaks = 50,
    col = "steelblue",
    main = "Degree Centrality",
    xlab = "Degree Centrality"
  )

  hist(
    betweenness_centrality,
    breaks = 50,
    col = "orange",
    main = "Betweenness Centrality",
    xlab = "Betweenness"
  )

  hist(
    closeness_centrality,
    breaks = 50,
    col = "green",
    main = "Closeness Centrality",
    xlab = "Closeness"
  )

  hist(
    pagerank_centrality,
    breaks = 50,
    col = "purple",
    main = "PageRank Centrality",
    xlab = "PageRank"
  )

  par(mfrow = c(1, 1))
}, width = 1200, height = 900)

################################################################################
# Compare Centrality Measures

centrality_comparison <- data.frame(
  Measure = c(
    "Degree",
    "Betweenness",
    "Closeness",
    "PageRank",
    "Eigenvector"
  ),
  
  Maximum = c(
    max(degree_centrality),
    max(betweenness_centrality),
    max(closeness_centrality),
    max(pagerank_centrality),
    max(eigenvector_centrality)
  ),
  
  Mean = c(
    mean(degree_centrality),
    mean(betweenness_centrality),
    mean(closeness_centrality),
    mean(pagerank_centrality),
    mean(eigenvector_centrality)
  )
)

print(centrality_comparison)

################################################################################
# Correlation Between Centrality Measures

centrality_correlations <- cor(
  centrality_results[, c(
    "Degree_Centrality",
    "Betweenness",
    "Closeness",
    "PageRank",
    "Eigenvector"
  )],
  use = "complete.obs"
)

print(centrality_correlations)

write.csv(
  data.frame(
    Measure = rownames(centrality_correlations),
    centrality_correlations,
    row.names = NULL
  ),
  file.path(output_dir, "centrality_correlations.csv"),
  row.names = FALSE
)

################################################################################
# Export Results into output/

write.csv(
  centrality_results,
  file.path(output_dir, "GitHub_Centrality_Results.csv"),
  row.names = FALSE
)

write.csv(
  centrality_comparison,
  file.path(output_dir, "Centrality_Comparison.csv"),
  row.names = FALSE
)


################################################################################
# TASK 3: COMMUNITY DETECTION - LOUVAIN

# Run Louvain algorithm : fast clustering method that groups network nodes into tightly connected communities by repeatedly moving and merging them to maximize modularity
set.seed(42)
louvain_comm <- cluster_louvain(g)

# Number of communities
num_communities <- length(unique(membership(louvain_comm)))
num_communities

# Size of each community
community_sizes <- sizes(louvain_comm)
community_sizes

# Plot 1: Community Size Distribution
save_png("louvain_community_sizes.png", function() {
  hist(
    community_sizes,
    breaks = 30,
    col = "steelblue",
    main = "Community Size Distribution",
    xlab = "Community Size",
    ylab = "Frequency"
  )
})

# Plot 2: Top 10 Largest Communities

top10 <- sort(community_sizes, decreasing = TRUE)[1:10]

save_png("louvain_top10_communities.png", function() {
  barplot(
    top10,
    col = "darkgreen",
    main = "Top 10 Largest Communities",
    xlab = "Community Rank",
    ylab = "Number of Developers"
  )
})

# Modularity score : measures how cleanly a network is divided into communities
louvain_modularity <- modularity(louvain_comm)
louvain_modularity

# Community assignment for each developer
community_results <- data.frame(
  Developer = V(g)$name,
  Community = membership(louvain_comm)
)

head(community_results)


################################################################################
# Community Visualization

save_png("louvain_full_network.png", function() {
  plot(
    louvain_comm,
    g,
    vertex.size = 3,
    vertex.label = NA,
    main = "GitHub Network Communities (Louvain)"
  )
}, width = 1200, height = 900)

# Collapsed View

g_comm <- contract(g, membership(louvain_comm)) # Collapse each community into one node
g_comm <- simplify(g_comm)

# Keep top 10 largest communities
top10 <- order(sizes(louvain_comm), decreasing = TRUE)[1:10]
g_comm_top <- induced_subgraph(g_comm, top10)

comm_colors <- c("darkred", "blue", "forestgreen", "darkorange", "purple",
                 "gold", "cyan3", "darkmagenta", "brown", "deeppink")

# Plot one circle per community
save_png("louvain_collapsed_network.png", function() {
  plot(
    g_comm_top,
    vertex.size = sizes(louvain_comm)[top10] / 100,
    vertex.color = comm_colors,
    vertex.label = paste("Community", top10),
    main = "Top 10 Communities (Collapsed View)"
  )
}, width = 1000, height = 800)

################################################################################
# Community Summary

community_summary <- data.frame(
  Number_of_Communities = num_communities,
  Modularity = louvain_modularity,
  Largest_Community = max(community_sizes),
  Smallest_Community = min(community_sizes),
  Mean_Community_Size = mean(as.numeric(community_sizes)),
  Median_Community_Size = median(as.numeric(community_sizes))
)

print(community_summary)

write.csv(
  community_summary,
  file.path(output_dir, "community_modularity_summary.csv"),
  row.names = FALSE
)

write.csv(
  data.frame(
    Community_ID = names(community_sizes),
    Developer_Count = as.integer(community_sizes)
  ),
  file.path(output_dir, "louvain_community_sizes.csv"),
  row.names = FALSE
)

################################################################################
# Export Results
# Note: Do NOT overwrite or re-export GitHub_Community_Detection.csv or
# GitHub_Community_Detection_summary.csv in the project root so downstream
# files that depend on those community IDs remain consistent.

console_report <- capture.output({
  cat("=== GitHub Social Network Analysis Summary ===\n\n")
  cat("--- Network & Degree Summary ---\n")
  print(network_degree_summary, row.names = FALSE)
  cat("\n--- Special Graphs Theoretical Comparison ---\n")
  print(comparison, row.names = FALSE)
  cat("\n--- Connectivity & Representation Summary ---\n")
  print(connectivity_summary, row.names = FALSE)
  cat("\nShortest path (0 -> 1) nodes:\n")
  print(as_ids(path_nodes))
  cat("\n--- Social Structure Summary ---\n")
  print(social_structure, row.names = FALSE)
  cat("\n--- Centrality Summary Statistics ---\n")
  print(centrality_summary_stats, row.names = FALSE)
  cat("\n--- Centrality Comparison (Max & Mean) ---\n")
  print(centrality_comparison, row.names = FALSE)
  cat("\n--- Centrality Correlations ---\n")
  print(centrality_correlations)
  cat("\n--- Top 10 Developers by Degree Centrality ---\n")
  print(top_degree, row.names = FALSE)
  cat("\n--- Top 10 Developers by Betweenness ---\n")
  print(top_betweenness, row.names = FALSE)
  cat("\n--- Top 10 Developers by Closeness ---\n")
  print(top_closeness, row.names = FALSE)
  cat("\n--- Top 10 Developers by PageRank ---\n")
  print(top_pagerank, row.names = FALSE)
  cat("\n--- Top 10 Developers by Eigenvector ---\n")
  print(top_eigenvector, row.names = FALSE)
  cat("\n--- Louvain Community & Modularity Summary ---\n")
  print(community_summary, row.names = FALSE)
})

writeLines(console_report, file.path(output_dir, "analysis_console_summary.txt"))
cat("Analysis complete. Outputs saved in:", normalizePath(output_dir, mustWork = FALSE), "\n")