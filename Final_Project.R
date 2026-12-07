library(igraph)
library(Matrix)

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

#Degree distribution
hist(
  node_degree,
  breaks = 50,
  col = "steelblue",
  main = "GitHub Network Degree Distribution",
  xlab = "Node Degree",
  ylab = "Number of Developers"
)

#Special Graphs — Theoretical Examples

complete_g <- make_full_graph(6)# Complete graph

star_g <- make_star(6, mode = "undirected") # Star graph

ring_g <- make_ring(6) # Ring graph

path_g <- make_ring(6, circular = FALSE) # Path graph

empty_g <- make_empty_graph(6, directed = FALSE) # Empty graph

bipartite_g <- make_full_bipartite_graph(3, 3) # Complete bipartite graph

par(mfrow = c(2, 3))

plot(complete_g, main = "Complete Graph")
plot(star_g, main = "Star Graph")
plot(ring_g, main = "Ring Graph")
plot(path_g, main = "Path Graph")
plot(empty_g, main = "Empty Graph")
plot(bipartite_g, main = "Bipartite Graph")

par(mfrow = c(1, 1))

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

plot(real_path, main = "Actual GitHub Path Graph")

triangle_nodes <- cliques(g, min = 3, max = 3)
real_complete <- induced_subgraph(
  g, triangle_nodes[[1]]
)
plot(real_complete, main = "Actual GitHub Complete Graph")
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

image(
  adj_matrix,
  main = "GitHub Network Adjacency Matrix"
)

# Adjacency matrix of the 50 most connected developers

top_nodes <- names(
  sort(node_degree, decreasing = TRUE)
)[1:50]

image(
  adj_matrix[top_nodes, top_nodes],
  main = "Adjacency Matrix of Top 50 Developers"
)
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
sum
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

hist(
  local_clustering,
  breaks = 30,
  col = "steelblue",
  main = "Clustering Coefficient Distribution",
  xlab = "Local Clustering Coefficient",
  ylab = "Number of Developers"
)

# Number of triangles per developer
node_triangles <- count_triangles(g)

head(node_triangles)

# Total number of unique triangles
total_triangles <- sum(node_triangles) / 3

total_triangles

# Social Structure Summary

social_structure <- data.frame(
  Density = network_density,
  Global_Clustering = global_clustering,
  Average_Local_Clustering = average_clustering,
  Total_Triangles = total_triangles,
  Degree_Assortativity = degree_assortativity
)

print(social_structure)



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

################################################################################
# Summary Statistics

summary(centrality_results)

################################################################################
# Visualize Centrality Distributions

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

################################################################################
# Export Results

write.csv(
  centrality_results,
  "GitHub_Centrality_Results.csv",
  row.names = FALSE
)

write.csv(
  centrality_comparison,
  "Centrality_Comparison.csv",
  row.names = FALSE
)


################################################################################
# TASK 3: COMMUNITY DETECTION - LOUVAIN

# Run Louvain algorithm : fast clustering method that groups network nodes into tightly connected communities by repeatedly moving and merging them to maximize modularity
louvain_comm <- cluster_louvain(g)

# Number of communities
num_communities <- length(unique(membership(louvain_comm)))
num_communities

# Size of each community
community_sizes <- sizes(louvain_comm)
community_sizes

# Plot 1: Community Size Distribution
hist(
  community_sizes,
  breaks = 30,
  col = "steelblue",
  main = "Community Size Distribution",
  xlab = "Community Size",
  ylab = "Frequency"
)

# Plot 2: Top 10 Largest Communities

top10 <- sort(community_sizes, decreasing = TRUE)[1:10]

barplot(
  top10,
  col = "darkgreen",
  main = "Top 10 Largest Communities",
  xlab = "Community Rank",
  ylab = "Number of Developers"
)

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

plot(
  louvain_comm,
  g,
  vertex.size = 3,
  vertex.label = NA,
  main = "GitHub Network Communities (Louvain)"
)

# Collapsed View

g_comm <- contract(g, membership(louvain_comm)) # Collapse each community into one node
g_comm <- simplify(g_comm)

# Keep top 10 largest communities
top10 <- order(sizes(louvain_comm), decreasing = TRUE)[1:10]
g_comm_top <- induced_subgraph(g_comm, top10)

comm_colors <- c("darkred", "blue", "forestgreen", "darkorange", "purple",
                 "gold", "cyan3", "darkmagenta", "brown", "deeppink")

# Plot one circle per community
plot(
  g_comm_top,
  vertex.size = sizes(louvain_comm)[top10] / 100,
  vertex.color = comm_colors,
  vertex.label = paste("Community", top10),
  main = "Top 10 Communities (Collapsed View)"
)

################################################################################
# Community Summary

community_summary <- data.frame(
  Number_of_Communities = num_communities,
  Modularity = louvain_modularity,
  Largest_Community = max(community_sizes),
  Smallest_Community = min(community_sizes)
)

print(community_summary)

################################################################################
# Export Results

write.csv(
  community_results,
  "GitHub_Community_Detection.csv",
  row.names = FALSE
)
write.csv(
  community_summary,
  "GitHub_Community_Detection_summary.csv",
  row.names = FALSE
)