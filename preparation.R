library(igraph)
library(tidyr)
library(dplyr)
library(tibble)


all_nodes <- read.csv("inputs/hp_all_nodes_metadata.csv", header = TRUE, as.is = TRUE)
aliases <- read.csv("inputs/hp_aliases.csv", header = TRUE, as.is = TRUE)

construct_book_network <- function(book){
  
  edges <- read.csv(paste0("inputs/hp_",book,"_edges.csv"), header = TRUE, as.is = TRUE)
  # substituting aliases with the canonical names
  for (i in seq_along(edges$source)){
    # checking the source
    if (edges[i, 1] %in% aliases$canonical_name == FALSE){
      edges[i,1] <- aliases %>% filter(alias == edges[i,1]) %>% select(canonical_name)
    }
    # checking the target
    if (edges[i, 2] %in% aliases$canonical_name == FALSE){
      edges[i,2] <- aliases %>% filter(alias == edges[i,2]) %>% select(canonical_name)
    }
  }
  
  book_igraph <- graph_from_data_frame(edges, directed = FALSE)
  
  # adding the vertex attributes
  nodes <- data.frame(
    id = V(book_igraph)$name
  )
  coords <- layout_with_fr(book_igraph)
  nodes <- nodes %>%
    left_join(all_nodes, by = c("id" = "canonical_name"))
  
  communities = cluster_louvain(as_undirected(book_igraph, mode = "collapse"))
  
  V(book_igraph)$id <- nodes$character_id
  V(book_igraph)$house <- nodes$house
  V(book_igraph)$gender <- nodes$gender
  V(book_igraph)$species <- nodes$species
  V(book_igraph)$blood_status <- nodes$blood_status
  V(book_igraph)$chapter <- nodes$first_chapter
  V(book_igraph)$community <- as.character(membership(communities))
  
  book_igraph
}


calculate_statistics <- function(graph_obj){
  
  edge_weights <- E(graph_obj)$weight
  
  if (is.null(edge_weights)){
    edge_weights <- rep(1, ecount(edge_weights))
  }
  
  distance <- 1 / edge_weights 
  
  
  character_stats <- data.frame(
    id = V(graph_obj)$id,
    canonical_name = V(graph_obj)$name,
    degree = degree(graph_obj),
    strength = strength(graph_obj, weights = edge_weights),
    betweenness = betweenness(graph_obj, weights = distance),
    eige = eigen_centrality(graph_obj, weights = edge_weights)$vector,
    pagerank = page_rank(graph_obj, weights = edge_weights)$vector
  )
  
  colnames(character_stats) <- c("id","canonical_name", "degree","strength","betweenness","eigenvector","pagerank")
  
  communities = cluster_louvain(as_undirected(graph_obj, mode = "collapse"))
  
  network_stats <- list(
    nodes = vcount(graph_obj),
    edges = ecount(graph_obj),
    avg_degree = mean(degree(graph_obj)),
    avg_strength = mean(strength(graph_obj, weights = edge_weights)),
    density = edge_density(graph_obj),
    path_length = mean_distance(graph_obj, weights = distance, unconnected = TRUE),
    diameter = diameter(graph_obj),
    communities = length(communities)
  )
  
  list(
    network_stats = network_stats,
    character_stats = character_stats
  )

}


books <- paste0("book", 1:7)

book_labels <- c(
  "Philosopher's Stone",
  "Chamber of Secrets",
  "Prisoner of Azkaban",
  "Goblet of Fire",
  "Order of the Phenix",
  "Half Blood Prince",
  "Deathly Hallows"
)

network_list <- list()
character_list <- list()
composition_list <- list()

for (i in seq_along(books)){
  
  book <- books[i]
  
  graph <- construct_book_network(book)
  
  statistics <- calculate_statistics(graph)
  
  book_data <- list(
      graph = graph,
      statistics = statistics
    )
  
  save(
    book_data,
    file = paste0("output/", book, "_data.rds")
  )
  
  network_list[[i]] <- bind_rows(statistics$network_stats) %>%
    mutate(
      book = book,
      book_label = book_labels[i],
      book_order = i
    )
  
  character_list[[i]] <- statistics$character_stats %>%
    mutate(
      book = book,
      book_label = book_labels[i],
      book_order = i
    )
  
  composition_list[[i]] <- data.frame(
    id = V(graph)$id,
    canonical_name = V(graph)$name,
    house = V(graph)$house,
    gender = V(graph)$gender,
    blood_status = V(graph)$blood_status,
    species = V(graph)$species
  ) %>%
    mutate(
      across(
        c(house, species, gender, blood_status),
        ~ replace_na(as.character(.x), "Unknown")
      )
    ) %>%
    pivot_longer(
      cols = c(house, species, gender, blood_status),
      names_to = "dimension",
      values_to = "category"
    ) %>%
    count(dimension, category, name = "n") %>%
    mutate(
      book = book,
      book_label = book_labels[i],
      book_order = i
    )
}

series_network_stats <- bind_rows(network_list)

series_character_list <- bind_rows(character_list)

series_composition <- bind_rows(composition_list) %>%
  group_by(book, dimension) %>%
  mutate(
    proportion = n / sum(n)
  ) %>%
  ungroup()

save(
  series_network_stats,
  file = "output/series_network_stats.rds"
)

save(
  series_character_list,
  file = "output/series_character_list.rds"
)

save(
  series_composition,
  file = "output/series_composition.rds"
)


# find the character who increased its degree the most during the series
ids <- unique(series_character_list$id)
characters_change <- list()

for (i in seq_along(ids)){
  # filter character one at time, with data for all the books he appeared
  character_filter <- series_character_list %>%
    filter(id == ids[i])
  # extract the first and last book - getting the index position
  character_filter_min <- which.min(character_filter$book_order)
  character_filter_max <- which.max(character_filter$book_order)
  character_filter_change <- (character_filter[character_filter_max, "degree"] - character_filter[character_filter_min, "degree"])/character_filter[character_filter_min, "degree"]
  characters_change[[i]] <- data.frame(
        id = character_filter$id[1],
        canonical_name = character_filter$canonical_name[1],
        book_appearances = character_filter_max,
        degree_change = round(character_filter_change*100, 3)
  )
}

series_character_change <- bind_rows(characters_change) %>%
  filter(book_appearances >= 3)

save(series_character_change, file = "output/series_character_change.rds")
