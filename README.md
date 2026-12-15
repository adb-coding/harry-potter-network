# Harry Potter Network Analysis

Interactive **Shiny** dashboard to explore the character co-occurrence networks of the seven Harry Potter books, and how the network evolves across the series.

> Fan-made, non-commercial project. Harry Potter and all related characters are the property of J.K. Rowling / Warner Bros.

## Features

- **Book network**: interactive graph (visNetwork) for each book. Nodes are coloured by house, blood status, gender, species or Louvain community.
- **Character explorer**: per-character metrics (degree, strength, betweenness, eigenvector, PageRank) and shortest path between two characters.
- **Series evolution**: how network statistics, central characters and the character composition change from book 1 to book 7.

## Project structure

```.
├── app.R                  # Shiny dashboard
├── preparation.R          # builds networks and statistics from raw CSVs
├── assets/ , www/         # house icons and static files
├── inputs/                # .csv files for the network construction
| ├── hp_book{1-7}_edges.csv # weighted co-occurrence edges per book
| ├── hp_aliases.csv         # alias -> canonical character name
| ├── hp_all_nodes_metadata.csv  # house, species, gender, blood status
└── output/                # generated .rds files used by the app
```

## Data

Edges (character interactions and weights) come from
[nikhil-ravi/harry-potter-interactions](https://github.com/nikhil-ravi/harry-potter-interactions). The method used to compute the weights is described there.
Character names are normalised with `hp_aliases.csv` (e.g. *Voldemort*, *Lord Voldemort* and *You-Know-Who* all map to the canonical name *Tom Riddle*). Metadata were retrieved from the Harry Potter Fandom page.

## Getting started

Requirements: R >= 4.2 and the packages

```r
install.packages(c("shiny", "bslib", "plotly", "visNetwork", "igraph",
                   "dplyr", "tidyr", "tibble", "base64enc", "fontawesome"))
```
1. (Optional) regenerate the data, running from the project folder:
   ```r
   source("preparation.R")   # writes the .rds files into output/
   ```
2. Launch the dashboard:
   ```r
   shiny::runApp()
   ```

The `.rds` files in `output/` are versioned, so step 1 is only needed after changing the CSVs.

## Methodology

- Undirected weighted graph per book; edge weight = interaction strength.
- Aliases are merged into canonical names and parallel edges are aggregated.
- Betweenness and path length use distance = 1 / weight.
- Communities detected with the Louvain algorithm.
