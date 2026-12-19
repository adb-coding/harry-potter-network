library(shiny)
library(bslib)
library(plotly)
library(visNetwork)
library(igraph)
# library(magick)
library(base64enc)
library(dplyr)
library(fontawesome)


path_to_images = "assets/"
all_nodes <- read.csv("inputs/hp_all_nodes_metadata.csv", header=TRUE, as.is=TRUE)
# colnames(all_nodes) <- c("id","house","book_chapter","book")

houses <- c("Gryffindor", "Slytherin", "Ravenclaw", "Hufflepuff", "None", "Unknown")
colors_palette <- c("#800000","#006600","#0000FF","#FFCC00","#999999", "#999999")
colors <- setNames(colors_palette, houses)

OUT <- "output"
load(file.path(OUT, "series_network_stats.rds"))
load(file.path(OUT, "series_character_list.rds"))
load(file.path(OUT, "series_composition.rds"))

create_visNetwork <- function(book, selection){

  load(file.path(OUT, paste0(book, "_data.rds")))
  book_igraph <- book_data$graph
  edges <- igraph::as_data_frame(book_igraph, what = "edges")
  coords <- layout_with_fr(book_igraph)
  nodes <- data.frame(
    id = V(book_igraph)$name,
    community = V(book_igraph)$community
  )
  
    
  nodes <- nodes %>%
    left_join(all_nodes, by =c("id" = "canonical_name"))
  colnames(edges) <- c("from","to","weight")
  
  nodes$house[is.na(nodes$house)] <- "None"
  nodes$x <- coords[,1] * 50
  nodes$y <- coords[,2] * 50
  

  prep_icon <- function(house_name){
    path <- paste0(path_to_images, tolower(house_name), ".png")
    # img <- image_read(path) %>% image_scale("64x64")
    # tmp <- tempfile(fileext = ".png")
    # image_write(img, tmp, format="png")
    dataURI(file = path, mime = "image/png")
  }
  
  nodes$group <- nodes$house
  
  img_to_base64 <- function(path) {
    if (!file.exists(path)) return(NA)
    dataURI(file = path, mime = "image/png")
  }
  
  local_paths <- paste0(path_to_images, tolower(nodes$house), ".png")
  unique_path <- unique(local_paths)
  b64_map <- setNames(sapply(unique_path, img_to_base64), unique_path)
  
  nodes$shape <- "image"
  nodes$image <- b64_map[local_paths]
  
  edges$id <- paste0(edges$from, "_", edges$to)
  
  book_net <- visNetwork(nodes = nodes, edges = edges, 
                     width = "100%", height = "92vh",
                     ) %>%
    visGroups(groupname = "Gryffindor", shape = "image", image = prep_icon("gryffindor")) %>%
    visGroups(groupname = "Slytherin", shape = "image", image = prep_icon("slytherin")) %>%
    visGroups(groupname = "Hufflepuff", shape = "image", image = prep_icon("hufflepuff")) %>%
    visGroups(groupname = "Ravenclaw", shape = "image", image = prep_icon("ravenclaw")) %>%
    visGroups(groupname = "None", shape = "image", image = prep_icon("none")) %>%
    visEdges(width=1,
             color=list(opacity=0.35, highlight="#FF0000"),
             smooth=list(enabled=TRUE, type="continuous"),
    ) %>%
    visNodes(size = 18, 
             font = list(size=12, background="rgba(255, 255, 255, 0.7)"),shapeProperties = list(brokenImage = "https://via.placeholder.com/50")) %>%
    visOptions(highlightNearest = list(enabled = TRUE, hover = TRUE, degree = 1),
               nodesIdSelection = TRUE,
               selectedBy=selection) %>%
    visPhysics(solver = "forceAtlas2Based",
               forceAtlas2Based = list(
                 gravitationalConstant = -120,
                 centralGravity = 0.05,
                 springLength = 150,
                 avoidOverlap = 0.8
               ),
               stabilization = list(iteration = 300)) %>%
    visEvents(stabilizationIterationsDone = "function(){
            this.setOptions( { physics: false } )
            }")
  
  return(book_net)
  
} 

book_sidebar <- sidebar(
  selectInput(
    "select",
    "Select book",
    c("Harry Potter and the Philosopher Stone" = "book1", 
      "Harry Potter and the Chamber of Secrets" = "book2",
      "Harry Potter and the Prisoner of Azkaban" = "book3",
      "Harry Potter and the Goblet of Fire" = "book4",
      "Harry Potter and the Order of the Phenix" = "book5",
      "Harry Potter and the Half Blood Prince" = "book6",
      "Harry Potter and the Deadly Hollows" = "book7")
  ),
  hr(),
  selectInput(
    "filter_select",
    "Select filter",
    c("House"  = "house",
      "Blood status" = "blood_status",
      "Gender" = "gender",
      "Species" = "species",
      "Community" = "community")
  ),
  hr(),
  selectInput(
    "stats_select",
    "Select statistic",
    c("Degree" = "degree",
      "Eigenvector" = "eigenvector",
      "Betweenness" = "betweenness",
      "Strength" = "strength",
      "PageRank" = "pagerank")
  ),
  hr(),
  checkboxInput(
    "show_path",
    "Show shortest path",
    FALSE
  ),
  selectInput(
    "selectFrom",
    "From",
    c("-")
  ),
  selectInput(
    "selectTo",
    "To",
    c("-")
  ),
)


# UI ----------------------------------------------------------------------

ui <- page_navbar(
    title = "Harry Potter Network Visualizer",
    theme = bs_theme(version = 5),
    header = tags$head(
      tags$link(rel = "icon", type = "image/svg+xml", href = "Harry_Potter_HP.svg"),
      tags$style(HTML("
        /* Place visNetwork's Select by ID and Select by Group dropdowns on one row */
        #networkPlot > div:first-child {
          display: flex !important;
          flex-wrap: nowrap;
          gap: 10px;
        }
        #networkPlot > div:first-child > span,
        #networkPlot > div:first-child > select,
        #networkPlot > div:first-child > div {
          display: inline-block !important;
          width: auto !important;
          margin-right: 8px;
        }
        #networkPlot > div:nth-child(1),
        #networkPlot > div:nth-child(2) {
          display: inline-block !important;
          width: 48% !important;
          vertical-align: top;
          margin-right: 1%;
          margin-bottom: 6px;
        }
        
        .series-evolution {
          padding: 8px 14px;
        }
        
        .series-evolution h3 {
          margin-top: 4px;
          margin-bottom: 12px;
        }
        
        .series-evolution h4 {
          margin-top: 14px;
          margin-bottom: 8px;
        }
        
        .series-evolution .form-group {
          margin-bottom: 8px;
        }
        
        .series-evolution .card {
          margin-bottom: 12px;
        }
        
        .equal-valuebox {
        height: 150px;
        }
        
        footer {
          position: fixed;
          bottom: 0;
          left: 0;
          width: 100%;
          z-index: 1000;
          background: var(--bs-body-bg);
        }
      "))
    ),
  
  # navbar section
  nav_spacer(),



# Page 1 - Book network ---------------------------------------------------

  nav_panel(
    title = "Book network",
    
    layout_sidebar(
      sidebar = book_sidebar,
    
    
  # network page 
    layout_columns(
      fill = FALSE,
      value_box("Nodes",value = textOutput(outputId = "nodes_val"),
                fill = FALSE, theme = "primary",
                showcase = fontawesome::fa_i("circle-nodes"), showcase_layout = "left center"),
      value_box("Edges", value = textOutput(outputId = "edges_val"), 
                fill = FALSE, full_screen = TRUE, theme = "primary",
                showcase = fontawesome::fa_i("arrows-left-right"), showcase_layout = "left center"),
      value_box("Average Degree", value = textOutput("degree_val"),
                theme = "primary", fill = FALSE, full_screen = TRUE,
                showcase = fontawesome::fa_i("arrows-to-circle"), showcase_layout = "left center"),
      value_box("Number of communities", value = textOutput("community_val"),
                fill = FALSE, theme = "primary",
                showcase = fontawesome::fa_i("people-group"), showcase_layout = "left center"),
      col_widths = c(3,3,3,3)
    ),
    
    layout_columns(
      fill = FALSE,
      card(
        visNetworkOutput(outputId = "networkPlot")
        ),
          fluidRow(
            card(
            uiOutput("selected_char"),
          card(
            plotlyOutput(outputId = "barPlot")),
          )
        ),
      col_widths = c(6,6)
      ),
    ),
  ),
# Page 2 - Series evolution -----------------------------------------------

  
  nav_panel(
    title = "Series Evolution",
    div(
      class = "series-evolution",
      # 
      # h3("Evolution of Harry Potter Network"),
      
      # valueboxes
      layout_columns(
        value_box(title = "Highest number of nodes", value = uiOutput(outputId  = "highest_nodes"),
                  theme = "primary", fill = FALSE,
                  showcase = fontawesome::fa_i("book"), showcase_layout = "left center",
                  class = "equal-valuebox"),
        value_box(title = "Character increase", value = textOutput(outputId = "pct_increase"), 
                  theme = "primary", fill = FALSE,
                  showcase = fontawesome::fa_i("arrow-trend-up"), showcase_layout = "left center",
                  class = "equal-valuebox"),
        value_box(title = "Character node increase", value = uiOutput(outputId = "degree_change"),
                  theme = "primary", fill = FALSE,
                  showcase = fontawesome::fa_i("users.rays"), showcase_layout = "left center",
                  class = "equal-valuebox"),
        width_columns = c(4,4,4)
      ),
      
      hr(),
      h4("Network Structure"),
      
      selectInput(
        "evolution_network_metric",
        "Select network statistic",
        choices = c(
          "Number of characters" = "nodes",
          "Number of connections" = "edges",
          "Average degree" = "avg_degree",
          "Average strength" = "avg_strength"
          )
      ),
      
      card(
        height = "460px",
        plotlyOutput("networkEvolutionPlot", height = "420px")
      ),
      hr(),
      h4("Character evolution"),
      layout_columns(
        selectizeInput(
          "character_evolution_selection",
          "Select character",
          choice = unique(all_nodes$canonical_name),
          selected = "Harry Potter",
          multiple = TRUE
        ),
        selectInput(
          "character_metric_selection",
          "Select metric",
          choice = c(
            "Number of nodes connected" = "degree",
            "Strength" = "strength",
            "Betweenness" = "betweenness",
            "Eigenvector" = "eigenvector"
          )
        )
      ),
      card(
        height = "460px",
        plotlyOutput("characterEvolutionPlot", height = "420px")
      ),
      hr(),
      h4("Network Composition"),
      selectInput(
        "composition_selection",
        "Select category",
        choices = c(
          "House" = "house",
          "Gender" = "gender",
          "Species" = "species",
          "Blood status" = "blood_status"
        ),
        selected = "house"
      ),
      card(
        height = "460px",
        plotlyOutput("networkCompositionPlot", height = "420px")
      )
    )
  ),
  
  # insert accordion here - needs to be contained for the length of the page
  # tableOutput(outputId = "connected_nodes_table"),
  
  nav_item(
    input_dark_mode(id = "mode", mode = "light")
  ),

  footer = tags$footer(
    class = "d-flex justify-content-between align-items-center px-4 py-2 border-top text-muted small",
    span("Harry Potter Network Analysis Dashboard"),
    div(
      class = "d-flex gap-3",
      tags$a(
        href = "https://github.com/adb-coding",
        target = "_blank",
        class = "text-decoration-none",
        fontawesome::fa_i("github"), " GitHub"
      ),
      tags$a(
        href = "https://linkedin.com/in/your-profile",
        target = "_blank",
        class = "text-decoration-none",
        fontawesome::fa_i("linkedin"), " LinkedIn"
      )
    )
  )
)


# Server ------------------------------------------------------------------


server <- function(input, output){
  # load the book file
  current_book <- reactive({
    load(file.path(OUT, paste0(input$select, "_data.rds")))
    book_data
  })
  
  observeEvent(current_book(), {
    chars <- sort(current_book()$statistics$character_stats$canonical_name)
    
    updateSelectInput(
      inputId = "selectFrom",
      choices = chars,
      selected = if ("Harry Potter" %in% chars) "Harry Potter" else chars[1]
    )
    
    updateSelectInput(
      inputId = "selectTo",
      choices = chars,
      selected = if ("Ronald Weasley" %in% chars) "Ronald Weasley" else chars[2]
    )
  })
  
  # get selected node
  observeEvent(input$networkPlot_selected, {
    req(input$networkPlot_selected != "")
    
    visNetworkProxy("networkPlot") %>%
      visGetConnectedNodes(id = input$networkPlot_selected)
  })
  
  # Node information panel
  output$selected_char <- renderUI({
    
    selected_name <- input$networkPlot_selected
    
    if (is.null(selected_name) || selected_name == ""){
      house_val <- "Select a character"
      logo_uri <- NULL
      degree <- "-"
      wiki_url <- "#"      
    } else {
      char_meta <- all_nodes %>% filter(canonical_name == selected_name)
      house_val <- char_meta$house
      logo_path <- paste0(path_to_images, tolower(if (!is.na(house_val)) house_val else "none"), ".png")
      logo_uri <- if(file.exists(logo_path)) base64enc::dataURI(file = logo_path, mime = "image/png") else NULL
      
      char_stats <- current_book()$statistics$character_stats %>%
        filter(canonical_name == selected_name)
      
      wiki_url <- paste0("https://harrypotter.fandom.com/wiki/", gsub(" ", "_", selected_name))
      
      degree <- degree(current_book()$graph, v = selected_name)
    }
    
    div(
      style = "min-height: 210px;",
      div(
        style = "display: flex; align-items: center; gap: 10px; margin-bottom: 8px;",
        if(!is.null(logo_uri)) tags$image(src = logo_uri, height = "32px", width = "32px"),
        h5(selected_name, style = "margin: 0;")
      ),
    
      
      tags$ul(
        tags$li(strong("House: "), house_val),
        tags$li(strong("Species: "), ifelse(is.null(selected_name) || selected_name == "", "-", char_meta$species)),
        tags$li(strong("Blood Status: "), ifelse(is.null(selected_name) || selected_name == "", "-", char_meta$blood_status)),
        tags$li(strong("Gender: "), ifelse(is.null(selected_name) || selected_name == "", "-", char_meta$gender)),
        tags$li(strong("Nodes connected: "), degree),
        
        if(!is.null(selected_name) && selected_name != ""){        
          tags$a(
            href = wiki_url,
            class = "btn btn-sm btn-outline-primary",
            "View on Harry Potter wiki"
          )}
      ),
    )

  })
  
  # highlight path selected
  observeEvent(c(input$selectFrom, input$selectTo, input$show_path), {
    g <- current_book()$graph
    all_nodes_ids <- V(g)$name
    el <- as_edgelist(g)
    all_edges_ids <- paste0(el[,1], "_", el[,2])
    
    if(!isTRUE(input$show_path)){
      node_reset <- data.frame(
        id = all_nodes_ids,
        size = 18,
        borderWidth = 1
      )
      edge_reset <- data.frame(
        id = all_edges_ids,
        color = "rgba(150,150,150,0.35)",
        width = 1
      )
      
      visNetworkProxy("networkPlot") %>%
        visUpdateNodes(nodes = node_reset) %>%
        visUpdateEdges(edges = edge_reset)
      return()
    }  
    
    req(input$selectFrom, input$selectTo)
    req(input$selectFrom %in% V(g)$name, input$selectTo %in% V(g)$name)
    
    sp <- shortest_paths(
      g, from = input$selectFrom, to = input$selectTo,
      mode = "all", output = "both"
    )
    
    path_nodes <- names(sp$vpath[[1]])
    
    node_updates <- data.frame(
      id = all_nodes_ids,
      size = ifelse(all_nodes_ids %in% path_nodes, 32, 18),
      borderWidth = ifelse(all_nodes_ids %in% path_nodes, 4, 1)
    )

    
    if (length(path_nodes) > 0){
      path_edges <- c()
      if (length(path_nodes) > 1){
        for (i in seq_len(length(path_nodes) - 1)) {
          path_edges <- c(
            path_edges,
            paste0(path_nodes[i], "_", path_nodes[i + 1]),
            paste0(path_nodes[i + 1], "_", path_nodes[i])
          )
        }
      }
      
      edge_updates <- data.frame(
        id = all_edges_ids,
        color = ifelse(all_edges_ids %in% path_edges, "#FF0000", "rgba(150,150,150,0.35)"),
        width = ifelse(all_edges_ids %in% path_edges, 4, 1)
      )
      
      visNetworkProxy("networkPlot") %>%
        visUpdateNodes(nodes = node_updates) %>%
        visUpdateEdges(edges = edge_updates)
    }
  })
  
  output$connected_nodes_table <- renderTable({
    req(input$networkPlot_selected != "", input$networkPlot_connectedNodes)
    
    neighbors <- unlist(input$networkPlot_connectedNodes)
    
    all_nodes %>%
      filter(canonical_name %in% neighbors) %>%
      select(Name = canonical_name, House = house, Species = species, `Blood Status` = blood_status)
  })


  # Value Boxes -------------------------------------------------------------
  # Page 1 value boxes
  output$nodes_val <- renderText({
    current_book()$statistics$network_stats$nodes
  })
  
  output$edges_val <- renderText({
    current_book()$statistics$network_stats$edges
  })
  
  output$degree_val <- renderText({
    current_book()$statistics$network_stats$avg_degree  
  })
  
  output$community_val <- renderText({
    current_book()$statistics$network_stats$communities
  })
  
  # Page 2 value boxes
  output$highest_nodes <- renderUI({
    book_name <- series_network_stats[which.max(series_network_stats$nodes), "book_label"]
    book_nodes <- series_network_stats[which.max(series_network_stats$nodes), "nodes"]
    
    tagList(
      book_name,
      br(),
      "Nodes: ",
      paste(book_nodes)
    )
  })
  
  output$pct_increase <- renderText({
    pct <- (series_network_stats$nodes[7] - series_network_stats$nodes[1]) / series_network_stats$nodes[1] * 100
    paste0(pct, "%")
  })
  
  output$degree_change <- renderUI({
    load("output/series_character_change.rds")
    
    character <- series_character_change[which.max(series_character_change$degree_change),]
    character_name <- character$canonical_name
    character_increase <- character$degree_change
    
    tagList(
      character_name,
      br(),
      paste(character_increase, " %")
    )
  })

  # Plot 1 - Network plot ---------------------------------------------------
  
  output$networkPlot <- renderVisNetwork({
    create_visNetwork(input$select, input$filter_select)
  })
  

  # Plot 2 - Bar plot -------------------------------------------------------

  output$barPlot <- renderPlotly({
    # network statistic chosen
    stat <- input$stats_select
    # add the house color
    plot_data <- current_book()$statistics$character_stats %>%
      left_join(all_nodes, by = "canonical_name") %>%
      mutate(house = ifelse(is.na(house), "None", house))
    
    # plot
    plot_ly(plot_data, 
          x = ~canonical_name,
          y = plot_data[[stat]], type = "bar",
          color = ~house,
          colors = colors
          ) %>%
      layout(
        xaxis = list(title = "", categoryorder="total descending"),
        yaxis = list(title = tools::toTitleCase(stat)),
        plot_bgcolor = "rgba(0,0,0,0)",
        paper_bgcolor = "rgba(0,0,0,0)",
        fig_bgcolor = "rgba(0,0,0,0)"
      )
    
  })
  
  output$tableOutput <- renderTable({
    head(current_book()$statistics$character_stats, 10)
  })
  

  # Second page -------------------------------------------------------------
  
  # Plot 1 - Network level evolution ----------------------------------------

  output$networkEvolutionPlot <- renderPlotly({
    metric <- input$evolution_network_metric
    
    plot_data <- series_network_stats %>%
      arrange(book_order)

    
    plot_ly(data = plot_data, x = ~book_order, y = plot_data[[metric]], type = "scatter",
            mode = "lines+markers", line = list(width=3), marker = list(width=10),
            text = ~paste(
              "Book:", book_label,
              "<br> value:", round(plot_data[[metric]], 3)
            ), 
            hoverinfo = "text") %>%
      layout(
        xaxis=list(title="Book", visible = TRUE),
        yaxis=list(title=tools::toTitleCase(
          gsub("_", " ", metric)
        )),
        paper_bgcolor = "rgba(0,0,0,0)",
        plot_bgcolor = "rgba(0,0,0,0)",
        showlegend = FALSE
      )
  })
  
  # Plot 2 - Individual character evolution ------------------------------------------
  output$characterEvolutionPlot <- renderPlotly({
    character <- input$character_evolution_selection
    metric <- input$character_metric_selection
    
    plot_data <- series_character_list %>%
      filter(canonical_name %in% character) %>%
      arrange(book_order)

    
    plot_ly(data = plot_data, x = ~book_order, y = ~plot_data[[metric]],
            type = "scatter", color = ~canonical_name, mode = "lines+markers", 
            line = list(width=3), marker = list(width=10),
            text = ~paste(
              "Book:", book_label,
              "<br>", round(plot_data[[metric]], 3)
            ),
            hoverinfo = "text"
            ) %>%
      layout(
        xaxis=list(title="Book", tickmode = "array",
                   tickvals = 1:7,
                   ticktext = c("1", "2", "3", "4", "5", "6", "7")),
        yaxis=list(title=tools::toTitleCase(
          gsub("_", " ", metric)
        )),
        paper_bgcolor = "rgba(0,0,0,0)",
        plot_bgcolor = "rgba(0,0,0,0)",
        legend = list(title = list(text = "Character"))
      )
  })
  

# Plot 3 - Network composition --------------------------------------------

  output$networkCompositionPlot <- renderPlotly({
    dimension <- input$composition_selection
    
    plot_data <- series_composition %>%
      filter(dimension == !!dimension) %>%
      arrange(book_order)
    
    if (dimension == "house"){
      categories <- unique(plot_data$category)
      palette <- colors
      palette[is.na(palette)] <- "#999999"
    } else {
      palette <- "Set2"
    }
    
    plot_ly(data = plot_data, x = ~book_label, y = ~proportion,
            color = ~category, type = "bar", colors = palette,
            text = ~paste0(
              category, ":", round(proportion * 100, 1), "%" 
            ),
            hoverinfo = "text"
            ) %>%
      layout(
        barmode = "stack",
        legend = list(title = tools::toTitleCase(dimension),
                      orientation = "h"),
        xaxis = list(
          title = "Book",
          categoryorder = "array",
          categoryarray = unique(plot_data$book_label)
        ),
        yaxis = list(
          title = "Proportion of characters", 
          tickformat = ".0%",
          range = c(0,1)
        ),
        paper_bgcolor = "rgba(0,0,0,0)",
        plot_bgcolor = "rgba(0,0,0,0)"
      )
  })  
}


shinyApp(ui = ui, server = server)
