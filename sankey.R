# Install packages (run once)
if (!require("htmlwidgets")) install.packages("htmlwidgets")

pacman::p_load(readr, dplyr, stringr, networkD3, htmlwidgets, jsonlite, htmltools)

  
                   
                   # 1) Read the CSV exported from Stata
file<- "D:/OneDrive - hararghe.org/Packages/KPN -ALL/CoD/sankey_uc_ic.csv"
df <- read_csv(file)    


                   # 2) To avoid name collisions across sides, prefix node labels
# Option 1: Cleanest dplyr approach
df <- df %>%
  mutate(
    # Rename/re-create columns with new names
    UC = uc_champs_group_desc,
    Morbid = morbid_cond_01_champs_group_desc,
    IC = ic_champs_group_desc,
    value = N,
    
    # Create the prefixed labels
    UC_lbl = paste0("UC: ", UC),
    IC_lbl = paste0("IC: ", IC)
  )

# ... (Steps 1 & 2 remain the same: load data and create UC, Morbid, IC columns)

# 3) Build node list for three stages
#    Nodes must include UC labels, Morbid labels, AND IC labels.
#    Since Morbid is a set of intermediate groups, we'll prefix them too for clarity.
df <- df %>%
  mutate(Morbid_lbl = paste0("Morbid: ", Morbid))

nodes <- data.frame(name = unique(c(df$UC_lbl, df$Morbid_lbl, df$IC_lbl)))

# 4) Map UC/Morbid/IC names to 0-based indices for networkD3
get_id <- function(x) match(x, nodes$name) - 1

# Split the data into two link sets
# Link Set A: UC -> Morbid
links_A <- df %>%
  # We use 'value' to define the flow volume and 'UC' to color the links
  transmute(source = get_id(UC_lbl),
            target = get_id(Morbid_lbl),
            value  = value,
            group  = UC)

# Link Set B: Morbid -> IC
links_B <- df %>%
  # We use 'value' to define the flow volume and 'UC' to color the links
  transmute(source = get_id(Morbid_lbl),
            target = get_id(IC_lbl),
            value  = value,
            group  = UC)

# Combine the two link sets
links <- bind_rows(links_A, links_B)

# 5) Define a color scale for link groups (Now coloring by UC group)
#    It's usually best to color by the initial source (UC) in a 3-stage Sankey
uc_levels <- unique(links$group)
# Example palette (Tableau-like): purple, orange, green, blue, red
# Ensure you have enough colors for your unique UC levels
cols <- c("#1f77b4", "#ff7f0e", "#2ca02c", "#d62728", "#9467bd", "#8c564b", "#e377c2", "#7f7f7f", "#bcbd22", "#17becf")
cols <- cols[seq_along(uc_levels)]

colourScale <- JS(sprintf(
  'd3.scaleOrdinal()
    .domain(%s)
    .range(%s)',
  jsonlite::toJSON(uc_levels, auto_unbox = TRUE),
  jsonlite::toJSON(cols, auto_unbox = TRUE)
))

# 6) Render interactive Sankey
# Note: The LinkGroup is now 'UC' instead of 'Morbid'
p <- sankeyNetwork(Links = links, Nodes = nodes,
                   Source = "source", Target = "target",
                   Value = "value", NodeID = "name",
                   LinkGroup = "group",           # Links are colored by UC
                   units = "cases",
                   fontSize = 13, nodeWidth = 22, nodePadding = 10,
                   sinksRight = TRUE,
                   colourScale = colourScale)

# 7) Save HTML (and optionally snapshot to PNG)
saveWidget(p, "sankey_uc_morbid_ic.html", selfcontained = TRUE)

# ... (webshot2 command if needed)
                   
                   
##
  
# Install (run once) ----

# 1) Read the Stata-exported CSV (columns: UC, Morbid, IC, N)
df <- read_csv(file, show_col_types = FALSE) %>%
  rename(UC = uc_champs_group_desc,
         Morbid = morbid_cond_01_champs_group_desc,
         IC = ic_champs_group_desc,
         value = N)

# 2) Clean Morbid (trim spaces; replace NA/empty with 'Unknown')
df <- df %>%
  mutate(Morbid = str_squish(Morbid),
         Morbid = if_else(is.na(Morbid) | Morbid == "", "Unknown", Morbid))

# 3) Prefix node labels so left/right sides are distinct
df <- df %>%
  mutate(UC_lbl = paste0("UC: ", UC),
         IC_lbl = paste0("IC: ", IC))

# 4) Build Nodes (0-based indices) & Links (with LinkGroup = Morbid)
nodes <- data.frame(name = unique(c(df$UC_lbl, df$IC_lbl)))
id <- function(x) match(x, nodes$name) - 1

links <- df %>%
  transmute(source = id(UC_lbl),
            target = id(IC_lbl),
            value  = value,
            group  = Morbid)        # <- will color links by Morbid

# 5) Define a color scale whose DOMAIN matches all Morbid values
morbid_levels <- sort(unique(links$group))
# A Tableau-like palette — customize/order if you prefer
cols <- c("#9467bd", "#ff7f0e", "#2ca02c", "#1f77b4", "#d62728",
          "#8c564b", "#e377c2", "#7f7f7f", "#17becf")
cols <- cols[seq_along(morbid_levels)]  # trim to needed length

colourScale <- JS(sprintf(
  'd3.scaleOrdinal()
     .domain(%s)
     .range(%s)',
  jsonlite::toJSON(morbid_levels, auto_unbox = TRUE),
  jsonlite::toJSON(cols,           auto_unbox = TRUE)
))

# 6) Build the interactive Sankey (links colored by Morbid)
snk <- sankeyNetwork(
  Links      = links, Nodes = nodes,
  Source     = "source", Target = "target",
  Value      = "value",  NodeID = "name",
  LinkGroup  = "group",             # <-- key to color links by Morbid
  colourScale = colourScale,        # <-- D3 ordinal scale (domain must match)
  fontSize   = 13, nodeWidth = 24, nodePadding = 12, sinksRight = TRUE
)

# 7) Create a simple color legend (since networkD3 has no built-in legend)
legend_items <- lapply(seq_along(morbid_levels), function(i) {
  div(style = sprintf("display:flex;align-items:center;margin:4px 0;"),
      tags$span(style = sprintf("display:inline-block;width:14px;height:14px;background:%s;margin-right:8px;border:1px solid #555;", cols[i])),
      tags$span(morbid_levels[i])
  )
})
legend_box <- div(style = "font-family:Arial, sans-serif; font-size:12px; padding:8px;",
                  tags$strong("Morbid condition"),
                  do.call(tagList, legend_items))

# 8) Save as a single HTML page with legend + chart side-by-side
page <- tags$html(
  tags$head(tags$meta(charset="UTF-8")),
  tags$body(
    div(style="display:flex;gap:24px;align-items:flex-start;",
        div(style="min-width:220px;", legend_box),
        snk)
  )
)
saveWidget(page, "sankey_uc_ic_morbid.html", selfcontained = TRUE)
