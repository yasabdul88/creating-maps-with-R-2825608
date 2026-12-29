# --- Install/Load Packages (REQUIRED) ---
if (!require("pacman")) install.packages("pacman")
pacman::p_load(dplyr, networkD3, htmlwidgets, jsonlite)

# ==========================================================
# 1) DATA PREPARATION: Convert Titanic table to a data frame
# ==========================================================

# The Titanic data is a 4-dimensional array. We convert it to a data frame.
df_titanic <- as.data.frame(Titanic) %>%
  # Filter out records where Freq (count) is 0
  filter(Freq > 0)

# ==========================================================
# 2) DATA TRANSFORMATION AND LABEL CREATION
#    - Define Source, Target, Value, and Group (for coloring)
# ==========================================================

# We want flow from Class (Source) to Survived (Target)
df_links <- df_titanic %>%
  mutate(
    # Source Node Label
    Source_lbl = paste0("Class: ", Class),
    # Target Node Label
    Target_lbl = paste0("Survived: ", Survived),
    # Value (flow volume)
    value = Freq,
    # Group for coloring (We'll color based on Survival status)
    group_color = Survived
  )

# ==========================================================
# 3) CREATE NODES LIST (All unique labels)
# ==========================================================

nodes <- data.frame(name = unique(c(df_links$Source_lbl, df_links$Target_lbl)))

# ==========================================================
# 4) CREATE LINKS LIST (Map labels to 0-based indices)
# ==========================================================

# Helper function for 0-based indexing
get_id <- function(x) match(x, nodes$name) - 1

links <- df_links %>%
  transmute(
    source = get_id(Source_lbl), # 0-based index of the Source node
    target = get_id(Target_lbl), # 0-based index of the Target node
    value  = value,
    group  = group_color
  )

# ==========================================================
# 5) DEFINE CUSTOM COLOR SCALE
# ==========================================================

# We'll define colors for "No" (Did not survive) and "Yes" (Survived)
group_levels <- unique(links$group)

# Define specific colors: Red for "No", Green for "Yes"
custom_cols <- c("No" = "#D62728", "Yes" = "#2CA02C") 
cols <- custom_cols[group_levels]

# Create the JavaScript color scale
colourScale <- JS(sprintf(
  'd3.scaleOrdinal() .domain(%s) .range(%s)',
  jsonlite::toJSON(names(cols), auto_unbox = TRUE), # Use the group names
  jsonlite::toJSON(unname(cols), auto_unbox = TRUE)  # Use the hex codes
))

# ==========================================================
# 6) RENDER INTERACTIVE SANKEY DIAGRAM
# ==========================================================

p_titanic <- sankeyNetwork(Links = links, Nodes = nodes,
                           Source = "source", Target = "target",
                           Value = "value", NodeID = "name",
                           LinkGroup = "group",
                           units = "passengers",
                           fontSize = 12, nodeWidth = 20, nodePadding = 10,
                           sinksRight = TRUE,
                           colourScale = colourScale)

# Display the diagram
p_titanic

# ==========================================================
# 7) SAVE OUTPUT
# ==========================================================

saveWidget(p_titanic, "sankey_titanic_survival.html", selfcontained = TRUE)