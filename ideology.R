library(plotly)
library(dplyr)
library(readr)

# Example data (replace with your own DW-NOMINATE scores)
# Your dataset should look like: Member | Party | Chamber | Ideology
members <- read.csv("ideology/congress_ideology.csv")

# Highlight Ted Cruz
highlight_name <- "CRUZ, Rafael Edward (Ted)"
highlight_val <- members %>%
  filter(bioname == highlight_name) %>%
  pull(nominate_dim1)

# Create a column for histogram color
members <- members %>%
  mutate(
    bin_color = case_when(
      bioname == highlight_name & nominate_dim1 < 0 ~ "blue",
      bioname == highlight_name & nominate_dim1 >= 0 ~ "red",
      TRUE ~ "#333333"
    )
  )


# Define bins
bin_edges <- seq(-1, 1, by = 0.08)

# Compute histogram
hist_data <- members %>%
  mutate(
    bin = cut(nominate_dim1, breaks = bin_edges, include.lowest = TRUE)
  ) %>%
  group_by(bin) %>%
  summarise(
    count = n(),
    # Determine if this bin contains the highlight
    highlight = any(bioname == highlight_name),
    highlight_val_in_bin = ifelse(highlight, nominate_dim1[bioname == highlight_name][1], NA_real_)
  ) %>%
  ungroup() %>%
  mutate(
    color = case_when(
      highlight & highlight_val_in_bin < 0 ~ "#2F4F4F",
      highlight & highlight_val_in_bin >= 0 ~ "#8B0000",
      TRUE ~ "#333333"
    )
  )

# Get bin midpoints for x-axis
hist_data <- hist_data %>%
  mutate(
    x_mid = as.numeric(sub("\\[|\\(|\\]|\\)", "", sub(",.*", "", bin))) + diff(bin_edges)[1]/2
  )

# Plot
id_plot <- plot_ly(
  hist_data,
  x = ~x_mid,
  y = ~count,
  type = "bar",
  marker = list(color = ~color),
  height = 200
) %>%
  add_trace(
    type = "scatter",
    mode = "text",
    x = highlight_val,
    y = -4,  
    text = "▲",
    textfont = list(size = 14, color = "#333333"),
    showlegend = FALSE,
    cliponaxis = FALSE
  ) %>%
  layout(
    barmode = "overlay",
    xaxis = list(
      title = "",
      range = c(-1,1),
      tickvals = c(-1, 1),
      ticktext = c("Liberal", "Conservative"),
      tickfont = list(family = 'Times New Roman', size = 10, color = "#333333")
    ),
    yaxis = list(title = "", showticklabels = FALSE, range = c(-4, max(hist_data$count))),
    bargap = 0.2,
    showlegend = FALSE,
    plot_bgcolor = 'transparent',
    paper_bgcolor = 'transparent',
    margin = list(l = 30, r = 30, t = 20, b = 20)
  )
  

id_plot

