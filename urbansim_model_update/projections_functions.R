# Queries the Census API to retrieve PUMS data.
# var.list: list of variables to include in the data query.
# yr: end year of the survey.
# srvy: one year or five year PUMS. Use either "acs1" or "acs5".
pums_query <- function(var.list, yr, srvy){
  get_pums(
    variables = var.list,
    state = "MA",
    year = yr,
    survey = srvy
  )
}

# Various helper functions for sorting unique data
sun <- function(x){
  sort(unique(x))}
lun <- function(x){
  length(unique(x))}
sna <- function(x){
  sort(names(x))}

# Visualization functions
# Single Variable Bar Charts

sv.bar.chart_ <- function(df, x_var, y_var, x_label, y_label, custom_title, geo, label_fn = scales::label_comma(accuracy = 100), base_family = ""){
  
  data <- if (is.character(df)) get(df, envir = parent.frame()) else df
  
  y_vals  <- data[[y_var]]
  has_neg <- any(y_vals < 0, na.rm = TRUE)
  
  bar_fill   <- "#4E6E9E"  # muted blue: reads clearly, prints well in grayscale
  text_dark  <- "#1F2933"
  text_muted <- "#5F6B7A"
  grid_col   <- "#E3E7EC"
  
  graph <- ggplot(data, aes(x = factor(.data[[x_var]]), y = .data[[y_var]])) +
    # zero baseline, drawn under the bars; matters most for negative values
    geom_hline(yintercept = 0, color = text_dark, linewidth = 0.6) +
    geom_col(width = 0.6, fill = bar_fill) +
    # labels sit above positive bars and below negative ones
    geom_text(
      aes(
        label = label_fn(.data[[y_var]]),
        vjust = if_else(.data[[y_var]] >= 0, -0.6, 1.6)
      ),
      size = 4.2, family = base_family, color = text_dark, fontface = "bold"
    ) +
    labs(
      title    = custom_title,
      subtitle = paste0(geo, ", 2020–2050"),
      x        = x_label,
      y        = y_label,
      caption  = "Source: MAPC Data Services - Research Division"
    ) +
    # scale_y_continuous(
    #   labels = scales::label_comma(),
    #   limits = c(if_else(min(get(df)[[y_var]]) < 0, (min(get(df)[[y_var]]) + (0.1*min(get(df)[[y_var]]))), 0),NA),
    #   expand = expansion(mult = c(0, .1)) 
    # ) +
    scale_y_continuous(
      labels = label_fn,
      breaks = scales::breaks_pretty(n = 5),
      # headroom for labels; extra room below zero only when needed
      expand = expansion(mult = c(if (has_neg) 0.15 else 0, 0.12))
    ) +
    theme_minimal(base_size = 14, base_family = base_family) +
    theme(
      # text hierarchy: bold title, muted subtitle, quiet axes
      plot.title = element_text(face = "bold", size = 18, color = text_dark, margin = margin(b = 4)),
      plot.subtitle = element_text(size = 13, color = text_muted, margin = margin(b = 14)),
      plot.caption  = element_text(size = 9.5, color = text_muted, hjust = 0, margin = margin(t = 12)),
      plot.title.position   = "plot",  # align title with the left edge of the figure
      plot.caption.position = "plot",
      axis.title    = element_text(size = 12, color = text_muted),
      axis.title.x  = element_text(margin = margin(t = 8)),
      axis.title.y  = element_text(margin = margin(r = 8)),
      axis.text     = element_text(size = 12, color = text_muted),
      axis.text.x   = element_text(size = 13, color = text_dark),
      # plot area: no border, horizontal gridlines only, light
      panel.grid.major.x = element_blank(),
      panel.grid.minor   = element_blank(),
      panel.grid.major.y = element_line(color = grid_col, linewidth = 0.4),
      plot.background    = element_rect(fill = "white", color = NA),
      plot.margin        = margin(16, 20, 12, 16)
    )
  
  return(graph)
  
}

# Multi-Variable Bar Charts

mv.bar.chart_ <- function(df, x_var, y_var, group_var, x_label, y_label, group_label, custom_title, geo, stacked){
  
  graph <- ggplot(data = get(df), aes(fill = get(group_var), x = get(x_var), y = get(y_var))) +
    geom_col(
      position = stacked,
      stat = "identity",
      width = .5,
      # fill = group_var,
      color = "black"
    ) +
    geom_text(aes(label = scales::comma(get(y_var))), vjust = -1, position = position_dodge(.9)) +
    labs(
      title = paste0(custom_title, ", ", geo ," (2020-2050)"),
      x = x_label,
      y = y_label,
      fill = group_label,
      caption = "Source: MAPC Data Services - Research Division"
    ) +
    scale_y_continuous(
      labels = scales::label_comma(),
      limits = c(if_else(min(get(df)[[y_var]]) < 0, (min(get(df)[[y_var]]) + (0.1*min(get(df)[[y_var]]))), 0),NA),
      expand = expansion(mult = c(0, .1))
    ) +
    theme_bw() +
    theme(
      panel.background = element_blank(),
      panel.border = element_rect(
        color = "black",
        fill = NA,
        size = 1
      ),
      plot.title = element_text(color = "black", size = 18),
      axis.title.x = element_text(color = "black", size = 16),
      axis.title.y = element_text(color = "black", size = 16),
      axis.text.x = element_text(color = "black", size = 14),
      axis.text.y = element_text(color = "black", size = 14)
    )
  
  return(graph)
  
}

# Single Variable Line Charts

sv.line.chart <- function(df, x_var, y_var, x_label, y_label, custom_title, geo,
                          label_fn = scales::label_comma(), show_grid = TRUE, base_family = "", zero_based  = TRUE){
  
  data <- if (is.character(df)) get(df, envir = parent.frame()) else df
  
  y_vals  <- data[[y_var]]
  has_neg <- any(y_vals < 0, na.rm = TRUE)
  
  line_col   <- "#4E6E9E"  # same blue as the bar charts
  text_dark  <- "#1F2933"
  text_muted <- "#5F6B7A"
  grid_col   <- "#E3E7EC"
  
  graph <- ggplot(data, aes(x = factor(.data[[x_var]]), y = .data[[y_var]], group = 1)) +
    geom_hline(yintercept = 0, color = text_dark, linewidth = 0.6) +
    geom_line(color = line_col, linewidth = 1.3, lineend = "round") +
    geom_point(shape = 21, size = 4, stroke = 1.5, fill = line_col, color = "white") +
    # labels above points, below them for negative values
    geom_text(
      aes(
        label = label_fn(.data[[y_var]]),
        vjust = if_else(.data[[y_var]] >= 0, -1.3, 2.2)
      ),
      size = 4.2, family = base_family, color = text_dark, fontface = "bold"
    ) +
    labs(
      title    = custom_title,
      subtitle = paste0(geo, ", 2020–2050"),
      x        = x_label,
      y        = y_label,
      caption  = "Source: MAPC Data Services - Research Division"
    ) +
    scale_x_discrete(expand = expansion(add = 0.4)) +
    scale_y_continuous(
      labels = label_fn,
      breaks = scales::breaks_pretty(n = 5),
      expand = expansion(mult = c(if (zero_based && !has_neg) 0 else 0.12, 0.15))
    ) +
    theme_minimal(base_size = 14, base_family = base_family) +
    theme(
      plot.title    = element_text(face = "bold", size = 18, color = text_dark,
                                   margin = margin(b = 4)),
      plot.subtitle = element_text(size = 13, color = text_muted,
                                   margin = margin(b = 14)),
      plot.caption  = element_text(size = 9.5, color = text_muted, hjust = 0,
                                   margin = margin(t = 12)),
      plot.title.position   = "plot",
      plot.caption.position = "plot",
      axis.title    = element_text(size = 12, color = text_muted),
      axis.title.x  = element_text(margin = margin(t = 8)),
      axis.title.y  = element_text(margin = margin(r = 8)),
      axis.text     = element_text(size = 12, color = text_muted),
      axis.text.x   = element_text(size = 13, color = text_dark),
      panel.grid.major.x = element_blank(),
      panel.grid.minor   = element_blank(),
      # set directly: a later panel.grid = element_blank() would not override it
      #panel.grid.major.y = if (show_grid) element_line(color = grid_col, linewidth = 0.4)
     # else element_blank(),
      plot.background    = element_rect(fill = "white", color = NA),
      plot.margin        = margin(16, 20, 12, 16)
    )
  
  return(graph)
  
}

# Multivariable Line Chart
mv.line.chart <- function(){
  
}