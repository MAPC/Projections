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

sv.bar.chart_ <- function(df, x_var, y_var, x_label, y_label, custom_title, geo, label_fn = scales::label_comma(accuracy = 100), base_family = "", sort_bars = FALSE){
  
  data <- if (is.character(df)) get(df, envir = parent.frame()) else df
  
  y_vals  <- data[[y_var]]
  has_neg <- any(y_vals < 0, na.rm = TRUE)
  x_vals <- factor(data[[x_var]])
  if (sort_bars) x_vals <- reorder(x_vals, y_vals)
  data[[x_var]] <- x_vals
  
  bar_fill   <- "#4E6E9E"  # muted blue: reads clearly, prints well in grayscale
  text_dark  <- "#1F2933"
  text_muted <- "#5F6B7A"
  grid_col   <- "#E3E7EC"
  
  graph <- ggplot(data, aes(x = .data[[x_var]], y = .data[[y_var]])) +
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

mv.bar.chart_ <- function(df, x_var, y_var, group_var,
                          x_label, y_label, group_label, custom_title, geo,
                          stacked         = "stack",
                          label_fn        = scales::label_comma(),
                          segment_labels  = c("share", "value", "none"),
                          show_labels     = TRUE,
                          show_total      = TRUE,
                          min_label_share = 0.06,
                          show_grid       = TRUE,
                          base_family     = "",
                          palette         = c("#4E6E9E", "#8FA8CC", "#E3A33B",
                                              "#5FA38A", "#B3647A", "#8C8C8C"),
                          legend_toggle   = FALSE,
                          label_size      = 3.6){
  
  segment_labels <- match.arg(segment_labels)
  
  # accept a string or a ggplot2 position object
  mode <- if (is.character(stacked)) {
    match.arg(stacked, c("stack", "fill", "dodge"))
  } else if (inherits(stacked, "PositionFill")) {   # check before Stack:
    "fill"                                          # Fill inherits from Stack
  } else if (inherits(stacked, "PositionStack")) {
    "stack"
  } else if (inherits(stacked, "PositionDodge")) {
    "dodge"
  } else {
    stop("`stacked` must be \"stack\", \"fill\" or \"dodge\".")
  }
  
  data <- if (is.character(df)) get(df, envir = parent.frame()) else df
  
  data <- data |>
    mutate(.x = factor(.data[[x_var]]),
           .g = factor(.data[[group_var]])) |>
    group_by(.x) |>
    mutate(.share = .data[[y_var]] / sum(.data[[y_var]], na.rm = TRUE)) |>
    ungroup()
  
  has_neg <- any(data[[y_var]] < 0, na.rm = TRUE)
  
  fills <- rep_len(palette, nlevels(data$.g))
  names(fills) <- levels(data$.g)
  
  text_dark  <- "#1F2933"
  text_muted <- "#5F6B7A"
  grid_col   <- "#E3E7EC"
  
  # label color inside segments: dark text on light fills, white on dark
  # The function determines the brightness of the palette colors, scores them and compares them to the
  # label colors to determine if black or white label text is appropriate.
  lum <- function(hex) {
    rgb <- grDevices::col2rgb(hex) / 255
    0.2126 * rgb[1, ] + 0.7152 * rgb[2, ] + 0.0722 * rgb[3, ]
  }
  
  data$.lab_col <- if_else(lum(fills[as.character(data$.g)]) > 0.5,
                           text_dark, "white")
  
  # bar and label positions for each mode
  # (reverse = TRUE puts the first factor level at the bottom of the stack)
  bar_pos <- switch(mode,
                    stack = position_stack(reverse = TRUE),
                    fill  = position_fill(reverse = TRUE),
                    dodge = position_dodge(width = 0.8)
  )
  lab_pos <- switch(mode,
                    stack = position_stack(vjust = 0.5, reverse = TRUE),
                    fill  = position_fill(vjust = 0.5, reverse = TRUE),
                    dodge = position_dodge(width = 0.8)
  )
  
  bar_width <- if (mode == "dodge") 0.75 else 0.6
  top_pad   <- if (mode == "fill") 0.02 else 0.12
  
  legend_title <- if (is.null(group_label) || group_label == "") NULL else group_label
  
  graph <- ggplot(data, aes(x = .x, y = .data[[y_var]], fill = .g)) +
    geom_col(position = bar_pos, width = bar_width,
             color = "white", linewidth = 0.4) +
    geom_hline(yintercept = 0, color = text_dark, linewidth = 0.6) +
    labs(
      title    = custom_title,
      subtitle = paste0(geo, ", 2020–2050"),
      x        = x_label,
      y        = if (mode == "fill" && (is.null(y_label) || y_label == "")) "Share of total" else y_label,
      fill     = legend_title,
      caption  = "Source: MAPC Data Services - Research Division"
    ) +
    scale_fill_manual(values = fills) +
    scale_y_continuous(
      labels = if (mode == "fill") scales::label_percent() else label_fn,
      breaks = scales::breaks_pretty(n = 5),
      expand = expansion(mult = c(if (has_neg) 0.12 else 0, top_pad))
    ) +
    guides(fill = guide_legend(nrow = nlevels(data$.g)+1, title.position = "top", reverse = legend_toggle)) +
    theme_minimal(base_size = 14, base_family = base_family) +
    theme(
      plot.title    = element_text(face = "bold", size = 18, color = text_dark,
                                   margin = margin(b = 4)),
      plot.subtitle = element_text(size = 13, color = text_muted,
                                   margin = margin(b = 10)),
      plot.caption  = element_text(size = 9.5, color = text_muted, hjust = 0,
                                   margin = margin(t = 12)),
      plot.title.position   = "plot",
      plot.caption.position = "plot",
      legend.position       = "right",
      legend.justification  = "left",
      legend.title          = element_text(size = 12, color = text_muted),
      legend.text           = element_text(size = 12, color = text_dark),
      legend.key.size       = unit(0.9, "lines"),
      legend.margin         = margin(0, 0, 6, 0),
      axis.title    = element_text(size = 12, color = text_muted),
      axis.title.x  = element_text(margin = margin(t = 8)),
      axis.title.y  = element_text(margin = margin(r = 8)),
      axis.text     = element_text(size = 12, color = text_muted),
      axis.text.x   = element_text(size = 13, color = text_dark),
      panel.grid.major.x = element_blank(),
      panel.grid.minor   = element_blank(),
      # set directly: a later panel.grid = element_blank() would not override it
      panel.grid.major.y = if (show_grid) element_line(color = grid_col, linewidth = 0.4)
      else element_blank(),
      plot.background    = element_rect(fill = "white", color = NA),
      plot.margin        = margin(16, 20, 12, 16)
    )
  
  # Ensures that if the graph does not have negative values that "0" is represented on the 
  # y axis
  if (!has_neg) graph <- graph + expand_limits(y = 0)
  # If there are no data labels to present, returns the graph and skips the lines which
  # manage data labels below
  if (!show_labels) return(graph)
  
  if (mode == "dodge") {
    # value above each bar (below for negatives)
    graph <- graph + geom_text(
      aes(label = label_fn(.data[[y_var]]),
          vjust = if_else(.data[[y_var]] >= 0, -0.5, 1.5),
          group = .g),
      position = lab_pos,
      size = label_size, family = base_family, color = text_dark
    )
  } else if (segment_labels != "none") {
    # label inside each segment, centered
    graph <- graph + geom_text(
      aes(
        label = if_else(
          abs(.share) >= min_label_share,
          if (segment_labels == "share") scales::percent(.share, accuracy = 1)
          else label_fn(.data[[y_var]]),
          ""
        ),
        group = .g,
        color = .lab_col
      ),
      position = lab_pos,
      size = label_size, family = base_family, fontface = "bold"
    ) +
      scale_color_identity()
  }
  
  if (mode == "stack" && show_total) {
    totals <- data |>
      group_by(.x) |>
      summarise(.total = round(sum(.data[[y_var]], na.rm = TRUE), -2),
                .top   = sum(pmax(.data[[y_var]], 0), na.rm = TRUE),
                .groups = "drop")
    graph <- graph + geom_text(
      data = totals,
      aes(x = .x, y = .top, label = label_fn(.total)),
      inherit.aes = FALSE,
      vjust = -0.6, size = label_size, family = base_family,
      color = text_dark, fontface = "bold"
    )
  }
  
  return(graph)
  
}

# ---------------------------------------------------------------------------
# Optional: register a font file that isn't installed system-wide, then pass
# base_family = "MyFont".
#
# systemfonts::register_font(
#   name  = "MyFont",
#   plain = "fonts/MyFont-Regular.ttf",
#   bold  = "fonts/MyFont-Bold.ttf"
# )
#
# Save with ragg so the font is used:
#   ggsave("chart.png", p, width = 10, height = 6, dpi = 300,
#          device = ragg::agg_png)
# ---------------------------------------------------------------------------


# Multi-variable bar chart: stacked, 100% stacked, or side-by-side.
#
# Your original signature is unchanged, so existing calls keep working:
#   mv.bar.chart_(df, x_var, y_var, group_var, x_label, y_label,
#                 group_label, custom_title, geo, stacked)
#
# Expects LONG data, one row per x value per group:
#   year | hh_type                   | households
#   2020 | Single-person             |    799,383
#   2020 | Multi-person, no children |  1,157,727
#   2020 | With children             |    799,383
# For "stack", the groups should add up to the total. Don't include a
# "Total" row; the bar height is the total.
#
# Arguments
#   df          the data frame, or its name as a string (old behavior).
#   x_var, y_var, group_var   column names as strings.
#   group_label legend title. NULL or "" hides it.
#   stacked     how bars are arranged:
#                 "stack"  segments stacked; bar height = total
#                 "fill"   segments stacked to 100%; composition only
#                 "dodge"  bars side by side
#               position_stack(), position_fill(), position_dodge() also work.
#   label_fn    number format for the y axis, totals and value labels.
#                 Nearest 100:  scales::label_comma(accuracy = 100)
#                 Millions:     scales::label_comma(scale = 1e-6, accuracy = 0.01, suffix = "M")
#                 Percent units (4.2): scales::label_number(accuracy = 0.1, suffix = "%")
#   segment_labels  text inside stacked segments: "share" (29%), "value"
#               (uses label_fn) or "none". Ignored for "dodge".
#   show_labels FALSE turns off all bar labels.
#   show_total  TRUE prints the total above each stacked bar ("stack" only).
#   min_label_share  stacked segments smaller than this share of their bar
#               get no label, so thin slices don't show cramped text.
#   show_grid   FALSE removes the gridlines.
#   base_family font family, "" for the device default.
#   palette     fill colors, recycled to the number of groups. The first
#               factor level of group_var gets the first color, sits at the
#               bottom of a stack, and comes first in the legend.
#   label_size  bar label size in mm (ggplot units); about 3 to 4.

mv.bar.chart_ <- function(df, x_var, y_var, group_var,
                          x_label, y_label, group_label, custom_title, geo,
                          stacked         = "stack",
                          label_fn        = scales::label_comma(),
                          segment_labels  = c("share", "value", "none"),
                          show_labels     = TRUE,
                          show_total      = TRUE,
                          min_label_share = 0.06,
                          show_grid       = TRUE,
                          base_family     = "",
                          palette         = c("#4E6E9E", "#8FA8CC", "#E3A33B",
                                              "#5FA38A", "#B3647A", "#8C8C8C"),
                          label_size      = 3.6) {
  
  segment_labels <- match.arg(segment_labels)
  
  # accept a string or a ggplot2 position object
  # Allows us to format the bars in the graph easily - stack them or put them next to each other.
  mode <- if (is.character(stacked)) {
    match.arg(stacked, c("stack", "fill", "dodge"))
  } else if (inherits(stacked, "PositionFill")) {   # check before Stack:
    "fill"                                          # Fill inherits from Stack
  } else if (inherits(stacked, "PositionStack")) {
    "stack"
  } else if (inherits(stacked, "PositionDodge")) {
    "dodge"
  } else {
    stop("`stacked` must be \"stack\", \"fill\" or \"dodge\".")
  }
  
  # Takes the data frame and makes it such that we dont need to prompt each variable call with get()
  data <- if (is.character(df)) get(df, envir = parent.frame()) else df
  
  # Creates a variable ".share" which represents the between group variable share 
  # so it can be used as a label later.
  data <- data |>
    mutate(.x = factor(.data[[x_var]]),
           .g = factor(.data[[group_var]])) |>
    group_by(.x) |>
    mutate(.share = .data[[y_var]] / sum(.data[[y_var]], na.rm = TRUE)) |>
    ungroup()
  
  has_neg <- any(data[[y_var]] < 0, na.rm = TRUE)
  
  # Determines the number of groups and assigns them to a color in the color palette
  fills <- rep_len(palette, nlevels(data$.g))
  names(fills) <- levels(data$.g)
  
  # Graph area colors
  text_dark  <- "#1F2933"
  text_muted <- "#5F6B7A"
  grid_col   <- "#E3E7EC"
  
  # label color inside segments: dark text on light fills, white on dark
  lum <- function(hex) {
    rgb <- grDevices::col2rgb(hex) / 255
    0.2126 * rgb[1, ] + 0.7152 * rgb[2, ] + 0.0722 * rgb[3, ]
  }
  data$.lab_col <- if_else(lum(fills[as.character(data$.g)]) > 0.5,
                           text_dark, "white")
  
  # bar and label positions for each mode
  # (reverse = TRUE puts the first factor level at the bottom of the stack)
  bar_pos <- switch(mode,
                    stack = position_stack(reverse = TRUE),
                    fill  = position_fill(reverse = TRUE),
                    dodge = position_dodge(width = 0.8)
  )
  lab_pos <- switch(mode,
                    stack = position_stack(vjust = 0.5, reverse = TRUE),
                    fill  = position_fill(vjust = 0.5, reverse = TRUE),
                    dodge = position_dodge(width = 0.8)
  )
  
  bar_width <- if (mode == "dodge") 0.75 else 0.6
  top_pad   <- if (mode == "fill") 0.02 else 0.12
  
  legend_title <- if (is.null(group_label) || group_label == "") NULL else group_label
  
  p <- ggplot(data, aes(x = .x, y = .data[[y_var]], fill = .g)) +
    geom_col(position = bar_pos, width = bar_width,
             color = "white", linewidth = 0.4) +
    geom_hline(yintercept = 0, color = text_dark, linewidth = 0.6) +
    labs(
      title    = custom_title,
      subtitle = paste0(geo, ", 2020–2050"),
      x        = x_label,
      y        = if (mode == "fill" && (is.null(y_label) || y_label == "")) "Share of total" else y_label,
      fill     = legend_title,
      caption  = "Source: MAPC Data Services - Research Division"
    ) +
    scale_fill_manual(values = fills) +
    scale_y_continuous(
      labels = if (mode == "fill") scales::label_percent() else label_fn,
      breaks = scales::breaks_pretty(n = 5),
      expand = expansion(mult = c(if (has_neg) 0.12 else 0, top_pad))
    ) +
    guides(fill = guide_legend(nrow = 1, title.position = "left")) +
    theme_minimal(base_size = 14, base_family = base_family) +
    theme(
      plot.title    = element_text(face = "bold", size = 18, color = text_dark,
                                   margin = margin(b = 4)),
      plot.subtitle = element_text(size = 13, color = text_muted,
                                   margin = margin(b = 10)),
      plot.caption  = element_text(size = 9.5, color = text_muted, hjust = 0,
                                   margin = margin(t = 12)),
      plot.title.position   = "plot",
      plot.caption.position = "plot",
      legend.position       = "top",
      legend.justification  = "left",
      legend.title          = element_text(size = 12, color = text_muted),
      legend.text           = element_text(size = 12, color = text_dark),
      legend.key.size       = unit(0.9, "lines"),
      legend.margin         = margin(0, 0, 6, 0),
      axis.title    = element_text(size = 12, color = text_muted),
      axis.title.x  = element_text(margin = margin(t = 8)),
      axis.title.y  = element_text(margin = margin(r = 8)),
      axis.text     = element_text(size = 12, color = text_muted),
      axis.text.x   = element_text(size = 13, color = text_dark),
      panel.grid.major.x = element_blank(),
      panel.grid.minor   = element_blank(),
      # set directly: a later panel.grid = element_blank() would not override it
      panel.grid.major.y = if (show_grid) element_line(color = grid_col, linewidth = 0.4)
      else element_blank(),
      plot.background    = element_rect(fill = "white", color = NA),
      plot.margin        = margin(16, 20, 12, 16)
    )
  
  if (!has_neg) p <- p + expand_limits(y = 0)
  
  if (!show_labels) return(p)
  
  if (mode == "dodge") {
    # value above each bar (below for negatives)
    p <- p + geom_text(
      aes(label = label_fn(.data[[y_var]]),
          vjust = if_else(.data[[y_var]] >= 0, -0.5, 1.5),
          group = .g),
      position = lab_pos,
      size = label_size, family = base_family, color = text_dark
    )
  } else if (segment_labels != "none") {
    # label inside each segment, centered
    p <- p + geom_text(
      aes(
        label = if_else(
          abs(.share) >= min_label_share,
          if (segment_labels == "share") scales::percent(.share, accuracy = 1)
          else label_fn(.data[[y_var]]),
          ""
        ),
        group = .g,
        color = .lab_col
      ),
      position = lab_pos,
      size = label_size, family = base_family, fontface = "bold"
    ) +
      scale_color_identity()
  }
  
  if (mode == "stack" && show_total) {
    totals <- data |>
      group_by(.x) |>
      summarise(.total = sum(.data[[y_var]], na.rm = TRUE),
                .top   = sum(pmax(.data[[y_var]], 0), na.rm = TRUE),
                .groups = "drop")
    p <- p + geom_text(
      data = totals,
      aes(x = .x, y = .top, label = label_fn(.total)),
      inherit.aes = FALSE,
      vjust = -0.6, size = label_size + 0.4, family = base_family,
      color = text_dark, fontface = "bold"
    )
  }
  
  p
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