# custom function for creating accumulated annual rainfall figure for annual reports

plot_cumulative_rain <- function(
    data,
    x_var = dolwy,
    y_var = cumulative_rain,
    group_var = wy,
    label_var = year_label,
    x_breaks_df = dolwy,
    x_limits = c(0, 430),
    y_break_width = 5,
    y_label = "Cumulative rainfall (in)",
    x_label = "Date",
    plot_title = NULL,
    plot_caption = NULL
) {
  ggplot(
    data = data,
    aes(
      x = {{ x_var }},
      y = {{ y_var }},
      group = {{ group_var }},
      color = {{ group_var }}
    )
  ) +
    geom_line(linewidth = 1) +
    scale_x_continuous(
      breaks = x_breaks_df$dolwy,
      labels = x_breaks_df$mon,
      limits = x_limits
    ) +
    scale_y_continuous(
      breaks = breaks_width(y_break_width),
      expand = c(0, 1)
    ) +
    geom_text_repel(
      aes(
        x = {{ x_var }} + 4,
        y = {{ y_var }},
        label = {{ label_var }}
      ),
      direction = "y",
      hjust = 0,
      size = 5
    ) +
    labs(
      title = plot_title,
      caption = plot_caption,
      y = y_label,
      x = x_label
    ) +
    theme_bw() +
    theme(
      text = element_text(size = 15),
      axis.ticks.length.x = unit(0.5, "cm"),
      axis.text.x = element_text(vjust = 5.5, hjust = -0.2),
      panel.grid = element_line(color = "white"),
      legend.position = "none"
    )
}