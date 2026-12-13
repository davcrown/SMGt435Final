# R/plot_style.R
# Shared figure palette, theme and saving. Sourced after R/common.R.

suppressPackageStartupMessages({ library(ggplot2); library(scales) })

ink <- "#0b0b0b"; ink_2 <- "#52514e"; muted <- "#898781"; accent <- "#eb6834"; blue_main <- "#1c5cab"
accent_light <- "#fde0c5"

theme_ump <- function() {
  theme_minimal(base_size = 11) +
    theme(plot.background  = element_rect(fill = "white", color = NA),
          panel.grid.minor = element_blank(),
          panel.grid.major = element_line(color = "#ecebe8", linewidth = 0.35),
          plot.title       = element_text(face = "bold", color = ink, size = 13.5),
          plot.subtitle    = element_text(color = ink_2, size = 9.5, margin = margin(b = 10)),
          plot.caption     = element_text(color = muted, size = 8, hjust = 0),
          axis.title       = element_text(color = ink_2, size = 9.5),
          axis.text        = element_text(color = muted, size = 8.5),
          legend.title     = element_text(color = ink, size = 9, face = "bold"),
          legend.text      = element_text(color = ink_2, size = 8.5),
          plot.title.position = "plot")
}

save_fig <- function(file, p, w, h) ggsave(file.path("output", file), p, width = w, height = h, dpi = 300, bg = "white")
