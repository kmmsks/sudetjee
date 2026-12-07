
library(ggplot2)
library(magrittr)

sudet_palette <- c(
  "#487B9B",
  "#83B5A5",
  "#E1B77C",
  "#C96B68"
)

theme_sudet <- function(base_size = 13) {
  theme_void(base_size = base_size) +
    theme(
      text = element_text(colour = "#F0F3EF"),
      
      plot.background = element_rect(
        fill = "#101211", colour = NA
      ),
      
      axis.text.x = element_text(
        colour = "#F0F3EF",
        margin = margin(t = 8)
      ),
      
      legend.position = "top",
      legend.title = element_blank(),
      legend.text = element_text(colour = "#F0F3EF"),
      
      plot.margin = margin(10, 10, 10, 10)
    )
}