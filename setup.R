library(data.table)
library(ggplot2)
library(magrittr)
library(readxl)
library(plotly)

sudet_colors <- c(
  "Hesacup"         = "#487B9B",
  "Piirisarja"      = "#83B5A5",
  "Harjoitusottelut" = "#E1B77C",
  "Turnaukset"      = "#BC879B"
)

sudet_colors <- c(
  "Piirisarja"       = "#65B98B",
  "Hesacup"          = "#6D9FC5",
  "Turnaukset"       = "#C96B68",
  "Harjoitusottelut" = "#E1B77C"
)

files <- list.files(
  path = "tulokset",
  pattern = "^[0-9]{4}\\.xlsx$",
  full.names = TRUE
)

years <- tools::file_path_sans_ext(basename(files))

tulokset <- rbindlist(lapply(files, function(f) {
  d <- as.data.table(read_excel(f))
  d[, vuosi := as.integer(tools::file_path_sans_ext(basename(f)))]
  d
}), use.names = TRUE)

tulokset[, tyyppi := tyyppi |> factor(
  levels = c("p", "hc", "t", "h"),
  labels = c(
    "Piirisarja",
    "Hesacup",
    "Turnaukset",
    "Harjoitusottelut"
  )
)]

years <- sort(unique(tulokset$vuosi), decreasing = TRUE)

get_stats <- function(dt) {
  dt[, .(
    ottelut   = .N,
    maalit    = sum(maalit, na.rm = TRUE),
    paastetyt = sum(paastetyt, na.rm = TRUE),
    voitot    = sum(maalit > paastetyt, na.rm = TRUE),
    tasapelit = sum(maalit == paastetyt, na.rm = TRUE),
    tappiot   = sum(maalit < paastetyt, na.rm = TRUE)
  )]
}

plot_results <- function(dt, group = "ottelut") {
  
  d <- dt[, .(
    Voitot    = sum(maalit > paastetyt),
    Tasapelit = sum(maalit == paastetyt),
    Tappiot   = sum(maalit < paastetyt),
    Tehdyt    = sum(maalit),
    Päästetyt = sum(paastetyt)
  ), by = tyyppi]
  
  vars <- if (group == "ottelut") {
    c("Voitot", "Tasapelit", "Tappiot")
  } else {
    c("Tehdyt", "Päästetyt")
  }
  
  d <- melt(
    d,
    id.vars = "tyyppi",
    measure.vars = vars,
    variable.name = "mittari",
    value.name = "N"
  )
  
  d[, mittari := factor(mittari, levels = vars)]
  
  # Kokonaislukemat
  totals <- d[, .(N = sum(N)), by = mittari]
  
  stacked <- uniqueN(dt$tyyppi) > 1
  
  p <- ggplot(d, aes(x = mittari, y = N, fill = tyyppi)) +
    geom_col(width = 0.8) +
    geom_text(
      aes(label = ifelse(N > 0, N, "")),
      position = position_stack(vjust = 0.5),
      colour = "#101211",
      size = 5
    ) +
    scale_fill_manual(values = sudet_colors) +
    scale_x_discrete(drop = FALSE) +
    scale_y_continuous(
      expand = expansion(mult = c(0, 0.15))
    ) +
    labs(fill = NULL) +
    theme_sudet() +
    theme(
      legend.position = if (stacked) "top" else "none"
    )
  
  # Kokonaislukemat pinottujen palkkien päälle
  if (stacked) {
    p <- p +
      geom_text(
        data = totals,
        aes(x = mittari, y = N, label = N),
        inherit.aes = FALSE,
        colour = "#F0F3EF",
        fontface = "bold",
        size = 5,
        vjust = -0.5
      )
  }
  
  p
}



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