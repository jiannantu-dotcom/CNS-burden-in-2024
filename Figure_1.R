# Figure 1: preserved source plotting logic; portable input/output paths.
Sys.setlocale("LC_CTYPE", "English_United States.utf8")
dir.create("output", showWarnings = FALSE)
##############################################################################
#   custom_colors <- c("#41ae3c", "#55B7E6", "#FDBFCA", "#ee4863", "#E02623")
#
##############################################################################

library(ggplot2)
library(dplyr)
library(patchwork)

country_data <- read.csv(
  "data/country_ASIR_ASMR_2024.csv",
  stringsAsFactors = FALSE,
  check.names = FALSE,
  fileEncoding = "UTF-8"
)

##########################################################################
##########################################################################

to_ascii <- function(x) {
  y <- iconv(x, from = "UTF-8", to = "ASCII//TRANSLIT")
  y[is.na(y)] <- x[is.na(y)]
  y
}

worldData <- map_data("world")

small_map_data <- country_data
small_map_data$Label <- to_ascii(small_map_data$Label)

rename_tbl <- c(
  "United States of America"                 = "USA",
  "Russian Federation"                       = "Russia",
  "United Kingdom"                           = "UK",
  "Congo, Republic of"                       = "Republic of Congo",
  "Congo, Democratic Republic of"            = "Democratic Republic of the Congo",
  "Iran, Islamic Republic of"                = "Iran",
  "Korea, Democratic People's Republic of"   = "North Korea",
  "Korea, Republic of"                       = "South Korea",
  "Tanzania, United Republic of"             = "Tanzania",
  "Czechia"                                  = "Czech Republic",
  "Republic of Moldova"                      = "Moldova",
  "Viet Nam"                                 = "Vietnam",
  "Lao People's Democratic Republic"         = "Laos",
  "Syrian Arab Republic"                     = "Syria",
  "Brunei Darussalam"                        = "Brunei",
  "Turkiye"                                  = "Turkey",
  "Bosnia Herzegovina"                       = "Bosnia and Herzegovina",
  "Eswatini"                                 = "Swaziland",
  "France (metropolitan)"                    = "France",
  "The Netherlands"                          = "Netherlands",
  "Cote d'Ivoire"                            = "Ivory Coast",
  "The Republic of the Gambia"               = "Gambia",
  "Bolivia (Plurinational State of)"         = "Bolivia",
  "French Guyana"                            = "French Guiana",
  "France, Guadeloupe"                       = "Guadeloupe",
  "France, Martinique"                       = "Martinique",
  "France, La Reunion"                       = "Reunion",
  "Gaza Strip and West Bank"                 = "Palestine",
  "Venezuela (Bolivarian Republic of)"       = "Venezuela"
)

for (old in names(rename_tbl)) {
  small_map_data$Label[small_map_data$Label == old] <- rename_tbl[[old]]
}

a <- small_map_data[small_map_data$Label == "Trinidad and Tobago", ]
if (nrow(a) == 1) {
  small_map_data$Label[small_map_data$Label == "Trinidad and Tobago"] <- "Trinidad"
  a$Label <- "Tobago"
  small_map_data <- rbind(small_map_data, a)
}

names(small_map_data)[names(small_map_data) == "Label"] <- "location"

small_map_data_asir <- small_map_data %>%
  full_join(worldData, ., by = c("region" = "location")) %>%
  filter(region != "Antarctica")

small_map_data_asmr <- small_map_data %>%
  full_join(worldData, ., by = c("region" = "location")) %>%
  filter(region != "Antarctica")

##########################################################################
##########################################################################

make_world_map <- function(dat, value_col, breaks, labels, colors, legend_title) {

  dat$fill_grp <- cut(dat[[value_col]], breaks = breaks, labels = labels, include.lowest = TRUE)
  color_mapping <- setNames(colors, labels)

  fig <- dat %>%
    ggplot() +
    geom_polygon(aes(x = long, y = lat, group = group, fill = fill_grp),
                 colour = "black", linewidth = 0.5) +
    theme_bw() +
    scale_fill_manual(values = color_mapping, name = legend_title, labels = labels, na.value = "grey80") +
    theme(
      legend.position = c(0.15, 0.23),
      legend.justification = c(0.5, 0.5),
      legend.box.just = "left",
      plot.title = element_text(color = "black", size = 10),
      legend.title = element_text(color = "black", size = 12),
      legend.text = element_text(color = "black", size = 12),
      panel.grid = element_blank(),
      panel.border = element_rect(color = "black", fill = NA, linewidth = 0.5),
      axis.title.x = element_blank(), axis.text.x = element_blank(), axis.ticks.x = element_blank(),
      axis.title.y = element_blank(), axis.text.y = element_blank(), axis.ticks.y = element_blank()
    )

  p2 <- fig + labs(x = " ", y = "", title = "Caribbean and central America") +
    coord_cartesian(xlim = c(-92, -60), ylim = c(5, 27)) + theme(legend.position = "none")
  p3 <- fig + labs(x = " ", y = "", title = "Persian Gulf") +
    coord_cartesian(xlim = c(45, 55), ylim = c(19, 31)) + theme(legend.position = "none")
  p4 <- fig + labs(x = " ", y = "", title = "Balkan Peninsula") +
    coord_cartesian(xlim = c(12, 32), ylim = c(35, 53)) + theme(legend.position = "none")
  p5 <- fig + labs(x = " ", y = "", title = "Southeast Asia") +
    coord_cartesian(xlim = c(98, 123), ylim = c(-10, 8)) + theme(legend.position = "none")
  p6 <- fig + labs(x = " ", y = "", title = "West Africa") +
    coord_cartesian(xlim = c(-17, -7), ylim = c(7, 20)) + theme(legend.position = "none")
  p7 <- fig + labs(x = " ", y = "", title = "Eastern \nMediterranean") +
    coord_cartesian(xlim = c(32, 37), ylim = c(29, 35)) + theme(legend.position = "none")
  p8 <- fig + labs(x = " ", y = "", title = "Northern Europe") +
    coord_cartesian(xlim = c(5, 25), ylim = c(48, 60)) + theme(legend.position = "none")

  A <- (p6 | p7) / p8

  fig +
    (p2 + p3 + p4 + p5 + A + plot_layout(ncol = 5, widths = c(1.5, 1, 1.1, 1.2, 1))) +
    plot_layout(ncol = 1, heights = c(9, 3))
}

##########################################################################
##########################################################################

multi_colors <- c("#41ae3c", "#55B7E6", "#FDBFCA", "#ee4863", "#E02623")

asir_labels <- c("0-2", "2-4", "4-6", "6-8", "8-10")
fig_asir <- make_world_map(
  small_map_data_asir, "ASIR",
  breaks = seq(0, 10, length.out = 6), labels = asir_labels,
  colors = multi_colors,
  legend_title = "Age-standardised incidence\n(per 100000 person-years)"
)

asmr_labels <- c("0-1.5", "1.5-3", "3-4.5", "4.5-6", "6-7.5")
fig_asmr <- make_world_map(
  small_map_data_asmr, "ASMR",
  breaks = seq(0, 7.5, length.out = 6), labels = asmr_labels,
  colors = multi_colors,
  legend_title = "Age-standardised mortality\n(per 100000 person-years)"
)

print(fig_asir)
ggsave("output/Figure-1-1.png",
       fig_asir, width = 16, height = 8.5, dpi = 300)

print(fig_asmr)
ggsave("output/Figure-1-2.png",
       fig_asmr, width = 16, height = 8.5, dpi = 300)

fig1 <- (wrap_elements(full = fig_asir) / wrap_elements(full = fig_asmr)) +
  plot_annotation(tag_levels = "A")
ggsave("output/Figure-1.pdf", fig1, width = 16, height = 17)
