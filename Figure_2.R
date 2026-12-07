# Figure 2: preserved source plotting logic; portable input/output paths.
Sys.setlocale("LC_CTYPE", "English_United States.utf8")
library(patchwork)
dir.create("output", showWarnings = FALSE)
##############################################################################
##############################################################################

library(ggplot2)
library(dplyr)
library(ggrepel)

country_data <- read.csv(
  "data/country_ASIR_ASMR_2024.csv",
  stringsAsFactors = FALSE, check.names = FALSE
)

# Use the same source-provided regional rates as Table 1.
regional_data <- read.csv(
  "data/region_world_2024.csv",
  stringsAsFactors = FALSE, check.names = FALSE
)
required_regional_columns <- c(
  "Label", "ASR (World)_Both_Incidence", "ASR (World)_Both_Mortality"
)
if (!all(required_regional_columns %in% names(regional_data))) {
  stop("Missing required columns in the official regional data.")
}
official_regions <- regional_data %>%
  filter(Label != "World") %>%
  transmute(
    Region = Label,
    ASIR_RegionRate = as.numeric(`ASR (World)_Both_Incidence`),
    ASMR_RegionRate = as.numeric(`ASR (World)_Both_Mortality`)
  )
if (anyDuplicated(official_regions$Region)) {
  stop("Duplicate region labels in the official regional data.")
}
missing_regions <- setdiff(unique(country_data$Region), official_regions$Region)
if (anyNA(country_data$Region) || length(missing_regions) > 0) {
  stop("Missing or unmatched country regions: ",
       paste(missing_regions, collapse = ", "))
}
if (any(!is.finite(official_regions$ASIR_RegionRate)) ||
    any(!is.finite(official_regions$ASMR_RegionRate))) {
  stop("Official regional rates contain missing or non-finite values.")
}
# Discard legacy unweighted means; keep every country-level estimate unchanged.
country_data <- country_data %>%
  select(-any_of(c("ASIR_RegionRate", "ASMR_RegionRate"))) %>%
  left_join(official_regions, by = "Region")

region_levels <- sort(unique(country_data$Region))
country_data$Region <- factor(country_data$Region, levels = region_levels)

plot_region_country <- function(dat, value_col, region_col, color, axis_title, xmax, panel_title) {

  dat <- dat %>% filter(!is.na(.data[[value_col]]))

  region_summary <- dat %>%
    distinct(Region, .data[[region_col]]) %>%
    rename(RegionRate = !!region_col)

  extreme_labels <- dat %>%
    group_by(Region) %>%
    filter(.data[[value_col]] == max(.data[[value_col]]) |
           .data[[value_col]] == min(.data[[value_col]])) %>%
    distinct(Region, Label, .keep_all = TRUE) %>%
    ungroup()

  ggplot() +
    geom_point(data = dat, aes(x = .data[[value_col]], y = Region),
               shape = 124, size = 3, stroke = 1.2, colour = color, alpha = 0.8) +
    geom_point(data = region_summary, aes(x = RegionRate, y = Region),
               shape = 18, size = 5, colour = color) +
    geom_text_repel(data = extreme_labels, aes(x = .data[[value_col]], y = Region, label = Label),
                     size = 3, colour = "black", segment.size = 0.2, segment.colour = "grey50",
                     max.overlaps = Inf, seed = 42, direction = "both",
                     box.padding = 0.25, point.padding = 0.15) +
    scale_x_continuous(name = axis_title, limits = c(0, xmax), expand = expansion(mult = c(0.01, 0.02))) +
    labs(
      y = NULL, title = panel_title,
      caption = paste(
        "Diamonds: GLOBOCAN regional age-standardised rates (same source as Table 1).",
        "Vertical ticks: country-specific age-standardised rates.",
        sep = "\n"
      )
    ) +
    theme_bw(base_size = 13) +
    theme(
      panel.grid.major.x = element_blank(),
      panel.grid.minor = element_blank(),
      panel.grid.major.y = element_line(color = "black", linewidth = 0.3),
      panel.border = element_rect(color = "black", fill = NA, linewidth = 0.6),
      plot.title = element_text(face = "bold", size = 14),
      plot.caption = element_text(size = 9, hjust = 0),
      axis.text.y = element_text(size = 10, color = "black"),
      axis.text.x = element_text(size = 10, color = "black")
    )
}

fig_A <- plot_region_country(
  country_data, value_col = "ASIR", region_col = "ASIR_RegionRate",
  color = "#2E74C0", axis_title = "ASIR per 100,000",
  xmax = max(c(country_data$ASIR, country_data$ASIR_RegionRate), na.rm = TRUE) * 1.08,
  panel_title = "ASIR of brain & CNS cancer by country and region, 2024"
)

fig_B <- plot_region_country(
  country_data, value_col = "ASMR", region_col = "ASMR_RegionRate",
  color = "#CB454A", axis_title = "ASMR per 100,000",
  xmax = max(c(country_data$ASMR, country_data$ASMR_RegionRate), na.rm = TRUE) * 1.1,
  panel_title = "ASMR of brain & CNS cancer by country and region, 2024"
)

print(fig_A)
ggsave("output/Figure-2-1.png", fig_A, width = 12, height = 9, dpi = 300)

print(fig_B)
ggsave("output/Figure-2-2.png", fig_B, width = 12, height = 9, dpi = 300)

fig2 <- (fig_A / fig_B) + patchwork::plot_annotation(tag_levels = "A")
ggsave("output/Figure-2.pdf", fig2, width = 12, height = 18)
