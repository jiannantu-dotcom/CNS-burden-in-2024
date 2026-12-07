# Figure 8. Global incidence and mortality projection scenarios, 2024-2050.
# Source-provided counts are plotted without recalculation.
library(dplyr)
library(ggplot2)
library(scales)
library(patchwork)
dir.create("output", showWarnings = FALSE)
raw <- read.csv("data/global_7scenarios_2024_2050.csv", stringsAsFactors = FALSE)
stopifnot(!anyDuplicated(raw[c("Type", "Year", "ScenarioLevel")]))
stopifnot(raw$Prediction[raw$Type == "Incidence" & raw$Year == 2050 & raw$ScenarioLevel == 0] == 482436)
stopifnot(raw$Prediction[raw$Type == "Mortality" & raw$Year == 2050 & raw$ScenarioLevel == 0] == 387326)
dat_all <- raw %>%
  mutate(
    ScenarioLabel = ifelse(ScenarioLevel == 0, "0% (constant rate)",
                            sprintf("%+d%%", ScenarioLevel)),
    ScenarioLabel = factor(ScenarioLabel, levels = c(
      "-3%", "-2%", "-1%", "0% (constant rate)", "+1%", "+2%", "+3%"
    ))
  ) %>%
  arrange(Type, ScenarioLevel, Year)

scenario_colors <- c(
  "-3%" = "#08519C", "-2%" = "#3182BD", "-1%" = "#9ECAE1",
  "0% (constant rate)" = "#2E5A87",
  "+1%" = "#FCAE91", "+2%" = "#FB6A4A", "+3%" = "#B7262F"
)
scenario_linewidth <- c(
  "-3%" = 1, "-2%" = 1, "-1%" = 1,
  "0% (constant rate)" = 1.6,
  "+1%" = 1, "+2%" = 1, "+3%" = 1
)

SUBTITLE <- paste0(
  "Projections are based on population growth and aging (baseline); ",
  "7 scenarios further assume an annual rate change of -3% to +3%, in addition to the baseline"
)

build_panel <- function(type_name, main_title, y_lab) {

  d <- dat_all %>% filter(Type == type_name)
  base_2024 <- d$Prediction[d$Year == 2024 & d$ScenarioLevel == 0]
  end_labels <- d %>% filter(Year == max(Year))

  ggplot(d, aes(x = Year, y = Prediction, color = ScenarioLabel,
                linewidth = ScenarioLabel, group = ScenarioLabel)) +
    geom_line() +
    geom_point(size = 2) +
    geom_text(data = end_labels,
              aes(label = comma(Prediction, big.mark = " ")),
              hjust = -0.15, size = 3.3, fontface = "bold", show.legend = FALSE) +
    annotate("text", x = 2024, y = base_2024,
             label = paste0("2024 baseline: ", comma(base_2024, big.mark = " ")),
             hjust = 0, vjust = 2.2, size = 3.2, color = "grey30") +
    scale_color_manual(values = scenario_colors, name = "Assumed annual ASR change\n(on top of population growth/aging)") +
    scale_linewidth_manual(values = scenario_linewidth, guide = "none") +
    scale_x_continuous(breaks = c(2024, 2030, 2035, 2040, 2045, 2050),
                        expand = expansion(mult = c(0.02, 0.16))) +
    scale_y_continuous(labels = label_number(scale_cut = cut_short_scale())) +
    labs(title = main_title, subtitle = SUBTITLE, x = "Year", y = y_lab) +
    theme_minimal(base_size = 12) +
    theme(
      panel.background = element_rect(fill = "white", color = NA),
      plot.background = element_rect(fill = "white", color = NA),
      panel.grid.major.x = element_blank(),
      panel.grid.minor = element_blank(),
      panel.grid.major.y = element_line(color = "grey88", linewidth = 0.3),
      axis.line.x = element_line(color = "black", linewidth = 0.4),
      axis.ticks.x = element_line(color = "black", linewidth = 0.4),
      axis.ticks.y = element_blank(),
      legend.position = c(0.02, 0.90),
      legend.justification = c(0, 1),
      legend.background = element_blank(),
      legend.key = element_blank(),
      legend.title = element_blank(),
      plot.title = element_text(face = "bold", size = 14, hjust = 0),
      plot.subtitle = element_text(size = 9, color = "grey30", hjust = 0)
    )
}


p_inc <- build_panel("Incidence", NULL, "Estimated number of new cases") + labs(subtitle = NULL, colour = NULL)
p_mort <- build_panel("Mortality", NULL, "Estimated number of deaths") + labs(subtitle = NULL, colour = NULL)

fig8 <- (p_inc | p_mort) + plot_annotation(tag_levels = "A")
ggsave("output/Figure-8.pdf", fig8, width = 16, height = 8)
ggsave("output/Figure-8.png", fig8, width = 16, height = 8, dpi = 150)
ggsave("output/Figure-8.tif", fig8, width = 16, height = 8, dpi = 600, compression = "lzw")
