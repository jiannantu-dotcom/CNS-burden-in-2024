# Figure 3: preserved source plotting logic; portable input/output paths.
Sys.setlocale("LC_CTYPE", "English_United States.utf8")
dir.create("output", showWarnings = FALSE)
##############################################################################
#
#
##############################################################################

library(ggplot2)
library(dplyr)
library(tidyr)
library(patchwork)

region_world <- read.csv(
  "data/region_world_2024.csv",
  stringsAsFactors = FALSE, check.names = FALSE
)

plot_data <- bind_rows(
  region_world %>% transmute(Label, Sex = "Male",
                              Incidence = `ASR (World)_Male_Incidence`,
                              Mortality = `ASR (World)_Male_Mortality`),
  region_world %>% transmute(Label, Sex = "Female",
                              Incidence = `ASR (World)_Female_Incidence`,
                              Mortality = `ASR (World)_Female_Mortality`)
) %>%
  pivot_longer(cols = c(Incidence, Mortality), names_to = "RateType", values_to = "Rate") %>%
  mutate(Rate = ifelse(RateType == "Mortality", -Rate, Rate))

jama_colors <- c("Incidence" = "#2E74C0", "Mortality" = "#CB454A")

plot_sex_group <- function(sex_group) {
  data_subset <- plot_data %>% filter(Sex == sex_group)

  y_max <- max(data_subset$Rate[data_subset$RateType == "Incidence"], na.rm = TRUE)
  y_min <- -max(-data_subset$Rate[data_subset$RateType == "Mortality"], na.rm = TRUE) * -1
  y_min <- min(data_subset$Rate[data_subset$RateType == "Mortality"], na.rm = TRUE)
  y_limits <- c(y_min * 1.15, y_max * 1.15)
  y_breaks <- pretty(y_limits, n = 7)

  all_labels <- unique(data_subset$Label)

  hdi_labels <- c("Very HDI country", "High HDI country", "Medium HDI country", "Low HDI country")
  hdi_labels <- hdi_labels[hdi_labels %in% all_labels]

  hdi_order <- data_subset %>%
    filter(Label %in% hdi_labels) %>%
    group_by(Label) %>%
    summarise(max_rate = max(Rate, na.rm = TRUE), .groups = "drop") %>%
    arrange(desc(max_rate)) %>%
    pull(Label)

  remaining_labels <- setdiff(all_labels, hdi_labels)
  remaining_order <- data_subset %>%
    filter(Label %in% remaining_labels) %>%
    group_by(Label) %>%
    summarise(max_rate = max(Rate, na.rm = TRUE), .groups = "drop") %>%
    arrange(desc(max_rate)) %>%
    pull(Label)

  world_label <- "World"
  world_exists <- world_label %in% remaining_order
  remaining_order_no_world <- setdiff(remaining_order, world_label)

  custom_order <- if (world_exists) {
    c(world_label, remaining_order_no_world, hdi_order)
  } else {
    c(remaining_order_no_world, hdi_order)
  }
  custom_order <- rev(custom_order)

  ggplot(data_subset, aes(x = factor(Label, levels = custom_order),
                          y = Rate,
                          fill = RateType)) +
    geom_bar(stat = "identity", position = "identity", width = 0.7) +
    geom_text(aes(label = abs(round(Rate, 1))),
              hjust = ifelse(data_subset$RateType == "Mortality", 1.0, -0.1),
              vjust = 0.5,
              color = "black", size = 3.5) +
    coord_flip(clip = "off") +
    scale_y_continuous(labels = abs,
                        name = "Age-standardised rate per 100,000",
                        limits = y_limits,
                        breaks = y_breaks,
                        expand = c(0, 0)) +
    scale_fill_manual(values = jama_colors) +
    labs(
      title = sex_group,
      subtitle = "Brain & CNS Cancer Incidence and Mortality, 2024",
      x = "World and Regions",
      fill = "Rate Type"
    ) +
    theme_minimal(base_family = "serif") +
    theme(
      plot.title = element_text(size = 14, face = "bold", hjust = 0.5, color = "#333333"),
      plot.subtitle = element_text(size = 12, hjust = 0.5, color = "#333333"),
      axis.title = element_text(size = 12, face = "plain", color = "#333333"),
      axis.title.x = element_text(margin = margin(t = 10)),
      axis.text.x = element_text(size = 10, color = "#333333"),
      axis.text.y = element_text(size = 10, color = "#333333", hjust = 0, margin = margin(r = 5)),
      legend.position = "top",
      legend.title = element_text(size = 12, face = "bold", color = "#333333"),
      legend.text = element_text(size = 10, color = "#333333"),
      panel.grid.major.y = element_blank(),
      panel.grid.major.x = element_blank(),
      panel.grid.minor.x = element_blank(),
      axis.line.x = element_line(linewidth = 1, color = "#333333"),
      axis.line.y = element_line(linewidth = 0.5, color = "#666666"),
      axis.ticks.x = element_line(linewidth = 0.5, color = "#333333"),
      axis.ticks.y = element_line(linewidth = 0.5, color = "#333333"),
      axis.ticks.length = unit(0.15, "cm"),
      plot.margin = margin(10, 20, 20, 10)
    )
}

sex_groups <- c("Male", "Female")
plots <- lapply(sex_groups, plot_sex_group)
final_plot <- wrap_plots(plots) + plot_layout(ncol = 2)

print(final_plot)

ggsave("output/Figure-3-1.png",
       final_plot, width = 16, height = 9, dpi = 300)

ggsave("output/Figure-3.pdf", final_plot, width = 16, height = 9)
