# Figure 5. Original heatmap code with the confirmed revision changes:
# shared incidence-derived row order, corrected HDI display label, and >=75 label.
# Values remain the source-provided ASR (World) within each selected age range.
Sys.setlocale("LC_CTYPE", "English_United States.utf8")
library(patchwork)
dir.create("output", showWarnings = FALSE)
##############################################################################
#
##############################################################################

library(dplyr)
library(ggplot2)
library(tidyr)
library(scales)

raw <- read.csv(
  "data/age_region_hdi_heatmap_2024.csv",
  stringsAsFactors = FALSE, check.names = FALSE
)

regions <- c("Northern America", "Eastern Asia", "Eastern Africa", "Middle Africa",
             "Northern Africa", "Southern Africa", "Western Africa", "Caribbean",
             "Central America", "South-Eastern Asia", "South Central Asia", "Western Asia",
             "Eastern Europe", "Northern Europe", "Southern Europe", "Western Europe",
             "Australia-New Zealand", "Melanesia", "South America", "Micronesia", "Polynesia")

extra_labels <- c("China", "India", "Very HDI country", "High HDI country (but China)",
                   "Medium HDI country (but India)", "Low HDI country")
extra_display <- c(
  "China" = "China", "India" = "India",
  "Very HDI country" = "Very High HDI country",
  "High HDI country (but China)" = "High HDI country (but China)",
  "Medium HDI country (but India)" = "Medium HDI country (but India)",
  "Low HDI country" = "Low HDI country"
)

age_labels <- c("0-14", "15-29", "30-44", "45-59", "60-74", "75-85+")
N_GAP <- 3

dat <- raw %>%
  filter(Label %in% c(regions, extra_labels)) %>%
  mutate(Age_Group = factor(Age_Group, levels = age_labels))

plot_heatmap <- function(metric_name, y_lab_title, cbar_lab) {
  d <- dat %>% filter(Type == metric_name)

  region_order <- dat %>% filter(Type == "Incidence") %>% filter(Label %in% regions, Age_Group == "75-85+") %>%
    arrange(desc(`ASR (World)`)) %>% pull(Label)
  extra_order  <- dat %>% filter(Type == "Incidence") %>% filter(Label %in% extra_labels, Age_Group == "75-85+") %>%
    arrange(desc(`ASR (World)`)) %>% pull(Label)

  gap_rows <- paste0("__gap", seq_len(N_GAP), "__")
  row_order <- c(region_order, gap_rows, extra_order)

  d2 <- d %>%
    mutate(row_label = ifelse(Label %in% extra_labels, extra_display[Label], Label)) %>%
    select(Label, row_label, Age_Group, ASR = `ASR (World)`)

  gap_df <- expand.grid(Label = gap_rows, row_label = "", Age_Group = age_labels) %>%
    mutate(ASR = NA_real_)

  full <- bind_rows(d2, gap_df) %>%
    mutate(Label = factor(Label, levels = rev(row_order)))

  ggplot(full, aes(x = Age_Group, y = Label, fill = ASR)) +
    geom_tile(color = "white", linewidth = 0.6) +
    geom_text(aes(label = ifelse(is.na(ASR), "",
                                  ifelse(ASR < 10, sprintf("%.1f", ASR), sprintf("%.0f", ASR)))),
              size = 2.6,
              color = ifelse(full$ASR > max(full$ASR, na.rm = TRUE) * 0.55 |
                             full$ASR < max(full$ASR, na.rm = TRUE) * 0.12,
                             "white", "black")) +
    scale_fill_gradientn(
      colours = c("#3B4CC0", "#7B9FF9", "#DDDDDD", "#F49A7B", "#B40426"),
      trans = scales::trans_new(
        "power035", function(x) x^0.35, function(x) x^(1/0.35)
      ), na.value = "white", name = cbar_lab
    ) +
    scale_y_discrete(labels = function(x) ifelse(x %in% gap_rows, "", ifelse(x %in% names(extra_display), extra_display[x], x))) +
    scale_x_discrete(labels = c("0-14", "15-29", "30-44", "45-59", "60-74", "\u226575")) + labs(title = y_lab_title, x = "Age group (years)", y = NULL) +
    theme_minimal(base_size = 12) +
    theme(
      panel.grid = element_blank(),
      plot.title = element_text(face = "bold", size = 13),
      axis.text.y = element_text(size = 9), axis.text.x = element_text(angle = 30, hjust = 1),
      legend.key.height = grid::unit(5, "cm")
    )
}


fig_inc <- plot_heatmap("Incidence", NULL, "ASIR per 100,000")
fig_mort <- plot_heatmap("Mortality", NULL, "ASMR per 100,000")
fig5 <- (fig_inc | fig_mort) + plot_annotation(tag_levels = "A")
ggsave("output/Figure-5.pdf", fig5, width = 18, height = 12.5)
ggsave("output/Figure-5.png", fig5, width = 18, height = 12.5, dpi = 100)
