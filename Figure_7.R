##############################################################################
# Figure 7 and Figure S2: Brain and CNS cancer EAPC forest plots
# Official EAPC estimates only
# Eight geographic groups; alphabetical order within each group
# No ranking by EAPC magnitude or statistical significance
# Recovered from the original plotting code and its separate-outcome update.
##############################################################################

Sys.setlocale("LC_CTYPE", "English_United States.utf8")
library(dplyr)
library(ggplot2)
library(patchwork)

data_file <- paste0(
  "data/",
  "eapc_country_official.csv"
)

eapc <- read.csv(
  data_file,
  stringsAsFactors = FALSE,
  check.names = FALSE,
  fileEncoding = "UTF-8-BOM"
)

required_columns <- c(
  "Label", "Region", "Type", "Period",
  "EAPC", "EAPC_low", "EAPC_up"
)

missing_columns <- setdiff(required_columns, names(eapc))

if (length(missing_columns) > 0) {
  stop("Missing columns: ", paste(missing_columns, collapse = ", "))
}

##############################################################################
# 1. Eight geographic groups, consistent with Figure 6
##############################################################################

group_map <- c(
  "Eastern Africa" = "Africa",
  "Middle Africa" = "Africa",
  "Northern Africa" = "Africa",
  "Southern Africa" = "Africa",
  "Western Africa" = "Africa",

  "Eastern Asia" = "Asia",
  "South-Eastern Asia" = "Asia",
  "South Central Asia" = "Asia",
  "Western Asia" = "Asia",

  "Eastern Europe" = "Central and eastern Europe",

  "Caribbean" = "Latin America",
  "Central America" = "Latin America",
  "South America" = "Latin America",

  "Northern America" = "Northern America and Oceania",
  "Australia-New Zealand" = "Northern America and Oceania",
  "Melanesia" = "Northern America and Oceania",
  "Micronesia" = "Northern America and Oceania",
  "Polynesia" = "Northern America and Oceania",

  "Northern Europe" = "Northern Europe",
  "Western Europe" = "Western Europe",
  "Southern Europe" = "Southern Europe"
)

group_order <- c(
  "Africa",
  "Asia",
  "Central and eastern Europe",
  "Latin America",
  "Northern America and Oceania",
  "Northern Europe",
  "Western Europe",
  "Southern Europe"
)

# Set1-style colours; colour represents geography only.
region_colours <- c(
  "Africa" = "#E41A1C",
  "Asia" = "#377EB8",
  "Central and eastern Europe" = "#4DAF4A",
  "Latin America" = "#984EA3",
  "Northern America and Oceania" = "#FF7F00",
  "Northern Europe" = "#A65628",
  "Western Europe" = "#F781BF",
  "Southern Europe" = "#666666"
)

##############################################################################
# 2. Validate data and shorten display names
##############################################################################

eapc <- eapc %>%
  mutate(
    across(c(Label, Region, Type, Period), trimws),
    across(
      c(EAPC, EAPC_low, EAPC_up),
      ~ suppressWarnings(as.numeric(.x))
    ),
    Group = unname(group_map[Region]),
    DisplayName = case_when(
      Label == "Korea, Republic of" ~ "South Korea",
      Label %in% c(
        "United States of America",
        "United States"
      ) ~ "USA",
      Label == "United Kingdom" ~ "UK",
      Label == "Netherlands, The" ~ "Netherlands",
      TRUE ~ Label
    )
  )

if (any(is.na(eapc$Group))) {
  stop(
    "Unmapped regions: ",
    paste(unique(eapc$Region[is.na(eapc$Group)]), collapse = ", ")
  )
}

if (any(!eapc$Type %in% c("Incidence", "Mortality"))) {
  stop("Unexpected outcome labels in Type.")
}

if (any(
  !is.finite(eapc$EAPC) |
  !is.finite(eapc$EAPC_low) |
  !is.finite(eapc$EAPC_up)
)) {
  stop("Missing or non-finite estimates. Check the source file.")
}

if (any(
  eapc$EAPC_low > eapc$EAPC |
  eapc$EAPC_up < eapc$EAPC
)) {
  stop("An estimate lies outside its confidence interval.")
}

if (any(is.na(eapc$Period) | eapc$Period == "")) {
  stop("Missing EAPC estimation period.")
}

if (anyDuplicated(eapc[c("Label", "Type")])) {
  stop("Duplicate population-outcome rows. Check before plotting.")
}

eapc$Group <- factor(eapc$Group, levels = group_order)

# Console audit only; these counts are not added to the figure.
print(
  eapc %>%
    group_by(Type) %>%
    summarise(
      Total = n(),
      CI_includes_zero = sum(EAPC_low <= 0 & EAPC_up >= 0),
      .groups = "drop"
    )
)

##############################################################################
# 3. Add regional heading rows
##############################################################################

make_rows <- function(metric) {

  d <- eapc %>%
    filter(Type == metric) %>%
    arrange(Group, DisplayName)

  if (nrow(d) == 0) {
    stop("No records for ", metric)
  }

  rows <- list()

  for (grp in group_order) {

    sub <- d %>% filter(as.character(Group) == grp)

    if (nrow(sub) == 0) next

    heading <- data.frame(
      DisplayName = grp,
      Period = "",
      EAPC = NA_real_,
      EAPC_low = NA_real_,
      EAPC_up = NA_real_,
      Group = grp,
      IsHeader = TRUE,
      stringsAsFactors = FALSE
    )

    sub <- sub %>%
      transmute(
        DisplayName,
        Period,
        EAPC,
        EAPC_low,
        EAPC_up,
        Group = as.character(Group),
        IsHeader = FALSE
      )

    rows[[length(rows) + 1]] <- heading
    rows[[length(rows) + 1]] <- sub
  }

  bind_rows(rows) %>%
    mutate(
      Index = row_number(),
      EstimateText = ifelse(
        IsHeader,
        "",
        sprintf("%.2f (%.2f to %.2f)", EAPC, EAPC_low, EAPC_up)
      )
    )
}

inc_rows <- make_rows("Incidence")
mort_rows <- make_rows("Mortality")

# Shared row spacing and top alignment across the two panels.
max_rows <- max(nrow(inc_rows), nrow(mort_rows))

inc_rows$Y <- max_rows - inc_rows$Index + 1
mort_rows$Y <- max_rows - mort_rows$Index + 1

# Shared forest scale; retain every confidence interval in full.
forest_min <- floor(min(c(eapc$EAPC_low, 0)) / 5) * 5
forest_max <- ceiling(max(c(eapc$EAPC_up, 0)) / 5) * 5

if (forest_min == forest_max) {
  forest_min <- forest_min - 5
  forest_max <- forest_max + 5
}

##############################################################################
# 4. Build each panel as separate aligned text/forest columns
##############################################################################

plot_panel <- function(rows, metric) {

  estimates <- rows %>% filter(!IsHeader)
  headers <- rows %>% filter(IsHeader)

  heading_y <- max_rows + 1.7
  rule_y <- max_rows + 0.9

  common_theme <- theme_void(base_size = 10) +
    theme(
      plot.margin = margin(4, 3, 4, 3),
      plot.background = element_rect(fill = "white", colour = NA),
      panel.background = element_rect(fill = "white", colour = NA)
    )

  shared_y <- scale_y_continuous(
    limits = c(-2.2, max_rows + 2.7),
    expand = expansion(mult = 0)
  )

  # Population names and regional headings
  p_names <- ggplot() +
    annotate(
      "text", x = 0, y = heading_y,
      label = "Population", hjust = 0,
      fontface = "bold", size = 3.1
    ) +
    annotate(
      "segment", x = 0, xend = 1,
      y = rule_y, yend = rule_y,
      linewidth = 0.4, colour = "grey40"
    ) +
    geom_text(
      data = estimates,
      aes(x = 0, y = Y, label = DisplayName),
      hjust = 0, size = 2.55
    ) +
    geom_text(
      data = headers,
      aes(x = 0, y = Y, label = DisplayName, colour = Group),
      hjust = 0, fontface = "bold", size = 2.7
    ) +
    scale_colour_manual(values = region_colours, guide = "none") +
    scale_x_continuous(
      limits = c(0, 1), expand = expansion(mult = 0)
    ) +
    shared_y +
    coord_cartesian(clip = "off") +
    common_theme

  # Separate period column avoids long name/period collisions
  p_period <- ggplot() +
    annotate(
      "text", x = 0.5, y = heading_y,
      label = "Period", fontface = "bold", size = 3.1
    ) +
    annotate(
      "segment", x = 0, xend = 1,
      y = rule_y, yend = rule_y,
      linewidth = 0.4, colour = "grey40"
    ) +
    geom_text(
      data = estimates,
      aes(x = 0.5, y = Y, label = Period),
      size = 2.45
    ) +
    scale_x_continuous(
      limits = c(0, 1), expand = expansion(mult = 0)
    ) +
    shared_y +
    common_theme

  axis_breaks <- pretty(c(forest_min, forest_max), n = 5)
  axis_breaks <- axis_breaks[
    axis_breaks >= forest_min & axis_breaks <= forest_max
  ]

  p_forest <- ggplot() +
    annotate(
      "text",
      x = (forest_min + forest_max) / 2,
      y = heading_y,
      label = paste0(metric, " EAPC"),
      fontface = "bold", size = 3.1
    ) +
    annotate(
      "segment", x = forest_min, xend = forest_max,
      y = rule_y, yend = rule_y,
      linewidth = 0.4, colour = "grey40"
    ) +
    annotate(
      "segment", x = 0, xend = 0,
      y = 0.3, yend = rule_y,
      linewidth = 0.4, colour = "grey50",
      linetype = "dashed"
    ) +
    geom_segment(
      data = estimates,
      aes(
        x = EAPC_low, xend = EAPC_up,
        y = Y, yend = Y, colour = Group
      ),
      linewidth = 0.55
    ) +
    geom_point(
      data = estimates,
      aes(x = EAPC, y = Y, colour = Group),
      shape = 15, size = 1.9
    ) +
    annotate(
      "segment", x = forest_min, xend = forest_max,
      y = 0.3, yend = 0.3, linewidth = 0.4
    ) +
    geom_segment(
      data = data.frame(X = axis_breaks),
      aes(x = X, xend = X, y = 0.3, yend = 0.05),
      linewidth = 0.35
    ) +
    geom_text(
      data = data.frame(X = axis_breaks),
      aes(x = X, y = -0.45, label = X),
      size = 2.5
    ) +
    annotate(
      "text", x = (forest_min + forest_max) / 2,
      y = -1.5, label = "EAPC (% per year)", size = 2.7
    ) +
    scale_colour_manual(values = region_colours, guide = "none") +
    scale_x_continuous(
      limits = c(forest_min, forest_max),
      expand = expansion(mult = 0.03)
    ) +
    shared_y +
    common_theme

  p_values <- ggplot() +
    annotate(
      "text", x = 0, y = heading_y,
      label = "EAPC (95% CI)", hjust = 0,
      fontface = "bold", size = 3.1
    ) +
    annotate(
      "segment", x = 0, xend = 1,
      y = rule_y, yend = rule_y,
      linewidth = 0.4, colour = "grey40"
    ) +
    geom_text(
      data = estimates,
      aes(x = 0, y = Y, label = EstimateText),
      hjust = 0, size = 2.45
    ) +
    scale_x_continuous(
      limits = c(0, 1), expand = expansion(mult = 0)
    ) +
    shared_y +
    coord_cartesian(clip = "off") +
    common_theme

  wrap_plots(
    p_names, p_period, p_forest, p_values,
    nrow = 1,
    widths = c(3.5, 1.3, 3.0, 2.7)
  )
}

##############################################################################
##############################################################################
# 5. Display ASIR and ASMR EAPC plots separately
##############################################################################

note_text <- paste(
  "Squares indicate EAPC estimates; horizontal lines indicate source-provided 95% confidence intervals.",
  "Colours denote geographic groups; populations are ordered alphabetically within groups.",
  "Estimation periods differ between populations; display order does not indicate an EAPC ranking.",
  "Confidence intervals are nominal and have not been adjusted for multiple comparisons.",
  sep = "\n"
)

add_annotation <- function(p, title_text) {
  p + plot_annotation(
    title = title_text,
    caption = note_text,
    theme = theme(
      plot.title = element_text(
        size = 15,
        face = "bold",
        hjust = 0.5,
        margin = margin(b = 10)
      ),
      plot.caption = element_text(
        size = 8,
        hjust = 0,
        margin = margin(t = 10)
      ),
      plot.background = element_rect(
        fill = "white", colour = NA
      )
    )
  )
}

# Use each figure's own row count to avoid excess blank space.
max_rows <- nrow(inc_rows)
inc_rows$Y <- max_rows - inc_rows$Index + 1

fig6_ASIR <- plot_panel(inc_rows, "ASIR") %>%
  add_annotation("Estimated annual percentage change in ASIR")

max_rows <- nrow(mort_rows)
mort_rows$Y <- max_rows - mort_rows$Index + 1

fig6_ASMR <- plot_panel(mort_rows, "ASMR") %>%
  add_annotation("Estimated annual percentage change in ASMR")

# Display separately in RStudio.
print(fig6_ASIR)
print(fig6_ASMR)

# To view either figure again, run:
# print(fig6_ASIR)
# print(fig6_ASMR)

dir.create("output", showWarnings = FALSE)
ggsave("output/Figure-7.pdf", fig6_ASMR, width = 11, height = 18, limitsize = FALSE)
ggsave("output/Figure-S2.pdf", fig6_ASIR, width = 11, height = 14, limitsize = FALSE)
ggsave("output/Figure-7.png", fig6_ASMR, width = 11, height = 18, dpi = 100, limitsize = FALSE)
