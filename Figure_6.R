# Figure 6: original eight-region trend code with the requested Set1 and subtitle updates.
Sys.setlocale("LC_CTYPE", "English_United States.utf8")
##############################################################################
#
#
##############################################################################

library(dplyr)
library(ggplot2)
library(patchwork)
library(ggrepel)

DATA_FILE <- paste0(
  "data/",
  "trend_country_1943_2023.csv"
)

OUT_DIR <- "output"

START_YEAR <- 1990
LOESS_SPAN <- 0.3

dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)


trend <- read.csv(
  DATA_FILE,
  stringsAsFactors = FALSE,
  check.names = FALSE
)

required_columns <- c("Label", "Region", "Type", "Year", "ASR")

if (!all(required_columns %in% names(trend))) {
  stop("Input file is missing required columns.")
}

trend <- trend %>%
  mutate(
    Label = trimws(Label),
    Region = trimws(Region),
    Type = trimws(Type),
    Year = as.numeric(Year),
    ASR = as.numeric(ASR)
  ) %>%
  filter(
    is.finite(Year),
    Year >= START_YEAR,
    Type %in% c("Incidence", "Mortality")
  )

invalid_rows <- trend %>%
  filter(!is.finite(ASR) | ASR < 0)

if (nrow(invalid_rows) > 0) {
  message(
    "Excluded rows with missing, non-finite, or negative ASR: ",
    nrow(invalid_rows)
  )
}

trend <- trend %>%
  filter(is.finite(ASR), ASR >= 0)

duplicates <- trend %>%
  count(Label, Type, Year) %>%
  filter(n > 1)

if (nrow(duplicates) > 0) {
  print(duplicates)
  stop("Duplicate population-outcome-year records found.")
}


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

trend <- trend %>%
  mutate(Group = unname(group_map[Region]))

unmapped <- trend %>%
  filter(is.na(Group)) %>%
  distinct(Label, Region)

if (nrow(unmapped) > 0) {
  print(unmapped)
  stop("Some populations have unmapped regions. Check group_map.")
}

trend <- trend %>%
  mutate(Group = factor(Group, levels = group_order)) %>%
  arrange(Group, Label, Type, Year)


display_name <- function(x) {
  replacements <- c(
    "Korea, Republic of" = "South Korea",
    "Republic of Korea" = "South Korea",
    "United States of America" = "USA",
    "United States" = "USA",
    "United Kingdom of Great Britain and Northern Ireland" = "UK",
    "United Kingdom" = "UK",
    "The Netherlands" = "Netherlands",
    "Netherlands, Kingdom of the" = "Netherlands",
    "France (metropolitan)" = "France (metropolitan)",
    "Moldova, Republic of" = "Moldova",
    "Republic of Moldova" = "Moldova"
  )

  matched <- x %in% names(replacements)
  x[matched] <- unname(replacements[x[matched]])
  x
}


population_counts <- trend %>%
  distinct(Group, Type, Label) %>%
  count(Group, Type, name = "N_populations")

observation_periods <- trend %>%
  group_by(Group, Label, Type) %>%
  summarise(
    First_year = min(Year),
    Last_year = max(Year),
    N_years = n_distinct(Year),
    .groups = "drop"
  )

cat("\nNumber of populations in each panel:\n")
print(as.data.frame(population_counts), row.names = FALSE)

cat("\nObservation periods:\n")
print(as.data.frame(observation_periods), row.names = FALSE)


base_colours <- RColorBrewer::brewer.pal(9, "Set1")

colour_maps <- setNames(
  lapply(group_order, function(grp) {

    populations <- trend %>%
      filter(Group == grp) %>%
      distinct(Label) %>%
      arrange(Label) %>%
      pull(Label)

    n <- length(populations)

    if (n == 0) {
      return(setNames(character(0), character(0)))
    }

    colours <- if (n <= length(base_colours)) {
      base_colours[seq_len(n)]
    } else {
      grDevices::colorRampPalette(base_colours)(n)
    }

    setNames(colours, populations)
  }),
  group_order
)


make_curve <- function(z) {

  z <- z %>% arrange(Year)

  if (n_distinct(z$Year) < 10) {
    return(
      data.frame(
        Label = z$Label[1],
        Year = z$Year,
        Value = z$ASR
      )
    )
  }

  grid <- seq(
    min(z$Year),
    max(z$Year),
    length.out = 250
  )

  fit <- tryCatch(
    loess(
      ASR ~ Year,
      data = z,
      span = LOESS_SPAN,
      degree = 2
    ),
    error = function(e) NULL
  )

  predicted <- if (is.null(fit)) {
    rep(NA_real_, length(grid))
  } else {
    tryCatch(
      as.numeric(predict(fit, newdata = data.frame(Year = grid))),
      error = function(e) rep(NA_real_, length(grid))
    )
  }

  if (
    any(!is.finite(predicted)) ||
    any(predicted < 0)
  ) {
    warning(
      "LOESS unsuitable for ", z$Label[1],
      "; displaying connected annual values."
    )

    return(
      data.frame(
        Label = z$Label[1],
        Year = z$Year,
        Value = z$ASR
      )
    )
  }

  data.frame(
    Label = z$Label[1],
    Year = grid,
    Value = predicted
  )
}


plot_one_group <- function(dat, grp, y_label) {

  d <- dat %>%
    filter(Group == grp) %>%
    arrange(Label, Year)

  if (nrow(d) == 0) {
    return(
      ggplot() +
        annotate(
          "text", x = 0, y = 0,
          label = "No available data"
        ) +
        labs(
          title = grp
        ) +
        theme_void(base_size = 11) +
        theme(
          plot.title = element_text(
            face = "bold", hjust = 0.5
          ),
          plot.subtitle = element_text(hjust = 0.5)
        )
    )
  }

  n_population <- n_distinct(d$Label)

  curves <- bind_rows(
    lapply(
      split(d, d$Label),
      make_curve
    )
  )

  endpoints <- curves %>%
    group_by(Label) %>%
    slice_max(Year, n = 1, with_ties = FALSE) %>%
    ungroup() %>%
    mutate(Display = display_name(Label))

  min_year <- min(d$Year)
  max_year <- max(d$Year)

  breaks_all <- seq(
    5 * floor(min_year / 5),
    5 * ceiling(max_year / 5),
    by = 5
  )

  year_breaks <- sort(unique(c(
    breaks_all[
      breaks_all >= min_year &
        breaks_all <= max_year
    ],
    max_year
  )))

  if (
    length(year_breaks) >= 2 &&
    diff(tail(year_breaks, 2)) < 3
  ) {
    year_breaks <- year_breaks[-(length(year_breaks) - 1)]
  }

  label_x <- max_year + 1
  right_limit <- max_year + 12

  label_size <- if (n_population > 15) 2.4 else 2.8

  ggplot() +
    geom_point(
      data = d,
      aes(Year, ASR, colour = Label),
      size = 0.65,
      alpha = 0.32
    ) +
    geom_line(
      data = curves,
      aes(Year, Value, colour = Label, group = Label),
      linewidth = 0.8
    ) +
    geom_text_repel(
      data = endpoints,
      aes(
        x = Year,
        y = Value,
        label = Display,
        colour = Label
      ),
      nudge_x = label_x - endpoints$Year,
      direction = "y",
      hjust = 0,
      size = label_size,
      box.padding = 0.18,
      point.padding = 0.05,
      min.segment.length = 0,
      segment.size = 0.25,
      segment.alpha = 0.65,
      max.overlaps = Inf,
      max.iter = 20000,
      max.time = 3,
      seed = 2024
    ) +
    scale_colour_manual(values = colour_maps[[grp]]) +
    scale_x_continuous(
      breaks = year_breaks,
      expand = expansion(mult = c(0.02, 0))
    ) +
    scale_y_continuous(
      expand = expansion(mult = c(0.08, 0.12))
    ) +
    coord_cartesian(
      xlim = c(min_year, right_limit),
      clip = "off"
    ) +
    labs(
      title = grp,
      x = "Year",
      y = y_label
    ) +
    theme_classic(base_size = 11) +
    theme(
      legend.position = "none",
      plot.title = element_text(
        face = "bold",
        size = 13,
        hjust = 0.5
      ),
      plot.subtitle = element_text(
        size = 10,
        colour = "grey35",
        hjust = 0.5
      ),
      panel.grid.major = element_line(
        colour = "grey90",
        linewidth = 0.35
      ),
      axis.line = element_line(linewidth = 0.6),
      axis.ticks = element_line(linewidth = 0.5),
      axis.text.x = element_text(
        angle = 45,
        hjust = 1
      ),
      axis.title = element_text(size = 10),
      plot.margin = margin(10, 12, 10, 8)
    )
}


build_panel <- function(metric, y_label, panel_tag) {

  dat <- trend %>% filter(Type == metric)

  plots <- lapply(
    group_order,
    function(grp) plot_one_group(dat, grp, y_label)
  )

  wrap_plots(
    plots,
    ncol = 4,
    widths = rep(1, 4)
  ) +
    plot_annotation(
      title = panel_tag,
      theme = theme(
        plot.title = element_text(
          size = 28,
          face = "bold",
          hjust = 0
        )
      )
    )
}

fig_incidence <- build_panel(
  "Incidence",
  "ASIR (per 100,000 person-years)",
  "A"
)

fig_mortality <- build_panel(
  "Mortality",
  "ASMR (per 100,000 person-years)",
  "B"
)



fig6 <- fig_incidence / fig_mortality
ggsave("output/Figure-6.pdf", fig6, width = 24, height = 26, limitsize = FALSE)
ggsave("output/Figure-6.png", fig6, width = 24, height = 26, dpi = 70, limitsize = FALSE)