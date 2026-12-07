# Figure 4: preserved source plotting logic; portable input/output paths.
Sys.setlocale("LC_CTYPE", "English_United States.utf8")
dir.create("output", showWarnings = FALSE)
# Brain/CNS cancer: country-level association with HDI.
# Run this entire UTF-8 script with Source in RStudio.
# Cancer rates: both sexes, all ages, 2024. HDI values: 2024 (HDR 2026 trends table).
# No population weighting. No imputation of missing HDI or cancer rates.

# ---- 1. Paths and settings ----
ROOT <- "."
CANCER_FILE <- file.path(ROOT, "data/country_ASIR_ASMR_2024.csv")
HDI_FILE <- "data/HDR26_Statistical_Annex_HDI_Trends_Table.xlsx"
OUT <- file.path(ROOT, "output/HDI")
CANCER_YEAR <- 2024L
EXPECTED_HDI_YEAR <- 2024L
BOOT_REPS <- 5000L
SEED <- 20261201L
LOESS_SPAN <- 0.75
# No top-rate labels by default. Add ISO3 codes here if labels are needed.
LABEL_ISO3 <- character(0)

# Rscript sometimes omits the existing Windows user library.
local_appdata <- Sys.getenv("LOCALAPPDATA")
if (!nzchar(local_appdata)) local_appdata <- file.path(Sys.getenv("USERPROFILE"), "AppData/Local")
r_minor <- paste(R.version$major, strsplit(R.version$minor, ".", fixed = TRUE)[[1]][1], sep = ".")
user_library <- file.path(local_appdata, "R/win-library", r_minor)
user_library <- unique(c(user_library, file.path(Sys.getenv("USERPROFILE"), "AppData/Local/R/win-library", r_minor)))
.libPaths(unique(c(user_library[dir.exists(user_library)], .libPaths())))
required <- c("readxl", "ggplot2", "ggrepel", "ragg", "svglite")
missing_packages <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_packages)) {
  stop("Install these packages first: install.packages(c(",
       paste(sprintf('"%s"', missing_packages), collapse = ", "),
       '), repos = "https://cloud.r-project.org")', call. = FALSE)
}
library(ggplot2)
if (!all(file.exists(c(CANCER_FILE, HDI_FILE)))) stop("Input file missing. Check CANCER_FILE and HDI_FILE.")
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
save_csv <- function(x, name) write.csv(x, file.path(OUT, name), row.names = FALSE,
                                      na = "", fileEncoding = "UTF-8")
as_number <- function(x) suppressWarnings(as.numeric(trimws(as.character(x))))
normalise <- function(x) {
  z <- iconv(enc2utf8(as.character(x)), from = "UTF-8", to = "ASCII//TRANSLIT")
  tolower(gsub("[^A-Za-z0-9]", "", z))
}

# ---- 2. Read and validate the actual HDI table, including its year ----
raw <- as.data.frame(readxl::read_excel(HDI_FILE, sheet = "Table 2. HDI trends",
                                     range = "A1:Q230", col_names = FALSE,
                                     col_types = "text", .name_repair = "minimal"))
if (!grepl("Human Development Index", raw[3, 3], fixed = TRUE) ||
    !identical(trimws(raw[5, 2]), "Country")) stop("Unexpected HDI layout: inspect cells B5 and C3.")
hdi_column <- which(trimws(as.character(unlist(raw[5, ], use.names = FALSE))) == as.character(EXPECTED_HDI_YEAR))
if (length(hdi_column) != 1L) stop("Cannot uniquely locate the requested HDI value year in row 5.")
HDI_YEAR <- as.integer(raw[5, hdi_column])
end_countries <- which(trimws(raw[[2]]) == "Human development groups")[1]
if (is.na(end_countries)) stop("Cannot find the end of the country section in the HDI table.")
country_rows <- seq_len(nrow(raw)) < end_countries &
  (is.finite(as_number(raw[[1]])) |
     raw[[2]] %in% c("Korea (Democratic People's Rep. of)", "Monaco"))
country_rows[is.na(country_rows)] <- FALSE
hdi <- data.frame(HDI_country = raw[country_rows, 2], HDI = as_number(raw[country_rows, hdi_column]),
                  HDI_year = HDI_YEAR, stringsAsFactors = FALSE)
hdi$key <- normalise(hdi$HDI_country)
if (anyNA(hdi$key) || anyDuplicated(hdi$key)) stop("Missing/duplicate HDI country key.")
if (any(hdi$HDI < 0 | hdi$HDI > 1, na.rm = TRUE)) stop("HDI outside [0,1].")

# ---- 3. Link HDI countries to cancer ISO3 identifiers ----
# This HDI workbook has country names, not ISO3 codes. Exact normalised names
# and explicit aliases establish the link; fuzzy matching is not used.
cancer <- read.csv(CANCER_FILE, check.names = FALSE, stringsAsFactors = FALSE,
                   fileEncoding = "UTF-8-BOM")
needed <- c("Label", "ISOName", "Alpha3", "Region", "ASIR", "ASMR")
if (!all(needed %in% names(cancer))) stop("Cancer CSV is missing: ", paste(setdiff(needed, names(cancer)), collapse = ", "))
if (anyNA(cancer$Alpha3) || anyDuplicated(cancer$Alpha3)) stop("Missing/duplicate cancer ISO3 identifiers.")
cancer$ASIR <- as_number(cancer$ASIR)
cancer$ASMR <- as_number(cancer$ASMR)
if (any(cancer$ASIR < 0 | cancer$ASMR < 0, na.rm = TRUE)) stop("Negative cancer rate.")
aliases <- c(NLD = "Netherlands", USA = "United States", SWZ = "Eswatini (Kingdom of)",
             PRK = "Korea (Democratic People's Rep. of)")
matched_index <- rep(NA_integer_, nrow(cancer))
match_method <- rep("unmatched", nrow(cancer))
for (i in seq_len(nrow(cancer))) {
  if (cancer$Alpha3[i] %in% names(aliases)) {
    keys <- normalise(unname(aliases[cancer$Alpha3[i]]))
    how <- "explicit alias"
  } else {
    keys <- unique(normalise(c(cancer$Label[i], cancer$ISOName[i])))
    how <- "exact normalised name"
  }
  ix <- which(hdi$key %in% keys)
  if (length(ix) > 1L) stop("Ambiguous country match: ", cancer$Label[i])
  if (length(ix) == 1L) { matched_index[i] <- ix; match_method[i] <- how }
}
used_index <- matched_index[!is.na(matched_index)]
if (anyDuplicated(used_index)) stop("One HDI record was matched to multiple cancer populations.")
dat <- data.frame(Country = cancer$Label, ISO3 = cancer$Alpha3, Region = cancer$Region,
                  Cancer_year = CANCER_YEAR, HDI_country = hdi$HDI_country[matched_index],
                  HDI_year = HDI_YEAR, HDI = hdi$HDI[matched_index],
                  ASIR = cancer$ASIR, ASMR = cancer$ASMR, Match_method = match_method,
                  stringsAsFactors = FALSE)
dat$Reason <- ifelse(is.na(matched_index), "No matching country/territory in supplied HDI table",
                     ifelse(!is.finite(dat$HDI), "HDI unavailable in supplied table", ""))
dat$Included_ASIR <- is.finite(dat$HDI) & is.finite(dat$ASIR)
dat$Included_ASMR <- is.finite(dat$HDI) & is.finite(dat$ASMR)
dat$Reason[!is.finite(dat$ASIR) | !is.finite(dat$ASMR)] <- paste0(
  dat$Reason[!is.finite(dat$ASIR) | !is.finite(dat$ASMR)], "; cancer rate unavailable for one or both outcomes")
save_csv(dat, "country_match_audit.csv")
save_csv(dat[!dat$Included_ASIR | !dat$Included_ASMR, ], "excluded_countries.csv")
save_csv(hdi[!seq_len(nrow(hdi)) %in% used_index, c("HDI_country", "HDI", "HDI_year")],
         "HDI_countries_without_cancer_match.csv")

# ---- 4. Statistics: Spearman primary; Pearson secondary ----
# Bootstrap resamples matched countries, not patients. Its CI does not propagate
# GLOBOCAN/HDI measurement or modelling uncertainty, or account for spatial dependence.
cor_stats <- function(metric) {
  z <- dat[is.finite(dat$HDI) & is.finite(dat[[metric]]), ]
  x <- z$HDI; y <- z[[metric]]; n <- length(x)
  if (n < 10 || length(unique(x)) < 3 || length(unique(y)) < 3) stop("Insufficient data for ", metric)
  sp <- cor.test(x, y, method = "spearman", exact = FALSE, alternative = "two.sided")
  pe <- cor.test(x, y, method = "pearson", alternative = "two.sided")
  set.seed(SEED + match(metric, c("ASIR", "ASMR")))
  draws <- replicate(BOOT_REPS, {
    i <- sample.int(n, n, replace = TRUE)
    suppressWarnings(cor(x[i], y[i], method = "spearman"))
  })
  if (sum(is.finite(draws)) < 0.99 * BOOT_REPS) stop("Too many invalid bootstrap samples.")
  ci <- quantile(draws, c(0.025, 0.975), na.rm = TRUE, names = FALSE)
  data.frame(Metric = metric, Cancer_year = CANCER_YEAR, HDI_year = HDI_YEAR, N = n,
             Spearman_rho = unname(sp$estimate), Spearman_CI_low = ci[1], Spearman_CI_high = ci[2],
             Spearman_P = sp$p.value, Bootstrap_replicates = BOOT_REPS,
             Pearson_r = unname(pe$estimate), Pearson_CI_low = pe$conf.int[1],
             Pearson_CI_high = pe$conf.int[2], Pearson_P = pe$p.value)
}
stats <- do.call(rbind, lapply(c("ASIR", "ASMR"), cor_stats))
stats$Spearman_P_Holm <- p.adjust(stats$Spearman_P, method = "holm")
stats$Pearson_P_Holm <- p.adjust(stats$Pearson_P, method = "holm")
save_csv(stats, "correlation_statistics.csv")

# ---- 5. Consistent region colours, shared between the two outcomes ----
region_order <- c("Northern Africa", "Eastern Africa", "Middle Africa", "Southern Africa", "Western Africa",
                  "Eastern Asia", "South-Eastern Asia", "South Central Asia", "Western Asia",
                  "Eastern Europe", "Northern Europe", "Western Europe", "Southern Europe",
                  "Caribbean", "Central America", "South America", "Northern America",
                  "Australia-New Zealand", "Melanesia", "Micronesia", "Polynesia")
region_colours <- setNames(c("#A6CEE3", "#1F78B4", "#73A9C2", "#33A02C", "#8DBF73",
                            "#E6AB02", "#FF7F00", "#B15928", "#D99559",
                            "#6A3D9A", "#E31A1C", "#FB6A6A", "#CB7394",
                            "#AB8AC2", "#66A89E", "#8C6BB1", "#E6550D",
                            "#637C40", "#148C95", "#777777", "#D99AA5"), region_order)
unknown <- setdiff(unique(dat$Region), region_order)
if (length(unknown)) stop("Unmapped region colours: ", paste(unknown, collapse = ", "))
long <- do.call(rbind, lapply(c("ASIR", "ASMR"), function(m) {
  z <- dat[is.finite(dat$HDI) & is.finite(dat[[m]]), ]
  z$Rate <- z[[m]]; z$Metric <- m; z
}))
long$Region <- factor(long$Region, levels = region_order)
long$Metric <- factor(long$Metric, levels = c("ASIR", "ASMR"))
save_csv(long, "figure_source_data.csv")
p_format <- function(p) {
  if (p == 0) return("< 2.2e-308")
  if (p < 0.001) return(formatC(p, format = "e", digits = 2))
  sprintf("%.3f", p)
}
stats$Label <- vapply(seq_len(nrow(stats)), function(i) {
  s <- stats[i, ]
  sprintf("Spearman rho = %.3f (95%% CI %.3f to %.3f)\nn = %d; P = %s; Holm P = %s",
          s$Spearman_rho, s$Spearman_CI_low, s$Spearman_CI_high,
          s$N, p_format(s$Spearman_P), p_format(s$Spearman_P_Holm))
}, character(1))
stats$Metric <- factor(stats$Metric, levels = levels(long$Metric))

# ---- 6. Figures ----
# One global LOESS curve per panel, NOT a separate curve for each colour group.
# The curve is descriptive and is not the model used for the Spearman test.
make_plot <- function(metric = NULL) {
  z <- if (is.null(metric)) long else long[long$Metric == metric, ]
  s <- if (is.null(metric)) stats else stats[stats$Metric == metric, ]
  labs_dat <- z[z$ISO3 %in% LABEL_ISO3, ]
  p <- ggplot(z, aes(HDI, Rate, colour = Region)) +
    geom_point(size = 2.1, alpha = 0.88) +
    geom_smooth(aes(group = 1), method = "loess", formula = y ~ x,
                span = LOESS_SPAN, se = FALSE, colour = "black", linewidth = 0.7) +
    geom_text(data = s, aes(x = -Inf, y = Inf, label = Label),
              inherit.aes = FALSE, hjust = -0.03, vjust = 1.15, size = 2.65, colour = "black") +
    scale_colour_manual(values = region_colours, breaks = region_order,
                        name = "Region", drop = TRUE) +
    scale_x_continuous(breaks = seq(0.3, 1, 0.1), expand = expansion(mult = c(0.04, 0.04))) +
    scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0.01, 0.24))) +
    labs(x = sprintf("Human Development Index (%d)", HDI_YEAR),
         y = "Age-standardised rate per 100,000",
         title = sprintf("Brain and CNS cancer, %d", CANCER_YEAR),
         subtitle = sprintf("Cancer rates: %d; HDI: %d (HDR 2026)", CANCER_YEAR, HDI_YEAR)) +
    theme_bw(base_size = 10, base_family = "sans") +
    theme(panel.grid.minor = element_blank(),
          panel.grid.major = element_line(colour = "#E6E6E6", linewidth = 0.3),
          panel.border = element_rect(colour = "#333333", linewidth = 0.5),
          plot.title = element_text(face = "bold", size = 12),
          plot.subtitle = element_text(size = 9),
          strip.background = element_blank(), strip.text = element_text(face = "bold", size = 11),
          panel.spacing.y = grid::unit(1.0, "lines"),
          legend.position = "right", legend.text = element_text(size = 8),
          legend.title = element_text(face = "bold", size = 9),
          legend.key.height = grid::unit(0.40, "cm"),
          plot.margin = margin(8, 8, 8, 8)) +
    guides(colour = guide_legend(ncol = 1, override.aes = list(size = 2.5, alpha = 1)))
  if (nrow(labs_dat)) p <- p + ggrepel::geom_text_repel(data = labs_dat, aes(label = Country),
      colour = "black", size = 2.5, seed = SEED, max.overlaps = Inf, show.legend = FALSE)
  if (is.null(metric)) {
    p <- p + facet_wrap(~Metric, ncol = 1, scales = "free_y",
                       labeller = as_labeller(c(ASIR = "Incidence", ASMR = "Mortality")))
  } else {
    p <- p + labs(title = if (metric == "ASIR") "Incidence" else "Mortality",
                  y = paste0(metric, " per 100,000"))
  }
  p
}
save_figure <- function(p, stem, width, height) {
  path <- file.path(OUT, stem)
  ggsave(paste0(path, ".png"), p, device = ragg::agg_png,
         width = width, height = height, units = "in", dpi = 300, bg = "white")
  ggsave(paste0(path, ".tiff"), p, device = ragg::agg_tiff, compression = "lzw",
         width = width, height = height, units = "in", dpi = 600, bg = "white")
  ggsave(paste0(path, ".pdf"), p, device = grDevices::cairo_pdf,
         width = width, height = height, units = "in", bg = "white")
  ggsave(paste0(path, ".svg"), p, device = svglite::svglite,
         width = width, height = height, units = "in", bg = "white")
}
fig_asir <- make_plot("ASIR")
fig_asmr <- make_plot("ASMR")
fig_combined <- make_plot()
save_figure(fig_asir, "HDI_ASIR_CNS_2024", 7.2, 5.5)
save_figure(fig_asmr, "HDI_ASMR_CNS_2024", 7.2, 5.5)
save_figure(fig_combined, "HDI_ASIR_ASMR_CNS_2024", 7.2, 9.0)
if (interactive()) {
  print(fig_asir)
  print(fig_asmr)
  print(fig_combined)
}

# ---- 7. Reproducibility notes ----
writeLines(c(
  "Country-level ecological associations between brain/CNS cancer rates and HDI.",
  sprintf("GLOBOCAN rates: %d, both sexes, all ages. UNDP HDI value year: %d; report release: 2026.", CANCER_YEAR, HDI_YEAR),
  "HDI values are extracted from the 2024 column (O; header row 5) in Table 2. HDI trends, HDR 2026.",
  "Countries have equal weight. Missing HDI and missing rates are excluded by outcome; source-reported zero rates are retained.",
  "Primary statistic: Spearman rank correlation; two-sided asymptotic P values with tied ranks.",
  sprintf("95%% percentile bootstrap CIs from %d country-level resamples; fixed random seed.", BOOT_REPS),
  "Holm adjustment across the two primary outcome tests. Pearson results are secondary, with their own two-test Holm adjustment.",
  sprintf("Black curves: global descriptive LOESS, span %.2f. Curves do not define the correlation test.", LOESS_SPAN),
  "Bootstrap intervals do not propagate source-estimate uncertainty or account for spatial dependence.",
  "Cancer rates and HDI values both refer to 2024. Associations do not establish causal effects or validate ascertainment mechanisms.",
  "HDI source: https://hdr.undp.org/data-center/human-development-index",
  "Cancer source: https://gco.iarc.who.int/today/",
  paste("Input MD5:", paste(names(tools::md5sum(c(CANCER_FILE, HDI_FILE))),
                           tools::md5sum(c(CANCER_FILE, HDI_FILE)), collapse = "; ")),
  capture.output(sessionInfo())
), file.path(OUT, "analysis_notes.txt"), useBytes = TRUE)
print(stats[, setdiff(names(stats), "Label")], row.names = FALSE)
message("Finished. Figures, statistics and matching audit saved to: ", OUT)
message("Remember: these are cancer rates for 2024 correlated with HDI values for ", HDI_YEAR, ".")
