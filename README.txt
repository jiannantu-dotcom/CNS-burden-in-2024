Brain and central nervous system cancer, 2024
R analysis and plotting code for Figures 1-8

RUNNING THE CODE
Extract the complete folder and set the R working directory to this folder.
Run source("Figure_1.R", encoding = "UTF-8"), replacing 1 with the desired
figure number. Each script reads the included data/ folder and writes to output/.
The scripts do not modify the input datasets or the submitted manuscript figures.

Required R packages:
ggplot2, dplyr, tidyr, patchwork, ggrepel, scales, maps, RColorBrewer,
readxl, ragg, svglite.
Install missing packages using install.packages(). Internet access is needed for
package installation, but not for reading the included analytical datasets.

CONTENTS
Figure_1.R: country ASIR and ASMR maps and geographic insets.
Figure_2.R: country rates and official regional aggregate rates (diamonds).
Figure_3.R: sex-specific regional incidence and mortality rates.
Figure_4.R: associations between 2024 cancer rates and 2024 HDI values.
Figure_5.R: age-range ASR (World) heatmaps, with the same row order in both panels.
Figure_6.R: available annual incidence and mortality series in eight groups.
Figure_7.R: official mortality EAPCs; also produces incidence EAPCs for Figure S2.
Figure_8.R: global incidence and mortality under seven rate-change scenarios (panels A and B). Regional projections have been withdrawn.

INPUTS AND METHODS
The CSV files are the project's existing analytical inputs, not newly generated
estimates. The HDI workbook is the supplied UNDP HDR 2026 trends table; the analysis
uses the 2024 HDI column, not the report publication year.
Official EAPCs are read from eapc_country_official.csv; the alternative locally
calculated EAPC file is not used.
Missing observations are not converted into zeroes. Source-reported zeroes remain
zeroes. Figure 8 uses only the world-level scenario extract.
Figure 6 retains the original LOESS span of 0.3 and the original fallback to
connected annual points when smoothing is not suitable. Its curves are descriptive.
Figure 4 retains the original unweighted Spearman analysis, 5,000 bootstrap
resamples, fixed seed, Holm adjustment, and descriptive LOESS span of 0.75.

PROVENANCE AND LIMITS OF REPRODUCTION
These scripts preserve the recovered project plotting functions, with relative
paths and English comments. Figure 6 incorporates the documented eight-group,
Set1-colour and subtitle-removal updates. Figure 7 incorporates the documented
separate-outcome update. Figure 5 incorporates the confirmed shared row order,
HDI label and oldest-age label corrections. Figure 8 excludes the former regional panels and retains the global scenarios only.
Additional panel assembly/export commands are supplied for convenience; they are
not presented as the original manual layout operations used for the submitted TIFFs.

IMPORTANT: this is an executable analysis-code package, not a claim of pixel-identical
reproduction of the submitted, layered TIFF files. In particular, the final Figure 5
colour normalization was not recovered: its saved R-script normalization is retained
and differs from the submitted TIFF. Font sizing, panel assembly and label placement
may also differ from the final manually arranged figures. The Figure 5 colour-scale
discrepancy needs author confirmation before claiming exact visual reproduction.

The regional projection extract is excluded from this revised package. Global constant-rate counts in 2050 are 482,436 incident cases and 387,326 deaths.

NUMERICAL CHECKS
HDI: 176 matched countries; Spearman rho rounds to 0.683 (ASIR) and 0.589 (ASMR).
Official EAPCs: 46 incidence estimates and 63 mortality estimates; intervals include
zero for 30 and 42, respectively.
Southern Europe official regional ASIR: 5.62 per 100,000.
Global constant-rate 2050 counts: 482,436 cases and 387,326 deaths.

DATA SOURCES
IARC Global Cancer Observatory: https://gco.iarc.who.int/
UNDP Human Development Reports: https://hdr.undp.org/data-center/human-development-index
The included analytical extracts retain the project's downloaded values. Consult
the manuscript for the extraction dates, population definitions and source methods.

PUBLIC RELEASE
The authors plan to release the code, derived datasets, and reproduction instructions on GitHub upon publication. No public repository URL has yet been assigned. Reuse of original IARC/UNDP data remains subject to source terms.
