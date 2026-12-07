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


PUBLIC RELEASE
The authors plan to release the code, derived datasets, and reproduction instructions on GitHub upon publication. No public repository URL has yet been assigned. Reuse of original IARC/UNDP data remains subject to source terms.
